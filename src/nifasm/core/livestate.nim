#
#           nifasm — the NIF assembler
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#

## What one assembly run has to know about the program that is already RUNNING
## when it produces code for it: the optional "execute" step.
##
## The first run (`--live-state:FILE`) writes the ordinary executable and, next
## to it, this record: where every global and thread-local lives, where every
## proc starts, and what the named types looked like. A later run with
## `--live-patch` reads it back, keeps every global at its address, and places
## the program's code — all of it, there is no partial link — in fresh memory.
## The entry of each old proc then becomes a jump to the new one.
##
## The record names things by their qualified NIF names. It is private to nifasm
## and the runner, so it is plain tab-separated text.

import std / [tables, strutils, hashes, syncio]
import "../../lib" / symparser
import sem

type
  LiveArea* = object
    ## The address space the runner reserves in the program. A page costs memory
    ## once a generation is written to it. Nothing is ever given back, as a closure
    ## or a waiting frame may still hold an address in any generation.
    textBase*, textSize*: uint64   ## for the code of later generations
    dataBase*, dataSize*: uint64   ## for the globals they add
    page*: uint64

const
  LinuxLiveArea* = LiveArea(textBase: 0x2000_0000'u64, textSize: 0x4000_0000'u64,
                            dataBase: 0x6000_0000'u64, dataSize: 0x1000_0000'u64,
                            page: 0x1000'u64)
    ## Within reach of a rel32 from the image at 0x400000, and above its `brk` heap.
  MacLiveArea* = LiveArea(textBase: 0x1_2000_0000'u64, textSize: 0x2800_0000'u64,
                          dataBase: 0x1_4800_0000'u64, dataSize: 0x1000_0000'u64,
                          page: 0x4000'u64)
    ## Within reach of an `adrp` from the image at 0x1_0000_0000 and below the main
    ## thread's stack, which ends at 0x1_7000_0000: the runner starts the program
    ## without address randomization.
  LiveTlsReserve* = 4096
    ## Room in every thread's block for the thread-locals of later generations:
    ## the blocks of running threads cannot grow.
  LiveTlsGrain* = 16
    ## macOS reaches a thread-local through a descriptor only dyld can set up. So
    ## the reserve comes with its descriptors, one per this many bytes.
  LiveVeneerSize* = 12
    ## AArch64: the entry is ONE nop too, which becomes a `b`. That does not reach
    ## far enough, so it goes to the room for `adrp; add; br` every proc has right
    ## before its entry.
  LiveEntryNop* = [0x0F'u8, 0x1F'u8, 0x44'u8, 0x00'u8, 0x00'u8]
    ## x86-64: every proc of a live image starts with this ONE 5-byte instruction,
    ## which is what a patch overwrites with `jmp rel32`. No instruction boundary, no
    ## loop head and no return address can lie inside it, and a proc is never too
    ## short for the jump.

type
  LiveVar* = object
    off*: int                 ## globals: relative to `bssVaddr`; tvars: to FS, or
                              ## the address of the descriptor (macOS)
    typ*: string
  LiveProc* = object
    vaddr*: uint64
    size*: int
    body*: string             ## digest of its asm-NIF, to tell which procs changed
    sig*: string
  LiveState* = object
    enabled*: bool            ## record the state (and emit the entry nops)
    patching*: bool           ## the tables describe a running program
    path*: string
    bssVaddr*: uint64
    tlsBlockOff*: int
    tlsUsed*, tlsEnd*: int    ## the thread-local block: taken so far, and its size;
                              ## macOS: the next spare descriptor, and their end
    textNext*: uint64         ## where the next generation's code goes
    dataNext*: int            ## next free offset for a new global
    gvars*, tvars*: OrderedTable[string, LiveVar]
    procs*: OrderedTable[string, LiveProc]
    types*: OrderedTable[string, string]
    enums*: OrderedTable[string, OrderedTable[string, int64]]
                              ## enum -> value name -> ordinal
    externs*: OrderedTable[string, uint64]
                              ## macOS: a dynamically linked proc -> a GOT slot of it
    problems*: seq[string]    ## why this patch must not be applied
    notes*: seq[string]       ## worth telling the user
    unset*: seq[string]       ## new globals without a constant initial value

proc liveName*(name: string): string =
  ## What a symbol is called across generations. Every module that needs a
  ## generic instantiation has a copy and the first one reached is linked, so
  ## its module suffix can differ from one run to the next.
  if isInstantiation(name): name.substr(0, name.rfind('.') - 1) else: name

proc isCoroFrame*(typeName: string): bool =
  ## The frame of a `.passive` proc or closure iterator (hexer's `cps`).
  typeName.find("`coro.") >= 0

proc isCoroState*(procName: string): bool =
  ## One of the pieces such a proc is cut into at its suspension points.
  let i = procName.find("`s")
  result = i >= 0 and i + 2 < procName.len and procName[i+2] in {'0'..'9'}

proc render*(t: Type; res: var string) =
  ## `t` as text, structurally, stopping at NAMED pointees: those are compared
  ## on their own (`LiveState.types`), which also ends every recursion. No
  ## pointee is an alias or a `distinct`: nimony has replaced those by the type
  ## they stand for.
  if t == nil:
    res.add "?"
    return
  case t.kind
  of ErrorT: res.add "error"
  of VoidT: res.add "void"
  of BoolT: res.add "bool"
  of NilT: res.add "nil"
  of IntT: res.add "i" & $t.bits
  of UIntT: res.add "u" & $t.bits
  of FloatT: res.add "f" & $t.bits
  of IntLitT: res.add "lit"
  of PtrT, AptrT:
    res.add(if t.kind == PtrT: "ptr " else: "aptr ")
    if t.baseName.len > 0: res.add liveName(t.baseName)
    else: render(t.base, res)
  of ArrayT:
    res.add "array[" & $t.len & ", "
    render(t.elem, res)
    res.add "]"
  of ObjectT, UnionT:
    res.add(if t.kind == ObjectT: "object{" else: "union{")
    for i in 0 ..< t.fields.len:
      if i > 0: res.add "; "
      res.add t.fields[i][0] & "@" & $t.fields[i][2] & ": "
      render(t.fields[i][1], res)
    res.add "}"
  of RegisterT: res.add "reg" & $t.regBits
  of StackOffT:
    res.add "stack "
    render(t.offType, res)
  of ProcT:
    template list(title: string; xs: seq[Param]) =
      res.add title & "("
      for i in 0 ..< xs.len:
        if i > 0: res.add "; "
        if xs[i].regs.len == 0: res.add "r" & $ord(xs[i].reg) & " "
        for k in 0 ..< xs[i].regs.len: res.add "r" & $ord(xs[i].regs[k]) & " "
        render(xs[i].typ, res)
      res.add ")"
    list "proc", t.params
    list " result", t.results
    # What a call destroys is part of the contract too: the old callers were
    # compiled against the old list.
    res.add " clobber(" & $t.hasClobberDecl
    let clobbers = t.clobbers
    for r in clobbers: res.add " " & $ord(r)
    res.add ")"

proc rendered*(t: Type): string =
  result = ""
  render(t, result)

proc bodyDigest*(decl: string): string =
  ## A digest of a proc's asm-NIF text that is the same for the same code.
  ## Temporaries and labels are numbered module-wide, so an edit elsewhere in the
  ## module renumbers them: a proc's own names (one dot; a global's has two) are
  ## replaced by the order they first appear in. For instantiations (three dots)
  ## see `liveName`.
  var own = initTable[string, int]()
  var h: Hash = 0
  var i = 0
  while i < decl.len:
    let start = i
    if decl[i] == '"':
      inc i
      while i < decl.len and decl[i] != '"': inc i
      inc i
    elif decl[i] in {'(', ')', ' ', '\n', ':'}:
      inc i
    else:
      var dots = 0
      var lastDot = i
      while i < decl.len and decl[i] notin {'(', ')', ' ', '\n', '"'}:
        if decl[i] == '.':
          inc dots
          lastDot = i
        inc i
      if dots == 1 and decl[start] notin {'0'..'9', '-', '+', '.'}:
        let next = own.len
        h = h !& hash(own.mgetOrPut(decl.substr(start, i-1), next))
        continue
      if dots == 3:
        h = h !& hash(decl.substr(start, lastDot - 1))
        continue
    h = h !& hash(decl.substr(start, i-1))
  result = $(!$h)

proc save*(s: LiveState; path: string) =
  var f = open(path, fmWrite)
  defer: f.close()
  f.writeLine "live\t1"
  f.writeLine "bss\t" & $s.bssVaddr
  f.writeLine "tls\t" & $s.tlsBlockOff & "\t" & $s.tlsUsed & "\t" & $s.tlsEnd
  f.writeLine "next\t" & $s.textNext & "\t" & $s.dataNext
  for k, v in s.gvars: f.writeLine "g\t" & k & "\t" & $v.off & "\t" & v.typ
  for k, v in s.tvars: f.writeLine "t\t" & k & "\t" & $v.off & "\t" & v.typ
  for k, v in s.procs: f.writeLine "p\t" & k & "\t" & $v.vaddr & "\t" & $v.size & "\t" &
                                   v.body & "\t" & v.sig
  for k, v in s.types: f.writeLine "y\t" & k & "\t" & v
  for k, values in s.enums:
    for name, ord in values: f.writeLine "e\t" & k & "\t" & name & "\t" & $ord
  for k, v in s.externs: f.writeLine "x\t" & k & "\t" & $v

proc number(s: string): int =
  try: result = parseInt(s)
  except: quit "nifasm: malformed number in the live state: " & s

proc load*(path: string): LiveState =
  result = LiveState(enabled: true, patching: true, path: path)
  var versionSeen = false
  for line in lines(path):
    let c = line.split('\t')
    case c[0]
    of "live":
      if c[1] != "1": quit "nifasm: " & path & ": unknown live-state version " & c[1]
      versionSeen = true
    of "bss": result.bssVaddr = uint64(number(c[1]))
    of "tls":
      result.tlsBlockOff = number(c[1])
      result.tlsUsed = number(c[2])
      result.tlsEnd = number(c[3])
    of "next":
      result.textNext = uint64(number(c[1]))
      result.dataNext = number(c[2])
    of "g": result.gvars[c[1]] = LiveVar(off: number(c[2]), typ: c[3])
    of "t": result.tvars[c[1]] = LiveVar(off: number(c[2]), typ: c[3])
    of "p": result.procs[c[1]] = LiveProc(vaddr: uint64(number(c[2])),
                                                size: number(c[3]), body: c[4], sig: c[5])
    of "y": result.types[c[1]] = c[2]
    of "e": result.enums.mgetOrPut(c[1], initOrderedTable[string, int64]())[c[2]] = number(c[3])
    of "x": result.externs[c[1]] = uint64(number(c[2]))
    else: quit "nifasm: " & path & ": malformed live state: " & line
  if not versionSeen: quit "nifasm: " & path & ": not a live state"
