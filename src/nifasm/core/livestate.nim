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
import "../../lib" / [symparser, nifcore]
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
    ## Within reach of an `adrp` from the image and below the main thread's stack,
    ## which ends at 0x1_7000_0000: the runner starts the program without address
    ## randomization.
  MacLiveImage* = 0x1_1000_0000'u64
    ## Where the image is. The runner takes every word for an address. At the usual
    ## 0x1_0000_0000 a pair of a small number and a 1 is one, and the tables of the system
    ## libraries are full of characters with a 1 next to them. No character is above 0x10FFFF.
  LiveTlsReserve* = 4096
    ## Room in every thread's block for the thread-locals of later generations:
    ## the blocks of running threads cannot grow.
  LiveTlsGrain* = 16
    ## macOS reaches a thread-local through a descriptor only dyld can set up. So
    ## the reserve comes with its descriptors, one per this many bytes.
  LiveFrameGrain* = 256
    ## Of the frame of a proc with a loop. What returned calls left in the part that is
    ## only there for later versions would look like pointers that are in use, so it is
    ## cleared before the loop. How large it is turns out at the end of the proc: there is
    ## room for the longest code. That is before the loop and not behind the proc because
    ## `liveuses` relies on the order of the text.
  LiveClearA64* = 4 * (2 + LiveFrameGrain div 16 - 1)
  LiveClearX64* = 12 * (LiveFrameGrain div 8 - 2)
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
    binds*: string            ## the external proc whose address it holds, see `bindingOf`
  LiveLoop* = object
    ## A loop of a proc. A thread that comes to its first instruction can go on with
    ## another version of the proc if both got there in the same way.
    first*, size*: int        ## within the proc
    room*: int                ## bytes before `first` where it is entered from outside
    state*: string            ## digest of all code before the loop, and the frame
  LiveProc* = object
    vaddr*: uint64
    size*: int
    body*: string             ## digest of its asm-NIF, to tell which procs changed
    sig*: string
    uses*: string             ## see `core/liveuses`
    frame*: string            ## where its return address is, see `image/framewalk`
    loops*: seq[LiveLoop]
  LiveMove* = object
    ## A global of the running program whose type got new fields.
    name*: string
    old*, now*: int           ## offsets like `LiveVar.off`
    size*: int                ## of the old value
    parts*: seq[(int, int, int)]   ## what to copy: from, to (within the value), bytes
    added*: seq[string]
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
    casts*: OrderedTable[string, bool]
                              ## types the source casts a pointer to: a value of one
                              ## can be where no type says so
    classes*: OrderedTable[string, string]
                              ## the method table of a class -> what is in it
    started*: OrderedTable[string, string]
                              ## what the program has executed of the code that runs once:
                              ## a global -> digest of its initial value, the init proc of
                              ## a module -> digest of its body
    computed*: OrderedTable[string, string]
                              ## not in the record: a global that module-level code
                              ## assigns to -> what the value is made from
    ranges*: OrderedTable[string, seq[string]]
                              ## a global or a type -> the bounds of the ranges in it
    libs*: OrderedTable[string, seq[string]]
                              ## a `bindingOf` -> the names of the library to try, then the
                              ## name of the proc in it
    gone*: OrderedTable[string, bool]
                              ## procs that the newest version of the program does not
                              ## have; a value in memory can still lead to one
    moves*: seq[LiveMove]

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

proc bindingOf*(procName: string): string =
  ## Tells the external procs apart that hexer's `addLateBinding` binds: the part of the
  ## name that stands for the library and the name in it. Empty for any other proc.
  const Late = "`late"
  let i = procName.find(Late)
  if i < 0: return ""
  result = procName.substr(i + Late.len, procName.find('.', i) - 1)

proc coroOf*(name: string): string =
  ## What the source calls the proc that a frame or a state belongs to.
  name.substr(0, name.find('`') - 1)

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

proc splitNumber*(name: string; family: var string; number: var int): bool =
  ## `f.1.m` -> `f. .m` and 1: how many things called `f` come before it in its module.
  let last = name.rfind('.')
  if last <= 0: return false
  var first = name.rfind('.', 0, last - 1)
  var stop = last
  if last + 1 < name.len and name[last+1] in {'0'..'9'}:    # `main.0`: no module
    first = last
    stop = name.len
  if first < 0 or stop == first + 1 or stop - first > 9: return false
  number = 0
  for i in first + 1 ..< stop:
    if name[i] notin {'0'..'9'}: return false
    number = number * 10 + ord(name[i]) - ord('0')
  family = name.substr(0, first) & " " & name.substr(stop)
  result = true

proc numbered(family: string; number: int): string =
  let at = family.find(' ')
  family.substr(0, at - 1) & $number & family.substr(at + 1)

proc sameKind*(a, b: string): bool =
  ## Whether a call cannot tell the two signatures apart. The frame of a `.passive` proc
  ## has the number of the proc in its name, so there it does not count.
  const Frame = "`coro."
  if a == b: return true
  var i = 0
  var k = 0
  while i < a.len and k < b.len:
    if a[i] != b[k]: return false
    let isFrame = a.continuesWith(Frame, i) and b.continuesWith(Frame, k)
    inc i
    inc k
    if isFrame:
      while i + 1 < a.len and k + 1 < b.len and a[i] == b[k] and
          not (a[i] == '.' and a[i+1] in {'0'..'9'}):
        inc i
        inc k
      if i < a.len and k < b.len and a[i] == '.' and b[k] == '.':
        inc i
        inc k
        while i < a.len and a[i] in {'0'..'9'}: inc i
        while k < b.len and b[k] in {'0'..'9'}: inc k
  result = i == a.len and k == b.len

proc matchProcs*(old, new: LiveState; problems: var seq[string]): OrderedTable[string, string] =
  ## Procs with the same name in a module are told apart by a number, and so are procs
  ## without a name. One more in front of them moves all the numbers, and the number of a
  ## proc then belongs to another one. The running program can hold the address of any of
  ## them, so an old proc must lead to its own new version.
  ##
  ## Gives the procs in `new` that go by another name in the record: a proc keeps the name
  ## it had first. What is in a proc tells which one it is; those that changed are paired in
  ## their order, provided that there are as many as before.
  result = initOrderedTable[string, string]()
  var before = initOrderedTable[string, seq[string]]()
  var now = initOrderedTable[string, seq[string]]()
  var family = ""
  var number = 0
  for name in old.procs.keys:
    if not isCoroState(name) and splitNumber(name, family, number):
      before.mgetOrPut(family, @[]).add name
  for name in new.procs.keys:
    if not isCoroState(name) and splitNumber(name, family, number):
      now.mgetOrPut(family, @[]).add name
  for fam, names in now:
    let was = before.getOrDefault(fam)
    if was.len == 0 or (was.len == 1 and names.len == 1 and was[0] == names[0]): continue
    var partner = newSeq[string](names.len)
    var taken = newSeq[bool](was.len)
    # Unchanged ones, best under the same name; first those the program still had.
    for round in 0 .. 3:
      for i in 0 ..< names.len:
        let p = new.procs.getOrDefault(names[i])
        for k in 0 ..< was.len:
          if partner[i].len == 0 and not taken[k] and (round mod 2 == 1 or was[k] == names[i]) and
              old.gone.hasKey(was[k]) == (round >= 2):
            let o = old.procs.getOrDefault(was[k])
            if o.body == p.body and o.sig == p.sig:
              partner[i] = was[k]
              taken[k] = true
    # Then the changed ones, for each signature.
    for i in 0 ..< names.len:
      if partner[i].len > 0: continue
      let sig = new.procs.getOrDefault(names[i]).sig
      var mine: seq[int] = @[]
      var theirs: seq[int] = @[]
      for j in 0 ..< names.len:
        if partner[j].len == 0 and sameKind(new.procs.getOrDefault(names[j]).sig, sig): mine.add j
      for k in 0 ..< was.len:
        if not taken[k] and not old.gone.hasKey(was[k]) and
            sameKind(old.procs.getOrDefault(was[k]).sig, sig): theirs.add k
      if theirs.len == mine.len:
        for j in 0 ..< mine.len:
          partner[mine[j]] = was[theirs[j]]
          taken[theirs[j]] = true
      elif theirs.len > 0:
        let problem = "cannot tell which of the procs called `" & fam.substr(0, fam.find(' ') - 2) &
          "` is which: " & $theirs.len & " of them changed or went away, and " & $mine.len &
          " are new or changed. Add or remove one in a reload of its own"
        if problem notin problems: problems.add problem
    # What is left has another signature, or is new. A name that was in use is only taken
    # again if there never was a second proc it could have meant.
    for i in 0 ..< names.len:
      if partner[i].len > 0: continue
      for k in 0 ..< was.len:
        if partner[i].len == 0 and was[k] == names[i] and not taken[k] and
            (was.len == 1 or not sameKind(old.procs.getOrDefault(was[k]).sig,
                                          new.procs.getOrDefault(names[i]).sig)):
          partner[i] = was[k]
          taken[k] = true
    var used = was
    for i in 0 ..< names.len:
      if partner[i].len == 0:
        var name = names[i]
        var next = 0
        while name in used:
          name = numbered(fam, next)
          inc next
        partner[i] = name
        used.add name
      if partner[i] != names[i]: result[names[i]] = partner[i]

proc rename(text: string; names: OrderedTable[string, string]): string =
  ## `text`: names, or numbers and names like `12:name`, separated by blanks.
  result = ""
  var first = true
  for part in text.split(' '):
    if not first: result.add ' '
    first = false
    let at = part.find(':')
    let name = part.substr(at + 1)
    result.add part.substr(0, at)
    if names.hasKey(name): result.add names.getOrDefault(name)
    else: result.add name

proc renameProcs*(s: var LiveState; names: OrderedTable[string, string]) =
  ## Everywhere in the record that a proc is mentioned by name.
  if names.len == 0: return
  var procs = initOrderedTable[string, LiveProc]()
  for name, p in s.procs:
    var q = p
    let bar = p.uses.find('|')
    if bar >= 0: q.uses = p.uses.substr(0, bar) & rename(p.uses.substr(bar + 1), names)
    procs[rename(name, names)] = q
  s.procs = procs
  var classes = initOrderedTable[string, string]()
  for name, content in s.classes: classes[name] = rename(content, names)
  s.classes = classes

proc rendered*(t: Type): string =
  result = ""
  render(t, result)

proc number*(s: string): int =
  try: result = parseInt(s)
  except: quit "nifasm: malformed number in the live state: " & s

proc fieldsOf*(typ: string): seq[(string, int, string)] =
  ## Name, offset and type of the fields of a rendered object.
  result = @[]
  if not typ.startsWith("object{"): return
  var i = len("object{")
  while i < typ.len and typ[i] != '}':
    let start = i
    var depth = 0
    while i < typ.len and (depth > 0 or typ[i] notin {';', '}'}):
      if typ[i] in {'{', '(', '['}: inc depth
      elif typ[i] in {'}', ')', ']'}: dec depth
      inc i
    let at = typ.find('@', start)
    if at < 0: quit "nifasm: malformed type in the live state: " & typ
    let colon = typ.find(": ", at)
    result.add (typ.substr(start, at - 1), number(typ.substr(at + 1, colon - 1)),
                typ.substr(colon + 2, i - 1))
    if i < typ.len and typ[i] == ';': inc i, 2

proc convert(was: string; now: Type; fromOff, toOff: int; m: var LiveMove): bool =
  if rendered(now) == was:
    let size = asmSizeOf(now)
    if m.parts.len > 0 and m.parts[^1][0] + m.parts[^1][2] == fromOff and
       m.parts[^1][1] + m.parts[^1][2] == toOff:
      m.parts[^1][2] += size
    elif size > 0: m.parts.add (fromOff, toOff, size)
    return true
  if now.kind != ObjectT or not was.startsWith("object{"): return false
  var found = 0
  let old = fieldsOf(was)
  for i in 0 ..< now.fields.len:
    let field = $now.fields[i][0]
    var isNew = true
    for (name, off, typ) in old:
      if name == field:
        if not convert(typ, now.fields[i][1], fromOff + off, toOff + now.fields[i][2], m):
          return false
        isNew = false
        inc found
    if isNew: m.added.add field
  # A field that is gone may own memory, and there is no code to free it.
  result = found == old.len

proc moveOf*(name: string; was: LiveVar; now: Type; res: var LiveMove): bool =
  ## Whether a value of type `was.typ` can become one of type `now` by copying its
  ## fields to where they are now. New ones keep what the initializer put there.
  res = LiveMove(name: name, old: was.off)
  if not convert(was.typ, now, 0, 0, res): return false
  for (first, _, size) in res.parts: res.size = max(res.size, first + size)
  result = res.parts.len > 0

proc difference*(was, now: string): string =
  ## What to tell about a type that changed.
  if was.startsWith("object{") and now.startsWith("object{"):
    let old = fieldsOf(was)
    let new = fieldsOf(now)
    var parts: seq[string] = @[]
    for (name, _, typ) in new:
      var known = false
      for (name2, _, typ2) in old:
        if name == name2:
          known = true
          if typ != typ2: parts.add "field `" & name & "`: " & difference(typ2, typ)
      if not known: parts.add "field `" & name & "` is new"
    for (name, _, _) in old:
      var known = false
      for (name2, _, _) in new:
        if name == name2: known = true
      if not known: parts.add "field `" & name & "` is gone"
    if parts.len == 0: result = "its fields are in another order"
    else: result = parts.join(", ")
  else:
    result = "was " & was & ", now " & now

proc pointees*(typ: string; res: var OrderedTable[string, bool]) =
  ## The named types `typ` holds pointers to. What a proc takes is not held.
  var i: Natural = 0
  while i < typ.len:
    if typ.continuesWith("proc(", i):
      for part in ["(", " result(", " clobber("]:
        let at = typ.find(part, i)
        if at < 0: return
        i = at + part.len
        var depth = 1
        while i < typ.len and depth > 0:
          if typ[i] == '(': inc depth
          elif typ[i] == ')': dec depth
          inc i
    elif typ.continuesWith("ptr ", i):
      i += 4
      let start = i
      while i < typ.len and typ[i] notin {';', '}', ']', ')', ' ', ','}: inc i
      res[typ.substr(start, i - 1)] = true
    else: inc i

type
  Digester* = object
    ## What needs to be found out only once per name and per tag. All decls it is used
    ## for share one pool of names and one of tags. A name with one dot is a proc's own.
    names: Table[SymId, tuple[own: bool, h: Hash]]
    tags: Table[int, Hash]
    own: Table[SymId, int]      ## the own names of the proc at hand
    loops*: seq[string]         ## its loops in the order of the text: what is before them

proc mix(d: var Digester; n: Cursor; h: var Hash) =
  h = h !& hash(ord(n.kind))
  case n.kind
  of TagLit:
    let t = int(n.cursorTagId)
    if not d.tags.hasKey(t): d.tags[t] = hash(n.tags.tagName(n.cursorTagId))
    if n.tags.tagName(n.cursorTagId) == "loop": d.loops.add $(!$h)
    h = h !& d.tags.getOrDefault(t)
    var k = n
    k.into:
      while k.hasMore:
        mix d, k, h
        skip k
    h = h !& hash(ord(ParRi))
  of Symbol, SymbolDef:
    let id = symId(n)
    if not d.names.hasKey(id):
      let s = symName(n)
      d.names[id] = (count(s, '.') == 1, hash(liveName(s)))
    let name = d.names.getOrDefault(id)
    if name.own or n.kind == SymbolDef or d.own.hasKey(id):
      let next = d.own.len
      h = h !& hash(d.own.mgetOrPut(id, next))
    else: h = h !& name.h
  of IntLit: h = h !& hash(intVal(n))
  of UIntLit: h = h !& hash(uintVal(n))
  of FloatLit:
    # cast: a conversion has no way to tell -0.0 from 0.0, and hash(float) does not either
    h = h !& hash(cast[uint64](floatVal(n)))
  of CharLit: h = h !& hash(charLit(n))
  of StrLit, Ident: h = h !& hash(strVal(n))
  of DotToken: discard "its kind is all there is"
  of ExtendedSuffix, LineInfoLit, UnknownToken, EofToken, ParLe, ParRi:
    quit "nifasm: unexpected token in a proc: " & $n.kind

proc bodyDigest*(d: var Digester; decl: Cursor): string =
  ## A digest of a proc's asm-NIF that is the same for the same code.
  ## Temporaries and labels are numbered module-wide, so an edit elsewhere in the
  ## module renumbers them: a proc's own names (one dot; a global's has two) are
  ## replaced by the order they first appear in. So is the name of the proc itself,
  ## see `matchProcs`. For instantiations (three dots) see `liveName`.
  d.own.clear
  d.loops.setLen 0
  var h: Hash = 0
  mix d, decl, h
  result = $(!$h)

proc mixUsed*(procs: OrderedTable[string, LiveProc]; names: string; h: var Hash;
              seen: var OrderedTable[string, bool]) =
  ## All the procs in `names` and those they use in turn.
  for part in names.split(' '):
    let name = part.substr(part.find(':') + 1)
    if procs.hasKey(name) and not seen.hasKey(name):
      seen[name] = true
      let p = procs.getOrDefault(name)
      h = h !& hash(p.body)
      mixUsed procs, p.uses.substr(p.uses.find('|') + 1), h, seen

proc save*(s: LiveState; path: string) =
  var f = open(path, fmWrite)
  defer: f.close()
  f.writeLine "live\t5"
  f.writeLine "bss\t" & $s.bssVaddr
  f.writeLine "tls\t" & $s.tlsBlockOff & "\t" & $s.tlsUsed & "\t" & $s.tlsEnd
  f.writeLine "next\t" & $s.textNext & "\t" & $s.dataNext
  for k, v in s.gvars: f.writeLine "g\t" & k & "\t" & $v.off & "\t" & v.typ & "\t" & v.binds
  for k, v in s.tvars: f.writeLine "t\t" & k & "\t" & $v.off & "\t" & v.typ
  for k, v in s.procs:
    var loops = ""
    for i, l in v.loops:
      if i > 0: loops.add ','
      loops.add $l.first & ":" & $l.size & ":" & $l.room & ":" & l.state
    f.writeLine "p\t" & k & "\t" & $v.vaddr & "\t" & $v.size & "\t" &
                v.body & "\t" & v.sig & "\t" & v.uses & "\t" & v.frame & "\t" & loops
  for k in s.casts.keys: f.writeLine "c\t" & k
  for k, v in s.classes: f.writeLine "m\t" & k & "\t" & v
  for k, v in s.started: f.writeLine "i\t" & k & "\t" & v
  for k in s.gone.keys: f.writeLine "o\t" & k
  for k, v in s.libs: f.writeLine "b\t" & k & "\t" & v.join("\t")
  for k, v in s.ranges: f.writeLine "r\t" & k & "\t" & v.join("\t")
  for k, v in s.types: f.writeLine "y\t" & k & "\t" & v
  for k, values in s.enums:
    for name, ord in values: f.writeLine "e\t" & k & "\t" & name & "\t" & $ord
  for k, v in s.externs: f.writeLine "x\t" & k & "\t" & $v

proc load*(path: string): LiveState =
  result = LiveState(enabled: true, patching: true, path: path)
  var versionSeen = false
  for line in lines(path):
    let c = line.split('\t')
    case c[0]
    of "live":
      if c[1] != "5": quit "nifasm: " & path & ": unknown live-state version " & c[1]
      versionSeen = true
    of "bss": result.bssVaddr = uint64(number(c[1]))
    of "tls":
      result.tlsBlockOff = number(c[1])
      result.tlsUsed = number(c[2])
      result.tlsEnd = number(c[3])
    of "next":
      result.textNext = uint64(number(c[1]))
      result.dataNext = number(c[2])
    of "g": result.gvars[c[1]] = LiveVar(off: number(c[2]), typ: c[3], binds: c[4])
    of "t": result.tvars[c[1]] = LiveVar(off: number(c[2]), typ: c[3])
    of "p":
      var p = LiveProc(vaddr: uint64(number(c[2])), size: number(c[3]), body: c[4],
                       sig: c[5], uses: c[6], frame: c[7])
      if c[8].len > 0:
        for l in c[8].split(','):
          let f = l.split(':')
          p.loops.add LiveLoop(first: number(f[0]), size: number(f[1]), room: number(f[2]), state: f[3])
      result.procs[c[1]] = p
    of "c": result.casts[c[1]] = true
    of "m": result.classes[c[1]] = c[2]
    of "i": result.started[c[1]] = c[2]
    of "o": result.gone[c[1]] = true
    of "b": result.libs[c[1]] = c[2 .. ^1]
    of "r": result.ranges[c[1]] = c[2 .. ^1]
    of "y": result.types[c[1]] = c[2]
    of "e": result.enums.mgetOrPut(c[1], initOrderedTable[string, int64]())[c[2]] = number(c[3])
    of "x": result.externs[c[1]] = uint64(number(c[2]))
    else: quit "nifasm: " & path & ": malformed live state: " & line
  if not versionSeen: quit "nifasm: " & path & ": not a live state"
