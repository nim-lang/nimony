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
## and the runner; `save` shows what is in it. A type is written like in asm-NIF, see
## `addType`.

import std / [tables, strutils, hashes, algorithm, syncio, os]
import "../../lib" / [symparser, nifcore, nifcoreparse]
import sem

include compat2   # canRaise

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
    typ*: Cursor              ## see `addType`
    binds*: string            ## the external proc whose address it holds, see `bindingOf`
  LiveUses* = object
    ## What a proc still gets to see, see `core/liveuses`. All positions are relative to it.
    loops*: seq[(int, int)]   ## where the outermost ones start and stop
    names*: seq[(int, string)]
                              ## the globals, types and procs, each after the position behind
                              ## the last instruction that mentions it
  FrameRow* = object
    at*: int                  ## from this byte of the proc on …
    cfaOff*: int              ## … its return address is at SP + this - 8; 0: not known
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
    sig*: Cursor              ## its type, see `addType`
    uses*: LiveUses
    frame*: seq[FrameRow]     ## see `image/framewalk`
    loops*: seq[LiveLoop]
  LiveMove* = object
    ## A global of the running program whose type got new fields.
    name*: string
    old*, now*: int           ## offsets like `LiveVar.off`
    size*: int                ## of the old value
    parts*: seq[(int, int, int)]   ## what to copy: from, to (within the value), bytes
    added*: seq[string]
    grown*: seq[string]       ## the arrays with more elements, "" is the global itself
    unset*: bool              ## it has no constant initial value: the new fields are zero
  LiveField* = object
    typ*: string              ## the name of its type, "" if it has none
    nozero*: string           ## why zero is no value of it, "" if it is one
  LiveFields* = object
    base*: string             ## the type it inherits from or is another name of
    fields*: OrderedTable[string, LiveField]
  LiveState* = object
    enabled*: bool            ## record the state (and emit the entry nops)
    patching*: bool           ## the tables describe a running program
    path*: string
    pool*: Pool               ## of the types, like `tags`
    tags*: TagPool
    bssVaddr*: uint64
    tlsBlockOff*: int
    tlsUsed*, tlsEnd*: int    ## the thread-local block: taken so far, and its size;
                              ## macOS: the next spare descriptor, and their end
    textNext*: uint64         ## where the next generation's code goes
    dataNext*: int            ## next free offset for a new global
    gvars*, tvars*: OrderedTable[string, LiveVar]
    procs*: OrderedTable[string, LiveProc]
    types*: OrderedTable[string, Cursor]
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
    classes*: OrderedTable[string, seq[string]]
                              ## the method table of a class -> what is in it
    started*: OrderedTable[string, string]
                              ## what the program has executed of the code that runs once:
                              ## a global -> digest of its initial value, the init proc of
                              ## a module -> digest of its body
    computed*: OrderedTable[string, seq[string]]
                              ## not in the record: a global that module-level code
                              ## assigns to -> what the value is made from
    ranges*: OrderedTable[string, seq[string]]
                              ## a global or a type -> what its type says about the values
                              ## and asm-NIF does not know: see `compareMarks`
    fields*: OrderedTable[string, LiveFields]
                              ## not in the record: a type -> what is in it; "" has the
                              ## variables
    libs*: OrderedTable[string, seq[string]]
                              ## a `bindingOf` -> the names of the library to try, then the
                              ## name of the proc in it
    gone*: OrderedTable[string, bool]
                              ## procs that the newest version of the program does not
                              ## have; a value in memory can still lead to one
    moves*: seq[LiveMove]
    tables*: seq[(string, uint64)]
                              ## the method tables of all generations: the name in
                              ## `classes` and the address. An object keeps pointing
                              ## to the one that was current when it was made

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

template node*(b: var TokenBuf; tag: string; body: untyped) =
  b.buildTree(b.tags.registerTag(tag)):
    body

proc addInts*(b: var TokenBuf; tag: string; numbers: openArray[int]) =
  b.node tag:
    for x in numbers: b.addIntLit x

proc isNode*(n: Cursor; tag: string): bool =
  not cursorIsNil(n) and n.kind == TagLit and n.tags.tagName(n.cursorTagId) == tag

proc addText*(b: var TokenBuf; s: string) =
  if s.len == 0: b.addDotToken
  else: b.addStrLit s

proc addName*(b: var TokenBuf; s: string) =
  ## What an external thing is called need not be a symbol in NIF.
  if s.find('.') > 0 and s[s.len-1] != '.': b.addSymUse s
  else: b.addText s

proc malformed*() {.noreturn.} =
  quit "nifasm: malformed live state or patch"

proc takeText*(n: var Cursor): string =
  ## What `addText` or `addName` wrote.
  result = ""
  if not n.hasMore: malformed()
  case n.kind
  of Symbol: result = symName(n)
  of StrLit: result = strVal(n)
  of DotToken: discard
  else: malformed()
  skip n

proc takeInt*(n: var Cursor): int =
  if not n.hasMore or n.kind != IntLit: malformed()
  result = int(intVal(n))
  skip n

proc takeTexts*(n: var Cursor): seq[string] =
  ## All there are from here on.
  result = @[]
  while n.hasMore: result.add takeText(n)

proc addType(b: var TokenBuf; t: Type) =
  ## `t` structurally, stopping at NAMED pointees: those are compared
  ## on their own (`LiveState.types`), which also ends every recursion. No
  ## pointee is an alias or a `distinct`: nimony has replaced those by the type
  ## they stand for. Unlike in asm-NIF, a field comes with its offset and a register is
  ## a number.
  if t == nil:
    b.addDotToken
    return
  case t.kind
  of ErrorT: b.addInts "err", []
  of VoidT: b.addInts "void", []
  of BoolT: b.addInts "bool", []
  of NilT: b.addInts "nil", []
  of IntT: b.addInts "i", [t.bits]
  of UIntT: b.addInts "u", [t.bits]
  of FloatT: b.addInts "f", [t.bits]
  of IntLitT: b.addInts "lit", []
  of PtrT, AptrT:
    b.node(if t.kind == PtrT: "ptr" else: "aptr"):
      if t.baseName.len > 0: b.addName liveName(t.baseName)
      else: addType b, t.base
  of ArrayT:
    b.node "array":
      addType b, t.elem
      b.addIntLit t.len
  of ObjectT, UnionT:
    b.node(if t.kind == ObjectT: "object" else: "union"):
      for i in 0 ..< t.fields.len:
        b.node "fld":
          b.addName $t.fields[i][0]
          b.addIntLit t.fields[i][2]
          addType b, t.fields[i][1]
  of RegisterT: b.addInts "reg", [t.regBits]
  of StackOffT:
    b.node "s": addType b, t.offType
  of ProcT:
    template list(title: string; xs: seq[Param]) =
      b.node title:
        for i in 0 ..< xs.len:
          b.node "param":
            b.node "regs":
              if xs[i].regs.len == 0: b.addIntLit ord(xs[i].reg)
              for k in 0 ..< xs[i].regs.len: b.addIntLit ord(xs[i].regs[k])
            addType b, xs[i].typ
    b.node "proctype":
      list "params", t.params
      list "result", t.results
      # What a call destroys is part of the contract too: the old callers were
      # compiled against the old list.
      b.node(if t.hasClobberDecl: "clobber" else: "noclobber"):
        let clobbers = t.clobbers
        for r in clobbers: b.addIntLit ord(r)

proc typeTree*(t: Type; pool: Pool; tags: TagPool): Cursor =
  var b = createTokenBuf(16, pool, tags)
  addType b, t
  result = beginRead(b)

proc inOneLine*(n: Cursor): string =
  ## For the user.
  result = ""
  for part in toString(n, includeLineInfo = false).splitWhitespace:
    if result.len > 0: result.add ' '
    result.add part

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

proc inSourceOrder*(procs: OrderedTable[string, LiveProc]): OrderedTable[string, LiveProc] =
  ## Those with the same name by their numbers. `matchProcs` relies on this order, and the
  ## record keeps it when a proc goes by an older name than its number tells.
  var families = initTable[string, seq[(int, string)]]()
  var family = ""
  var number = 0
  for name in procs.keys:
    if splitNumber(name, family, number): families.mgetOrPut(family, @[]).add (number, name)
  result = initOrderedTable[string, LiveProc]()
  for name, p in procs:
    if not splitNumber(name, family, number): result[name] = p
    elif not result.hasKey(name):
      var members = families.getOrDefault(family)
      members.sort(proc (a, b: (int, string)): int = a[0] - b[0])
      for (_, member) in members: result[member] = procs.getOrDefault(member)

proc numbered(family: string; number: int): string =
  let at = family.find(' ')
  family.substr(0, at - 1) & $number & family.substr(at + 1)

proc isSameFrame(a, b: string): bool =
  ## The frame of a `.passive` proc has the number of the proc in its name. Whether two
  ## names are the same but for that.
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

proc sameTree(a, b: Cursor; anyFrame: bool): bool =
  if cursorIsNil(a) or cursorIsNil(b): return cursorIsNil(a) and cursorIsNil(b)
  if a.kind != b.kind: return false
  result = true
  case a.kind
  of TagLit:
    if a.tags.tagName(a.cursorTagId) != b.tags.tagName(b.cursorTagId): return false
    var x = sub(a)
    var y = sub(b)
    while x.hasMore and y.hasMore:
      if not sameTree(x, y, anyFrame): return false
      skip x
      skip y
    result = not x.hasMore and not y.hasMore
  of Symbol:
    let x = symName(a)
    let y = symName(b)
    result = x == y or (anyFrame and isSameFrame(x, y))
  of StrLit: result = strVal(a) == strVal(b)
  of IntLit: result = intVal(a) == intVal(b)
  of DotToken: discard
  else: malformed()

proc sameType*(a, b: Cursor): bool = sameTree(a, b, anyFrame = false)

proc sameKind*(a, b: Cursor): bool =
  ## Whether a call cannot tell the two signatures apart.
  sameTree(a, b, anyFrame = true)

proc sameBesidesSelf(a, b: Cursor): bool =
  ## Whether the signatures of two methods differ at most in the class of the object
  ## they are called on, which is passed as a pointer. So a call of the one can be
  ## given to the other.
  var x = sub(a)
  var y = sub(b)
  var params = sub(x)
  var others = sub(y)
  var first = true
  while params.hasMore and others.hasMore:
    if first:
      var p = sub(params)
      var q = sub(others)
      if not sameType(p, q): return false             # the registers
      skip p
      skip q
      if not isNode(p, "ptr") or not isNode(q, "ptr"): return false
      first = false
    elif not sameType(params, others): return false
    skip params
    skip others
  result = not params.hasMore and not others.hasMore
  skip x
  skip y
  while result and x.hasMore and y.hasMore:
    result = sameType(x, y)
    skip x
    skip y
  result = result and not x.hasMore and not y.hasMore

proc methodsStart*(table: seq[string]): int =
  ## Where the methods begin in what `classes` has of a `vt` table, 0 if it is none.
  result = table.find("mt.0") + 1

proc sameSlot*(old, new: LiveState; was, now: string): bool =
  ## Whether a call that a slot of a method table leads to the proc `was` comes to `now`
  ## without a change of the slot. The name is not enough: an override that is new can have
  ## the number of one that is gone, and a proc of another type gets no jump from the old one.
  result = was == now
  if result and old.procs.hasKey(was) and new.procs.hasKey(now):
    result = sameType(old.procs.getOrQuit(was).sig, new.procs.getOrQuit(now).sig)

proc sameSlots*(old, new: LiveState; was, now: seq[string]): bool =
  ## Whether two versions of a method table differ at most in which proc a slot has for
  ## the same method, as when a class starts or stops to override one.
  let first = methodsStart(was)
  if first == 0 or was.len != now.len: return was == now
  result = true
  for i in 0 ..< was.len:
    if not sameSlot(old, new, was[i], now[i]):
      if i < first or not old.procs.hasKey(was[i]) or not new.procs.hasKey(now[i]) or
         was[i].substr(0, was[i].find('.')) != now[i].substr(0, now[i].find('.')) or
         not sameBesidesSelf(old.procs.getOrQuit(was[i]).sig, new.procs.getOrQuit(now[i]).sig):
        return false

proc isStill*(now: Type; was: Cursor): bool =
  sameType(typeTree(now, was.pool, was.tags), was)

proc mentions*(typ: Cursor; name: string): bool =
  result = false
  if cursorIsNil(typ): return
  if typ.kind == Symbol: result = symName(typ) == name
  elif typ.kind == TagLit:
    var n = sub(typ)
    while n.hasMore:
      if mentions(n, name): return true
      skip n

proc matchProcs*(old, new: LiveState; problems, notes: var seq[string]): OrderedTable[string, string] =
  ## Procs with the same name in a module are told apart by a number, and so are procs
  ## without a name. One more in front of them moves all the numbers, and the number of a
  ## proc then belongs to another one. The running program can hold the address of any of
  ## them, so an old proc must lead to its own new version.
  ##
  ## Gives the procs in `new` that go by another name in the record: a proc keeps the name
  ## it had first. What is in a proc tells which one it is; those that changed are paired in
  ## the order of the source, provided that there are as many as before. Of several with the
  ## same content nobody knows which one an address was taken of; `notes` tells about a new one.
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
            if o.body == p.body and sameType(o.sig, p.sig):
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
        let p = new.procs.getOrDefault(names[i])
        for k in 0 ..< was.len:
          let o = old.procs.getOrDefault(was[k])
          if o.body == p.body and sameType(o.sig, p.sig):
            notes.add "proc `" & name & "` has the same content as `" & was[k] & "`: an address that the " &
                      "program already has stays with the latter, also when only the other one changes"
            break
      if partner[i] != names[i]: result[names[i]] = partner[i]

proc renameProcs*(s: var LiveState; names: OrderedTable[string, string]) =
  ## Everywhere in the record that a proc is mentioned by name.
  if names.len == 0: return
  var procs = initOrderedTable[string, LiveProc]()
  for name, p in s.procs:
    var q = p
    for i in 0 ..< q.uses.names.len:
      q.uses.names[i][1] = names.getOrDefault(q.uses.names[i][1], q.uses.names[i][1])
    procs[names.getOrDefault(name, name)] = q
  s.procs = procs
  for content in s.classes.mvalues:
    for i in 0 ..< content.len: content[i] = names.getOrDefault(content[i], content[i])

proc fieldsOf*(typ: Cursor): seq[(string, int, Cursor)] =
  ## Name, offset and type of the fields of an object.
  result = @[]
  if not isNode(typ, "object"): return
  var n = sub(typ)
  while n.hasMore:
    if not isNode(n, "fld"): malformed()
    var f = sub(n)
    let name = takeText(f)
    let off = takeInt(f)
    result.add (name, off, f)
    skip n

proc shown*(field: string): string =
  ## `i.0/leaf.0` is `leaf.0` within `i.0`.
  field.substr(field.rfind('/') + 1)

proc sharesPlace*(typ: Cursor): bool =
  ## Whether some of its fields lie over each other, as those of the branches of a `case`.
  result = false
  var last = -1
  for (_, off, t) in fieldsOf(typ):
    if off <= last or sharesPlace(t): return true
    last = off

proc overlap(a, sizeA, b, sizeB: int): bool = a < b + sizeB and b < a + sizeA

proc isClear(parts: seq[(int, int, int)]; fresh: seq[(int, int)]): bool =
  ## Which branch of a `case` is in use is not in the record, so its fields are copied
  ## whether they are or not. That is right if what lies over each other goes to the same
  ## place, and nothing else is there.
  result = true
  for i in 0 ..< parts.len:
    let (a, a2, size) = parts[i]
    for k in 0 ..< i:
      let (b, b2, size2) = parts[k]
      if a2 - a != b2 - b and (overlap(a, size, b, size2) or overlap(a2, size, b2, size2)): return false
    for (b2, size2) in fresh:
      if overlap(a2, size, b2, size2): return false

proc addPart(m: var LiveMove; fromOff, toOff, size: int) =
  if m.parts.len > 0 and m.parts[^1][0] + m.parts[^1][2] == fromOff and
     m.parts[^1][1] + m.parts[^1][2] == toOff:
    m.parts[^1][2] += size
  elif size > 0: m.parts.add (fromOff, toOff, size)

proc convert(was: Cursor; now: Type; fromOff, toOff: int; m: var LiveMove; fresh: var seq[(int, int)];
             within = ""): bool =
  if isStill(now, was):
    addPart m, fromOff, toOff, asmSizeOf(now)
    return true
  if now.kind == ArrayT and isNode(was, "array"):
    # It may get longer. Where its index starts is not known here, see `compareMarks`.
    var n = sub(was)
    let elem = n
    skip n
    let len = takeInt(n)
    if now.len <= len or not isStill(now.elem, elem): return false
    let size = len * asmSizeOf(now.elem)
    addPart m, fromOff, toOff, size
    fresh.add (toOff + size, asmSizeOf(now) - size)
    m.grown.add within.substr(0, within.len - 2)
    return true
  if now.kind != ObjectT or not isNode(was, "object"): return false
  var found = 0
  let old = fieldsOf(was)
  for i in 0 ..< now.fields.len:
    let field = $now.fields[i][0]
    var isNew = true
    for (name, off, typ) in old:
      if name == field:
        if not convert(typ, now.fields[i][1], fromOff + off, toOff + now.fields[i][2], m, fresh,
                       within & field & "/"):
          return false
        isNew = false
        inc found
    if isNew:
      m.added.add within & field
      fresh.add (toOff + now.fields[i][2], asmSizeOf(now.fields[i][1]))
  # A field that is gone may own memory, and there is no code to free it.
  result = found == old.len

proc whyNoZero*(s: LiveState; typ, path: string): string =
  ## Why zero is no value of the field that `path` leads to from `typ`, "" if it is one.
  var typ = typ
  result = ""
  for part in path.split('/'):
    var found = false
    var guard = 0
    while not found:
      if not s.fields.hasKey(typ) or guard > 100: return "its type is not known"
      let t = s.fields.getOrDefault(typ)
      if t.fields.hasKey(part):
        let f = t.fields.getOrDefault(part)
        result = f.nozero
        typ = f.typ
        found = true
      else: typ = t.base
      inc guard

type
  MarkChange* = object
    where*: string            ## the declaration and the way to it from there
    was*, now*: string
    called*: bool             ## only what a proc takes or returns

proc marksOf(ranges: OrderedTable[string, seq[string]]; name: string): OrderedTable[string, string] =
  result = initOrderedTable[string, string]()
  if ranges.hasKey(name):
    for entry in ranges.getOrDefault(name):
      let i = entry.find(' ')
      result[entry.substr(0, i - 1)] = entry.substr(i + 1)

proc expand(m: var OrderedTable[string, string]; other: OrderedTable[string, string];
            ranges: OrderedTable[string, seq[string]]): bool =
  ## Put what is in a named type where `m` has the name and `other` has something else.
  result = false
  var res = initOrderedTable[string, string]()
  for path, mark in m:
    var inside = false
    if mark.startsWith("=") and not other.getOrDefault(path).startsWith("="):
      for p in other.keys:
        if p.startsWith(path): inside = true
    if inside:
      result = true
      for p, k in marksOf(ranges, mark.substr(1)): res[path & p] = k
    else: res[path] = mark
  m = res

proc setStart(ranges: OrderedTable[string, seq[string]]; mark: string): string =
  ## The value of bit 0 of a set whose elements have this mark: 0 or the lowest one, see
  ## `bitsetOffset` of nimsem. "?" if that is not known.
  var mark = mark
  for _ in 0 ..< 100:
    if not mark.startsWith("="): break
    mark = marksOf(ranges, mark.substr(1)).getOrDefault("")
  if mark.startsWith("enum "):
    result = "0"
    for ordinal in mark.substr(5).split(' '):
      # of two negative numbers the longer one is the lower one
      if ordinal.startsWith("-") and
          (ordinal.len > result.len or (ordinal.len == result.len and ordinal > result)): result = ordinal
  elif mark.find("..") > 0:
    result = mark.substr(0, mark.find("..") - 1)
    if not result.startsWith("-"): result = "0"
  else: result = "?"

proc compareMarks*(old, new: OrderedTable[string, seq[string]]; a, b: string;
                   seen: var OrderedTable[string, bool]; res: var seq[MarkChange]; called = false) =
  ## Where the types `a` of the old version and `b` of the new one allow other values. Each
  ## entry of `ranges` is the way to a part of the type and what is there: the bounds of a
  ## range, `enum` and the ordinals it has, `any` for a plain integer, whether a pointer may
  ## be `nil` or is `notnil`, `distinct` and the name of such a type, `from` and the first
  ## index of an array, or `=` and the name of a type, which has entries of its own. The
  ## elements of a set are at `{`.
  ## Parts only one of them has are not looked at.
  let pair = a & " " & b & " " & $called
  if seen.hasKey(pair): return
  seen[pair] = true
  var was = marksOf(old, a)
  var now = marksOf(new, b)
  # A type refers to itself by way of a pointer only, so this ends unless there is another
  # name on both sides all the time.
  for _ in 0 ..< 8:
    let more = expand(was, now, old)
    if not expand(now, was, new) and not more: break
  for path, mark in now:
    let before = was.getOrDefault(path)
    if before.len > 0 and path.endsWith("/{"):
      # The same name counts, too: the set changes with the type of its elements.
      let first = setStart(old, before)
      let next = setStart(new, mark)
      if first != next:
        res.add MarkChange(where: path, was: "bits " & first, now: "bits " & next, called: called or '(' in path)
    if before.len == 0 or before == mark: continue
    if mark.startsWith("=") and before.startsWith("="):
      # The same name is compared where it is declared.
      let first = res.len
      compareMarks old, new, before.substr(1), mark.substr(1), seen, res, called or '(' in path
      for i in first ..< res.len: res[i].where = path & res[i].where
    elif mark != "any":
      res.add MarkChange(where: path, was: before, now: mark, called: called or '(' in path)

proc lostOrdinal*(c: MarkChange): string =
  ## A value of the old type that the enum which is there now does not have, "" if it has all.
  result = ""
  if c.now.startsWith("enum ") and not c.called:
    if not c.was.startsWith("enum "): return "any number"
    let now = c.now.split(' ')
    for ordinal in c.was.split(' '):
      if ordinal notin now: return ordinal

proc moveOf*(name: string; was: LiveVar; now: Type; res: var LiveMove): bool =
  ## Whether a value of type `was.typ` can become one of type `now` by copying its
  ## fields to where they are now. New ones keep what the initializer put there.
  res = LiveMove(name: name, old: was.off)
  var fresh: seq[(int, int)] = @[]
  if not convert(was.typ, now, 0, 0, res, fresh) or not isClear(res.parts, fresh): return false
  for (first, _, size) in res.parts: res.size = max(res.size, first + size)
  result = res.parts.len > 0

proc difference*(was, now: Cursor): string =
  ## What to tell about a type that changed.
  if isNode(was, "object") and isNode(now, "object"):
    let old = fieldsOf(was)
    let new = fieldsOf(now)
    var parts: seq[string] = @[]
    for (name, _, typ) in new:
      var known = false
      for (name2, _, typ2) in old:
        if name == name2:
          known = true
          if not sameType(typ, typ2): parts.add "field `" & name & "`: " & difference(typ2, typ)
      if not known: parts.add "field `" & name & "` is new"
    for (name, _, _) in old:
      var known = false
      for (name2, _, _) in new:
        if name == name2: known = true
      if not known: parts.add "field `" & name & "` is gone"
    if parts.len == 0: result = "its fields are in another order"
    else: result = parts.join(", ")
  else:
    result = "was " & inOneLine(was) & ", now " & inOneLine(now)

proc pointees*(typ: Cursor; res: var OrderedTable[string, bool]) =
  ## The named types `typ` holds pointers to. What a proc takes is not held.
  if cursorIsNil(typ) or typ.kind != TagLit or isNode(typ, "proctype"): return
  let isPtr = isNode(typ, "ptr") or isNode(typ, "aptr")
  var n = sub(typ)
  while n.hasMore:
    if isPtr and n.kind == Symbol: res[symName(n)] = true
    else: pointees n, res
    skip n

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

proc mixUsed*(procs: OrderedTable[string, LiveProc]; name: string; h: var Hash;
              seen: var OrderedTable[string, bool]) =
  ## The proc `name`, if it is one, and those it uses in turn.
  if procs.hasKey(name) and not seen.hasKeyOrPut(name, true):
    let p = procs.getOrDefault(name)
    h = h !& hash(p.body)
    for (_, used) in p.uses.names: mixUsed procs, used, h, seen

proc addUses*(b: var TokenBuf; u: LiveUses) =
  b.node "uses":
    for (start, stop) in u.loops:
      b.addInts "loop", [start, stop]
    for (stop, name) in u.names:
      b.node "use":
        b.addIntLit stop
        b.addName name

proc takeUses*(n: var Cursor): LiveUses =
  result = LiveUses()
  if not n.hasMore or not isNode(n, "uses"): malformed()
  n.loopInto:
    var u = sub(n)
    let pos = takeInt(u)
    if isNode(n, "loop"): result.loops.add (pos, takeInt(u))
    elif isNode(n, "use"): result.names.add (pos, takeText(u))
    else: malformed()
    skip n

proc addFrame*(b: var TokenBuf; rows: seq[FrameRow]) =
  b.node "frame":
    for r in rows:
      b.addInts "at", [r.at, r.cfaOff]

proc takeFrame*(n: var Cursor): seq[FrameRow] =
  result = @[]
  if not n.hasMore or not isNode(n, "frame"): malformed()
  n.loopInto:
    if not isNode(n, "at"): malformed()
    var r = sub(n)
    let at = takeInt(r)
    result.add FrameRow(at: at, cfaOff: takeInt(r))
    skip n

proc writeNif*(b: var TokenBuf; path: string) {.canRaise.} =
  let text = "(.nif27)\n" & toString(b, includeLineInfo = false) & "\n"
  writeFile path, text
  # On a full disk the end can be missing without an error: it is written when the file is
  # closed. The runner would trust the file, and end together with the program.
  if getFileSize(path) != int64(text.len): quit "nifasm: cannot write all of " & path

const LiveVersion = 8

proc addTree(b: var TokenBuf; typ: Cursor) =
  if cursorIsNil(typ): b.addDotToken
  else: b.addSubtree typ

proc save*(s: LiveState; path: string) {.canRaise.} =
  var b = createTokenBuf(1000, s.pool, s.tags)
  template entry(tag, name: string; body: untyped) =
    b.node tag:
      b.addName name
      body
  b.node "stmts":
    b.addInts "live", [LiveVersion]
    b.addInts "bss", [int(s.bssVaddr)]
    b.addInts "tls", [s.tlsBlockOff, s.tlsUsed, s.tlsEnd]
    b.addInts "next", [int(s.textNext), s.dataNext]
    for k, v in s.gvars:
      entry "gvar", k:
        b.addIntLit v.off
        b.addTree v.typ
        b.addText v.binds
    for k, v in s.tvars:
      entry "tvar", k:
        b.addIntLit v.off
        b.addTree v.typ
    for k, v in s.procs:
      entry "proc", k:
        b.addIntLit int64(v.vaddr)
        b.addIntLit v.size
        b.addText v.body
        b.addTree v.sig
        b.addUses v.uses
        b.addFrame v.frame
        for l in v.loops:
          b.node "loop":
            b.addIntLit l.first
            b.addIntLit l.size
            b.addIntLit l.room
            b.addText l.state
    for k in s.casts.keys:
      entry "cast", k: discard
    for k, v in s.classes:
      entry "class", k:
        for x in v: b.addName x
    for k, v in s.started:
      entry "started", k: b.addText v
    for k in s.gone.keys:
      entry "gone", k: discard
    for k, v in s.libs:
      entry "library", k:
        for x in v: b.addText x
    for k, v in s.ranges:
      entry "range", k:
        for x in v: b.addText x
    for k, v in s.types:
      entry "type", k: b.addTree v
    for k, values in s.enums:
      entry "enum", k:
        for name, ord in values:
          b.node "efld":
            b.addName name
            b.addIntLit ord
    for k, v in s.externs:
      entry "extern", k: b.addIntLit int64(v)
    for (k, v) in s.tables:
      entry "table", k: b.addIntLit int64(v)
  writeNif b, path

proc load*(path: string): LiveState =
  var b = parseFromFile(path)
  result = LiveState(enabled: true, patching: true, path: path, pool: b.pool, tags: b.tags)
  var n = beginRead(b)
  if not n.hasMore or not isNode(n, "stmts"): quit "nifasm: " & path & ": not a live state"
  n = sub(n)
  if not n.hasMore or not isNode(n, "live"): quit "nifasm: " & path & ": not a live state"
  var version = sub(n)
  let v = takeInt(version)
  if v != LiveVersion: quit "nifasm: " & path & ": unknown live-state version " & $v
  skip n
  while n.hasMore:
    if n.kind != TagLit: malformed()
    var c = sub(n)
    case n.tags.tagName(n.cursorTagId)
    of "bss": result.bssVaddr = uint64(takeInt(c))
    of "tls":
      result.tlsBlockOff = takeInt(c)
      result.tlsUsed = takeInt(c)
      result.tlsEnd = takeInt(c)
    of "next":
      result.textNext = uint64(takeInt(c))
      result.dataNext = takeInt(c)
    of "gvar":
      let name = takeText(c)
      var v = LiveVar(off: takeInt(c))
      v.typ = c
      skip c
      v.binds = takeText(c)
      result.gvars[name] = v
    of "tvar":
      let name = takeText(c)
      var v = LiveVar(off: takeInt(c))
      v.typ = c
      result.tvars[name] = v
    of "proc":
      let name = takeText(c)
      var p = LiveProc(vaddr: uint64(takeInt(c)))
      p.size = takeInt(c)
      p.body = takeText(c)
      p.sig = c
      skip c
      p.uses = takeUses(c)
      p.frame = takeFrame(c)
      while c.hasMore:
        if not isNode(c, "loop"): malformed()
        var f = sub(c)
        var l = LiveLoop(first: takeInt(f))
        l.size = takeInt(f)
        l.room = takeInt(f)
        l.state = takeText(f)
        p.loops.add l
        skip c
      result.procs[name] = p
    of "cast": result.casts[takeText(c)] = true
    of "class":
      let name = takeText(c)
      result.classes[name] = takeTexts(c)
    of "table":
      let name = takeText(c)
      result.tables.add (name, uint64(takeInt(c)))
    of "started":
      let name = takeText(c)
      result.started[name] = takeText(c)
    of "gone": result.gone[takeText(c)] = true
    of "library":
      let binding = takeText(c)
      result.libs[binding] = takeTexts(c)
    of "range":
      let name = takeText(c)
      result.ranges[name] = takeTexts(c)
    of "type":
      let name = takeText(c)
      result.types[name] = c
    of "enum":
      let name = takeText(c)
      var values = initOrderedTable[string, int64]()
      while c.hasMore:
        if not isNode(c, "efld"): malformed()
        var f = sub(c)
        let value = takeText(f)
        values[value] = int64(takeInt(f))
        skip c
      result.enums[name] = values
    of "extern":
      let name = takeText(c)
      result.externs[name] = uint64(takeInt(c))
    else: malformed()
    skip n
