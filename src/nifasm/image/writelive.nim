#
#           nifasm — the NIF assembler
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#

## The "execute" step's two outputs: the record of a program that is about to
## run (`recordLive`) and the patch that replaces its code while it runs
## (`writeLivePatch`). See `core/livestate`.
##
## Both are called by `writeElf` once every address is known, so a patch is laid
## out, relocated and relaxed by exactly the code that lays out an executable.
##
## A patch is NIF, too. In its `(stmts …)` there are:
##
##   (write vaddr "bytes")
##   (jump old new)        make the proc at `old` jump to `new`
##   (loop old size room new)
##                         a thread that comes to the start of the loop at `old`, which
##                         is `size` bytes long, goes on with the one at `new`; whoever is
##                         in the `room` bytes before it comes there, too
##   (version old size digest newdigest name uses passive frame)
##                         the version of a proc this patch supersedes; a call in
##                         progress runs on in the `size` bytes at `old` and may still
##                         see what `uses` says. Without a `newdigest` the program no
##                         longer has such a proc.
##                         `passive`: the `.passive` proc it is a state of, if any.
##                         `uses` and `frame` are those of the record
##   (move old size new name (part from to bytes)…)
##                         copy these parts of the `size` bytes of a global at `old` to
##                         `new`, provided that nobody uses the old place any more
##   (dataend vaddr)       the end of the globals before this patch
##   (changed name)        a type with another layout: provided that no proc in
##                         progress works with a value of the old one
##   (import vaddr name old)
##                         write the address of the dynamically linked `name`; it is
##                         also at `old` unless that is 0 (macOS)
##   (library "name"… "proc")
##                         the program will load `proc` from the first of these libraries
##                         that there is, and end if it cannot
##   (note "text")         worth telling the user, no reason to refuse

import std / [tables, sets, os, strutils, syncio, hashes]
import nifcore, nifcoreparse
import "../core" / [context, sem, livestate, gvarlayout, cursors, liveuses]
import dwarf, framewalk, writecommon

include compat2   # canRaise, getOrQuit

type
  LiveBytes* = object
    vaddr*: uint64
    data*: seq[byte]

proc collectCasts(n: Cursor; casts: var OrderedTable[string, bool]) =
  ## The types that every `cast` makes pointers to: the `T` of `cast[ptr T]` and of
  ## `cast[ptr ptr T]`.
  if n.kind != TagLit: return
  let isCast = n.isNode("cast")
  var k = n
  k.into:
    if isCast and k.hasMore:
      var found = initOrderedTable[string, bool]()
      pointees k, found
      for name in found.keys: casts[liveName(name)] = true
    while k.hasMore:
      collectCasts k, casts
      skip k

proc collectArgs(n: Cursor; res: var seq[string]) =
  ## The string literals that are passed to a proc.
  if n.kind != TagLit: return
  let isCall = n.isNode("call")
  var k = n
  k.into:
    while k.hasMore:
      if k.kind == StrLit:
        if isCall: res.add strVal(k)
      else: collectArgs k, res
      skip k

proc collectNames(n: Cursor; res: var seq[string]) =
  ## The symbols and numbers in `n`.
  case n.kind
  of TagLit:
    var k = n
    k.into:
      while k.hasMore:
        collectNames k, res
        skip k
  of Symbol: res.add liveName(symName(n))
  of IntLit: res.add $getInt(n)
  of UIntLit: res.add $uintVal(n)
  else: discard

proc collectComputed(n: Cursor; res: var OrderedTable[string, seq[string]]) =
  ## `(asgn global value)` in the code that runs once.
  if n.kind != TagLit: return
  if n.isNode("asgn"):
    var k = n.childCursor
    if k.kind == Symbol:
      let name = liveName(symName(k))
      skip k
      collectNames k, res.mgetOrPut(name, @[])
    return
  var k = n
  k.into:
    while k.hasMore:
      collectComputed k, res
      skip k

proc boundText(n: Cursor): string =
  case n.kind
  of IntLit: $getInt(n)
  of UIntLit: $uintVal(n)
  of FloatLit: $hash(floatVal(n))
  of CharLit: $ord(charLit(n))
  else:
    var names: seq[string] = @[]
    collectNames n, names
    names.join(",")

proc nilMark(n: Cursor): string =
  if n.isNode("notnil"): "notnil"
  elif n.isNode("nil") or n.isNode("unchecked"): "nil"
  else: ""

proc collectMarks(n: Cursor; path: string; res: var seq[string]) =
  ## The entries of `LiveState.ranges` for the type `n`.
  if n.kind == Symbol: res.add path & " =" & liveName(symName(n))
  if n.kind != TagLit: return
  var k = n
  if n.isNode("enum") or n.isNode("onum") or n.isNode("anum"):
    var ordinals = "enum"
    k.into:
      while k.hasMore:
        if k.isNode("efld"):
          var f = k.childCursor
          for _ in 0 ..< 4: skip f              # name, export marker, pragmas, type
          ordinals.add " " & boundText(f.childCursor)
        skip k
    res.add path & " " & ordinals
  elif n.isNode("i") or n.isNode("u"): res.add path & " any"
  elif n.isNode("rangetype"):
    k.into:
      skip k                                    # the base type
      var bounds: seq[string] = @[]
      while k.hasMore:
        bounds.add boundText(k)
        skip k
      res.add path & " " & bounds.join("..")
  elif n.isNode("fld") or n.isNode("gfld"):
    k = n.childCursor
    let name = symName(k)
    skip k                                      # name
    skip k                                      # export marker
    skip k                                      # pragmas
    collectMarks k, path & "/" & name, res
  elif n.isNode("proctype") or n.isNode("itertype"):
    k.into:
      let mark = nilMark(k)
      if mark.len > 0: res.add path & " " & mark
      skip k
      if k.isNode("params"):
        var i = 0
        var p = k
        p.into:
          while p.hasMore:
            var t = p.childCursor
            for _ in 0 ..< 3: skip t            # name, export marker, pragmas
            collectMarks t, path & "/(" & $i, res
            inc i
            skip p
      skip k
      collectMarks k, path & "/()", res         # what it returns
      while k.hasMore: skip k
  elif n.isNode("distinct"): collectMarks n.childCursor, path, res
  elif n.isNode("set"):
    k = n.childCursor
    if k.isNode("i"): res.add path & "/{ any"
    elif k.isNode("u") or k.isNode("c") or k.isNode("bool"): res.add path & "/{ 0.."
    else: collectMarks k, path & "/{", res
  elif n.isNode("array"):
    k.into:
      collectMarks k, path & "/0", res
      skip k
      if k.isNode("rangetype"):                 # nimsem always makes one of the index
        var first = k.childCursor
        skip first                              # the base type
        res.add path & "/[ from " & boundText(first)
      while k.hasMore: skip k
  elif n.isNode("object") or n.isNode("case") or n.isNode("of") or n.isNode("else") or n.isNode("stmts"):
    # The fields in the branches of an object are its fields, too.
    k.into:
      if n.isNode("object"):
        collectMarks k, path & "/0", res        # what it inherits from
        skip k
      while k.hasMore:
        if k.isNode("fld") or k.isNode("gfld") or k.isNode("case") or k.isNode("of") or k.isNode("else") or k.isNode("stmts"):
          collectMarks k, path, res
        skip k
  else:
    var i = 0
    k.into:
      while k.hasMore:
        let mark = nilMark(k)
        if mark.len > 0: res.add path & " " & mark
        else: collectMarks k, path & "/" & $i, res
        inc i
        skip k

proc collectRanges(n: Cursor; res: var OrderedTable[string, seq[string]]) =
  ## Of all the types and variables that are declared in `n`.
  if n.kind != TagLit: return
  var k = n
  let isType = n.isNode("type")
  if isType or n.isNode("gvar") or n.isNode("glet") or n.isNode("tvar") or n.isNode("tlet"):
    k = n.childCursor
    let name = liveName(symName(k))
    skip k                                      # name
    skip k                                      # export marker
    if isType: skip k                           # generic parameters
    skip k                                      # pragmas
    var marks: seq[string] = @[]
    if k.isNode("distinct"): marks.add "/~ distinct " & name
    collectMarks k, "", marks
    if marks.len > 0: res[name] = marks
  else:
    k.into:
      while k.hasMore:
        collectRanges k, res
        skip k

proc collectRanges(path: string; res: var OrderedTable[string, seq[string]]) =
  ## Leng has no ranges any more and does not know which pointers may be nil, only what sem
  ## wrote has that. The modules of the standard library are in a cache of their own; they
  ## do not change.
  if not fileExists(path): return
  var buf = parseFromFile(path)
  var n = beginRead(buf)
  if n.isNode("stmts"): collectRanges n, res

proc noZero(pragmas: Cursor): string =
  ## What hexer's `addNoZero` says about a field or a variable.
  result = ""
  if pragmas.kind == TagLit:
    var k = pragmas
    k.into:
      while k.hasMore:
        if k.isNode("nozero"): result = strVal(k.childCursor)
        skip k

proc collectFields(n: Cursor; res: var LiveFields) =
  ## Of the object `n` and its branches. A field is `(fld name pragmas type)`, a variable
  ## `(gvar name pragmas type value)`.
  if n.kind != TagLit: return
  if n.isNode("fld") or n.isNode("gvar"):
    var k = n.childCursor
    let name = symName(k)
    skip k
    let why = noZero(k)
    skip k
    res.fields[if n.isNode("fld"): name else: liveName(name)] =
      LiveField(typ: if k.kind == Symbol: liveName(symName(k)) else: "", nozero: why)
  else:
    var k = n
    k.into:
      while k.hasMore:
        collectFields k, res
        skip k

proc collectDecls(a: GenContext; res: var LiveState; aliases: var HashSet[string]) =
  ## What asm-NIF no longer tells about the types: the values of the enums, which
  ## names are only another name of a type (an alias or a `distinct`), and what
  ## the source casts pointers to (arkham adds casts of its own).
  ##
  ## An enum is a plain integer in asm-NIF, yet a value stored by the running
  ## program changes its meaning when the enum is reordered. The names are still
  ## in the Leng files arkham read, which lie next to its output.
  for modname in a.modules.keys:
    let path = a.baseDir / (if modname == MainModuleName: a.thisModule else: modname) & ".c.nif"
    if not fileExists(path):
      quit "nifasm: --live-state needs " & path & " to know the program's enums"
    var buf = parseFromFile(path)
    var n = beginRead(buf)
    if not n.isNode("stmts"): quit "nifasm: " & path & ": expected (stmts)"
    collectRanges a.baseDir / ".." / ".." / (if modname == MainModuleName: a.thisModule else: modname) & ".s.nif", res.ranges
    n.into:
      while n.hasMore:
        if n.isNode("type"):
          var t = n.childCursor
          let name = liveName(symName(t))
          skip t                                # name
          skip t                                # pragmas
          var inside = LiveFields()
          if t.kind == Symbol: inside.base = liveName(symName(t))
          elif t.isNode("object") or t.isNode("union"):
            let first = t.childCursor
            if first.kind == Symbol: inside.base = liveName(symName(first))
            collectFields t, inside
          res.fields[name] = inside
          if t.isNode("enum"):
            var values = initOrderedTable[string, int64]()
            t.into:
              skip t                            # base type
              while t.hasMore:
                if t.isNode("efld"):
                  var f = t.childCursor
                  let value = symName(f)
                  skip f
                  if f.kind == IntLit: values[value] = getInt(f)
                skip t
            res.enums[name] = values
          elif t.kind == Symbol:
            aliases.incl name
        elif n.isNode("gvar"): collectFields n, res.fields.mgetOrPut("", LiveFields())
        elif n.isNode("proc"):
          collectCasts n, res.casts
          if symName(n.childCursor).startsWith("`ini."): collectComputed n, res.computed
          let binding = bindingOf(symName(n.childCursor))
          if binding.len > 0:
            # made by hexer's `addLateBinding`: the names to try, the pattern they are from,
            # the name of the proc
            var strings: seq[string] = @[]
            collectArgs n, strings
            if strings.len < 3: quit "nifasm: " & path & ": no library in " & symName(n.childCursor)
            strings.delete strings.len - 2
            res.libs[binding] = strings
        elif n.isNode("const"):
          # hexer's vtables_backend makes two for every class: "vt" has the methods, "dy"
          # the classes it inherits from.
          var t = n.childCursor
          let name = liveName(symName(t))
          if name.find("`vt.") >= 0 or name.find("`dy.") >= 0:
            skip t                              # name
            skip t                              # pragmas
            skip t                              # type
            var content: seq[string] = @[]
            if t.kind != DotToken: collectNames t, content
            if content.len > 0: res.classes[name] = content
        skip n

proc collectLive(a: var GenContext; labelPos: Table[int, int]; codeVaddr: uint64): LiveState =
  ## Everything named that this run placed.
  if a.live.pool == nil:
    a.live.pool = newPool()
    a.live.tags = newTagPool()
  result = LiveState(enabled: true, path: a.live.path, pool: a.live.pool, tags: a.live.tags,
                     bssVaddr: a.live.bssVaddr,
                     tlsBlockOff: a.tlsBlockSym.size,
                     tlsUsed: a.live.tlsUsed,
                     tlsEnd: if a.target.format == ImageFormat.MachO: a.live.tlsEnd
                             else: a.tlsOffset)
  template rendered(t: Type): Cursor = typeTree(t, result.pool, result.tags)
  var aliases = initHashSet[string]()
  collectDecls(a, result, aliases)
  var digester = Digester()
  var sizes = initTable[string, int]()
  var frames = initTable[string, seq[FrameRow]]()
  for p in a.unwind:
    sizes[liveName(p.name)] = p.stop - p.start
    frames[liveName(p.name)] = frameRows(p, dwarfArchOf(a.target))
  var loops = initTable[string, seq[int]]()
  for i in 0 ..< a.loops.len: loops.mgetOrPut(liveName(a.loops[i].owner), @[]).add i
  var syms = move a.rootScope.syms   # iterated as a local: it is reached through a `ref`
  for id, sym in syms:
    let name = liveName(a.nameOf(id))
    case sym.kind
    of skType:
      if name notin aliases: result.types[name] = rendered(sym.typ)
    of skGvar:
      # The synthetic ones (`arkham.tls.0`, …) carry no label.
      if id in a.generatedSymbols and sym.offset != -1:
        let binds = bindingOf(symDecl(a, sym))
        result.gvars[name] = LiveVar(off: sym.size, typ: rendered(sym.typ), binds: binds)
        if binds.len == 0: result.started[name] = bodyDigest(digester, symDecl(a, sym))
    of skTvar:
      if id in a.generatedSymbols and not sym.gsFixedSlot and sym != a.tlsSelfSym:
        result.tvars[name] = LiveVar(off: sym.offset, typ: rendered(sym.typ))
    of skRodata:
      if id in a.generatedSymbols and name.find("`vt.") >= 0:
        # With pointers in it a const is in the data on macOS, else in the code.
        if a.target.format == ImageFormat.MachO and sym.dataConst:
          result.tables.add (name, result.bssVaddr + uint64(sym.size))
        elif labelPos.hasKey(sym.offset):
          result.tables.add (name, codeVaddr + uint64(labelPos.getOrQuit(sym.offset)))
    of skProc:
      if labelPos.hasKey(sym.offset):
        result.procs[name] = LiveProc(vaddr: codeVaddr + uint64(labelPos.getOrQuit(sym.offset)),
                                      size: sizes.getOrDefault(name),
                                      body: bodyDigest(digester, symDecl(a, sym)),
                                      sig: rendered(sym.typ),
                                      uses: usesOf(a, id, labelPos, labelPos.getOrQuit(sym.offset)),
                                      frame: frames.getOrDefault(name))
        let own = loops.getOrDefault(name)
        if own.len == digester.loops.len:
          for k, i in own:
            let first = labelPos.getOrQuit(a.loops[i].first)
            result.procs.getOrQuit(name).loops.add LiveLoop(
              first: first - labelPos.getOrQuit(sym.offset),
              size: labelPos.getOrQuit(a.loops[i].stop) - first,
              room: first - labelPos.getOrQuit(a.loops[i].enter),
              state: digester.loops[k] & "/" & a.loops[i].frame)
        if name.startsWith("`ini."): result.started[name] = result.procs.getOrQuit(name).body
    else: discard
  a.rootScope.syms = move syms
  result.procs = inSourceOrder(result.procs)   # `syms` is a hash table
  for name, names in result.computed:
    if result.started.hasKey(name):
      var h: Hash = 0
      var seen = initOrderedTable[string, bool]()
      for used in names: mixUsed result.procs, used, h, seen
      result.started[name] = result.started.getOrQuit(name) & "+" & $(!$h)

proc liveArea(a: GenContext): LiveArea =
  if a.target.format == ImageFormat.MachO: MacLiveArea else: LinuxLiveArea

proc recordLive*(a: var GenContext; labelPos: Table[int, int]; codeVaddr, bssVaddr: uint64) {.canRaise.} =
  a.live.bssVaddr = bssVaddr
  var s = collectLive(a, labelPos, codeVaddr)
  let area = liveArea(a)
  s.textNext = area.textBase
  s.dataNext = int(area.dataBase - bssVaddr)
  s.externs = a.live.externs
  save(s, a.live.path)

proc usersOf(s: LiveState): Table[string, seq[string]] =
  ## Which procs mention a global, apart from the code that runs once.
  result = initTable[string, seq[string]]()
  for name, p in s.procs:
    if name.startsWith("`ini."): continue
    for (_, used) in p.uses.names:
      if s.gvars.hasKey(used) or s.tvars.hasKey(used): result.mgetOrPut(used, @[]).add name

proc numberedVars(s: LiveState; p: LiveProc): OrderedTable[string, int] =
  ## How many variables of each name `p` uses.
  result = initOrderedTable[string, int]()
  var seen = initTable[string, bool]()
  var family = ""
  var number = 0
  for (_, used) in p.uses.names:
    if (s.gvars.hasKey(used) or s.tvars.hasKey(used)) and not seen.hasKey(used) and
        splitNumber(used, family, number):
      seen[used] = true
      result.mgetOrPut(family, 0) += 1

proc compareUsers(old, new: LiveState; problems: var seq[string]) =
  ## Variables with the same name in a module, such as the `{.global.}` ones of two procs,
  ## are numbered. One more in front of them gets the number, and with it the value, of
  ## another one; the procs that use it show that. They go by their names in the record.
  let before = usersOf(old)
  let now = usersOf(new)
  var members = initTable[string, int]()
  var family = ""
  var number = 0
  for name in before.keys:
    if splitNumber(name, family, number): members.mgetOrPut(family, 0) += 1
  for name in now.keys:
    if not before.hasKey(name) and splitNumber(name, family, number): members.mgetOrPut(family, 0) += 1
  for name, users in now:
    if splitNumber(name, family, number) and members.getOrDefault(family) > 1 and before.hasKey(name):
      let was = before.getOrDefault(name)
      var same = false
      for u in users:
        if u in was: same = true
      if not same:
        problems.add "variable `" & name & "` was the one in `" & was[0] & "` and is the one in `" & users[0] &
          "` now, as others with this name came, went or moved. Give a new one a name of its own"
  # When one proc has several of them, only their order tells which is which.
  for name, p in new.procs:
    if name.startsWith("`ini.") or not old.procs.hasKey(name): continue
    let had = numberedVars(old, old.procs.getOrQuit(name))
    for fam, count in numberedVars(new, p):
      let was = had.getOrDefault(fam)
      if was > 0 and was != count:
        problems.add "`" & name & "` uses " & $count & " variables called `" &
          fam.substr(0, fam.find(' ') - 2) & "` now and used " & $was &
          ", and nothing tells which is which. Give a new one a name of its own"

proc compareVars(what: string; old, new: OrderedTable[string, LiveVar]; moves: seq[LiveMove];
                 problems: var seq[string]) =
  for name, v in new:
    if old.hasKey(name) and not sameType(old.getOrQuit(name).typ, v.typ):
      var moved = false
      for m in moves:
        if m.name == name: moved = true
      if not moved:
        problems.add what & " `" & name & "` changed its type: " &
                     difference(old.getOrQuit(name).typ, v.typ) &
                     (if sharesPlace(old.getOrQuit(name).typ) or sharesPlace(v.typ):
                        ". The fields in the branches of a `case` share their place, and which of them are in use is not known"
                      else: "")

const ZeroAdvice = ". Give it a type that has a value for zero, such as a pointer that may be `nil`"

proc noZeroIn(what, why: string): string =
  ## No code runs that could give it a value.
  what & " and would be zero, which is no value of its type: " & why

proc isBox(t: Cursor): bool =
  ## Whether it is what a `ref T` points to: the counter and a `T`.
  let fields = fieldsOf(t)
  result = fields.len == 2 and fields[0][0] == "r.00" and fields[1][0] == "d.00"

proc compareTypes(old, new: LiveState; changed, problems: var seq[string]) =
  ## A type may change when the globals hold all the values of it there are: those
  ## get moved. What a proc in progress has on its stack is the runner's to check.
  changed = @[]
  for name, t in new.types:
    # The frames of `.passive` procs are dealt with on their own.
    if not isCoroFrame(name) and old.types.hasKey(name) and not sameType(old.types.getOrQuit(name), t):
      changed.add name
  if changed.len == 0: return
  var holders = initOrderedTable[string, string]()    # pointee -> who points to it
  template look(typ: Cursor; who: string) =
    var found = initOrderedTable[string, bool]()
    pointees typ, found
    for p in found.keys:
      if not holders.hasKey(p): holders[p] = who
  for name, v in old.gvars: look v.typ, "global variable `" & name & "`"
  for name, v in old.tvars: look v.typ, "thread-local variable `" & name & "`"
  for name, t in old.types:
    if not isCoroFrame(name): look t, "type `" & name & "`"
  var boxed: seq[Cursor] = @[]
  for _, t in old.types:
    if isBox(t): boxed.add fieldsOf(t)[1][2]
  var refused = false
  var boxes: seq[string] = @[]
  for name in changed:
    let was = old.types.getOrQuit(name)
    if isBox(was):
      boxes.add name
      continue
    var why = ""
    for t in boxed:
      if sameType(t, was): why = "the program has a `ref` to it"
    if why.len > 0: discard
    elif holders.hasKey(name): why = holders.getOrQuit(name) & " points to it"
    elif old.casts.hasKey(name): why = "the program casts a pointer to it"
    if why.len > 0:
      refused = true
      problems.add "type `" & name & "` changed: " & difference(was, new.types.getOrQuit(name)) &
                   ". There can be values of it on the heap, as " & why
  if not refused:
    for name in boxes:
      problems.add "type `" & name & "` changed: " &
                   difference(old.types.getOrQuit(name), new.types.getOrQuit(name)) &
                   ". The program can have a `ref` to it"

proc compareClasses(old, new: LiveState; problems: var seq[string]) =
  ## An object points to the table its class had when it was made, and the new code
  ## looks for a method at the place it has in the new table. So the places have to
  ## stay; what a place calls is changed in the old tables, see `changeTables`.
  for name, now in new.classes:
    if old.classes.hasKey(name) and not sameSlots(old, new, old.classes.getOrQuit(name), now):
      let was = old.classes.getOrQuit(name)
      let class = name.substr(0, name.find('`') - 1)
      if name.find("`dy.") >= 0:
        problems.add "class `" & class & "` inherits from other classes now, and an object keeps those it was made with"
      else:
        var parts: seq[string] = @[]
        for e in now:
          if e notin was and e.find('.') >= 0: parts.add "`" & e & "` is new"
          elif not sameSlot(old, new, e, e): parts.add "`" & e & "` takes or returns something else"
        for e in was:
          if e notin now and e.find('.') >= 0: parts.add "`" & e & "` is gone"
        if parts.len == 0: parts.add "they are in another order"
        problems.add "class `" & class & "` has other methods now: " & parts.join(", ") &
                     ". An object keeps the methods it was made with"

proc changeTables(patch: var TokenBuf; old, new: LiveState) =
  ## A class that overrides a method now, or does not anymore, has another proc in a
  ## slot of its table. A jump cannot do that for the tables there are, as the proc
  ## may be the one of the class it inherits from, too. The slots are written instead.
  var told: seq[string] = @[]
  for (name, vaddr) in old.tables:
    if not old.classes.hasKey(name) or not new.classes.hasKey(name): continue
    let was = old.classes.getOrQuit(name)
    let now = new.classes.getOrQuit(name)
    let first = methodsStart(now)
    var others: seq[int] = @[]
    for i in first ..< now.len:
      if not sameSlot(old, new, was[i], now[i]): others.add i
    if others.len == 0: continue
    # No proc may have changed by this, so it is told on its own.
    let class = name.substr(0, name.find('`') - 1)
    if class notin told:
      told.add class
      patch.node "class": patch.addName class
    for i in others:
      let target = new.procs.getOrQuit(now[i]).vaddr
      var bytes = newString(8)
      for k in 0 ..< 8: bytes[k] = char((target shr (8 * k)) and 0xFF)
      patch.node "write":
        # Behind the display and its length: a word for every method.
        patch.addIntLit int64(vaddr) + 16 + 8 * (i - first)
        patch.addText bytes

proc placeOf(c: MarkChange): string =
  ## The fields that lead to it.
  result = ""
  for part in c.where.split('/'):
    if part.find('.') > 0: result.add " in `" & part & "`"

proc passiveOf(name: string): string =
  if isCoroState(name): coroOf(name) else: ""

proc addVersion(b: var TokenBuf; name: string; was: LiveProc; newBody: string) =
  b.node "version":
    b.addIntLit int64(was.vaddr)
    b.addIntLit was.size
    b.addText was.body
    b.addText newBody
    b.addName name
    b.addUses was.uses
    b.addText passiveOf(name)
    b.addFrame was.frame

proc writeLivePatch*(a: var GenContext; outfile: string; labelPos: Table[int, int];
                     codeVaddr: uint64; writes: seq[LiveBytes];
                     imports: seq[(uint64, string)] = @[]) {.canRaise.} =
  ## Exits with 3 when the change cannot be applied to a running program. Nothing
  ## is written then, so the program and its record stay as they were.
  let old = move a.live
  a.live = LiveState(enabled: true, path: old.path, pool: old.pool, tags: old.tags,
                     bssVaddr: old.bssVaddr,
                     tlsUsed: old.tlsUsed, tlsEnd: old.tlsEnd)
  let area = liveArea(a)
  var new = collectLive(a, labelPos, codeVaddr)
  var problems = old.problems
  var notes = old.notes
  renameProcs new, matchProcs(old, new, problems, notes)
  compareVars("global variable", old.gvars, new.gvars, old.moves, problems)
  compareVars("thread-local variable", old.tvars, new.tvars, @[], problems)
  var changed: seq[string] = @[]
  compareTypes(old, new, changed, problems)
  compareClasses old, new, problems
  compareUsers old, new, problems
  # A suspended call holds its frame and the address of the state to go on with.
  # States are numbered by position, so state 2 of the new version can be another
  # place in the proc: such a call finishes in the code it was started with, and
  # its frame never meets code that expects another layout.
  var newFrames: seq[string] = @[]
  var passive = initOrderedTable[string, bool]()
  for name, t in new.types:
    if isCoroFrame(name) and old.types.hasKey(name) and not sameType(old.types.getOrQuit(name), t):
      newFrames.add name
      passive[coroOf(name)] = true
  for name, values in new.enums:
    # More values are fine; the ones that may be stored have to stay what they are.
    if old.enums.hasKey(name):
      for value, ord in old.enums.getOrQuit(name):
        if not values.hasKey(value):
          problems.add "enum `" & name & "` no longer has the value `" & value & "`"
        elif values.getOrQuit(value) != ord:
          problems.add "enum `" & name & "` changed: `" & value & "` was " & $ord &
                       ", now " & $values.getOrQuit(value)

  var patch = createTokenBuf(1000, old.pool, old.tags)
  patch.openTag patch.tags.registerTag("stmts")
  for name, p in new.procs:
    if old.procs.hasKey(name):
      let was = old.procs.getOrQuit(name)
      patch.addVersion name, was, p.body
      var keepsOld = isCoroState(name)
      if keepsOld and was.body != p.body: passive[coroOf(name)] = true
      for f in newFrames:
        if mentions(p.sig, f): keepsOld = true
      if keepsOld: discard "called only by code of its own generation"
      elif sameType(was.sig, p.sig):
        patch.addInts "jump", [int(was.vaddr), int(p.vaddr)]
        # Also when nothing changed: whoever is in an older version finds the next one
        # by way of this one.
        for l in was.loops:
          for k in p.loops:
            if l.state == k.state:
              patch.addInts "loop", [int(was.vaddr) + l.first, l.size, l.room,
                                     int(p.vaddr) + k.first - k.room]
      else:
        notes.add "proc `" & name & "` changed its signature: code that is already " &
                  "running keeps calling the old one"
  for name, was in old.procs:
    if not new.procs.hasKey(name):
      patch.addVersion name, was, ""
  for m in old.moves:
    patch.node "move":
      patch.addIntLit int64(old.bssVaddr) + m.old
      patch.addIntLit m.size
      patch.addIntLit int64(old.bssVaddr) + new.gvars.getOrQuit(m.name).off
      patch.addName m.name
      for (src, dest, size) in m.parts:
        patch.addInts "part", [src, dest, size]
    var note = "global variable `" & m.name & "` has a new layout and keeps its value"
    for i, f in m.added:
      note.add (if i == 0: "; new: " else: ", ") & "`" & shown(f) & "`"
    if m.unset and m.added.len > 0: note.add ", zeroed even if the type has a default value"
    for f in m.grown:
      note.add "; " & (if f.len > 0: "the array `" & shown(f) & "`" else: "it") & " has more elements"
      if m.unset: note.add ", zeroed"
    notes.add note
  patch.addInts "dataend", [int(old.bssVaddr) + old.dataNext]
  for name in changed:
    patch.node "changed": patch.addName name
  for name, _ in passive:
    notes.add "passive proc `" & name & "` changed: calls that are suspended now finish " &
              "in the old version"
  for m in old.moves:
    for f in m.added:
      let why = if m.unset: whyNoZero(new, "", m.name & "/" & f) else: ""
      if why.len > 0:
        problems.add noZeroIn("field `" & shown(f) & "` of global variable `" & m.name & "` is new", why) &
                     ZeroAdvice & ", or the variable a constant initial value"
    for f in m.grown:
      let why = if m.unset: whyNoZero(new, "", if f.len > 0: m.name & "/" & f else: m.name) else: ""
      if why.len > 0:
        problems.add noZeroIn((if f.len > 0: "the array `" & shown(f) & "` of " else: "") & "global variable `" & m.name &
                              "` has new elements", why) & ZeroAdvice
  # A thread-local variable cannot have an initial value, so nimsem takes none that needs one.
  for name, v in new.gvars:
    if not old.gvars.hasKey(name):
      let why = if name in old.unset: whyNoZero(new, "", name) else: ""
      if why.len > 0:
        problems.add noZeroIn("global variable `" & name & "` is new", why) & ZeroAdvice &
                     ", or a constant initial value"
      elif name in old.unset:
        notes.add "new global variable `" & name & "` starts zeroed: it has no constant " &
                  "initial value, and module-level code does not run again"
      else:
        notes.add "new global variable `" & name & "` starts at its initial value"

  # A program that starts from this source would have run other code. This is measured
  # against what the running one did when it started, not against the source before: two
  # programs with the same source can have come there by different versions.
  for name, digest in new.started:
    if old.started.hasKey(name) and old.started.getOrQuit(name) != digest:
      if name.startsWith("`ini."):
        notes.add "module-level code of `" & name.substr(name.rfind('.') + 1) &
                  "` is not what this program ran when it started, and does not run again"
      else:
        var moved = false
        for m in old.moves:
          if m.name == name: moved = true
        if not moved:
          notes.add "global variable `" & name & "` keeps its value: a program that starts gets another one"

  for name in new.ranges.keys:
    if not old.ranges.hasKey(name): continue
    var seen = initOrderedTable[string, bool]()
    var changes: seq[MarkChange] = @[]
    compareMarks old.ranges, new.ranges, name, name, seen, changes
    var bounds, mayBeNil, noNil, noEnum = false
    var where = ""
    for c in changes:
      let lost = lostOrdinal(c)
      if lost.len > 0:
        # An enum that lost a value itself is dealt with above.
        if not noEnum and not new.enums.hasKey(name):
          problems.add "`" & name & "` has another enum type now" & placeOf(c) &
                       ", without a value the program can have there: " & lost &
                       ". Keep the type, or use another name"
        noEnum = true
      elif c.now == "notnil" and not c.called:
        if not noNil: where = placeOf(c)
        noNil = true
      elif c.now == "nil" or c.was == "nil": mayBeNil = true
      elif c.now.startsWith("distinct "):
        # The backend sees no difference, but metres that count as feet now are wrong.
        if not c.called:
          notes.add "`" & name & "` is `" & c.now.substr(9) & "` now" & placeOf(c) & " and was `" & c.was.substr(9) &
                    "`: values the program already has stay as they are"
      elif c.now.startsWith("bits "):
        if not c.called:
          problems.add "the values of a `set` of `" & name & "` start at another number now" & placeOf(c) &
                       ": what is in it would be taken for other values"
      elif c.now.startsWith("from "):
        if not c.called:
          problems.add "the index of an array of `" & name & "` starts at " & c.now.substr(5) & " now" & placeOf(c) &
                       " and started at " & c.was.substr(5) & ": its elements would all get another index"
      elif c.now.startsWith("enum "): discard "it has them all, or is only what a proc takes"
      else: bounds = true
    if noNil:
      problems.add "`" & name & "` may not be nil any more" & where &
                   ", but the program can have a nil there. Leave it `nil`, or use another name"
    if mayBeNil: notes.add "`" & name & "` allows nil in other places now: code that is already running does not check for it"
    if bounds:
      notes.add "`" & name & "` has other bounds now: values the program already has are not checked"

  var textEnd = codeVaddr
  for w in writes:
    if w.vaddr >= codeVaddr and w.vaddr < area.textBase + area.textSize:
      textEnd = max(textEnd, w.vaddr + uint64(w.data.len))
  new.textNext = (textEnd + area.page - 1) and not (area.page - 1)
  new.dataNext = (a.bssOffset + 15) and not 15
  if new.textNext > area.textBase + area.textSize or
     old.bssVaddr + uint64(new.dataNext) > area.dataBase + area.dataSize:
    problems.add "the memory reserved for new code and globals is used up; restart the program"

  if problems.len > 0:
    for p in problems: stderr.writeLine "refused: " & p
    quit 3

  # What this generation no longer mentions is still there: the variable at its
  # address, the old proc for whoever is executing it.
  for name, v in old.gvars:
    if not new.gvars.hasKey(name): new.gvars[name] = v
  for name, v in old.tvars:
    if not new.tvars.hasKey(name): new.tvars[name] = v
  for name, v in old.procs:
    if not new.procs.hasKey(name):
      new.procs[name] = v
      new.gone[name] = true
  for name, v in old.types:
    if not new.types.hasKey(name): new.types[name] = v
  for name, v in old.enums:
    if not new.enums.hasKey(name): new.enums[name] = v

  for name, v in old.classes:
    if not new.classes.hasKey(name): new.classes[name] = v

  for name, v in old.started: new.started[name] = v
  for name, v in old.ranges:
    if not new.ranges.hasKey(name): new.ranges[name] = v
  for name, v in old.libs:
    if not new.libs.hasKey(name): new.libs[name] = v
  for name in old.casts.keys: new.casts[name] = true

  new.externs = old.externs
  for (vaddr, name) in imports:
    if not new.externs.hasKey(name): new.externs[name] = vaddr

  for w in writes:
    var bytes = newString(w.data.len)
    for i in 0 ..< w.data.len: bytes[i] = char(w.data[i])
    patch.node "write":
      patch.addIntLit int64(w.vaddr)
      patch.addText bytes
  changeTables patch, old, new
  for table in old.tables: new.tables.add table
  for (vaddr, name) in imports:
    patch.node "import":
      patch.addIntLit int64(vaddr)
      patch.addName name
      patch.addIntLit int64(old.externs.getOrDefault(name))
  for name, v in new.gvars:
    # What the init proc binds in a program that starts is bound by the first call here.
    if v.binds.len > 0 and new.libs.hasKey(v.binds) and
        (not old.gvars.hasKey(name) or old.gvars.getOrQuit(name).binds != v.binds):
      patch.node "library":
        for x in new.libs.getOrQuit(v.binds): patch.addText x
  for text in notes:
    patch.node "note": patch.addText text
  patch.closeTag
  writeNif patch, outfile
  save(new, old.path & ".new")
