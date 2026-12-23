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
## A patch is a text file of tab-separated lines:
##
##   w  vaddr  hex         write these bytes
##   j  old  new  name     make the proc at `old` jump to `new`
##   v  old  size  digest  newdigest  name
##                         the version of a proc this patch supersedes; a call in
##                         progress runs on in the `size` bytes at `old`
##   x  vaddr  name  old   write the address of the dynamically linked `name`; it is
##                         also at `old` unless that is 0 (macOS)
##   n  text               worth telling the user, no reason to refuse

import std / [tables, sets, os, strutils, syncio]
import nifcore, nifcoreparse
import "../core" / [context, sem, livestate, gvarlayout, cursors]
import dwarf

include compat2   # canRaise, getOrQuit

type
  LiveBytes* = object
    vaddr*: uint64
    data*: seq[byte]

proc tagIs(n: Cursor; name: string): bool =
  n.kind == TagLit and n.tags.tagName(n.cursorTagId) == name

proc collectDecls(a: GenContext; res: var LiveState; aliases: var HashSet[string]) =
  ## What asm-NIF no longer tells about the types: the values of the enums, and
  ## which names are only another name of a type (an alias or a `distinct`).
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
    if not n.tagIs("stmts"): quit "nifasm: " & path & ": expected (stmts)"
    n.into:
      while n.hasMore:
        if n.tagIs("type"):
          var t = n.childCursor
          let name = liveName(symName(t))
          skip t                                # name
          skip t                                # pragmas
          if t.tagIs("enum"):
            var values = initOrderedTable[string, int64]()
            t.into:
              skip t                            # base type
              while t.hasMore:
                if t.tagIs("efld"):
                  var f = t.childCursor
                  let value = symName(f)
                  skip f
                  if f.kind == IntLit: values[value] = getInt(f)
                skip t
            res.enums[name] = values
          elif t.kind == Symbol:
            aliases.incl name
        skip n

proc collectLive(a: var GenContext; labelPos: Table[int, int]; codeVaddr: uint64): LiveState =
  ## Everything named that this run placed.
  result = LiveState(enabled: true, path: a.live.path, bssVaddr: a.live.bssVaddr,
                     tlsBlockOff: a.tlsBlockSym.size,
                     tlsUsed: a.live.tlsUsed,
                     tlsEnd: if a.target.format == ImageFormat.MachO: a.live.tlsEnd
                             else: a.tlsOffset)
  var aliases = initHashSet[string]()
  collectDecls(a, result, aliases)
  var sizes = initTable[string, int]()
  for p in a.unwind: sizes[liveName(p.name)] = p.stop - p.start
  var syms = move a.rootScope.syms   # iterated as a local: it is reached through a `ref`
  for id, sym in syms:
    let name = liveName(a.nameOf(id))
    case sym.kind
    of skType:
      if name notin aliases: result.types[name] = rendered(sym.typ)
    of skGvar:
      # The synthetic ones (`arkham.tls.0`, …) carry no label.
      if id in a.generatedSymbols and sym.offset != -1:
        result.gvars[name] = LiveVar(off: sym.size, typ: rendered(sym.typ))
    of skTvar:
      if id in a.generatedSymbols and not sym.gsFixedSlot and sym != a.tlsSelfSym:
        result.tvars[name] = LiveVar(off: sym.offset, typ: rendered(sym.typ))
    of skProc:
      if labelPos.hasKey(sym.offset):
        result.procs[name] = LiveProc(vaddr: codeVaddr + uint64(labelPos.getOrQuit(sym.offset)),
                                      size: sizes.getOrDefault(name),
                                      body: bodyDigest(toString(symDecl(a, sym), 0, false)),
                                      sig: rendered(sym.typ))
    else: discard
  a.rootScope.syms = move syms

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

proc compareVars(what: string; old, new: OrderedTable[string, LiveVar]; problems: var seq[string]) =
  for name, v in new:
    if old.hasKey(name) and old.getOrQuit(name).typ != v.typ:
      problems.add what & " `" & name & "` changed its type: was " & old.getOrQuit(name).typ &
                   ", now " & v.typ

proc writeLivePatch*(a: var GenContext; outfile: string; labelPos: Table[int, int];
                     codeVaddr: uint64; writes: seq[LiveBytes];
                     imports: seq[(uint64, string)] = @[]) {.canRaise.} =
  ## Exits with 3 when the change cannot be applied to a running program. Nothing
  ## is written then, so the program and its record stay as they were.
  let old = move a.live
  a.live = LiveState(enabled: true, path: old.path, bssVaddr: old.bssVaddr,
                     tlsUsed: old.tlsUsed, tlsEnd: old.tlsEnd)
  let area = liveArea(a)
  var new = collectLive(a, labelPos, codeVaddr)
  var problems = old.problems
  compareVars("global variable", old.gvars, new.gvars, problems)
  compareVars("thread-local variable", old.tvars, new.tvars, problems)
  # A suspended call holds its frame and the address of the state to go on with.
  # States are numbered by position, so state 2 of the new version can be another
  # place in the proc: such a call finishes in the code it was started with, and
  # its frame never meets code that expects another layout.
  var newFrames: seq[string] = @[]
  var passive = initOrderedTable[string, bool]()
  for name, t in new.types:
    if isCoroFrame(name) and old.types.hasKey(name) and old.types.getOrQuit(name) != t:
      newFrames.add name
      passive[name.substr(0, name.find('`') - 1)] = true
  for name, t in new.types:
    if isCoroFrame(name): continue
    # Any value of the type may be alive — on the heap or in a waiting frame —
    # and nothing here can find and convert them all.
    if old.types.hasKey(name) and old.types.getOrQuit(name) != t:
      problems.add "type `" & name & "` changed: was " & old.types.getOrQuit(name) & ", now " & t
  for name, values in new.enums:
    # More values are fine; the ones that may be stored have to stay what they are.
    if old.enums.hasKey(name):
      for value, ord in old.enums.getOrQuit(name):
        if not values.hasKey(value):
          problems.add "enum `" & name & "` no longer has the value `" & value & "`"
        elif values.getOrQuit(value) != ord:
          problems.add "enum `" & name & "` changed: `" & value & "` was " & $ord &
                       ", now " & $values.getOrQuit(value)

  var notes = old.notes
  var jumps: seq[(uint64, uint64, string)] = @[]
  var versions: seq[string] = @[]
  for name, p in new.procs:
    if old.procs.hasKey(name):
      let was = old.procs.getOrQuit(name)
      versions.add "v\t" & $was.vaddr & "\t" & $was.size & "\t" & was.body & "\t" &
                   p.body & "\t" & name
      var keepsOld = isCoroState(name)
      if keepsOld and was.body != p.body: passive[name.substr(0, name.find('`') - 1)] = true
      for f in newFrames:
        if p.sig.find(f) >= 0: keepsOld = true
      if keepsOld: discard "called only by code of its own generation"
      elif was.sig == p.sig:
        jumps.add (was.vaddr, p.vaddr, name)
      else:
        notes.add "proc `" & name & "` changed its signature: code that is already " &
                  "running keeps calling the old one"
  for name, _ in passive:
    notes.add "passive proc `" & name & "` changed: calls that are suspended now finish " &
              "in the old version"
  for name, v in new.gvars:
    if not old.gvars.hasKey(name):
      if name in old.unset:
        notes.add "new global variable `" & name & "` starts zeroed: it has no constant " &
                  "initial value, and module-level code does not run again"
      else:
        notes.add "new global variable `" & name & "` starts at its initial value"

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
    if not new.procs.hasKey(name): new.procs[name] = v
  for name, v in old.types:
    if not new.types.hasKey(name): new.types[name] = v
  for name, v in old.enums:
    if not new.enums.hasKey(name): new.enums[name] = v

  new.externs = old.externs
  for (vaddr, name) in imports:
    if not new.externs.hasKey(name): new.externs[name] = vaddr

  const Hex = "0123456789abcdef"
  var f = open(outfile, fmWrite)
  defer: f.close()
  for w in writes:
    var hex = newStringOfCap(w.data.len * 2)
    for b in w.data:
      hex.add Hex[int(b shr 4)]
      hex.add Hex[int(b and 15)]
    f.writeLine "w\t" & $w.vaddr & "\t" & hex
  for (vaddr, name) in imports:
    f.writeLine "x\t" & $vaddr & "\t" & name & "\t" & $old.externs.getOrDefault(name)
  for j in jumps: f.writeLine "j\t" & $j[0] & "\t" & $j[1] & "\t" & j[2]
  for v in versions: f.writeLine v
  for n in notes: f.writeLine "n\t" & n
  save(new, old.path & ".new")
