#       Nimony
# (c) Copyright 2025 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

## Module plugin handling

import std / [tables, sets, hashes, syncio, formatfloat, assertions, strutils]
include ".." / lib / nifprelude
include ".." / lib / compat2
import nimony_model, semdata, sembasics, semos, programs

import ".." / gear2 / modnames

const MaxModulePluginRounds = 32

proc appendModuleDecl(s: SymId; dest: var TokenBuf): bool =
  result = false
  let res = tryLoadSym(s)
  if res.status != LacksNothing: return
  if res.decl.symKind notin {TypeY, TypevarY, StaticTypevarY}: return
  dest.addSubtree res.decl
  result = true

proc buildModuleTypeDefsInput(decls: var TokenBuf; info: NifLineInfo): TokenBuf =
  result = createTokenBuf(decls.len + 4)
  result.addParLe StmtsS, info
  if decls.len > 0:
    var d = beginRead(decls)
    while d.hasMore:
      result.addSubtree d
      skip d
    endRead d
  result.addParRi()

proc readModuleRequestedSyms(dest: var TokenBuf; syms: var seq[SymId]) =
  var o = readonlyCursorAt(dest, 0)
  o.into:
    while o.hasMore:
      if o.isSymbol: syms.add o.symId
      skip o
  endRead o

proc runModulePluginWithTypes(c: var SemContext; inp: var TokenBuf; info: NifLineInfo; pluginPath: string) =
  var decls = createTokenBuf(0)
  var provided = initHashSet[SymId]()
  var rounds = 0
  while true:
    inc rounds
    var types = buildModuleTypeDefsInput(decls, info)
    var destB = createTokenBuf(3000)
    runPlugin(c, destB, info, pluginPath, inp, types)

    var marker = NoSub
    if destB.len > 0:
      var o = readonlyCursorAt(destB, 0)
      marker = o.substructureKind
      endRead o

    if marker == NeedtypesU:
      var wanted: seq[SymId] = @[]
      readModuleRequestedSyms(destB, wanted)
      var progress = false
      for s in wanted:
        if not provided.containsOrIncl(s):
          progress = true
          discard appendModuleDecl(s, decls)
      if not progress or rounds >= MaxModulePluginRounds:
        let msg = if not progress:
            "plugin '" & pluginPath & "' asked again for declarations it was already given"
          else:
            "plugin '" & pluginPath & "' kept asking for declarations (" & $rounds & " rounds)"
        # The next sem round reads the module's `(stmts …)` only: reopen it so
        # the error is its last statement.
        inp.reopenLastTree 0
        c.buildErr inp, info, msg
        inp.addParRi()
        return
    else:
      inp = ensureMove destB
      return

proc handleTypePlugins*(c: var SemContext; dest: var TokenBuf) =
  var inp = move dest

  # `runPlugin` takes `c` as `var`, so the pending lists are moved out rather
  # than borrowed while it runs.
  var typePlugins = move c.pendingTypePlugins
  for k, p in typePlugins:
    c.pluginBlacklist.incl(p.path)

    var types = createTokenBuf(30)
    types.addParLe StmtsS, NoLineInfo
    types.addSymUse k, NoLineInfo
    types.addParRi()

    var destB = createTokenBuf(3000)
    runPlugin(c, destB, p.info, pool.strings[p.path], inp, types)
    inp = ensureMove destB

  var modulePlugins = move c.pendingModulePlugins
  for p in modulePlugins:
    c.pluginBlacklist.incl(p.path)
    runModulePluginWithTypes(c, inp, p.info, pool.strings[p.path])

  c.pendingTypePlugins.clear()
  c.pendingModulePlugins.shrink(0)

  dest = ensureMove inp
