#       Nimony
# (c) Copyright 2024 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

## Driver layer: the multi-phase passes over a module's top-level statements
## (phase1/2/3), cycle-group handling, post-processing (generics, contracts,
## derefs, methods) and output writing — plus the `semcheck` entry points used
## by nimsem/nimony.
##
## This sits *above* the sem engine: it imports `sem` and only calls inward, so
## it needs no callbacks. `initSemContext` (here) wires the engine procs into
## the `SemContext` callback vtable.

when defined(nimony):
  {.feature: "lenientnils".}
  {.feature: "untyped".}
import std / [tables, sets, syncio, assertions, hashes, algorithm]
from std/os import changeFileExt, getCurrentDir, isAbsolute, absolutePath, normalizedPath
include ".." / lib / nifprelude
include ".." / lib / compat2
import ".." / lib / [symparser, nifindexes, docpaths]
import ".." / gear2 / modnames
import ".." / models / nifindex_tags
import nimony_model, symtabs, builtintypes, decls, programs, sigmatch, conceptcache,
  reporters, nifconfig, xints, semdata, sembasics,
  semos, langmodes, derefs, vtables_frontend,
  contracts_fir, exprexec, semimport, module_plugins, sem, templates
import ".." / finalir / finalir
when not defined(nimony):
  import ".." / validator / phase_validator

type
  ModuleState = object
    owningBuf: TokenBuf
    n0: Cursor
    c: SemContext
    dest: TokenBuf
    outfile: string
    buf1: TokenBuf
    moduleLineInfo: NifLineInfo

proc buildIndexExports(c: var SemContext): TokenBuf =
  if c.exports.len == 0:
    return initTokenBuf()
  result = createTokenBuf(32)
  for m, ex in c.exports:
    let path = toAbsolutePath(c.importedModules.getOrQuit(m).path)
    case ex.kind
    of ImportAll:
      result.addParLe(TagId(ExportIdx), NoLineInfo)
      result.addStrLit(path, NoLineInfo)
      result.addParRi()
    of FromImport:
      if ex.list.len != 0:
        result.addParLe(TagId(FromexportIdx), NoLineInfo)
        result.addStrLit(path, NoLineInfo)
        for s in ex.list:
          result.addIdent(s, NoLineInfo)
        result.addParRi()
    of ImportExcept:
      let kind = if ex.list.len == 0: ExportIdx else: ExportexceptIdx
      result.addParLe(TagId(kind), NoLineInfo)
      result.addStrLit(path, NoLineInfo)
      for s in ex.list:
        result.addIdent(s, NoLineInfo)
      result.addParRi()

proc importedChecksums(c: var SemContext): seq[string] =
  ## The interface checksums of every module this one imports, ordered by
  ## suffix. An importer of this module reads more than its declarations: it
  ## instantiates its generics and expands its inline procs, templates and
  ## re-exports, and those reach into the modules imported here. Yet the
  ## importer's nimsem node depends only on this module's `.s.idx.nif`, so
  ## their interface has to be part of ours, or a changed declaration there
  ## leaves the importer's `.s.nif` with the old one (doc/internals/ic.md).
  ## Modules further down are covered because each checksum covers its own
  ## module's imports. The other members of this module's import cycle are
  ## left out: they are semchecked in the same node.
  result = @[]
  var cyclic = initHashSet[string]()
  for (suffix, _) in c.deferredCyclicImports: cyclic.incl suffix
  var suffixes: seq[string] = @[]
  for suffix, _ in c.processedModules:
    if suffix notin cyclic: suffixes.add suffix
  sort suffixes
  for suffix in suffixes:
    let cs = load(suffix).index.checksum
    if cs.len > 0: result.add cs

proc writeNewDepsFile(c: var SemContext; outfile: string) =
  # Update .s.deps.nif file that doesn't contain modules imported under `when false:`
  # so that Hexer and following phases doesn't read such modules.
  var deps = createTokenBuf(16)
  deps.buildTree StmtsS, NoLineInfo:
    if c.importedModules.len != 0:
      var usedPlugins = false
      deps.buildTree ImportS, NoLineInfo:
        for _, i in c.importedModules:
          if i.fromPlugin.len == 0:
            deps.addStrLit i.path.toAbsolutePath
          else:
            usedPlugins = true
      if usedPlugins:
        for _, i in c.importedModules:
          if i.fromPlugin.len > 0:
            deps.buildTree ImportS, NoLineInfo:
              deps.buildTree PragmaxX, NoLineInfo:
                deps.addStrLit i.path.toAbsolutePath
                deps.buildTree PragmasS, NoLineInfo:
                  deps.buildTree KvU, NoLineInfo:
                    deps.addIdent(pool.strings.getOrIncl("plugin"), NoLineInfo)
                    deps.addStrLit i.fromPlugin
    if c.toBuild.len != 0:
      deps.buildTree TagId(BuildIdx), NoLineInfo:
        deps.add c.toBuild
    if c.toBundle.len != 0:
      deps.buildTree TagId(BundleIdx), NoLineInfo:
        deps.add c.toBundle
    if c.toLink.len != 0:
      deps.buildTree TagId(LinkIdx), NoLineInfo:
        for f in c.toLink:
          deps.addStrLit f
    if c.passL.len != 0:
      deps.buildTree TagId(PassLP), NoLineInfo:
        for i in c.passL:
          deps.addStrLit i
    if c.passC.len != 0:
      deps.buildTree TagId(PassCP), NoLineInfo:
        for i in c.passC:
          deps.addStrLit i
    if c.fileDeps.len != 0:
      deps.buildTree TagId(DependencyIdx), NoLineInfo:
        for f in c.fileDeps:
          deps.addStrLit f
    if c.queriedIsMain:
      # `(ismainmodule (true))` / `(ismainmodule (false))`: the role this
      # sem output was produced for, see `SemContext.queriedIsMain`.
      deps.buildTree IsmainmoduleX, NoLineInfo:
        deps.buildTree (if IsMain in c.moduleFlags: TrueX else: FalseX), NoLineInfo:
          discard
    if c.g.config.optionKey.len > 0:
      # the options this sem output was made with, see `deps.optionKey`
      deps.buildTree TagId(OptionkeyIdx), NoLineInfo:
        deps.addStrLit c.g.config.optionKey
  let depsFile = changeModuleExt(outfile, ".s.deps.nif")
  onRaiseQuit writeFile(deps, depsFile)

proc copyWithoutMatchedForwardDecls(c: SemContext; dest: var TokenBuf; n: var Cursor) =
  if n.isTagLit and n.symKind in RoutineKinds and childCursor(n).isSymbolDef and
      childCursor(n).symId in c.matchedForwardDecls and
      asRoutine(n, SkipInclBody).body.isDotToken:
    skip n
  elif n.isTagLit:
    dest.addParLe(n.cursorTagId, n.info)
    n.into:
      while n.hasMore:
        copyWithoutMatchedForwardDecls(c, dest, n)
      dest.addParRi(n.endInfo)
  else:
    dest.takeTree n

proc pruneMatchedForwardDecls(c: var SemContext; dest: var TokenBuf) =
  ## Remove the bodyless declaration of every symbol in
  ## `c.matchedForwardDecls` before the module is lowered: its implementation
  ## declares the same symbol, and a later pass must see one declaration.
  if c.matchedForwardDecls.len == 0: return
  var res = createTokenBuf(dest.len)
  var n = beginRead(dest)
  copyWithoutMatchedForwardDecls(c, res, n)
  endRead(n)
  dest = ensureMove res

const
  GlobalDeclKinds = {GvarS, GletS, TvarS, TletS}
  StartupFreeKinds = {ProcS, FuncS, ConverterS, MethodS, TypeS,
    IncludeS, ImportS, FromimportS, ImportexceptS, ExportS,
    ImportasS, ExportexceptS, CommentS, IteratorS, TemplateS, MacroS,
    BindS, MixinS, UsingS, StaticstmtS, ConstS, PragmasS, EmitS}
    ## The statements hexer keeps at module scope (`lengcgen.isTopLevelDecl`,
    ## plus the compile-time-only ones it drops): none of them runs at startup.

proc hasStaticInit(n: Cursor): bool =
  ## Whether the global declared at `n` starts out as static data and needs no
  ## code at startup. A conservative subset of `lengcgen.isStaticInitValue`: a
  ## scalar literal, or no value for a type of the backend's own, which has no
  ## hooks (one that has them gets a `=wasMoved` call).
  var n = n
  inc n    # the tag
  skip n   # name
  skip n   # export marker
  skip n   # pragmas
  let typ = n
  skip n   # type
  case n.kind
  of IntLit, UIntLit, FloatLit, CharLit:
    result = true
  of DotToken:
    result = typ.typeKind in {IT, UT, FT, CT, BoolT, PtrT, PointerT, CstringT}
  of TagLit:
    result = n.exprKind in {TrueX, FalseX}
  else:
    result = false

proc runsAtStartup(n: Cursor): bool =
  ## Whether the subtree at `n` puts code into the module's init proc: a global
  ## with a computed initializer (xelim hoists a routine's `.global` ones to
  ## module scope, where hexer moves the initializer into the init proc) or a
  ## `dynlib` import, which the init proc resolves.
  if not n.isTagLit: return false
  if n.stmtKind in GlobalDeclKinds and not hasStaticInit(n): return true
  if n.pragmaKind == DynlibP: return true
  var n = n
  n.into:
    while n.hasMore:
      if runsAtStartup(n): return true
      skip n
  result = false

proc hasStartupCode(n: Cursor): bool =
  ## Whether the module `(stmts …)` at `n` has anything for its init proc to do
  ## besides calling other init procs. Errs on the side of yes: hexer then only
  ## emits an init proc that has little to do, while a wrong no is a `bug`
  ## there (`lengcgen.genInitProc`).
  var n = n
  n.into:
    while n.hasMore:
      if n.kind == DotToken:
        inc n
        continue
      let sk = n.stmtKind
      if sk == StmtsS:
        if hasStartupCode(n): return true
      elif sk in StartupFreeKinds or sk in GlobalDeclKinds:
        if runsAtStartup(n): return true
      else:
        return true
      skip n
  result = false

proc initProcSections(c: var SemContext; dest: TokenBuf; sections: var IndexSections) =
  ## The module's init proc entry of its index (`InitProcInfo`). The init procs
  ## to call are those of the imports, in import order, except that an import
  ## without one stands for the list its own index forwards to. Every module of
  ## a `{.cyclic.}` group keeps its init proc and is called directly: the
  ## indexes of the other members do not exist yet when this one is written.
  var cyclic = c.cycleGroup
  for (suffix, _) in c.deferredCyclicImports: cyclic.incl suffix
  var seen = initHashSet[string]()
  for _, i in c.importedModules:
    if i.fromPlugin.len == 0:
      let suffix = moduleSuffix(i.path.toAbsolutePath, c.g.config)
      var forwards = false
      if suffix notin cyclic:
        let idx = load(suffix).index
        if idx.initInfo == InitForwards:
          forwards = true
          for target in idx.initCalls:
            if not seen.containsOrIncl(target): sections.initCalls.add target
      if not forwards and not seen.containsOrIncl(suffix):
        sections.initCalls.add suffix
  sections.initInfo =
    if cyclic.len > 0 or hasStartupCode(readonlyCursorAt(dest, 0)): InitOwnProc
    else: InitForwards

proc writeOutput(c: var SemContext; dest: var TokenBuf; outfile: string) =
  importPluginImports c
  # Insert `(import (kv suffix "path") …)` at the beginning of the (stmts ...)
  # so the hexer sees it before any executable code. The path is paired with
  # the suffix so downstream tools (dagon doc-gen) have the source location
  # without needing a separate manifest. Only consumer of the body today is
  # `nifcgen`'s init-proc generation, which reads the suffix from each `kv`.
  #
  # Path is stored relative to CWD so the `.s.nif` is reproducible across
  # checkouts (CI has a different absolute prefix than the dev's machine).
  # Mirrors nifler's `--portablePaths` line-info convention, and like it is
  # absolute in a stdlib module's `.s.nif`, which builds started from any
  # directory share (`semos.inStdcache`).
  if c.importedModules.len != 0:
    let shared = inStdcache(c.g.config, getFile(readonlyCursorAt(dest, 0).info))
    let curWorkDir = onRaiseQuit os.getCurrentDir()
    var importBuf = createTokenBuf(c.importedModules.len * 5 + 2)
    importBuf.addParLe ImportS, NoLineInfo
    for _, i in c.importedModules:
      if i.fromPlugin.len == 0:
        let abs = i.path.toAbsolutePath
        importBuf.buildTree KvU, NoLineInfo:
          importBuf.addIdent(pool.strings.getOrIncl(moduleSuffix(abs, c.g.config)), NoLineInfo)
          # Slash-normalise: paths in the .nif must use `/` regardless of OS
          # so the file is byte-identical across Windows / Linux / macOS, and
          # downstream consumers (dagon) compare prefixes uniformly.
          importBuf.addStrLit toUnixPath(if shared: abs else: abs.toRelativePath(curWorkDir))
    importBuf.addParRi()
    # after the (stmts tag — including its line-info suffix tokens
    dest.insert importBuf, tokenWidth(readonlyCursorAt(dest, 0))
    # a small module's `(stmts` is sealed; the insert cannot widen it itself:
    widenSealed dest, 0, importBuf.len
  onRaiseQuit writeFile(dest, outfile)
  let root = readonlyCursorAt(dest, 0).info
  var sections = IndexSections(
    converters: move c.converterIndexMap,
    exportBuf: buildIndexExports(c),
    importedChecksums: importedChecksums(c))
  initProcSections(c, dest, sections)
  onRaiseQuit createIndex(outfile, root, true, sections)
  writeNewDepsFile c, outfile

proc phaseX(c: var SemContext; dest: var TokenBuf; n: Cursor; x: SemPhase) =
  assert n.stmtKind == StmtsS
  c.phase = x
  var n = n
  dest.addParLe(n.cursorTagId, n.info)
  n.into:
    while n.hasMore:
      semStmt c, dest, n, false
  dest.addParRi()
  # clear pragmaStack in case {.pop.} was not called
  c.pragmaStack.setLen(0)

proc getModuleLineInfo(buf: var TokenBuf): NifLineInfo =
  ## Get the line info from the module's StmtsS tag.
  var n = beginRead(buf)
  assert n.stmtKind == StmtsS
  result = n.info

# `ensurePhase` / `loadSymWithPhase` now live in programs.nim / templates.nim
# respectively, so the on-demand consumers (semcall's template promotion, and
# later the phased passes) can reach them without importing upward into semmain.

proc semToplevelStmts(c: var SemContext; dest: var TokenBuf; buf: var TokenBuf) =
  ## Iterate over toplevel statements in buf and semcheck each one.
  var n = beginRead(buf)
  assert n.stmtKind == StmtsS
  n.into:
    while n.hasMore:
      semStmt c, dest, n, false

proc phase1(c: var SemContext; dest: var TokenBuf; n: Cursor): (TokenBuf, NifLineInfo) =
  ## Phase 1: Register toplevel symbols.
  phaseX(c, dest, n, SemcheckTopLevelSyms)
  let lineInfo = getModuleLineInfo(dest)
  result = (move dest, lineInfo)

proc phase2(c: var SemContext; buf: var TokenBuf; moduleLineInfo: NifLineInfo): TokenBuf =
  ## Phase 2: Check signatures.
  c.phase = SemcheckSignatures
  # #1974: deferredLocals lives within this phase; onDemandResolved carries
  # the resolved-early names into phase 3 (so cleared per module here, not in
  # phase 3).
  c.deferredLocals.clear()
  c.onDemandResolved.clear()
  result = createTokenBuf(buf.len + buf.len div 8)
  result.addParLe(StmtsS, moduleLineInfo)
  semToplevelStmts(c, result, buf)
  result.addParRi()
  c.pragmaStack.setLen(0)

proc phase3(c: var SemContext; buf: var TokenBuf; moduleLineInfo: NifLineInfo): TokenBuf =
  ## Phase 3: Check bodies.
  c.phase = SemcheckBodies
  c.deferredLocals.clear()  # phase-2 cursors are stale here (#1974)
  # checked bodies come out about 1.25x their input; generic instances follow
  result = createTokenBuf(buf.len + buf.len div 2)
  result.addParLe(StmtsS, moduleLineInfo)
  semToplevelStmts(c, result, buf)

proc requestHookInstance(c: var SemContext; decl: Cursor) =
  let decl = asTypeDecl(decl)
  var typevars = decl.typevars
  assert classifyType(c, typevars) == InvokeT
  typevars = sub(typevars) # peek only, never left
  assert typevars.isSymbol

  let symId = typevars.symId

  let hooks = hooksOf(c, symId)
  var needsSomething = false
  for op in low(AttachedOp)..high(AttachedOp):
    let h = hooks.a[op]
    if h != NoSymId:
      needsSomething = true
      break
  if not needsSomething: return

  var inferred = initTable[SymId, Cursor]()
  var typeArgs = createTokenBuf()

  inc typevars # skips symbol

  var typevarsSeq: seq[Cursor] = @[]

  while typevars.hasMore:
    typevarsSeq.add typevars
    takeTree(typeArgs, typevars)

  for op in low(AttachedOp)..high(AttachedOp):
    let hook = hooks.a[op]
    if hook != NoSymId:
      let res = tryLoadSym(hook)
      if res.status == LacksNothing:
        let info = res.decl.info
        let procDecl = asRoutine(res.decl)
        var typevarsStart = procDecl.typevars
        typevarsStart = sub(typevarsStart) # skips typevars tag; peek only

        var counter = 0
        while typevarsStart.hasMore:
          let name = asTypevar(typevarsStart).name.symId
          inferred[name] = typevarsSeq[counter]
          skip typevarsStart # skip the typevar tree
          inc counter
        discard requestRoutineInstance(c, hook, typeArgs, inferred, info)
      else:
        quit "BUG: Could not load hook: " & pool.symString(hook)

proc instantiateMethodForType(c: var SemContext; dest: var TokenBuf; methodSym, typeInstSym: SymId): SymId =
  # check if instance actually matches method
  # Returns the instantiated method symbol, or SymId(0) if not applicable
  let res = tryLoadSym(methodSym)
  assert res.status == LacksNothing
  let procDecl = asRoutine(res.decl)
  var firstParam = procDecl.params
  inc firstParam
  firstParam = skipModifier(asLocal(firstParam).typ)
  if firstParam.typeKind in {RefT, PtrT}:
    # instance is the object type, not a ref/ptr type
    inc firstParam
  var typBuf = createTokenBuf(2)
  typBuf.add symToken(typeInstSym)
  var paramMatch = createMatch(addr c)
  typematch paramMatch, firstParam, Item(n: emptyNode(c), typ: beginRead(typBuf))
  if classifyMatch(paramMatch) in {EqualMatch, GenericMatch}:
    # type matched, check that the method can be fully instantiated
    var inferred = ensureMove paramMatch.inferred
    var typevars = procDecl.typevars
    typevars = sub(typevars) # peek only, never left
    var typeArgsBuf = createTokenBuf(32)
    while typevars.hasMore:
      let name = takeLocal(typevars, SkipFinalParRi).name.symId
      if name notin inferred:
        c.buildErr dest, res.decl.info, "cannot instantiate method " & pool.symBasename(methodSym) &
          ", cannot infer generic parameter " & pool.symBasename(name)
        return SymId(0)
      typeArgsBuf.addSubtree inferred.getOrQuit(name)
    let instance = requestRoutineInstance(c, methodSym, typeArgsBuf, inferred, res.decl.info)
    return instance.targetSym
  else:
    # method did not match, fine, consider it unavailable for this instance
    return SymId(0)

proc requestMethods(c: var SemContext; dest: var TokenBuf; s: SymId; decl: Cursor) =
  let decl = asTypeDecl(decl)
  var typevars = decl.typevars
  assert classifyType(c, typevars) == InvokeT
  inc typevars
  assert typevars.isSymbol

  let base = typevars.symId

  # Load methods from the base type (from c.classes or type pragmas)
  var baseMethods: seq[MethodIndexEntry]

  # First check if we have a ClassEntry for the base
  if c.classes.hasKey(base):
    baseMethods = c.classes.getOrQuit(base).methods
  else:
    # Try loading from type pragmas
    baseMethods = vtables_frontend.loadVTable(base)
    if baseMethods.len > 0:
      # Create a ClassEntry for the base
      c.classes[base] = ClassEntry(methods: baseMethods)

  # Create a ClassEntry for the generic instance with instantiated methods
  var instanceMethods: seq[MethodIndexEntry] = @[]
  for baseMethod in baseMethods:
    # Instantiate the method for this type instance
    let instantiatedSym = instantiateMethodForType(c, dest, baseMethod.fn, s)
    if instantiatedSym != SymId(0):
      # Use the instantiated symbol, not the base symbol
      instanceMethods.add MethodIndexEntry(fn: instantiatedSym, signature: baseMethod.signature)

  # Store the ClassEntry for this instance
  if instanceMethods.len > 0:
    c.classes[s] = ClassEntry(methods: instanceMethods)

proc addSelfModuleSym(c: var SemContext; path: string) =
  let name = moduleNameFromPath(path)
  let nameId = pool.strings.getOrIncl(name)
  c.selfModuleSym = identToSym(c, nameId, ModuleY)
  let s = Sym(kind: ModuleY, name: c.selfModuleSym, pos: ImportedPos)
  if name != "":
    c.currentScope.addOverloadable(nameId, s)
  var moduleDecl = createTokenBuf(2)
  moduleDecl.addParLe(ModuleY, NoLineInfo)
  moduleDecl.addParRi()
  publish c.selfModuleSym, moduleDecl

proc fromGeneric(dest: var TokenBuf; i: int): SymId =
  var n = cursorAt(dest, i) # at name
  skip n, SkipName # skip name
  skip n, SkipExport # skip exported
  skip n # pattern
  if n.typeKind == InvokeT:
    result = n.childCursor.symId
  else:
    result = NoSymId

proc findOrigin(dest: var TokenBuf; origin: SymId): int =
  ## Position of the decl head whose name is `origin` — the insert point.
  ## Not `SymbolDef pos - 1`: the head may carry a line-info suffix token
  ## and inserting between them would split head and suffix.
  var i = 0
  while i < dest.len:
    if dest[i].stmtKind in {ProcS, FuncS, ConverterS, MethodS, MacroS, IteratorS}:
      let namePos = i + tokenWidth(readonlyCursorAt(dest, i))
      if namePos < dest.len and dest[namePos].kind == SymbolDef and
         readonlyCursorAt(dest, namePos).symId == origin:
        return i
    inc i
  return -1

proc reorderInnerGenericInstances(c: SemContext; dest: var TokenBuf) =
  #[ Consider:

  proc outer =
    var x = 0
    proc inner[T] = echo x
    inner[int]()

  We instantiate `inner` like any other generic but move it below its generic declaration.
  This ensures proper scoping for lambdalifting to pick up later.
  ]#
  var i = 0
  while i < dest.len:
    if dest[i].stmtKind in {ProcS, FuncS, ConverterS, MethodS, MacroS, IteratorS}:
      let headPos = i
      # the head may carry a line-info suffix; the name is tokenWidth away
      i += tokenWidth(readonlyCursorAt(dest, i))
      if i < dest.len and dest[i].kind == SymbolDef:
        let origin = fromGeneric(dest, i)
        if origin != NoSymId and origin in c.genericInnerProcs:
          # move to right below the position of the origin
          let originPos = findOrigin(dest, origin)
          assert originPos > 0

          let procDecl = cursorAt(dest, headPos)
          var n = procDecl
          skip n
          let procLen = cursorToPosition(dest,n) - headPos

          # Extract the procedure declaration
          var procBuf = createTokenBuf(procLen)
          for j in headPos ..< headPos+procLen:
            procBuf.add dest[j]
            dest[j] = dotToken() # invalidate

          let before = dest.len
          dest.insert procBuf, originPos
          # the insertion point sits inside sealed scopes (the enclosing
          # proc's body); re-widen their jumps (no-op in classic mode):
          widenEnclosingSealed(dest, originPos, dest.len - before)
    else:
      inc i

func hasPendingPlugins(c: SemContext): bool {.inline.} = c.pendingTypePlugins.len != 0 or c.pendingModulePlugins.len != 0

proc lowerAndProve(c: var SemContext; dest: var TokenBuf) =
  ## Lower the module to the Final IR (`doc/internals/final_ir.md`), prove its
  ## contracts and publish the lowered tree without the prover's facts.
  if c.g.config.keepSemTree:
    # The structured tree, for the sem validator; the compiler never reads it.
    onRaiseQuit writeFile(dest, c.g.config.nifcachePath & "/" & c.thisModuleSuffix & ".sem.nif")
  var fir = lowerToFinalIr(dest, c.thisModuleSuffix, c.g.config.bits)
  when true: #defined(enableContracts):
    let hooks = c.typeHooks
    assert hooks != nil # `semdata` is a `lenientnils` module
    var moreErrors = analyzeFinalIr(fir, c.thisModuleSuffix, c.features,
                                    c.g.config.bits, hooks, c.g.config.verbose)
    if reporters.reportErrors(moreErrors) > 0:
      quit 1
  dest = stripAnalysisFacts(ensureMove fir)

proc runPhases(c: var SemContext; dest: var TokenBuf; n0: Cursor) =
  ## The three sem phases. Each phase's buffer is consumed by the next one and
  ## released when this returns, before generics, derefs and the contract pass
  ## add their own copies of the module.
  #echo "PHASE 1"
  var (buf1, moduleLineInfo) = phase1(c, dest, n0)
  when defined(dumpPhases):
    block:
      var r = beginRead(buf1)
      syncio.writeFile("nimcache/dump." & c.thisModuleSuffix & ".phase1.nif", toString(r, false))
      endRead(r)
  #echo "PHASE 2"
  var buf2 = phase2(c, buf1, moduleLineInfo)
  when defined(dumpPhases):
    block:
      var r = beginRead(buf2)
      syncio.writeFile("nimcache/dump." & c.thisModuleSuffix & ".phase2.nif", toString(r, false))
      endRead(r)
  #echo "PHASE 3"
  dest = phase3(c, buf2, moduleLineInfo)

proc derefsOf(c: var SemContext; afterSem: sink TokenBuf): TokenBuf =
  ## `injectDerefs` over the checked module. `afterSem` is released on return:
  ## nothing after derefs reads it.
  when defined(dumpPhases):
    block:
      var r = beginRead(afterSem)
      syncio.writeFile("nimcache/dump." & c.thisModuleSuffix & ".beforederefs.nif", toString(r, false))
      endRead(r)
  var finalBuf = beginRead afterSem
  result = injectDerefs(finalBuf, c.typeHooks, c.classes, move c.lookedUpLocals,
                        c.thisModuleSuffix, c.g.config.bits, cycles = c.g.config.cycles)
  when defined(dumpPhases):
    block:
      var r = beginRead(result)
      syncio.writeFile("nimcache/dump." & c.thisModuleSuffix & ".afterderefs.nif", toString(r, false))
      endRead(r)

proc checkForwardDeclsImplemented(c: var SemContext; dest: var TokenBuf) =
  ## Every forward declaration needs an implementation in the same module.
  ## Matching is by tokens (see `writtenSignature`), so a forward decl that
  ## spells a type differently from its implementation ends up here too.
  var missing: seq[(SymId, NifLineInfo)] = @[]
  for fwd in c.forwardDecls:
    if fwd.sym notin c.matchedForwardDecls:
      missing.add (fwd.sym, fwd.info)
  for (sym, info) in missing:
    c.buildErr dest, info, "forward declaration of '" & pool.symBasename(sym) &
      "' has no implementation; an implementation matches only if it spells " &
      "the generic parameters, parameters and return type with the same tokens"

proc checkDestroysHaveWasMoved(c: var SemContext; dest: var TokenBuf) =
  ## A written `=destroy` frees what `=wasMoved` must then forget, and the
  ## field-wise zeroing cannot know what `=destroy` checks. Only hooks written
  ## in this module are in its scope; generic instances are not, so they do
  ## not report the same error again.
  var missing: seq[(SymId, SymId)] = @[]
  # moved out for the loop: the table is behind a `ref`
  var typeHooks = move c.typeHooks[]
  for obj, hooks in typeHooks:
    let destroy = hooks.a[attachedDestroy]
    # a `{.cyclic.}` sibling's hooks are in the shared table too
    if destroy != SymId(0) and hooks.a[attachedWasMoved] == SymId(0) and
        pool.symModule(destroy) == c.thisModuleSuffix:
      missing.add (obj, destroy)
  c.typeHooks[] = move typeHooks
  for (obj, destroy) in missing:
    if fetchSym(c, destroy).pos < 0: continue
    # the scope's `pos` is from the phase that declared the hook, so find the
    # declaration in `dest` instead; this is the error path only
    var info = NoLineInfo
    for i in 0 ..< dest.len:
      let n = readonlyCursorAt(dest, i)
      if n.kind == SymbolDef and n.symId == destroy:
        info = n.info
        break
    buildErr c, dest, info, "type '" & pool.symBasename(obj) &
      "' has a '=destroy' but no '=wasMoved'"

proc instantiateRequests(c: var SemContext; dest: var TokenBuf) =
  ## A routine instance can use a type instance first, and a type instance
  ## requests the instances of its hooks and methods: repeat until no
  ## request is left, as a hook body can be the first to use a type.
  var i = 0
  while true:
    instantiateGenerics c, dest
    while i < c.typeInstDecls.len: # typing defaults can add instances
      let val = c.typeInstDecls[i]
      inc i
      # its field defaults, if no construction typed them yet; the generic
      # routines they need are instantiated in the next round
      discard loadSymWithPhase(c, val, SemcheckBodies)
      let s = fetchSym(c, val)
      let res = declToCursor(c, dest, s)
      if res.status == LacksNothing:
        requestHookInstance(c, res.decl)
        requestMethods(c, dest, val, res.decl)
        dest.copyTree res.decl
    dest.add c.pendingSumtypes
    c.pendingSumtypes = createTokenBuf()
    dest.add c.pendingObjInits
    c.pendingObjInits = createTokenBuf()
    if c.procRequests.len == 0: break

proc semcheckCore(c: var SemContext; dest: var TokenBuf; n0: Cursor; firstRound: bool) =
  ## A plugin round (`firstRound == false`) semchecks what the plugin returned,
  ## which `dest` holds. It keeps the toplevel scope of the round before: its
  ## input declares the module's symbols as `SymbolDef`s, which are not
  ## entered into a scope again, and the instances built in this round look
  ## the module's routines up there (nim-lang/nimony#3206).
  if firstRound:
    c.currentScope = Scope(tab: initTable[StrId, seq[Sym]](), kind: ToplevelScope)

    assert n0.stmtKind == StmtsS
    let path = getFile(n0.info) # gets current module path, maybe there is a better way
    addSelfModuleSym(c, path)

    if {SkipSystem, IsSystem} * c.moduleFlags == {}:
      let systemFile = ImportedFilename(path: stdlibFile("std/system"), name: "system", isSystem: true)
      importSingleFile(c, dest, systemFile, "", ImportFilter(kind: ImportAll), n0.info)

    runPhases(c, dest, n0)
  else:
    var input = move dest
    dest = createTokenBuf(input.len)
    runPhases(c, dest, beginRead(input))

  if c.expanded.len > 0:
    dest.addParLe CommentS, readonlyCursorAt(c.expanded, 0).info
    dest.add c.expanded
    dest.addParRi()

  # A plugin round follows: the plugin sees the module as written, and the
  # next round, which semchecks what the plugin returns, generates the
  # instances, hooks and synthesized declarations. Its `semcheckCore` takes
  # over the queues `instantiateRequests` drains as they are; their requests
  # point into `prog.mem`, not into `dest`. Handing the plugin this round's instances instead made
  # the next round check them as written code (nim-lang/nimony#3105).
  if not c.hasPendingPlugins:
    instantiateRequests c, dest
    checkForwardDeclsImplemented c, dest
    checkDestroysHaveWasMoved c, dest
  dest.addParRi()
  when defined(dumpPhases):
    block:
      var r = beginRead(dest)
      syncio.writeFile("nimcache/dump." & c.thisModuleSuffix & ".phase3.nif", toString(r, false))
      endRead(r)

  if reportErrors(dest) == 0:
    var afterSem = move dest
    if c.genericInnerProcs.len > 0:
      reorderInnerGenericInstances(c, afterSem)
    if c.hasPendingPlugins:
      # Another plugin round follows, so the module is not lowered yet.
      dest = move afterSem
    else:
      pruneMatchedForwardDecls(c, afterSem)
      dest = derefsOf(c, move afterSem)
      lowerAndProve(c, dest)
  else:
    quit 1

proc addIfAbsent[T](s: var seq[T]; x: T) =
  for y in s:
    if y == x: return
  s.add x

proc resolveCyclicImports(c: var SemContext) =
  ## Populate importTab and iface for deferred cyclic imports by scanning
  ## prog.mem. Call after phase1 (type symbols) and again after phase2 (proc
  ## symbols). Uses addIfAbsent so repeated calls are safe.
  for (targetSuffix, moduleSym) in c.deferredCyclicImports:
    let module = addr c.importedModules.mgetOrPut(moduleSym, ImportedModule())
    for symId in prog.mem.symIds:
      let modSuffix = pool.symModule(symId)
      # An instantiated generic (`seq[char]`, the `Sender[Message]` of a cycle
      # member's own field) is published under the module that instantiated it
      # but is not a name that module exports. Importing those would put `seq`
      # -- and every other container a cycle member happens to use -- into the
      # importer's scope, where it shadows the system one and makes each plain
      # `seq[T]` ambiguous. The base declaration is what the importer needs;
      # it instantiates from that itself.
      if modSuffix == targetSuffix and not pool.symIsInstantiation(symId):
        let nameId = pool.symNameId(symId)
        c.importTab.mgetOrPut(nameId, @[]).addIfAbsent(moduleSym)
        module.iface.mgetOrPut(nameId, @[]).addIfAbsent(symId)

proc initSemContext(suffix: string; config: ProgramContext; moduleFlags: set[ModuleFlag];
                    commandLineArgs, hostCommandLineArgs: string; canSelfExec: bool): SemContext =
  result = SemContext(
    types: createBuiltinTypes(config.config.bits),
    thisModuleSuffix: suffix,
    moduleFlags: moduleFlags,
    g: config,
    phase: SemcheckTopLevelSyms,
    routine: SemRoutine(kind: NoSym),
    commandLineArgs: commandLineArgs,
    hostCommandLineArgs: hostCommandLineArgs,
    canSelfExec: canSelfExec,
    pendingSumtypes: initTokenBuf(),
    declSumtypes: initTokenBuf(),
    pendingObjInits: initTokenBuf(),
    toBuild: initTokenBuf(),
    toBundle: initTokenBuf(),
    pending: createTokenBuf(),
    typeHooks: (ref Table[SymId, HooksPerType])(),
    importSnippets: initTokenBuf(),
    expanded: initTokenBuf(),
    executeExpr: exprexec.executeExpr,
    semStmtCallback: semStmtCallback,
    semGetSize: semGetSize,
    forceInstantiate: forceInstantiateCallback,
    semInstantiateType: instantiateType,
    semConvertedType: conceptConvertedType,
    semExprCB: semExpr,
    semStmtCB: semStmt,
    commonTypeCB: commonType,
    semLocalTypeImplCB: semLocalTypeImpl,
    declareResultCB: declareResult,
    semEmitCB: semEmit)
  initConceptCache(result)
  for magic in ["typeof", "compiles", "defined", "declared"]:
    result.unoverloadableMagics.incl(pool.strings.getOrIncl(magic))

proc semcheckPostProcess(c: var SemContext; dest: var TokenBuf) =
  ## Post-processing after phase3: generics, contracts, derefs.
  if c.expanded.len > 0:
    dest.addParLe CommentS, readonlyCursorAt(c.expanded, 0).info
    dest.add c.expanded
    dest.addParRi()

  instantiateRequests c, dest
  checkForwardDeclsImplemented c, dest
  checkDestroysHaveWasMoved c, dest
  dest.addParRi()

  if reportErrors(dest) == 0:
    var afterSem = move dest
    if c.genericInnerProcs.len > 0:
      reorderInnerGenericInstances(c, afterSem)
    if c.hasPendingPlugins:
      dest = move afterSem
    else:
      pruneMatchedForwardDecls(c, afterSem)
      dest = derefsOf(c, move afterSem)
      lowerAndProve(c, dest)
  else:
    quit 1

proc maybeValidatePostSem(dest: var TokenBuf; moduleName: string) =
  ## Validate that `dest` conforms to the published subset of `doc/tags.md`:
  ## the post-sem vocabulary plus the Final IR's control flow.
  ## Reports violations on stderr and aborts with a non-zero exit status so
  ## that drift from the spec is a hard error. Active by default in host-Nim
  ## builds; nimony's own bootstrap build skips this until the validator
  ## (`phase_validator.nim` / `tags_grammar.nim`) compiles under nimony.
  ## `-d:skipPostSemValidator` opts out (used by Windows CI — see hastur's
  ## `validatePassesFlag`).
  when not defined(nimony) and not defined(skipPostSemValidator):
    let phase = postFinalIrPhase()
    let violations = validate(dest, phase)
    if violations.len > 0:
      stderr.writeLine "[" & moduleName & "] post-sem validator found " &
        $violations.len & " violation(s)" &
        (if violations.len >= 200: " (truncated)" else: "") & ":"
      discard reportViolations(phase.name, violations)
      quit 1

proc semcheckCycleGroup(infiles, outfiles: seq[string]; config: sink NifConfig;
                        moduleFlags: set[ModuleFlag];
                        commandLineArgs, hostCommandLineArgs: string; canSelfExec: bool) =
  ## Semantic check multiple modules that form a cycle group.
  ## All modules are processed through each phase together:
  ## phase1(all) -> resolve cyclic imports -> phase2(all) ->
  ## resolve cyclic imports -> phase3(all).
  let sharedConfig = ProgramContext(config: config)
  if SkipSystem in moduleFlags:
    programs.publishStringType()

  var modules = newSeqOfCap[ModuleState](infiles.len)
  for i in 0..<infiles.len:
    var ms = ModuleState(outfile: outfiles[i], buf1: initTokenBuf())
    ms.owningBuf = createTokenBuf(300)
    if i == 0:
      ms.n0 = setupProgram(infiles[i], outfiles[i], ms.owningBuf)
      ms.c = initSemContext(prog.main.name, sharedConfig, moduleFlags,
                            commandLineArgs, hostCommandLineArgs, canSelfExec)
    else:
      let suffix = splitModulePath(infiles[i]).name
      ms.n0 = loadModule(infiles[i], ms.owningBuf, suffix)
      ms.c = initSemContext(suffix, sharedConfig, moduleFlags,
                            commandLineArgs, hostCommandLineArgs, canSelfExec)
    ms.dest = createTokenBuf()
    modules.add ensureMove ms

  # Setup: create scopes and import system for each module
  for i in 0..<modules.len:
    modules[i].c.currentScope = Scope(tab: initTable[StrId, seq[Sym]](), kind: ToplevelScope)
    let path = getFile(modules[i].n0.info)
    addSelfModuleSym(modules[i].c, path)
    if {SkipSystem, IsSystem} * moduleFlags == {}:
      let systemFile = ImportedFilename(path: stdlibFile("std/system"), name: "system", isSystem: true)
      importSingleFile(modules[i].c, modules[i].dest, systemFile, "", ImportFilter(kind: ImportAll), modules[i].n0.info)

  # Every module here is a member of one cycle group. Record the group so any
  # import into it is deferred: a group member cannot have a readable
  # interface yet, even when the source did not put `{.cyclic.}` on this
  # particular edge. For the same reason the members share one hook table:
  # a sibling's hooks are not in its type pragmas before it is lowered, and
  # a hook the lifter forges for a type is then forged once for the group,
  # which the vtable of an RTTI class depends on.
  var cycleGroup = initHashSet[string]()
  for i in 0..<modules.len:
    cycleGroup.incl modules[i].c.thisModuleSuffix
  for i in 0..<modules.len:
    modules[i].c.cycleGroup = cycleGroup
    modules[i].c.typeHooks = modules[0].c.typeHooks

  # Phase 1: Register toplevel symbols for all modules
  for i in 0..<modules.len:
    var (buf1, lineInfo) = phase1(modules[i].c, modules[i].dest, modules[i].n0)
    modules[i].buf1 = ensureMove buf1
    modules[i].moduleLineInfo = lineInfo

  # After phase1: resolve deferred cyclic imports from prog.mem
  # (type symbols are published during phase1, not phase2)
  for i in 0..<modules.len:
    if modules[i].c.deferredCyclicImports.len > 0:
      resolveCyclicImports(modules[i].c)

  # Phase 2: Check signatures for all modules
  # This publishes proc symbols to prog.mem via publishSignature
  for i in 0..<modules.len:
    var buf2 = phase2(modules[i].c, modules[i].buf1, modules[i].moduleLineInfo)
    modules[i].buf1 = ensureMove buf2

  # After phase2: resolve deferred cyclic imports from prog.mem again
  # (proc symbols are only published during phase2, not phase1)
  for i in 0..<modules.len:
    if modules[i].c.deferredCyclicImports.len > 0:
      resolveCyclicImports(modules[i].c)

  # Phase 3: Check bodies for all modules
  for i in 0..<modules.len:
    modules[i].dest = phase3(modules[i].c, modules[i].buf1, modules[i].moduleLineInfo)

  # Post-processing and output for each module.
  for i in 0..<modules.len:
    semcheckPostProcess modules[i].c, modules[i].dest
    if reportErrors(modules[i].dest) == 0:
      maybeValidatePostSem modules[i].dest, modules[i].outfile
      writeOutput modules[i].c, modules[i].dest, modules[i].outfile
    else:
      quit 1

proc semcheck*(infiles, outfiles: seq[string]; config: sink NifConfig; moduleFlags: set[ModuleFlag];
               commandLineArgs, hostCommandLineArgs: sink string; canSelfExec: bool) =
  ## Semantic check one or more modules.
  ## For single modules (len=1), this is the normal case.
  ## For multiple modules, they form a cycle group and are processed together.
  assert infiles.len == outfiles.len
  assert infiles.len > 0
  prog.stdDir = config.stdcachePath

  if infiles.len > 1:
    semcheckCycleGroup(infiles, outfiles, ensureMove config, moduleFlags,
                       commandLineArgs, hostCommandLineArgs, canSelfExec)
    return

  let infile = infiles[0]
  let outfile = outfiles[0]

  var owningBuf = createTokenBuf(300)
  var n0 = setupProgram(infile, outfile, owningBuf)
  if SkipSystem in moduleFlags:
    programs.publishStringType()
  var c = initSemContext(prog.main.name, ProgramContext(config: config),
                         moduleFlags, commandLineArgs, hostCommandLineArgs, canSelfExec)

  var dest = createTokenBuf()

  var firstRound = true
  while true:
    semcheckCore c, dest, n0, firstRound
    if not c.hasPendingPlugins: break
    handleTypePlugins c, dest
    firstRound = false

  if reportErrors(dest) == 0:
    maybeValidatePostSem dest, outfile
    writeOutput c, dest, outfile
  else:
    quit 1
