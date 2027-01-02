#       Nimony
# (c) Copyright 2024 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

## Types required by semantic checking.

when defined(nimony):
  # `SemRoutine.parent` and the other back-links here are nilable chains: the
  # outermost routine has no parent.
  {.feature: "lenientnils".}

import std / [tables, sets, hashes, os, syncio, formatfloat, assertions]
include ".." / lib / nifprelude
include ".." / lib / compat2
import ".." / lib / [symparser, nifindexes, intrinsics]
import nimony_model, symtabs, builtintypes, decls, programs, magics, reporters, nifconfig, xints,
  langmodes, features

import ".." / gear2 / modnames

type
  TypeCursor* = Cursor
  SemRoutine* {.acyclic.} = ref object
    kind*: SymKind
    sym*: SymId
    hasDefer*: bool
    inGeneric*, inLoop*, inBlock*, inInst*, inExcept*: int
    inTypeof*: int
      ## > 0 while the operand of a `typeof` is checked: there a `for` loop
      ## whose body ends in an expression has that expression's type, as in
      ## Nim (`typeof(for x in a: f(x))`, which `collect` relies on)
    breakTargets*: seq[SymId]
      ## What an unlabeled `break` can leave, innermost last: `SymId(0)` for a
      ## loop, the label for a `block` (only under `anonBlockBreaks`).
    returnType*: TypeCursor
    pragmas*: set[PragmaKind]
    isMagic*: bool  ## has a `.magic` pragma: exempt from `typeallowed`
    raisesType*: TypeCursor  # Type from .raises pragma (e.g., ErrorCode, MyError)
    resId*: SymId
    conceptBounds*: seq[TypeCursor]
      ## `(at Concept ...)` invocations constraining the signature's typevars,
      ## as in `C: Findable[T]`: their requirements are available on the
      ## typevars passed to them.
    paramScope*: Scope
      ## The scope of this routine's own parameters when they may declare
      ## implicit generic parameters (`implicitGenerics`); nil otherwise.
    implicitTypevars*: seq[(SymId, SymId)]
      ## the (named type class or `NoSymId`, typevar) pairs they declared so far
    parent*: SemRoutine

func createSemRoutine*(kind: SymKind; parent: SemRoutine): SemRoutine =
  result = SemRoutine(kind: kind, parent: parent, resId: SymId(0))

const
  MaxNestedTemplates* = 100
  MaxInstantiationDepth* = 25
    ## limit for nested generic routine instantiations; polymorphic recursion
    ## like `proc p[N: static int]() = p[N+1]()` would otherwise never terminate

  AlreadyChecked* = "*"
    ## Access-token value meaning "validated, but the originating module is no
    ## longer comparable here". Not a legal module suffix, so it cannot collide
    ## with one. Used by `exprexec`, whose sub-compile is a synthesized module.

type
  Item* = object
    ## A semchecked expression together with its type. Lives here (rather than
    ## in sigmatch) so that the `SemContext` callback typedefs below can name it
    ## without creating an import cycle (sigmatch already imports semdata).
    n*, typ*: Cursor
    kind*: SymKind

  WarningSwitch* = object
    ## From `info` on, to the next switch in the file, `off` does not warn.
    info*: NifLineInfo
    off*: set[WarningKind]

  Warning* = object
    kind*: WarningKind
    info*: NifLineInfo
    msg*: string

  SemFlag* = enum
    KeepMagics
    AllowOverloads
    KeepChoices  ## the consumer resolves a symbol choice itself (overload
                 ## resolution against the formal parameter types), so lookup
                 ## must not collapse it by scope distance nor call it
                 ## ambiguous: context has not spoken yet
    PreferIterators
    PreferTypes  ## a name in a type position: a symbol choice with exactly one
                 ## type candidate means that type (see `semIdentImpl`)
    AllowUndeclared
    AllowModuleSym
    AllowEmpty
    InTypeContext
    BypassFieldVis  ## input (dot ...) already carried an access-token
                    ## certifying the field access was hygiene-checked in
                    ## the field's owner module; skip the visibility check
                    ## during re-semcheck
    BypassGuardedCheck  ## input (dot ...) had a resolved Symbol for the field,
                        ## meaning it was already validated in a prior semcheck pass

  TypeDeclContext* = enum
    InLocalDecl, InTypeSection, InReturnTypeDecl, AllowValues,
    InGenericConstraint, InInvokeHead,
    InTypeValue ## a type name used as an expression: a `typedesc` value

  OpenInvoke* = object
    ## `T[A, _]` as a constructor's type: the generic type `T`, set iff an
    ## argument is `_`, and the arguments written, keyed by `T`'s typevars.
    ## The constructor's fields determine the rest.
    head*: SymId
    written*: Table[SymId, Cursor]

  CrucialPragma* = object
    ## Pragma summary collected while sem-checking a routine/type's pragmas.
    ## Fields are exported so the pragma module (sempragmas) and the sem core
    ## can share it across the module boundary.
    sym*: SymId
    magic*, externName*: string
    bits*: int
    size*: int  ## value of `{.size: X.}` pragma in bytes; 0 if not set
    hasVarargs*: NifLineInfo
    intrinsic*: IntrinsicOp  ## the `{.instruction: "X".}` / `{.intrinsic: "X".}` row,
                             ## or `NoIntrinsicOp`. Its signature is checked
                             ## against the row in `semProcImpl`, where the
                             ## params and the return type are already known.
    flags*: set[PragmaKind]
    raisesType*: TypeCursor  # Type from .raises pragma
    headerFileTok*: NifToken
    defineKey*: string  ## `{.intdefine: "custom.key".}`: the command-line key to
                        ## read the constant's value from. Empty means the
                        ## constant's own name, which is the common case.

  ForwardDecl* = object
    ## A routine declared without a body, waiting for its implementation.
    kind*: SymKind ## only an implementation of the same kind matches it
    info*: NifLineInfo
    scope*: Scope ## where it is declared; only an implementation in the
      ## same scope matches it
    signature*: TokenBuf ## generic params, params and return type as written
      ## in the source, before sem: forward decls are matched by tokens
    implemented*: bool
      ## Its implementation, which declares the same symbol, has been seen. The
      ## forward decl's tokens are already in `dest` by then, so
      ## `semmain.pruneMatchedForwardDecls` strips them before the module is
      ## lowered and they do not leak into the export index. See
      ## tests/nimony/lookups/tforward_decl_export.nim.

  ImportedModule* = object
    path*: string
    fromPlugin*: string
    iface*: Iface
    exports*: Table[SymId, ImportFilter]

  InstRequest* = object
    origin*: SymId
    targetSym*: SymId
    #targetType*: TypeCursor
    #typeParams*: seq[TypeCursor]
    inferred*: Table[SymId, Cursor]
    requestFrom*: seq[NifLineInfo]
    depth*: int ## generic routine instantiation nesting; see `MaxInstantiationDepth`

  ProcInstance* = object
    targetSym*: SymId
    returnType*: TypeCursor

  ProgramContext* = ref object # shared for every `SemContext`
    config*: NifConfig

  ObjField* = object
    sym*: SymId
    level*: int # inheritance level
    typ*: TypeCursor
    exported*: bool
    guarded*: bool # true for gfld fields (cannot be accessed via dot)
    rootOwner*: SymId # generic root of owner type

  VisOwner* = object
    ## One frame of `SemContext.visOwner`: an expansion whose body belongs to
    ## `module`, written in `file`. Tokens from other files inside the same
    ## tree are call-site arguments and do not belong to `module`.
    ##
    ## `file` is the raw `FileId` value: the name is ambiguous here (two
    ## imported modules define it) and only equality is ever needed.
    module*: string
    file*: uint32

  # SemPhase and ToplevelEntry are now in programs.nim

  MetaInfo* = object
    includedFiles*: seq[string] # will become part of the index file
    importedFiles*: seq[string] # likewise

  PluginObj* = object
    path*: StrId
    info*: NifLineInfo

  SemExpressionExecutor* = proc (c: var SemContext; expr: Cursor; expectedType: TypeCursor; result: var TokenBuf; info: NifLineInfo): string {.nimcall.}
  SemStmtCallback* = proc (c: var SemContext; dest: var TokenBuf; n: Cursor) {.nimcall.}
  SemGetSize* = proc(c: var SemContext; n: Cursor; strict=false): xint {.nimcall.}
  ForceInstantiate* = proc (c: var SemContext; dest: var TokenBuf) {.nimcall.}
  SemInstantiateType* = proc (c: var SemContext; typ: Cursor; bindings: Table[SymId, Cursor]): Cursor {.nimcall.}
  SemConvertedType* = proc (c: var SemContext; f: Cursor; argN, argTyp: Cursor): Cursor {.nimcall.}
  # Callbacks into the sem core, used by separately-compiled handler modules
  # (e.g. semmagics) to break the otherwise mutual recursion with sem.nim.
  SemExprCallbackT* = proc (c: var SemContext; dest: var TokenBuf; it: var Item; flags: set[SemFlag]) {.nimcall.}
  SemStmtCallbackT* = proc (c: var SemContext; dest: var TokenBuf; n: var Cursor; isNewScope: bool) {.nimcall.}
  CommonTypeCallbackT* = proc (c: var SemContext; dest: var TokenBuf; it: var Item; argBegin: int; expected: TypeCursor) {.nimcall.}
  SemLocalTypeImplCallbackT* = proc (c: var SemContext; dest: var TokenBuf; n: var Cursor; context: TypeDeclContext; exported: bool; ownerSym: SymId) {.nimcall.}
  # Additional core entry points needed by the pragma module (sempragmas).
  DeclareResultCallbackT* = proc (c: var SemContext; dest: var TokenBuf; info: NifLineInfo): SymId {.nimcall.}
  SemEmitCallbackT* = proc (c: var SemContext; dest: var TokenBuf; it: var Item) {.nimcall.}

  MethodIndexEntry* = object
    fn*: SymId
    signature*: StrId

  ClassEntry* = object
    methods*: seq[MethodIndexEntry]

  Classes* = OrderedTable[SymId, ClassEntry]

  SemContextFlag* = enum
    CanSelfExec
    DebugAllowErrors ## `-d:debugBuildErr` only: the errors built now are expected
    QueriedIsMain
      ## Semchecking this module consulted `isMainModule`. Its sem
      ## output then depends on `--isMain`, which is not a file nifmake can
      ## track, so `semmain.writeNewDepsFile` records the role and `deps.nim`
      ## re-sems the module when the next build wants the other one
      ## (nim-lang/nimony#2830).
    HasStartupCode
      ## The module has code for its init proc to run, besides calls
      ## of other init procs (`semmain.initProcSections`). Set where sem
      ## produces it: an executable toplevel statement (`semStmt`), a global
      ## that needs code to start out (`semLocal`), a `dynlib` import. Errs on
      ## the side of yes: a wrong no is a `bug` in hexer (`lengcgen.expand`).

  SemContext* = object
    #dest*: TokenBuf
    routine*: SemRoutine
    currentScope*: Scope
    paramDefaultScope*: Scope
      ## while a parameter's default is checked: the parameter scope, whose
      ## parameters the default cannot refer to; nil otherwise
    g*: ProgramContext
    procRequests*: seq[InstRequest]
    typeInstDecls*: seq[SymId]
      ## syms of type instantiations to add their declarations to module
    pendingSumtypes*: TokenBuf
      ## synthesized oneof type declarations to emit at module end: those of
      ## generic instances and of early checked types (`tryTypeObjectEarly`)
    declSumtypes*: TokenBuf
      ## the oneof types synthesized for the type declaration being checked;
      ## `semTypeSection` emits them right after it, so that they share its
      ## fate (a check of a call argument that is then passed as written)
    typeDeclScope*: Scope
      ## the scope the type declaration being checked is in; it receives the
      ## branch constructors of a sum type. nil outside of a type declaration
    pendingObjInits*: TokenBuf
      ## hidden init procs for constructors with a run-time case selector,
      ## emitted at module end (`lowerToObjInit`)
    objInitProcs*: HashSet[SymId]
    refObjOwners*: Table[SymId, SymId]
      ## `T.Obj` → `T` for every `type T = ref|ptr object` split off by
      ## `semTypeSection`. The split runs in `SemcheckTopLevelSyms`, but the
      ## object body -- and with it a sum type's synthesized `anum` -- is
      ## semchecked one phase later, by which time `T.Obj` is an ordinary
      ## sibling declaration with nothing pointing back at `T`.
    includeStack*: seq[string]
    templCallInfos*: seq[NifLineInfo]
      ## call sites of the template and macro expansions being semchecked,
      ## innermost last; `instantiationInfo` reads the top
    lookedUpLocals*: HashSet[SymId]
      ## the symbols of this module's scopes a lookup resolved: the unused
      ## check of derefs (`noteLocal`) counts them as used. The tree is no
      ## witness: sem folds `sizeof(x)` or `a.len` and drops a disabled `assert`.
    importedModules*: OrderedTable[SymId, ImportedModule]
    selfModuleSym*: SymId
    instantiatedFrom*: seq[NifLineInfo]
    importTab*: OrderedTable[StrId, seq[SymId]] ## mapping of identifiers to modules containing the identifier
    globals*, locals*: Table[string, int]
    fieldCounts*: Table[string, int]
      ## Per-name field counts for the object type currently being declared.
      ## Unlike `globals`/`locals` this is not a monotonic counter: a field is
      ## numbered `.0` within its owning type, bumped only when an ancestor type
      ## already declares the same name (so a field's SymId is independent of the
      ## global counter / semcheck order). `semObjectType` saves/restores it so
      ## nested anonymous object types each get their own numbering.
    types*: BuiltinTypes
    typeMem*: Table[string, TokenBuf]
    instantiatedTypes*: Table[string, SymId]
    typesInProgress*: seq[SymId]
      ## Type declarations and inlined aliases whose bodies are being semchecked;
      ## reaching one of them again through aliases is an illegal recursion.
    instantiatedProcs*: Table[(SymId, string), SymId]
    thisModuleSuffix*: string
    visOwner*: seq[VisOwner]
      ## Stack of expansions currently being semchecked. Private field
      ## visibility must be judged against the module the accessing code was
      ## written in, and an expansion mixes two provenances in one tree:
      ## the body comes from the expanded routine's module, while the
      ## arguments substituted into it come from the call site. `file`
      ## discriminates the two — a token whose line info names the routine's
      ## own file is body, anything else is a substituted argument and is
      ## judged against the module being compiled.
      ##
      ## Pushed at `untyped` template expansion, macro plugin expansion and
      ## generic instantiation: the three places where a body's field accesses
      ## resolve for the first time in a module other than their own. A typed
      ## template body instead carries the `"x"` access token from its owner
      ## module and takes the `bypassVis` path.
      ##
      ## `c.routine.inInst` cannot answer this: it conflates "this is an
      ## expansion" with "this was already checked in its owner module", and
      ## the latter is false for an `untyped` template argument (semchecked
      ## here for the first time, at a call site that may not see the field)
      ## and for `{.untyped.}` generics (whose bodies are published unresolved
      ## and only resolve at the instantiation site). See issue #1988.
    moduleFlags*: set[ModuleFlag]
    flags*: set[SemContextFlag]
    features*: set[Feature]
    processedModules*: Table[string, SymId] # suffix to sym
    usedTypevars*: int
    genericLocalTypes*: HashSet[SymId]
      ## types declared in the body of a generic routine: like a typevar, each
      ## one stands for a different type in every instance
    phase*: SemPhase
    inWhen*: int
    inUncheckedAccess*: int
    templateInstCounter*: int
    instDepth*: int ## `depth` of the generic routine instance being checked
    commandLineArgs*: seq[string] # for IC we make nimony `exec` itself. Thus it is important
                             # to forward command line args properly.
    hostCommandLineArgs*: seq[string] # the same minus the target triple, for
                                 # macro-plugin host compiles
    #fieldsCache: Table[SymId, Table[StrId, ObjField]]
    meta*: MetaInfo
    #hookIndexLog*: array[AttachedOp, seq[HookIndexEntry]] # only a log, used for index generation, but is not read from.
    typeHooks*: ref Table[SymId, HooksPerType]
      ## Hooks per type, for embedding in type declarations. A `{.cyclic.}`
      ## group's members share one table: none of them has written its
      ## interface yet, so this is the only place a member's hooks can be
      ## seen by its siblings, at sem time and when lifting.
    errorHooks*: HashSet[SymId] # the `.error` hooks among `typeHooks`
    converters*: Table[SymId, seq[SymId]]
    converterIndexMap*: seq[(SymId, SymId)]
    classes*: Classes # class entries with methods for vtables
    exports*: OrderedTable[SymId, ImportFilter] # module syms to export filter
    freshSyms*: HashSet[SymId] ## symdefs that should count as new for semchecking
    toBuild*: TokenBuf
    toBundle*: TokenBuf ## `.bundle` custom-linker entries (link-step override)
    toLink*: seq[string] ## absolute paths of the `.link`ed objects/libraries
    unoverloadableMagics*: HashSet[StrId]
    pending*: TokenBuf
    pendingTypePlugins*: Table[SymId, PluginObj]
    pendingModulePlugins*: seq[PluginObj]
    pluginBlacklist*: HashSet[StrId] # make 1984 fiction again
    cachedTypeboundOps*: Table[(SymId, StrId), seq[SymId]]
    conceptCache*: RootRef
      ## Opaque concept-match cache; implementation in conceptcache.nim.
    userPragmas*: Table[StrId, TokenBuf]
    customPragmaTemplates*: HashSet[StrId]
      ## Names of templates declared with `{.pragma.}`. Such templates can
      ## be used as custom pragmas that accept arguments, e.g.
      ## `template ensuresNif*(x: untyped) {.pragma.}` lets later code attach
      ## `{.ensuresNif: addedAny(dest).}`. The template body is not expanded
      ## here — the annotation is simply accepted and dropped, matching
      ## Nim's treatment for tooling-only pragmas.
    usingStmtMap*: Table[StrId, TypeCursor] # mapping of identifiers to types declared in using statements
    pragmaStack*: seq[TokenBuf] # used to implement {.push.} and {.pop.}
    warningsOff*: set[WarningKind]
      ## what the `warning[Name]: on|off` pragmas seen so far switched off
    warningStack*: seq[set[WarningKind]]
      ## the `warningsOff` of the enclosing `{.push.}` sections
    warningSwitches*: seq[WarningSwitch]
      ## every change of `warningsOff`, for `semwarnings.recordWarnings`
    warnings*: seq[Warning] ## what the driver is to print
    executeExpr*: SemExpressionExecutor
    semStmtCallback*: SemStmtCallback
    semGetSize*: SemGetSize
    forceInstantiate*: ForceInstantiate
    semInstantiateType*: SemInstantiateType
    semConvertedType*: SemConvertedType ## concept probing's view of `tryConverterMatch`
    converterDepth*: int ## > 0 while a converter's input is matched:
                         ## conversions do not chain, not even via a concept
    semExprCB*: SemExprCallbackT
    semStmtCB*: SemStmtCallbackT
    commonTypeCB*: CommonTypeCallbackT
    semLocalTypeImplCB*: SemLocalTypeImplCallbackT
    declareResultCB*: DeclareResultCallbackT
    semEmitCB*: SemEmitCallbackT
    passL*: seq[string]
    passC*: seq[string]
    pluginSources*: seq[string]
      ## Sources of the plugins this module ran. Their imports join the program
      ## (`semimport.importPluginImports`): a plugin's `bindSym` refers to them.
    fileDeps*: seq[string]
      ## Absolute paths of the files this module's semchecking read outside
      ## its own source: what a `.plugin` reported via `plugins.dependsOn` and
      ## what `slurp`/`staticRead` folded. `semmain.writeNewDepsFile` writes
      ## them as `(dependency …)` into `.s.deps.nif`, and `deps.nim` turns them
      ## into extra inputs of the *next* build's nimsem node — the depfile
      ## pattern, so the first build runs regardless and every later one is
      ## exact (nim-lang/nimony#1378). Filled through `recordFileDep`.
    importSnippets*: TokenBuf ## NIF snippets for import statements (with absolute paths), for use by exprexec
    genericInnerProcs*: HashSet[SymId] # these are special in that they must be instantiated in specific places
    expanded*: TokenBuf
    foldedUses*: TokenBuf
      ## the symbols used in the expressions that constant evaluation replaced
      ## by their values, for `semwarnings.recordWarnings`
    inlinedAlias*: SymId
      ## The first type alias a type's semcheck replaced by its body since this
      ## was reset to `NoSymId`, outside of any template expansion it entered
      ## (at `inlinedAliasDepth`): the type class a parameter type names, for
      ## `implicitGenerics` to bind once.
    inlinedAliasDepth*: int
    forwardDecls*: OrderedTable[SymId, ForwardDecl] ## forward declaration candidates, in source order
    forwardDeclsByName*: Table[StrId, seq[SymId]] ## keys of `forwardDecls`
    compiledMacros*: Table[SymId, string] # mapping macro SymId to compiled plugin path
    valuelessGlobals*: seq[SymId]
      ## The globals declared without a value, collected while `HasStartupCode`
      ## is unset. One of them is startup code if its type gets a `=wasMoved`
      ## call. `semmain.initProcSections` asks that when the module is checked
      ## and not `semLocal` at the declaration: a hook can be registered after
      ## the global, by a template that expands to it.
    deferredCyclicImports*: seq[(string, SymId)] # (module suffix, module sym) for cyclic imports to resolve after phase1
    cycleGroup*: HashSet[string]
      ## Module suffixes of this `{.cyclic.}` group, including this module.
      ## Any import of a member is deferred like an explicit `{.cyclic.}`
      ## edge: within a group no member's interface exists yet, so a plain
      ## import of a sibling could not be loaded even though the build did
      ## classify the edge as an ordinary one.
    inTypeInst*: int # > 0 means we're inside a generic type instantiation
    inGenericDefinition*: int
      ## > 0 while semchecking a generic (or template) definition that has not
      ## been instantiated yet. Unlike `c.routine.inGeneric` this is a property
      ## of the context, not of one routine: a nested proc, lambda or do-block
      ## closure inside a generic body gets a fresh `c.routine` whose
      ## `inGeneric` is 0, so code keyed off that would eagerly instantiate and
      ## eagerly report unresolved overloads inside a body whose typevars are
      ## still abstract (issues #2143, #2175). Maintained by save/restore at
      ## each routine/type definition, so it survives that nesting.
    deferredLocals*: Table[StrId, Cursor]
      ## Signature-phase on-demand resolution (nim-lang/nimony#1974): toplevel
      ## let/var are deferred to the body phase, but their decl cursor is
      ## recorded here keyed by name so a `when` condition in the signature
      ## phase referencing such a local can drive just its signature on demand.
      ## Populated and consumed within phase 2.
    onDemandResolved*: Table[StrId, SymId]
      ## Names of toplevel let/var that were resolved on demand in phase 2
      ## (see `deferredLocals`), mapped to the symbol allocated for them. In
      ## phase 3 `handleSymDef` reuses this symbol for the same decl (treating
      ## it as OkExistingFresh) so the body phase does not redeclare it and the
      ## symbol keeps the same name as if it had never been resolved early.
      ## Persists phase 2 → phase 3; cleared per module at phase-2 start.

proc isImplementedForwardDecl*(c: var SemContext; sym: SymId): bool =
  c.forwardDecls.hasKey(sym) and c.forwardDecls.getOrQuit(sym).implemented

proc hooksOf*(c: SemContext; typ: SymId): HooksPerType =
  ## The hooks of `typ` as sem knows them. The hooks of this module (and of
  ## its `{.cyclic.}` siblings) are not embedded in type declarations until
  ## `derefs` runs; any other module's are read from its type's pragmas.
  let m = pool.symModule(typ)
  if m == c.thisModuleSuffix or m in c.cycleGroup:
    result = c.typeHooks[].getOrDefault(typ)
  else:
    result = tryLoadAllHooks(typ)

proc recordFileDep*(c: var SemContext; path: string) =
  ## `path` was read while semchecking this module; see `fileDeps`. Only a
  ## file that exists can be watched, so nothing else is recorded.
  if (fileExists(path) or dirExists(path)) and path notin c.fileDeps:
    c.fileDeps.add path

proc typeToCanonAux(result: var string; c: var Cursor) =
  ## Cursor walk (ignores nifcore's sparse line-info suffixes, which must not
  ## enter the type-identity key). Byte-format matches the classic raw walk.
  if c.isTagLit:
    result.add '('
    result.addInt c.cursorTagId.int
    c.into:
      while c.hasMore: typeToCanonAux(result, c)
    result.add ')'
  else:
    if c.isIdent or c.isStringLit:
      result.add ' '
      result.addInt c.strId.int
    elif c.isDotToken:
      result.add '.'
    elif c.isSymbolDef:
      result.add " !symdef"
    elif c.isSymbol:
      if pool.symIsInstantiation(c.symId):
        result.add " s\""
        result.add pool.symWithoutModule(c.symId)
        result.add '"'
      else:
        result.add " s"
        result.addInt c.symId.int
    elif c.isCharLit:
      result.add " c"; result.addInt c.uoperand.int
    elif c.isIntLit:
      result.add " i"; result.addInt c.intVal
    elif c.isUIntLit:
      result.add " u"; result.addInt c.uintVal
    elif c.kind == FloatLit:
      # the bits: `-0.0` and `0.0` are not the same value, a NaN equals itself
      result.add " f"; result.addInt cast[uint64](c.floatVal)
    skip c

proc typeToCanon*(buf: TokenBuf; start: int): string =
  result = ""
  var c = cursorAt(cast[ptr TokenBuf](unsafeAddr buf)[], start)
  while c.hasMore:
    typeToCanonAux(result, c)

proc typeToCursor*(c: var SemContext; buf: TokenBuf; start: int): TypeCursor =
  let key = typeToCanon(buf, start)
  if c.typeMem.hasKey(key):
    # `hasKey` just returned true, so `getOrQuit` will not quit.
    result = cursorAt(c.typeMem.getOrQuit(key), 0)
  else:
    var newBuf = createTokenBuf(buf.len - start)
    for i in start..<buf.len:
      newBuf.add buf[i]
    # make resilient against crashes:
    #if newBuf.len == 0: newBuf.add dotToken(NoLineInfo)
    result = cursorAt(newBuf, 0)
    c.typeMem[key] = newBuf

proc recordSymUsesAux(uses: var TokenBuf; n: var Cursor) =
  if n.isTagLit:
    n.into:
      while n.hasMore: recordSymUsesAux(uses, n)
  else:
    if n.isSymbol and n.info.isValid:
      uses.addSymUse n.symId, n.info
    skip n

proc recordFoldedUses*(c: var SemContext; n: Cursor) =
  ## Records the symbols `n` uses before constant evaluation replaces it.
  var n = n
  recordSymUsesAux(c.foldedUses, n)

proc recordSymUses*(c: var SemContext; n: Cursor) =
  ## Records every symbol use within `n` in `c.expanded` so that idetools
  ## still find source occurrences that sem drops from its output, e.g. the
  ## type of an object constructor (re-emitted from the interned type, which
  ## carries the line info of its first use) or `Enum` in `Enum.Field`.
  var n = n
  recordSymUsesAux(c.expanded, n)

template emptyNode*(c: var SemContext): Cursor =
  # XXX find a better solution for this
  c.types.voidType

