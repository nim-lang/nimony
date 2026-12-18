#       Nimony
# (c) Copyright 2024 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

## Semantic checking:
## Most important task is to turn identifiers into symbols and to perform
## type checking.

when defined(nimony):
  {.feature: "lenientnils".}
  {.feature: "untyped".}
import std / [tables, sets, syncio, formatfloat, assertions, strutils, hashes]
from std/os import changeFileExt, getCurrentDir, isAbsolute, absolutePath, normalizedPath
include ".." / lib / nifprelude
include ".." / lib / compat2
import ".." / lib / [symparser, nifindexes, docpaths, intrinsics]
import nimony_model, staticmatches, symtabs, builtintypes, decls, asthelpers,
  programs, sigconcepts, sigmatch, magics, reporters, nifconfig,
  intervals, xints, typeprops, conceptcache,
  semdata, sembasics, semchecks, semconst, semmagics, semimport, templates, sempragmas, semos, expreval, semborrow, derefs, sizeof, renderer,
  semuntyped, vtables_frontend, module_plugins, deferstmts, pragmacanon, exprexec, langmodes,
  features, identstyle, macro_plugin, typeallowed

import ".." / gear2 / modnames
import ".." / models / [tags, nifindex_tags]
when not defined(nimony):
  # The validator currently uses Nim idioms (slice operators, openArray
  # tricks, etc.) that nimony does not implement yet, so the import is
  # gated to host-Nim builds. Once tags_grammar / phase_validator compile
  # under nimony, drop this guard.
  import ".." / validator / phase_validator

proc semStmt*(c: var SemContext; dest: var TokenBuf; n: var Cursor; isNewScope: bool)
proc semStmtBranch(c: var SemContext; dest: var TokenBuf; it: var Item; isNewScope: bool)
proc addFieldsAccessToken(buf: var TokenBuf; info: NifLineInfo; ownerSym: SymId)

proc semStmtBody(c: var SemContext; dest: var TokenBuf; n: var Cursor; isNewScope: bool) =
  ## The body of a loop, `finally` or `defer`: a branch that produces nothing.
  var it = Item(n: n, typ: c.types.voidType)
  semStmtBranch c, dest, it, isNewScope
  n = it.n

proc semLoopBody(c: var SemContext; dest: var TokenBuf; n: var Cursor) =
  ## The body of a `while` or `for`: `semStmtBody`, except that the pragma
  ## lines it starts with, comments aside, may hold `{.invariant: cond.}`. That
  ## is the one place an invariant may stand, because it is the claim about the
  ## head of every iteration. Anywhere else it would read as an `{.assert.}`.
  var list = createTokenBuf(0)
  let orig = n
  var body = bodyAsList(orig, list)
  var loopHead = true
  copyInto dest, body:
    while body.hasMore:
      if loopHead and body.stmtKind == PragmasS and c.phase != SemcheckTopLevelSyms:
        var it = Item(n: body, typ: c.types.voidType)
        semPragmasLine c, dest, it, loopHead
        body = it.n
      else:
        if body.stmtKind != CommentS: loopHead = false
        semStmt c, dest, body, false
  n = orig
  skip n

proc semConv(c: var SemContext; dest: var TokenBuf; it: var Item)
proc implicitlyDiscardable(n: Cursor, dest: var TokenBuf, noreturnOnly = false): bool =
  template checkBranch(branch) =
    if not implicitlyDiscardable(branch, dest, noreturnOnly):
      return false

  var it = n
  #const
  #  skipForDiscardable = {nkStmtList, nkStmtListExpr,
  #    nkOfBranch, nkElse, nkFinally, nkExceptBranch,
  #    nkElifBranch, nkElifExpr, nkElseExpr, nkBlockStmt, nkBlockExpr,
  #    nkHiddenStdConv, nkHiddenSubConv, nkHiddenDeref}
  while it.isTagLit and (stmtKind(it) in {StmtsS, BlockS} or exprKind(it) == ExprX):
    # Unwrap ExprX by advancing to the last son (the value); do not mutate the tree to StmtsS.
    # `if (let e = f(); e != 0)` should keep ExprX so xelim sees stmt/expr distinction.
    if exprKind(it) == ExprX:
      inc it
      while not isLastSon(it):
        skip it
      # it now points to the last son (the expression); continue unwrapping if needed
    else:
      inc it
      if not it.hasMore:
        # Empty statement list — e.g. a `case`/`if` branch whose whole body
        # was a compile-time-false `when`. Nothing to inspect; stepping into
        # the loop below would `skip` past the ParRi and overrun the span
        # (`isLastSon` skips blindly, so it never sees the empty case).
        return false
      while not isLastSon(it):
        skip it

  if not it.isTagLit: return false
  case stmtKind(it)
  of IfS:
    it.into IfS:
      while it.hasMore:
        case it.substructureKind
        of ElifU:
          it.into ElifU:
            skip it, SkipCond # condition
            checkBranch(it)
            skip it
            while it.hasMore: skip it
        of ElseU:
          it.into ElseU:
            checkBranch(it)
            skip it
            while it.hasMore: skip it
        of NoSub, NilU, NotnilU, KvU, VvU, RangeU, RangesU, ParamU, StaticParamU, TypevarU, StaticTypevarU, EfldU, FldU,
           WhenU, TypevarsU, CaseU, OfU, StmtsU, ParamsU, PragmasU, EitherU, JoinU,
           UnpackflatU, UnpacktupU, ExceptU, FinU, UncheckedU, GfldU, CallargsU, ForcallU, DeferexpansionU, NeedtypesU:
          error "illformed AST: `elif` or `else` inside `if` expected, got ", it
          skip it  # avoid infinite loop on illformed
    # all branches are discardable
    result = true
  of CaseS:
    it.into CaseS:
      skip it, SkipValue # selector
      while it.hasMore:
        case it.substructureKind
        of OfU:
          it.into OfU:
            skip it, SkipValue # ranges
            checkBranch(it)
            skip it
            while it.hasMore: skip it
        of ElifU:
          it.into ElifU:
            skip it, SkipCond # condition
            checkBranch(it)
            skip it
            while it.hasMore: skip it
        of ElseU:
          it.into ElseU:
            checkBranch(it)
            skip it
            while it.hasMore: skip it
        of NoSub, NilU, NotnilU, KvU, VvU, RangeU, RangesU, ParamU, StaticParamU, TypevarU, StaticTypevarU, EfldU, FldU,
           WhenU, TypevarsU, CaseU, StmtsU, ParamsU, PragmasU, EitherU, JoinU,
           UnpackflatU, UnpacktupU, ExceptU, FinU, UncheckedU, GfldU, CallargsU, ForcallU, DeferexpansionU, NeedtypesU:
          error "illformed AST: `of`, `elif` or `else` inside `case` expected, got ", it
          skip it
    # all branches are discardable
    result = true
  of TryS:
    it.into TryS:
      checkBranch(it)
      while it.hasMore and it.substructureKind == ExceptU:
        it.into ExceptU:
          skip it # `Exception as e` part
          checkBranch(it)
          while it.hasMore: skip it
      # ignore finally part and anything else
      while it.hasMore: skip it
    # all branches are discardable
    result = true
  of CallKindsS:
    inc it
    if it.isSymbol:
      let sym = tryLoadSym(it.symId)
      if sym.status == LacksNothing:
        var decl = sym.decl
        if isRoutine(symKind(decl)):
          inc decl
          skip decl, SkipName # name
          skip decl, SkipExport # exported
          skip decl # pattern
          skip decl, SkipGenParams # typevars
          skip decl # params
          skip decl # retType
          # decl should now be pragmas (or DotToken for no pragmas):
          let accepted =
            if noreturnOnly: {NoreturnP}
            else: {DiscardableP, NoreturnP}
          if decl.isTagLit:
            decl.peekInto:  # (pragmas …)
              while decl.hasMore:
                if pragmaKind(decl) in accepted:
                  return true  # peekInto skips the remaining pragmas + `)`
                skip decl
    result = false
  of RetS, BreakS, ContinueS, RaiseS:
    result = true
  of NoStmt, GvarS, TvarS, VarS, ConstS, ResultS, GletS, TletS, LetS, CursorS, PatternvarS,
     ProcS, FuncS, IteratorS, ConverterS, MethodS, MacroS, TemplateS, TypeS, BlockS, EmitS,
     AsgnS, ScopeS, WhenS, ForS, WhileS, CoroforS, LabS, JmpS, YldS, StmtsS, AlwaysS, PragmasS,
     PragmaxS, InclS, ExclS, IncS, DecS, IncludeS, ImportS, ImportasS, FromimportS, ImportexceptS,
     ExportS, ExportexceptS, CommentS, DiscardS, UnpackdeclS, AssumeS, AssertS, InvariantS, StaticstmtS,
     BindS, MixinS, UsingS, AsmS, DeferS:
    result = false

proc isNoReturn(n: Cursor): bool {.inline.} =
  var dummy = initTokenBuf()
  result = implicitlyDiscardable(n, dummy, noreturnOnly = true)

proc requestRoutineInstance*(c: var SemContext; origin: SymId;
                            typeArgs: TokenBuf;
                            inferred: Table[SymId, Cursor];
                            info: NifLineInfo): ProcInstance

proc tryConverterMatch(c: var SemContext; convMatch: var Match; f: TypeCursor, arg: CallArg): bool

type
  TransformedCallSource = enum
    RegularCall, MethodCall,
    DotCall, SubscriptCall, CurlyatCall,
    DotAsgnCall, SubscriptAsgnCall, CurlyatAsgnCall

proc semExpr*(c: var SemContext; dest: var TokenBuf; it: var Item; flags: set[SemFlag] = {})

proc resolveDeferredLocal(c: var SemContext; ident: StrId): bool

proc semExprMissingPhases(c: var SemContext; dest: var TokenBuf; it: var Item; firstPhase: SemPhase)

proc semCall(c: var SemContext; dest: var TokenBuf; it: var Item; flags: set[SemFlag]; source: TransformedCallSource = RegularCall;
              lhsOrig: Cursor = default(Cursor))

proc semStaticExpr(c: var SemContext; dest: var TokenBuf; it: var Item) =
  ## `(static x)`, the `static` magic: explicit general CTFE. Evaluate the
  ## operand at compile time and use the resulting value. This is the only way
  ## an arbitrary call reaches a `static` parameter; general CTFE is never
  ## triggered implicitly.
  var n = it.n
  inc n # tag
  var inner = Item(n: n, typ: it.typ)
  # the operand is replaced by its value, so it keeps no declaration
  openShadowScope(c.currentScope)
  semConstExpr c, dest, inner
  rollbackShadowScope(c.currentScope)
  it.typ = inner.typ
  skip it.n

proc commonType*(c: var SemContext; dest: var TokenBuf; it: var Item; argBegin: int; expected: TypeCursor) =
  if typeKind(expected) == AutoT:
    return

  var arg = Item(n: cursorAt(dest, argBegin), typ: it.typ)
  var done = false
  if arg.n.exprKind == ErrX:
    # already produced an error, continue with the destination type:
    it.typ = expected
    done = true
  elif typeKind(arg.typ) == VoidT and isNoReturn(arg.n):
    # noreturn allowed in expression context
    # maybe use sem flags to restrict this to statement branches
    done = true
  elif typeKind(arg.typ) == UntypedT:
    # `untyped` means "not semantically checked yet" -- a deferred plugin call
    # parked by `deferPluginCall`, for instance. Adopt the expected type, the
    # way an `untyped` template body does when it expands into a typed slot;
    # the real check happens when instantiation re-drives the node.
    it.typ = expected
    done = true
  elif typeKind(arg.typ) == AutoT and not isEmptyContainer(arg.n):
    # auto is valid for empty container, will be handled below
    it.typ = expected
    done = true
  if done:
    return

  var m = createMatch(addr c)
  let info = arg.n.info
  typematch m, expected, arg
  if m.err:
    # try converter
    var convMatch = createMatch(addr c)
    var convArg = CallArg(n: arg.n, typ: arg.typ)
    if tryConverterMatch(c, convMatch, expected, convArg):
      # `arg.n` and `convArg.n` are cursors into `dest` (via `cursorAt`
      # earlier and the `=copy` into `convArg`). Each holds an rc ref on
      # the buffer's CursorOwner. Releasing them before we mutate `dest`
      # lets `prepareMutation` take the no-copy fast path; otherwise the
      # `shrink` + `dest.add` below would COW the entire buffer.
      endRead arg.n
      endRead convArg.n
      expectUnique dest
      shrink dest, argBegin
      dest.addParLe(HcallX, info)
      dest.addSymUse(convMatch.fn.sym, info)
      if convMatch.genericConverter:
        buildTypeArgs(convMatch)
        if convMatch.err:
          # adding type args errored
          buildErr c, dest, info, getErrorMsg(convMatch)
        elif c.inGenericDefinition == 0:
          let inst = c.requestRoutineInstance(convMatch.fn.sym, convMatch.typeArgs, convMatch.inferred, info)
          setSymIdAt(dest, lastValueStart(dest), inst.targetSym)
        else:
          # in generics, cannot instantiate yet (as in `addArgsInstConverters`):
          # the type args may name the routine's own type parameters (#3293)
          dest.shrink lastValueStart(dest)
          dest.addParLe(AtX, info)
          dest.addSymUse(convMatch.fn.sym, info)
          dest.add convMatch.typeArgs
          dest.addParRi()
      # ignore refineArgType case, probably environment is generic
      dest.add convMatch.args
      dest.addParRi()
      it.typ = expected
    else:
      endRead arg.n
      endRead convArg.n
      expectUnique dest
      shrink dest, argBegin
      if rejectsProcValueToClosure(m):
        buildErr c, dest, info, getErrorMsg(m)
      else:
        c.typeMismatch dest, info, it.typ, expected
  else:
    endRead arg.n
    expectUnique dest
    shrink dest, argBegin
    if m.refineArgType and cursorAt(m.args, 0).exprKind in CallKinds:
      # empty seq call, semcheck
      var call = Item(n: beginRead(m.args), typ: c.types.autoType)
      semCall c, dest, call, {}
    else:
      dest.add m.args
    # a bare type class such as `typedesc` only checks the argument; it must
    # not replace the argument's concrete type (`typedesc[int]`)
    if expected.typeKind != TypekindT:
      it.typ = expected

# -------------------- declare `result` -------------------------

proc declareResult*(c: var SemContext; dest: var TokenBuf; info: NifLineInfo): SymId =
  let returnType = c.routine.returnType
  # While the routine's parameters and return type are checked it has no
  # `result` yet (a proc type's `ensures` there names none).
  if c.routine.kind in {ProcY, FuncY, ConverterY, MethodY, MacroY} and
      not cursorIsNil(returnType) and classifyType(c, returnType) != VoidT:
    let name = pool.strings.getOrIncl("result")
    result = identToSym(c, name, ResultY)
    let s = Sym(kind: ResultY, name: result,
                pos: dest.len)
    discard c.currentScope.addNonOverloadable(name, s)
    c.routine.resId = result

    let declStart = dest.len
    buildTree dest, ResultS, info:
      dest.addSymDef(result, info) # name
      dest.addDotToken() # export marker
      if NoinitP in c.routine.pragmas:
        dest.addParLe(PragmasU, info)
        dest.addParLe(NoinitP, info)
        dest.addParRi()
        dest.addParRi()
      else:
        dest.addDotToken() # pragmas
      dest.copyTree(c.routine.returnType) # type
      dest.addDotToken() # value
    publish c, dest, result, declStart
  else:
    result = SymId(0)

# -------------------- generics ---------------------------------


proc instToStringRec(b: var Builder; n: var Cursor) =
  ## Cursor-based canonical rendering: line-info suffixes are skipped by the
  ## cursor advance, so the text — and hence the instance-hash suffixes —
  ## matches the classic token walk.
  case n.kind
  of DotToken:
    b.addEmpty()
    inc n
  of Ident:
    b.addIdent(pool.strings[n.strId])
    inc n
  of Symbol:
    # for nested instantiations i.e. `Foo[Bar[int]]`
    if pool.symIsInstantiation(n.symId):
      b.addSymbol(pool.symWithoutModule(n.symId))
    else:
      b.addSymbol(pool.symString(n.symId))
    inc n
  of IntLit:
    b.addIntLit(n.intVal)
    inc n
  of UIntLit:
    b.addUIntLit(n.uintVal)
    inc n
  of FloatLit:
    b.addFloatLit(n.floatVal)
    inc n
  of SymbolDef:
    b.addSymbolDef(pool.symString(n.symId))
    inc n
  of CharLit:
    b.addCharLit char(n.uoperand)
    inc n
  of StrLit:
    b.addStrLit(pool.strings[n.strId])
    inc n
  of TagLit:
    b.addTree(globalTags.tags[n.cursorTagId])
    n.into:
      while n.hasMore:
        instToStringRec(b, n)
    b.endTree()
  else:
    # suffix kinds never appear as a cursor head
    b.addIdent "<unknown token>"
    inc n

proc instToString(buf: TokenBuf; start: int): string =
  # canonicalized string of invocation
  # could directly build hash too but this is easier to debug
  var b = nifbuilder.open((buf.len - start) * 20, compact = true)
  var n = readonlyCursorAt(buf, start)
  while n.hasMore:
    instToStringRec(b, n)
  result = b.extract()
proc instToSuffix(buf: TokenBuf, start: int): string =
  result = uhashBase36(instToString(buf, start))

proc newInstSymId(c: var SemContext; orig: SymId; suffix: string): SymId =
  # abc.123.Iabcdefgh.instmod
  var name = pool.symWithoutModule(orig)
  name.add(".I")
  name.add(suffix)
  name.add '.'
  name.add c.thisModuleSuffix
  result = pool.symId(name)

type
  SubsContext = object
    newVars: Table[SymId, SymId]
    ahead: Table[SymId, SymId]
      ## the new names of the definitions a use can precede (`renameAhead`)
    params: ptr Table[SymId, Cursor]
    instSuffix: string

func addFreshSyms(c: var SemContext, sc: var SubsContext) =
  for _, newVar in sc.newVars:
    c.freshSyms.incl newVar

proc subs(c: var SemContext; dest: var TokenBuf; sc: var SubsContext; body: Cursor;
          isField = false) =
  ## Substitutes one tree/token. `isField` mirrors the classic token-wise
  ## walk's "the last open tag was a field" state: field names keep their
  ## SymbolDef (numbering is object-scoped), everything else is renamed.
  var n = body
  case n.kind
  of UnknownToken, EofToken, ParLe, ParRi, ExtendedSuffix, LineInfoLit, DotToken, Ident, StrLit, CharLit, IntLit, UIntLit, FloatLit:
    dest.addSubtree n
  of Symbol:
    let s = n.symId
    let arg = sc.params[].getOrDefault(s)
    if arg != default(Cursor):
      dest.addSubtree arg
    else:
      var nv = sc.newVars.getOrDefault(s)
      if nv == SymId(0): nv = sc.ahead.getOrDefault(s)
      if nv != SymId(0):
        dest.addSymUse(nv, n.info)
      else:
        dest.addSubtree n # keep Symbol as it was
  of SymbolDef:
    if isField:
      dest.addSubtree n
    else:
      let s = n.symId
      var newDef = sc.ahead.getOrDefault(s)
      if newDef != SymId(0):
        sc.ahead.del s
      elif sc.instSuffix != "":
        # Don't apply instantiation suffix to field names
        newDef = newInstSymId(c, s, sc.instSuffix)
      else:
        newDef = newSymId(c, s)
      sc.newVars[s] = newDef
      dest.addSymDef(newDef, n.info)
  of TagLit:
    let fld = n.substructureKind in {FldU, GfldU}
    dest.addParLe(n.cursorTagId, n.info)
    n.into:
      while n.hasMore:
        subs(c, dest, sc, n, fld)
        skip n
      dest.addParRi(n.endInfo)
  else:
    # classic: a real ParRi cannot happen (subtree ends are consumed by the
    # bounded scope); nifcore has no ParRi kind.
    discard

proc renameAhead(c: var SemContext; sc: var SubsContext; n: Cursor;
                 inType = false; isField = false) =
  ## Names what the local type declarations of a routine body declare before
  ## `subs` meets their uses: the types of one section can refer to each
  ## other, as a sum type's object and its synthesized `anum` always do.
  case n.kind
  of SymbolDef:
    if inType and not isField and not sc.ahead.hasKey(n.symId):
      sc.ahead[n.symId] = newSymId(c, n.symId)
  of TagLit:
    let fld = n.substructureKind in {FldU, GfldU}
    let typ = inType or n.stmtKind == TypeS
    var it = n
    it.into:
      while it.hasMore:
        renameAhead c, sc, it, typ, fld
        skip it
  else:
    discard

proc produceInvoke(c: var SemContext; dest: var TokenBuf; req: InstRequest;
                   typeVars: Cursor; info: NifLineInfo) =
  dest.buildTree InvokeT, info:
    dest.addSymUse(req.origin, info)
    var typeVars = typeVars
    if typeVars.substructureKind == TypevarsU:
      typeVars.into TypevarsU:
        while typeVars.hasMore:
          if isTypevarLike(typeVars.symKind):
            var tv = typeVars
            inc tv
            dest.copyTree req.inferred.getOrQuit(tv.symId)
          skip typeVars

proc subsGenericType(c: var SemContext; dest: var TokenBuf; req: InstRequest) =
  # was used for `c.typeRequests` but types are instantiated eagerly now
  #[
  What we need to do is rather simple: A generic instantiation is
  the typical (type :Name ex generic_params pragmas body) tuple but
  this time the generic_params list the used `Invoke` construct for the
  instantiation.
  ]#
  let info = req.requestFrom[^1]
  let decl = getTypeSection(req.origin)
  dest.buildTree TypeS, info:
    dest.addSymDef(req.targetSym, info)
    dest.addDotToken() # export
    produceInvoke c, dest, req, decl.typevars, info
    # take the pragmas from the origin:
    dest.copyTree decl.pragmas
    var sc = SubsContext(params: addr req.inferred)
    subs(c, dest, sc, decl.body)
    addFreshSyms(c, sc)

proc subsGenericProc(c: var SemContext; dest: var TokenBuf; req: InstRequest) =
  let info = req.requestFrom[^1]
  let decl = getProcDecl(req.origin)
  dest.buildTree decl.kind, info:
    dest.addSymDef(req.targetSym, info)
    if decl.exported.isTagLit:
      # magic?
      dest.copyTree decl.exported
    else:
      dest.addDotToken()
    dest.copyTree decl.pattern
    produceInvoke c, dest, req, decl.typevars, info

    var sc = SubsContext(params: addr req.inferred)
    subs(c, dest, sc, decl.params)
    subs(c, dest, sc, decl.retType)
    subs(c, dest, sc, decl.pragmas)
    subs(c, dest, sc, decl.effects)
    renameAhead(c, sc, decl.body)
    subs(c, dest, sc, decl.body)
    addFreshSyms(c, sc)

template withFromInfo(req: InstRequest; body: untyped) =
  let oldLen = c.instantiatedFrom.len
  for jnfo in items(req.requestFrom):
    pushErrorContext c, jnfo
  body
  shrink c.instantiatedFrom, oldLen

proc semLocalTypeImpl*(c: var SemContext; dest: var TokenBuf; n: var Cursor;
                      context: TypeDeclContext; exported: bool = false; ownerSym: SymId = SymId(0))

proc semLocalType(c: var SemContext; dest: var TokenBuf; n: var Cursor; context = InLocalDecl): TypeCursor =
  let insertPos = dest.len
  semLocalTypeImpl c, dest, n, context
  assert dest.len > insertPos
  result = typeToCursor(c, dest, insertPos)

proc semTypeSection(c: var SemContext; dest: var TokenBuf; n: var Cursor)

proc instantiateType*(c: var SemContext; typ: Cursor; bindings: Table[SymId, Cursor]): Cursor =
  var destB = createTokenBuf(30)
  var sc = SubsContext(params: addr bindings)
  subs(c, destB, sc, typ)
  var sub = beginRead(destB)
  var instDest = createTokenBuf(30)
  result = semLocalType(c, instDest, sub)

type
  PassKind = enum checkSignatures, checkBody, checkGenericInst, checkConceptProc

proc semProc(c: var SemContext; dest: var TokenBuf; it: var Item; kind: SymKind; pass: PassKind)
proc instantiateGenericProc(c: var SemContext; dest: var TokenBuf; req: InstRequest) =
  if req.depth > MaxInstantiationDepth:
    let oldLen = c.instantiatedFrom.len
    for i in 0 ..< req.requestFrom.len-1:
      pushErrorContext c, req.requestFrom[i]
    buildErr c, dest, req.requestFrom[^1],
      "generic instantiation too nested (limit is " & $MaxInstantiationDepth &
      "): " & pool.symBasename(req.origin)
    shrink c.instantiatedFrom, oldLen
    return
  var destB = createTokenBuf(40)
  let oldDepth = c.instDepth
  c.instDepth = req.depth
  withFromInfo req:
    subsGenericProc c, destB, req
    var it = Item(n: beginRead(destB), typ: c.types.autoType)
    #echo "now in generic proc: ", toString(it.n)
    semProc c, dest, it, it.n.symKind, checkGenericInst
  c.instDepth = oldDepth

proc instantiateGenerics*(c: var SemContext; dest: var TokenBuf) =
  while c.procRequests.len > 0:
    # This way with `move` ensures it is safe even though
    # the semchecking of generics can add to `c.procRequests`.
    # This is subtle!
    let procReqs = move(c.procRequests)
    for p in procReqs: instantiateGenericProc c, dest, p

# -------------------- sem checking -----------------------------

proc instantiateExprIntoBuf(c: var SemContext; buf: var TokenBuf; it: var Item; bindings: Table[SymId, Cursor]) =
  var dest = createTokenBuf(30)
  var sc = SubsContext(params: addr bindings)
  subs(c, dest, sc, it.n)
  var sub = beginRead(dest)
  let start = buf.len
  it.n = sub
  semExpr(c, buf, it)
  it.n = cursorAt(buf, start)

proc isLocalDecl(c: SemContext; s: SymId): bool =
  ## `s` is declared in a scope below the module's: in a routine body. In a
  ## generic's body every instance declares its own copy (`renameAhead`).
  let identifier = pool.strings.getOrIncl(pool.symBasename(s))
  var it {.cursor.} = c.currentScope
  while it != nil and it.kind == NormalScope:
    for sym in it.tab.getOrDefault(identifier):
      if sym.name == s: return true
    it = it.up
  result = false

proc fetchSym*(c: var SemContext; s: SymId): Sym =
  # yyy find a better solution
  var name = pool.symBasename(s)
  let identifier = pool.strings.getOrIncl(name)
  var it {.cursor.} = c.currentScope
  while it != nil:
    for sym in it.tab.getOrDefault(identifier):
      if sym.name == s:
        return sym
    it = it.up

  let res = tryLoadSym(s)
  if res.status == LacksNothing:
    result = Sym(kind: symKind(res.decl), name: s, pos: ImportedPos)
  else:
    result = Sym(kind: NoSym, name: s, pos: InvalidPos)

proc variesPerInstance(c: var SemContext; s: SymId): bool =
  ## `s` is a typevar, or a local type that uses one (`perInstanceTypes`):
  ## every instance declares its own copy.
  result = s in c.perInstanceTypes or isTypevarLike(fetchSym(c, s).kind)

proc variesPerInstance(c: var SemContext; buf: TokenBuf; first: int): bool =
  ## A symbol of `buf` from `first` on varies per instance: a type built from
  ## them must be built by the instance, not once for the generic.
  for i in first ..< buf.len:
    if buf[i].kind == Symbol and variesPerInstance(c, readonlyCursorAt(buf, i).symId):
      return true
  result = false

func isTailStmt(n: Cursor): bool =
  ## `n` is the list's last son, or the first of the `(type ...)` statements
  ## that end it: a local type section is checked as a whole
  ## (`semTypeSectionPhases`), so its first statement takes the others along.
  if n.stmtKind == TypeS:
    var x = n
    while x.hasMore and x.stmtKind == TypeS: skip x
    result = not x.hasMore
  else:
    result = isLastSon(n)

proc semStmtsExpr(c: var SemContext; dest: var TokenBuf; it: var Item; isNewScope: bool) =
  let before = dest.len
  let info = it.n.info
  dest.addParLe(it.n.cursorTagId, it.n.info)
  var empty = true
  # Under a `void` expected type the list is in statement position, so its
  # last son is a statement too and gets the discard rule.
  let isStmt = classifyType(c, it.typ) == VoidT
  it.n.into:
    while it.n.hasMore:
      empty = false
      if isStmt or not isTailStmt(it.n):
        semStmt c, dest, it.n, false
      else:
        semExpr c, dest, it
  dest.addParRi()
  # the list is not a symbol, even when its last son is one: a routine kind
  # here would make a call through `(expr ... anonproc)` look up symbol 0
  it.kind = NoSym
  if empty:
    # `(stmts)` produces nothing: that is `void`, not "unknown". A template whose
    # body was a `when` that compiled to nothing publishes exactly this, and its
    # expansion was then rejected as `auto` where `void` was wanted.
    producesVoid c, dest, info, it.typ
  let kind =
    if classifyType(c, it.typ) in {VoidT, AutoT}:
      (if isNewScope: ScopeTagId else: StmtsTagId)
    else: ExprTagId
  setTagAt(dest, before, TagId(kind))

proc discardCallExplicitly(dest: var TokenBuf; exPos: int; info: NifLineInfo) =
  ## Make the implicit discard of a discardable call at `dest[exPos..]`
  ## explicit: `(discard …)` is what later passes bind to a temp and destroy.
  ## A bare `(call …)` statement of a type with a destructor
  ## (`{.discardable.}` proc returning a `string`) was bound to a temp whose
  ## symbol was then left behind as a statement.
  var one = cursorAt(dest, exPos)
  # Only a call: a statement `if`/`case` is `void` and its branches were
  # discarded one by one (`semStmt`). One that still arrives typed, as an
  # `untyped` template's expansion does, is not wrapped: that would turn a
  # statement without an `else` into an expression that has no value.
  let isCall = one.exprKind in CallKinds
  skip one
  let single = cursorToPosition(dest, one) == dest.len
  endRead one
  if single and isCall:
    var val = createTokenBuf(dest.len - exPos + 2)
    for i in exPos ..< dest.len: val.add dest[i]
    dest.shrink exPos
    dest.addParLe(DiscardS, info)
    var vc = beginRead(val)
    dest.addSubtree vc
    endRead vc
    dest.addParRi()

const
  StartupFreeKinds = {StmtsS, GvarS, GletS, TvarS, TletS, # see `semLocal`
    ProcS, FuncS, ConverterS, MethodS, TypeS,
    IncludeS, ImportS, FromimportS, ImportexceptS, ExportS,
    ImportasS, ExportexceptS, CommentS, IteratorS, TemplateS, MacroS,
    BindS, MixinS, UsingS, StaticstmtS, ConstS, PragmasS, EmitS}
    ## The toplevel statements that put no code into the module's init proc:
    ## those hexer keeps at module scope (`lengcgen.isTopLevelDecl`) or drops.
    ## A `(stmts)` is none, its statements are checked one by one.

proc semStmt*(c: var SemContext; dest: var TokenBuf; n: var Cursor; isNewScope: bool) =
  let info = n.info
  # A construct that can also be an expression is a statement here: it must
  # produce nothing, so each of its branches is a statement and gets the
  # discard rule (`semStmtBranch`), whatever the order of the branches.
  let expected =
    if n.stmtKind in {IfS, CaseS, TryS, BlockS, WhenS, StmtsS, ScopeS}: c.types.voidType
    else: c.types.autoType
  var it = Item(n: n, typ: expected)
  let exPos = dest.len
  semExpr c, dest, it
  if c.phase == SemcheckBodies and not c.hasStartupCode and
      c.currentScope.kind == ToplevelScope and dest.len > exPos and
      readonlyCursorAt(dest, exPos).stmtKind notin StartupFreeKinds:
    c.hasStartupCode = true
  if it.typ.kind != Symbol and
      classifyType(c, it.typ) in {NoType, VoidT, AutoT, UntypedT}:
    discard "ok"
  else:
    # analyze the expression that was just produced:
    var ex = cursorAt(dest, exPos)
    let discardable = implicitlyDiscardable(ex, dest)
    endRead ex
    if not discardable:
      buildErr c, dest, info, "expression of type `" & typeToString(it.typ) & "` must be discarded"
    else:
      discardCallExplicitly dest, exPos, info
  n = it.n

proc semStmtCallback*(c: var SemContext; dest: var TokenBuf; n: Cursor) =
  var n = n
  let oldPhase = c.phase
  c.phase = SemcheckBodies
  semStmt c, dest, n, false
  c.phase = oldPhase

proc forceInstantiateCallback*(c: var SemContext; dest: var TokenBuf) =
  ## Force instantiation of pending generic procs. Used by exprexec to ensure
  ## generic bodies are available before compile-time evaluation.
  instantiateGenerics(c, dest)

proc semGetSize*(c: var SemContext; n: Cursor; strict=false): xint =
  getSize(n, c.g.config.bits div 8, strict)

proc sameIdent(sym: SymId; str: StrId): bool =
  result = pool.symNameId(sym) == str

proc sameIdent(a, b: SymId): bool =
  # not used yet
  result = pool.symNameId(a) == pool.symNameId(b)

proc requestRoutineInstance*(c: var SemContext; origin: SymId;
                            typeArgs: TokenBuf;
                            inferred: Table[SymId, Cursor];
                            info: NifLineInfo): ProcInstance =
  let key = typeToCanon(typeArgs, 0)
  var targetSym = c.instantiatedProcs.getOrDefault((origin, key))
  if targetSym == SymId(0):
    # Use the `.I<hash>.<mod>` instantiation naming convention (same as
    # type instantiations via `newInstSymId`). Mixing in plain `newSymId`
    # produced names like `@.0.<userMod>` that are indistinguishable from
    # regular module-local procs, so `symIsInstantiation` can't detect them
    # and downstream consumers (e.g. `exprexec.collectUsedSymsFromExpr`)
    # can't tell the body-less stub apart from a real local proc.
    #
    # Hash the canonical instantiation `(invok origin typeArgs)`, not the bare
    # `typeArgs`: two distinct generic routines that share a base name and are
    # instantiated with identical args — e.g. `Table.[]=` and `Tracker.[]=` over
    # `[SymId, HashSet[int]]` — would otherwise both mint `[]=.0.I<hash>.<mod>`
    # and collide in codegen. `newInstSymId` keeps only the base name
    # (`symWithoutModule(origin)`), so the routine identity must enter through the
    # suffix. This mirrors the type-instance path, whose suffix is hashed over
    # the `(head args)` invocation (and so already distinguishes heads), and the
    # `(invok …)` shape is the same one written into the signature's pattern
    # below, from which the origin remains recoverable for DCE.
    var instKey = createTokenBuf(typeArgs.len + 3)
    instKey.buildTree InvokeT, info:
      instKey.addSymUse(origin, info)
      instKey.add typeArgs
    let instSuffix = instToSuffix(instKey, 0)
    let targetSym = newInstSymId(c, origin, instSuffix)
    var signature = createTokenBuf(30)
    let decl = getProcDecl(origin)
    assert decl.typevars.substructureKind == TypevarsU, pool.symString(origin)
    var invokeStart = -1
    buildTree signature, decl.kind, info:
      signature.addSymDef(targetSym, info)
      signature.addDotToken() # a generic instance is not exported
      signature.copyTree decl.pattern
      # InvokeT for the generic params:
      invokeStart = signature.len
      signature.buildTree InvokeT, info:
        signature.addSymUse(origin, info)
        signature.add typeArgs
      var sc = SubsContext(params: addr inferred)
      subs(c, signature, sc, decl.params)
      let beforeRetType = signature.len
      subs(c, signature, sc, decl.retType)
      subs(c, signature, sc, decl.pragmas)
      subs(c, signature, sc, decl.effects)
      addFreshSyms(c, sc)
      signature.addDotToken() # no body

    result = ProcInstance(targetSym: targetSym, procType: cursorAt(signature, 0),
      returnType: cursorAt(signature, beforeRetType))

    # rebuild inferred as cursors to params in signature invocation
    var newInferred = initTable[SymId, Cursor]()
    var typevar = decl.typevars
    var typeArg = cursorAt(signature, invokeStart)
    typeArg = sub(typeArg) # into the (invok …); bounds the arg walk
    skip typeArg # the origin symbol
    typevar.into:  # (typevars …)
      while typevar.hasMore:
        assert typeArg.hasMore
        let sym = asLocal(typevar).name.symId
        newInferred[sym] = typeArg
        skip typevar
        skip typeArg
    assert not typeArg.hasMore

    publish targetSym, ensureMove signature

    c.instantiatedProcs[(origin, key)] = targetSym
    var req = InstRequest(
      origin: origin,
      targetSym: targetSym,
      inferred: move(newInferred),
      depth: c.instDepth + 1
    )
    for ins in c.instantiatedFrom: req.requestFrom.add ins
    req.requestFrom.add info

    c.procRequests.add ensureMove req
  else:
    let res = tryLoadSym(targetSym)
    assert res.status == LacksNothing
    var n = res.decl
    skipToReturnType n
    result = ProcInstance(targetSym: targetSym, procType: res.decl,
      returnType: n)
  assert result.returnType.kind != UnknownToken

type
  DotExprState = enum
    MatchedDotField ## matched a dot field, i.e. result is a dot expression
    MatchedDotSym ## matched a qualified identifier
    FailedDot
    InvalidDot

proc tryBuiltinDot(c: var SemContext; dest: var TokenBuf; it: var Item; lhs: Item; fieldName: StrId; info: NifLineInfo; flags: set[SemFlag]; accessToken = ""): DotExprState
proc findSumTypeBranch(sumType: TypeCursor; name: StrId): SymId

proc tryBuiltinSubscript(c: var SemContext; dest: var TokenBuf; it: var Item; lhs: Item;
                         atStart: Cursor): bool
proc semBuiltinSubscript(c: var SemContext; dest: var TokenBuf; it: var Item; lhs: Item;
                         atStart: Cursor)

proc semBaseobj(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let beforeExpr = dest.len
  var destType = default(TypeCursor)
  it.n.into: # baseobj
    destType = semLocalType(c, dest, it.n)
    if it.n.isIntLit:
      # we will recompute it via `typematch` below:
      inc it.n
    else:
      bug("expected integer literal in `baseobj` construct")
    var m = createMatch(addr c)

    var arg = Item(n: it.n, typ: c.types.autoType)
    var argBuf = createTokenBuf(16)
    semExpr c, argBuf, arg
    it.n = arg.n
    arg.n = cursorAt(argBuf, 0)

    typematch m, destType, arg
    if not m.err and m.args[0].tagEnum == BaseobjTagId:
      dest.shrink beforeExpr
      dest.add m.args
    else:
      # A downcast `(baseobj T -depth x)` (produced by an explicit
      # conversion) fails the implicit direction above when re-semmed;
      # try the flipped direction like `semConvArg` does:
      var m2 = createMatch(addr c)
      m2.flipped = true
      var matchArg = arg
      matchArg.typ = destType
      typematch m2, skipModifier(arg.typ), matchArg
      if not m2.err and m2.args[0].tagEnum == BaseobjTagId:
        dest.shrink beforeExpr
        dest.add m2.args
      else:
        # replace the partially written type so dest holds exactly one
        # (err) tree instead of `[type][err]` that readers of a single
        # tree silently truncate to the bare type:
        dest.shrink beforeExpr
        c.typeMismatch dest, it.n.endInfo, arg.typ, destType
  commonType c, dest, it, beforeExpr, destType

proc addMaybeBaseobjConv(c: var SemContext; dest: var TokenBuf; m: var Match; beforeExpr: int) =
  if m.args[0].tagEnum == BaseobjTagId:
    dest.shrink beforeExpr
    dest.add m.args
    # reopen the tree as the caller will close it for us!
    dest.reopenLastTree beforeExpr
  else:
    dest.add m.args

func isStringLiteral(n: Cursor): bool =
  # supposing it's a string type
  result = n.isStringLit or n.exprKind == SufX

proc skipRangeBase(t: TypeCursor): TypeCursor =
  ## `range[lo..hi]` as the ordinal it is carved out of. Its value
  ## representation *is* the base type's, which is why `isCastableType` below
  ## looks through it too. A base that is a symbol (an enum, a distinct type)
  ## is resolved like the unranged type is by `skipDistinct`.
  result = t
  if result.typeKind == RangetypeT:
    inc result # past the tag, to the base type
    var isDistinct = false
    result = skipDistinct(result, isDistinct)

proc semConvArg(c: var SemContext; dest: var TokenBuf; destType: Cursor; arg: Item; info: NifLineInfo; beforeExpr: int) =
  const
    IntegralTypes = {FloatT, CharT, IntT, UIntT, BoolT, EnumT, HoleyEnumT, AnumT}

  var srcType = skipModifier(arg.typ)

  # A symchoice that the destination type can narrow: an enum field, or an
  # overloaded routine passed where a routine type is expected.
  if arg.n.exprKind in {OchoiceX, CchoiceX}:
    let matchedSym = tryNarrowChoice(addr c, arg.n, destType)
    if matchedSym != SymId(0):
      # The narrowed routine is emitted bare; a closure destination still
      # needs the `toClosure` conversion a direct argument would get.
      if needsClosureConversion(destType, matchedSym):
        dest.addParLe ToClosureX, info
        dest.addSymUse(matchedSym, info)
        dest.addParRi()
      else:
        dest.addSymUse(matchedSym, info)
      return
    # If we couldn't resolve it, fall through to normal error handling

  # distinct type conversion?
  var isDistinct = false
  # also skips to type body for symbols:
  let destBase = skipDistinct(destType, isDistinct)
  let srcBase = skipDistinct(srcType, isDistinct)

  if arg.n.exprKind == ErrX:
    # the operand's own error is the diagnostic, as in `semCast`
    dest.addSubtree arg.n
  elif destBase.typeKind == CstringT and isStringType(srcBase):
    if isStringLiteral(skipConstString(arg.n)):
      discard "ok"
      dest.addSubtree arg.n
    else:
      c.buildErr dest, info, "Only string literals and const strings can be converted to cstring. Use `toCString` for safe conversion."
  elif (skipRangeBase(destBase).typeKind in IntegralTypes and
        skipRangeBase(srcBase).typeKind in IntegralTypes) or
     (destBase.isSomeStringType and srcBase.isSomeStringType) or
     (destBase.containsGenericParams or srcBase.containsGenericParams):
    # A `range[lo..hi]` on either side is an ordinary integral conversion:
    # `uint64(x)` with `x: Natural` converts the ordinal it carries. Converting
    # *into* a range still owes `lo <= value <= hi`, and that obligation is
    # discharged at the conversion site by the contract analysis
    # (`contracts_fir.checkRangeAssign`), not here.
    discard "ok"
    # XXX Add hderef here somehow
    dest.addSubtree arg.n
  elif isDistinct:
    var matchArg = Item(n: arg.n, typ: srcBase)
    var m = createMatch(addr c)
    typematch m, destBase, matchArg
    if m.err:
      c.typeMismatch dest, info, arg.typ, destType
    else:
      # distinct type conversions can also involve conversions
      # between different integer sizes or object types and then
      # `m.args` contains these so use them here:
      dest.add m.args
      # retag the wrapping `(conv ...)` as `(dconv ...)` so later phases
      # (e.g. derefs.nim) recognize it as a distinct conversion, which is
      # lvalue-preserving and therefore passable to `var T` parameters.
      if dest[beforeExpr].exprKind == ConvX:
        setTagAt(dest, beforeExpr, TagId(DconvX)) # keeps the sealed jump
  else:
    # maybe object types with an inheritance relation?
    var matchArg = arg
    var m = createMatch(addr c)
    typematch m, destType, matchArg
    if not m.err:
      addMaybeBaseobjConv(c, dest, m, beforeExpr)
    else:
      # also try the other direction:
      var m = createMatch(addr c)
      m.flipped = true
      matchArg.typ = destType
      typematch m, srcType, matchArg
      if not m.err:
        addMaybeBaseobjConv(c, dest, m, beforeExpr)
      else:
        c.typeMismatch dest, info, arg.typ, destType
  # "`T(a)` is an L-value if `a` is an L-value and
  # `typeEqualsOrDistinct(T, typeof(a))` holds": such a conversion is the
  # location-preserving `(dconv ...)`, as in the `isDistinct` branch
  if sameTrees(destBase, srcBase) and isAddressable(arg.n) and
      dest[beforeExpr].exprKind == ConvX:
    setTagAt(dest, beforeExpr, TagId(DconvX)) # keeps the sealed jump

proc isCastableType(t: TypeCursor): bool =
  const IntegralTypes = {FloatT, CharT, IntT, UIntT, BoolT, PointerT, CstringT,
                         RefT, PtrT, NiltT, EnumT, HoleyEnumT, AnumT}
  var t = t
  if t.typeKind == RangetypeT:
    # `range[0..255]` casts exactly like the ordinal it is carved out of: the
    # value representation is the base type's and `cast` is precisely the
    # operation that says "skip the range check". `system/setops`'s `items`
    # iterator needs this to walk a `set[range[…]]` at all.
    inc t # past the tag, to the base type
  if t.typeKind == SetT:
    # a set that fits a machine word is a bit field (`uintN` in the backend),
    # so `cast[set[E]](someInt)` and back is the usual flags idiom:
    var err = false
    let size = asSigned(bitsetSizeInBytes(t.childCursor), err)
    result = not err and size <= 8
  elif t.typeKind == ProctypeT:
    # a non-closure proc is a code pointer, castable from and to `pointer`;
    # a closure is a (code, env) pair:
    result = not procHasPragma(t, ClosureP)
  else:
    result = t.typeKind in IntegralTypes or isEnumType(t)

proc semCast(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let beforeExpr = dest.len
  let info = it.n.info
  var destType = default(TypeCursor)
  var x = Item(n: it.n, typ: c.types.autoType)
  var beforeArg = dest.len
  takeInto dest, it.n:
    destType = semLocalType(c, dest, it.n)
    x.n = it.n
    # XXX Add hderef here somehow
    beforeArg = dest.len
    semExpr c, dest, x
    it.n = x.n

  var srcType = skipModifier(x.typ)

  # distinct type conversion?
  var isDistinct = false
  # also skips to type body for symbols:
  let destBase = skipDistinct(destType, isDistinct)
  let srcBase = skipDistinct(srcType, isDistinct)
  if dest[beforeArg].exprKind == ErrX or destType.typeKind == ErrT:
    # already produced an error, continue with the destination type:
    it.typ = destType
  elif sameTrees(destBase, srcBase):
    commonType c, dest, it, beforeExpr, destType
  elif destBase.isCastableType and srcBase.isCastableType:
    commonType c, dest, it, beforeExpr, destType
  elif containsGenericParams(srcType) or containsGenericParams(destType) or
      srcBase.typeKind in {UntypedT, TypedT}:
    commonType c, dest, it, beforeExpr, destType
  else:
    dest.shrink beforeExpr
    c.buildErr dest, info, "cannot `cast` between types " & typeToString(srcType) & " and " & typeToString(destType)

proc semLocalTypeExpr(c: var SemContext; dest: var TokenBuf; it: var Item)
proc yieldsSumTypeConstr(c: var SemContext; n: Cursor): bool

proc semReturnType(c: var SemContext; dest: var TokenBuf; n: var Cursor): TypeCursor =
  result = semLocalType(c, dest, n, InReturnTypeDecl)

include semcompat
include semcall

func objBody(td: TypeDecl): Cursor {.inline.} =
  # see also `objtypeImpl`
  result = td.body
  # old ref object types:
  if result.typeKind in {RefT, PtrT}:
    inc result

func skipInvoke(t: var Cursor): Cursor {.inline.} =
  ## if `t` is an invocation, skips to root sym and returns start of args,
  ## otherwise returns `default(Cursor)`. Both cursors are bounded to the
  ## invocation's children so `hasMore` stops at its (possibly elided) close.
  if t.typeKind == InvokeT:
    t = sub(t)
    result = t
    inc result
  else:
    result = default(Cursor)

proc genericRootSym(td: TypeDecl): SymId =
  result = td.name.symId
  if td.typevars.typeKind == InvokeT:
    var root = td.typevars
    inc root
    assert root.isSymbol
    result = root.symId

proc bindInvokeArgs(decl: TypeDecl; invokeArgs: Cursor): Table[SymId, Cursor] =
  ## returns a mapping of invocation arguments to typevars of a type
  result = initTable[SymId, Cursor]()
  if invokeArgs != default(Cursor):
    var typevar = decl.typevars
    assert typevar.substructureKind == TypevarsU
    var arg = invokeArgs
    typevar.into TypevarsU:
      while arg.hasMore:
        let tv = asLocal(typevar)
        assert isTypevarLike(tv.kind)
        result[tv.name.symId] = arg
        skip typevar
        skip arg
      while typevar.hasMore: skip typevar  # mop-up if arg ran out first

proc bindSubsInvokeArgs(c: var SemContext; decl: TypeDecl; buf: var TokenBuf;
                        prevBindings: Table[SymId, Cursor];
                        invokeArgs: Cursor): Table[SymId, Cursor] =
  ## same as `bindInvokeArgs` but substitutes the given arguments
  ## based on `prevBindings`,
  ## substituted arguments are built into `buf` which must live as long as
  ## the returned bindings
  if invokeArgs != default(Cursor):
    buf = createTokenBuf(16)
    var sc = SubsContext(params: addr prevBindings)
    var arg = invokeArgs
    while arg.hasMore:
      subs(c, buf, sc, arg)
      skip arg
    # no sentinel ParRi: closeTag asserts on it and `bindInvokeArgs`
    # walks the flat buffer hasMore-bounded
    result = bindInvokeArgs(decl, beginRead(buf))
  else:
    result = initTable[SymId, Cursor]()

proc findObjFieldAux(c: var SemContext; t: Cursor; name: StrId; bindings: Table[SymId, Cursor]; level = 0): ObjField =
  assert t.typeKind == ObjectT
  var n = t
  n = sub(n) # skip `(object` token; bound the walk, `n` is a copy
  var baseType = n
  skip n, SkipType # skip basetype
  var iter = initObjFieldIter()
  while nextField(iter, n):
    let isGuarded = n.substructureKind == GfldU
    let field = takeLocal(n, SkipFinalParRi)
    if field.name.isSymbolDef and sameIdent(field.name.symId, name):
      var typ = field.typ
      if bindings.len != 0:
        # fields in generic type AST contain generic params of the type
        # for invoked object types, bindings are built from the given arguments
        # and the field type is instantiated based on them here
        typ = instantiateType(c, typ, bindings)
      return ObjField(sym: field.name.symId, level: level, typ: typ,
                      exported: not field.exported.isDotToken,
                      guarded: isGuarded, rootOwner: SymId(0))
  if baseType.isDotToken:
    result = ObjField(level: -1)
  else:
    if baseType.typeKind in {RefT, PtrT}:
      inc baseType
    let baseInvokeArgs = skipInvoke(baseType)
    if baseType.isSymbol:
      let decl = getTypeSection(baseType.symId)
      if decl.kind != TypeY:
        error "invalid parent object type", baseType
      let objType = decl.objBody
      # build bindings for parent type:
      var newBindingBuf = initTokenBuf()
      let newBindings = bindSubsInvokeArgs(c, decl, newBindingBuf, bindings, baseInvokeArgs)
      result = findObjFieldAux(c, objType, name, newBindings, level+1)
      if result.level == level+1:
        result.rootOwner = genericRootSym(decl)
    else:
      # maybe error
      result = ObjField(level: -1)

proc visibilityModule(c: SemContext; info: NifLineInfo): string =
  ## The module the code at `info` was written in — what private field
  ## visibility is judged against.
  ##
  ## Inside an expansion the tree mixes two provenances: the expanded routine's
  ## body (which came from `frame.file`) and the call-site arguments
  ## substituted into it (which did not). Only the former belongs to the
  ## expanded routine's module; an argument is the caller's own code and stays
  ## judged against the module being compiled. Walking outwards handles
  ## expansions nested inside expansions.
  ##
  ## Comparing `FileId`s is enough unless `--inlineframes:on` forged some
  ## filenames: a forged name is interned under its own `FileId`, so an
  ## expansion's tokens would stop matching the owner's raw id. Only then is
  ## the comparison lifted to the *real* file (see `comesfrom`), which costs a
  ## string compare per frame and is why the id path stays.
  result = c.thisModuleSuffix
  if c.visOwner.len > 0 and info.file.isValid:
    if not c.g.config.inlineFrames:
      var i = c.visOwner.len - 1
      while i >= 0:
        if c.visOwner[i].file == info.file.uint32:
          result = c.visOwner[i].module
          break
        dec i
    else:
      let infoFile = realFile(pool.filenames[info.file])
      var i = c.visOwner.len - 1
      while i >= 0:
        let ownerId = FileId(c.visOwner[i].file)
        if ownerId.isValid and realFile(pool.filenames[ownerId]) == infoFile:
          result = c.visOwner[i].module
          break
        dec i

proc findObjFieldConsiderVis(c: var SemContext; decl: TypeDecl; name: StrId;
                              bindings: Table[SymId, Cursor];
                              info: NifLineInfo;
                              bypassVis = false;
                              tokenModule = ""): ObjField =
  ## `tokenModule` is the module named by the input's access token, if it
  ## carried one: the module that access was written in, which is what its
  ## visibility must be judged against no matter where it is re-checked.
  let impl = decl.objBody
  result = findObjFieldAux(c, impl, name, bindings)
  if not bypassVis or (tokenModule.len > 0 and tokenModule != AlreadyChecked):
    # Two things bypass the check outright: an object constructor whose field
    # is already a resolved Symbol (an earlier pass validated it and there is
    # no module to compare against), and the `AlreadyChecked` token, which
    # `exprexec` stamps because its sub-compile runs under a synthesized module
    # suffix that cannot match any real one. A token naming a real module is
    # not a bypass: it says which module to judge against.
    if result.level == 0:
      result.rootOwner = genericRootSym(decl)
    if result.level >= 0:
      # check visibility
      var visible = false
      if result.exported:
        visible = true
      else:
        let owner = result.rootOwner
        if owner == SymId(0):
          visible = true
        else:
          # Judge against the module this code was written in, not the module
          # being compiled: a template/macro body or a `{.untyped.}` generic
          # body reaches sem in the consumer's module but belongs to its own.
          # `c.routine.inInst` used to disable the check here instead, which
          # also disabled it for `untyped` template arguments semchecked for
          # the first time at a call site that cannot see the field (#1988).
          let visMod =
            if tokenModule.len > 0: tokenModule
            else: visibilityModule(c, info)
          let ownerModule = pool.symModule(owner)
          visible = ownerModule == "" or ownerModule == visMod
      if not visible:
        # treat as undeclared
        result = ObjField(level: -1)
  elif bypassVis and result.level == 0:
    result.rootOwner = genericRootSym(decl)

proc semQualifiedIdent(c: var SemContext; dest: var TokenBuf; module: SymId; ident: StrId; info: NifLineInfo): Sym =
  # mirrors semIdent
  let insertPos = dest.len
  let count =
    if module == c.selfModuleSym:
      buildSymChoiceForSelfModule(c, dest, ident, info)
    else:
      buildSymChoiceForForeignModule(c, dest, module, ident, info)
  if count == 1:
    # Read the single candidate back out, then roll the choice away and write
    # a plain sym use in its place. The two cursors have to be RELEASED before
    # the `shrink`: each holds an rc ref on `dest`'s CursorOwner, and
    # `prepareMutation` then takes its copying branch and duplicates the whole
    # buffer instead of the no-copy detach — the same trap `commonType` above
    # spells out. This is by far the hottest instance of it: every identifier
    # that resolves to exactly one symbol goes through here, and on `sem.nim`
    # that was 41,385 whole-buffer copies, 3.96 GB of `memcpy`, 28 % of
    # nimsem's instructions.
    var choice = readonlyCursorAt(dest, insertPos)
    var only = childCursor(choice)
    let sym = only.symId
    endRead only
    endRead choice
    expectUnique dest
    dest.shrink insertPos
    dest.addSymUse(sym, info)
    result = fetchSym(c, sym)
  else:
    result = Sym(kind: if count == 0: NoSym else: CchoiceY)

proc mustBeCalled(c: var SemContext; dest: var TokenBuf; info: NifLineInfo;
                  r: Routine; name: SymId) =
  ## `r` has no address (`hasNoAddress`) and is used as a value.
  let what = if r.exported.isTagLit: "magic" else: $r.kind
  c.buildErr dest, info, what & " '" & pool.symBasename(name) & "' must be called"

proc semExprSym(c: var SemContext; dest: var TokenBuf; it: var Item; s: Sym; start: int;
                flags: set[SemFlag]; nearestIsUnique = false)

proc findEnumField(decl: EnumDecl; name: StrId): SymId =
  result = SymId(0)
  var f = decl.body
  f.into:
    skip f, SkipType
    if decl.kind == AnumT:
      skip f, AnyType
    while f.hasMore:
      let field = takeLocal(f, SkipFinalParRi)
      let symId = field.name.symId
      let basename = pool.symBasename(symId)
      let strId = pool.strings.getOrIncl(basename)
      if name == strId:
        return symId

proc tryBuiltinDot(c: var SemContext; dest: var TokenBuf; it: var Item; lhs: Item; fieldName: StrId;
                   info: NifLineInfo; flags: set[SemFlag];
                   accessToken = ""): DotExprState =
  ## `accessToken` is the module named by the input `(dot …)`'s access token,
  ## or "" when it carried none.
  let exprStart = dest.len
  let expected = it.typ
  dest.addParLe(DotX, info)
  dest.addSubtree lhs.n
  result = FailedDot
  if fieldName == StrId(0):
    # fatal error
    c.buildErr dest, info, "identifier after `.` expected"
    result = InvalidDot
  else:
    # Module-qualified `module.sym` before type-based dispatch; see dotLhsModuleSym.
    let moduleSym = dotLhsModuleSym(lhs)
    if moduleSym != SymId(0):
      result = MatchedDotSym
      dest.shrink exprStart
      let s = semQualifiedIdent(c, dest, moduleSym, fieldName, info)
      if s.kind == NoSym:
        # A module qualifier has no UFCS fallback, so a miss is a hard failure
        # and every caller gets to say "undeclared identifier in module".
        # `AllowUndeclared` (how `a.b(x)` stays open for `b(a, x)`) must not
        # suppress it: leaving the bare identifier behind made overload
        # resolution fail later with no name left to report, i.e. the
        # "undeclared identifier: ''" of nim-lang/nimony#2308.
        dest.shrink exprStart
        return FailedDot
      semExprSym c, dest, it, s, exprStart, flags
      return
    let t = skipModifierAndOwned(lhs.typ)
    var root = t
    var doDeref = false # maybe arbitrary number of derefs for compat mode
    if root.typeKind in {RefT, PtrT}:
      doDeref = true
      inc root
    let invokeArgs = skipInvoke(root)
    if root.isSymbol:
      let decl = getTypeSection(root.symId)
      if decl.kind == TypeY:
        var objType = decl.body
        # old ref object types:
        if objType.typeKind in {RefT, PtrT}:
          doDeref = true
          inc objType
        if objType.typeKind == ObjectT:
          # build bindings for invoked object type to get proper field type:
          let bindings = bindInvokeArgs(decl, invokeArgs)
          let field = findObjFieldConsiderVis(c, decl, fieldName, bindings, info,
                                              bypassVis = BypassFieldVis in flags,
                                              tokenModule = accessToken)
          if field.level >= 0 and field.guarded and c.inUncheckedAccess == 0 and
              BypassGuardedCheck notin flags:
            dest.shrink exprStart
            c.buildErr dest, info,
              "field '" & pool.strings[fieldName] & "' can only be accessed in a pattern matching `case` branch"
            # the open DotX was shrunk away; don't fall through to its close
            return InvalidDot
          elif field.level >= 0:
            result = MatchedDotField
            if doDeref:
              dest.retagAt(exprStart, DdotX, info)
            dest.addSymUse(field.sym, info)
            dest.addIntLit(field.level, info)
            if not field.exported:
              # Emit the access token: the module this access was written in.
              # Later re-checks (template expansion, generic instantiation,
              # exprexec serialization) happen in a different module, so they
              # judge the access against this suffix rather than against
              # whichever module they are running in. Never replace a token
              # that is already there: it records the original authorization.
              let token =
                if accessToken.len > 0: accessToken
                elif c.inGenericDefinition > 0 and
                    c.refObjOwners.getOrDefault(field.rootOwner, field.rootOwner) in c.perInstanceTypes:
                  # a local type that every instance declares its own copy of,
                  # in the instantiating module, which no longer compares with
                  # this one: the access is authorized here, once. A local type
                  # that uses no typevar is declared once, here, and needs none.
                  AlreadyChecked
                else: visibilityModule(c, info)
              dest.addStrLit(token, info)
            it.typ = field.typ # will be fit later with commonType
            it.kind = FldY
          else:
            dest.addIdent(fieldName, info)
        else:
          # typevars reach here, maybe return untyped state
          # though probably better to fail if this is a call, i.e. `x.int`
          dest.addIdent(fieldName, info)
      else:
        dest.addIdent(fieldName, info)
    elif t.typeKind == TupleT:
      var tup = t
      var i = 0
      tup.into:  # (tuple …)
        while tup.hasMore:
          var field = asTupleField(tup)
          if field.kind == KvU:
            let name = takeIdent(field.name)
            if name == fieldName:
              dest.retagAt(exprStart, TupatX, info)
              dest.addIntLit(i, info)
              it.typ = field.typ # will be fit later with commonType
              result = MatchedDotField
              while tup.hasMore: skip tup  # mop-up before exit
              break
          skip tup
          inc i
      if result != MatchedDotField:
        dest.addIdent(fieldName, info)
        dest.addIntLit(0, info)
    elif t.typeKind == TypedescT:
      var tval = t
      inc tval
      if tval.isSymbol:
        let decl = getTypeSection(tval.symId)
        if decl.kind == TypeY:
          tval = decl.body
      # A qualified enum field `Foo.Bar`, or a sum type's branch `T.Branch`,
      # which a call turns into `T`'s constructor:
      let field =
        if tval.typeKind in {EnumT, OnumT, AnumT}: findEnumField(asEnumDecl(tval), fieldName)
        else: findSumTypeBranch(t.childCursor, fieldName)
      if field != SymId(0):
        result = MatchedDotSym
        recordSymUses c, lhs.n # `Foo` in `Foo.Bar` vanishes; idetools need it
        dest.shrink exprStart
        dest.addSymUse(field, info)
        let s = Sym(kind: EfldY, name: field, pos: ImportedPos) # placeholder pos
        semExprSym c, dest, it, s, exprStart, flags
        return
      else:
        dest.addIdent(fieldName, info)
    else:
      dest.addIdent(fieldName, info)
  dest.addParRi()
  if result == MatchedDotField:
    commonType c, dest, it, exprStart, expected

proc semDot(c: var SemContext; dest: var TokenBuf, it: var Item; flags: set[SemFlag]) =
  let exprStart = dest.len
  let info = it.n.info
  let expected = it.typ
  # read through the dot expression first:
  let dotStart = it.n
  it.n = sub(it.n) # skip tag
  let lhsOrig = it.n
  var lhsBuf = createTokenBuf(4)
  var lhs = Item(n: it.n, typ: c.types.autoType)
  semExpr c, lhsBuf, lhs, {AllowModuleSym}
  it.n = lhs.n
  lhs.n = cursorAt(lhsBuf, 0)
  let fieldNameCursor = it.n
  let fieldName = takeIdent(it.n)
  # skip optional inheritance depth:
  if it.n.isIntLit:
    inc it.n
  # optional access-token StrLit: the module this dot expression was written
  # in, stamped when it was first type-checked with visibility.
  var innerFlags = flags
  var accessToken = ""
  if fieldNameCursor.isSymbol:
    innerFlags.incl BypassGuardedCheck
  if it.n.isStringLit:
    innerFlags.incl BypassFieldVis
    accessToken = pool.strings[it.n.strId]
    inc it.n
  it.n = dotStart; skip it.n
  # now interpret the dot expression:
  let state = tryBuiltinDot(c, dest, it, lhs, fieldName, info, innerFlags, accessToken)
  if state == FailedDot and dotLhsModuleSym(lhs) != SymId(0):
    dest.shrink exprStart
    c.buildErr dest, info, "undeclared identifier in module: '" & pool.strings[fieldName] & "'"
  elif state == FailedDot:
    # attempt a dot call, i.e. build b(a) from a.b
    dest.shrink exprStart
    var callBuf = createTokenBuf(16)
    callBuf.addParLe(CallX, info)
    callBuf.addSubtree fieldNameCursor
    callBuf.addSubtree lhs.n # add lhs as first argument
    callBuf.addParRi()
    var call = Item(n: cursorAt(callBuf, 0), typ: expected)
    semCall c, dest, call, flags, DotCall, lhsOrig
    it.typ = call.typ

proc semWhile(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let info = it.n.info
  takeInto dest, it.n:
    # The condition is re-evaluated inside the loop, so a declaration in it
    # (`while (let s = f(); s > 0)`) is a loop local, never a global (#2794).
    withNewScope c:
      semBoolExpr c, dest, it.n
      inc c.routine.inLoop
      c.routine.breakTargets.add SymId(0)
      withNewScope c:
        semLoopBody c, dest, it.n
      discard c.routine.breakTargets.pop()
      dec c.routine.inLoop
  producesVoid c, dest, info, it.typ

proc semBlock(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let info = it.n.info
  takeInto dest, it.n:
    inc c.routine.inBlock
    let anonBreaks = AnonBlockBreaksFeature in c.features
    withNewScope c:
      if it.n.isDotToken and not anonBreaks:
        takeTree dest, it.n
      else:
        # Under `anonBlockBreaks` an unlabeled `break` can leave this block, so
        # an anonymous one gets a label nobody can spell for it to name.
        var anonLabel = createTokenBuf(1)
        var label = it.n
        if label.isDotToken:
          anonLabel.addIdent "`blk", label.info
          label = beginRead(anonLabel)
        let delayed = handleSymDef(c, dest, label, BlockY)
        c.addSym dest, delayed
        # A label that is already a symbol (a re-checked or template-expanded
        # block) is not in scope, so `break` finds it through this entry: it
        # has to be a `(block :label (stmts))` for its kind to be `BlockY` (#2640).
        var decl = createTokenBuf(3)
        decl.buildTree BlockS, delayed.info:
          decl.addSymDef delayed.s.name, delayed.info
          decl.buildTree StmtsS, delayed.info: discard # the body is not part of the entry
        programs.publish delayed.s.name, decl, c.phase
        skip it.n # the label (or the dot it replaced)
        if anonBreaks: c.routine.breakTargets.add delayed.s.name

      semStmtBranch c, dest, it, true
      if anonBreaks: discard c.routine.breakTargets.pop()
    dec c.routine.inBlock
  if typeKind(it.typ) == AutoT:
    producesVoid c, dest, info, it.typ

proc semBreak(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let info = it.n.info
  takeInto dest, it.n:
    if c.routine.inLoop+c.routine.inBlock == 0:
      buildErr c, dest, info, "`break` only possible within a loop or a `block` statement"
      skip it.n
    else:
      if it.n.isDotToken:
        # An unlabeled `break` leaves the innermost loop; the Final IR reads
        # `(break .)` that way. Under `anonBlockBreaks` the innermost `block`
        # may come first and is then named explicitly.
        let targets = addr c.routine.breakTargets
        if targets[].len > 0 and targets[][^1] != SymId(0):
          dest.addSymUse targets[][^1], it.n.info
          inc it.n
        elif c.routine.inLoop > 0:
          takeTree dest, it.n
        else:
          buildErr c, dest, info,
            "`break` without a label only leaves a loop; to leave a `block`, name it and use `break <name>`"
          skip it.n
      else:
        let labelInfo = it.n.info
        var a = Item(n: it.n, typ: c.types.autoType)
        semExpr(c, dest, a)
        if a.kind != BlockY:
          buildErr c, dest, labelInfo, "`break` needs a block label"
        it.n = a.n
  producesNoReturn c, dest, info, it.typ

proc semContinue(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let info = it.n.info
  takeInto dest, it.n:
    if c.routine.inLoop == 0:
      buildErr c, dest, info, "`continue` only possible within a loop"
      skip it.n
    else:
      wantDot c, dest, it.n, "`continue` cannot have a label"
  producesNoReturn c, dest, info, it.typ

const NestedExportErr = "only toplevel declarations can be exported"

proc isNestedExport(c: var SemContext; n: Cursor): bool =
  n.isIdent and pool.strings[n.strId] == "x" and c.currentScope.kind != ToplevelScope

proc handleExportMarker(c: var SemContext; dest: var TokenBuf; n: var Cursor): bool =
  result = false
  if n.isDotToken:
    dest.addSubtree n
    inc n
  elif n.isIdent and pool.strings[n.strId] == "x":
    if c.currentScope.kind != ToplevelScope:
      buildErr c, dest, n.info, NestedExportErr
    else:
      result = true
      dest.addSubtree n
    inc n
  elif n.isTagLit:
    # export marker could have been turned into a NIF tag
    takeTree dest, n
    result = true
  else:
    buildErr c, dest, n.info, "expected '.' or 'x' for an export marker"

proc wantExportMarker(c: var SemContext; dest: var TokenBuf; n: var Cursor) =
  discard handleExportMarker(c, dest, n)

proc insertType(c: var SemContext; dest: var TokenBuf; typ: TypeCursor; patchPosition: int) =
  let t = skipModifier(typ)
  dest.insert t, patchPosition

proc patchType(c: var SemContext; dest: var TokenBuf; typ: TypeCursor; patchPosition: int) =
  let t = skipModifier(typ)
  dest.replace t, patchPosition

proc uniqueTypeCandidate(c: var SemContext; dest: var TokenBuf; choiceAt: int): SymId =
  ## The one type in the symbol choice at `choiceAt`, or `SymId(0)` if there are
  ## none or several.
  result = SymId(0)
  var types = 0
  var choice = readonlyCursorAt(dest, choiceAt)
  var a = choice.childCursor
  while a.hasMore:
    if a.isSymbol and fetchSym(c, a.symId).kind in {TypeY, TypevarY}:
      result = a.symId
      inc types
    inc a
  endRead a
  endRead choice
  if types != 1: result = SymId(0)

proc semIdentImpl(c: var SemContext; dest: var TokenBuf; n: var Cursor; ident: StrId;
                  flags: set[SemFlag]; nearestIsUnique: var bool): Sym =
  let mode =
    if AllowOverloads in flags: FindOverloads
    else: InnerMost
  let insertPos = dest.len
  let info = n.endInfo
  var count = buildSymChoice(c, dest, ident, info, mode, nearestIsUnique)
  if count == 0 and c.deferredLocals.hasKey(ident):
    # On-demand resolution (nim-lang/nimony#1974): a signature-phase `when`
    # condition referenced a toplevel let/var that is otherwise deferred to
    # the body phase. (The condition is folded with `c.phase` temporarily
    # forced to SemcheckBodies, so we key off `deferredLocals` — which is
    # only populated during phase 2 — rather than the current phase.) Drive
    # just its signature now, then retry the lookup.
    dest.shrink insertPos
    discard resolveDeferredLocal(c, ident)
    count = buildSymChoice(c, dest, ident, info, mode, nearestIsUnique)
  if count > 1 and PreferTypes in flags:
    # In a type position only a type can stand, so its one type candidate is
    # what the name means, as in Nim: nifcore's enum field `NifKind.Symbol`
    # next to a type `Symbol` of another module is no ambiguity there.
    let typeSym = uniqueTypeCandidate(c, dest, insertPos)
    if typeSym != SymId(0):
      expectUnique dest
      dest.shrink insertPos
      dest.addSymUse(typeSym, info)
      return fetchSym(c, typeSym)
  if count == 1:
    # Read the single candidate back out, then roll the choice away and write
    # a plain sym use in its place. The two cursors have to be RELEASED before
    # the `shrink`: each holds an rc ref on `dest`'s CursorOwner, and
    # `prepareMutation` then takes its copying branch and duplicates the whole
    # buffer instead of the no-copy detach — the same trap `commonType` above
    # spells out. This is by far the hottest instance of it: every identifier
    # that resolves to exactly one symbol goes through here, and on `sem.nim`
    # that was 41,385 whole-buffer copies, 3.96 GB of `memcpy`, 28 % of
    # nimsem's instructions.
    var choice = readonlyCursorAt(dest, insertPos)
    var only = childCursor(choice)
    let sym = only.symId
    endRead only
    endRead choice
    expectUnique dest
    dest.shrink insertPos
    dest.addSymUse(sym, info)
    result = fetchSym(c, sym)
  else:
    result = Sym(kind: if count == 0: NoSym else: CchoiceY)

proc semIdentImpl(c: var SemContext; dest: var TokenBuf; n: var Cursor; ident: StrId;
                  flags: set[SemFlag]): Sym =
  var nearestIsUnique = false
  result = semIdentImpl(c, dest, n, ident, flags, nearestIsUnique)

proc semIdent(c: var SemContext; dest: var TokenBuf; n: var Cursor; flags: set[SemFlag]): Sym =
  result = semIdentImpl(c, dest, n, n.strId, flags)
  inc n

proc semQuoted(c: var SemContext; dest: var TokenBuf; n: var Cursor; flags: set[SemFlag];
               nearestIsUnique: var bool): Sym =
  var at = n # the name's position is the quoted node's
  let nameId = takeUnquoted(n)
  result = semIdentImpl(c, dest, at, nameId, flags, nearestIsUnique)

proc semQuoted(c: var SemContext; dest: var TokenBuf; n: var Cursor; flags: set[SemFlag]): Sym =
  var nearestIsUnique = false
  result = semQuoted(c, dest, n, flags, nearestIsUnique)

proc addWithInfoRewrite(dest: var TokenBuf; n: var Cursor; info: NifLineInfo) =
  ## Copies the tree/token at `n`, rewriting every token's line info to
  ## `info`. Structure-aware, so the (possibly elided) closes stay balanced.
  if n.isTagLit:
    dest.addParLe(n.cursorTagId, info)
    n.into:
      while n.hasMore:
        addWithInfoRewrite(dest, n, info)
      dest.addParRi(info)
  else:
    dest.add n.load
    inc n

proc maybeInlineMagic(c: var SemContext; dest: var TokenBuf; res: LoadResult): bool {.discardable.} =
  ## Returns true when the trailing symbol was replaced with a magic's tree.
  ## Callers must not infer this from `dest.len` growth: an empty magic such
  ## as `(cstring)` occupies exactly one token under `-d:virtualParRi`, the
  ## same as the symbol it replaces.
  result = false
  if res.status == LacksNothing:
    var n = res.decl
    inc n # skip the symbol kind
    if n.isSymbolDef:
      inc n # skip the SymbolDef
      if n.isTagLit and n.exprKind != ErrX: # an error is not a magic
        result = true
        # ^ export marker position has a `(`? If so, it is a magic!
        # The trailing symbol occupies its token plus any line-info suffix:
        # find the atom's head so the whole atom is replaced.
        var atomStart = dest.len-1
        # Raw token reads for the scan: `readonlyCursorAt` mints a CursorOwner
        # header for the buffer, and a cursor still holding a ref at the
        # `shrink` below turns it into a full copy of `dest`. The line info is
        # the one thing a bare `NifToken` cannot answer, so that read keeps a
        # cursor — and releases it before the mutation.
        while dest[atomStart].kind in {ExtendedSuffix, LineInfoLit}:
          dec atomStart
        var atom = readonlyCursorAt(dest, atomStart)
        let info = atom.info
        endRead atom
        var tag = n.cursorTagId
        if cast[TagEnum](tag) == IsmainmoduleTagId:
          c.queriedIsMain = true
          if IsMain in c.moduleFlags:
            tag = TagId(TrueTagId)
          else:
            tag = TagId(FalseTagId)
        # Replace the trailing symbol with a properly registered open tag —
        # an in-place `dest.retagAt(i, ...)` would bypass the open-tags
        # bookkeeping and misseal every enclosing scope.
        expectUnique dest
        dest.shrink atomStart
        dest.addParLe(tag, info)
        n.into:
          while n.hasMore:
            addWithInfoRewrite(dest, n, info)
          dest.addParRi(info)

proc exprToType(c: var SemContext; dest: var TokenBuf; exprType: Cursor; start: int; context: TypeDeclContext; info: NifLineInfo) =
  case exprType.typeKind
  of TypedescT:
    let named = readonlyCursorAt(dest, start)
    if named.isSymbol and c.inlinedAlias == NoSymId and
        c.templCallInfos.len == c.inlinedAliasDepth:
      c.inlinedAlias = named.symId
    dest.shrink start
    var base = exprType
    base = sub(base)
    if not base.hasMore:
      # A bare `typedesc` carrying no concrete base type, e.g. a `T: typedesc`
      # parameter used as a type (`proc f(T: typedesc): Box[T]`). nimony has no
      # implicit-generic `typedesc` params, so there is nothing to inline here.
      # Report it instead of tripping the `addSubtree` "cursor at end?" assert.
      c.buildErr dest, info, "'typedesc' without a concrete type cannot be used as a type; use an explicit generic parameter such as `proc f[T](x: typedesc[T])`"
    else:
      dest.addSubtree base
  of ErrT, AutoT:
    # propagate error
    discard
  of NoType, AtT, AndT, OrT, NotT, ProcT, FuncT, IteratorT, ConverterT, MethodT, MacroT, TemplateT,
     ObjectT, EnumT, ProctypeT, IT, UT, FT, CT, BoolT, VoidT, PtrT, ArrayT, VarargsT,
     StaticT, TupleT, ClosureTupleT, OnumT, AnumT, RefT, MutT, OutT, LentT, SinkT, OwnedT, NiltT, ConceptT,
     DistinctT, ItertypeT, RangetypeT, UarrayT, SetT, SymkindT, TypekindT, UntypedT, TypedT,
     CstringT, PointerT, OrdinalT, PluginCallT:
    # otherwise, is a static value
    if context != AllowValues:
      dest.shrink start
      c.buildErr dest, info, "not a type"

proc semTypeExpr(c: var SemContext; dest: var TokenBuf; n: var Cursor; context: TypeDeclContext; info: NifLineInfo) =
  # expression needs to be fully evaluated, switch to body phase
  var phase = SemcheckBodies
  swap c.phase, phase
  let start = dest.len
  var it = Item(n: n, typ: c.types.autoType)
  semExpr c, dest, it
  n = it.n
  if context == AllowValues:
    let emitted = cursorAt(dest, start)
    if emitted.exprKind == ExprX and isPureTypeValueExpr(emitted):
      var buf = createTokenBuf(4)
      buf.addSubtree typeValueExpr(emitted)
      dest.replace cursorAt(buf, 0), start
  exprToType c, dest, it.typ, start, context, info
  swap c.phase, phase

proc semTypeSym(c: var SemContext; dest: var TokenBuf; s: Sym; info: NifLineInfo; start: int; context: TypeDeclContext) =
  if s.kind in {TypeY, TypevarY}:
    let res = tryLoadSym(s.name)
    let wasMagic = maybeInlineMagic(c, dest, res)
    if s.kind == TypevarY:
      # likely was not magic; an invocation naming it is built per instance
      # (`variesPerInstance`)
      discard
    elif wasMagic:
      c.expanded.addSymUse s.name, info
      # was magic symbol, may be typeclass, otherwise nothing to do
      if context != InInvokeHead:
        let magic = cursorAt(dest, start).typeKind
        # magic types that are just symbols and not in the syntax, and the
        # bare meta type `typedesc` (the form `tryTypeClass` gives `(typedesc)`
        # when sem runs again, so both phases see the same parameter type):
        if magic in {ArrayT, SetT, RangetypeT, EnumT, HoleyEnumT, AnumT, TypedescT}:
          var typeclassBuf = createTokenBuf(4)
          typeclassBuf.addParLe(TypekindT, info)
          typeclassBuf.addParLe(magic, info)
          typeclassBuf.addParRi()
          typeclassBuf.addParRi()
          replace(dest, cursorAt(typeclassBuf, 0), start)
        elif magic in {CstringT, PointerT}:
          # Pointer-like magic types must carry an explicit nilability
          # annotation so they unify with the syntactic path in
          # `semLocalTypeImpl` (which adds the same default). Otherwise a bare
          # `(cstring)` and a `(cstring (unchecked))` are structurally distinct
          # and fragment generic instances (e.g. `seq[cstring]`) into
          # incompatible C structs.
          dest.reopenLastTree start # reopen to append the annotation
          if LenientNilsFeature notin c.features:
            dest.addParPair NotnilU, info
          else:
            dest.addParPair UncheckedU, info
          dest.addParRi()
    elif res.status == LacksNothing:
      let typ = asTypeDecl(res.decl)
      if isGeneric(typ) and context notin {InInvokeHead, InGenericConstraint, InTypeSection, InTypeValue}:
        # `Base` for `Base[T]` is not a concrete type; a constraint (`[T: Base]`),
        # an alias (`type B = Base`) or a `typedesc` value may name the generic
        dest.shrink start
        c.buildErr dest, info, "generic type '" & pool.symBasename(s.name) & "' needs type arguments"
      elif isGeneric(typ) or isNominal(typ.body.typeKind):
        # types that should stay as symbols, see sigmatch.matchSymbol
        # but see if it triggers a module plugin:
        let p = extractPragma(typ.pragmas, PluginP)
        if p != default(Cursor):
          var path = StrId(0)
          var pathInfo = p.info
          if p.isStringLit:
            path = p.strId
            pathInfo = p.info
          if path != StrId(0) and path notin c.pluginBlacklist:
            c.pendingTypePlugins[s.name] = PluginObj(path: path, info: pathInfo)
      elif s.name in c.typesInProgress:
        dest.shrink lastValueStart(dest)
        c.buildErr dest, typ.name.info, "illegal recursion in type '" & pool.symBasename(s.name) & "'"
      else:
        # remove symbol, inline type:
        if c.inlinedAlias == NoSymId and c.templCallInfos.len == c.inlinedAliasDepth:
          c.inlinedAlias = s.name
        dest.shrink lastValueStart(dest)
        c.expanded.addSymUse s.name, info # for idetools
        var t = typ.body
        c.typesInProgress.add s.name
        semLocalTypeImpl c, dest, t, context
        discard c.typesInProgress.pop()
  else:
    # non type symbol, treat as expression
    # mirror semTypeExpr but just call semExprSym
    var phase = SemcheckBodies
    swap c.phase, phase
    var dummyBuf = createTokenBuf(1)
    dummyBuf.addDotToken(info)
    var it = Item(n: cursorAt(dummyBuf, 0), typ: c.types.autoType)
    semExprSym c, dest, it, s, start, {}
    exprToType c, dest, it.typ, start, context, info
    swap c.phase, phase

proc semParams(c: var SemContext; dest: var TokenBuf; n: var Cursor)
proc semLocal(c: var SemContext; dest: var TokenBuf; n: var Cursor; kind: SymKind)

type
  WhenMode = enum
    NormalWhen
    ObjectWhen

  SemObjectState = object
    isExported: bool
    isAnum: bool
    guarded: bool # true when inside a case with DotToken selector (sum type)
    ownerSym: SymId # the type a sum type constructor must produce: for
                    # `type T = ref object` that is `T`, not the split-off `T.Obj`

proc semWhenImpl(c: var SemContext; dest: var TokenBuf; it: var Item; mode: WhenMode;
                 state: var SemObjectState)

type CaseMode = enum
  NormalCase
  ObjectCase

proc semCaseImpl(c: var SemContext; dest: var TokenBuf; it: var Item; mode: CaseMode;
                 state: var SemObjectState)

proc semExprMissingPhases(c: var SemContext; dest: var TokenBuf; it: var Item; firstPhase: SemPhase) =
  # Only consider "real" phases, not InProgress markers
  const realPhases = [SemcheckTopLevelSyms, SemcheckSignatures, SemcheckBodies]
  if c.phase <= firstPhase:
    var lastBuf = initTokenBuf()
    var usingBuf = false
    for ph in realPhases:
      if ph >= c.phase:
        break
      var buf = createTokenBuf()
      var phase = ph
      swap c.phase, phase
      var it2 = Item(typ: it.typ)
      if usingBuf:
        it2.n = beginRead(lastBuf)
      else:
        it2.n = it.n
      semExpr c, buf, it2
      if not usingBuf:
        it.n = it2.n
      swap c.phase, phase
      lastBuf = buf
      usingBuf = true
    let lastN = it.n
    if usingBuf:
      it.n = beginRead(lastBuf)
    semExpr c, dest, it
    if usingBuf:
      it.n = lastN
  else:
    semExpr c, dest, it

proc usesPerInstance(c: var SemContext; n: Cursor): bool =
  ## The declaration `n` names something every instance of the generic has
  ## its own copy of: a typevar, a local type that uses one, or a local
  ## value or routine of the body. Enum fields go with their enum.
  case n.kind
  of Symbol:
    let s = n.symId
    if s in c.perInstanceTypes: return true
    let kind = fetchSym(c, s).kind
    result = isTypevarLike(kind) or
      (kind notin {TypeY, EfldY, NoSym} and isLocalDecl(c, s))
  of TagLit:
    var it = n
    it.into:
      while it.hasMore:
        if usesPerInstance(c, it): return true
        skip it
    result = false
  else:
    result = false

func inTemplateBody(c: SemContext): bool =
  var r {.cursor.} = c.routine
  while r != nil:
    if r.kind == TemplateY: return true
    r = r.parent
  result = false

proc splitPerInstance(c: var SemContext; dest: var TokenBuf; start: int) =
  ## A local type declaration of a generic definition, emitted from `start`
  ## on (a sum type's `anum` precedes its object). One that uses a typevar
  ## stays in the body, so that every instance declares its own copy
  ## (`renameAhead`). The others are declared once, at module level, and
  ## every instance shares them; the body then has no declaration of them
  ## for an instance to copy and rename. A template's expansion is no
  ## instance: it declares a copy of every type its body declares, and has to
  ## (`{.inject.}`), so they all stay.
  if start >= dest.len: return
  let info = dest[start].info
  var section = createTokenBuf(dest.len - start + 2)
  section.addParLe(StmtsS, info)
  for i in start ..< dest.len: section.add dest[i]
  section.addParRi()
  dest.shrink start
  let bodyStart = dest.len
  let templ = inTemplateBody(c)
  var r = beginRead(section)
  r.into:
    while r.hasMore:
      if templ or usesPerInstance(c, r):
        if r.stmtKind == TypeS:
          var d = r
          inc d
          if d.kind == SymbolDef: c.perInstanceTypes.incl d.symId
        dest.addSubtree r
      else:
        c.hoistedTypes.addSubtree r
      skip r
  endRead r
  if dest.len == bodyStart:
    # the statement still takes its place in the body, which an instance
    # copies: a body may consist of it alone
    dest.addParPair(StmtsS, info)

proc semTypeSectionPhases(c: var SemContext; dest: var TokenBuf; n: var Cursor) =
  ## A type section that sem meets only in the body phase (in a routine or a
  ## `block`) goes through the three phases a module's sections go through,
  ## so a type can name one declared later in the section. nifler emits one
  ## `(type ...)` per declaration, so the section is the run of consecutive
  ## ones.
  let info = n.info
  var phase = SemcheckTopLevelSyms
  swap c.phase, phase
  var buf = createTokenBuf()
  buf.addParLe(StmtsS, info)
  while n.stmtKind == TypeS:
    semTypeSection c, buf, n
  buf.addParRi()
  # the later phases also see what the earlier ones added: the `T.Obj` of a
  # `ref object`, the `$` of an enum
  c.phase = SemcheckSignatures
  var sigBuf = createTokenBuf()
  sigBuf.addParLe(StmtsS, info)
  var r = beginRead(buf)
  r.into:
    while r.hasMore:
      semStmt c, sigBuf, r, false
  endRead r
  sigBuf.addParRi()
  swap c.phase, phase
  r = beginRead(sigBuf)
  r.into:
    while r.hasMore:
      semStmt c, dest, r, false
  endRead r

proc addImpliedPragma[T: PragmaKind | CallConv](c: var SemContext; dest: var TokenBuf;
                      pragmasAt: int; pk: T; info: NifLineInfo) =
  ## Splice `(pk)` into the pragmas slot `semPragmas` just emitted at
  ## `pragmasAt`. The enclosing routine tree must still be open: `replace` /
  ## `insert` maintain the open-tag bookkeeping but cannot widen the sealed
  ## jump of an enclosing scope (see `sem.addVarargsParameter`).
  if dest[pragmasAt].kind == DotToken:
    var tmp = createTokenBuf(4)
    tmp.addParLe(PragmasU, info)
    tmp.addParPair(pk, info)
    tmp.addParRi(info)
    dest.replace cursorAt(tmp, 0), pragmasAt
  else:
    var pragmaBuf = createTokenBuf(2)
    pragmaBuf.addParPair(pk, info)
    var n = cursorAt(dest, pragmasAt)
    assert n.substructureKind == PragmasU
    n = sub(n)
    while n.hasMore: skip n
    let insertPos = cursorToPosition(dest, n)
    let before = dest.len
    dest.insert pragmaBuf, insertPos
    widenSealed(dest, pragmasAt, dest.len - before)

proc hasCallConv(pragmas: Cursor): bool =
  result = false
  if pragmas.substructureKind == PragmasU:
    var n = pragmas
    n.loopInto:
      if callConvKind(n) != NoCallConv: result = true
      skip n

proc addRoutineTypePragmas(dest: var TokenBuf; pragmas: Cursor; info: NifLineInfo) =
  ## The pragmas of a proc type built from a routine: the routine's own, plus
  ## `nimcall` when they name no calling convention, as `semLocalTypeImpl`
  ## writes it into every proc type.
  if hasCallConv(pragmas):
    dest.addSubtree pragmas
  else:
    dest.addParLe PragmasU, info
    if pragmas.substructureKind == PragmasU:
      var n = pragmas
      n.loopInto:
        dest.takeTree n
    dest.addParPair Nimcall, info
    dest.addParRi()

proc addVarargsParameter(c: var SemContext; dest: var TokenBuf; paramsAt: int; info: NifLineInfo) =
  ## The enclosing routine tree must still be open when this runs:
  ## `insert`/`replace` maintain the open-tag bookkeeping but cannot widen
  ## the sealed jump of an enclosing scope.
  const vanon = "`vanon" # unspellable: a user param or body cannot name it
  # The name is a symbol definition, as for every other param. It is always
  # local: proc type params are local syms too, and the proc type path calls
  # this after closing the param scope.
  var paramName = vanon
  c.makeLocalSym(paramName)
  # nifcore has no standalone open tokens: build the `(param …)` subtree as a
  # sealed buffer via the open-tag bookkeeping.
  var varargsParam = createTokenBuf(8)
  varargsParam.addParLe(ParamY, info)
  varargsParam.addSymDef(pool.symId(paramName), info)
  varargsParam.addDotToken(info) # export marker
  varargsParam.addDotToken(info) # pragmas
  varargsParam.addParPair(VarargsT, info)
  varargsParam.addDotToken(info) # value
  varargsParam.addParRi()
  if dest[paramsAt].kind == DotToken:
    # build the `(params (param ...))` tree separately and replace the dot
    # with it — an in-place TagLit assignment plus a trailing-`)` splice
    # would bypass the open-tags bookkeeping:
    var tmp = createTokenBuf(varargsParam.len + 2)
    tmp.addParLe(ParamsU, info)
    tmp.addSubtree cursorAt(varargsParam, 0)
    tmp.addParRi(info)
    dest.replace cursorAt(tmp, 0), paramsAt
  else:
    var n = cursorAt(dest, paramsAt)
    if n.substructureKind == ParamsU:
      n = sub(n)
      while n.hasMore:
        if isParamLike(n.symKind):
          let paramStart = n
          n = sub(n)
          let lit = takeIdent(n)
          if lit != StrId(0) and pool.strings[lit] == vanon:
            # already added:
            return
          while n.hasMore: skip n
          n = paramStart; skip n
        else:
          break
      let insertPos = cursorToPosition(dest, n)
      let before = dest.len
      # Not `insert fromBuffer(...)`: the raw array is unsealed, and the
      # Cursor overload splices `subtreeWidth(src)` tokens of a *sealed* subtree.
      # The openArray overload normalizes (seals + elides) first.
      dest.insert varargsParam, insertPos
      # the params tree is already sealed; widen its jump by the growth
      # (no-op in classic mode where `jump` is always MaxJump):
      widenSealed(dest, paramsAt, dest.len - before)
include semtypes

proc semTypeof(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let beforeExpr = dest.len
  let typeofStart = it.n
  it.n = sub(it.n) # typeof

  let beforeMode = dest.len
  var modeArg = Item(n: it.n, typ: c.types.autoType)
  skip modeArg.n # second parameter is TypeOfMode
  semConstExpr c, dest, modeArg
  assert dest.len > beforeMode
  let modeTok = dest[beforeMode]
  if modeTok.isTagLit and modeTok.tagId == nifpools.ErrT:
    dest.insert it.n, beforeMode
    skip it.n
    skip it.n
    dest.addParRi(it.n.endInfo)
    it.n = typeofStart; skip it.n
    return
  assert modeTok.isSymbol
  var semFlags: set[SemFlag] = {}
  let modeSym = pool.symBasename(readonlyCursorAt(dest, beforeMode).symId)
  case modeSym
  of "typeOfProc":
    discard
  of "typeOfIter":
    semFlags = {PreferIterators}
  else:
    assert false

  # the operand is never emitted, so it keeps no declaration
  openShadowScope(c.currentScope)
  inc c.routine.inTypeof
  semExpr c, dest, it, semFlags
  dec c.routine.inTypeof
  rollbackShadowScope(c.currentScope)
  var t = it.typ
  if t.typeKind == TypedescT: inc t
  # `typeof` produces the *value* type: drop reference qualifiers so that e.g.
  # `typeof(s[i])` over a `var seq`/`openArray` is the element type `T`, not
  # `var T`. Without this `seq[typeof(s[0])]` becomes `seq[var T]`, which then
  # mismatches plain `T` elements (notably inside `mapIt`/`filterIt` templates).
  while t.typeKind in {MutT, OutT, LentT, SinkT}:
    inc t
  dest.shrink beforeExpr
  dest.addParLe(TypedescT, t.info)
  dest.addSubtree t
  dest.addParRi()
  it.typ = typeToCursor(c, dest, beforeExpr)
  # the expression is the type itself, as for a type symbol (`semExprSym`):
  # a type-taking magic reads its argument as a type, not as a `typedesc`
  dest.shrink beforeExpr
  var base = it.typ
  inc base
  dest.addSubtree base
  #echo "CAME HERE! ", typeToString(t), " ", c.phase
  #writeStackTrace()
  skip it.n # skip mode
  it.n = typeofStart; skip it.n

proc semCaseOfValueImpl(c: var SemContext; dest: var TokenBuf; it: var Item; selectorType: TypeCursor;
                    seen: var seq[(xint, xint)])

proc evalConstCaseBranch(c: var SemContext; dest: var TokenBuf; it: var Item; expected: TypeCursor; seen: var seq[(xint, xint)]; info: NifLineInfo) =
  let info = it.n.info
  var orig = it.n

  var ignored = createTokenBuf()
  let autoType = c.types.autoType
  var valueBuf = evalConstExpr(c, ignored, it.n, autoType)

  var value = beginRead(valueBuf)
  case value.exprKind
  of SetconstrX:
    # `evalExpr` has already lowered each enum-field reference to its raw
    # ordinal, so the set's elements are plain int literals. Re-semchecking
    # them through `semCaseOfValueImpl` would try to convert `int -> E` and
    # fail with a spurious type mismatch whose info points back into the
    # imported enum's declaration. Take the ordinals directly, emit them as
    # case labels into `dest`, and track them in `seen`.
    inc value # skip (setconstr
    skip value # skip element type
    while value.hasMore:
      if value.substructureKind == RangeU:
        let rInfo = value.info
        var r = value
        inc r
        let a = getConstOrdinalValue(r); skip r
        let b = getConstOrdinalValue(r); skip r
        if a.isNaN or b.isNaN:
          buildErr c, dest, rInfo, "expected constant ordinal value"
          skip value   # the error path must still consume the element
        else:
          if seen.doesOverlapOrIncl(a, b):
            buildErr c, dest, rInfo, "overlapping values"
          dest.takeTree value
      else:
        let x = getConstOrdinalValue(value)
        let vInfo = value.info
        if x.isNaN:
          buildErr c, dest, vInfo, "expected constant ordinal value"
          skip value
        else:
          if seen.containsOrIncl(x):
            buildErr c, dest, vInfo, "value already handled"
          dest.takeTree value
  of NoExpr, ErrX, SufX, AtX, DerefX, DotX, PatX, ParX, AddrX, NilX, InfX, NeginfX, NanX,
     FalseX, TrueX, AndX, OrX, XorX, NotX, NegX, SizeofX, CanFormCyclesX, SupportsCopyMemX, AlignofX, OffsetofX, KvX, OconstrX,
     AconstrX, BracketX, CurlyX, CurlyatX, OvfX, AddX, SubX, SuccX, PredX, MulX, DivX, ModX, ShrX, ShlX,
     BitandX, BitorX, BitxorX, BitnotX, EqX, NeqX, LeX, LtX, CastX, ConvX, CallX, CmdX,
     CchoiceX, OchoiceX, PragmaxX, QuotedX, HderefX, DdotX, HaddrX, NewrefX, NewobjX, TupX,
     TupconstrX, TabconstrX, AshrX, BaseobjX, HconvX, DconvX, CallstrlitX, InfixX,
     PrefixX, HcallX, CompilesX, StaticX, DeclaredX, DefinedX, AstToStrX, BindSymX, BindSymNameX, InstanceofX, ProccallX, HighX,
     LowX, TypeofX, UnpackX, FieldsX, FieldpairsX, EnumtostrX, IsmainmoduleX, InstantiationinfoX, DefaultobjX,
     DefaulttupX, DefaultdistinctX, DelayX, Delay0X, SuspendX, ExprX, DoX, ArratX, TupatX,
     PlussetX, MinussetX, MulsetX, XorsetX, EqsetX, LesetX, LtsetX, InsetX, CardX, EmoveX,
     DestroyX, DupX, CopyX, WasmovedX, SinkhX, TraceX, InternalTypeNameX, InternalFieldPairsX,
     FailedX, IsX, EnvpX, ToClosureX, PluginCallX:
    let a = evalConstIntExpr(c, dest, orig, expected)
    # a label that failed to evaluate (NaN) has its error in the tree already;
    # it stays in `seen`, where it matches an enum field whose value failed too
    if seen.containsOrIncl(a) and not a.isNaN:
      buildErr c, dest, info, "value already handled"

include semdecls

proc isParameterlessRoutine(s: SymId): bool =
  ## True when the routine `s` is non-generic and declares no value
  ## parameters — i.e. `template t: T = ...` rather than `t(x)` or `t[T]`.
  let res = tryLoadSym(s)
  if res.status != LacksNothing:
    return false
  let routine = asRoutine(res.decl)
  if isGeneric(routine):
    return false
  var params = routine.params
  if params.substructureKind != ParamsU:
    return true # `.` — no params slot at all
  params = sub(params) # bounded probe: sealed decl bufs elide ParRi,
                       # so a raw `inc` would read past an empty (params)
  result = not params.hasMore

proc isDeclaredIn(scope: Scope; s: SymId): bool =
  result = false
  for sym in scope.tab.getOrDefault(symToIdent(s)):
    if sym.name == s: return true

proc semExprSym(c: var SemContext; dest: var TokenBuf; it: var Item; s: Sym; start: int;
                flags: set[SemFlag]; nearestIsUnique = false) =
  it.kind = s.kind
  let expected = it.typ
  if s.kind == NoSym:
    if AllowUndeclared notin flags:
      let identStart = lastValueStart(dest)
      var orig = createTokenBuf(2)
      orig.addSubtree cursorAt(dest, identStart)
      dest.shrink identStart
      let ident = cursorAt(orig, 0)
      if s.name != SymId(0):
        c.buildErr dest, ident.info, "undeclared identifier: " & pool.symString(s.name), ident
      else:
        let s = getIdent(ident)
        if s != StrId(0):
          c.buildErr dest, ident.info, "undeclared identifier: " & pool.strings[s], ident
        else:
          c.buildErr dest, ident.info, "undeclared identifier", ident
    it.typ = c.types.autoType
  elif s.kind == CchoiceY:
    if KeepMagics notin flags and c.routine.kind != TemplateY:
      # A symbol choice is narrowed by context first and by scope distance only
      # as a last resort; see "Identifier lookup" in doc/language.md.
      var matchedSym = SymId(0)
      if typeKind(expected) != AutoT:
        # e.g. an enum field in a `case` branch, or an overloaded routine
        # where a proc type is expected
        matchedSym = tryNarrowChoice(addr c, cursorAt(dest, start), expected)
      if matchedSym != SymId(0):
        let info = readonlyCursorAt(dest, start).info
        dest.shrink start
        # The narrowed routine is emitted bare; a closure expectation still
        # needs the `toClosure` conversion a direct argument would get.
        if needsClosureConversion(expected, matchedSym):
          dest.addParLe ToClosureX, info
          dest.addSymUse(matchedSym, info)
          dest.addParRi()
        else:
          dest.addSymUse(matchedSym, info)
        return
      if KeepChoices in flags:
        discard "the consumer resolves the choice against the formal parameters"
      elif nearestIsUnique:
        # Nothing narrowed the choice, so the nearest declaration wins: an inner
        # scope beats an outer one and the module's own declaration beats an
        # imported one (`Scope` is a subtype of `ImportScope`). Candidates are
        # emitted nearest-first, so that is the first one.
        let info = readonlyCursorAt(dest, start).info
        let sym = childCursor(readonlyCursorAt(dest, start)).symId
        dest.shrink start
        dest.addSymUse(sym, info)
        semExprSym c, dest, it, fetchSym(c, sym), start, flags
        return
      else:
        # the choice goes into the error, as the undeclared identifier above
        # does: an error next to it would be one child too many for whatever
        # slot the name was in -- a parameter's default value, say, which
        # phase 3 then walked past its end
        var orig = createTokenBuf(4)
        orig.addSubtree readonlyCursorAt(dest, start)
        dest.shrink start
        let choice = cursorAt(orig, 0)
        c.buildErr dest, choice.info, "ambiguous identifier", choice
    it.typ = c.types.autoType
  elif s.kind == BlockY:
    it.typ = c.types.autoType
  elif s.kind in {TypeY, TypevarY}:
    let typeStart = dest.len
    let info = readonlyCursorAt(dest, dest.len-1).info
    dest.buildTree TypedescT, info:
      let symStart = dest.len
      dest.addSymUse(s.name, info)
      semTypeSym c, dest, s, info, symStart, InTypeValue
    it.typ = typeToCursor(c, dest, typeStart)
    dest.shrink typeStart
    commonType c, dest, it, start, expected
  elif s.kind in {TemplateY, MacroY} and AllowOverloads notin flags and
       isParameterlessRoutine(s.name):
    # A bare parameterless template/macro name is an implicit call: `MAGIC`
    # means `MAGIC()`. Expand it here instead of falling through to the
    # routine-as-value path below, which would emit the template symbol as a
    # first-class value — but templates/macros have no runtime value and lengc
    # has no decl to mangle for them, so codegen asserts "Symbol not found in
    # NIF module". (`AllowOverloads` marks a callee position such as `MAGIC(x)`;
    # there semCall drives the expansion itself and must not be pre-empted. The
    # parameterless check leaves a generic template's base, e.g. the `foo` in
    # `foo[float]()`, as a symbol for the AtX generic-instantiation path.)
    let info = dest[start].info
    dest.shrink start
    var callBuf = createTokenBuf(4)
    callBuf.addParLe(CallX, info)
    callBuf.addSymUse s.name, info
    callBuf.addParRi()
    var call = Item(n: beginRead(callBuf), typ: expected)
    semCall c, dest, call, flags
    it.typ = call.typ
    it.kind = call.kind
  else:
    let res = declToCursor(c, dest, s)
    if KeepMagics notin flags:
      # Released before `maybeInlineMagic` rewrites `dest`: a temporary cursor
      # lives to the end of the scope, and a live one turns that rewrite into
      # a copy of the whole buffer.
      var last = readonlyCursorAt(dest, dest.len-1)
      let info = last.info
      endRead last
      if maybeInlineMagic(c, dest, res):
        c.expanded.addSymUse s.name, info
        if s.kind.isRoutine and not isParameterlessRoutine(s.name):
          # the magic's tree lacks its operands: only a call can supply them
          let info = readonlyCursorAt(dest, start).info
          dest.shrink start
          c.buildErr dest, info, "magic '" & pool.symBasename(s.name) & "' must be called"
          it.typ = c.types.autoType
          return
    if res.status == LacksNothing:
      var n = res.decl
      if s.kind.isLocal or s.kind == EfldY:
        skipToLocalType n
        if s.kind in {ParamY, StaticParamY} and c.paramDefaultScope != nil and
            (AllowOverloads notin flags or skipModifierAndOwned(n).typeKind in RoutineTypes) and
            isDeclaredIn(c.paramDefaultScope, s.name):
          # Default values cannot refer to other parameters. (A callee that is
          # not callable is looked up among the routines: `path("")` beside a
          # parameter `path`.)
          let info = readonlyCursorAt(dest, start).info
          dest.shrink start
          c.buildErr dest, info, "a default value cannot refer to parameter '" & pool.symBasename(s.name) & "'"
          it.typ = c.types.autoType
          return
      elif s.kind.isRoutine:
        var thisProc = asRoutine(n)
        if KeepMagics notin flags and thisProc.hasNoAddress:
          # not a callee: the template, macro or magic is used as a value
          let info = readonlyCursorAt(dest, start).info
          dest.shrink start
          mustBeCalled c, dest, info, thisProc, s.name
          it.typ = c.types.autoType
          return
        # Closure iterators surface as a first-class `itertype` value. Same
        # shape as proctype (nilTag, params, retType, pragmas) — sigmatch /
        # lengcgen route both through the same paths.
        let isClosureIter =
          s.kind == IteratorY and hasPragma(thisProc.pragmas, ClosureP)
        var procTypeBuf = createTokenBuf()
        procTypeBuf.addParLe (if isClosureIter: ItertypeT else: ProctypeT)
        procTypeBuf.addDotToken() # nilability tag (none — `nil`/`notnil` set later)
        procTypeBuf.addSubtree thisProc.params
        procTypeBuf.addSubtree thisProc.retType
        if isClosureIter: procTypeBuf.addSubtree thisProc.pragmas
        else: addRoutineTypePragmas procTypeBuf, thisProc.pragmas, thisProc.params.info
        procTypeBuf.addParRi() # end of (proc|iter)type
        n = beginRead(procTypeBuf)
      elif s.kind == ModuleY:
        if AllowModuleSym notin flags:
          c.buildErr dest, readonlyCursorAt(dest, start).info, "module symbol '" & pool.symString(s.name) & "' not allowed in this context"
      else:
        assert false, "not implemented"
      it.typ = n
      commonType c, dest, it, start, expected
    else:
      c.buildErr dest, readonlyCursorAt(dest, start).info, "could not load symbol: " & pool.symString(s.name) & "; errorCode: " & $res.status
      it.typ = c.types.autoType

proc semLocalTypeExpr(c: var SemContext; dest: var TokenBuf, it: var Item) =
  let info = it.n.info
  var val = semLocalType(c, dest, it.n)
  if val.typeKind == TypedescT:
    inc val
  let start = dest.len
  dest.buildTree TypedescT, info:
    dest.addSubtree val
  it.typ = typeToCursor(c, dest, start)
  dest.shrink start

proc semSubscriptAsgn(c: var SemContext; dest: var TokenBuf; it: var Item; info: NifLineInfo;
                      asgnStart: Cursor) =
  # check if LHS is builtin subscript:
  var subscript = Item(n: it.n, typ: c.types.autoType)
  # the close of this (at ...) scope is consumed either by
  # tryBuiltinSubscript or by the reset below:
  let atStart = subscript.n
  subscript.n = sub(subscript.n) # skip tag
  var subscriptLhsBuf = createTokenBuf(4)
  var subscriptLhs = Item(n: subscript.n, typ: c.types.autoType)
  semExpr c, subscriptLhsBuf, subscriptLhs, {KeepMagics}
  let afterSubscriptLhs = subscriptLhs.n
  subscript.n = afterSubscriptLhs
  subscriptLhs.n = cursorAt(subscriptLhsBuf, 0)
  var subscriptBuf = createTokenBuf(8)
  let builtin = tryBuiltinSubscript(c, subscriptBuf, subscript, subscriptLhs, atStart)
  if builtin:
    # build regular assignment:
    dest.addParLe(AsgnS, info)
    dest.add subscriptBuf
    removeModifier(subscript.typ) # remove `var` for rhs
    semExpr c, dest, subscript # use the type and position from the subscript
    it.n = subscript.n
    dest.addParRi(it.n.endInfo)
    it.n = asgnStart; skip it.n
    producesVoid c, dest, info, it.typ
  else:
    # generate call to `[]=`:
    var callBuf = createTokenBuf(16)
    callBuf.addParLe(CallX, subscriptLhs.n.info)
    callBuf.addIdent(pool.strings.getOrIncl("[]="), subscriptLhs.n.info)
    callBuf.addSubtree subscriptLhs.n
    it.n = afterSubscriptLhs
    while it.n.hasMore:
      # arguments of the subscript
      callBuf.takeTree it.n
    it.n = atStart; skip it.n # end subscript expression
    callBuf.takeTree it.n # assignment value
    callBuf.addParRi()
    it.n = asgnStart; skip it.n # end assignment
    var call = Item(n: cursorAt(callBuf, 0), typ: it.typ)
    semCall c, dest, call, {}, SubscriptAsgnCall
    it.typ = call.typ

proc semCurlyatAsgn(c: var SemContext; dest: var TokenBuf; it: var Item; info: NifLineInfo;
                    asgnStart: Cursor) =
  # `{}=` has no builtin meaning; always rewrite to a call to `{}=`:
  var lhsBuf = createTokenBuf(4)
  var callBuf = createTokenBuf(16)
  it.n.into: # curlyat
    var lhs = Item(n: it.n, typ: c.types.autoType)
    semExpr c, lhsBuf, lhs, {KeepMagics}
    it.n = lhs.n
    lhs.n = cursorAt(lhsBuf, 0)
    callBuf.addParLe(CallX, info)
    callBuf.addIdent(pool.strings.getOrIncl("{}="), info)
    callBuf.addSubtree lhs.n
    while it.n.hasMore:
      # arguments of the curly subscript:
      callBuf.takeTree it.n
  callBuf.takeTree it.n # assignment value
  callBuf.addParRi()
  it.n = asgnStart; skip it.n # end assignment
  var call = Item(n: cursorAt(callBuf, 0), typ: it.typ)
  semCall c, dest, call, {}, CurlyatAsgnCall
  it.typ = call.typ

proc semDotAsgn(c: var SemContext; dest: var TokenBuf; it: var Item; info: NifLineInfo;
                asgnStart: Cursor) =
  # check if LHS is builtin subscript:
  let dotInfo = it.n.info
  var dot = Item(n: it.n, typ: c.types.autoType)
  let dotStart = dot.n
  dot.n = sub(dot.n) # tag
  let dotLhsOrig = dot.n
  var dotLhsBuf = createTokenBuf(4)
  var dotLhs = Item(n: dot.n, typ: c.types.autoType)
  semExpr c, dotLhsBuf, dotLhs, {KeepMagics}
  dot.n = dotLhs.n
  dotLhs.n = cursorAt(dotLhsBuf, 0)
  let fieldName = takeIdent(dot.n)
  # skip optional inheritance depth:
  if dot.n.isIntLit:
    inc dot.n
  var dotFlags: set[SemFlag] = {}
  var dotAccessToken = ""
  if dot.n.isStringLit:
    dotFlags.incl BypassFieldVis
    dotAccessToken = pool.strings[dot.n.strId]
    inc dot.n
  dot.n = dotStart; skip dot.n
  var dotBuf = createTokenBuf(8)
  let builtin = tryBuiltinDot(c, dotBuf, dot, dotLhs, fieldName, dotInfo,
                               dotFlags, dotAccessToken) != FailedDot
  if builtin:
    # build regular assignment:
    dest.addParLe(AsgnS, info)
    dest.add dotBuf
    removeModifier(dot.typ) # remove `var` for rhs
    semExpr c, dest, dot # use the type and position from the dot expression
    it.n = dot.n
    dest.addParRi(it.n.endInfo)
    it.n = asgnStart; skip it.n
    producesVoid c, dest, info, it.typ
  else:
    # generate call to `field=`:
    var callBuf = createTokenBuf(16)
    callBuf.addParLe(CallX, dotLhs.n.info)
    callBuf.addIdent(pool.strings.getOrIncl(pool.strings[fieldName] & "="), dotLhs.n.info)
    callBuf.addSubtree dotLhs.n
    it.n = dot.n
    callBuf.takeTree it.n # assignment value
    callBuf.addParRi()
    it.n = asgnStart; skip it.n
    var call = Item(n: cursorAt(callBuf, 0), typ: it.typ)
    semCall c, dest, call, {}, DotAsgnCall, dotLhsOrig
    # XXX original compiler also checks if the call fails and tries a dotcall for the LHS
    it.typ = call.typ

proc semAsgn(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let info = it.n.info
  let asgnStart = it.n
  it.n = sub(it.n)
  case it.n.exprKind
  of AtX:
    semSubscriptAsgn c, dest, it, info, asgnStart
  of CurlyatX:
    semCurlyatAsgn c, dest, it, info, asgnStart
  of DotX, DdotX:
    semDotAsgn c, dest, it, info, asgnStart
  of NoExpr, ErrX, SufX, DerefX, PatX, ParX, AddrX, NilX, InfX, NeginfX, NanX,
     FalseX, TrueX, AndX, OrX, XorX, NotX, NegX, SizeofX, CanFormCyclesX, SupportsCopyMemX, AlignofX, OffsetofX, KvX, OconstrX,
     AconstrX, BracketX, CurlyX, OvfX, AddX, SubX, SuccX, PredX, MulX, DivX, ModX, ShrX, ShlX,
     BitandX, BitorX, BitxorX, BitnotX, EqX, NeqX, LeX, LtX, CastX, ConvX, CallX, CmdX,
     CchoiceX, OchoiceX, PragmaxX, QuotedX, HderefX, HaddrX, NewrefX, NewobjX, TupX,
     TupconstrX, SetconstrX, TabconstrX, AshrX, BaseobjX, HconvX, DconvX, CallstrlitX, InfixX,
     PrefixX, HcallX, CompilesX, StaticX, DeclaredX, DefinedX, AstToStrX, BindSymX, BindSymNameX, InstanceofX, ProccallX, HighX,
     LowX, TypeofX, UnpackX, FieldsX, FieldpairsX, EnumtostrX, IsmainmoduleX, InstantiationinfoX, DefaultobjX,
     DefaulttupX, DefaultdistinctX, DelayX, Delay0X, SuspendX, ExprX, DoX, ArratX, TupatX,
     PlussetX, MinussetX, MulsetX, XorsetX, EqsetX, LesetX, LtsetX, InsetX, CardX, EmoveX,
     DestroyX, DupX, CopyX, WasmovedX, SinkhX, TraceX, InternalTypeNameX, InternalFieldPairsX,
     FailedX, IsX, EnvpX, ToClosureX, PluginCallX:
    dest.addParLe(AsgnS, info)
    var a = Item(n: it.n, typ: c.types.autoType)
    let beforeLhs = dest.len
    semExpr c, dest, a # infers type of `left-hand-side`
    if dest[beforeLhs].exprKind == ErrX:
      a.typ = c.types.autoType
    else:
      removeModifier(a.typ) # remove `var` for rhs
    semExpr c, dest, a # ensures type compatibility with `left-hand-side`
    it.n = a.n
    dest.addParRi(it.n.endInfo)
    it.n = asgnStart; skip it.n
    producesVoid c, dest, info, it.typ

proc semEmitOperand(c: var SemContext; dest: var TokenBuf; it: var Item) =
  ## One emit operand: an array literal contributes each element.
  if it.n.exprKind == BracketX:
    it.n.into:
      while it.n.hasMore:
        var a = Item(n: it.n, typ: c.types.autoType)
        semExpr c, dest, a
        it.n = a.n
  else:
    var a = Item(n: it.n, typ: c.types.autoType)
    semExpr c, dest, a
    it.n = a.n

proc semEmit*(c: var SemContext; dest: var TokenBuf; it: var Item) =
  ## Processes the single operand of `{.emit: X.}` at `it.n`. The caller
  ## owns the pragma-line wrapper and closes it afterwards; the emitted
  ## `(emit ...)` tree's close carries the scope close's info like the
  ## classic `takeParRi` did.
  let info = it.n.info
  dest.addParLe(EmitS, info)
  semEmitOperand c, dest, it
  dest.addParRi(it.n.endInfo)
  producesVoid c, dest, info, it.typ

proc semDiscard(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let info = it.n.info
  takeInto dest, it.n:
    if it.n.isDotToken:
      takeTree dest, it.n
    else:
      let exInfo = it.n.info
      let exStart = dest.len
      var a = Item(n: it.n, typ: c.types.autoType)
      semExpr c, dest, a
      it.n = a.n
      if classifyType(c, a.typ) in {VoidT, TypedescT}:
        # `discard int`: a type is not a value either
        let msg = "expression of type `" & typeToString(a.typ) & "` must not be discarded"
        dest.shrink exStart
        buildErr c, dest, exInfo, msg
  producesVoid c, dest, info, it.typ

func isNilMarkedPtr(t: Cursor): bool =
  ## `nil ref T`, `nil ptr T`, `nil proc ...`: a type explicitly marked nilable.
  var t = skipModifier(t)
  result = false
  if t.typeKind in {RefT, PtrT}:
    var e = t.childCursor
    skip e # base type
    result = e.hasMore and e.substructureKind == NilU
  elif t.typeKind == ProctypeT:
    result = t.childCursor.substructureKind == NilU # slot 0: nilability

proc semStmtBranch(c: var SemContext; dest: var TokenBuf; it: var Item; isNewScope: bool) =
  # handle statements that could be expressions
  var list = createTokenBuf(0)
  let orig = it.n
  it.n = bodyAsList(orig, list)
  case classifyType(c, it.typ)
  of AutoT:
    let start = dest.len
    semExpr c, dest, it
    # A branch that doesn't yield a value (`return`/`raise`/`break`/...)
    # shouldn't pin the surrounding expression's type to void — leave it
    # as `auto` so a sibling branch can still determine the result type.
    if classifyType(c, it.typ) == VoidT:
      let ex = cursorAt(dest, start)
      let nr = isNoReturn(ex)
      if nr:
        it.typ = c.types.autoType
    elif it.typ.typeKind == MutT:
      inc it.typ # a branch's value is not a location: no `var` for the siblings
  of VoidT:
    # performs discard check:
    semStmt c, dest, it.n, isNewScope
  else:
    var ex = Item(n: it.n, typ: it.typ)
    let start = dest.len
    semExpr c, dest, ex
    commonType(c, dest, ex, start, it.typ)
    # The IR has no type for an `if`/`case`/`try` value: later passes take it
    # from the first branch. Into a `nil T` every branch carries `nil T`, a
    # `T not nil` one too, as a `nil` branch does (`(nil T)`). A branch that
    # yields no value (`return`/`raise`/`break`/...) stays as it is.
    let head = if dest.len > start: cursorAt(dest, start).exprKind else: NoExpr
    if isNilMarkedPtr(it.typ) and head notin {NoExpr, ErrX, NilX, HconvX} and
        not isNoReturn(cursorAt(dest, start)):
      var conv = createTokenBuf(16)
      conv.addParLe(HconvX, dest[start].info)
      conv.addSubtree it.typ
      for i in start ..< dest.len: conv.add dest[i]
      conv.addParRi()
      dest.shrink start
      dest.add conv
  it.n = orig
  skip it.n

proc semIf(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let info = it.n.info
  takeInto dest, it.n:
    if it.n.hasMore and it.n.substructureKind == ElifU:
      while it.n.hasMore and it.n.substructureKind == ElifU:
        takeInto dest, it.n:
          semBoolExpr c, dest, it.n
          withNewScope c:
            semStmtBranch c, dest, it, true
    else:
      buildErr c, dest, it.n.endInfo, "illformed AST: `elif` inside `if` expected"
    if it.n.hasMore and it.n.substructureKind == ElseU:
      takeInto dest, it.n:
        withNewScope c:
          semStmtBranch c, dest, it, true
  if typeKind(it.typ) == AutoT:
    producesVoid c, dest, info, it.typ

proc errorCodeValueName(c: var SemContext; orig: Cursor): string =
  ## `except ValueError:` is the Nim 2 form, and `ValueError` is a value of
  ## `ErrorCode` here, not a type. Only asked once the arm already failed to
  ## be a type: the name is checked again as an expression, into a scratch
  ## buffer, and is reported only if that expression is an `ErrorCode`.
  result = ""
  if orig.kind == Ident or orig.exprKind == DotX:
    var phase = SemcheckBodies
    swap c.phase, phase
    var scratch = createTokenBuf(8)
    var it = Item(n: orig, typ: c.types.autoType)
    let oldDebugAllowErrors = c.debugAllowErrors
    c.debugAllowErrors = true
    semExpr c, scratch, it
    c.debugAllowErrors = oldDebugAllowErrors
    swap c.phase, phase
    if it.typ.isSymbol and it.typ.symId == pool.symId(ErrorCodeName):
      let e = cursorAt(scratch, 0)
      if e.isSymbol:
        result = pool.strings[symToIdent(e.symId)]

proc semExceptionType(c: var SemContext; dest: var TokenBuf; it: var Item) =
  ## Emits exactly one node for the arm's type, an error or not: the arm is
  ## `(except <type> <body>)` and every later pass reads it by position.
  let info = it.n.info
  let orig = it.n
  let start = dest.len
  let typ = semLocalType(c, dest, it.n)
  if typ.typeKind == ErrT:
    let code = errorCodeValueName(c, orig)
    if code.len > 0:
      dest.shrink start
      buildErr c, dest, info, "`" & code & "` is an `ErrorCode` value, not a type; write `except ErrorCode as e:` and test `e == " &
        code & "`"
  else:
    case raisesFamily(typ)
    of NotRaisable:
      combineErr c, dest, start, info, "`except` takes `ErrorCode` or a `ref` object type, not `" &
        typeToString(typ) & "`"
    of RefLacksRtti:
      # Reported at the arm, not at the expanded type's declaration.
      let msg = "`except` takes a `ref` object type with RTTI, not `" &
        typeToString(typ) & "`; inherit its object from `Exception`"
      dest.shrink start
      buildErr c, dest, info, msg
    of CodeRaises, RefRaises, UnknownRaises: discard

proc semTry(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let info = it.n.info
  takeInto dest, it.n:
    withNewScope c:
      semStmtBranch c, dest, it, true
    while it.n.hasMore and it.n.substructureKind == ExceptU:
      var arm = sub(it.n)
      skip arm # the type
      skip arm # the body
      if arm.hasMore:
        # `except A, B:`: `(except .X X)` has one type slot
        let armInfo = it.n.info
        takeInto dest, it.n:
          buildErr c, dest, armInfo, "an `except` arm takes one type; write one arm per type"
          while it.n.hasMore: skip it.n
          dest.addParLe(StmtsS, armInfo)
          dest.addParRi()
        continue
      openScope(c)
      takeInto dest, it.n:
        if it.n.isDotToken:
          takeTree dest, it.n
        elif it.n.exprKind in CallKinds and it.n.childCursor.isIdent and pool.strings[it.n.childCursor.strId] == "as":
          # `Type as e`:
          let asStart = it.n
          it.n = sub(it.n)
          inc it.n
          var second = it.n
          skip second
          if not second.hasMore:
            # `except as e`: `as` has the name only
            buildErr c, dest, asStart.info, "an `except ... as` arm needs a type"
            it.n = asStart; skip it.n
          else:
            let start = dest.len
            semExceptionType(c, dest, it)
            var decl = createTokenBuf(8)
            decl.addParLe(LetS, info)
            if it.n.exprKind == PragmaxX:
              # `Type as e {.used.}`: the pragmas go to the decl's pragma slot
              it.n = sub(it.n)
              decl.takeTree it.n # name
              decl.addEmpty() # export marker
              decl.takeTree it.n # pragmas
            else:
              decl.takeTree it.n # name
              decl.addEmpty() # export marker
              decl.addEmpty() # pragmas
            it.n = asStart; skip it.n
            # the type as emitted, an error included, and not as interned: the
            # type cache would hand back the first such error and its position
            decl.addSubtree readonlyCursorAt(dest, start)
            dest.shrink start
            decl.addEmpty() # value
            decl.addParRi()
            var dd = beginRead(decl)
            semLocal c, dest, dd, LetY
        elif it.n.stmtKind == LetS:
          # resem the local declaration:
          semLocal(c, dest, it.n, LetY)
        else:
          semExceptionType(c, dest, it)
        inc c.routine.inExcept
        semStmtBranch c, dest, it, true
        dec c.routine.inExcept
      closeScope(c)
    if it.n.hasMore and it.n.substructureKind == FinU:
      # `return x` must store `x` in `result` before the `finally` runs, as it
      # does under a `defer`: `transformDefer` spells out that sugar.
      c.routine.hasDefer = true
      takeInto dest, it.n:
        withNewScope c:
          semStmtBody c, dest, it.n, true
  if typeKind(it.typ) == AutoT:
    producesVoid c, dest, info, it.typ

proc semUnresolvedWhenBranch(c: var SemContext; dest: var TokenBuf; it: var Item;
                             mode: WhenMode; state: var SemObjectState) =
  ## A branch of a `when` whose condition depends on generic parameters. In a
  ## checked generic its body is type-checked at definition time like an `if`
  ## branch, so the `when` has the branches' common type and a tail `when` is
  ## classified as the result expression or as statements right here. Only
  ## the fields of a generic object stay dependent until instantiation; their
  ## declarations still need stable symbols so generic code can name them.
  case mode
  of NormalWhen:
    withNewScope c:
      semStmtBranch c, dest, it, true
  of ObjectWhen:
    let bodyInfo = it.n.info
    dest.addParLe(StmtsU, bodyInfo)
    semObjectComponent c, dest, it.n, state
    dest.addParRi(it.n.endInfo)

# ---------------- `.feature: "totalWhens"`: platform `when` -> `if (defined "a" ...)` ----------------

proc definedPlatformName(c: var SemContext; n: Cursor): string =
  ## `defined(x)` / `defined x` (unsemchecked) or `(defined x)` (semchecked)
  ## where `x` is a platform name: returns `x` normalized, else "".
  result = ""
  if not n.isTagLit: return
  var n = n
  if n.exprKind in CallKinds:
    n = sub(n)
    let callee = takeIdent(n)
    if callee == StrId(0) or pool.strings[callee] != "defined": return
  elif n.exprKind == DefinedX:
    n = sub(n)
  else:
    return
  if not n.hasMore: return
  let arg = takeIdent(n)
  if arg == StrId(0) or n.hasMore: return
  let name = pool.strings[arg]
  if isPlatformName(name): result = name.normalize

proc isOrNode(n: Cursor): bool =
  ## `a or b` as nifler (`(infix or a b)`) or sem (`(or a b)`) spells it.
  if n.exprKind == OrX: return true
  if n.exprKind == InfixX:
    var op = sub(n)
    let name = takeIdent(op)
    result = name != StrId(0) and pool.strings[name] == "or"
  else:
    result = false

proc collectPlatformLabels(c: var SemContext; n: Cursor; labels: var seq[string]): bool =
  ## The one condition shape `totalWhens` accepts: `defined(a) or defined(b) ...`
  ## over platform names, optionally parenthesized.
  let name = definedPlatformName(c, n)
  if name.len > 0:
    if name notin labels: labels.add name
    return true
  if n.exprKind == ParX:
    var inner = sub(n)
    return inner.hasMore and collectPlatformLabels(c, inner, labels)
  if isOrNode(n):
    var x = sub(n)
    if n.exprKind == InfixX: skip x # the `or` operator
    var operands = 0
    while x.hasMore:
      if not collectPlatformLabels(c, x, labels): return false
      skip x
      inc operands
    return operands == 2
  result = false

proc mentionsPlatform(c: var SemContext; n: Cursor): bool =
  ## Does the condition test a platform name anywhere? Such a `when` is a
  ## platform `when` and must take the `totalWhens` shape.
  if definedPlatformName(c, n).len > 0: return true
  if not n.isTagLit: return false
  var x = sub(n)
  while x.hasMore:
    if mentionsPlatform(c, x): return true
    skip x
  result = false

proc isPlatformWhen(c: var SemContext; n: Cursor): bool =
  var x = sub(n)
  while x.hasMore and x.substructureKind == ElifU:
    let cond = sub(x)
    if mentionsPlatform(c, cond): return true
    skip x
  result = false

proc semPlatformWhen(c: var SemContext; dest: var TokenBuf; it: var Item; mode: WhenMode) =
  ## Rewrites `when defined(a) or defined(b): x elif defined(c): y else: z`
  ## into `if (defined "a" "b"): x elif (defined "c"): y else: z` and checks
  ## that as an `if`: every branch is checked. `(defined "a" "b")` is an
  ## opaque `bool` that only the backend folds, from its platform facts.
  let info = it.n.info
  let whenStart = it.n
  if mode == ObjectWhen or c.routine.kind == NoSym:
    buildErr c, dest, info,
      "under `.feature: \"totalWhens\"` a platform `when` is only allowed inside a routine body"
    it.n = whenStart; skip it.n
    return
  var buf = createTokenBuf(64)
  buf.addParLe(IfS, info)
  var n = sub(it.n)
  while n.hasMore and n.substructureKind == ElifU:
    let elifInfo = n.info
    var x = sub(n)
    var labels: seq[string] = @[]
    if not collectPlatformLabels(c, x, labels):
      buildErr c, dest, x.info,
        "under `.feature: \"totalWhens\"` a platform `when` condition must be `defined(a) or defined(b) ...` over platform names: " &
        asNimCode(x)
      it.n = whenStart; skip it.n
      return
    buf.addParLe(ElifU, elifInfo)
    buf.addParLe(DefinedX, x.info)
    for l in labels: buf.addStrLit(l, elifInfo)
    buf.addParRi()
    skip x
    takeTree buf, x
    buf.addParRi()
    skip n
  if n.hasMore and n.substructureKind == ElseU:
    takeTree buf, n
  buf.addParRi()
  var ifIt = Item(n: beginRead(buf), typ: it.typ)
  semIf c, dest, ifIt
  it.typ = ifIt.typ
  it.n = whenStart; skip it.n

proc semWhenImpl(c: var SemContext; dest: var TokenBuf; it: var Item; mode: WhenMode;
                 state: var SemObjectState) =
  if TotalWhensFeature in c.features and isPlatformWhen(c, it.n):
    semPlatformWhen c, dest, it, mode
    return
  let start = dest.len
  let info = it.n.info
  dest.addParLe(it.n.cursorTagId, it.n.info)
  let whenStart = it.n
  it.n = sub(it.n)
  var leaveUnresolved = false
  if it.n.hasMore and it.n.substructureKind == ElifU:
    while it.n.hasMore and it.n.substructureKind == ElifU:
      dest.addParLe(it.n.cursorTagId, it.n.info)
      let elifStart = it.n
      it.n = sub(it.n)
      let condStart = dest.len
      var phase = SemcheckBodies
      swap c.phase, phase
      semConstBoolExpr c, dest, it.n, allowUnresolved = c.inGenericDefinition > 0
      swap c.phase, phase
      let condValue = cursorAt(dest, condStart).exprKind
      if not leaveUnresolved:
        if condValue == TrueX:
          dest.shrink start
          case mode
          of NormalWhen:
            semExprMissingPhases c, dest, it, SemcheckSignatures
          of ObjectWhen:
            semObjectComponent c, dest, it.n, state
          it.n = elifStart; skip it.n # finish elif
          while it.n.hasMore: skip it.n
          it.n = whenStart; skip it.n
          return
        elif condValue != FalseX:
          # erroring/unresolved condition, leave entire statement as unresolved
          leaveUnresolved = true
      if leaveUnresolved:
        # might have been set above
        semUnresolvedWhenBranch c, dest, it, mode, state
      else:
        takeTree dest, it.n
      dest.addParRi(it.n.endInfo)
      it.n = elifStart; skip it.n
  else:
    buildErr c, dest, it.n.endInfo, "illformed AST: `elif` inside `if` expected"
  if it.n.hasMore and it.n.substructureKind == ElseU:
    dest.addParLe(it.n.cursorTagId, it.n.info)
    let elseStart = it.n
    it.n = sub(it.n)
    if not leaveUnresolved:
      dest.shrink start
      case mode
      of NormalWhen:
        semExprMissingPhases c, dest, it, SemcheckSignatures
      of ObjectWhen:
        semObjectComponent c, dest, it.n, state
      it.n = elseStart; skip it.n # finish else
      while it.n.hasMore: skip it.n
      it.n = whenStart; skip it.n
      return
    else:
      semUnresolvedWhenBranch c, dest, it, mode, state
    dest.addParRi(it.n.endInfo)
    it.n = elseStart; skip it.n
  dest.addParRi(it.n.endInfo)
  it.n = whenStart; skip it.n
  if not leaveUnresolved:
    # none of the branches evaluated, output nothing
    dest.shrink start
    producesVoid c, dest, info, it.typ
  elif mode == ObjectWhen:
    it.typ = c.types.untypedType
  elif typeKind(it.typ) == AutoT:
    producesVoid c, dest, info, it.typ

proc semWhen(c: var SemContext; dest: var TokenBuf; it: var Item) =
  case c.phase
  of SemcheckTopLevelSyms:
    # XXX `const`s etc are not evaluated yet, so we cannot compile the `when` conditions
    # so symbols inside of `when` are not defined until `SemcheckSignatures`
    # effectively this means types defined in `when` cannot be used before they are declared
    # but this was already not possible in original Nim
    dest.takeTree it.n
    return
  of SemcheckSignaturesInProgress, SemcheckSignatures,
     SemcheckBodiesInProgress, SemcheckBodies:
    discard

  inc c.inWhen
  # dummy value, not used for when statements, only for object types:
  var state = SemObjectState(isExported: false, isAnum: false)
  semWhenImpl(c, dest, it, NormalWhen, state)
  dec c.inWhen

proc checkCaseRange(c: var SemContext; dest: var TokenBuf; rangePos: int; info: NifLineInfo;
                    a, b: xint; seen: var seq[(xint, xint)]) =
  ## Checks the case label range `a..b` just emitted at `rangePos`. `seen`
  ## takes only a range of two values with `a <= b`. An error replaces the
  ## range and keeps it as its origin, so the label stays one node.
  var msg = ""
  if a.isNaN or b.isNaN:
    discard "a bound that failed to evaluate has its error in the tree already"
  elif b < a:
    msg = "empty range in case label: " & asNimCode(readonlyCursorAt(dest, rangePos))
  elif seen.doesOverlapOrIncl(a, b):
    msg = "overlapping values"
  if msg.len > 0:
    var orig = createTokenBuf()
    for i in rangePos..<dest.len: orig.add dest[i]
    dest.shrink rangePos
    c.buildErr dest, info, msg, beginRead(orig)

proc semCaseOfValueImpl(c: var SemContext; dest: var TokenBuf; it: var Item; selectorType: TypeCursor;
                    seen: var seq[(xint, xint)]) =
  while it.n.hasMore:
    let info = it.n.info
    if isRangeExpr(it.n):
      let rangePos = dest.len
      var a, b: xint
      it.n.into: # call
        skip it.n # `..`
        dest.buildTree RangeU, it.n.info:
          a = evalConstIntExpr(c, dest, it.n, selectorType)
          b = evalConstIntExpr(c, dest, it.n, selectorType)
      checkCaseRange c, dest, rangePos, info, a, b, seen
    elif it.n.substructureKind == RangeU:
      let rangePos = dest.len
      var a, b: xint
      takeInto dest, it.n:
        a = evalConstIntExpr(c, dest, it.n, selectorType)
        b = evalConstIntExpr(c, dest, it.n, selectorType)
      checkCaseRange c, dest, rangePos, info, a, b, seen
    else:
      if it.n.exprKind == CurlyX:
        var beforeSetType = dest.len
        dest.buildTree SetT, info:
          dest.addSubtree selectorType

        var curlyExpr = Item(n: it.n, typ: typeToCursor(c, dest, beforeSetType))

        shrink(dest, beforeSetType)

        var beforeExpr = dest.len
        semExpr c, dest, curlyExpr
        shrink(dest, beforeExpr)

        it.n.into:
          semCaseOfValueImpl(c, dest, it, selectorType, seen)
      else:
        evalConstCaseBranch(c, dest, it, selectorType, seen, info)

proc semCaseOfValue(c: var SemContext; dest: var TokenBuf; it: var Item; selectorType: TypeCursor;
                    seen: var seq[(xint, xint)]) =
  if it.n.substructureKind == RangesU:
    takeInto dest, it.n:
      semCaseOfValueImpl(c, dest, it, selectorType, seen)
  else:
    buildErr c, dest, it.n.info, "`ranges` within `of` expected"
    skip it.n

proc semCaseOfValueString(c: var SemContext; dest: var TokenBuf; it: var Item; selectorType: TypeCursor;
                          seen: var HashSet[StrId]) =
  if it.n.substructureKind == RangesU:
    takeInto dest, it.n:
      while it.n.hasMore:
        let info = it.n.info
        let s = evalConstStrExpr(c, dest, it.n, selectorType) # will error if range is given
        if s != StrId(0): # otherwise error
          # use literal id as value:
          if seen.containsOrIncl(s):
            buildErr c, dest, info, "value already handled"
  else:
    buildErr c, dest, it.n.info, "`ranges` within `of` expected"
    skip it.n

proc semCaseOfValueFloat(c: var SemContext; dest: var TokenBuf; it: var Item; selectorType: TypeCursor;
                         seen: var seq[float]) =
  ## A float label is a single constant value; a range is refused.
  if it.n.substructureKind == RangesU:
    takeInto dest, it.n:
      while it.n.hasMore:
        let info = it.n.info
        var x = 0.0
        if not evalConstFloatExpr(c, dest, it.n, selectorType, x):
          discard "the error is in the tree already"
        elif x in seen:
          buildErr c, dest, info, "value already handled"
        else:
          seen.add x
  else:
    buildErr c, dest, it.n.info, "`ranges` within `of` expected"
    skip it.n

proc checkExhaustiveness(c: var SemContext; dest: var TokenBuf; info: NifLineInfo; selectorType: TypeCursor; seen: seq[(xint, xint)]) =
  var total = createXint(0'i32)
  for s in items(seen):
    total = total + s[1] - s[0] + createXint(1'i32)

  # Peel the selector down to the enum declaration. This was a loop with a fuel
  # counter, but it could never take a second hop: the only assignment to `typ`
  # was followed by `break`, so every other path left `typ` -- and therefore the
  # whole loop state -- exactly as it was and simply burned the fuel. An alias
  # chain (`type A = B`) is still not followed; the `total == lengthOrd` count
  # below is what covers those.
  var typ = selectorType
  if typ.isSymbol:
    let impl = getTypeSection(typ.symId)
    if impl.kind == TypeY and impl.body.typeKind in {EnumT, HoleyEnumT, AnumT}:
      typ = impl.body

  if typ.typeKind != HoleyEnumT:
    # quick check based on the `total` count:
    if total == lengthOrd(c, selectorType):
      return

  if typ.typeKind in {EnumT, HoleyEnumT, AnumT}:
    # check if all values are handled:
    let edecl = asEnumDecl(typ)
    var field = edecl.body
    var missing = ""
    field.into:
      skip field, SkipType
      if edecl.kind == AnumT:
        skip field, AnyType
      while field.hasMore:
        let f = takeLocal(field, SkipFinalParRi)
        let v: xint
        var vnode = f.val.childCursor # skip tuple tag
        case vnode.kind
        of IntLit:
          v = createXint vnode.intVal
        of UIntLit:
          v = createXint vnode.uintVal
        else:
          var dummyDest = createTokenBuf(4)
          v = semEnumOrdinalValue(c, dummyDest, vnode)
        if not seen.contains(v):
          if missing.len > 0: missing.add ", "
          missing.add pool.symBasename(f.name.symId)
    if missing.len > 0:
      buildErr c, dest, info, "not all cases are covered; missing: {" & missing & "}"
  else:
    buildErr c, dest, info, "not all cases are covered"

type
  SumTypeInfo = object
    valid: bool
    discrimSym: SymId
    discrimType: Cursor
    isRef: bool
    objTypeSym: SymId
    invokeArgs: Cursor # non-default if the selector is a generic instantiation

proc findSumTypeInfo(selectorType: TypeCursor): SumTypeInfo =
  result = SumTypeInfo(valid: false)
  var t = skipModifier(selectorType)
  var isRef = false
  if t.typeKind in {RefT, PtrT}:
    isRef = true
    inc t
  let invokeArgs = skipInvoke(t)
  if t.kind != Symbol: return
  let typeSym = t.symId
  let res = tryLoadSym(typeSym)
  if res.status != LacksNothing: return
  let decl = asTypeDecl(res.decl)
  if decl.kind != TypeY: return
  var body = decl.body
  if body.typeKind in {RefT, PtrT}:
    isRef = true
    inc body
    discard skipInvoke(body)
    # Follow symbol to inner object type for ref/ptr objects:
    if body.isSymbol:
      let innerRes = tryLoadSym(body.symId)
      if innerRes.status != LacksNothing: return
      let innerDecl = asTypeDecl(innerRes.decl)
      if innerDecl.kind != TypeY: return
      body = innerDecl.body
  if body.typeKind != ObjectT: return
  let obj = asObjectDecl(body)
  var field = obj.body
  inc field  # past (object
  skip field, AnyType  # parent type / inheritance slot
  while field.hasMore and field.substructureKind == FldU:
    skip field
  if not field.hasMore or field.substructureKind != CaseU: return
  inc field  # past (case
  if not field.hasMore or field.substructureKind != FldU: return
  let fld = asLocal(field)
  var discrimType = fld.typ
  if discrimType.isSymbol:
    let typeRes = tryLoadSym(discrimType.symId)
    if typeRes.status == LacksNothing:
      let td = asTypeDecl(typeRes.decl)
      if td.body.typeKind == AnumT:
        result = SumTypeInfo(valid: true, discrimSym: fld.name.symId,
                             discrimType: fld.typ, isRef: isRef,
                             objTypeSym: typeSym, invokeArgs: invokeArgs)

proc findSumTypeBranch(sumType: TypeCursor; name: StrId): SymId =
  ## The branch `name` of the sum type `sumType`, or `SymId(0)`.
  result = SymId(0)
  let sumInfo = findSumTypeInfo(sumType)
  if sumInfo.valid and sumInfo.discrimType.isSymbol:
    let anum = getTypeSection(sumInfo.discrimType.symId)
    if anum.kind == TypeY and anum.body.typeKind == AnumT:
      result = findEnumField(asEnumDecl(anum.body), name)

type
  SumTypeBranchField = object
    sym: SymId
    typ: TypeCursor

proc sumTypeObjDecl(ownerTypeSym: SymId): TypeDecl =
  ## The object type declaration behind a sum type's owner. For
  ## `type T = ref object` the owner is `T` and the object is the split-off
  ## `T.Obj`, which carries its own, freshly named, copies of `T`'s typevars --
  ## so the caller needs the object's declaration, not the alias's.
  ## `result.body` is the `(object ...)` itself, which for an inline
  ## `(ref (object ...))` body is one level below `result`'s own body.
  ## `result.kind` is `TypeY` iff an object was found.
  result = default(TypeDecl)
  let res = tryLoadSym(ownerTypeSym)
  if res.status != LacksNothing: return
  var decl = asTypeDecl(res.decl)
  if decl.kind != TypeY: return
  var body = decl.body
  if body.typeKind in {RefT, PtrT}:
    inc body
    discard skipInvoke(body)
    # Follow symbol to inner object type:
    if body.isSymbol:
      decl = asTypeDecl(tryLoadSym(body.symId).decl)
      if decl.kind != TypeY: return
      body = decl.body
  if body.typeKind != ObjectT: return
  result = decl
  result.body = body

proc findBranchFields(ownerTypeSym: SymId; efldSym: SymId): seq[SumTypeBranchField] =
  ## Find the fields belonging to the branch identified by `efldSym`.
  ## Matches by name so it works across generic instantiations where
  ## the efld syms differ from the original definition.
  result = @[]
  let decl = sumTypeObjDecl(ownerTypeSym)
  if decl.kind != TypeY: return
  let obj = asObjectDecl(decl.body)
  var n = obj.body
  n = sub(n)  # past (object; bounds the walk under vpr
  skip n  # parent type / inheritance slot
  while n.substructureKind in {FldU, GfldU}:
    skip n
  if n.substructureKind != CaseU: return
  n = sub(n)  # past (case
  skip n # skip discriminator fld
  let efldName = symToIdent(efldSym)
  while n.hasMore:
    if n.substructureKind == OfU:
      let ofStart = n
      n = sub(n)
      var found = false
      if n.substructureKind == RangesU:
        var scan = n
        scan = sub(scan)  # throwaway copy
        while scan.hasMore:
          if scan.isSymbol and sameIdent(scan.symId, efldName):
            found = true
            break
          skip scan
      skip n # skip ranges
      if found and n.substructureKind == StmtsU:
        n = sub(n)
        while n.hasMore:
          if n.substructureKind in {FldU, GfldU}:
            let f = asLocal(n)
            result.add SumTypeBranchField(sym: f.name.symId, typ: f.typ)
          skip n
        return
      else:
        skip n # skip stmts
      n = ofStart; skip n # past the of's (elided) close
    else:
      skip n

proc getEfldOrdinal(sym: SymId): xint =
  let res = tryLoadSym(sym)
  if res.status == LacksNothing and res.decl.substructureKind == EfldU:
    var n = res.decl
    skipToLocalType n
    skip n # skip type → now at value
    if n.isTagLit: # TupX
      inc n
      if n.isIntLit:
        return createXint n.intVal
  return createNaN()

type
  SumTypeBinding = object
    ident: StrId
    fieldSym: SymId
    fieldType: TypeCursor
    info: NifLineInfo

proc isBranchOf(sym, anum: SymId): bool =
  ## `sym` is a branch of the sum type whose discriminator type is `anum`,
  ## or of any sum type when `anum` is `SymId(0)`.
  result = isAnumEfld(sym)
  if result and anum != SymId(0):
    var n = tryLoadSym(sym).decl
    skipToLocalType n
    result = n.isSymbol and n.symId == anum

proc findOneofEfld(c: var SemContext; name: StrId; anum = SymId(0)): SymId =
  ## A `case` pattern passes the selector's `anum`: it names a branch of
  ## that sum type, not an equally named branch of another one in scope.
  result = SymId(0)
  let ignoreStyle = IgnoreStyleFeature in c.features
  var scope = c.currentScope
  while scope != nil:
    for k in stylesOfScope(scope, name, ignoreStyle):
      for sym in scope.tab.getOrDefault(k):
        if sym.kind == EfldY and isBranchOf(sym.name, anum):
          return sym.name
    scope = scope.up
  for realName in stylesOfImport(c.importTab, name, ignoreStyle):
    for moduleSym in c.importTab.getOrQuit(realName):
      let iface = addr c.importedModules.getOrQuit(moduleSym).iface
      for foreignName in stylesOfIface(iface[], realName, ignoreStyle):
        let candidates = iface[].getOrDefault(foreignName)
        for defId in candidates:
          if isBranchOf(defId, anum):
            return defId

proc isSumTypeConstr(c: var SemContext; n: Cursor): bool =
  ## `Branch(field: value, ...)`, a sum type's branch name used as its
  ## constructor. It infers only the type arguments its own fields mention
  ## (`Ok(v: 1)` cannot know `E`), so it is the expression that needs the
  ## type its context expects.
  result = false
  if n.exprKind in {CallX, CmdX, OconstrX}:
    let head = sub(n)
    result = head.isIdent and findOneofEfld(c, head.strId) != SymId(0)

proc yieldsSumTypeConstr(c: var SemContext; n: Cursor): bool =
  ## Every value `n` can produce is a sum type constructor, a tuple/array/set
  ## literal or an overloaded name the return type picks: the
  ## constructor itself, or an `if` with an `else`, a `case`, or a block whose
  ## every branch ends in one. Such an expression needs the type its context
  ## expects. A constructor cannot be a statement, so giving it that type never
  ## turns a statement (`result = ...`) into a type error.
  if n.exprKind in {TupX, BracketX, CurlyX} or isSumTypeConstr(c, n): return true
  if n.kind == Ident or n.exprKind == QuotedX:
    # An overloaded name (`step` for a `proc` return type) can be a statement
    # too: a parameterless template among its overloads. The narrowing check,
    # not the name's shape, keeps that one a statement: the name gets the
    # return type only when the return type picks one of its candidates.
    var choice = createTokenBuf(8)
    if buildSymChoice(c, choice, getIdent(n), n.info, InnerMost) > 1 and
        tryNarrowChoice(addr c, cursorAt(choice, 0), c.routine.returnType) != SymId(0):
      return true
  result = false
  # `if`s rather than a `case`: `stmtKind` and `substructureKind` are enums
  # in which only a few values matter here, and nimony does not allow an
  # `else` in a `case` over an enum.
  let kind = n.stmtKind
  if kind == StmtsS:
    var it = sub(n)
    var last = default(Cursor)
    while it.hasMore:
      last = it
      skip it
    result = not cursorIsNil(last) and yieldsSumTypeConstr(c, last)
  elif kind in {IfS, CaseS}:
    # Every branch must end in a constructor; an `if` also needs its `else`
    # (a `case` is exhaustive or does not compile).
    var it = sub(n)
    if kind == CaseS: skip it # the selector
    var branches = 0
    var hasElse = false
    result = true
    while result and it.hasMore:
      let branchKind = it.substructureKind
      if branchKind in {ElifU, OfU}:
        var action = sub(it)
        skip action # the condition or the ranges
        result = yieldsSumTypeConstr(c, action)
      elif branchKind == ElseU:
        hasElse = true
        result = yieldsSumTypeConstr(c, sub(it))
      else:
        result = false
      inc branches
      skip it
    result = result and branches > 0 and (kind == CaseS or hasElse)

proc semSumTypeCaseOfValue(c: var SemContext; dest: var TokenBuf; it: var Item;
                            selectorType: TypeCursor; objTypeSym: SymId;
                            seen: var seq[(xint, xint)];
                            bindings: var seq[SumTypeBinding]) =
  if it.n.substructureKind != RangesU:
    buildErr c, dest, it.n.info, "`ranges` within `of` expected"
    skip it.n
    return
  bindings.setLen 0
  let anum = selectorType.symId
  takeInto dest, it.n:
    while it.n.hasMore:
      let info = it.n.info
      if it.n.exprKind in CallKinds:
        let callStart = it.n
        it.n = sub(it.n)
        let branchName = getIdent(it.n)
        if branchName != StrId(0):
          let efldSym = findOneofEfld(c, branchName, anum)
          if efldSym == SymId(0):
            buildErr c, dest, info, "undeclared sum type branch: " & pool.strings[branchName]
            while it.n.hasMore: skip it.n
            it.n = callStart; skip it.n
            continue
          dest.addSymUse(efldSym, info)
          skip it.n
          let ordVal = getEfldOrdinal(efldSym)
          if not ordVal.isNaN:
            if seen.containsOrIncl(ordVal):
              buildErr c, dest, info, "value already handled"
          let branchFields = findBranchFields(objTypeSym, efldSym)
          var fieldIdx = 0
          while it.n.hasMore:
            if it.n.isIdent and fieldIdx < branchFields.len:
              bindings.add SumTypeBinding(
                ident: it.n.strId,
                fieldSym: branchFields[fieldIdx].sym,
                fieldType: branchFields[fieldIdx].typ,
                info: it.n.info)
            elif it.n.isIdent:
              buildErr c, dest, it.n.info, "too many bindings for sum type branch"
            inc it.n
            inc fieldIdx
          it.n = callStart; skip it.n # skip call ')'
        elif it.n.exprKind == CurlyX:
          var firstEfld = SymId(0)
          var firstBranchFields: seq[SumTypeBranchField] = @[]
          it.n.into: # curly
            while it.n.hasMore:
              let branchName = getIdent(it.n)
              if branchName != StrId(0):
                let efldSym = findOneofEfld(c, branchName, anum)
                if efldSym == SymId(0):
                  buildErr c, dest, it.n.info, "undeclared sum type branch: " & pool.strings[branchName]
                else:
                  dest.addSymUse(efldSym, it.n.info)
                  let ordVal = getEfldOrdinal(efldSym)
                  if not ordVal.isNaN:
                    if seen.containsOrIncl(ordVal):
                      buildErr c, dest, it.n.info, "value already handled"
                  if firstEfld == SymId(0):
                    firstEfld = efldSym
                    firstBranchFields = findBranchFields(objTypeSym, efldSym)
                  else:
                    let otherFields = findBranchFields(objTypeSym, efldSym)
                    if otherFields.len != firstBranchFields.len or
                        (otherFields.len > 0 and otherFields[0].sym != firstBranchFields[0].sym):
                      buildErr c, dest, it.n.info,
                        "branches in set pattern must come from the same `of` declaration"
              skip it.n
          if firstEfld != SymId(0):
            var fieldIdx = 0
            while it.n.hasMore:
              if it.n.isIdent and fieldIdx < firstBranchFields.len:
                bindings.add SumTypeBinding(
                  ident: it.n.strId,
                  fieldSym: firstBranchFields[fieldIdx].sym,
                  fieldType: firstBranchFields[fieldIdx].typ,
                  info: it.n.info)
              elif it.n.isIdent:
                buildErr c, dest, it.n.info, "too many bindings for sum type branch"
              inc it.n
              inc fieldIdx
          else:
            while it.n.hasMore:
              inc it.n
          it.n = callStart; skip it.n # skip call ')'
        else:
          buildErr c, dest, info, "identifier expected for sum type branch name"
          while it.n.hasMore: skip it.n
          it.n = callStart; skip it.n
      else:
        evalConstCaseBranch(c, dest, it, selectorType, seen, info)

proc semObjectCaseBranch(c: var SemContext; dest: var TokenBuf; it: var Item;
                         state: var SemObjectState) =
  if it.n.stmtKind == StmtsS:
    takeInto dest, it.n:
      while it.n.hasMore:
        semObjectComponent c, dest, it.n, state
  elif it.n.substructureKind == NilU:
    # An empty branch (`of X: discard`) parses to a bare `(nil)` body. Emit a
    # well-formed empty `(stmts)` instead so downstream variant walkers (type
    # navigation, sizeof, hooks) see the same body shape as a normal branch,
    # rather than a `(nil)` that several `while hasMore` loops fail to advance
    # past (an effectively-infinite compile).
    dest.addParLe(StmtsS, it.n.info)
    dest.addParRi()
    skip it.n
  else:
    dest.addParLe(StmtsS, it.n.info)
    semObjectComponent c, dest, it.n, state
    dest.addParRi()

proc buildEfld(buf: var TokenBuf; sym: SymId; parentType: SymId;
               ordinal: int; name: StrId; info: NifLineInfo;
               exported: bool) =
  buf.addParLe(EfldY, info)
  buf.addSymDef(sym, info)
  if exported:
    buf.addIdent(pool.strings.getOrIncl("x"), info)
  else:
    buf.addDotToken()
  buf.addDotToken()
  buf.addSymUse(parentType, info)
  buf.addParLe(TupX, info)
  buf.addIntLit(int64(ordinal), info)
  buf.addStrLit pool.strings[name], info
  buf.addParRi()
  buf.addParRi()

proc synthSumTypeDiscriminator(c: var SemContext; dest: var TokenBuf;
                                it: var Item; info: NifLineInfo;
                                state: var SemObjectState): TypeCursor =
  skip it.n # skip the empty (fld . . . . .)

  type BranchInfo = object
    name: StrId
    info: NifLineInfo
  var branches: seq[BranchInfo] = @[]
  var seen = initHashSet[StrId]()
  var scan = it.n
  while scan.substructureKind == OfU:
    scan.into:                                  # (of ...)
      if scan.substructureKind == RangesU:
        scan.into:                              # (ranges ...)
          while scan.hasMore:
            if scan.isIdent:
              let name = scan.strId
              if seen.containsOrIncl(name):
                buildErr c, dest, scan.info, "duplicate sum type branch name: " & pool.strings[name]
              else:
                branches.add BranchInfo(name: name, info: scan.info)
            skip scan
      skip scan                                 # action subtree
  if scan.substructureKind == ElseU:
    buildErr c, dest, scan.info, "sum type case objects cannot have an else branch"

  var typeNameStr = "`sumtype"
  c.makeGlobalSym(typeNameStr)
  let oneofTypeSym = pool.symId(typeNameStr)

  var efldSyms: seq[(SymId, StrId)] = @[]
  var typeBuf = createTokenBuf(30)
  typeBuf.addParLe(TypeY, info)
  typeBuf.addSymDef(oneofTypeSym, info)
  typeBuf.addDotToken()
  typeBuf.addDotToken()
  typeBuf.addDotToken()
  typeBuf.addParLe(AnumT, info)
  typeBuf.addSubtree c.types.uint8Type
  # Store the owning type sym so that constructor type inference can trace
  # efld → anum → owner type (works cross-module). For a `ref`/`ptr` object
  # this is the outer alias, so that `Add(...)` yields the `ref`:
  if state.ownerSym != SymId(0):
    typeBuf.addSymUse(state.ownerSym, info)
  else:
    typeBuf.addDotToken()
  for i, b in branches:
    let sym = identToSym(c, pool.strings[b.name], EfldY)
    efldSyms.add (sym, b.name)
    buildEfld(typeBuf, sym, oneofTypeSym, i, b.name, b.info, state.isExported)
  typeBuf.addParRi()
  typeBuf.addParRi()

  programs.publish oneofTypeSym, typeBuf, 0, c.phase
  if c.inTypeInst > 0 or c.typeDeclScope == nil:
    # a generic instance is declared once per module, at its end:
    c.pendingSumtypes.add typeBuf
  else:
    # emitted after the declaration that owns it, and only if that is:
    c.declSumtypes.add typeBuf
    # Only inject constructors for the original generic definition,
    # not for each instantiation (which would cause ambiguous names).
    # They are declared where the type is, like enum fields:
    for i, (sym, name) in efldSyms:
      var efldBuf = createTokenBuf(10)
      buildEfld(efldBuf, sym, oneofTypeSym, i, name, branches[i].info, state.isExported)
      programs.publish sym, efldBuf, c.phase
      let s = Sym(kind: EfldY, name: sym, pos: ImportedPos)
      c.typeDeclScope.addOverloadable(name, s)

  var fldNameStr = "`kind"
  c.makeFieldSym(fldNameStr)
  let fldSym = pool.symId(fldNameStr)
  dest.addParLe(FldY, info)
  dest.addSymDef(fldSym, info)
  if state.isExported:
    dest.addIdent(pool.strings.getOrIncl("x"), info)
  else:
    dest.addDotToken()
  dest.addDotToken()
  let typePos = dest.len
  dest.addSymUse(oneofTypeSym, info)
  dest.addDotToken()
  dest.addParRi()

  result = typeToCursor(c, dest, typePos)

proc semCaseImpl(c: var SemContext; dest: var TokenBuf; it: var Item; mode: CaseMode;
                 state: var SemObjectState) =
  let info = it.n.info
  let caseDestStart = dest.len
  dest.addParLe(it.n.cursorTagId, it.n.info)
  let caseStart = it.n
  it.n = sub(it.n)
  var selectorType = default(Cursor)
  var isSumType = false
  var stInfo = SumTypeInfo(valid: false)
  var savedSelector = createTokenBuf(4)
  case mode
  of NormalCase:
    let selectorStart = dest.len
    let selectorInfo = it.n.info
    var selector = Item(n: it.n, typ: c.types.autoType)
    semExpr c, dest, selector
    it.n = selector.n
    selectorType = skipModifier(selector.typ)
    if selectorType.isSymbol and getTypeSection(selectorType.symId).kind == TypevarY:
      # A typevar is not its constraint: `[T: string]` does not make `x: T` a
      # `string`, and `[T: int]` does not make it an `int`.
      # The labels cannot be checked against `T`: the whole `case` becomes the
      # error instead of one error per label.
      let msg = "`case` selector of generic type `" & typeToString(selectorType) &
        "` is not supported; use a concrete type such as `x: int` or `x: string`"
      dest.shrink caseDestStart
      buildErr c, dest, selectorInfo, msg, caseStart
      it.n = caseStart
      skip it.n
      return
    stInfo = findSumTypeInfo(selectorType)
    if stInfo.valid:
      isSumType = true
      for i in selectorStart ..< dest.len:
        savedSelector.add dest[i]
      dest.shrink selectorStart
      var needsExprClose = false
      # A symbol may carry line-info/extended suffix tokens. Those are not part
      # of the selector expression, so they must not force a `case` temp.
      if lastValueStart(savedSelector) != 0 or savedSelector[0].kind != Symbol:
        dest.addParLe(ExprX, info)
        needsExprClose = true
        # A location (`h.opt`, `p[].opt`, `a[i]`) is bound like a pattern
        # variable: the temp names the location, evaluated once, so the
        # bindings are views into it and inherit its mutability (#3424).
        # Any other selector is a value: a `var` temp holds it.
        let tmpKind = if not stInfo.isRef and
                         isAddressable(cursorAt(savedSelector, 0)): PatternvarY
                      else: VarY
        var tmpName = "`case"
        c.makeLocalSym(tmpName)
        let tmpSym = pool.symId(tmpName)
        let tmpDeclStart = dest.len
        dest.addParLe(if tmpKind == PatternvarY: PatternvarS else: VarS, info)
        dest.addSymDef(tmpSym, info)
        dest.addDotToken()
        dest.addDotToken()
        if tmpKind == PatternvarY:
          dest.addParLe(MutT, info)
          dest.addSubtree selectorType
          dest.addParRi()
        else:
          dest.addSubtree selectorType
        for i in 0 ..< savedSelector.len:
          dest.add savedSelector[i]
        dest.addParRi()
        publish c, dest, tmpSym, tmpDeclStart
        let s = Sym(kind: tmpKind, name: tmpSym, pos: tmpDeclStart)
        discard addNonOverloadable(c.currentScope, pool.strings.getOrIncl(tmpName), s)
        savedSelector = createTokenBuf(1)
        savedSelector.addSymUse(tmpSym, info)
      if stInfo.isRef:
        dest.addParLe(DdotX, info)
      else:
        dest.addParLe(DotX, info)
      for i in 0 ..< savedSelector.len:
        dest.add savedSelector[i]
      dest.addSymUse(stInfo.discrimSym, info)
      dest.addIntLit(0, info)
      dest.addParRi()
      if needsExprClose:
        dest.addParRi()
      selectorType = stInfo.discrimType
  of ObjectCase:
    var probe = it.n
    inc probe
    if probe.isDotToken:
      selectorType = synthSumTypeDiscriminator(c, dest, it, info,
        state)
    else:
      let selectorStart = dest.len
      semLocal(c, dest, it.n, FldY)
      let field = cursorAt(dest, selectorStart)
      let fieldType = asLocal(field).typ
      let fieldTypePos = cursorToPosition(dest, fieldType)
      selectorType = typeToCursor(c, dest, fieldTypePos)
      if not isOrdinalType(selectorType):
        buildErr c, dest, info, "selector must be of an ordinal type"

  let isString = if isSumType: false else: isSomeStringType(selectorType)
  let isFloat = not isSumType and selectorType.typeKind == FloatT
  var seen: seq[(xint, xint)] = @[]
  var seenStr = initHashSet[StrId]()
  var seenFloat: seq[float] = @[]
  var bindings: seq[SumTypeBinding] = @[]
  if it.n.hasMore and it.n.substructureKind == OfU:
    while it.n.hasMore and it.n.substructureKind == OfU:
      dest.addParLe(it.n.cursorTagId, it.n.info)
      let ofStart = it.n
      it.n = sub(it.n)
      if isSumType:
        semSumTypeCaseOfValue c, dest, it, selectorType, stInfo.objTypeSym, seen, bindings
      elif isString:
        semCaseOfValueString c, dest, it, selectorType, seenStr
      elif isFloat:
        semCaseOfValueFloat c, dest, it, selectorType, seenFloat
      else:
        semCaseOfValue c, dest, it, selectorType, seen
      case mode
      of NormalCase:
        if isSumType and bindings.len > 0:
          # For generic instantiations, build bindings to instantiate field types:
          var typeBindings = initTable[SymId, Cursor]()
          if stInfo.invokeArgs != default(Cursor):
            let objDecl = getTypeSection(stInfo.objTypeSym)
            typeBindings = bindInvokeArgs(objDecl, stInfo.invokeArgs)
          withNewScope c:
            # The bindings precede the branch body, which is typed like any
            # other branch: it can be the value of a `case` expression.
            let bodyStart = dest.len
            dest.addParLe(StmtsS, it.n.info)
            for b in bindings:
              var bindName = pool.strings[b.ident]
              c.makeLocalSym(bindName)
              let bindSym = pool.symId(bindName)
              let declStart = dest.len
              dest.addParLe(PatternvarS, b.info)
              dest.addSymDef(bindSym, b.info)
              dest.addDotToken()
              dest.addDotToken()
              dest.addParLe(MutT, b.info)
              if typeBindings.len > 0:
                let concreteType = instantiateType(c, b.fieldType, typeBindings)
                dest.addSubtree concreteType
              else:
                dest.addSubtree b.fieldType
              dest.addParRi()
              if stInfo.isRef:
                dest.addParLe(DdotX, b.info)
              else:
                dest.addParLe(DotX, b.info)
              for i in 0 ..< savedSelector.len:
                dest.add savedSelector[i]
              dest.addSymUse(b.fieldSym, b.info)
              # Like `fields()`, the binding names the field for the code
              # that matched the branch: the type's module authorizes it.
              addFieldsAccessToken(dest, b.info,
                genericRootSym(getTypeSection(stInfo.objTypeSym)))
              dest.addParRi()
              dest.addParRi()
              publish c, dest, bindSym, declStart
              let s = Sym(kind: PatternvarY, name: bindSym, pos: declStart)
              if addNonOverloadable(c.currentScope, b.ident, s) == Conflict:
                buildErr c, dest, b.info, "attempt to redeclare: " & pool.strings[b.ident]
            semStmtBranch c, dest, it, false
            dest.addParRi()
            if classifyType(c, it.typ) notin {VoidT, AutoT}:
              setTagAt(dest, bodyStart, TagId(ExprTagId))
        else:
          withNewScope c:
            semStmtBranch c, dest, it, true
      of ObjectCase:
        semObjectCaseBranch(c, dest, it, state)
      dest.addParRi(it.n.endInfo)
      it.n = ofStart; skip it.n
  else:
    buildErr c, dest, it.n.endInfo, "illformed AST: `of` inside `case` expected"
  if it.n.hasMore and it.n.substructureKind == ElseU:
    takeInto dest, it.n:
      case mode
      of NormalCase:
        withNewScope c:
          semStmtBranch c, dest, it, true
      of ObjectCase:
        semObjectCaseBranch(c, dest, it, state)
  elif not isString:
    # `info` (the case head) — the close's info is elided under vpr and
    # the diagnostic should point at the `case` statement anyway:
    checkExhaustiveness c, dest, info, selectorType, seen

  # `of`* `else`? is the whole grammar this pass implements, but nifler parses
  # every branch form Nim's `case` admits — including the `elif` chain Nim allows
  # after the `of`s. Anything still unconsumed here used to be dropped without a
  # diagnostic: the `of` loop stopped at the first `elif`, the `else` test then
  # saw an `elif` and declined, and the close below sealed a `case` missing every
  # branch from the `elif` onwards. That is a compiler silently deleting code —
  # a `case`+`elif` in `hexer/coro_transform` compiled clean and produced a hexer
  # whose `coroTr` had lost its default branch, which broke the self-host. Say so
  # instead. (Supporting the form — desugaring the tail into an `if` inside the
  # `else` — is a separate change; erroring is what keeps it from being silent.)
  while it.n.hasMore:
    let what = if it.n.substructureKind == ElifU: "`elif`" else: "this"
    buildErr c, dest, it.n.info,
      what & " branch in a `case` is not supported; use `else:` with a nested `if`"
    skip it.n

  dest.addParRi(it.n.endInfo)
  it.n = caseStart; skip it.n
  if typeKind(it.typ) == AutoT:
    producesVoid c, dest, info, it.typ

proc semCase(c: var SemContext; dest: var TokenBuf; it: var Item) =
  # dummy value, not used for case statements, only for object types:
  var state = SemObjectState(isExported: false, isAnum: false)
  semCaseImpl(c, dest, it, NormalCase, state)

proc semForLoopVar(c: var SemContext; dest: var TokenBuf; it: var Item; loopvarType: TypeCursor; loopvarTypeMod = NoType) =
  if stmtKind(it.n) == LetS:
    let declStart = dest.len
    var delayed = default(DelayedSym)
    takeInto dest, it.n:
      delayed = handleSymDef(c, dest, it.n, LetY)
      wantDot c, dest, it.n, "a `for` loop variable cannot be exported"
      if delayed.status == OkExistingFresh and hasPragma(it.n, InjectP):
        delayed.status = OkNew # a template's `{.inject.}` loop variable
      c.addSym dest, delayed
      # The loop variable may carry pragmas (e.g. `{.inject.}` from a template, as
      # `mapIt`/`toSeq` use); copy the slot through rather than requiring it empty.
      takeTree dest, it.n # pragmas
      if loopvarTypeMod != NoType and loopvarType.typeKind notin TypeModifiers:
        dest.buildTree loopvarTypeMod, it.n.info:
          copyTree dest, loopvarType
      else:
        copyTree dest, loopvarType
      skip it.n # skip over the type which might have been set already as we tend to re-sem stuff
      wantDot c, dest, it.n, "a `for` loop variable cannot have a value"
    publish c, dest, delayed.s.name, declStart
  else:
    buildErr c, dest, it.n.info, "illformed AST: `let` inside `unpackflat` expected"
    skip it.n

proc isIterator(c: var SemContext; dest: var TokenBuf; s: SymId): bool =
  let sym = fetchSym(c, s)
  let res = declToCursor(c, dest, sym)
  if res.status != LacksNothing: return false
  if res.decl.symKind == IteratorY:
    return true
  # First-class iter value: a local/param of `itertype`.
  if res.decl.symKind in {LetY, VarY, CursorY, ParamY, StaticParamY, ConstY, GletY, TletY, GvarY, TvarY}:
    let local = asLocal(res.decl)
    result = local.typ.typeKind == ItertypeT
  else:
    result = false

proc semLoopVarsNoTuple(c: var SemContext; dest: var TokenBuf; it: var Item; typ: TypeCursor) =
  ## The loop variables unpack, and `typ` is not a tuple. `untyped` is checked
  ## at expansion and `auto` is an iterator call that already failed.
  if typ.typeKind notin {UntypedT, AutoT}:
    buildErr c, dest, it.n.info, "tuple types expected, but got: " & typeToString(typ.skipModifier)
  let varType = if typ.typeKind == UntypedT: typ else: c.types.autoType
  while it.n.hasMore:
    if it.n.substructureKind == UnpacktupU:
      takeInto dest, it.n:
        semLoopVarsNoTuple c, dest, it, varType
    else:
      semForLoopVar c, dest, it, varType

proc semForLoopTupleVar(c: var SemContext; dest: var TokenBuf; it: var Item; tup: TypeCursor; loopvarTypeMod = NoType) =
  let info = it.n.info # the unpack's closing parenthesis has no line info
  var tup = tup
  var loopvarTypeMod = loopvarTypeMod
  if tup.typeKind in TypeModifiers:
    loopvarTypeMod = tup.typeKind
    inc tup
  tup = sub(tup)
  while it.n.hasMore and tup.hasMore:
    let field = getTupleFieldType(tup)
    if it.n.substructureKind == UnpacktupU:
      takeInto dest, it.n:
        if field.skipModifier.typeKind == TupleT:
          semForLoopTupleVar c, dest, it, field, loopvarTypeMod
        else:
          semLoopVarsNoTuple c, dest, it, field
    else:
      semForLoopVar c, dest, it, field, loopvarTypeMod
    skip tup
  if not it.n.hasMore:
    if not tup.hasMore:
      discard "all fine"
    else:
      buildErr c, dest, info, "too few for loop variables"
  else:
    buildErr c, dest, it.n.info, "too many for loop variables"
    # drain the rest; the caller entered the unpack scope and its
    # `takeInto` epilogue consumes the close
    while it.n.hasMore: skip it.n

include semfields

proc returnsIterType(c: var SemContext; dest: var TokenBuf; callee: Cursor): bool =
  ## A `for`-head callee that is not a plain symbol but a resolved call:
  ## `for x in take(it, 2)():`, `for x in relay()():` — the chained form of
  ## composing iterator factories. Sem has no type navigator, but it does not
  ## need one here: the inner call's routine declares the `itertype` it hands
  ## back.
  if callee.exprKind notin CallKinds: return false
  let fn = childCursor(callee)
  if not fn.isSymbol: return false
  let sym = fetchSym(c, fn.symId)
  let res = declToCursor(c, dest, sym)
  if res.status != LacksNothing or not res.decl.symKind.isRoutine: return false
  result = asRoutine(res.decl).retType.typeKind == ItertypeT

proc isIteratorCall(c: var SemContext; dest: var TokenBuf; beforeCall: int): bool {.inline.} =
  result = dest.len > beforeCall+1
  if result:
    let callKind =
      if dest[beforeCall].kind == TagLit and rawTagIsNimonyExpr(tagEnum(dest[beforeCall])):
        cast[NimonyExpr](tagEnum(dest[beforeCall]))
      else:
        NoExpr
    if callKind in CallKinds:
      # head+1 may be a line-info suffix; go through the child cursor
      let callee = childCursor(readonlyCursorAt(dest, beforeCall))
      result =
        if callee.isSymbol: c.isIterator(dest, callee.symId)
        else: returnsIterType(c, dest, callee)
    else:
      result = false

proc isRecursiveInlineIterCall(c: var SemContext; dest: var TokenBuf; beforeCall: int): bool =
  ## An inline iterator is expanded into its caller, so one that loops over
  ## itself would be expanded forever.
  result = false
  let callee = childCursor(readonlyCursorAt(dest, beforeCall))
  if callee.isSymbol:
    var r = c.routine
    while r != nil:
      if r.kind == IteratorY and r.sym == callee.symId:
        return ClosureP notin r.pragmas and PassiveP notin r.pragmas
      r = r.parent

proc isIdentCall(c: var SemContext; dest: var TokenBuf; beforeCall: int): bool {.inline.} =
  # A call whose fn is unresolved at sem time and needs re-resolution at
  # instantiation: either a bare Ident, or — when the original sem matched
  # a concept-bound op — the preserved symbol-choice (`addFn` writes the
  # OchoiceX of def-site overloads in that case so the inst site can pick a
  # concrete match). Both forms must be treated as macro-like / deferred,
  # otherwise `semFor`'s implicit-iterator path will report "no implicit
  # iterator found" for any concept-bound iterator.
  result = dest.len > beforeCall+1
  if result:
    let callKind =
      if dest[beforeCall].kind == TagLit and rawTagIsNimonyExpr(tagEnum(dest[beforeCall])):
        cast[NimonyExpr](tagEnum(dest[beforeCall]))
      else:
        NoExpr
    if callKind notin CallKinds:
      return false
    # head+1 may be a line-info suffix; go through the child cursor
    let fnCur = childCursor(readonlyCursorAt(dest, beforeCall))
    if not fnCur.hasMore:
      result = false
    elif fnCur.kind == Ident:
      result = true
    elif fnCur.isTagLit:
      result = fnCur.exprKind in {OchoiceX, CchoiceX}
    else:
      result = false

proc tryForLoopPlugin(c: var SemContext; dest: var TokenBuf; it: var Item;
                      forHeadPos, beforeCall: int; info: NifLineInfo;
                      loopVarType: TypeCursor; forStart: Cursor): bool =
  ## When a `for` loop's iterator resolves to a routine with a `.plugin`
  ## pragma, invoke the plugin with the for-loop context instead of doing
  ## normal iterator resolution. The plugin receives:
  ##   (stmts <iter-name> <call-args...> <loop-vars> <loop-body>)
  ## and its output replaces the entire for loop, then gets re-semanticked.
  ##
  ## The loop var(s) and body are fully sem-checked first — the loop var is
  ## typed against the iterator's element type (`loopVarType`), which is
  ## known from the plugin iterator's declared yield type — so the plugin
  ## receives a *typed* body, consistent with Nimony's typed templates and
  ## macros. This lets plugins do type- and effect-aware transformations.
  result = false
  if dest.len <= beforeCall + 1 or
     dest[beforeCall].exprKind notin CallKinds: return
  # not `dest[beforeCall + 1]`: the call head may carry a line-info suffix
  let fn = childCursor(readonlyCursorAt(dest, beforeCall))
  if not fn.isSymbol: return
  let res = declToCursor(c, dest, fetchSym(c, fn.symId))
  if res.status != LacksNothing or not isRoutine(res.decl.symKind): return
  let routine = asRoutine(res.decl, SkipExclBody)
  let pp = extractPragma(routine.pragmas, PluginP)
  if cursorIsNil(pp) or pp.kind != StrLit: return
  result = true

  # Extract the sem'd call from dest so we can pass the call args to the plugin
  var callBuf = createTokenBuf(dest.len - beforeCall)
  # balanced span: raw copy keeps its seals
  for tok in beforeCall ..< dest.len: callBuf.add dest[tok]
  # drop the sem'd call plus the `(for` head (whose width can exceed one
  # token: line-info suffixes)
  dest.shrink forHeadPos

  # Type the loop variable(s) against the iterator's element type and
  # sem-check the loop body into a temporary buffer, so the plugin gets a
  # fully typed `(loop-vars) (body)` pair. This mirrors the normal iterator
  # path's var/body handling (see `semFor`).
  var vb = createTokenBuf(30)
  withNewScope c:
    case substructureKind(it.n)
    of UnpackflatU:
      takeInto vb, it.n:
        var n2 = it.n
        skip n2
        let hasMultiVars = n2.hasMore
        if hasMultiVars:
          if loopVarType.skipModifier.typeKind == TupleT:
            semForLoopTupleVar c, vb, it, loopVarType
          else:
            while it.n.hasMore:
              let autoType = c.types.autoType
              semForLoopVar c, vb, it, autoType
        else:
          semForLoopVar c, vb, it, loopVarType
    of UnpacktupU:
      takeInto vb, it.n:
        if loopVarType.skipModifier.typeKind == TupleT:
          semForLoopTupleVar c, vb, it, loopVarType
        else:
          buildErr c, vb, it.n.info, "tuple types expected, but got: " & typeToString(loopVarType)
    of NoSub, NilU, NotnilU, UncheckedU, KvU, VvU, RangeU, RangesU, ParamU, StaticParamU, TypevarU,
       StaticTypevarU, EfldU, FldU, GfldU, WhenU, ElifU, ElseU, TypevarsU, CaseU, OfU,
       StmtsU, ParamsU, PragmasU, EitherU, JoinU, CallargsU, ForcallU, ExceptU, FinU,
       DeferexpansionU, NeedtypesU:
      buildErr c, vb, it.n.info, "illformed AST: `unpackflat` or `unpacktup` inside `for` expected"
      skip it.n
    inc c.routine.inLoop
    c.routine.breakTargets.add SymId(0)
    semLoopBody c, vb, it.n
    discard c.routine.breakTargets.pop()
    dec c.routine.inLoop
  it.n = forStart; skip it.n # skip the for's closing ')'

  # Build plugin input:
  # (forcall <iter-name> (callargs <arg1> ...) (unpackflat ...) <body>)
  var b = createTokenBuf(30)
  b.addParLe ForcallU, info
  b.addIdent(symToIdent(routine.name.symId), info)
  # (callargs ...)
  b.addParLe CallargsU, info
  var callC = beginRead(callBuf)
  callC.into:
    skip callC # fn symbol or sym-choice
    while callC.hasMore:
      b.takeTree callC
  b.addParRi()
  # loop vars and body
  var vbC = beginRead(vb)
  b.takeTree vbC # loop vars (typed, unpackflat/unpacktup)
  b.takeTree vbC # loop body (typed)
  b.addParRi()

  # Run plugin, then re-sem the output into dest
  var pluginOutput = createTokenBuf(30)
  runPlugin(c, pluginOutput, pp.info, pool.strings[pp.strId], b)
  var expandedItem = Item(n: cursorAt(pluginOutput, 0), typ: c.types.autoType)
  semExpr c, dest, expandedItem
  producesNoReturn c, dest, info, it.typ

proc semTypeofLoopBody(c: var SemContext; dest: var TokenBuf; n: var Cursor; bodyType: var TypeCursor) =
  ## The body of a `for` loop inside a `typeof` operand: a branch that may end
  ## in an expression, whose type becomes the loop's type (`bodyType`).
  var body = Item(n: n, typ: c.types.autoType)
  semStmtBranch c, dest, body, false
  n = body.n
  bodyType = body.typ

proc semFor(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let info = it.n.info
  var bodyType = c.types.autoType
  let orig = it.n
  let forHeadPos = dest.len
  dest.addParLe(it.n.cursorTagId, it.n.info)
  let forStart = it.n
  it.n = sub(it.n)
  var iterCall = Item(n: it.n, typ: c.types.autoType)
  let callInfo = iterCall.n.info
  let beforeCall = dest.len
  semExpr c, dest, iterCall, {PreferIterators, KeepMagics}
  it.n = iterCall.n
  if tryForLoopPlugin(c, dest, it, forHeadPos, beforeCall, info, iterCall.typ, forStart):
    return
  var isMacroLike = false
  if hasErrorSince(dest, beforeCall):
    # Not just `dest[beforeCall]`: the error can sit below the head. An
    # undeclared callee leaves a reconstructed `(call (err ...) args)` behind,
    # and handing that to the implicit-iterator fallback below buries the
    # precise "undeclared identifier: 'x'" under the generic "cannot call
    # expression of type auto" (nim-lang/nimony#2553).
    discard "already produced an error"
  elif isIteratorCall(c, dest, beforeCall):
    if isRecursiveInlineIterCall(c, dest, beforeCall):
      dest.shrink beforeCall
      buildErr c, dest, callInfo, "recursion is not supported in inline iterators"
  elif dest[beforeCall].kind == TagLit and
      (dest[beforeCall].tagId == TagId(FieldsTagId) or
       dest[beforeCall].tagId == TagId(FieldpairsTagId) or
       dest[beforeCall].tagId == TagId(InternalFieldPairsTagId)):
    var callBuf = createTokenBuf(dest.len - beforeCall)
    # balanced span: raw copy keeps its seals
    for tok in beforeCall ..< dest.len: callBuf.add dest[tok]
    # drop the sem'd call plus the `(for` head (width can exceed one token)
    dest.shrink forHeadPos
    var call = beginRead(callBuf)
    semForFields c, dest, it, call, orig, forStart
    return
  elif iterCall.typ.typeKind == UntypedT or
      # for iterators from concepts in generic context:
      isIdentCall(c, dest, beforeCall):
    isMacroLike = true
  else:
    var vars = 0
    var varsCursor = it.n
    if varsCursor.substructureKind == UnpackflatU:
      varsCursor.into:
        while varsCursor.hasMore:
          inc vars
          skip varsCursor
    else:
      vars = 1
    var name = ""
    case vars
    of 1:
      name = "items"
    of 2:
      name = "pairs"
    else:
      dest.shrink beforeCall
      buildErr c, dest, callInfo, "iterator expected"
    if name != "":
      # try implicit iterator call
      var callBuf = createTokenBuf(32)
      callBuf.addParLe(CallX, callInfo)
      discard buildSymChoice(c, callBuf, pool.strings.getOrIncl(name), info, FindAll)
      # balanced span: raw copy keeps its seals and leaves the pending
      # CallX as the only open tag for the close below
      for tok in beforeCall ..< dest.len: callBuf.add dest[tok]
      callBuf.addParRi()
      let argType = iterCall.typ
      iterCall = Item(n: beginRead(callBuf), typ: c.types.autoType)
      shrink dest, beforeCall
      semCall c, dest, iterCall, {PreferIterators}
      if isIteratorCall(c, dest, beforeCall):
        if isRecursiveInlineIterCall(c, dest, beforeCall):
          dest.shrink beforeCall
          buildErr c, dest, callInfo, "recursion is not supported in inline iterators"
      elif iterCall.typ.typeKind == UntypedT or
          # for iterators from concepts in generic context:
          isIdentCall(c, dest, beforeCall):
        isMacroLike = true
      else:
        if dest[beforeCall].kind == TagLit and dest[beforeCall].tagId == nifpools.ErrT:
          # original nim gives `items` overload errors so preserve them
          discard
        else:
          dest.shrink beforeCall
          buildErr c, dest, callInfo, "no implicit `" & name & "` iterator found for type " & typeToString(argType)
  withNewScope c:
    case substructureKind(it.n)
    of UnpackflatU:
      takeInto dest, it.n:
        var n2 = it.n
        skip n2
        let hasMultiVars = n2.hasMore
        if hasMultiVars:
          if iterCall.typ.skipModifier.typeKind == TupleT:
            semForLoopTupleVar c, dest, it, iterCall.typ
          else:
            semLoopVarsNoTuple c, dest, it, iterCall.typ
        else:
          semForLoopVar c, dest, it, iterCall.typ
    of UnpacktupU:
      takeInto dest, it.n:
        if iterCall.typ.skipModifier.typeKind == TupleT:
          semForLoopTupleVar c, dest, it, iterCall.typ
        else:
          semLoopVarsNoTuple c, dest, it, iterCall.typ
    of NoSub, NilU, NotnilU, UncheckedU, KvU, VvU, RangeU, RangesU, ParamU, StaticParamU, TypevarU,
       StaticTypevarU, EfldU, FldU, GfldU, WhenU, ElifU, ElseU, TypevarsU, CaseU, OfU,
       StmtsU, ParamsU, PragmasU, EitherU, JoinU, CallargsU, ForcallU, ExceptU, FinU,
       DeferexpansionU, NeedtypesU:
      buildErr c, dest, it.n.info, "illformed AST: `unpackflat` or `unpacktup` inside `for` expected"
      skip it.n

    if isMacroLike and false:
      takeTree dest, it.n # don't touch the body
    else:
      inc c.routine.inLoop
      c.routine.breakTargets.add SymId(0)
      if c.routine.inTypeof > 0:
        semTypeofLoopBody c, dest, it.n, bodyType
      else:
        semLoopBody c, dest, it.n
      discard c.routine.breakTargets.pop()
      dec c.routine.inLoop

  dest.addParRi(it.n.endInfo)
  it.n = forStart; skip it.n
  if bodyType.typeKind in {VoidT, AutoT}:
    producesNoReturn c, dest, info, it.typ
  else:
    it.typ = bodyType

proc semReturn(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let info = it.n.info
  if c.routine.kind == NoSym:
    # no routine: there is no `result` and no return type to check against
    buildErr c, dest, info, "`return` only allowed within a routine"
    skip it.n
  else:
    takeInto dest, it.n:
      if it.n.isDotToken:
        # Templates have no `result` symbol — the `return` is text-substituted
        # into the caller, so the meaning depends on the caller's signature.
        # Preserve the dot and let template expansion resolve it. An iterator's
        # return type is what it yields: it has no `result` to return either.
        if c.routine.kind notin {TemplateY, IteratorY} and c.routine.returnType.typeKind != VoidT:
          dest.addSymUse c.routine.resId, info
          inc it.n # skips the dot
        else:
          takeTree dest, it.n
      else:
        var a = Item(n: it.n, typ: c.routine.returnType)
        # `return` within a template refers to the caller, so
        # we allow any type here:
        if c.routine.kind == TemplateY:
          a.typ = c.types.autoType
        semExpr c, dest, a
        it.n = a.n
  producesNoReturn c, dest, info, it.typ

proc semRaise(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let info = it.n.info
  # A template's body is checked where it is declared, but whether it may
  # raise is a property of where it is expanded: the expansion is checked again
  # in that routine. An error written into the stored body here would be copied
  # into every expansion as an extra child of the `raise`.
  # An error replaces the whole `(raise X)` node (`combineErr`): written as an
  # extra child, it would break the arity of a stored generic body.
  let inTemplate = c.routine.kind == TemplateY
  let start = dest.len
  var err = ""
  if c.routine.kind == NoSym:
    err = "`raise` only allowed within a routine"
  elif not inTemplate and not c.routine.pragmas.contains(RaisesP) and
      CanRaiseFeature notin c.features:
    err = "`raise` only allowed within a routine with `raises` pragma"
  takeInto dest, it.n:
    if it.n.isDotToken:
      if c.routine.inExcept == 0 and not inTemplate and err.len == 0:
        err = "bare `raise` is only allowed inside an `except` block"
      takeTree dest, it.n
    else:
      var a = Item(n: it.n, typ: c.types.autoType)
      semExpr c, dest, a
      # Type check: raised type must be a subtype of the .raises pragma type
      if not cursorIsNil(c.routine.raisesType) and typeKind(c.routine.raisesType) != AutoT:
        # Allow exact match or subtype (inheritance).
        # If both are `ref T` heap-exception types, peel the ref so the
        # inheritance check below can compare the underlying object types.
        # The local names below are chosen to avoid collisions with the
        # `expectedType` parameter on `SemExpressionExecutor` (semdata.nim) —
        # `makeLocalSym` only guarantees per-module uniqueness, so naming
        # this `expectedType` would share its `pool.syms` ID with that
        # parameter and the borrow check would resolve to the wrong decl.
        var raisedRefT = skipModifierAndOwned(a.typ)
        var raisesRefT = skipModifier(c.routine.raisesType)
        if raisedRefT.typeKind == RefT and raisesRefT.typeKind == RefT:
          inc raisedRefT
          inc raisesRefT
        var compatible = sameTrees(raisedRefT, raisesRefT)
        # Check if raisedRefT is a subtype of raisesRefT (inheritance)
        if not compatible and raisedRefT.isSymbol and raisesRefT.isSymbol:
          # Use sigmatch's inheritance checking instead of manual chain walking
          var m = createMatch(addr c)
          matchObjectInheritance(m, raisesRefT, raisedRefT, raisesRefT.symId, raisedRefT.symId, NoType)
          compatible = not m.err
        if not compatible and err.len == 0:
          err = "type mismatch: got: " & typeToString(a.typ) &
            " but wanted: " & typeToString(c.routine.raisesType)
      elif not inTemplate and raisesFamily(a.typ) == RefLacksRtti and err.len == 0:
        # A `canraise` routine: no `.raises` type was checked for it.
        err = "`raise` takes a `ref` object type with RTTI, not `" &
          typeToString(a.typ) & "`; inherit its object from `Exception`"
      it.n = a.n
  if err.len > 0:
    combineErr c, dest, start, info, err
  producesNoReturn c, dest, info, it.typ

proc semYield(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let info = it.n.info
  let passive = c.routine.pragmas.contains(PassiveP)
  let start = dest.len
  takeInto dest, it.n:
    if it.n.isDotToken:
      takeTree dest, it.n
    else:
      let expectedType =
        if c.routine.kind == IteratorY and not passive: c.routine.returnType
        else: c.types.autoType
      var a = Item(n: it.n, typ: expectedType)
      semExpr c, dest, a
      it.n = a.n
  # A template's `yield` belongs to the iterator it is expanded into: the
  # expansion is checked again there, as for `raise`. The error replaces the
  # node: an extra child would break `yield`'s arity in a stored body.
  if c.routine.kind notin {IteratorY, TemplateY} and not passive:
    combineErr c, dest, start, info, "`yield` only allowed within an `iterator`"
  producesVoid c, dest, info, it.typ

proc semTypedBinaryArithmetic(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let beforeExpr = dest.len
  var typ = default(TypeCursor)
  takeInto dest, it.n:
    let typeStart = dest.len
    semLocalTypeImpl c, dest, it.n, InLocalDecl
    typ = typeToCursor(c, dest, typeStart)
    semExpr c, dest, it
    semExpr c, dest, it
  commonType c, dest, it, beforeExpr, typ

proc semShift(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let beforeExpr = dest.len
  var typ = default(TypeCursor)
  takeInto dest, it.n:
    let typeStart = dest.len
    semLocalTypeImpl c, dest, it.n, InLocalDecl
    typ = typeToCursor(c, dest, typeStart)
    semExpr c, dest, it
    var shift = Item(n: it.n, typ: c.types.autoType)
    let shiftInfo = shift.n.info
    let beforeShift = dest.len
    semExpr c, dest, shift
    it.n = shift.n
    if dest[beforeShift].exprKind != ErrX and
        skipRangeBase(shift.typ).typeKind notin {IntT, UIntT}:
      c.buildErr dest, shiftInfo, "expected integer for shift operand"
  commonType c, dest, it, beforeExpr, typ

proc semCmp(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let beforeExpr = dest.len
  takeInto dest, it.n:
    let typeStart = dest.len
    semLocalTypeImpl c, dest, it.n, InLocalDecl
    let typ = typeToCursor(c, dest, typeStart)
    var operand = Item(n: it.n, typ: typ)
    semExpr c, dest, operand
    semExpr c, dest, operand
    it.n = operand.n
  let boolType = c.types.boolType
  commonType c, dest, it, beforeExpr, boolType

proc literal(c: var SemContext; dest: var TokenBuf; it: var Item; literalType: TypeCursor) =
  let beforeExpr = dest.len
  takeTree dest, it.n
  let expected = it.typ
  it.typ = literalType
  commonType c, dest, it, beforeExpr, expected

proc literalB(c: var SemContext; dest: var TokenBuf; it: var Item; literalType: TypeCursor) =
  let beforeExpr = dest.len
  var literalType = literalType
  takeInto dest, it.n:
    if it.n.hasMore:
      let typeStart = dest.len
      semLocalTypeImpl c, dest, it.n, InLocalDecl
      literalType = typeToCursor(c, dest, typeStart)
      if it.n.hasMore and it.n.exprKind == NilX:
        skip it.n
  let expected = it.typ
  it.typ = literalType
  commonType c, dest, it, beforeExpr, expected

proc semNil(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let beforeExpr = dest.len
  let nilType = c.types.nilType
  literalB c, dest, it, nilType
  # A `nil` that `commonType` resolved against a pointer-like type is emitted
  # as `(nil T)`: later passes compute the type of an `if` or `case`
  # expression from its branches and must not see `nilt` there (#2605).
  let t = typeForNil(it.typ)
  if not cursorIsNil(t) and beforeExpr < dest.len:
    var lit = cursorAt(dest, beforeExpr)
    if lit.exprKind == NilX and not lit.childCursor.hasMore:
      var typed = createTokenBuf(8)
      typed.addParLe(NilX, lit.info)
      typed.addSubtree t
      typed.addParRi()
      endRead lit
      dest.replace cursorAt(typed, 0), beforeExpr
    else:
      endRead lit

proc semTypedUnaryArithmetic(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let beforeExpr = dest.len
  var typ = default(TypeCursor)
  takeInto dest, it.n:
    let typeStart = dest.len
    semLocalTypeImpl c, dest, it.n, InLocalDecl
    typ = typeToCursor(c, dest, typeStart)
    semExpr c, dest, it
  commonType c, dest, it, beforeExpr, typ

proc escapingDelayParam(c: var SemContext; dest: var TokenBuf; fn: Cursor): Local =
  ## `delay(f(...))` builds a continuation this chain does not run. It is handed
  ## to a scheduler, may resume on another thread, and in the spawn shape
  ## (`submit(delay(f(x)), h)`) outlives the frame that built it outright. A
  ## `var`/`out`/`lent` parameter is an alias of a location the caller owns, and
  ## the coroutine frame stores it as a bare pointer — so it dangles as soon as
  ## the caller moves on, with nothing at the use site to say so.
  ##
  ## Answers the first such parameter of `f`, or a `Local` whose `name` is nil.
  result = default(Local)
  if not fn.isSymbol: return
  let res = declToCursor(c, dest, fetchSym(c, fn.symId))
  if res.status != LacksNothing or not isRoutine(res.decl.symKind): return
  var params = asRoutine(res.decl, SkipExclBody).params
  if params.substructureKind != ParamsU: return
  params = sub(params) # bounded probe: sealed decl bufs elide the ParRi, so a
                       # raw `inc` would read past an empty (params)
  while params.hasMore:
    let p = asLocal(params)
    if p.typ.typeKind in {MutT, OutT, LentT}:
      return p
    skip params

proc undelayableResult(c: var SemContext; dest: var TokenBuf; fn: Cursor): string =
  ## What `f` hands back that a delayed call has nowhere to put: the
  ## continuation runs later, often on a worker, after the expression that
  ## built it is gone. A result or an error must be handled inside the task.
  ## Answers "" when there is none.
  result = ""
  if not fn.isSymbol: return
  let res = declToCursor(c, dest, fetchSym(c, fn.symId))
  if res.status != LacksNothing or not isRoutine(res.decl.symKind): return
  let r = asRoutine(res.decl, SkipExclBody)
  if not isVoidType(r.retType):
    result = "returns `" & typeToString(r.retType) & "`, but nothing can receive the value"
  elif hasPragma(r.pragmas, RaisesP):
    result = "is `.raises`, but nothing can receive the error"

proc isPassiveCallee(c: var SemContext; fn: Cursor): bool =
  ## `delay` builds the coroutine frame of `fn`, and only a `.passive` callee
  ## has one: its type says so, for a routine and a proc variable alike.
  if not fn.isSymbol: return true
  var buf = createTokenBuf(16)
  var callee = Item(n: fn, typ: c.types.autoType)
  semExpr c, buf, callee
  result = procHasPragma(callee.typ, PassiveP)

proc delayNonPassiveErr(c: var SemContext; dest: var TokenBuf; info: NifLineInfo; fn: Cursor) =
  buildErr c, dest, info,
    "`delay` requires a `.passive` routine, but `" & asNimCode(fn.symId) & "` is not `.passive`"

proc delayResultErr(c: var SemContext; dest: var TokenBuf; info: NifLineInfo;
                    fn: Cursor; what: string) =
  buildErr c, dest, info,
    "`delay` hands `" & asNimCode(fn.symId) & "` to a scheduler, which runs it after this expression is gone; `" &
      asNimCode(fn.symId) & "` " & what & " there. Handle it inside the task instead"

proc delayEscapeErr(c: var SemContext; dest: var TokenBuf; info: NifLineInfo;
                    fn: Cursor; p: Local) =
  buildErr c, dest, info,
    "`delay` hands `" & asNimCode(fn.symId) & "` to a scheduler, so its continuation can outlive this frame; parameter `" &
      asNimCode(p.name.symId) & ": " & typeToString(p.typ) &
      "` would alias a location that is already gone. Take it as `sink` instead"

proc semDelay(c: var SemContext; dest: var TokenBuf; it: var Item) =
  # delay() no-arg -> (delay0)
  # delay(call fn args) -> (delay fn args)  [flatten by stripping the call wrapper]
  # The type is always `Continuation`; typenav returns it for both DelayX and Delay0X.
  let beforeExpr = dest.len
  let expected = it.typ
  let info = it.n.info
  let delayStart = it.n
  it.n = sub(it.n)  # skip (delay tag (always DelayX from addFn)
  if not it.n.hasMore:
    # delay() no-arg form: produces (delay0)
    dest.addParLe(Delay0X, info)
    dest.addParRi()
    it.n = delayStart; skip it.n
  elif it.n.exprKind in CallKinds and (var probe = it.n; skip probe; not probe.hasMore):
    # delay(call): the call is delay's sole child, the shape before flattening.
    let fn = childCursor(it.n)
    let escaping = escapingDelayParam(c, dest, fn)
    let unreceived = undelayableResult(c, dest, fn)
    if not isPassiveCallee(c, fn):
      delayNonPassiveErr c, dest, info, fn
      it.n = delayStart; skip it.n
    elif not cursorIsNil(escaping.name):
      delayEscapeErr c, dest, info, fn, escaping
      it.n = delayStart; skip it.n
    elif unreceived.len > 0:
      delayResultErr c, dest, info, fn, unreceived
      it.n = delayStart; skip it.n
    else:
      dest.addParLe(DelayX, info)
      it.n.into:                       # descend past inner call's tag
        while it.n.hasMore:
          takeTree dest, it.n          # copy fn and args verbatim (already semchecked)
      dest.addParRi()
      it.n = delayStart; skip it.n     # skip outer delay's )
  elif it.n.hasMore:
    # (delay fn args), the flattened shape: a generic body re-semmed on
    # instantiation. Re-sem it as a call so a generic callee is instantiated,
    # then flatten again; copied verbatim the callee stays uninstantiated and
    # hexer emits no coro frame for it.
    var callBuf = createTokenBuf(16)
    callBuf.addParLe(CallX, info)
    while it.n.hasMore:
      takeTree callBuf, it.n           # fn + args → (call fn args)
    callBuf.addParRi()
    it.n = delayStart; skip it.n       # skip delay's )
    var call = Item(n: cursorAt(callBuf, 0), typ: c.types.autoType)
    var callDest = createTokenBuf(16)
    semExpr c, callDest, call          # instantiates a generic callee
    var semmed = cursorAt(callDest, 0)
    let fn = childCursor(semmed)
    let escaping = escapingDelayParam(c, dest, fn)
    let unreceived = undelayableResult(c, dest, fn)
    if not isPassiveCallee(c, fn):
      delayNonPassiveErr c, dest, info, fn
    elif not cursorIsNil(escaping.name):
      delayEscapeErr c, dest, info, fn, escaping
    elif unreceived.len > 0:
      delayResultErr c, dest, info, fn, unreceived
    else:
      dest.addParLe(DelayX, info)
      semmed.into:                     # strip the (call …) wrapper
        while semmed.hasMore:
          takeTree dest, semmed
      dest.addParRi()
  else:
    buildErr c, dest, it.n.info, "`delay` takes a call expression or no argument"
    skip it.n
    it.n = delayStart; skip it.n
  it.typ = c.types.continuationType
  commonType c, dest, it, beforeExpr, expected

proc semSuspend(c: var SemContext; dest: var TokenBuf; it: var Item) =
  # suspend() -> (suspend)
  # Creates a suspension point and returns Continuation(nil, env)
  let beforeExpr = dest.len
  let expected = it.typ
  let info = it.n.info
  let suspendStart = it.n
  it.n = sub(it.n)  # skip (suspend tag (always SuspendX from addFn)
  if not it.n.hasMore:
    dest.addParLe(SuspendX, info)
    dest.addParRi()
    it.n = suspendStart; skip it.n
  else:
    buildErr c, dest, it.n.info, "`suspend` takes no argument"
    skip it.n
    it.n = suspendStart; skip it.n
  # `suspend` is declared void. The first pass never comes through here
  # (SuspendX is not in MagicCallNeedsSemcheck); instantiation re-sem does, and
  # a Continuation-typed result would fail the discard check.
  it.typ = c.types.voidType
  commonType c, dest, it, beforeExpr, expected

proc keepUntypedConstr(c: var SemContext; dest: var TokenBuf; it: var Item;
                       exprStart: int; kind: ExprKind) =
  ## An element typed by a template parameter (`untyped`, `typed`) has its type
  ## only at expansion: the constructor stays untyped and is checked there.
  let expected = it.typ
  dest.retagAt(exprStart, kind)
  it.typ = c.types.untypedType
  commonType c, dest, it, exprStart, expected

proc isMetaSlot(t: TypeCursor): bool =
  ## `untyped`, `typed`, or the `varargs` of one: the type of a template parameter.
  if t.typeKind == VarargsT:
    let elem = sub(t)
    result = elem.hasMore and elem.typeKind in {UntypedT, TypedT}
  else:
    result = t.typeKind in {UntypedT, TypedT}

type ArrayConstrContext = object
  firstKeyType: TypeCursor
  currentIndex: xint
  firstIdx: xint
  hasFirstIdx: bool

proc staysUntyped(arrCtx: ArrayConstrContext; elemType: TypeCursor): bool =
  ## A key or element typed by a template parameter: checked at expansion.
  isMetaSlot(arrCtx.firstKeyType) or isMetaSlot(elemType)

proc semArrayConstrElem(c: var SemContext, dest: var TokenBuf, elem: var Item, it: Item, arrCtx: var ArrayConstrContext) =
  if elem.n.substructureKind == KvU:
    let kvInfo = elem.n.info
    var indexType = c.types.autoType
    if it.typ.typeKind == ArrayT:
      var it2 = it.typ
      inc it2 # skip ArrayT
      skip it2 # skip element type
      indexType = it2
    elif arrCtx.firstKeyType.typeKind != AutoT:
      indexType = arrCtx.firstKeyType
    elem.n.into: # skip KvU
      var key = Item(n: elem.n, typ: indexType)
      var keyBuf = createTokenBuf(16)
      semExpr c, keyBuf, key
      if key.typ.typeKind notin {AutoT, UntypedT, TypedT} and c.inGenericDefinition == 0 and
          not isOrdinalType(skipModifier(key.typ), allowEnumWithHoles = true):
        c.buildErr(dest, cursorAt(keyBuf, 0).info, "expected ordinal value for array index, got: " & typeToString(key.typ))
      elif arrCtx.firstKeyType.typeKind == AutoT:
        arrCtx.firstKeyType = key.typ
      # with the expected type the evaluator can run a `block` key
      var keyExpr = cursorAt(keyBuf, 0)
      var valBuf = evalExpr(c, keyExpr, key.typ)
      var v = cursorAt(valBuf, 0)
      if v.exprKind == ConvX: # a value of a range type: `(conv T x)`
        inc v; skip v
      let val = evalOrdinal(c, v) # an enum value comes back as its field symbol
      if v.isTagLit and v.cursorTagId == nifpools.ErrT and c.inGenericDefinition == 0:
        dest.add valBuf # a key must be a constant (a generic definition's may fold per instance)
      if not isNaN(val):
        if not arrCtx.hasFirstIdx:
          arrCtx.firstIdx = val
          arrCtx.hasFirstIdx = true
        elif val - arrCtx.currentIndex != createXint(1'i64):
          c.buildErr(dest, cursorAt(keyBuf, 0).info, "invalid order in array constructor")
        arrCtx.currentIndex = val
      elem.n = key.n
      var elemBuf = createTokenBuf(16)
      semExpr c, elemBuf, elem
      if staysUntyped(arrCtx, elem.typ):
        dest.buildTree KvU, kvInfo: # the key survives to the expansion's check
          dest.add keyBuf
          dest.add elemBuf
      else:
        dest.add elemBuf
  else:
    if arrCtx.hasFirstIdx:
      inc arrCtx.currentIndex
    else:
      arrCtx.hasFirstIdx = true
    semExpr c, dest, elem

proc semBracket(c: var SemContext; dest: var TokenBuf, it: var Item; flags: set[SemFlag]) =
  let exprStart = dest.len
  let info = it.n.info

  var orig = it.n
  let bracketStart = it.n
  it.n = sub(it.n)
  dest.addParLe(AconstrX, info)
  if not it.n.hasMore:
    # empty array
    case it.typ.typeKind
    of AutoT:
      if AllowEmpty in flags:
        # keep it.typ as auto
        dest.addSubtree it.typ
      else:
        buildErr c, dest, info, "empty array needs a specified type"
      dest.addParRi(it.n.endInfo)
      it.n = bracketStart; skip it.n
    of ArrayT:
      dest.addSubtree it.typ
      dest.addParRi(it.n.endInfo)
      it.n = bracketStart; skip it.n
    of NoType, ErrT, AtT, AndT, OrT, NotT, ProcT, FuncT, IteratorT, ConverterT, MethodT, MacroT,
       TemplateT, ObjectT, EnumT, ProctypeT, IT, UT, FT, CT, BoolT, VoidT, PtrT, VarargsT,
       StaticT, TupleT, ClosureTupleT, OnumT, AnumT, RefT, MutT, OutT, LentT, SinkT, OwnedT, NiltT, ConceptT,
       DistinctT, ItertypeT, RangetypeT, UarrayT, SetT, SymkindT, TypekindT, TypedescT,
       UntypedT, TypedT, CstringT, PointerT, OrdinalT, PluginCallT:
      # unknown expected type, give empty literal auto type, then match it
      dest.addSubtree c.types.autoType
      dest.addParRi(it.n.endInfo)
      it.n = bracketStart; skip it.n
      let expected = it.typ
      it.typ = c.types.autoType
      commonType c, dest, it, exprStart, expected
    return

  let typeInsertPos = dest.len
  var elem = Item(n: it.n, typ: c.types.autoType)
  var freshElemType = true # whether the array element type is being inferred from the first element
  case it.typ.typeKind
  of ArrayT: # , SeqT, OpenArrayT
    var arr = it.typ
    inc arr
    elem.typ = arr
    freshElemType = false
  of AutoT: discard
  of NoType, ErrT, AtT, AndT, OrT, NotT, ProcT, FuncT, IteratorT, ConverterT, MethodT, MacroT,
     TemplateT, ObjectT, EnumT, ProctypeT, IT, UT, FT, CT, BoolT, VoidT, PtrT, VarargsT,
     StaticT, TupleT, ClosureTupleT, OnumT, AnumT, RefT, MutT, OutT, LentT, SinkT, OwnedT, NiltT, ConceptT,
     DistinctT, ItertypeT, RangetypeT, UarrayT, SetT, SymkindT, TypekindT, TypedescT,
     UntypedT, TypedT, CstringT, PointerT, OrdinalT, PluginCallT:
    discard

  var ctx = ArrayConstrContext(
    firstKeyType: c.types.autoType,
    currentIndex: createXint(0'i64),
    firstIdx: createXint(0'i64),
    hasFirstIdx: false
  )

  semArrayConstrElem(c, dest, elem, it, ctx)
  if freshElemType:
    # do not save modifier in array type unless it was annotated as such
    # also do not expect it from subsequent elements
    removeModifier(elem.typ)
    if elem.typ.typeKind in RoutineTypes - {ProctypeT, ItertypeT}:
      var buf = createTokenBuf(16) # a proc literal's declaration: its proc type
      elem.typ = semLocalType(c, buf, elem.typ)
  var count = 1
  while elem.n.hasMore:
    semArrayConstrElem(c, dest, elem, it, ctx)
    inc count
  it.n = elem.n
  let closeInfo = it.n.endInfo
  it.n = bracketStart; skip it.n
  if staysUntyped(ctx, elem.typ):
    dest.addParRi(closeInfo)
    keepUntypedConstr c, dest, it, exprStart, BracketX
    return
  # The aconstr stays open until its type is inserted: sealing a body past the
  # 19-bit inline jump splices a jump suffix into the head, which would move
  # `typeInsertPos` (#3493).
  let typeStart = dest.len
  dest.buildTree ArrayT, info:
    dest.addSubtree elem.typ
    dest.buildTree RangetypeT, info:
      var idxType = c.types.intType
      if ctx.firstKeyType.typeKind != AutoT:
        idxType = ctx.firstKeyType
        while idxType.typeKind == RangetypeT: inc idxType # over the key range's base type
      dest.addSubtree idxType
      var serr = false
      dest.addIntLit(asSigned(ctx.firstIdx, serr), info)
      dest.addIntLit(asSigned(ctx.firstIdx + createXint(count.int64 - 1), serr), info)
  let expected = it.typ
  it.typ = typeToCursor(c, dest, typeStart)

  case expected.typeKind
  of AutoT, ArrayT:
    discard
  of NoType, ErrT, AtT, AndT, OrT, NotT, ProcT, FuncT, IteratorT, ConverterT, MethodT, MacroT,
     TemplateT, ObjectT, EnumT, ProctypeT, IT, UT, FT, CT, BoolT, VoidT, PtrT, VarargsT,
     StaticT, TupleT, ClosureTupleT, OnumT, AnumT, RefT, MutT, OutT, LentT, SinkT, OwnedT, NiltT, ConceptT,
     DistinctT, ItertypeT, RangetypeT, UarrayT, SetT, SymkindT, TypekindT, TypedescT,
     UntypedT, TypedT, CstringT, PointerT, OrdinalT, PluginCallT:
    var convMatch = createMatch(addr c)
    let convArg = CallArg(n: orig, typ: it.typ)
    if tryConverterMatch(c, convMatch, expected, convArg):
      discard "matching converter found (e.g. `toOpenArray`)"
    else:
      buildErr c, dest, info, "invalid expected type for array constructor: " & typeToString(expected)

  dest.shrink typeStart
  dest.insert it.typ, typeInsertPos
  dest.addParRi(closeInfo)
  commonType c, dest, it, exprStart, expected

proc semCurly(c: var SemContext; dest: var TokenBuf, it: var Item; flags: set[SemFlag]) =
  let exprStart = dest.len
  let info = it.n.info
  let curlyStart = it.n
  it.n = sub(it.n)
  dest.addParLe(SetconstrX, info)
  if not it.n.hasMore:
    # empty set
    case it.typ.typeKind
    of AutoT:
      if AllowEmpty in flags:
        # keep it.typ as auto
        dest.addSubtree it.typ
      else:
        buildErr c, dest, info, "empty set needs a specified type"
      dest.addParRi(it.n.endInfo)
      it.n = curlyStart; skip it.n
    of SetT:
      dest.addSubtree it.typ
      dest.addParRi(it.n.endInfo)
      it.n = curlyStart; skip it.n
    of NoType, ErrT, AtT, AndT, OrT, NotT, ProcT, FuncT, IteratorT, ConverterT, MethodT, MacroT,
       TemplateT, ObjectT, EnumT, ProctypeT, IT, UT, FT, CT, BoolT, VoidT, PtrT, ArrayT, VarargsT,
       StaticT, TupleT, ClosureTupleT, OnumT, AnumT, RefT, MutT, OutT, LentT, SinkT, OwnedT, NiltT, ConceptT,
       DistinctT, ItertypeT, RangetypeT, UarrayT, SymkindT, TypekindT, TypedescT,
       UntypedT, TypedT, CstringT, PointerT, OrdinalT, PluginCallT:
      # unknown expected type, give empty literal auto type, then match it
      dest.addSubtree c.types.autoType
      dest.addParRi(it.n.endInfo)
      it.n = curlyStart; skip it.n
      let expected = it.typ
      it.typ = c.types.autoType
      commonType c, dest, it, exprStart, expected
    return

  let typeInsertPos = dest.len
  var elem = Item(n: it.n, typ: c.types.autoType)
  var freshElemType = true # whether the set element type is being inferred from the first element
  case it.typ.typeKind
  of SetT:
    var t = it.typ
    inc t
    elem.typ = t
    freshElemType = false
  of AutoT: discard
  of NoType, ErrT, AtT, AndT, OrT, NotT, ProcT, FuncT, IteratorT, ConverterT, MethodT, MacroT,
     TemplateT, ObjectT, EnumT, ProctypeT, IT, UT, FT, CT, BoolT, VoidT, PtrT, ArrayT, VarargsT,
     StaticT, TupleT, ClosureTupleT, OnumT, AnumT, RefT, MutT, OutT, LentT, SinkT, OwnedT, NiltT, ConceptT,
     DistinctT, ItertypeT, RangetypeT, UarrayT, SymkindT, TypekindT, TypedescT,
     UntypedT, TypedT, CstringT, PointerT, OrdinalT, PluginCallT:
    buildErr c, dest, info, "invalid expected type for set constructor: " & typeToString(it.typ)
  var elemStart = dest.len
  var elemInfo = elem.n.info
  while elem.n.hasMore:
    if isRangeExpr(elem.n):
      elem.n.into: # call
        skip elem.n # `..`
        dest.buildTree RangeU, elem.n.info:
          elemStart = dest.len
          elemInfo = elem.n.info
          semExpr c, dest, elem
          if freshElemType:
            # do not save modifier in set type unless it was annotated as such
            # also do not expect it from subsequent elements
            removeModifier(elem.typ)
            freshElemType = false
          semExpr c, dest, elem
    elif elem.n.substructureKind == RangeU:
      takeInto dest, elem.n:
        semExpr c, dest, elem
        if freshElemType:
          # do not save modifier in set type unless it was annotated as such
          # also do not expect it from subsequent elements
          removeModifier(elem.typ)
          freshElemType = false
        semExpr c, dest, elem
    else:
      semExpr c, dest, elem
      if freshElemType:
        # do not save modifier in set type unless it was annotated as such
        # also do not expect it from subsequent elements
        removeModifier(elem.typ)
        freshElemType = false
  let hasMeta = isMetaSlot(elem.typ)
  if hasMeta or containsGenericParams(elem.typ):
    discard
  elif not isOrdinalType(elem.typ, allowEnumWithHoles = true):
    c.buildErr dest, elemInfo, "set element type must be ordinal"
  #elif elem.typ.typeKind == IntT and dest[elemStart].kind == IntLit:
  #  set to range of 0..<DefaultSetElements
  else:
    let length = lengthOrd(c, elem.typ)
    if length.isNaN or length > MaxSetElements:
      c.buildErr dest, elemInfo, "type " & typeToString(elem.typ) & " is too large to be a set element type"
  it.n = elem.n
  let closeInfo = it.n.endInfo
  it.n = curlyStart; skip it.n
  if hasMeta:
    dest.addParRi(closeInfo)
    keepUntypedConstr c, dest, it, exprStart, CurlyX
    return
  # The setconstr stays open until its type is inserted (see `semBracket`).
  let typeStart = dest.len
  dest.buildTree SetT, info:
    dest.addSubtree elem.typ
  let expected = it.typ
  it.typ = typeToCursor(c, dest, typeStart)
  dest.shrink typeStart
  dest.insert it.typ, typeInsertPos
  dest.addParRi(closeInfo)
  commonType c, dest, it, exprStart, expected

proc semArrayConstr(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let start = dest.len
  let expected = it.typ
  let info = it.n.info
  takeInto dest, it.n:
    it.typ = semLocalType(c, dest, it.n)
    # XXX type length not enforced
    var elem = Item(n: it.n, typ: c.types.autoType)
    let t = skipModifier(it.typ)
    if t.typeKind == ArrayT:
      elem.typ = t
      inc elem.typ
    elif t.typeKind == UarrayT:
      # `(aconstr (uarray T) e1 …)` is the internal IR for a static array
      # literal of unspecified length (used by exprexec's ptr-to-nif rule
      # wrapped in `addr` to form the seq's `data` pointer). Element type
      # is the uarray's inner T; hexer's lengcgen hoists the literal to an
      # anonymous module-level static array and rewrites the surrounding
      # `addr` to point at it.
      elem.typ = t
      inc elem.typ # past uarray tag → element type
    else:
      c.buildErr dest, info, "expected array type for array constructor, got: " & typeToString(t)
    while elem.n.hasMore:
      semExpr c, dest, elem
    it.n = elem.n
  commonType c, dest, it, start, expected

proc semSetConstr(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let start = dest.len
  let expected = it.typ
  let info = it.n.info
  takeInto dest, it.n:
    it.typ = semLocalType(c, dest, it.n)
    var elem = Item(n: it.n, typ: c.types.autoType)
    let t = skipModifier(it.typ)
    if t.typeKind == SetT:
      elem.typ = t
      inc elem.typ
    else:
      c.buildErr dest, info, "expected set type for set constructor, got: " & typeToString(t)
    while elem.n.hasMore:
      if elem.n.substructureKind == RangeU:
        takeInto dest, elem.n:
          semExpr c, dest, elem
          semExpr c, dest, elem
      else:
        semExpr c, dest, elem
    it.n = elem.n
  commonType c, dest, it, start, expected

proc semSuf(c: var SemContext; dest: var TokenBuf, it: var Item) =
  let exprStart = dest.len
  dest.addParLe(it.n.cursorTagId, it.n.info)
  let sufStart = it.n
  it.n = sub(it.n)
  var num = Item(n: it.n, typ: c.types.autoType)
  semExpr c, dest, num
  it.n = num.n
  if it.n.kind != StrLit:
    dest.shrink exprStart
    c.buildErr dest, it.n.info, "string literal expected for suf"
    it.n = sufStart; skip it.n
    return
  let expected = it.typ
  case pool.strings[it.n.strId]
  of "i": it.typ = c.types.intType
  of "i8": it.typ = c.types.int8Type
  of "i16": it.typ = c.types.int16Type
  of "i32": it.typ = c.types.int32Type
  of "i64": it.typ = c.types.int64Type
  of "u": it.typ = c.types.uintType
  of "u8": it.typ = c.types.uint8Type
  of "u16": it.typ = c.types.uint16Type
  of "u32": it.typ = c.types.uint32Type
  of "u64": it.typ = c.types.uint64Type
  of "f": it.typ = c.types.floatType
  of "f32": it.typ = c.types.float32Type
  of "f64": it.typ = c.types.float64Type
  of "R", "T":
    # `r"..."` and `"""..."""` are plain string literals once parsed (llms#454)
    dest.shrink exprStart
    var lit = Item(n: sub(sufStart), typ: expected)
    let stringType = c.types.stringType
    literal c, dest, lit, stringType
    it.typ = lit.typ
    it.n = sufStart; skip it.n
    return
  of "C": it.typ = c.types.cstringType
  else:
    # the whole `suf` node becomes the error: a `suf` whose suffix is an
    # `err` node is read back (e.g. by overload resolution) and crashes
    dest.shrink exprStart
    c.buildErr dest, it.n.info, "unknown suffix: " & pool.strings[it.n.strId]
    it.n = sufStart; skip it.n
    return
  takeTree dest, it.n # suffix
  dest.addParRi(it.n.endInfo) # right paren
  it.n = sufStart; skip it.n
  commonType c, dest, it, exprStart, expected

proc semTup(c: var SemContext; dest: var TokenBuf, it: var Item) =
  let exprStart = dest.len
  let origExpected = it.typ
  dest.addParLe(TupconstrX, it.n.info)
  let tupStart = it.n
  it.n = sub(it.n)
  if not it.n.hasMore:
    it.typ = c.types.emptyTupleType
    dest.addSubtree it.typ
    dest.addParRi(it.n.endInfo)
    it.n = tupStart; skip it.n
    commonType c, dest, it, exprStart, origExpected
    return
  let typePos = dest.len
  var expected = origExpected
  var doExpected = expected.typeKind == TupleT
  if doExpected:
    expected = sub(expected) # skip tag, now at fields
  let named = it.n.substructureKind == KvU
  var allTypes = not named
  var typeFieldInfo = NoLineInfo # the first field that is a type
  var hasMeta = false
  var typ = createTokenBuf(32)
  typ.addParLe(TupleT, it.n.info)
  while it.n.hasMore:
    var kvStart = default(Cursor)
    if named:
      if it.n.substructureKind != KvU:
        dest.shrink exprStart
        c.buildErr dest, it.n.info, "expected field name for named tuple constructor"
        it.n = tupStart; skip it.n
        it.typ = c.types.autoType
        return
      else:
        typ.addParLe(it.n.cursorTagId, it.n.info)
        dest.addParLe(it.n.cursorTagId, it.n.info)
        kvStart = it.n
        it.n = sub(it.n)
        let nameCursor = it.n
        let name = takeIdent(it.n)
        let nameStart = dest.len
        if name == StrId(0):
          dest.shrink exprStart
          c.buildErr dest, nameCursor.info, "invalid tuple field name", nameCursor
          it.n = tupStart; skip it.n
          it.typ = c.types.autoType
          return
        else:
          dest.addIdent(name, nameCursor.info)
        for tok in nameStart ..< dest.len:
          typ.add dest[tok]
    var elem = Item(n: it.n, typ: c.types.autoType)
    var freshElemType = true
    if doExpected:
      elem.typ = getTupleFieldType(expected)
      freshElemType = false
      skip expected
      if not expected.hasMore:
        # happens if expected tuple type has less fields than constructor
        doExpected = false
    let elemInfo = elem.n.info
    semExpr c, dest, elem
    it.n = elem.n
    if freshElemType:
      # do not save modifier in tuple type unless it was annotated as such
      removeModifier(elem.typ)
    if elem.typ.typeKind == TypedescT:
      if not typeFieldInfo.isValid: typeFieldInfo = elemInfo
    else:
      allTypes = false
    hasMeta = hasMeta or isMetaSlot(elem.typ)
    typ.addSubtree elem.typ # type
    if named:
      # should be KvX
      dest.addParRi(it.n.endInfo)
      it.n = kvStart; skip it.n
      typ.addParRi()
  let closeInfo = it.n.endInfo
  it.n = tupStart; skip it.n
  typ.addParRi()
  if hasMeta:
    dest.addParRi(closeInfo)
    keepUntypedConstr c, dest, it, exprStart, TupX
    return
  # The tupconstr stays open until its type is inserted (see `semBracket`);
  # the paths below that `shrink exprStart` drop the open tag with it.
  if typeFieldInfo.isValid and not allTypes:
    # only an unnamed tuple of types alone is a type, `(int, float)`
    dest.shrink exprStart
    c.buildErr dest, typeFieldInfo, "typedesc not allowed as tuple field"
    it.typ = c.types.autoType
    return
  if allTypes:
    # An unnamed tuple of types denotes a tuple type, as in `(int, float)`
    var tupleType = createTokenBuf(typ.len)
    tupleType.addParLe(TupleT, tupStart.info)
    var field = sub(cursorAt(typ, 0))
    while field.hasMore:
      tupleType.addSubtree sub(field)
      skip field
    tupleType.addParRi()
    typ = move(tupleType)
  let typeStart = dest.len
  var t = typ.cursorAt(0)
  semTupleType c, dest, t
  it.typ = typeToCursor(c, dest, typeStart)
  dest.shrink typeStart
  if allTypes:
    let tupleType = it.typ
    dest.shrink exprStart
    dest.buildTree TypedescT, tupStart.info:
      dest.addSubtree tupleType
    it.typ = typeToCursor(c, dest, exprStart)
    dest.shrink exprStart
    dest.addSubtree tupleType
    commonType c, dest, it, exprStart, origExpected
    return
  dest.insert it.typ, typePos
  dest.addParRi(closeInfo)
  commonType c, dest, it, exprStart, origExpected

proc semTupleConstr(c: var SemContext; dest: var TokenBuf, it: var Item) =
  let start = dest.len
  let expected = it.typ
  let info = it.n.info
  takeInto dest, it.n:
    it.typ = semLocalType(c, dest, it.n)
    var t = skipModifier(it.typ)
    if t.typeKind != TupleT:
      dest.shrink start
      c.buildErr dest, info, "expected tuple type for tuple constructor, got: " & typeToString(t)
      return
    t = sub(t)
    while it.n.hasMore:
      let named = it.n.substructureKind == KvU
      var kvStart = default(Cursor)
      if named:
        dest.addParLe(it.n.cursorTagId, it.n.info)
        kvStart = it.n
        it.n = sub(it.n)
        takeTree dest, it.n
      var elem = Item(n: it.n, typ: c.types.autoType)
      if t.hasMore:
        elem.typ = getTupleFieldType(t)
        skip t
      else:
        c.buildErr dest, info, "tuple type " & typeToString(it.typ) & " too short for tuple constructor"
      semExpr c, dest, elem
      it.n = elem.n
      if named:
        dest.addParRi(it.n.endInfo)
        # reset only reachable inside `if named:`, where kvStart was set above;
        # guard defends the classic default-CursorScope no-op just in case:
        if not cursorIsNil(kvStart):
          it.n = kvStart; skip it.n
    if t.hasMore:
      c.buildErr dest, info, "tuple type " & typeToString(it.typ) & " too long for tuple constructor"
  commonType c, dest, it, start, expected

proc callDefault(c: var SemContext; dest: var TokenBuf; typ: Cursor; info: NifLineInfo) =
  var callBuf = createTokenBuf(16)
  callBuf.addParLe(CallX, info)
  discard buildSymChoice(c, callBuf, pool.strings.getOrIncl("default"), info, FindAll)
  callBuf.addSubtree typ
  callBuf.addParRi()
  var it = Item(n: cursorAt(callBuf, 0), typ: c.types.autoType)
  semCall c, dest, it, {}

type
  RuntimeCase = object
    selector: SymId
    branches: Cursor ## the `of`/`else` list of the case section in the type

  ObjInitState = object
    ## Threaded through the constructor builder. Recording, it collects what
    ## `lowerToObjInit` needs to replace a constructor with a run-time case
    ## selector by a hidden init proc; building that proc's arms, `forced`
    ## names the branch every selector takes.
    recording: bool
    runtimeCases: seq[RuntimeCase]
    branchOf: Table[SymId, int]
      ## selector -> index of the branch it filled; -1 for none
    fieldTypes: Table[SymId, Cursor]
    forced: Table[SymId, int]

proc buildObjConstrField(c: var SemContext; dest: var TokenBuf; st: var ObjInitState; field: Local;
                         setFields: Table[SymId, Cursor]; info: NifLineInfo;
                         bindings: Table[SymId, Cursor]; depth: int;
                         isUnion = false) =
  let fieldSym = field.name.symId
  if st.recording:
    # the parameter type `lowerToObjInit` gives this field, uninstantiated
    st.fieldTypes[fieldSym] = field.typ
  if setFields.hasKey(fieldSym):
    dest.addSubtree setFields.getOrQuit(fieldSym)
  elif isUnion:
    # A union has a single active member: filling the unset members with
    # defaults emits sibling designated initializers, and C's
    # last-initializer-wins semantics zero out the member the user
    # actually set (black-clear-color class of bug). Emit nothing.
    discard
  else:
    dest.addParLe(KvU, info)
    dest.addSymUse(fieldSym, info)
    if not field.val.isDotToken:
      # The field declares a default value (`x: int = -1`); the spec
      # requires construction to use it rather than the type's zero default.
      # The value is already typed (`fieldDefaultsTyped` saw to it), so
      # emit it directly — instantiating only if it carries generic params.
      if bindings.len != 0 and containsGenericParams(field.val):
        var v = Item(n: field.val, typ: c.types.autoType)
        instantiateExprIntoBuf(c, dest, v, bindings)
      else:
        dest.addSubtree field.val
    else:
      var typ = field.typ
      if bindings.len != 0:
        # fields in generic type AST contain generic params of the type
        # for invoked object types, bindings are built from the given arguments
        # and the field type is instantiated based on them here
        typ = instantiateType(c, typ, bindings)
      callDefault c, dest, typ, info
    if depth != 0:
      dest.addIntLit(depth, info)
    dest.addParRi()

proc buildObjConstrFields(c: var SemContext; dest: var TokenBuf; st: var ObjInitState; n: var Cursor;
                          setFields: Table[SymId, Cursor]; info: NifLineInfo;
                          bindings: Table[SymId, Cursor]; depth = 0;
                          isUnion = false)

proc fieldsPresentInInitExpr(c: var SemContext; n: Cursor; setFields: Table[SymId, Cursor]): (bool, SymId) =
  # A branch body is not a flat field list: it can contain a nested `case`
  # section, so walk it with the field iterator instead of `takeLocal` in a
  # loop (which would read the `(case ...)` node as a local and run the
  # cursor off its bounds).
  var n = sub(n)
  result = (false, SymId(0))
  var iter = initObjFieldIter()
  while nextField(iter, n):
    let local = takeLocal(n, SkipFinalParRi)
    if local.name.symId in setFields:
      result = (true, local.name.symId)
      break

proc asNimSym(symId: SymId): string =
  result = pool.symBasename(symId)

template conflictingBranchesError(c: var SemContext; dest: var TokenBuf, info: NifLineInfo, prevFields: SymId, currentFields: SymId) =
  c.buildErr dest, info, "The fields '" & asNimSym(prevFields) &
              "' and '" & asNimSym(currentFields) & "' cannot be initialized together, " &
              "because they are from conflicting branches in the case object."

template badDiscriminatorError(c: var SemContext; dest: var TokenBuf, info: NifLineInfo, field: SymId, discriminator: SymId) =
  c.buildErr dest, info,
    onRaiseQuit(("cannot prove that it's safe to initialize '$1' with " &
    "the runtime value for the discriminator '$2'.") %
    [asNimSym(field), asNimSym(discriminator)])

template wrongBranchError(c: var SemContext; dest: var TokenBuf, info: NifLineInfo, field: SymId,
      discriminator: SymId, discriminatorVal: Cursor) =
  c.buildErr dest, info,
      onRaiseQuit(("a case selecting discriminator '$1' with value '$2' " &
      "appears in the object construction, but the field(s) '$3' " &
      "are in conflict with this value.") %
      [asNimSym(discriminator), asNimCode(discriminatorVal), asNimSym(field)])

func getValueInKv(n: Cursor): Cursor =
  result = n
  inc result
  skip result

proc fieldsPresentInBranch(c: var SemContext; dest: var TokenBuf; st: var ObjInitState;
                n: var Cursor; selector: Local;
                selectorVal: xint; setFields: Table[SymId, Cursor]; info: NifLineInfo;
                bindings: Table[SymId, Cursor]; depth: int): int =
  ## `selectorVal` is the constructor's value for the selector (the value
  ## set, the declared default or `default(T)`), NaN when not constant. The
  ## branch it selects is filled, its omitted fields with their defaults.
  ## Returns the index of the branch filled (`else` counts as the last), -1
  ## for none. A selector in `st.forced` takes the branch named there
  ## instead: in an arm of a hidden init proc (`lowerToObjInit`) the value is
  ## a parameter, but the arm knows which branch it is.
  result = -1
  var lastFieldSymId = SymId(0)
  var isBranchSelected = false
  let selectorSymId = selector.name.symId
  let selectorSet = setFields.hasKey(selectorSymId)
  let forcedIdx = st.forced.getOrDefault(selectorSymId, -2)
  var bi = 0

  block matched:
    while n.hasMore:
      case n.substructureKind
      of OfU:
        n.into:
          let selected = if forcedIdx != -2: bi == forcedIdx
                         else: rangesContain(n, selectorVal, c.g.config.bits)
          if selected:
            isBranchSelected = true
          skip n

          let (hasField, presentFieldSymId) = fieldsPresentInInitExpr(c, n, setFields)
          if hasField:
            if lastFieldSymId != SymId(0):
              conflictingBranchesError c, dest, info, lastFieldSymId, presentFieldSymId
            elif selectorSet and not selected:
              wrongBranchError(c, dest, info, presentFieldSymId, selectorSymId, getValueInKv(setFields.getOrQuit(selectorSymId)))
            n.into: # stmt
              buildObjConstrFields(c, dest, st, n, setFields, info, bindings, depth)
            lastFieldSymId = presentFieldSymId
            result = bi
          elif selected:
            # The constructor selects this branch but sets none of its fields:
            # they still get their defaults. `oconstr` is total (doc/tags.md),
            # and the native back end stores exactly what is listed.
            n.into: # stmt
              buildObjConstrFields(c, dest, st, n, setFields, info, bindings, depth)
            result = bi
          else:
            skip n
        inc bi
      of ElseU:
        n.into:
          let (hasField, presentFieldSymId) = fieldsPresentInInitExpr(c, n, setFields)
          if hasField:
            if lastFieldSymId != SymId(0):
              conflictingBranchesError c, dest, info, lastFieldSymId, presentFieldSymId
            elif isBranchSelected and setFields.hasKey(selectorSymId):
              wrongBranchError(c, dest, info, presentFieldSymId, selectorSymId, getValueInKv(setFields.getOrQuit(selectorSymId)))
            n.into: # stmt
              buildObjConstrFields(c, dest, st, n, setFields, info, bindings, depth)
            lastFieldSymId = presentFieldSymId
            result = bi
          elif forcedIdx == bi or (forcedIdx == -2 and not isBranchSelected and
              lastFieldSymId == SymId(0) and not selectorVal.isNaN):
            # A constant discriminator no `of` matched selects the `else`
            # branch; its fields get their defaults (see the `of` arm above).
            n.into: # stmt
              buildObjConstrFields(c, dest, st, n, setFields, info, bindings, depth)
            result = bi
          else:
            skip n
        inc bi
      of NoSub, NilU, NotnilU, KvU, VvU, RangeU, RangesU, ParamU, StaticParamU, TypevarU, StaticTypevarU, EfldU, FldU,
         WhenU, ElifU, TypevarsU, CaseU, StmtsU, ParamsU, PragmasU,
         EitherU, JoinU, UnpackflatU, UnpacktupU, ExceptU, FinU, UncheckedU, GfldU,
         CallargsU, ForcallU, DeferexpansionU, NeedtypesU:
        error "illformed AST inside case object: ", n

  if not selectorSet and lastFieldSymId != SymId(0):
    badDiscriminatorError(c, dest, info, lastFieldSymId, selectorSymId)

proc buildObjConstrFields(c: var SemContext; dest: var TokenBuf; st: var ObjInitState; n: var Cursor;
                          setFields: Table[SymId, Cursor]; info: NifLineInfo;
                          bindings: Table[SymId, Cursor]; depth = 0;
                          isUnion = false) =
  var iter = initObjFieldIter()
  while nextField(iter, n, keepCase = true):
    if n.substructureKind == CaseU:
      var body = n
      body = sub(body) # bound the branch walk; `body` is a copy
      # selector
      let field = takeLocal(body, SkipFinalParRi)
      let selectorKv = dest.len
      buildObjConstrField(c, dest, st, field, setFields, info, bindings, depth)
      let selectorSym = field.name.symId
      var value = createNaN()
      if not st.forced.hasKey(selectorSym):
        var selectorKvCursor = cursorAt(dest, selectorKv)
        let selectorVal = getValueInKv(selectorKvCursor)
        if selectorVal.exprKind != ErrX:
          value = tryEvalOrdinal(c.g.config.bits, selectorVal)
        endRead selectorKvCursor
        if st.recording and value.isNaN:
          # no branch can be named: `lowerToObjInit` dispatches on it at run time
          st.runtimeCases.add RuntimeCase(selector: selectorSym, branches: body)
      let filled = fieldsPresentInBranch(c, dest, st, body, field, value, setFields, info, bindings, depth)
      if st.recording and not value.isNaN:
        st.branchOf[selectorSym] = filled
      skip n
    else:
      let field = takeLocal(n, SkipFinalParRi)
      buildObjConstrField(c, dest, st, field, setFields, info, bindings, depth, isUnion)

proc fieldDefaultsTyped(c: var SemContext; dest: var TokenBuf; s: SymId; info: NifLineInfo): bool =
  ## A constructor copies the type's typed field defaults (`buildObjConstrField`);
  ## `loadSymWithPhase` types them on demand. A cycle means they are being
  ## typed right now: a default constructs its own type. A declaration the
  ## signature phase has not reached yet (a `const` constructs a type of a
  ## later section) has no fields to construct.
  # name `T`, not the object `T.Obj` split off `type T = ref object`
  let owner = c.refObjOwners.getOrDefault(s, s)
  if prog.mem.hasKey(s) and prog.mem[s].phase == SemcheckTopLevelSyms:
    c.buildErr dest, info, "cannot construct '" & pool.symBasename(owner) &
      "' before its type section is checked"
    result = false
  else:
    result = loadSymWithPhase(c, s, SemcheckBodies).status != LacksOffset
    if not result:
      c.buildErr dest, info, "cannot construct '" & pool.symBasename(owner) &
        "' in a default value of its own fields"

proc buildObjConstrImpl(c: var SemContext; dest: var TokenBuf; st: var ObjInitState; typ: Cursor;
                        setFields: Table[SymId, Cursor]; info: NifLineInfo;
                        prebuiltBindings: Table[SymId, Cursor]) =
  var constrKind = NoExpr
  var objImpl = typ
  if objImpl.typeKind == RefT:
    constrKind = NewobjX
    inc objImpl
  let invokeArgs = skipInvoke(objImpl)
  var objDecl = default(TypeDecl)
  if objImpl.isSymbol:
    if not fieldDefaultsTyped(c, dest, objImpl.symId, info):
      return
    objDecl = getTypeSection(objImpl.symId)
    if objDecl.kind == TypeY:
      objImpl = objDecl.objBody
    if objImpl.typeKind == ObjectT:
      if constrKind == NoExpr:
        constrKind = OconstrX
    else:
      c.buildErr dest, info, "cannot build object constructor for type: " & typeToString(objImpl)
      return
  else:
    c.buildErr dest, info, "cannot build object constructor for type: " & typeToString(objImpl)
    return
  dest.addParLe(constrKind, info)
  dest.addSubtree typ
  var obj = asObjectDecl(objImpl)
  # bindings for invoked object type to get proper types for fields:
  var bindings = prebuiltBindings
  if bindings.len == 0:
    # bindings weren't prebuilt, build here:
    bindings = bindInvokeArgs(objDecl, invokeArgs)
  # same field order as old nim VM: starting with most shallow base type
  if not obj.parentType.isDotToken:
    # copy original bindings to bring back when iterating the original type:
    let origBindings = bindings
    var bindingBuf = initTokenBuf() # to store subsequent parent args
    var parentType = obj.parentType
    var depth = 1
    while not parentType.isDotToken:
      var parentImpl = parentType
      if parentImpl.typeKind in {RefT, PtrT}:
        inc parentImpl
      if parentImpl.typeKind == ErrT:
        break # reported with the type's declaration
      let parentInvokeArgs = skipInvoke(parentImpl)
      var parentDecl = default(TypeDecl)
      if parentImpl.isSymbol:
        parentDecl = getTypeSection(parentImpl.symId)
        if parentDecl.kind == TypeY:
          parentImpl = parentDecl.objBody
        else:
          error "invalid parent object type", parentImpl
      else:
        error "invalid parent object type", parentImpl

      # build bindings for parent type:
      var newBindingBuf = initTokenBuf()
      let newBindings = bindSubsInvokeArgs(c, parentDecl, newBindingBuf, bindings, parentInvokeArgs)
      # set to current bindings so the next parent type can substitute based on them:
      bindingBuf = newBindingBuf
      bindings = newBindings

      let parent = asObjectDecl(parentImpl)
      var currentField = parent.body
      currentField = sub(currentField)   # past (object; bound the walk
      if parent.kind == ObjectT:
        skip currentField  # parent type / inheritance slot
      if currentField.hasMore and not currentField.isDotToken:
        buildObjConstrFields(c, dest, st, currentField, setFields, info, bindings, depth)
      parentType = parent.parentType
      inc depth
    # bring back original bindings:
    bindings = origBindings
  var currentField = obj.body
  currentField = sub(currentField)   # past (object; bound the walk
  if obj.kind == ObjectT:
    skip currentField  # parent type / inheritance slot
  if currentField.hasMore and not currentField.isDotToken:
    let isUnion = objDecl.kind == TypeY and hasPragma(objDecl.pragmas, UnionP)
    buildObjConstrFields(c, dest, st, currentField, setFields, info, bindings, isUnion = isUnion)
  dest.addParRi()

type
  ObjInitParam = object
    field, param: SymId
    depth: Cursor ## the kv's inheritance depth, or nil

func paramOfField(params: seq[ObjInitParam]; field: SymId): SymId =
  result = SymId(0)
  for p in params:
    if p.field == field:
      result = p.param
      break

proc genObjInitArms(c: var SemContext; dest: var TokenBuf; st: var ObjInitState; objType: Cursor;
                    cases: seq[RuntimeCase]; params: seq[ObjInitParam];
                    setFields: Table[SymId, Cursor]; bindings: Table[SymId, Cursor];
                    level: int; resultSym: SymId; info: NifLineInfo) =
  ## One `case` per run-time selector, nested in field order; the innermost
  ## arm knows every branch and assigns a total constructor to `result`.
  if level == cases.len:
    dest.addParLe(AsgnS, info)
    dest.addSymUse(resultSym, info)
    buildObjConstrImpl(c, dest, st, objType, setFields, info, bindings)
    dest.addParRi()
  else:
    let rc = cases[level]
    dest.addParLe(CaseS, info)
    dest.addSymUse(paramOfField(params, rc.selector), info)
    var b = rc.branches
    var bi = 0
    while b.hasMore:
      let isOf = b.substructureKind == OfU
      dest.addParLe(if isOf: OfU else: ElseU, info)
      if isOf:
        var ranges = sub(b)
        dest.addSubtree ranges
      dest.addParLe(StmtsS, info)
      st.forced[rc.selector] = bi
      genObjInitArms(c, dest, st, objType, cases, params, setFields, bindings,
                     level + 1, resultSym, info)
      dest.addParRi() # stmts
      dest.addParRi() # of / else
      skip b
      inc bi
    st.forced.del rc.selector
    dest.addParRi() # case

proc lowerToObjInit(c: var SemContext; dest: var TokenBuf; start: int; typ: Cursor;
                    rec: ObjInitState; bindings: Table[SymId, Cursor]; info: NifLineInfo) =
  ## `dest[start..]` is a constructor whose case selector(s) are only known at
  ## run time, so it names no field of their branches: it is not total
  ## (doc/tags.md). Replace it by a call of a hidden init proc that takes the
  ## fields it does name and dispatches on the selector to one total
  ## constructor per branch, with that branch's defaults.
  ##
  ## The proc is named like a generic instance, `objinit.0.I<key>.<module>`,
  ## the key hashed from the object type and the fields it takes: every module
  ## that constructs that shape arrives at the same name and DCE folds the
  ## copies into one.
  let isRef = typ.typeKind == RefT
  let objType = if isRef: typ.childCursor else: typ
  var args = createTokenBuf(dest.len - start)
  var params: seq[ObjInitParam] = @[]
  var keyBuf = createTokenBuf(16)
  block collect:
    var n = cursorAt(dest, start)
    var kvs = sub(n)
    skip kvs # type
    keyBuf.addParLe(InvokeT, info)
    keyBuf.addSubtree objType
    while kvs.hasMore:
      var kv = sub(kvs)
      let field = kv.symId
      inc kv
      args.addSubtree kv
      skip kv
      let depth = if kv.hasMore: kv else: default(Cursor)
      var name = pool.symBasename(field)
      c.makeLocalSym(name)
      params.add ObjInitParam(field: field, param: pool.symId(name), depth: depth)
      keyBuf.addSymUse(field, info)
      skip kvs
    keyBuf.addParRi()
    endRead n
  let sym = pool.symId("objinit.0.I" & instToSuffix(keyBuf, 0) & "." & c.thisModuleSuffix)

  if not c.objInitProcs.containsOrIncl(sym):
    var kvBuf = createTokenBuf(params.len * 5)
    var kvPos = newSeq[int](params.len)
    for i, p in params:
      kvPos[i] = kvBuf.len
      kvBuf.addParLe(KvU, info)
      kvBuf.addSymUse(p.field, info)
      kvBuf.addSymUse(p.param, info)
      if not cursorIsNil(p.depth):
        kvBuf.addSubtree p.depth
      kvBuf.addParRi()
    var setFields = initTable[SymId, Cursor]()
    for i, p in params:
      setFields[p.field] = cursorAt(kvBuf, kvPos[i])
    var resultName = "result"
    c.makeLocalSym(resultName)
    let resultSym = pool.symId(resultName)

    var decl = createTokenBuf(64)
    decl.addParLe(ProcS, info)
    decl.addSymDef(sym, info)
    decl.addDotToken() # not exported
    decl.addDotToken() # pattern
    decl.addDotToken() # typevars
    decl.addParLe(ParamsU, info)
    for p in params:
      decl.addParLe(ParamY, info)
      decl.addSymDef(p.param, info)
      decl.addDotToken() # export marker
      decl.addDotToken() # pragmas
      # `sink`: the arms move the arguments into the object, as the
      # constructor they replace does
      decl.addParLe(SinkT, info)
      let ftyp = rec.fieldTypes.getOrQuit(p.field)
      decl.addSubtree(if bindings.len != 0: instantiateType(c, ftyp, bindings) else: ftyp)
      decl.addParRi()
      decl.addDotToken() # default value
      decl.addParRi()
    decl.addParRi() # params
    decl.addSubtree objType
    decl.addDotToken() # pragmas
    decl.addDotToken() # effects
    decl.addParLe(StmtsS, info)
    decl.addParLe(ResultS, info)
    decl.addSymDef(resultSym, info)
    decl.addDotToken() # export marker
    decl.addDotToken() # pragmas
    decl.addSubtree objType
    decl.addDotToken() # value
    decl.addParRi()
    var st = ObjInitState(forced: rec.branchOf)
    genObjInitArms(c, decl, st, objType, rec.runtimeCases, params, setFields, bindings, 0, resultSym, info)
    decl.addParLe(RetS, info)
    decl.addSymUse(resultSym, info)
    decl.addParRi()
    decl.addParRi() # stmts
    decl.addParRi() # proc
    publish sym, decl, 0
    c.pendingObjInits.add decl

  dest.shrink start
  if isRef:
    dest.addParLe(NewrefX, info)
    dest.addSubtree typ
  dest.addParLe(CallX, info)
  dest.addSymUse(sym, info)
  dest.add args
  dest.addParRi()
  if isRef:
    dest.addParRi()

proc buildDefaultObjConstr(c: var SemContext; dest: var TokenBuf; typ: Cursor;
                           setFields: Table[SymId, Cursor]; info: NifLineInfo;
                           prebuiltBindings = initTable[SymId, Cursor]()) =
  let start = dest.len
  var rec = ObjInitState(recording: true)
  buildObjConstrImpl(c, dest, rec, typ, setFields, info, prebuiltBindings)
  if rec.runtimeCases.len > 0 and c.routine.inGeneric == 0 and
      c.inGenericDefinition == 0 and not hasErrorSince(dest, start) and
      not containsGenericParams(typ):
    var bindings = prebuiltBindings
    if bindings.len == 0:
      var objImpl = if typ.typeKind == RefT: typ.childCursor else: typ
      let invokeArgs = skipInvoke(objImpl)
      if objImpl.isSymbol:
        bindings = bindInvokeArgs(getTypeSection(objImpl.symId), invokeArgs)
    lowerToObjInit(c, dest, start, typ, rec, bindings, info)

proc getAnumOwnerType(efldSym: SymId): SymId =
  ## Given an efld symbol, trace efld → anum type → owning type. The owner is
  ## stored in the anum body after the base type. It is the type as the user
  ## spelled it: for `type T = ref object` that is `T`, not the split-off
  ## `T.Obj`, so a constructor produces a `ref`.
  let efldRes = tryLoadSym(efldSym)
  if efldRes.status != LacksNothing or efldRes.decl.substructureKind != EfldU:
    return SymId(0)
  var n = efldRes.decl
  skipToLocalType n
  if n.kind != Symbol:
    return SymId(0)
  let anumSym = n.symId
  let anumRes = tryLoadSym(anumSym)
  if anumRes.status != LacksNothing:
    return SymId(0)
  let anumDecl = asTypeDecl(anumRes.decl)
  if anumDecl.body.typeKind != AnumT:
    return SymId(0)
  # anum body layout: (anum basetype ownerSym efld1 ...)
  var body = anumDecl.body
  inc body # skip AnumT tag
  skip body # skip base type
  if body.isSymbol:
    return body.symId
  return SymId(0)

proc inferTypevarFromTypes(formal, actual: Cursor; inferred: var Table[SymId, Cursor]) =
  ## Walk formal and actual types in parallel, extracting typevar bindings.
  var f = formal
  var a = actual
  if f.isSymbol:
    let res = tryLoadSym(f.symId)
    if res.status == LacksNothing and res.decl.tagEnum == TypevarTagId:
      if f.symId notin inferred:
        inferred[f.symId] = a
      return
  if f.isTagLit and a.isTagLit and f.cursorTagId == a.cursorTagId:
    inc f; inc a
    while f.hasMore and a.hasMore:
      inferTypevarFromTypes(f, a, inferred)
      skip f; skip a

type
  FieldClash = object
    ## The first field whose value contradicts a type argument `inferred`
    ## already held, as the constructor wrote it.
    found: bool
    info: NifLineInfo
    msg: string

proc isNumericLiteral(n: Cursor): bool =
  n.kind in {IntLit, UIntLit, FloatLit, CharLit}

proc inferFieldTypes(c: var SemContext; args: Cursor;
                      fieldTypesByName: Table[StrId, TypeCursor];
                      inferred: var Table[SymId, Cursor];
                      clash: var FieldClash) =
  ## Scan KV argument pairs, semcheck values with AutoT, and infer typevars.
  ## A field typed by a typevar that `inferred` already binds must carry that
  ## type; the first one that does not is recorded in `clash`. A numeric
  ## literal takes the type its destination asks for, so it is left to the
  ## constructor's own check.
  var scan = args
  while scan.hasMore:
    if scan.substructureKind == KvU:
      let kvStart = scan
      scan = sub(scan)
      let fieldName = takeIdent(scan)
      if fieldName != StrId(0) and fieldTypesByName.hasKey(fieldName):
        var valBuf = createTokenBuf(16)
        let valInfo = scan.info
        var val = Item(n: scan, typ: c.types.autoType)
        semExpr c, valBuf, val
        let formal = fieldTypesByName.getOrQuit(fieldName)
        if not clash.found and formal.isSymbol and inferred.hasKey(formal.symId) and
            val.typ.typeKind != ErrT and val.typ.typeKind != AutoT and not isNumericLiteral(cursorAt(valBuf, 0)):
          let held = inferred.getOrQuit(formal.symId)
          if not sameTrees(held, val.typ):
            clash = FieldClash(found: true, info: valInfo,
              msg: "type mismatch: got: " & typeToString(val.typ) & " but wanted: " & typeToString(held))
        inferTypevarFromTypes(formal, val.typ, inferred)
        scan = val.n
      else:
        skip scan
      if not scan.hasMore:
        scan = kvStart; skip scan
      else:
        skip scan
    else:
      skip scan

proc buildInferredInvoke(c: var SemContext; rootSym: SymId;
                          typevars: Cursor; inferred: Table[SymId, Cursor];
                          info: NifLineInfo): TypeCursor =
  ## Build an InvokeT of `rootSym` from inferred type params and instantiate it.
  ## `typevars` are the ones `inferred` is keyed by; they are matched to
  ## `rootSym`'s parameters positionally, which is what lets a `ref` sum type
  ## infer through `T.Obj`'s typevars and invoke `T`.
  ## Returns default if not all params were inferred.
  var typeBuf = createTokenBuf(16)
  typeBuf.addParLe(InvokeT, info)
  typeBuf.addSymUse(rootSym, info)
  var tv = typevars
  tv = sub(tv) # skip TypevarsU tag
  while tv.hasMore:
    let tvar = asLocal(tv)
    let tvSym = tvar.name.symId
    if inferred.hasKey(tvSym):
      typeBuf.addSubtree inferred.getOrQuit(tvSym)
    else:
      return default(TypeCursor)
    skip tv
  typeBuf.addParRi()
  var instDest = createTokenBuf(16)
  var instRead = cursorAt(typeBuf, 0)
  result = semLocalType(c, instDest, instRead)

proc fieldTypesByNameFromObj(decl: TypeDecl): Table[StrId, TypeCursor] =
  ## Collect field name → type mappings from an object type declaration.
  result = initTable[StrId, TypeCursor]()
  let body = decl.objBody
  if body.typeKind != ObjectT: return
  let obj = asObjectDecl(body)
  var n = obj.body
  n = sub(n)  # past (object; bound the walk, `n` is a copy
  skip n  # parent type / inheritance slot
  var iter = initObjFieldIter()
  while nextField(iter, n):
    let field = takeLocal(n, SkipFinalParRi)
    let name = symToIdent(field.name.symId)
    result[name] = field.typ

proc inferSumTypeFromFields(c: var SemContext; dest: var TokenBuf;
                             efldSym: SymId; args: Cursor;
                             info: NifLineInfo;
                             inferred: var Table[SymId, Cursor];
                             clash: var FieldClash): TypeCursor =
  ## Infer generic type for a sum type constructor like `Some(val: 4)`.
  ## `inferred` is keyed by the typevars of the sum type's object. It starts
  ## with the type arguments the constructor wrote (empty when it wrote none),
  ## which the fields never override, and it ends with what the fields added,
  ## so a caller can name the parameters that stay open.
  let ownerTypeSym = getAnumOwnerType(efldSym)
  if ownerTypeSym == SymId(0): return default(TypeCursor)

  let decl = getTypeSection(ownerTypeSym)
  if not decl.isGeneric:
    var typeBuf = createTokenBuf(1)
    typeBuf.addSymUse(ownerTypeSym, info)
    var instDest = createTokenBuf(16)
    var instRead = cursorAt(typeBuf, 0)
    return semLocalType(c, instDest, instRead)

  # The branch field types are written in terms of the object type's typevars,
  # which for a `ref`/`ptr` sum type are not the owner alias's:
  let objDecl = sumTypeObjDecl(ownerTypeSym)
  if objDecl.kind != TypeY: return default(TypeCursor)

  let branchFields = findBranchFields(ownerTypeSym, efldSym)
  var fieldTypesByName = initTable[StrId, TypeCursor]()
  for bf in branchFields:
    fieldTypesByName[symToIdent(bf.sym)] = bf.typ

  inferFieldTypes(c, args, fieldTypesByName, inferred, clash)
  result = buildInferredInvoke(c, ownerTypeSym, objDecl.typevars, inferred, info)

proc inferObjTypeFromFields(c: var SemContext; objTypeSym: SymId;
                             decl: TypeDecl; args: Cursor;
                             info: NifLineInfo;
                             written: Table[SymId, Cursor]): TypeCursor =
  ## Infer generic type for an object constructor like `Foo(x: 4)`. `written`
  ## holds the type arguments of a `Foo[int, _](...)`, keyed by `decl`'s
  ## typevars; the fields fill in the rest.
  let fieldTypesByName = fieldTypesByNameFromObj(decl)
  var inferred = written
  var clash = FieldClash()
  inferFieldTypes(c, args, fieldTypesByName, inferred, clash)
  result = buildInferredInvoke(c, objTypeSym, decl.typevars, inferred, info)

proc seedFromWritten(open: OpenInvoke; typevars: Cursor): Table[SymId, Cursor] =
  ## `open.written` keyed by `typevars` instead of `open.head`'s, matched
  ## positionally: for a `ref` type `T` they are the split-off `T.Obj`'s.
  result = initTable[SymId, Cursor]()
  if open.head == SymId(0): return
  var tv = sub(typevars)
  for (v, _, _) in genericParams(open.head):
    if not tv.hasMore: break
    if open.written.hasKey(v):
      result[asLocal(tv).name.symId] = open.written.getOrQuit(v)
    skip tv

proc inferOpenSumType(c: var SemContext; dest: var TokenBuf; branch: SymId;
                       open: OpenInvoke; fields: Cursor; info: NifLineInfo): TypeCursor =
  ## `Res[_, string].Ok(v: 5)`: the type arguments written seed the inference;
  ## the fields fill in each `_` and never override a written argument. On an
  ## error it reports it to `dest` and answers `default(TypeCursor)`.
  result = default(TypeCursor)
  let objDecl = sumTypeObjDecl(open.head)
  if objDecl.kind != TypeY: return
  var inferred = seedFromWritten(open, objDecl.typevars)
  var clash = FieldClash()
  result = inferSumTypeFromFields(c, dest, branch, fields, info, inferred, clash)
  if result != default(TypeCursor): return
  if clash.found:
    c.buildErr dest, clash.info, clash.msg
    return
  var tv = sub(objDecl.typevars)
  while tv.hasMore:
    let tvSym = asLocal(tv).name.symId
    if not inferred.hasKey(tvSym):
      c.buildErr dest, info, "cannot infer type parameter '" & asNimSym(tvSym) &
        "' of the sum type of branch `" & pool.strings[symToIdent(branch)] & "`; write it instead of `_`"
      return
    skip tv
  c.buildErr dest, info, "cannot infer generic type for sum type constructor"

type
  DotHead = object
    ## The `T` of a constructor head `T.x`.
    isType: bool
    typ: TypeCursor   ## `T`; for an `open` one the bare generic type
    open: OpenInvoke

proc semDotHeadLhs(c: var SemContext; head: Cursor): DotHead =
  ## Whether the `T` of the constructor head `T.x` is a type, and which. A
  ## `T[A, B]` is a type iff `T` is one; it is then the constructor's
  ## invocation, whose arguments may be `_`.
  result = DotHead(isType: false)
  var lhs = sub(head)
  var buf = createTokenBuf(4)
  if lhs.exprKind == AtX:
    var item = Item(n: sub(lhs), typ: c.types.autoType)
    semExpr c, buf, item, {AllowModuleSym}
    if item.typ.typeKind == TypedescT:
      buf.shrink 0
      result.isType = true
      result.typ = semConstrInvoke(c, buf, lhs, result.open)
  else:
    var item = Item(n: lhs, typ: c.types.autoType)
    semExpr c, buf, item, {AllowModuleSym}
    if item.typ.typeKind == TypedescT:
      result.isType = true
      result.typ = item.typ.childCursor

proc semQualifiedBranchHead(c: var SemContext; dest: var TokenBuf; it: var Item;
                             lhs: DotHead; info: NifLineInfo; branch: var SymId): bool =
  ## The head `T.Branch` of `T.Branch(field: value, ...)`, whose `T`, checked
  ## as `lhs`, is a type: the sum type, an alias of it or an instance of it.
  ## `T` may write `_` for a type argument the fields determine, as `Ok(v: 5)`
  ## does for `T` of `Res[T, E]`. Sets `it.typ` and `branch` and moves `it.n`
  ## to the fields; on an error it reports it to `dest` and answers false.
  result = false
  var parts = sub(it.n)
  skip parts
  let branchName = takeIdent(parts)
  skip it.n
  if lhs.typ.typeKind == ErrT:
    dest.addSubtree lhs.typ
    return
  if not findSumTypeInfo(lhs.typ).valid:
    c.buildErr dest, info, "`" & pool.strings[branchName] & "` is a branch of a sum type, but the type before the dot is not one"
    return
  branch = findSumTypeBranch(lhs.typ, branchName)
  if branch == SymId(0):
    c.buildErr dest, info, "undeclared sum type branch: " & pool.strings[branchName]
    return
  if lhs.open.head != SymId(0):
    let inferred = inferOpenSumType(c, dest, branch, lhs.open, it.n, info)
    result = inferred != default(TypeCursor)
    if result: it.typ = inferred
  else:
    it.typ = lhs.typ
    result = true

proc semBranchHead(c: var SemContext; dest: var TokenBuf; it: var Item;
                    expected: TypeCursor; info: NifLineInfo; branch: var SymId): bool =
  ## The head `Branch` of `Branch(field: value, ...)`. The type is the one the
  ## context expects, else it is inferred from the fields. Sets `it.typ` and
  ## `branch` and moves `it.n` to the fields; on an error it reports it to
  ## `dest` and answers false. A symbol is the branch of `T.Branch(...)`,
  ## whose call passes `T` as `expected`.
  if it.n.isSymbol:
    branch = it.n.symId
    inc it.n
    it.typ = expected
    return true
  let branchName = it.n.strId
  inc it.n
  if expected.typeKind != AutoT:
    # Of equally named branches, the expected sum type's one. Another sum
    # type's branch is reported as the `kind` that does not fit:
    let sumInfo = findSumTypeInfo(expected)
    if sumInfo.valid:
      branch = findOneofEfld(c, branchName, sumInfo.discrimType.symId)
    if branch == SymId(0):
      branch = findOneofEfld(c, branchName)
    it.typ = expected
    return true
  branch = findOneofEfld(c, branchName)
  var inferred = initTable[SymId, Cursor]()
  var clash = FieldClash()
  let typ = inferSumTypeFromFields(c, dest, branch, it.n, info, inferred, clash)
  result = typ != default(TypeCursor)
  if result:
    it.typ = typ
  else:
    c.buildErr dest, info, "cannot infer generic type for sum type constructor"

func asksForNil(typ: TypeCursor): bool =
  ## Whether a destination type spells `nil T`, i.e. asks to be handed the `nil`
  ## an allocation answers with rather than the panic. Shaped like
  ## `contracts_fir.markedAs` and for its reason: the value-passing wrappers do
  ## not change a value's nilability, only how it is passed, and `system.new`
  ## reaches here as `out T`.
  var t = typ
  while t.typeKind in {SinkT, MutT, LentT, OutT, OwnedT}:
    inc t
  if t.typeKind != RefT: return false
  var marker = t.childCursor
  skip marker # the element type
  result = marker.hasMore and marker.substructureKind == NilU

proc nilableAllocResult(c: var SemContext; typ, expected: TypeCursor;
                        info: NifLineInfo): TypeCursor =
  ## An allocation panics on out-of-memory (`doc/internals/failure_modes.md`)
  ## unless the destination asked to be handed the `nil` instead by declaring
  ## itself `nil T`. Stamping the marker onto the constructed type here is what
  ## carries that request to `trNewobj`, which reads it off the `newobj`'s type to
  ## choose between panicking and guarding its stores, and to `wantNotNilDeref`,
  ## which then makes every dereference narrow.
  ##
  ## `.raises` overrides an explicit `nil` destination for now: tier 1 maps the
  ## failure to `ErrorCode.OutOfMemError` and raises it, so the body may go on
  ## treating the result as not-nil. A `lenientnils` module needs nothing here --
  ## its `ref` is already `unchecked`, which `trNewobj` reads the same way as
  ## `nil` and the prover reads as "do not ask" -- so the consequences stay the
  ## programmer's without this site knowing about the feature.
  result = typ
  if typ.typeKind != RefT: return
  if c.routine.pragmas.contains(RaisesP) or CanRaiseFeature in c.features: return
  if not asksForNil(expected): return
  var marker = typ.childCursor
  skip marker # the element type
  if not (marker.hasMore and marker.substructureKind == NotnilU): return

  var buf = createTokenBuf(8)
  buf.addParLe(RefT, info)
  var ch = typ.childCursor
  takeTree buf, ch # the element type
  while ch.hasMore:
    # keep whatever else the type carries, minus the marker being replaced
    if ch.substructureKind in {NotnilU, NilU, UncheckedU}: skip ch
    else: takeTree buf, ch
  buf.addParPair(NilU, info)
  buf.addParRi()
  result = typeToCursor(c, buf, 0)

proc ownedAllocResult(c: var SemContext; typ: TypeCursor; info: NifLineInfo): TypeCursor =
  ## RFC #575: under `.feature: "ownedRefs"` an object construction yields the
  ## owning edge to the new cell.
  result = typ
  if OwnedRefsFeature notin c.features or typ.typeKind != RefT: return
  var buf = createTokenBuf(8)
  buf.addParLe(OwnedT, info)
  buf.addSubtree typ
  buf.addParRi()
  result = typeToCursor(c, buf, 0)

proc setBranchField(c: var SemContext; dest, fieldBuf: var TokenBuf;
                     setFieldPositions: var Table[SymId, int]; decl: TypeDecl;
                     bindings: Table[SymId, Cursor]; branch: SymId; info: NifLineInfo) =
  ## A sum type constructor's first field: `kind` is its branch.
  let kindField = findObjFieldConsiderVis(c, decl, pool.strings.getOrIncl("`kind"),
                                          bindings, info, bypassVis = true)
  if kindField.level < 0:
    c.buildErr dest, info, "`" & pool.strings[symToIdent(branch)] & "` is a branch of a sum type, but the constructed type is not one"
    return
  setFieldPositions[kindField.sym] = fieldBuf.len
  fieldBuf.addParLe(KvU, info)
  fieldBuf.addSymUse(kindField.sym, info)
  var valBuf = createTokenBuf(1)
  valBuf.addSymUse(branch, info)
  var val = Item(n: cursorAt(valBuf, 0), typ: kindField.typ)
  semExpr c, fieldBuf, val
  if kindField.level > 0:
    fieldBuf.addIntLit(kindField.level, info)
  fieldBuf.addParRi()

proc semObjConstr(c: var SemContext; dest: var TokenBuf, it: var Item) =
  ## `T(field: value, ...)`, and a sum type's `Branch(field: value, ...)` and
  ## `T.Branch(field: value, ...)`, which set the `kind` field to `Branch`.
  ## The parser makes every `x(a: b, ...)` one of these. `T` may write `_`
  ## for a type argument that the fields determine.
  let exprStart = dest.len
  let expected = it.typ
  let info = it.n.info
  let oconstrStart = it.n
  it.n = sub(it.n)
  let headInfo = it.n.info
  var branch = SymId(0)
  var open = OpenInvoke()
  if (it.n.isIdent and findOneofEfld(c, it.n.strId) != SymId(0)) or
      (it.n.isSymbol and isAnumEfld(it.n.symId)):
    if not semBranchHead(c, dest, it, expected, info, branch):
      it.n = oconstrStart; skip it.n
      return
  elif it.n.exprKind == DotX and (let lhs = semDotHeadLhs(c, it.n); lhs.isType):
    # `T.Branch(...)`; a `module.T(...)` has a module on the left:
    if not semQualifiedBranchHead(c, dest, it, lhs, info, branch):
      it.n = oconstrStart; skip it.n
      return
  else:
    # `Pair(first: 1)` and `Pair[int, _](first: 1, second: "x")` infer `Pair`'s arguments:
    it.typ =
      if it.n.exprKind == AtX: semConstrInvoke(c, dest, it.n, open)
      else: semLocalType(c, dest, it.n, InInvokeHead)
    if it.typ.typeKind == ErrT:
      # the type's own error, already in `dest`, is the diagnostic
      while it.n.hasMore: skip it.n
      it.n = oconstrStart; skip it.n
      return
    # The constructor is emitted from the interned `it.typ`, whose symbols carry
    # the line info of the type's first use; keep this use for idetools:
    var typeTokens = readonlyCursorAt(dest, exprStart)
    recordSymUses c, typeTokens
    endRead typeTokens
    dest.shrink exprStart
  var decl = default(TypeDecl)
  var objType = it.typ
  if objType.typeKind in {RefT, PtrT}:
    inc objType
  var invokeArgs = skipInvoke(objType)
  var typeSym = SymId(0)
  if objType.isSymbol:
    typeSym = objType.symId
    if not fieldDefaultsTyped(c, dest, typeSym, info):
      while it.n.hasMore: skip it.n
      it.n = oconstrStart; skip it.n
      return
    decl = getTypeSection(typeSym)
    if decl.kind != TypeY:
      # includes typevar case
      c.buildErr dest, info, "expected type for object constructor"
      while it.n.hasMore: skip it.n
      it.n = oconstrStart; skip it.n
      return
    objType = decl.objBody
    if objType.typeKind != ObjectT:
      c.buildErr dest, info, "expected object type for object constructor"
      while it.n.hasMore: skip it.n
      it.n = oconstrStart; skip it.n
      return
  else:
    c.buildErr dest, info, "expected type symbol for object constructor"
    while it.n.hasMore: skip it.n
    it.n = oconstrStart; skip it.n
    return
  if decl.isGeneric and invokeArgs == default(Cursor):
    # Generic object without explicit type params — infer from field values:
    let inferred = inferObjTypeFromFields(c, typeSym, decl, it.n, info,
                                          seedFromWritten(open, decl.typevars))
    if inferred == default(TypeCursor):
      c.buildErr dest, info, "cannot infer generic type for object constructor"
      while it.n.hasMore: skip it.n
      it.n = oconstrStart; skip it.n
      return
    it.typ = inferred
    objType = it.typ
    if objType.typeKind in {RefT, PtrT}:
      inc objType
    invokeArgs = skipInvoke(objType)
    if objType.isSymbol:
      decl = getTypeSection(objType.symId)
      objType = decl.objBody
  # build bindings for invoked object type to get proper types for fields:
  let bindings = bindInvokeArgs(decl, invokeArgs)
  var fieldBuf = createTokenBuf(16)
  var setFieldPositions = initTable[SymId, int]()
  if branch != SymId(0):
    setBranchField(c, dest, fieldBuf, setFieldPositions, decl, bindings, branch, headInfo)
  while it.n.hasMore:
    if it.n.substructureKind != KvU:
      let msg = if branch != SymId(0): "sum type constructor requires named arguments"
                else: "expected key/value pair in object constructor"
      c.buildErr dest, it.n.info, msg
      skip it.n
    else:
      let fieldStart = fieldBuf.len
      fieldBuf.addParLe(it.n.cursorTagId, it.n.info)
      let kvStart = it.n
      it.n = sub(it.n)
      let fieldInfo = it.n.info
      let fieldNameCursor = it.n
      let fieldName = takeIdent(it.n)
      if fieldName == StrId(0):
        c.buildErr dest, fieldInfo, "identifier expected for object field"
        while it.n.hasMore: skip it.n
      else:
        # A field is never a free-standing global symbol: it lives in its owning
        # object type's scope. Always resolve it by name against `decl` (the type
        # being constructed) rather than trusting a carried field sym via
        # `tryLoadSym` — a carried sym can be stale (e.g. an earlier instantiation
        # numbered the field differently than the canonical decl). A key that is
        # the very field found by name means a prior semcheck pass already
        # validated visibility and stored the inheritance level, so bypass the
        # visibility check in that case. Any other Symbol key (a proc or local
        # of the same name, bound by a template or macro) is only a name (#339).
        var field = findObjFieldConsiderVis(c, decl, fieldName, bindings, fieldInfo,
                                            bypassVis = fieldNameCursor.isSymbol)
        let hasFieldSym = fieldNameCursor.isSymbol and field.level >= 0 and
                          fieldNameCursor.symId == field.sym
        if fieldNameCursor.isSymbol and not hasFieldSym:
          field = findObjFieldConsiderVis(c, decl, fieldName, bindings, fieldInfo)
        if field.level >= 0:
          if field.sym in setFieldPositions:
            c.buildErr dest, fieldInfo, "field already set: " & pool.strings[fieldName]
            skip it.n
          else:
            setFieldPositions[field.sym] = fieldStart
            # Store the resolved field symbol even while the object type is
            # still generic. Field names are object-scoped and `subs` leaves
            # field `SymbolDef`s untouched across instantiation, so the sym
            # stays valid; keeping an `Ident` here instead would drop the
            # "already validated" evidence that `hasFieldSym` reads.
            fieldBuf.addSymUse(field.sym, fieldInfo)
            # maybe add inheritance depth too somehow?
            var val = Item(n: it.n, typ: field.typ)
            semExpr c, fieldBuf, val
            it.n = val.n
        else:
          c.buildErr dest, fieldInfo, "undeclared field: '" & pool.strings[fieldName] & "' for type " & typeToString(it.typ)
          skip it.n
        if it.n.hasMore:
          # inheritance level, reuse if field already has a sym, otherwise set a new one
          if hasFieldSym:
            takeTree fieldBuf, it.n
          else:
            skip it.n
        if not hasFieldSym and field.level > 0:
          # add inheritance level
          fieldBuf.addIntLit(field.level, fieldInfo)
      fieldBuf.addParRi()
      it.n = kvStart; skip it.n
  it.n = oconstrStart; skip it.n
  var setFields = initTable[SymId, Cursor]()
  for field, pos in setFieldPositions:
    setFields[field] = cursorAt(fieldBuf, pos)
  # `buildDefaultObjConstr` emits a `newobj` exactly when the type is a `ref`, so
  # testing the type here is testing "does this allocate". The source node is an
  # `oconstr` either way.
  it.typ = nilableAllocResult(c, it.typ, expected, info)
  buildDefaultObjConstr(c, dest, it.typ, setFields, info, bindings)
  it.typ = ownedAllocResult(c, it.typ, info)
  commonType c, dest, it, exprStart, expected

proc semObjDefault(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let exprStart = dest.len
  let expected = it.typ
  let info = it.n.info
  copyInto dest, it.n:
    it.typ = semLocalType(c, dest, it.n)
  # a type parameter: the expansion waits for the instantiation, as in `semLow`
  if not containsGenericParams(it.typ):
    dest.shrink exprStart
    buildDefaultObjConstr(c, dest, it.typ, initTable[SymId, Cursor](), info)
  commonType c, dest, it, exprStart, expected

proc semNewref(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let exprStart = dest.len
  let expected = it.typ
  let info = it.n.info
  takeInto dest, it.n:
    let beforeTypeArg = dest.len
    it.typ = semLocalType(c, dest, it.n)
    dest.shrink beforeTypeArg
    if it.typ.typeKind == TypedescT:
      inc it.typ
    if it.typ.typeKind == OwnedT:
      # fresh, so it may initialize the owned location (RFC #575):
      inc it.typ
    it.typ = nilableAllocResult(c, it.typ, expected, info)
    dest.addSubtree it.typ
    assert it.typ.typeKind == RefT
    let typeForDefault = it.typ.childCursor
    callDefault c, dest, typeForDefault, info
    skip it.n # type
    if it.n.hasMore:
      skip it.n # existing `default(T)` call
  commonType c, dest, it, exprStart, expected

proc buildDefaultTuple(c: var SemContext; dest: var TokenBuf; typ: Cursor; info: NifLineInfo) =
  if typ.typeKind == TypekindT:
    # the type class `tuple` has no value
    c.buildErr dest, info, "cannot build default value for type class: " & $typ.childCursor.typeKind
    return
  dest.addParLe(TupconstrX, info)
  dest.addSubtree typ
  var currentField = typ
  currentField = sub(currentField) # skip tuple tag
  while currentField.hasMore:
    let field = getTupleFieldType(currentField)
    callDefault c, dest, field, info
    skip currentField
  dest.addParRi()

proc semTupleDefault(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let exprStart = dest.len
  let expected = it.typ
  let info = it.n.info
  copyInto dest, it.n:
    it.typ = semLocalType(c, dest, it.n)
  # a type parameter: the expansion waits for the instantiation
  if not containsGenericParams(it.typ):
    dest.shrink exprStart
    buildDefaultTuple(c, dest, it.typ, info)
  commonType c, dest, it, exprStart, expected

proc buildDefaultDistinct(c: var SemContext; dest: var TokenBuf; typ: Cursor; info: NifLineInfo) =
  if typ.typeKind == TypekindT:
    # the type class `distinct` has no value
    c.buildErr dest, info, "cannot build default value for type class: " & $typ.childCursor.typeKind
    return
  var isDistinct = false
  let srcBase = distinctBase(typ, isDistinct)
  dest.addParLe(DconvX, info)
  dest.addSubtree typ
  callDefault c, dest, srcBase, info
  dest.addParRi()

proc semDefaultDistinct(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let exprStart = dest.len
  let expected = it.typ
  let info = it.n.info
  copyInto dest, it.n:
    it.typ = semLocalType(c, dest, it.n)
  # a type parameter: the expansion waits for the instantiation
  if not containsGenericParams(it.typ):
    dest.shrink exprStart
    buildDefaultDistinct(c, dest, it.typ, info)
  commonType c, dest, it, exprStart, expected

proc semTupAt(c: var SemContext; dest: var TokenBuf; it: var Item) =
  # has already been semchecked but we do it again:
  let exprStart = dest.len
  let expected = it.typ
  dest.addParLe(it.n.cursorTagId, it.n.info)
  let tupatStart = it.n
  it.n = sub(it.n)
  var tup = Item(n: it.n, typ: c.types.autoType)
  let tupInfo = tup.n.info
  semExpr c, dest, tup
  let tupleType = skipModifier(tup.typ)
  if tupleType.typeKind != TupleT:
    if tupleType.isSymbol and getTypeSection(tupleType.symId).kind == TypevarY:
      # for `T: tuple`
      var index = Item(n: tup.n, typ: c.types.autoType)
      semExpr c, dest, index
      it.n = index.n
      dest.addParRi(it.n.endInfo)
      it.n = tupatStart; skip it.n
      it.typ = c.types.untypedType
    else:
      let msg = "expected tuple but got: " & typeToString(tupleType)
      dest.shrink exprStart # the open tag and the operand
      c.buildErr dest, tupInfo, msg
      it.n = tupatStart; skip it.n
    return
  var idx = tup.n
  let idxStart = dest.len
  let idxInfo = idx.info
  semConstIntExpr c, dest, idx, c.phase
  var idxValue = evalOrdinal(c, cursorAt(dest, idxStart))
  it.n = idx
  let zero = createXint(0'i64)
  if idxValue.isNaN or idxValue < zero:
    c.buildErrAt dest, idxStart, "must be a constant expression >= 0"
    dest.addParRi(it.n.endInfo)
    it.n = tupatStart; skip it.n
  else:
    it.typ = tupleType
    it.typ = sub(it.typ)
    # navigate to the proper type within the tuple type:
    let one = createXint(1'i64)
    while true:
      if not it.typ.hasMore:
        shrink dest, idxStart
        c.buildErr dest, idxInfo, "tuple index too large"
        break
      if idxValue > zero:
        skip it.typ
        idxValue = idxValue - one
      else:
        break
    if it.typ.hasMore:
      it.typ = getTupleFieldType(it.typ)
    dest.addParRi(it.n.endInfo)
    it.n = tupatStart; skip it.n
    commonType c, dest, it, exprStart, expected

proc collectExplicitInstMatches(c: var SemContext; dest: var TokenBuf; syms: Cursor;
                                args: Cursor; matches: var int; addrMatches: var int;
                                addrMatch: var Match; noAddrSym: var SymId;
                                errMsg: var string; errInfo: var NifLineInfo) =
  ## Walks a symchoice tree (or a bare symbol), adding every sym whose
  ## typevars match `args` to `dest`. Of the matches only the ones with an
  ## address can be instantiated: `addrMatch` is the last of them, `noAddrSym`
  ## a template, macro or magic among the others. Malformed content is
  ## reported via `errMsg`/`errInfo` (empty `errMsg` means success).
  var syms = syms
  case syms.kind
  of Symbol:
    let sym = syms.symId
    let routine = getProcDecl(sym)
    let candidate = FnCandidate(kind: routine.kind, sym: sym, typ: routine.params)
    var m = createMatch(addr c)
    m.fn = candidate
    matchTypevars m, candidate, args
    buildTypeArgs(m)
    if not m.err:
      # match
      dest.addSymUse(sym, syms.info)
      inc matches
      if routine.hasNoAddress:
        noAddrSym = sym
      else:
        inc addrMatches
        addrMatch = m
  of TagLit:
    if syms.exprKind in {CchoiceX, OchoiceX}:
      syms.loopInto:
        collectExplicitInstMatches(c, dest, syms, args, matches, addrMatches,
                                   addrMatch, noAddrSym, errMsg, errInfo)
        if errMsg.len > 0: return
        skip syms
    else:
      errMsg = "invalid tag in symchoice: " & globalTags.tags[syms.cursorTagId]
      errInfo = syms.info
  else:
    errMsg = "invalid token in symchoice: " & $syms.kind
    errInfo = syms.info

proc tryExplicitRoutineInst(c: var SemContext; dest: var TokenBuf; syms: Cursor; it: var Item;
                            atStart: Cursor): bool =
  result = false
  let info = syms.info
  let exprStart = dest.len
  # build symchoice first so we can directly add the matching syms:
  dest.addParLe(AtX, info)
  dest.addParLe(CchoiceX, info)
  var argBuf = createTokenBuf(16)
  swap dest, argBuf
  var argRead = it.n
  while argRead.hasMore:
    semLocalTypeImpl c, dest, argRead, AllowValues
  # no end sentinel needed: `matchTypevars` walks the flat fragment
  # hasMore-bounded (a classic physical ParRi would assert in closeTag)
  argRead = atStart; skip argRead # close of the (at ...) scope entered by the caller
  swap dest, argBuf
  # XXX investigate this further, seems odd and prevents us from eliminating the swaps:
  let args = cursorAt(argBuf, 0)
  var matches = 0
  var addrMatches = 0
  var addrMatch = createMatch(addr c)
  var noAddrSym = SymId(0)
  var errMsg = ""
  var errInfo = info
  collectExplicitInstMatches(c, dest, syms, args, matches, addrMatches,
                             addrMatch, noAddrSym, errMsg, errInfo)
  if errMsg.len > 0:
    dest.shrink exprStart
    c.buildErr dest, errInfo, errMsg
    return
  dest.addParRi() # close symchoice
  if matches == 0:
    dest.shrink exprStart
    result = false
  elif addrMatches == 1 and c.inGenericDefinition == 0:
    # can instantiate single match; a template, macro or magic is no value
    dest.shrink exprStart
    let inst = c.requestRoutineInstance(addrMatch.fn.sym, addrMatch.typeArgs, addrMatch.inferred, info)
    dest.addSymUse(inst.targetSym, info)
    it.typ = inst.procType
    it.kind = addrMatch.fn.kind
    it.n = argRead
    result = true
  elif c.inGenericDefinition == 0:
    # a call takes another path (`semCall`): this is a value, and no
    # routine or more than one can be it
    dest.shrink exprStart
    if addrMatches == 0:
      mustBeCalled c, dest, info, getProcDecl(noAddrSym), noAddrSym
    else:
      c.buildErr dest, info, "ambiguous identifier"
    it.typ = c.types.autoType
    it.n = argRead
    result = true
  else:
    # in a generic definition, leave as subscript of symchoice
    dest.add argBuf
    dest.addParRi() # close the `(at` (classic argBuf ended in a sentinel ParRi
                    # that doubled as this close)
    it.n = argRead
    result = true

func isSinglePar(n: Cursor): bool =
  var n = n
  n = sub(n)
  result = not n.hasMore

proc tryBuiltinSubscript(c: var SemContext; dest: var TokenBuf; it: var Item; lhs: Item;
                         atStart: Cursor): bool =
  # it.n is after lhs, at args; `atStart` is the head of the (at ...) node
  # captured by the caller — its close is consumed here iff the result is true
  result = false
  if (lhs.n.isSymbol and lhs.kind == TypeY and
        isGeneric(getTypeSection(lhs.n.symId))) or
      (lhs.n.typeKind in InvocableTypeMagics and isSinglePar(lhs.n)):
    # lhs is a generic type symbol, this is a generic invocation
    # treat it as a type expression to call semInvoke
    var typeExpr = createTokenBuf(16)
    typeExpr.addParLe(AtX, lhs.n.info)
    typeExpr.addSubtree lhs.n
    while it.n.hasMore:
      takeTree typeExpr, it.n
    it.n = atStart; skip it.n
    typeExpr.addParRi()
    var typeItem = Item(n: beginRead(typeExpr), typ: it.typ)
    semLocalTypeExpr c, dest, typeItem
    it.typ = typeItem.typ
    return true
  var maybeRoutine = lhs.n
  if maybeRoutine.exprKind in {OchoiceX, CchoiceX}:
    inc maybeRoutine
  # `p[]` has no generic arguments: it is not an explicit instantiation
  # but a call of `[]` that reports the type mismatch (#3465)
  if maybeRoutine.isSymbol and it.n.hasMore:
    let res = tryLoadSym(maybeRoutine.symId)
    if res.status == LacksNothing and isRoutine(res.decl.symKind):
      # check for explicit generic routine instantiation
      result = tryExplicitRoutineInst(c, dest, lhs.n, it, atStart)
      if result: return

proc semBuiltinSubscript(c: var SemContext; dest: var TokenBuf; it: var Item; lhs: Item;
                         atStart: Cursor) =
  # it.n is after lhs, at args
  if tryBuiltinSubscript(c, dest, it, lhs, atStart):
    return

  # build call:
  var callBuf = createTokenBuf(16)
  callBuf.addParLe(CallX, lhs.n.info)
  callBuf.addIdent(pool.strings.getOrIncl("[]"), lhs.n.info)
  callBuf.addSubtree lhs.n
  while it.n.hasMore:
    callBuf.takeTree it.n
  callBuf.addParRi()
  it.n = atStart; skip it.n # close of the (at ...) scope entered by the caller
  var call = Item(n: cursorAt(callBuf, 0), typ: it.typ)
  semCall c, dest, call, {}, SubscriptCall
  it.typ = call.typ

proc semPluginCall(c: var SemContext; dest: var TokenBuf; it: var Item) =
  ## A deferred plugin call, parked by `deferPluginCall`. Its arguments have
  ## been substituted by now, so drive the plugin again through the ordinary
  ## call path; a plugin that still cannot answer parks it here once more.
  let info = it.n.info
  var callBuf = pluginCallToCall(it.n, info)
  var call = Item(n: cursorAt(callBuf, 0), typ: it.typ)
  semCall c, dest, call, {}
  it.typ = call.typ

proc semSubscript(c: var SemContext; dest: var TokenBuf; it: var Item) =
  var n = it.n
  let atStart = n
  n = sub(n) # skip tag; the close is consumed inside
             # semBuiltinSubscript
  var lhsBuf = createTokenBuf(4)
  var lhs = Item(n: n, typ: c.types.autoType)
  semExpr c, lhsBuf, lhs, {KeepMagics}
  it.n = lhs.n
  lhs.n = cursorAt(lhsBuf, 0)
  if lhs.n.isTagLit and lhs.n.cursorTagId == nifpools.ErrT:
    # The operand is the expression that is wrong, so its diagnostic is the one
    # to report; a subscript on top of it means nothing. The whole `(at …)`
    # becomes that one error node, which keeps the enclosing node's arity.
    # This used to copy the unchecked `(at …)` through instead (#2191): the
    # operand's error vanished, and outside a generic body nothing re-checked
    # the tree — `outp = f(1)[0]` reached `derefs` untyped and crashed there
    # ("callee type not params") without a word about `f(1)`.
    dest.addSubtree lhs.n
    it.n = atStart
    skip it.n
    it.typ = c.types.autoType
  else:
    semBuiltinSubscript(c, dest, it, lhs, atStart)

proc semCurlyat(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let info = it.n.info
  var lhsBuf = createTokenBuf(4)
  var callBuf = createTokenBuf(16)
  it.n.into: # tag
    var lhs = Item(n: it.n, typ: c.types.autoType)
    semExpr c, lhsBuf, lhs, {KeepMagics}
    it.n = lhs.n
    lhs.n = cursorAt(lhsBuf, 0)

    # `{}` has no builtin meaning; always rewrite to a call to `{}`:
    callBuf.addParLe(CallX, info)
    callBuf.addIdent(pool.strings.getOrIncl("{}"), info)
    callBuf.addSubtree lhs.n
    while it.n.hasMore:
      callBuf.takeTree it.n
    callBuf.addParRi()
  var call = Item(n: cursorAt(callBuf, 0), typ: it.typ)
  semCall c, dest, call, {}, CurlyatCall
  it.typ = call.typ

proc semTypedAt(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let beforeExpr = dest.len
  let expected = it.typ
  takeInto dest, it.n:
    let lhsInfo = it.n.info
    var lhs = Item(n: it.n, typ: c.types.autoType)
    semExpr c, dest, lhs
    it.n = lhs.n
    var index = Item(n: it.n, typ: c.types.autoType)
    semExpr c, dest, index
    it.n = index.n
    var typ = skipModifier(lhs.typ)
    if typ.typeKind == PtrT:
      inc typ
    case typ.typeKind
    of ArrayT:
      it.typ = typ
      inc it.typ
      # add array index information to the `ArratX` magic for easy
      # code generation of index checking:
      var t = it.typ # at element type
      skip t # now at the index type
      if t.typeKind == RangetypeT:
        inc t # tag
        skip t # skip base type
        let first = t
        skip t # now at last
        dest.addSubtree t
        var isZero: bool
        case first.kind
        of IntLit:
          isZero = first.intVal == 0
        of UIntLit:
          isZero = first.uintVal == 0
        else:
          isZero = true
        if not isZero:
          dest.addSubtree first
    of UarrayT:
      it.typ = typ
      inc it.typ
    of CstringT:
      it.typ = c.types.charType
    of SetT:
      it.typ = c.types.uint8Type
    of NoType, ErrT, AtT, AndT, OrT, NotT, ProcT, FuncT, IteratorT, ConverterT, MethodT, MacroT,
       TemplateT, ObjectT, EnumT, ProctypeT, IT, UT, FT, CT, BoolT, VoidT, PtrT, VarargsT,
       StaticT, TupleT, ClosureTupleT, OnumT, AnumT, RefT, MutT, OutT, LentT, SinkT, OwnedT, NiltT, ConceptT,
       DistinctT, ItertypeT, RangetypeT, AutoT, SymkindT, TypekindT, TypedescT, UntypedT, TypedT,
       PointerT, OrdinalT, PluginCallT:
      c.buildErr dest, lhsInfo, "invalid lhs type for typed index: " & typeToString(typ)
    # Skip the index type information in case we re-semcheck this node: a
    # generic body's `array` index may instantiate to a different lhs type,
    # so this must happen regardless of the branch taken above.
    while it.n.hasMore:
      skip it.n
  commonType c, dest, it, beforeExpr, expected

proc semConv(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let beforeExpr = dest.len
  let info = it.n.info
  var destType = default(TypeCursor)
  takeInto dest, it.n:
    destType = semLocalType(c, dest, it.n)
    var arg = Item(n: it.n, typ: c.types.autoType)
    var argBuf = createTokenBuf(16)
    semExpr c, argBuf, arg, {KeepChoices} # semConvArg narrows a choice
    it.n = arg.n
    arg.n = cursorAt(argBuf, 0)
    semConvArg(c, dest, destType, arg, info, beforeExpr)
  let expected = it.typ
  it.typ = destType
  commonType c, dest, it, beforeExpr, expected

proc closureProcType(c: var SemContext; typ: TypeCursor): TypeCursor =
  ## `typ` with `.closure` added — the type of a `(toClosure X)` node. Mirrors
  ## exactly what `typenav.getTypeImpl` computes for that node on the hexer
  ## side, so frontend and backend agree on what the wrapper is worth.
  var t = typ
  let kind = t.typeKind
  if kind notin {ProctypeT, ItertypeT}: return typ
  var buf = createTokenBuf(16)
  buf.addParLe kind, t.info
  t.into:
    buf.takeTree t          # nilability
    buf.takeTree t          # params
    buf.takeTree t          # return type
    # pragmas: keep whatever is there and append `(closure)`
    buf.addParLe PragmasU, t.info
    if t.isDotToken:
      inc t
    else:
      t.into:
        while t.hasMore: buf.takeTree t
    buf.addParPair ClosureP
    buf.addParRi()
  buf.addParRi()
  result = typeToCursor(c, buf, 0)

proc semToClosure(c: var SemContext; dest: var TokenBuf; it: var Item) =
  ## `(toClosure X)` is produced by `sigmatch.procTypeMatch` when a `nimcall`
  ## routine is passed to a `.closure.` formal; `lambdalifting` lowers it later.
  ## The frontend re-sems its own output — generic instantiation, template
  ## expansion and `const` evaluation all run `semExpr` over an already-sem'd
  ## tree — so it has to be able to sem this node instead of `bug`ging out
  ## (issues #2143, #2175, #2176, #2177).
  ##
  ## Reporting the closure-ified type is the load-bearing part: the wrapped
  ## argument gets re-matched against the same `.closure.` formal, and only a
  ## type that already says `.closure.` stops `procTypeMatch` from wrapping the
  ## wrapper. That keeps the single wrap site in the matcher, which is the one
  ## place that sees every formal — including varargs elements.
  let expected = it.typ
  let before = dest.len
  var inner = Item(n: default(Cursor), typ: c.types.autoType)
  takeInto dest, it.n:
    inner.n = it.n
    semExpr c, dest, inner
    it.n = inner.n
  it.typ = closureProcType(c, inner.typ)
  if classifyType(c, expected) notin {AutoT, VoidT, NoType, ErrT}:
    commonType c, dest, it, before, expected

proc semDconv(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let beforeExpr = dest.len
  let info = it.n.info
  var destType = default(TypeCursor)
  takeInto dest, it.n:
    destType = semLocalType(c, dest, it.n)
    var x = Item(n: it.n, typ: c.types.autoType)
    let beforeArg = dest.len
    semExpr c, dest, x
    it.n = x.n

    var isDistinct = false
    let destBase = distinctBase(destType, isDistinct)
    let srcBase = distinctBase(x.typ, isDistinct)
    if not isDistinct and not sameTrees(destBase, srcBase):
      shrink dest, beforeExpr
      c.buildErr dest, info, "`dconv` operation only valid for type conversions involving `distinct` types"
    else:
      var arg = Item(n: cursorAt(dest, beforeArg), typ: srcBase)
      var m = createMatch(addr c)
      typematch m, destBase, arg
      if m.err:
        when defined(debug):
          shrink dest, beforeExpr
          dest.addErrorMsg m
        else:
          c.typeMismatch dest,info, x.typ, destType
      else:
        # distinct type conversions can also involve conversions
        # between different integer sizes or object types and then
        # `m.args` contains these so use them here:
        shrink dest, beforeArg
        dest.add m.args
    it.n = x.n
  let expected = it.typ
  it.typ = destType
  commonType c, dest, it, beforeExpr, expected

func whichPass(c: SemContext): PassKind =
  result = if c.phase == SemcheckSignatures: checkSignatures else: checkBody

template toplevelGuard(c: var SemContext; body: untyped) =
  if c.phase == SemcheckBodies:
    body
  else:
    dest.takeTree it.n

template localSigGuard(c: var SemContext; body: untyped) =
  ## Toplevel let/var are processed in the body phase as before. In the
  ## signature phase they are still deferred (copied verbatim), but each is
  ## also recorded by name so that a later signature-phase `when` condition
  ## referencing it can drive just its signature on demand (see `semIdentImpl`
  ## / `resolveDeferredLocal`, nim-lang/nimony#1974). Whether a recorded decl
  ## is *actually* resolvable early is decided at resolve time by a linear
  ## scan of its type (`typeSymsAvailable`), not by any syntactic gate here.
  ## Recording is side-effect-free for modules without such a `when`, so their
  ## body-phase output is unchanged.
  if c.phase == SemcheckBodies:
    body
  else:
    if c.phase == SemcheckSignatures:
      recordDeferredLocal(c, it.n)
    dest.takeTree it.n

template procGuard(c: var SemContext; body: untyped) =
  if c.phase in {SemcheckSignatures, SemcheckBodies}:
    body
  else:
    dest.takeTree it.n

template constGuard(c: var SemContext; body: untyped) =
  if c.phase in {SemcheckSignatures, SemcheckBodies}:
    body
  else:
    dest.takeTree it.n

template pragmaGuard(c: var SemContext; body: untyped) =
  if c.phase in {SemcheckSignatures, SemcheckBodies}:
    body
  else:
    dest.takeTree it.n

proc semProccall(c: var SemContext; dest: var TokenBuf; it: var Item) =
  # Input: the magic's `(proccall 1 (call fn args...))` (the literal comes
  # from its declaration, see magics.nim) or this proc's own output
  # `(proccall fn args...)`, checked again in an instantiated generic body or
  # a template argument.
  var n = it.n
  inc n
  if not n.isIntLit:
    semCall c, dest, it, {}
    return
  skip n  # the magic's marker, `n` is at the checked operand
  if n.exprKind notin CallKinds - {ProccallX}:
    c.buildErr dest, it.n.info, "`procCall` expects a call of a proc or method", n
    skip it.n
    return
  let info = it.n.info
  var callBuf = createTokenBuf(16)
  it.n.into:  # skip (proccall
    skip it.n  # the magic's marker
    callBuf.addParLe(ProccallX, info)
    it.n.into:  # skip inner (call
      while it.n.hasMore:
        takeTree callBuf, it.n
    callBuf.addParRi()
  var call = Item(n: cursorAt(callBuf, 0), typ: it.typ)
  semCall c, dest, call, {}
  it.typ = call.typ

proc semTableConstructor(c: var SemContext; dest: var TokenBuf; it: var Item; flags: set[SemFlag]) =
  # we simply transform ``{key: value, key2, key3: value}`` to
  # ``[(key, value), (key2, value2), (key3, value2)]``
  let info = it.n.info
  let orig = it.n
  var arrayBuf = createTokenBuf(16)
  var singleKeys = newSeq[Cursor]()
  it.n.into:
    arrayBuf.buildTree BracketX, info:
      while it.n.hasMore:
        if it.n.substructureKind == KvU:
          let kvInfo = it.n.info
          it.n.into:
            if singleKeys.len != 0:
              var cur = it.n
              skip cur
              assert cur.hasMore
              for key in singleKeys:
                arrayBuf.buildTree TupX, key.info:
                  arrayBuf.copyTree key
                  arrayBuf.copyTree cur

              setLen(singleKeys, 0)

            arrayBuf.buildTree TupX, kvInfo:
              arrayBuf.takeTree it.n
              assert it.n.hasMore
              arrayBuf.takeTree it.n
        else:
          singleKeys.add it.n
          skip it.n

  if singleKeys.len != 0:
    c.buildErr dest, info, "illformed AST: " & asNimCode(orig)

  var item = Item(n: beginRead(arrayBuf), typ: it.typ)
  semBracket c, dest, item, flags
  it.typ = item.typ

proc semDefer(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let info = it.n.info
  if c.routine.kind == NoSym:
    buildErr c, dest, info, "defer statement not supported at top level"
    skip it.n
    it.typ = c.types.voidType
    return

  takeInto dest, it.n:
    openScope c
    semStmtBody c, dest, it.n, false
    closeScope c
  c.routine.hasDefer = true
  it.typ = c.types.voidType

proc expandSymChoice(c: var SemContext; dest: var TokenBuf; n: var Cursor) =
  let info = n.info
  takeInto dest, n:
    assert n.isSymbol
    var name = pool.symBasename(n.symId)
    var marker = initHashSet[SymId]()
    while n.hasMore:
      assert n.isSymbol
      marker.incl n.symId
      takeTree dest, n
    addSymChoiceSyms(c, dest, pool.strings.getOrIncl(name), marker, info)

proc semSymChoice(c: var SemContext; dest: var TokenBuf; it: var Item; flags: set[SemFlag] = {}) =
  let start = dest.len
  if it.n.exprKind == OchoiceX:
    # could restrict to callees
    expandSymChoice c, dest, it.n
  else:
    takeTree dest, it.n
  # resolved like an identifier's choice: by context, else ambiguous (llms#436)
  var choice = readonlyCursorAt(dest, start)
  var cand = childCursor(choice)
  let first = cand.symId
  skip cand
  let single = not cand.hasMore
  endRead cand
  endRead choice
  if single:
    let info = dest[start].info
    dest.shrink start
    dest.addSymUse(first, info)
    semExprSym c, dest, it, fetchSym(c, first), start, flags
  else:
    semExprSym c, dest, it, Sym(kind: CchoiceY), start, flags

proc semExpr*(c: var SemContext; dest: var TokenBuf; it: var Item; flags: set[SemFlag] = {}) =
  case it.n.kind
  of IntLit:
    let intType = c.types.intType
    literal c, dest, it, intType
  of UIntLit:
    let uintType = c.types.uintType
    literal c, dest, it, uintType
  of FloatLit:
    let floatType = c.types.floatType
    literal c, dest, it, floatType
  of StrLit:
    let stringType = c.types.stringType
    literal c, dest, it, stringType
  of CharLit:
    let charType = c.types.charType
    literal c, dest, it, charType
  of Ident:
    let start = dest.len
    var nearestIsUnique = false
    let s = semIdentImpl(c, dest, it.n, it.n.strId, flags, nearestIsUnique)
    semExprSym c, dest, it, s, start, flags, nearestIsUnique
    inc it.n
  of Symbol:
    let start = dest.len
    let s = fetchSym(c, it.n.symId)
    markLookedUp c, s.name
    takeTree dest, it.n
    semExprSym c, dest, it, s, start, flags
  of TagLit:
    case exprKind(it.n)
    of QuotedX:
      let start = dest.len
      var nearestIsUnique = false
      let s = semQuoted(c, dest, it.n, flags, nearestIsUnique)
      semExprSym c, dest, it, s, start, flags, nearestIsUnique
    of NoExpr:
      case stmtKind(it.n)
      of NoStmt:
        case typeKind(it.n)
        of NoType:
          buildErr c, dest, it.n.info, "expression expected; tag: " & globalTags.tags[it.n.cursorTagId]
          skip it.n
        of ErrT:
          dest.takeTree it.n
        of ObjectT, EnumT, HoleyEnumT, AnumT, DistinctT:
          if sub(it.n).hasMore:
            buildErr c, dest, it.n.info, "expression expected"
            skip it.n
          else:
            # a bare `object`/`enum`/`distinct` is a type class (`T is object`)
            semLocalTypeExpr c, dest, it
        of ConceptT, ClosureTupleT:
          buildErr c, dest, it.n.info, "expression expected"
          skip it.n
        of IntT, FloatT, CharT, BoolT, UIntT, VoidT, NiltT, AutoT, SymkindT,
            PtrT, RefT, MutT, OutT, LentT, SinkT, OwnedT, UarrayT, SetT, StaticT, TypedescT,
            TupleT, ArrayT, RangetypeT, VarargsT, UntypedT, TypedT,
            CstringT, PointerT, TypekindT, OrdinalT, RoutineTypes:
          # every valid local type expression
          semLocalTypeExpr c, dest, it
        of OrT, AndT, NotT, InvokeT, PluginCallT:
          # should be handled in respective expression kinds -- `PluginCallT`
          # shares its tag with `PluginCallX`, so it never reaches `NoExpr`
          discard
      of PragmaxS:
        semPragmaExpr c, dest, it
      of MixinS, BindS:
        # `mixin` / `bind` affect symbol resolution in untyped template/generic
        # bodies (handled in `semuntyped`). In a fully-typed context they are
        # effectively no-ops; keep the tree so later passes see the statement.
        takeTree dest, it.n
      of ImportasS, StaticstmtS, AsmS:
        buildErr c, dest, it.n.info, "unsupported statement: " & $stmtKind(it.n)
        skip it.n
      of DeferS:
        toplevelGuard c:
          semDefer c, dest, it
      of ProcS:
        procGuard c:
          semProc c, dest, it, ProcY, whichPass(c)
      of FuncS:
        procGuard c:
          semProc c, dest, it, FuncY, whichPass(c)
      of IteratorS:
        procGuard c:
          semProc c, dest, it, IteratorY, whichPass(c)
      of ConverterS:
        procGuard c:
          semProc c, dest, it, ConverterY, whichPass(c)
      of MethodS:
        procGuard c:
          semProc c, dest, it, MethodY, whichPass(c)
      of TemplateS:
        procGuard c:
          semProc c, dest, it, TemplateY, whichPass(c)
      of MacroS:
        procGuard c:
          semProc c, dest, it, MacroY, whichPass(c)
      of WhileS:
        toplevelGuard c:
          semWhile c, dest, it
      of CoroforS:
        buildErr c, dest, it.n.info, "`corofor` is a hexer-internal shape and must not appear in source"
        skip it.n
      of LabS, JmpS, AlwaysS:
        buildErr c, dest, it.n.info, "`" & $stmtKind(it.n) &
          "` is a hexer-internal shape and must not appear in source"
        skip it.n
      of VarS:
        localSigGuard c:
          semLocal c, dest, it, VarY
      of GvarS:
        localSigGuard c:
          semLocal c, dest, it, GvarY
      of TvarS:
        localSigGuard c:
          semLocal c, dest, it, TvarY
      of LetS:
        localSigGuard c:
          semLocal c, dest, it, LetY
      of GletS:
        localSigGuard c:
          semLocal c, dest, it, GletY
      of TletS:
        localSigGuard c:
          semLocal c, dest, it, TletY
      of CursorS:
        toplevelGuard c:
          semLocal c, dest, it, CursorY
      of PatternvarS:
        toplevelGuard c:
          semLocal c, dest, it, PatternvarY
      of ResultS:
        toplevelGuard c:
          semLocal c, dest, it, ResultY
      of ConstS:
        constGuard c:
          semLocal c, dest, it, ConstY
      of UnpackdeclS:
        semUnpackDecl c, dest, it
      of StmtsS: semStmtsExpr c, dest, it, false
      of ScopeS: semStmtsExpr c, dest, it, true
      of BreakS:
        toplevelGuard c:
          semBreak c, dest, it
      of ContinueS:
        toplevelGuard c:
          semContinue c, dest, it
      of CallKindsS:
        toplevelGuard c:
          semCall c, dest, it, flags
      of IncludeS: semInclude c, dest, it
      of ImportS: semImport c, dest, it
      of ImportexceptS: semImportExcept c, dest, it
      of FromimportS: semFromImport c, dest, it
      of ExportS: semExport c, dest, it
      of ExportexceptS: semExportExcept c, dest, it
      of AsgnS:
        toplevelGuard c:
          semAsgn c, dest, it
      of DiscardS:
        toplevelGuard c:
          semDiscard c, dest, it
      of IfS:
        toplevelGuard c:
          semIf c, dest, it
      of WhenS:
        semWhen c, dest, it
      of RetS:
        toplevelGuard c:
          semReturn c, dest, it
      of YldS:
        toplevelGuard c:
          semYield c, dest, it
      of TypeS:
        let info = it.n.info
        # Only a section that was not declared yet: its name is still an
        # identifier, or a fresh symbol of an instance (`renameAhead` named
        # its definitions before their uses) or an expansion.
        if c.phase == SemcheckBodies and
            (it.n.childCursor.kind != SymbolDef or it.n.childCursor.symId in c.freshSyms):
          semTypeSectionPhases c, dest, it.n
        elif c.phase == SemcheckBodies and c.inGenericDefinition > 0:
          let start = dest.len
          semTypeSection c, dest, it.n
          splitPerInstance c, dest, start
        else:
          semTypeSection c, dest, it.n
        producesVoid c, dest, info, it.typ
      of BlockS:
        toplevelGuard c:
          semBlock c, dest, it
      of CaseS:
        toplevelGuard c:
          semCase c, dest, it
      of ForS:
        toplevelGuard c:
          semFor c, dest, it
      of TryS:
        toplevelGuard c:
          semTry c, dest, it
      of RaiseS:
        toplevelGuard c:
          semRaise c, dest, it
      of CommentS:
        # XXX ignored for now
        let info = it.n.info
        skip it.n
        producesVoid c, dest, info, it.typ
      of EmitS:
        # `(emit X*)`, as sem produced it: a generic body is checked again
        # at instantiation
        pragmaGuard c:
          let info = it.n.info
          takeInto dest, it.n:
            while it.n.hasMore:
              semEmitOperand c, dest, it
          producesVoid c, dest, info, it.typ
      of PragmasS:
        var first = sub(it.n)
        if first.hasMore and first.substructureKind == KvU: inc first
        if c.phase == SemcheckTopLevelSyms and
            not (first.hasMore and first.pragmaKind == PragmaP):
          # (A `{.pragma: name, ...}` line is checked in phase1 too: the
          # types checked there may use `name`.)
          # Extract feature pragmas even in phase1 so that e.g. lenientnils
          # is known before type declarations are processed:
          var probe = it.n
          probe = sub(probe) # skip (pragmas; bound the walk
          while probe.hasMore:
            if probe.substructureKind == KvU:
              inc probe # skip (kv
              if probe.pragmaKind == FeatureP:
                inc probe # skip (feature
                if probe.isStringLit:
                  let features = parseFeatures(pool.strings[probe.strId])
                  c.features.incl features
                break
              else:
                break
            elif probe.pragmaKind == FeatureP:
              inc probe # skip (feature
              if probe.isStringLit:
                let features = parseFeatures(pool.strings[probe.strId])
                c.features.incl features
              break
            else:
              skip probe
          dest.takeTree it.n
        else:
          semPragmasLine c, dest, it
      of InclS, ExclS:
        toplevelGuard c:
          semInclExcl c, dest, it
      of IncS, DecS:
        toplevelGuard c:
          semIncDec c, dest, it
      of AssumeS, AssertS, InvariantS:
        pragmaGuard c:
          semAssumeAssert c, dest, it, it.n.stmtKind
      of UsingS:
        semUsing c, dest, it.n
    of FalseX, TrueX, OvfX:
      let boolType = c.types.boolType
      literalB c, dest, it, boolType
    of InfX, NeginfX, NanX:
      let floatType = c.types.floatType
      literalB c, dest, it, floatType
    of AndX, OrX, XorX:
      let start = dest.len
      takeInto dest, it.n:
        semBoolExpr c, dest, it.n
        semBoolExpr c, dest, it.n
      let expected = it.typ
      it.typ = c.types.boolType
      commonType c, dest, it, start, expected
    of NotX:
      let start = dest.len
      takeInto dest, it.n:
        semBoolExpr c, dest, it.n
      let expected = it.typ
      it.typ = c.types.boolType
      commonType c, dest, it, start, expected
    of EmoveX:
      takeInto dest, it.n:
        semExpr c, dest, it
    of FailedX:
      semFailed c, dest, it
    of ParX:
      if sub(it.n).hasMore:
        it.n.into:
          semExpr c, dest, it
      else:
        # Nifler emits `()` in a type section as an empty `par`; as an
        # expression it is the empty tuple (a macro may take it as `untyped`)
        semTup c, dest, it
    of CallX, CmdX, CallstrlitX, InfixX, PrefixX, HcallX:
      toplevelGuard c:
        semCall c, dest, it, flags
    of ProccallX:
      toplevelGuard c:
        semProccall c, dest, it
    of DotX, DdotX:
      toplevelGuard c:
        semDot c, dest, it, flags
    of TupatX:
      toplevelGuard c:
        semTupAt c, dest, it
    of DconvX:
      toplevelGuard c:
        semDconv c, dest, it
    of EqX, NeqX, LeX, LtX, EqsetX, LesetX, LtsetX:
      semCmp c, dest, it
    of AddX, SubX, MulX, DivX, ModX, BitandX, BitorX, BitxorX, PlussetX, MinussetX, MulsetX, XorsetX:
      semTypedBinaryArithmetic c, dest, it
    of SuccX, PredX:
      semSuccPred c, dest, it
    of AshrX, ShrX, ShlX:
      semShift c, dest, it
    of BitnotX, NegX:
      semTypedUnaryArithmetic c, dest, it
    of DelayX, Delay0X:
      semDelay c, dest, it
    of SuspendX:
      semSuspend c, dest, it
    of InsetX:
      semInSet c, dest, it
    of CardX:
      semCardSet c, dest, it
    of BracketX:
      semBracket c, dest, it, flags
    of CurlyX:
      semCurly c, dest, it, flags
    of TupX:
      semTup c, dest, it
    of AconstrX:
      semArrayConstr c, dest, it
    of SetconstrX:
      semSetConstr c, dest, it
    of TupconstrX:
      semTupleConstr c, dest, it
    of SufX:
      semSuf c, dest, it
    of OconstrX, NewobjX:
      semObjConstr c, dest, it
    of NewrefX:
      semNewref c, dest, it
    of DefinedX:
      semDefined c, dest, it
    of DeclaredX:
      semDeclared c, dest, it
    of AstToStrX:
      semAstToStr c, dest, it
    of BindSymX:
      semBindSym c, dest, it
    of BindSymNameX:
      semBindSymName c, dest, it
    of IsmainmoduleX:
      semIsMainModule c, dest, it
    of InstantiationinfoX:
      semInstantiationInfo c, dest, it
    of AtX:
      semSubscript c, dest, it
    of PluginCallX:
      semPluginCall c, dest, it
    of ArratX, PatX:
      semTypedAt c, dest, it
    of UnpackX:
      takeInto dest, it.n:
        discard
    of FieldsX, FieldpairsX, InternalFieldPairsX:
      takeTree dest, it.n
    of OchoiceX, CchoiceX:
      # An `ochoice` is an *open* symbol: a name that a template or generic body
      # left unresolved on purpose, so it must be resolved again here, against
      # the scope we are expanding into. Only re-adding the def-site candidates
      # (what skipping this did) makes the choice closed, and then a template
      # like system's `in` — `contains(y, x)` — can never see a `contains` the
      # *caller* imported: `sub in str` failed while `contains(str, sub)` on the
      # same line resolved. `cchoice` stays closed; that is what `bind` is for.
      semSymChoice c, dest, it, flags
    of HaddrX, HderefX:
      takeInto dest, it.n:
        # this is exactly what we need here as these operators have the same
        # type as the operand:
        semExpr c, dest, it
    of CastX:
      semCast c, dest, it
    of NilX:
      semNil c, dest, it
    of ConvX, HconvX:
      semConv c, dest, it
    of EnumtostrX:
      semEnumToStr c, dest, it
    of DefaultobjX:
      semObjDefault c, dest, it
    of DefaulttupX:
      semTupleDefault c, dest, it
    of DefaultdistinctX:
      semDefaultDistinct c, dest, it
    of LowX:
      semLow c, dest, it
    of HighX:
      semHigh c, dest, it
    of ExprX:
      semStmtsExpr c, dest, it, false
    of DerefX:
      semDeref c, dest, it
    of AddrX:
      semAddr c, dest, it
    of SizeofX:
      semSizeof c, dest, it
    of CanFormCyclesX:
      semCanFormCycles c, dest, it
    of SupportsCopyMemX:
      semSupportsCopyMem c, dest, it
    of TypeofX:
      semTypeof c, dest, it
    of DestroyX, CopyX, WasmovedX, SinkhX, TraceX:
      semVoidHook c, dest, it
    of DupX:
      semDupHook c, dest, it
    of ErrX:
      takeTree dest, it.n
    of PragmaxX:
      semPragmaExpr c, dest, it
    of InstanceofX:
      semInstanceof c, dest, it
    of BaseobjX:
      semBaseobj c, dest, it
    of InternalTypeNameX:
      semInternalTypeName c, dest, it
    of IsX:
      semIs c, dest, it
    of TabconstrX:
      semTableConstructor c, dest, it, flags
    of DoX:
      procGuard c:
        semDo c, dest, it, whichPass(c)
    of CompilesX:
      semCompiles c, dest, it
    of StaticX:
      semStaticExpr c, dest, it
    of CurlyatX:
      semCurlyat c, dest, it
    of AlignofX, OffsetofX:
      # XXX To implement
      buildErr c, dest, it.n.info, "to implement: " & $exprKind(it.n)
      takeInto dest, it.n:
        discard
    of EnvpX:
      bug "frontend should not encounter `envp`"
    of KvX:
      takeInto dest, it.n:
        var keyIt = Item(n: it.n, typ: c.types.autoType)
        semExpr c, dest, keyIt
        it.n = keyIt.n
        var valIt = Item(n: it.n, typ: c.types.autoType)
        semExpr c, dest, valIt
        it.n = valIt.n
        if it.n.hasMore:
          takeTree dest, it.n
        it.typ = valIt.typ
    of ToClosureX:
      semToClosure c, dest, it

  else:
    # ParRi / EofToken / SymbolDef / UnknownToken / DotToken and anything else
    # that is not a valid expression head.
    buildErr c, dest, it.n.info, "expression expected"
    if it.n.isDotToken or it.n.isUnknownToken:
      inc it.n

