#       Nimony
# (c) Copyright 2024 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

import std / [sets, tables, assertions]

include ".." / lib / nifprelude
include ".." / lib / compat2

import nimony_model, decls, programs, semdata, typeprops, xints, builtintypes, renderer, asthelpers,
  features, symtabs, sigconcepts, conceptcache, expreval, staticmatches, typeallowed
import ".." / lib / symparser
import ".." / models / tags

type
  CallArg* = object
    n*, typ*: Cursor
    orig*: Cursor ## original tree before semchecking, used for untyped args

  FnCandidate* = object
    kind*: SymKind
    sym*: SymId
    typ*: Cursor
    fromConcept*: bool

  MatchErrorKind* = enum
    InvalidMatch
    InvalidRematch
    ConstraintMismatch
    FormalTypeNotAtEndBug
    FormalParamsMismatch
    CallConvMismatch
    RaisesMismatch
    ClosureMismatch
    NotARoutineToClosure
    PassiveMismatch
    UnavailableSubtypeRelation
    ImplicitConversionNotMutable
    VarNeeded
    UnhandledTypeBug
    MismatchBug
    MissingExplicitGenericParameter
    ExtraGenericParameter
    RoutineIsNotGeneric
    CouldNotInferTypeVar
    TooManyArguments
    TooFewArguments
    NameNotFound
    ParamAlreadyGiven
    ExplicitGenericArgNotAType
    NotAConstantArg
    InvalidGenericArg

  MatchError* = object
    info: NifLineInfo
    #msg: string
    kind: MatchErrorKind
    typeVar: SymId
    expected, got: TypeCursor
    pos: int

  SigmatchFlag* = enum
    ErrorRecorded     ## `Match.error` was set: the first error is the
                      ## important one
    FlippedMatch      ## formal and argument switched roles: an object
                      ## conversion goes down the inheritance chain
    ConcreteMatch     ## a formal's typevars come from an argument's type: treat
                      ## them as standalone types, do not infer them
    IgnoreConstraints ## tie-breaking only: let a typevar formal bind any
                      ## arg regardless of its constraint, so relative
                      ## specificity ("concrete beats typevar") is decided
                      ## structurally from the two signatures
    RangeAsBase       ## a constraint leaf also tries a subrange's base type
    GenericArg        ## the current argument met a typevar or a type class of
                      ## the formal, so it is no exact match
    SlotLastArg       ## the argument is the last one of the varargs slot
    BundledVarargs    ## one `openArray` argument took the whole varargs slot
    GenericConverter  ## `args` has a conversion to instantiate after the match
    RefineArgType     ## `args` has an empty container whose type is still to
                      ## be instantiated
    InsertedParam     ## a parameter was left to its default value
    TypeClassArg      ## a type class formal (`typedesc`, `A | B`) took an
                      ## argument: a generic match, though no typevar is
                      ## inferred

  Match* = object
    inferred*: Table[SymId, Cursor]
    unbound: HashSet[SymId] ## the candidate's own typevars that still lack a
                            ## binding; `bindTypevar` moves them over to
                            ## `inferred`, so "can this candidate be
                            ## instantiated at all?" never has to walk the
                            ## generic parameters again. A typevar bound from
                            ## the argument side (`inferArgTypevar`) stays in
                            ## here; that only makes `sigmatch` look closer.
    fn*: FnCandidate
    args*, typeArgs*: TokenBuf
    err*: bool
    flags*: set[SigmatchFlag]
    inferable: HashSet[SymId] ## concept probing only: typevars on the argument
                              ## side that the candidate's formals may bind —
                              ## a container concept's own parameter, or the
                              ## typevar of the generic being called that it
                              ## stands for, following the "first use infers
                              ## `T`" rule. Never a requirement's own generic
                              ## parameter: that one is universally quantified
                              ## and must be accepted as is. Never a typevar of
                              ## the checked type either (`T` of `Box[T]` inside
                              ## a checked generic): that one is a fixed type.
    skippedMod: TypeKind
    argInfo: NifLineInfo
    procArg: Cursor ## the argument `procTypeMatch` is matching, if its type is
                    ## the argument's own type: only then, and only for a
                    ## routine symbol, does it add the implicit `toClosure`
    pos, opened: int
    inheritanceCosts, intLitCosts, intConvCosts, convCosts: int
    convertedArgs*: int ## converter calls the retry inserted, plus `openArray`
                        ## arguments filling a `varargs` slot
    exactArgs: int ## how many arguments are of their formal's very type: no
                   ## conversion, and the formal is not generic
    staticArgs: int ## how many arguments went to a `staticParam`; consulted
                    ## only by the `staticOverloads` tiebreaker in `cmpMatches`
    returnType*: Cursor
    expected*: TypeCursor ## the type the call site wants, or a nil/`auto`
                          ## cursor when it wants nothing in particular. The
                          ## last thing that can bind a leftover typevar (see
                          ## `inferTypevarsFromExpected`), so matching needs it
                          ## in hand to tell an uninstantiable candidate from
                          ## one the target type still completes.
    context: ptr SemContext
    error: MatchError
    firstVarargPosition*: int
    varargsEndPosition*: int
    varargsCount*: int ## the arguments the varargs slot took
    varargsElem*: Cursor ## the element type of the typed varargs slot the
                         ## arguments reached; nil for a bare `(varargs)`
    resolvedChoice: SymId  ## the formal parameter narrowed this argument's
                           ## symbol choice down to this symbol; `useArg`
                           ## emits it in place of the choice
    missingConstraints*: OrderedTable[string, Cursor]

func restoreError(m: var Match; err, recorded: bool) {.inline.} =
  m.err = err
  if recorded: m.flags.incl ErrorRecorded
  else: m.flags.excl ErrorRecorded

proc createMatch*(context: ptr SemContext; expected: TypeCursor = default(Cursor)): Match =
  Match(context: context, expected: expected,
        args: initTokenBuf(), typeArgs: initTokenBuf(),
        firstVarargPosition: -1, varargsEndPosition: -1)

func error(m: var Match; k: MatchErrorKind; expected, got: Cursor)

func bindTypevar(m: var Match; fs: SymId; a: Cursor) =
  ## Record a fresh binding for the formal typevar `fs`. Every call site is
  ## already inside the "not `inferred.contains(fs)`" branch. Typevars that are
  ## not the candidate's own — an enclosing generic's, or the argument's under
  ## `InferActualTypevar` — were never in `unbound`.
  ## A typevar is never bound to `var T`, `lent T` and friends, explicitly
  ## (`g[var int]`) or by inference from `proc (x: var int)` (doc/language.md,
  ## "Generic inference restrictions").
  if a.typeKind in {MutT, OutT, LentT, SinkT, UntypedT, TypedT}:
    m.error InvalidGenericArg, a, a
  m.inferred[fs] = a
  m.unbound.excl fs

proc addMissingConstraint*(m: var Match; routine: Cursor) =
  let key = asNimCode(routine, {renderNoBody})
  if key notin m.missingConstraints:
    m.missingConstraints[key] = routine

func errArgForConstraintCheck(a: Cursor): Cursor =
  ## When matching concept requirements, use the type inside an `(err …)` node,
  ## not the error wrapper itself.
  result = a
  if isErrNode(result):
    let payload = errPayload(result)
    if payload.isDotToken:
      return result
    if isErrNode(payload):
      return errArgForConstraintCheck(payload)
    return payload

proc scopeBump(m: Match): int =
  ## Models an implicit `Scope` parameter on every routine. Same-module
  ## calls pass `Scope` (exact match); cross-module calls pass
  ## `ImportScope`, where `ImportScope = object of Scope` (subtype match,
  ## depth 1). Concept requirement stubs are phantom declarations with no
  ## body; they are modeled as `ConceptScope`, where `Scope = object of
  ## ConceptScope`, so they beat same-module candidates when everything
  ## else ties and `addFn`'s `fromConcept` path can defer the call to
  ## instantiation. Returns the phantom parameter's contribution to
  ## `inheritanceCosts`: -1 for a concept requirement, 0 for same-module,
  ## 1 for cross-module.
  ##
  ## Treating module-of-origin as a subtyping dimension makes overload
  ## resolution prefer locally defined routines over imported ones
  ## without a separate scope filter; the rule composes naturally with
  ## the existing match ranking (implicit conversions still beat scope
  ## preference because `convCosts` is ordered before `inheritanceCosts`
  ## in `cmpMatches`).
  ##
  ## Evaluated lazily by `cmpMatches`, so unique-resolution call sites
  ## pay nothing: only candidates that actually compete with another
  ## successful match are inspected.
  if m.fn.fromConcept: return -1
  if m.context == nil or m.fn.sym == SymId(0): return 0
  # A local symbol has no module to be from, so it costs nothing. Neither
  # question builds a string.
  if pool.symIsLocal(m.fn.sym): return 0
  if pool.symModuleIs(m.fn.sym, m.context.thisModuleSuffix): return 0
  return 1

func error(m: var Match; k: MatchErrorKind; expected, got: Cursor) =
  m.err = true
  if ErrorRecorded in m.flags: return # first error is the important one
  m.flags.incl ErrorRecorded
  m.error = MatchError(info: m.argInfo, kind: k,
                       expected: expected, got: got, pos: m.pos+1)
  #writeStackTrace()
  #echo "ERROR: ", typeToString(m.error.expected)

func error0(m: var Match; k: MatchErrorKind) =
  m.err = true
  if ErrorRecorded in m.flags: return # first error is the important one
  m.flags.incl ErrorRecorded
  m.error = MatchError(info: m.argInfo, kind: k, pos: m.pos+1)

func errorTypevar(m: var Match; k: MatchErrorKind; expected, got: Cursor; typevar: SymId) =
  m.err = true
  if ErrorRecorded in m.flags: return # first error is the important one
  m.flags.incl ErrorRecorded
  m.error = MatchError(info: m.argInfo, kind: k,
                       typeVar: typevar,
                       expected: expected, got: got, pos: m.pos+1)

func error0Typevar(m: var Match; k: MatchErrorKind; typevar: SymId) =
  m.err = true
  if ErrorRecorded in m.flags: return # first error is the important one
  m.flags.incl ErrorRecorded
  m.error = MatchError(info: m.argInfo, kind: k,
                       typeVar: typevar, pos: m.pos+1)

proc constraintToString(c: Cursor): string =
  ## For a typevar formal, render its *constraint* (e.g. `Comparable`) rather
  ## than its name, so a mismatch reads "T does not match constraint Comparable"
  ## instead of the unhelpful "T does not match constraint T". Only ever called
  ## on the error-reporting path, so the extra `tryLoadSym` costs nothing in the
  ## common case.
  if c.isSymbol:
    let res = tryLoadSym(c.symId)
    if res.status == LacksNothing and res.decl.symKind == TypevarY:
      let tv = asTypevar(res.decl)
      # Render only a *named* constraint (a concept like `Comparable`), where
      # `typeToString` is a simple symbol lookup. Structural typeclasses such
      # as `(ordinal)` or `(or …)` don't render standalone (gtype skips into
      # the closing `)`), and `.` means unconstrained — both fall back to the
      # typevar's own name.
      if tv.typ.isSymbol:
        return typeToString(tv.typ)
  typeToString(c)

func rejectsProcValueToClosure*(m: Match): bool =
  ## The match failed only because a proc value, not a routine, would need the
  ## implicit `toClosure`. `commonType` reports this instead of "type mismatch".
  m.err and m.error.kind == NotARoutineToClosure

proc getErrorMsg*(m: Match): string =
  case m.error.kind
  of InvalidMatch:
    "expected: " & typeToString(m.error.expected) & " but got: " & typeToString(m.error.got)
  of InvalidRematch:
    "Could not match again: " & asNimCode(m.error.typeVar) & " expected " &
      typeToString(m.error.expected) & " but got " & typeToString(m.error.got)
  of ConstraintMismatch:
    if m.error.expected.typeKind == ErrT:
      "invalid generic parameter type" # reported where the parameter is declared
    else:
      typeToString(m.error.got) & " does not match constraint " &
        constraintToString(m.error.expected)
  of FormalTypeNotAtEndBug:
    "BUG: formal type not at end!"
  of FormalParamsMismatch:
    "parameter lists do not match"
  of CallConvMismatch:
    "calling conventions do not match"
  of RaisesMismatch:
    "`.raises` mismatch"
  of ClosureMismatch:
    "`.closure` mismatch"
  of NotARoutineToClosure:
    "only a routine converts implicitly to " & typeToString(m.error.expected) &
      "; wrap the value in a proc literal that calls it"
  of PassiveMismatch:
    "`.passive` mismatch"
  of UnavailableSubtypeRelation:
    "subtype relation not available for `out` parameters"
  of ImplicitConversionNotMutable:
    "implicit conversion to " & typeToString(m.error.expected) & " is not mutable"
  of VarNeeded:
    "expression is not a mutable lvalue, cannot be passed to " &
      typeToString(m.error.expected) & " parameter"
  of UnhandledTypeBug:
    if m.error.expected.typeKind == ErrT:
      "invalid parameter type" # reported where the parameter is declared
    else:
      "BUG: unhandled type: " & globalTags.tags[m.error.expected.cursorTagId]
  of MismatchBug:
    "BUG: expected: " & typeToString(m.error.expected) & " but got: " & typeToString(m.error.got)
  of MissingExplicitGenericParameter:
    "missing explicit generic parameter for " & asNimCode(m.error.typeVar)
  of ExtraGenericParameter:
    "extra generic parameter"
  of RoutineIsNotGeneric:
    "routine is not generic"
  of CouldNotInferTypeVar:
    "could not infer type for " & asNimCode(m.error.typeVar)
  of TooManyArguments:
    "too many arguments"
  of TooFewArguments:
    "too few arguments"
  of NameNotFound:
    "named argument not found"
  of ParamAlreadyGiven:
    "parameter already given"
  of ExplicitGenericArgNotAType:
    "not a type: " & typeToString(m.error.got)
  of NotAConstantArg:
    "argument for a `static` parameter must be a constant expression; " &
      "write `static(expr)` to evaluate it at compile time"
  of InvalidGenericArg:
    "invalid type '" & typeToString(m.error.got) & "' for a generic argument"

func errorInfo*(m: Match): NifLineInfo = m.error.info

proc genericArgErrorMsg*(m: Match): string =
  result = getErrorMsg(m)
  if m.error.kind == ConstraintMismatch:
    for key, _ in m.missingConstraints:
      result.add "\nmissing: " & key

proc addErrorMsg*(dest: var string; m: Match) =
  assert m.err
  dest.add "[" & $(m.error.pos) & "] " & getErrorMsg(m)

proc addErrorMsg*(dest: var TokenBuf; m: Match) =
  assert m.err
  dest.addParLe nifpools.ErrT, m.argInfo
  dest.addDotToken()
  let str = "For type " & typeToString(m.fn.typ) & " mismatch at position\n" &
    "[" & $(m.pos+1) & "] " & getErrorMsg(m)
  dest.addStrLit str
  dest.addParRi()

proc getProcDecl*(s: SymId): Routine =
  let res = tryLoadSym(s)
  assert res.status == LacksNothing
  result = asRoutine(res.decl, SkipInclBody)

proc isObjectType*(s: SymId): bool =
  let res = tryLoadSym(s)
  assert res.status == LacksNothing
  var n = res.decl
  if n.stmtKind == TypeS:
    inc n # skip TagLit
    for i in 1..4:
      skip(n) # name, export marker, pragmas, generic parameter
    if n.typeKind in {RefT, PtrT}:
      inc n
    result = n.typeKind == ObjectT
  else:
    result = false

proc isObjectType(n: Cursor): bool =
  var n = n
  if n.typeKind == InvokeT:
    inc n
  if n.isSymbol:
    result = isObjectType(n.symId)
  else:
    result = false

proc isEnumType*(n: Cursor): bool =
  if n.isSymbol:
    let impl = getTypeSection(n.symId)
    result = impl.kind == TypeY and impl.body.typeKind in {EnumT, HoleyEnumT, AnumT}
  else:
    result = false

proc matchConceptSym(m: var Match; conceptSym: SymId; a: Cursor): bool
proc matchConceptBody(m: var Match; conceptSym: SymId; body: Cursor; a: Cursor): bool
proc isConceptInvocation*(f: Cursor): bool
proc matchConceptInvocation(m: var Match; f: Cursor; a: Cursor): bool
proc singleArg(m: var Match; f: var Cursor; arg: CallArg)
proc sigmatch*(m: var Match; fn: FnCandidate; args: openArray[CallArg];
               explicitTypeVars: Cursor)

type LinearMatchFlag = enum
  ExactBits ## do not normalize bits
  InferActualTypevar ## infer impl typevars from concrete concept types

const ConstraintMatchFlags = {InferActualTypevar}

proc linearMatch(m: var Match; f, a: var Cursor; flags: set[LinearMatchFlag] = {})
proc matchArrayType(m: var Match; f: var Cursor; a: var Cursor;
                    flags: set[LinearMatchFlag] = {})

proc tryLinearMatch(m: var Match; f, a: var Cursor; flags: set[LinearMatchFlag] = {}): bool {.inline.} =
  let oldErr = m.err
  let oldRecorded = ErrorRecorded in m.flags
  m.restoreError err = false, recorded = false
  linearMatch m, f, a, flags
  result = not m.err
  m.restoreError oldErr, oldRecorded

proc matchesConstraint*(m: var Match; f: var Cursor; a: Cursor): bool

proc inheritedBase(fbase, asym: SymId; depth: var int): Cursor
func matchNilAnnotations(m: var Match; f, a: var Cursor; fOrig, aOrig: Cursor)

proc matchInheritedConstraint(m: var Match; f, a: Cursor): bool =
  ## `T: Base` also takes a type that inherits from `Base`, and `T: ref Base`
  ## a `ref` to one, as in Nim 2; `T` binds to the argument's own type. The
  ## constraint is matched against the base in the argument's inheritance
  ## chain, so typevars in it (`T: GBox[U]`) bind from that base.
  var f = f
  var a = a
  let ptrKind = f.typeKind
  if ptrKind in {RefT, PtrT}:
    if a.typeKind != ptrKind: return false
    inc f
    inc a
  if not isObjectType(f) or not a.isSymbol or not isObjectType(a.symId):
    return false
  let fsym = if f.typeKind == InvokeT: f.childCursor.symId else: f.symId
  var depth = 0
  var parent = inheritedBase(skipTypeInstSym(fsym), a.symId, depth)
  result = not cursorIsNil(parent) and tryLinearMatch(m, f, parent, ConstraintMatchFlags)
  if result and ptrKind in {RefT, PtrT}:
    # the nil annotations must agree as for a structural match
    inc a
    let fOrig = f
    let aOrig = a
    let oldErr = m.err
    let oldRecorded = ErrorRecorded in m.flags
    m.err = false
    matchNilAnnotations m, f, a, fOrig, aOrig
    result = not m.err
    m.restoreError oldErr, oldRecorded

proc matchSymbolConstraint(m: var Match; f: var Cursor; a: Cursor): bool =
  result = false
  let fOrig = f
  let fs = f.symId
  inc f
  let res = tryLoadSym(fs)
  assert res.status == LacksNothing
  var typeImpl = asTypeDecl(res.decl)
  # check if symbol has typeclass behavior:
  if typeImpl.kind == TypeY:
    if typeImpl.body.typeKind == ConceptT:
      return matchConceptSym(m, fs, a)
    if typeImpl.typevars.substructureKind == TypevarsU:
      # matching generic base symbol, acts as typeclass
      # XXX does not consider inheritance
      var inst = a
      if a.isSymbol:
        if fs == a.symId:
          return true
        let resa = tryLoadSym(a.symId)
        assert resa.status == LacksNothing
        var aDecl = asTypeDecl(resa.decl)
        if aDecl.typevars.typeKind == InvokeT:
          inst = aDecl.typevars
      if inst.typeKind == InvokeT:
        inc inst
        assert inst.isSymbol
        if fs == inst.symId:
          return true
  # otherwise, match symbol as a regular type (includes typevar case):
  # XXX typevars inferred to have typevar values will try to match individual constraints here
  f = fOrig
  var a2 = a
  # XXX this means conversions are not allowed, i.e. T: cstring cannot match "abc"
  result = tryLinearMatch(m, f, a2, ConstraintMatchFlags) or
    matchInheritedConstraint(m, fOrig, a)

proc isBuiltinContainerSym(s: SymId; decl: Cursor): bool =
  ## `string`, `seq` and `openArray` are declared as objects in `lib/std/system`,
  ## but the language gives them kinds of their own: the `object` type class
  ## must not see through to their declaration. `s` is the type or the head of
  ## an invocation; `decl` is its declaration, whose generic parameters name the
  ## head when `s` is an instance.
  if s == pool.symId(StringName):
    return true
  var head = s
  let td = asTypeDecl(decl)
  if td.typevars.typeKind == InvokeT:
    var inv = td.typevars
    inc inv
    if inv.isSymbol: head = inv.symId
  let name = pool.symString(head)
  result = name in [SeqHeadName, OpenArrayHeadName, MutOpenArrayHeadName]

proc matchTypeConstraint(m: var Match; f: var Cursor; a: Cursor): bool =
  result = false
  case f.typeKind
  of ConceptT:
    result = matchConceptBody(m, SymId(0), f, a)
    skip f
  of TypekindT:
    var aTag = a
    if aTag.typeKind == InvokeT:
      inc aTag
    var resolvable = true
    if aTag.isSymbol:
      let res = tryLoadSym(aTag.symId)
      if res.status == LacksNothing and res.decl.stmtKind == TypeS:
        # a built-in container has no type-class tag (`object`, `tuple`, …)
        resolvable = not isBuiltinContainerSym(aTag.symId, res.decl)
        aTag = typeImpl(aTag.symId)
      else:
        # `(at <plugin template> …)`: a plugin that deferred its expansion. The
        # type is unknown until instantiation substitutes, so there is no tag to
        # compare against yet — and `typeImpl` would assert on a non-type decl.
        resolvable = false
    if aTag.typeKind == TypekindT:
      inc aTag
    f.into:
      assert f.isTagLit
      result = resolvable and aTag.isTagLit and f.cursorTagId == aTag.cursorTagId
      skip f # the empty `(tag)` child
  of OrdinalT:
    case a.typeKind
    of OrdinalT:
      result = true
    of TypekindT:
      var aTag = a
      inc aTag
      result = isOrdinalTypeKind(aTag.typeKind)
    else:
      result = isOrdinalType(a)
    skip f
  of InvokeT:
    if isConceptInvocation(f):
      result = matchConceptInvocation(m, f, a)
      skip f
    else:
      let fOrig = f
      var a2 = a
      result = tryLinearMatch(m, f, a2, ConstraintMatchFlags) or
        matchInheritedConstraint(m, fOrig, a)
  else:
    # match as a regular type:
    let fOrig = f
    var a2 = a
    # XXX this means conversions are not allowed, i.e. T: cstring cannot match "abc"
    result = tryLinearMatch(m, f, a2, ConstraintMatchFlags) or
      matchInheritedConstraint(m, fOrig, a)

proc matchSingleConstraint(m: var Match; f: var Cursor; a: Cursor): bool =
  let f0 = f
  if f.isSymbol:
    result = matchSymbolConstraint(m, f, a)
  else:
    result = matchTypeConstraint(m, f, a)
  if not result and RangeAsBase in m.flags and a.typeKind == RangetypeT:
    # `range[T]` satisfies what `T` satisfies
    f = f0
    var base = a
    inc base
    result = matchSingleConstraint(m, f, base)

proc matchConstraintSplitAnd(m: var Match; f: var Cursor; a: Cursor): bool =
  if a.typeKind == AndT:
    # an argument with `and` type is not understood by typeclasses
    # consider at least one branch the `and` type can take enough to match the constraint
    # since we need to consider every branch, this has to be done last
    result = false
    var a = a
    # depth-first over the leaves of the nested `and` tree; the scope stack
    # replaces the classic ParRi-counting walk (closes are elided under
    # `-d:virtualParRi`)
    var scopes = @[a]
    a = sub(a)
    while scopes.len > 0:
      if not a.hasMore:
        let h = scopes.pop(); a = h; skip a
      elif a.typeKind == AndT:
        scopes.add a
        a = sub(a)
      else:
        var f2 = f
        # XXX `a` can be an `or` type again here which will not match properly
        # a fix might be to split `a` into sum of products form before matching, i.e.
        # (A or B) and (C or D) becomes (A and C) or (A and D) or (B and C) or (B and D)
        # same for `not`
        result = matchSingleConstraint(m, f2, a)
        if result: break
        skip a
    skip f
  else:
    result = matchSingleConstraint(m, f, a)

proc matchBooleanConstraint(m: var Match; f: var Cursor; a: Cursor): bool =
  result = false
  case f.typeKind
  of AndT:
    f.into:
      result = true
      while f.hasMore:
        var f2 = f
        if not matchBooleanConstraint(m, f2, a):
          result = false
        skip f
  of OrT:
    f.into:
      while f.hasMore:
        var f2 = f
        if matchBooleanConstraint(m, f2, a):
          result = true
          break
        skip f
      while f.hasMore: skip f
  of NotT:
    # XXX handle not/not case somehow
    f.into:
      result = not matchBooleanConstraint(m, f, a)
  else:
    # standalone typeclass
    result = matchConstraintSplitAnd(m, f, a)

proc matchConstraintSplitOr(m: var Match; f: var Cursor; a: Cursor): bool =
  if a.typeKind == OrT:
    # an argument with `or` type is not understood by typeclasses
    # each possible branch the `or` type can take needs to match the constraint independently,
    # so we split it before matching any typeclasses
    result = false
    var a = a
    # same scope-stack walk as in `matchConstraintSplitAnd`
    var scopes = @[a]
    a = sub(a)
    while scopes.len > 0:
      if not a.hasMore:
        let h = scopes.pop(); a = h; skip a
      elif a.typeKind == OrT:
        scopes.add a
        a = sub(a)
      else:
        var f2 = f
        result = matchBooleanConstraint(m, f2, a)
        if not result: break
        skip a
    skip f
  else:
    result = matchBooleanConstraint(m, f, a)

proc matchesConstraintAux(m: var Match; f: var Cursor; a: Cursor): bool =
  if a.typeKind in {OrT, AndT, NotT}:
    # typeclass matching typeclass, might need to be reordered to match properly:
    if isSumOfProducts(a):
      result = matchConstraintSplitOr(m, f, a)
    else:
      var reorderBuf = createTokenBuf(32)
      var a = a
      reorderSumOfProducts(reorderBuf, a)
      var reordered = beginRead(reorderBuf)
      result = matchConstraintSplitOr(m, f, reordered)
  else:
    result = matchBooleanConstraint(m, f, a)

proc matchesConstraint*(m: var Match; f: var Cursor; a: Cursor): bool =
  result = false
  if f.isDotToken:
    inc f
    return a.typeKind != AutoT
  var a = errArgForConstraintCheck(a)
  if a.typeKind == OwnedT:
    # `owned X` satisfies what `X` satisfies (RFC #575)
    inc a
  if a.isSymbol:
    let res = tryLoadSym(a.symId)
    assert res.status == LacksNothing
    if isTypevarLike(res.decl.symKind):
      # for a value parameter its element type stands in for its "type"
      var typevar = asTypevar(res.decl)
      return matchesConstraint(m, f, typevar.typ)
  let f0 = f
  result = matchesConstraintAux(m, f, a)
  if a.typeKind == RangetypeT and RangeAsBase notin m.flags:
    # a subrange satisfies a constraint when its base type does; when only
    # the base type does, it is a subrange match (category 4)
    f = f0
    m.flags.incl RangeAsBase
    let viaBase = matchesConstraintAux(m, f, a)
    m.flags.excl RangeAsBase
    if viaBase and not result: inc m.inheritanceCosts
    result = viaBase

proc foldValueExpr(m: var Match; a: Cursor; depth = 0): xint =
  ## The tiny fixed-opcode evaluator for compile-time *values* in type
  ## positions: folds `+ - *` over integer literals and rewrites an
  ## array-index `rangetype` to its length. Anything else — in particular a
  ## still-symbolic expression — yields NaN and is compared syntactically
  ## instead; matching never solves for a value parameter backwards.
  result = createNaN()
  if depth > 10: return
  case a.kind
  of IntLit:
    result = createXint(a.intVal)
  of UIntLit:
    result = createXint(a.uintVal)
  of Symbol:
    # an already-inferred value typevar (e.g. `R` in `array[R * C, T]`): fold to
    # the value it was bound to, so array-length matching resolves once bound.
    if isStaticTypevar(a.symId) and m.inferred.contains(a.symId):
      m.flags.incl GenericArg
      let inferred = m.inferred.getOrQuit(a.symId)
      result = foldValueExpr(m, inferred, depth+1)
  of TagLit:
    case a.exprKind
    of AddX, SubX, MulX:
      let opc = a.exprKind
      var n = a
      inc n # tag
      if n.typeKind notin {IntT, UIntT}: return
      skip n # type
      let x = foldValueExpr(m, n, depth+1)
      if x.isNaN: return
      skip n
      let y = foldValueExpr(m, n, depth+1)
      if y.isNaN: return
      case opc
      of AddX: result = x + y
      of SubX: result = x - y
      else: result = x * y
    of SufX:
      var n = a
      inc n
      result = foldValueExpr(m, n, depth+1)
    of ExprX:
      if not isPureTypeValueExpr(a): return
      result = foldValueExpr(m, typeValueExpr(a), depth+1)
    of PluginCallX:
      # A deferred plugin call in a value position (typically an array length
      # `(pluginCall twicePlugin N)`). Substitute the bindings inferred so far;
      # if that makes every argument concrete, re-drive the plugin through the
      # shared `expreval` engine. This is the same engine `foldStaticArg` uses,
      # but allowed to shell out to `executeExpr` here because a concrete plugin
      # call is exactly what the deferral was waiting for. While any argument is
      # still symbolic the call stays parked and is compared structurally.
      assert m.context != nil
      assert m.context.executeExpr != nil
      m.flags.incl GenericArg
      var subBuf = createTokenBuf(16)
      substituteTypevars(subBuf, a, m.inferred)
      var cur = cursorAt(subBuf, 0)
      if not containsGenericParams(cur):
        var ec = initEvalContext(m.context, noExecute = false)
        let folded = eval(ec, cur)
        if not (folded.isTagLit and folded.cursorTagId == nifpools.ErrT):
          result = getConstOrdinalValue(folded)
    else:
      if a.typeKind == RangetypeT:
        # An array-index range. `semArrayType` stores a still-symbolic length as
        # the canonical `0 .. len-1`, so the bounds must be folded through the
        # current bindings; `lengthOrd` only understands literal bounds and is
        # the fallback for enum/char ranges.
        var r = a
        inc r # tag
        skip r # base type
        let first = foldValueExpr(m, r, depth+1)
        skip r
        let last = foldValueExpr(m, r, depth+1)
        if not first.isNaN and not last.isNaN:
          result = last - first + createXint(1.uint64)
        elif m.context != nil:
          result = lengthOrd(m.context[], a)
  else:
    discard

proc foldStaticArg(m: var Match; elemType, a: Cursor): Cursor =
  ## Fold `a` to the canonical typed value a value (`static`) parameter should
  ## bind, using the shared `expreval` engine in a mode that never shells out
  ## to a sub-compile (overload resolution must stay in-process and cheap).
  ## `annotateConstantType` re-types the folded value against `elemType`, so an
  ## enum-valued `const` recovers its field symbol instead of collapsing to a
  ## bare ordinal (which would drop the enum type). Returns `default(Cursor)`
  ## when `a` cannot be folded locally or does not match `elemType`.
  result = default(Cursor)
  if m.context == nil: return
  var ec = initEvalContext(m.context, noExecute = true)
  var cur = a
  let folded = eval(ec, cur)
  if folded.isTagLit and folded.cursorTagId == nifpools.ErrT:
    return
  # `folded` lives in a temporary buffer; consume it immediately by re-typing
  # it into a fresh buffer before any other evaluation runs.
  var buf = createTokenBuf(16)
  annotateConstantType(buf, elemType, folded)
  let typed = cursorAt(buf, 0)
  if typed.isTagLit and typed.cursorTagId == nifpools.ErrT:
    return
  result = typeToCursor(m.context[], buf, 0)

proc isEnumFieldSym(a: Cursor): bool =
  if a.kind != Symbol: return false
  let res = tryLoadSym(a.symId)
  result = res.status == LacksNothing and res.decl.symKind == EfldY

proc staticValueToBind(m: var Match; elemType: Cursor; a: Cursor): Cursor =
  ## For a value (`static`) generic parameter: the value to bind from `a`, or
  ## `default(Cursor)` when `a` is not an acceptable argument. An array-index
  ## `rangetype` is rewritten to its length, so `N` binds `3` when `array[N, T]`
  ## is matched against an `array[3, T]`. Binding only happens from such bare
  ## positions; a value is never solved backwards out of arithmetic.
  result = default(Cursor)
  let k = elemType.typeKind
  case a.kind
  of IntLit:
    if k in {IntT, UIntT}: result = a
  of UIntLit:
    if k in {UIntT, IntT}: result = a
  of FloatLit:
    if k == FloatT: result = a
  of CharLit:
    if k == CharT: result = a
  of StrLit:
    if m.context != nil and sameTrees(elemType, m.context.types.stringType):
      result = a
  of Symbol:
    if isStaticTypevar(a.symId):
      # a symbolic value: a value parameter of an enclosing generic; it is
      # compared or substituted later, no value is computed here
      result = a
    elif isEnumFieldSym(a) and isOrdinalType(elemType, allowEnumWithHoles = true):
      # an enum field is already the canonical typed value of its enum type;
      # bind it verbatim (folding to the bare ordinal would lose the type)
      result = a
    else:
      # a `const` (or other foldable symbol): resolve it through the shared
      # expreval engine and bind the value it aliases, exactly as if that value
      # had been written in the argument position.
      result = foldStaticArg(m, elemType, a)
      if result == default(Cursor) and isStaticValue(a) and
         staticValueTypeMatches(elemType, staticValueType(a)):
        # `const s = […]` is `array[N, T]`; fold against that type so it binds
        # to `static[openArray[T]]` like a literal would.
        result = foldStaticArg(m, staticValueType(a), a)
  of TagLit:
    case a.exprKind
    of FalseX, TrueX:
      if k == BoolT: result = a
    of SufX:
      var inner = a
      inc inner
      case inner.kind
      of IntLit, UIntLit:
        if k in {IntT, UIntT}: result = a
      of FloatLit:
        if k == FloatT: result = a
      else: discard
    else:
      if isStaticValue(a) and staticValueTypeMatches(elemType, staticValueType(a)):
        # a typed aggregate constructor (array/set/tuple/object), or an
        # `openArray`/`varargs` value satisfied by an array literal
        result = a
      elif isStaticValue(a) and elemType.typeKind == InvokeT:
        # a *dependent* generic element type such as `Shape[N]`, where an
        # enclosing value parameter `N` parameterizes this parameter's type.
        # Unify the element type against the value's concrete type (`Shape[2]`),
        # which binds or equality-checks the enclosing parameters through the
        # ordinary matcher. See #2108 / issue #2104.
        let vt = staticValueType(a)
        if not cursorIsNil(vt):
          var f = elemType
          var av = vt
          if tryLinearMatch(m, f, av):
            result = a
      elif containsGenericParams(a):
        # a symbolic expression over value parameters, e.g. `N1 + N2`:
        # compared syntactically, never solved
        result = a
      elif k in {IntT, UIntT} and m.context != nil:
        # a concrete value expression (an array-index `rangetype` or fully
        # substituted arithmetic like `2 * 3`): fold it and bind the value
        let v = foldValueExpr(m, a)
        var err = false
        let vv = asSigned(v, err)
        if not (err or v.isNaN):
          var buf = createTokenBuf(2)
          buf.addIntLit(vv, a.info)
          result = typeToCursor(m.context[], buf, 0)
  else:
    discard

proc bindStaticTypevar(m: var Match; fs: SymId; elemType: Cursor; a: Cursor): bool =
  ## Bind or check a value (`static`) generic parameter against the value `a`:
  ## bind from a bare position; a repeated parameter is an equality check.
  let av = staticValueToBind(m, elemType, a)
  if av == default(Cursor):
    return false
  if ConcreteMatch in m.flags:
    return true
  if m.inferred.contains(fs):
    let prev = m.inferred.getOrQuit(fs)
    if sameTrees(prev, av):
      return true
    # both concrete? then compare the folded values
    let pv = foldValueExpr(m, prev)
    if pv.isNaN: return false
    let av2 = foldValueExpr(m, av)
    return not av2.isNaN and pv == av2
  bindTypevar m, fs, av
  return true

proc bindStaticTypevar(m: var Match; fs: SymId; a: Cursor): bool =
  let res = tryLoadSym(fs)
  assert res.status == LacksNothing
  result = bindStaticTypevar(m, fs, asTypevar(res.decl).typ, a)

proc matchesConstraint(m: var Match; f: SymId; a: Cursor): bool =
  let res = tryLoadSym(f)
  assert res.status == LacksNothing
  var typevar = asTypevar(res.decl)
  if typevar.kind == StaticTypevarY:
    # for a value parameter "matching the constraint" means: `a` is an
    # acceptable *value* of the declared element type
    result = staticValueToBind(m, typevar.typ, a) != default(Cursor)
  else:
    assert typevar.kind == TypevarY
    result = matchesConstraint(m, typevar.typ, a)

proc matchConceptSym(m: var Match; conceptSym: SymId; a: Cursor): bool =
  if isConceptType(a):
    if conceptExtends(a.symId, conceptSym):
      return true
  matchConceptBody(m, conceptSym, getTypeSection(conceptSym).body, a)

proc conceptCallArgs(m: var Match; routine: Cursor; bindings: Table[SymId, Cursor];
                     buf: var TokenBuf): seq[CallArg] =
  ## The arguments of the call a checked generic body makes for `routine`:
  ## one per parameter, typed as the parameter with `Self` (and every typevar
  ## already inferred) substituted. The formal's own modifiers stay on the
  ## arg type, so a `var Self` parameter becomes a `(mut A)` argument, which
  ## `singleArgImpl` accepts for a `var` formal without an lvalue behind it,
  ## while a plain `Self` stays an rvalue that a `var` candidate must reject.
  ## The expression slot is a placeholder `(nil)`: never a dot token, which
  ## `sigmatchLoop` would read as "use the default value".
  buf.addParPair(NilX, routine.info)
  var starts: seq[int] = @[]
  var n = routine
  skipToParams n
  if n.substructureKind == ParamsU:
    n.into ParamsU:
      while n.hasMore:
        let param = takeLocal(n, SkipFinalParRi)
        starts.add buf.len
        substituteTypevars(buf, param.typ, bindings)
  # cursors are taken only once `buf` is complete, so they stay valid
  result = @[]
  let placeholder = cursorAt(buf, 0)
  for s in starts:
    result.add CallArg(n: placeholder, typ: cursorAt(buf, s))

proc conceptReturnFits(m: var Match; reqRet, candRet: Cursor): bool =
  ## Would the candidate's result be assignable to the requirement's return
  ## type? `reqRet` is the requirement's type with `Self` substituted; it may
  ## still name open typevars of an enclosing generic — the "first use infers
  ## `T`" rule of container concepts — and those get bound here.
  var chk = createMatch(m.context)
  chk.inferred = m.inferred
  var f = reqRet
  singleArg chk, f, CallArg(n: emptyNode(m.context[]), typ: candRet)
  if chk.err:
    return false
  for k, v in chk.inferred:
    if not m.inferred.hasKey(k):
      bindTypevar m, k, v
  true

proc namesOnlyFixedTypevars(v: Cursor; fixed: HashSet[SymId]): bool =
  ## Is every typevar `v` names one of the checked type's own (`fixed`)? Such
  ## a type is as determined as a concrete one: inside the checked generic it
  ## means one specific type.
  var open = initHashSet[SymId]()
  collectOpenTypevars(v, open)
  result = open.len > 0
  for tv in open:
    if tv notin fixed: return false

type
  AdoptedTypevar = object
    sym: SymId
    own: bool ## one of the enclosing match's own, see `Match.unbound`

proc adoptInferred(m: var Match; probe: Match; fixed: HashSet[SymId]; adopted: var seq[AdoptedTypevar]) =
  ## Carry the bindings the probe made for inferable typevars over to the
  ## enclosing match, remembering them so a failed candidate can undo them.
  ## A binding to a candidate's own typevar means nothing outside the probe
  ## and is dropped; one to a typevar of the checked type is kept.
  for k, v in probe.inferred:
    if k in probe.inferable and not m.inferred.hasKey(k) and
        not (v.isSymbol and v.symId == k) and
        (isCacheableConcreteType(v) or namesOnlyFixedTypevars(v, fixed)):
      adopted.add AdoptedTypevar(sym: k, own: k in m.unbound)
      bindTypevar m, k, v

func undoInferred(m: var Match; adopted: openArray[AdoptedTypevar]) =
  for a in adopted:
    m.inferred.del a.sym
    if a.own: m.unbound.incl a.sym

type
  ConceptProbe = object
    ## One requirement, prepared for probing candidates: the call it stands
    ## for, the result type it demands, and the typevars a candidate may bind.
    args: seq[CallArg]
    reqRet: Cursor
    inferable: HashSet[SymId]
    fixed: HashSet[SymId] ## the checked type's own typevars, see `Match.inferable`

proc reexpandDeferredTypeTree(m: var Match; typ: Cursor; dest: var TokenBuf): bool =
  ## Re-expand every parked type-plugin call inside a type tree after its
  ## surrounding generic binding has been substituted. This
  ## is needed before concept candidate matching because a plugin may sit
  ## inside a proc parameter type, several levels below the argument root.
  result = true
  if typ.kind == TagLit and typ.typeKind == PluginCallT:
    var substituted = createTokenBuf(16)
    substituteTypevars(substituted, typ, m.inferred)
    let parked = cursorAt(substituted, 0)
    if m.context == nil or m.context.inGenericDefinition > 0 or
        m.context.reexpandDeferredType == nil:
      dest.addSubtree parked
    else:
      var expanded = createTokenBuf(16)
      m.context.reexpandDeferredType(m.context[], parked, expanded)
      let output = cursorAt(expanded, 0)
      if output.typeKind == ErrT:
        result = false
      elif output.typeKind == PluginCallT:
        # The plugin still needs a generic input. It has explicitly asked to
        # defer again, so retain the parked call without retrying recursively.
        dest.addSubtree output
      else:
        result = reexpandDeferredTypeTree(m, output, dest)
  elif typ.kind == TagLit:
    dest.addParLe(typ.cursorTagId, typ.info)
    var child = typ
    child.into:
      while child.hasMore:
        if not reexpandDeferredTypeTree(m, child, dest):
          result = false
        skip child
      dest.addParRi(typ.endInfo)
  else:
    dest.addSubtree typ

proc conceptCandidateMatches(m: var Match; candSym: SymId; candDecl: Cursor;
                             req: ConceptProbe; args: openArray[CallArg]): bool =
  ## Simulated overload resolution: does `candDecl` accept the call `req.args`
  ## and produce a result that fits `req.reqRet`? Exactly the check
  ## instantiation will run later, so widening, subtype and range conversions
  ## and the candidate's own generic constraints all count. Ambiguity between
  ## candidates does not matter here: one acceptable candidate satisfies the
  ## requirement.
  let cand = asRoutine(candDecl)
  var probe = createMatch(m.context)
  probe.inferable = req.inferable
  var expandedArgTypes: seq[TokenBuf] = @[]
  var expandedArgs = @args
  for i in 0 ..< expandedArgs.len:
    var typBuf = createTokenBuf(24)
    if not reexpandDeferredTypeTree(m, expandedArgs[i].typ, typBuf):
      return false
    expandedArgs[i].typ = cursorAt(typBuf, 0)
    expandedArgTypes.add move typBuf
  sigmatch(probe, FnCandidate(kind: candDecl.symKind, sym: candSym, typ: cand.params),
           expandedArgs, emptyNode(m.context[]))
  if probe.err:
    return false
  var adopted: seq[AdoptedTypevar] = @[]
  adoptInferred(m, probe, req.fixed, adopted)
  let candRet = cand.retType
  result = false
  if candDecl.symKind in {TemplateY, MacroY} and candRet.typeKind in {UntypedT, TypedT}:
    # the result type is only known after expansion, as at a real call site
    result = true
  elif isVoidType(req.reqRet):
    result = isVoidType(candRet) or hasPragma(cand.pragmas, DiscardableP)
  elif isVoidType(candRet):
    result = false
  elif probe.unbound.len > 0:
    # only an expected type could bind the rest; nothing to judge here
    result = true
  else:
    # Instantiate the result type the way a real call does (`semcall`'s
    # `instantiateType`), not by textual substitution: a generic candidate
    # `func \`+\`[T](a, b: Box[T]): Box[T]` probed for `Box[int]` yields
    # `(at Box int)`, while the requirement's `Self` is the *instance symbol*
    # `Box[int]` — and an instance symbol only ever matches another symbol.
    # `semLocalType` folds the invocation back into that symbol (issue #2500).
    var instRet: Cursor
    let hook = m.context.semInstantiateType
    if hook != nil:
      instRet = hook(m.context[], candRet, probe.inferred)
    else:
      var retBuf = createTokenBuf(16)
      substituteTypevars(retBuf, candRet, probe.inferred)
      instRet = typeToCursor(m.context[], retBuf, 0)
    result = conceptReturnFits(m, req.reqRet, instRet)
  if not result:
    undoInferred(m, adopted)

proc collectConceptMethodsFor*(fn: StrId; conceptSym: SymId; concpt: Cursor): seq[FnCandidate] =
  ## All routines named `fn` required by `concpt` (including its parents),
  ## deduplicated by signature shape.
  result = @[]
  for _, _, routine in conceptHierarchyRoutines(conceptSym, concpt):
    var prc = routine
    inc prc
    if prc.isSymbolDef and pool.symNameId(prc.symId) == fn:
      var dup = false
      for ex in result:
        if sameConceptRoutineTrees(routine, ex.typ, equivKinds = true):
          dup = true
          break
      if not dup:
        result.add FnCandidate(kind: routine.symKind, sym: prc.symId,
                               typ: routine, fromConcept: true)

proc conceptMethodsForInvocation*(c: var SemContext; fn: StrId; typ: Cursor): seq[FnCandidate] =
  ## `typ` is `(at Concept A1 ... An)`: the requirements of a container concept
  ## with the concept's own type parameters replaced by `A1 ... An`, so that
  ## `iterator items(x: Self): T` of `Findable[T]` yields the caller's `T` and
  ## `proc ==(a, b: T)` accepts it. These are what a generic body constrained
  ## by `typ` calls (`semcall` adds them as `fromConcept` candidates).
  result = @[]
  if isConceptInvocation(typ):
    let (conceptSym, args) = conceptInvocationArgs(typ)
    # Inherited requirements (`concept of Parent[T]`) are written in terms of
    # the parent's own type parameters: bind those too, through the parent
    # slots, or `[]` of `A[T]` reached via `B[T]` returns A's unbound `T`.
    var scratch: seq[TokenBuf] = @[]
    let bindings = conceptCheckBindings(initTable[SymId, Cursor](), conceptSym, args, scratch)
    for cand in collectConceptMethodsFor(fn, conceptSym, getTypeSection(conceptSym).body):
      var buf = createTokenBuf(32)
      substituteTypevars(buf, cand.typ, bindings)
      result.add FnCandidate(kind: cand.kind, sym: cand.sym,
                             typ: typeToCursor(c, buf, 0), fromConcept: true)

proc typematch*(m: var Match; formal: Cursor; arg: Item)

proc conceptCandidateMatchesConverted(m: var Match; candSym: SymId; candDecl: Cursor;
                                      req: ConceptProbe): bool =
  ## The converter retry of `resolveOverloads` for one candidate: every
  ## argument its parameter does not accept as it is gets the single type a
  ## converter makes of it, then the candidate is matched once more. No
  ## combinations are tried, so this costs one converter lookup per argument.
  result = false
  let hook = m.context.semConvertedType
  let params = asRoutine(candDecl).params
  if hook != nil and params.substructureKind == ParamsU:
    var args = req.args
    var converted = false
    var viable = true
    var p = sub(params)
    var i = 0
    # surplus arguments and `varargs` are beyond what a conversion can fix
    while viable and i < args.len:
      if p.hasMore and asLocal(p).typ.typeKind != VarargsT:
        let f = asLocal(p).typ
        skip p
        var direct = createMatch(m.context)
        var ff = f
        typematch(direct, ff, Item(n: args[i].n, typ: args[i].typ))
        if direct.err:
          let t = hook(m.context[], f, args[i].n, args[i].typ)
          # only a `var T` result is a location for a `var`/`out` parameter
          if cursorIsNil(t) or (f.typeKind in {MutT, OutT} and t.typeKind != MutT):
            viable = false
          else:
            args[i].typ = t
            converted = true
      else:
        viable = false
      inc i
    if viable and converted:
      result = conceptCandidateMatches(m, candSym, candDecl, req, args)

proc conceptRoutineAvailable(m: var Match; conceptSym: SymId; body: Cursor; routine: Cursor; a: Cursor; actualBody: Cursor;
                             checkBindings: Table[SymId, Cursor]): bool =
  ## `conceptSym` is the concept that *declares* `routine`, which for an
  ## inherited requirement is a parent of the concept being checked.
  if m.context == nil:
    return true
  if isConceptType(a):
    return conceptRequirementInBody(routine, actualBody)
  var bindings = checkBindings
  for k, v in checkBindings:
    # a container concept's parameter bound to a caller's typevar
    # (`Findable[T]`, see `matchConceptInvocation`) that an earlier
    # requirement has inferred by now
    if v.isSymbol and v.symId != k:
      if m.inferred.hasKey(v.symId):
        bindings[k] = m.inferred.getOrDefault(v.symId)
      elif checkBindings.hasKey(v.symId):
        bindings[k] = checkBindings.getOrDefault(v.symId)
  for selfSym in conceptSelfSyms(body, routine):
    bindings[selfSym] = a
  if not conceptRoutineUsesSelf(body, routine):
    # `Self` is what ties a requirement to the checked type. A requirement that
    # never names it may still be checked — but only once every typevar it names
    # is bound, which an earlier requirement does under the "first use infers
    # `T`" rule. While one is still open nothing relates the requirement to `a`,
    # and candidate matching would bind that typevar to whatever type the
    # candidate happens to name, so *every* type would satisfy the concept
    # (issue #2430).
    for tv in conceptRoutineTypevars(body, routine):
      if not bindings.hasKey(tv):
        return false
  var argBuf = createTokenBuf(32)
  var retBuf = createTokenBuf(16)
  substituteTypevars(retBuf, asRoutine(routine).retType, bindings)
  var req = ConceptProbe(args: conceptCallArgs(m, routine, bindings, argBuf),
                         reqRet: cursorAt(retBuf, 0), inferable: initHashSet[SymId](),
                         fixed: initHashSet[SymId]())
  # What is still open in the arguments after substitution is the
  # requirement's own generic parameter (kept open), a typevar of the checked
  # type (fixed: inside a checked generic `Box[T]`'s `T` is one specific type)
  # or a typevar the candidate may bind: the concept's container parameter,
  # or the called generic's typevar it stands for.
  for arg in req.args:
    collectOpenTypevars(arg.typ, req.inferable)
  for own in conceptRequirementOwnTypevars(routine):
    req.inferable.excl own
  collectOpenTypevars(a, req.fixed)
  for tv in req.fixed:
    req.inferable.excl tv
  let basename = conceptRoutineBasename(routine)
  var cands: seq[(SymId, Cursor)] = @[]
  if isConceptInvocation(a):
    # `a` is the constraint of a typevar of a checked generic body
    # (`func g[T; M: Sub[T]](x: M)` calling `f[U; N: Req[U]]`). A call in that
    # body resolves to Sub's requirements (the `fromConcept` candidates) and
    # to the routines in scope (a helper `size[T; C: Sub[T]]`), so both count.
    for cand in conceptMethodsForInvocation(m.context[], basename, a):
      if conceptRoutineKindsCompatible(routine.symKind, cand.kind, cand.typ):
        cands.add (cand.sym, cand.typ)
  for cand in collectConceptRoutineCandidates(m.context, conceptSym, basename, a):
    let res = tryLoadSym(cand)
    if res.status != LacksNothing or res.decl.symKind notin RoutineKinds:
      continue
    if conceptRoutineKindsCompatible(routine.symKind, res.decl.symKind, res.decl):
      cands.add (cand, res.decl)
  for (sym, decl) in cands:
    if conceptCandidateMatches(m, sym, decl, req, req.args):
      return true
  # Converters last, as at a call site (`resolveOverloads`): only when no
  # candidate accepts the call as it is.
  for (sym, decl) in cands:
    if conceptCandidateMatchesConverted(m, sym, decl, req):
      return true
  false

proc matchConceptBody(m: var Match; conceptSym: SymId; body: Cursor; a: Cursor): bool =
  if a.isDotToken:
    # An unconstrained typevar reaches us as an empty (`.`) constraint: it
    # provably fulfils no requirement, so it must not satisfy the concept
    # (issue #755).
    return false
  let (hit, cached) = tryBodyCheckFromCache(m.context, conceptSym, a)
  if hit:
    if not cached.satisfied:
      for reqSym in cached.missing:
        let res = tryLoadSym(reqSym)
        if res.status == LacksNothing:
          addMissingConstraint(m, res.decl)
    return cached.satisfied
  if isOpenTypevar(a):
    return true
  if not enterBodyCheck(m.context, conceptSym, a):
    # re-entrant: a candidate needs the very verdict under construction
    return false
  let hitsBefore = conceptAssumptionHits(m.context)
  let actualIsConcept = isConceptType(a)
  let actualBody = if actualIsConcept: getTypeSection(a.symId).body else: default(Cursor)
  var missing: seq[SymId] = @[]
  for owner, cbody, routine in conceptHierarchyRoutines(conceptSym, body):
    let inferred = m.inferred
    if not conceptRoutineAvailable(m, owner, cbody, routine, a, actualBody, inferred):
      addMissingConstraint(m, routine)
      missing.add conceptRequirementSym(routine)
  leaveBodyCheck(m.context, conceptSym, a)
  let satisfied = missing.len == 0
  if conceptVerdictIsFinal(m.context, hitsBefore):
    storeBodyCheck(m.context, conceptSym, a, ConceptBodyResult(satisfied: satisfied, missing: missing))
  satisfied

proc isConceptInvocation*(f: Cursor): bool =
  result = false
  if f.typeKind == InvokeT:
    var h = f
    inc h
    result = h.isSymbol and isConceptSym(h.symId)

proc sameInvocationArgs(m: var Match; f, a: Cursor): bool =
  ## `f` and `a` invoke the same concept: are their arguments identical? An
  ## argument of `f` may be a typevar the match has bound already. One that is
  ## still open is inferred from `a`'s argument (`Base[T]` accepts
  ## `Base[int]`, and `Base[U]` for another typevar `U`), but only once every
  ## argument has matched.
  result = true
  var pending = initTable[SymId, Cursor]()
  var f = f
  var a = a
  f.into:
    a.into:
      skip f # the concept
      skip a
      while f.hasMore and a.hasMore:
        if f.isSymbol and m.inferred.hasKey(f.symId):
          if not sameTrees(m.inferred.getOrDefault(f.symId), a):
            result = false
        elif f.isSymbol and isOpenTypevar(f):
          if pending.hasKey(f.symId):
            if not sameTrees(pending.getOrDefault(f.symId), a):
              result = false
          elif not sameTrees(f, a):
            pending[f.symId] = a
        elif not sameTrees(f, a):
          result = false
        skip f
        skip a
      if f.hasMore or a.hasMore:
        result = false
      while f.hasMore: skip f
      while a.hasMore: skip a
  if result:
    for s, v in pending:
      bindTypevar m, s, v

proc conceptInvocationExtends(m: var Match; f: Cursor; a: Cursor; depth = 0): bool =
  ## `a` is `(at Sub B1 ... Bm)`: does it provide `f` = `(at Concept A1 ... An)`
  ## by inheritance? Sub's parents are phrased in terms of Sub's own type
  ## parameters (`concept of Indexable[T]`), so they are instantiated with
  ## `B1 ... Bm` before being compared with `f`.
  result = false
  if depth > 20 or not isConceptInvocation(a):
    return false
  var fh = f
  inc fh
  var ah = a
  inc ah
  if fh.symId == ah.symId:
    return sameInvocationArgs(m, f, a)
  let (subSym, args) = conceptInvocationArgs(a)
  var bindings = initTable[SymId, Cursor]()
  for (s, arg) in args:
    bindings[s] = arg
  var p = conceptParentsSlot(getTypeSection(subSym).body)
  var parents: seq[Cursor] = @[]
  if p.typeKind == AndT or p.exprKind == ParX:
    p.into:
      while p.hasMore:
        parents.add p
        skip p
  elif not p.isDotToken:
    parents.add p
  for parent in parents:
    if parent.typeKind == InvokeT or parent.exprKind == AtX:
      var buf = createTokenBuf(16)
      substituteTypevars(buf, parent, bindings)
      if conceptInvocationExtends(m, f, beginRead(buf), depth+1):
        return true

proc matchConceptInvocation(m: var Match; f: Cursor; a: Cursor): bool =
  ## `f` is `(at Concept A1 ... An)`, as in `proc find[T; C: Findable[T]]`:
  ## the concept's parameters stand for `A1 ... An` while its requirements are
  ## checked against `a`, which is how a caller's open `T` gets inferred (by
  ## the first requirement that uses it). The verdict depends on the arguments,
  ## so the per-`(concept, type)` cache is bypassed.
  if a.isDotToken:
    # an unconstrained typevar, see `matchConceptBody`
    result = false
  elif isOpenTypevar(a):
    result = true
  elif conceptInvocationExtends(m, f, a):
    # `A: MutableIndexable[T]` where `Indexable[T]` is expected
    result = true
  else:
    let (conceptSym, args) = conceptInvocationArgs(f)
    # Not cached, but on the stack like a body check (`matchConceptBody`): a
    # candidate for a requirement may itself be constrained by this concept,
    # `func \`[]\`[T; C: Container[T]]` for `Container`'s own `[]`, and would
    # ask the question again (issue #3266). A re-entrant question is answered
    # "not satisfied". The arguments are not part of the key: each round asks
    # with a fresh instance of the candidate's `T`.
    result = enterBodyCheck(m.context, conceptSym, a)
    if result:
      let conceptBody = getTypeSection(conceptSym).body
      var bindingBufs: seq[TokenBuf] = @[]
      let checkBindings = conceptCheckBindings(m.inferred, conceptSym, args, bindingBufs)
      let actualBody = if isConceptType(a): getTypeSection(a.symId).body else: default(Cursor)
      for owner, cbody, routine in conceptHierarchyRoutines(conceptSym, conceptBody):
        if not conceptRoutineAvailable(m, owner, cbody, routine, a, actualBody, checkBindings):
          addMissingConstraint(m, routine)
          result = false
      leaveBodyCheck(m.context, conceptSym, a)
      discard bindingBufs

proc isTypevar(s: SymId): bool =
  let res = tryLoadSym(s)
  if res.status != LacksNothing:
    # not a global symbol, e.g. the field `n` of a static object value
    # `(oconstr Tag (kv n 1))` inside `Box[...]`; typevars always load
    result = false
  else:
    let typevar = asTypevar(res.decl)
    result = isTypevarLike(typevar.kind)

func cmpTypeBits(context: ptr SemContext; f, a: Cursor): int =
  if (f.isIntLit or f.kind == InlineInt) and
     (a.isIntLit or a.kind == InlineInt):
    result = typebits(context.g.config, f.load) - typebits(context.g.config, a.load)
  else:
    result = -1

func cmpExactTypeBits(f, a: Cursor): int =
  # compares type bits without normalizing
  if (f.isIntLit or f.kind == InlineInt) and
     (a.isIntLit or a.kind == InlineInt):
    result = typebits(f.load) - typebits(a.load)
  else:
    result = -1

proc sameSymbol(a, b: SymId): bool =
  # symbols might be different for instantiations from different modules,
  # consider this case by checking if the instantiation keys are equal:
  result = pool.symSameEntity(a, b)

func expectParRi(m: var Match; f: var Cursor; start: Cursor) =
  ## Closes a type-tree scope opened via `sub`: the tree must be
  ## fully consumed, else the match errors (`m.err` doubles as the
  ## mismatch signal). On the error path `f` stays mid-tree — callers
  ## either bail on `m.err` or use a saved original.
  if not f.hasMore:
    f = start; skip f
  else:
    m.error FormalTypeNotAtEndBug, f, f

proc expectPtrParRi(m: var Match; f: var Cursor; start: Cursor) =
  if f.hasMore: skip f # skip nil/not nil annotation
  # Inlined importc'd pointer aliases drag importc/header attrs into the
  # type body — they are bookkeeping, not part of type identity.
  while f.pragmaKind in {ImportcP, ImportcppP, HeaderP}:
    skip f
  if not f.hasMore:
    f = start; skip f
  else:
    m.error FormalTypeNotAtEndBug, f, f

func matchNilAnnotations(m: var Match; f, a: var Cursor; fOrig, aOrig: Cursor) =
  ## Match nil annotations on pointer-like types. `(unchecked)` is compatible
  ## with any other annotation (or none). `(notnil)` and `(nil)` must match exactly.
  let fHas = isNilAnnotation(f)
  let aHas = isNilAnnotation(a)
  if fHas and aHas:
    if f.substructureKind == UncheckedU or a.substructureKind == UncheckedU:
      # unchecked is compatible with anything
      skip f
      skip a
    elif f.substructureKind == a.substructureKind:
      skip f
      skip a
    else:
      m.error(InvalidMatch, fOrig, aOrig)
  elif fHas:
    if f.substructureKind == UncheckedU:
      skip f # unchecked is compatible with no annotation
    else:
      m.error(InvalidMatch, fOrig, aOrig)
  elif aHas:
    if a.substructureKind == UncheckedU:
      skip a # unchecked is compatible with no annotation
    else:
      m.error(InvalidMatch, fOrig, aOrig)

proc procTypeMatch(m: var Match; f, a: var Cursor)

proc rematchInferredTypevar(m: var Match; fs: SymId; prev: Cursor;
                            f, a: var Cursor; fOrig, aOrig: Cursor;
                            flags: set[LinearMatchFlag] = {}) =
  ## Rematch a later argument against a type variable already inferred
  ## from an earlier parameter. A scalar typevar binding (e.g. `T` from
  ## `Complex[T]`) must not be widened via concept constraints to accept
  ## a generic constructor over the same variable (`Complex[T]`).
  let pv = foldValueExpr(m, prev)
  if not pv.isNaN:
    # the previous binding is a concrete compile-time *value* (e.g. a
    # substituted `2 * 2` recorded for an explicit instantiation): compare
    # folded values, so it also matches the already folded index type `0..3`
    let av = foldValueExpr(m, a)
    if not av.isNaN:
      if pv == av:
        inc f
        skip a
      else:
        m.errorTypevar InvalidRematch, prev, a, fs
      return
  if prev.isSymbol and isTypevar(prev.symId) and a.typeKind == InvokeT:
    m.errorTypevar InvalidRematch, prev, a, fs
  elif prev.isSymbol and isTypevar(prev.symId) and sameTrees(prev, a):
    inc f
    skip a
  else:
    m.flags.incl ConcreteMatch
    var prev2 = prev
    linearMatch(m, prev2, a, flags)
    m.flags.excl ConcreteMatch
    inc f

proc linearMatchTree(m: var Match; f, a: var Cursor; fOrig, aOrig: Cursor;
                     flags: set[LinearMatchFlag])

proc matchChildren(m: var Match; f, a: var Cursor; fOrig, aOrig: Cursor;
                   flags: set[LinearMatchFlag]) =
  ## Generic tree: same tag, then match the children pairwise.
  ## Compare tag ids, not raw operands — under `-d:virtualParRi` the
  ## operand carries the sealed jump, which differs whenever the two
  ## subtrees have different token counts (e.g. typevar vs. concrete).
  if f.cursorTagId != a.cursorTagId:
    m.error(InvalidMatch, fOrig, aOrig)
  else:
    let fStart = f
    f = sub(f)
    let aStart = a
    a = sub(a)
    while f.hasMore and a.hasMore and not m.err:
      linearMatchTree m, f, a, fOrig, aOrig, flags
    if not m.err:
      if not f.hasMore and not a.hasMore:
        f = fStart; skip f
        a = aStart; skip a
      else:
        # different child counts
        m.error(InvalidMatch, fOrig, aOrig)

proc linearMatchTree(m: var Match; f, a: var Cursor; fOrig, aOrig: Cursor;
                     flags: set[LinearMatchFlag]) =
  ## Matches a single tree/token of `f` against `a`, advancing both past it.
  ## On mismatch `m.err` is set and the cursors may be left mid-tree —
  ## `linearMatch` restores them from the saved originals. `fOrig`/`aOrig`
  ## are the whole trees of the enclosing `linearMatch`, used for error
  ## reporting exactly like the classic token-wise loop did.
  if f.isSymbol and isTypevar(f.symId):
    # type vars are specal:
    let fs = f.symId
    m.flags.incl GenericArg
    if isStaticTypevar(fs):
      # a value parameter: bind from a bare position; a repeated
      # parameter is an equality check
      if bindStaticTypevar(m, fs, a):
        inc f
        skip a
      else:
        m.error(ConstraintMismatch, f, a)
    elif ConcreteMatch in m.flags:
      # generic param is from provided argument type
      # instead of considering inference, treat as a standalone value
      if matchesConstraint(m, fs, a):
        inc f
        skip a
      else:
        m.error(ConstraintMismatch, f, a)
    elif m.inferred.contains(fs):
      var prev = m.inferred.getOrQuit(fs)
      rematchInferredTypevar(m, fs, prev, f, a, fOrig, aOrig, flags)
    elif matchesConstraint(m, fs, a):
      bindTypevar m, fs, a # Notice: Can introduce modifiers for a type var!
      inc f
      skip a
    else:
      m.error(ConstraintMismatch, f, a)
  elif a.isSymbol and isTypevar(a.symId) and
      (InferActualTypevar in flags or a.symId in m.inferable):
    let aSym = a.symId
    if ConcreteMatch in m.flags:
      if matchesConstraint(m, aSym, f):
        inc a
        skip f
      else:
        m.error(ConstraintMismatch, f, a)
    elif m.inferred.contains(aSym):
      var prev = m.inferred.getOrQuit(aSym)
      m.flags.incl ConcreteMatch
      linearMatch(m, f, prev, flags)
      m.flags.excl ConcreteMatch
      inc a
    elif matchesConstraint(m, aSym, f):
      m.inferred[aSym] = f
      skip f
      inc a
    else:
      m.error(ConstraintMismatch, f, a)
  elif f.kind == a.kind:
    # Atoms are compared by their decoded value, never by the raw token payload:
    # a literal of at most `StrInlineMaxLen` bytes is stored inside its token
    # (so its payload is not a pool id), and a numeric payload is only the low
    # 28 bits (so values differing above that would compare equal).
    template matchAtom(sameValue: bool) =
      if sameValue:
        inc f
        inc a
      else:
        m.error(InvalidMatch, fOrig, aOrig)

    case f.kind
    of DotToken:   matchAtom getInt28(f) == getInt28(a)
    of Ident:      matchAtom f.strId == a.strId
    of StrLit:     matchAtom f.strId == a.strId
    of CharLit:    matchAtom f.charLit == a.charLit
    of IntLit:     matchAtom f.intVal == a.intVal
    of UIntLit:    matchAtom f.uintVal == a.uintVal
    of FloatLit:   matchAtom f.floatVal == a.floatVal
    of SymbolDef:  matchAtom f.symId == a.symId
    of Symbol:     matchAtom sameSymbol(f.symId, a.symId)
    of UnknownToken, EofToken, ParLe, ParRi, ExtendedSuffix, LineInfoLit:
      # Lexical kinds never reach a token buffer and suffix tokens belong to the
      # head they trail (`inc` absorbs them), so this is a malformed tree.
      m.error(InvalidMatch, fOrig, aOrig)
    of TagLit:
      # special cases:
      case f.typeKind
      of RoutineTypes:
        if a.typeKind notin RoutineTypes:
          m.error(InvalidMatch, fOrig, aOrig)
        else:
          var a2 = a # since procTypeMatch does not skip it properly
          procTypeMatch m, f, a2
          skip a # XXX consider when a is (params)
      of IntT, UIntT, FloatT, CharT:
        if a.typeKind != f.typeKind:
          m.error(InvalidMatch, fOrig, aOrig)
        else:
          let fStart = f
          f = sub(f)
          let aStart = a
          a = sub(a)
          let bitsDiffer =
            if ExactBits in flags: cmpExactTypeBits(f, a) != 0
            else: cmpTypeBits(m.context, f, a) != 0
          if bitsDiffer:
            m.error(InvalidMatch, fOrig, aOrig)
          else:
            skip f
            skip a
            # importc part
            while f.pragmaKind in {ImportcP, ImportcppP, HeaderP}:
              skip f
            while a.pragmaKind in {ImportcP, ImportcppP, HeaderP}:
              skip a
            expectParRi m, f, fStart
            expectParRi m, a, aStart
      of CstringT, PointerT:
        if a.typeKind != f.typeKind:
          m.error(InvalidMatch, fOrig, aOrig)
        else:
          let fStart = f
          f = sub(f)
          let aStart = a
          a = sub(a)
          matchNilAnnotations m, f, a, fOrig, aOrig
          # importc/header attrs are an inlined-alias bookkeeping detail,
          # not part of type identity — ignore them on both sides.
          while f.pragmaKind in {ImportcP, ImportcppP, HeaderP}:
            skip f
          while a.pragmaKind in {ImportcP, ImportcppP, HeaderP}:
            skip a
          expectParRi m, f, fStart
          expectParRi m, a, aStart
      of PtrT, RefT:
        if a.typeKind != f.typeKind:
          m.error(InvalidMatch, fOrig, aOrig)
        else:
          let fStart = f
          f = sub(f)
          let aStart = a
          a = sub(a)
          linearMatch m, f, a # match base type
          matchNilAnnotations m, f, a, fOrig, aOrig
          expectParRi m, f, fStart
          expectParRi m, a, aStart
      of ArrayT:
        # An array reached through any enclosing type (`ptr array[N, T]`,
        # `seq[array[N, T]]`, a tuple field, `typedesc[…]`): its index slot is
        # the canonical `0 .. N-1` that only `matchArrayType` knows how to
        # compare with an actual's folded `0 .. 2`. It leaves `a` mid-tree.
        if a.typeKind != ArrayT:
          m.error(InvalidMatch, fOrig, aOrig)
        else:
          let aStart = a
          matchArrayType m, f, a, flags
          if not m.err:
            a = aStart; skip a
      of PluginCallT:
        var expanded = createTokenBuf(16)
        substituteTypevars(expanded, f, m.inferred)
        var deferred = cursorAt(expanded, 0)
        if m.context != nil and m.context.inGenericDefinition == 0 and
            m.context.reexpandDeferredType != nil:
          var resultBuf = createTokenBuf(16)
          m.context.reexpandDeferredType(m.context[], deferred, resultBuf)
          var produced = cursorAt(resultBuf, 0)
          if produced.typeKind == ErrT:
            m.error InvalidMatch, produced, aOrig
          elif produced.typeKind == PluginCallT:
            matchChildren m, f, a, fOrig, aOrig, flags
          else:
            var actual = a
            linearMatch m, produced, actual, flags
            skip f
            skip a
        else:
          matchChildren m, f, a, fOrig, aOrig, flags
      else:
        matchChildren m, f, a, fOrig, aOrig, flags
    else:
      # ParRi/close (classic) or a stray suffix (nifcore) — unreachable: subtree
      # ends are consumed by the bounded scopes above.
      m.error(InvalidMatch, fOrig, aOrig)
  elif f.typeKind == InvokeT and a.isSymbol:
    # Keep in mind that (invok GenericHead Type1 Type2 ...)
    # is tyGenericInvokation in the old Nim. A generic *instance*
    # is always a nominal type ("Symbol") like
    # `(type GeneratedName (invok MyInst ConcreteTypeA ConcreteTypeB) (object ...))`.
    # This means a Symbol can match an InvokT.
    var t = getTypeSection(a.symId)
    if t.kind == TypeY and t.typevars.typeKind == InvokeT:
      linearMatch m, f, t.typevars, flags # skips f
      inc a
    else:
      m.error(InvalidMatch, fOrig, aOrig)
  else:
    m.error(InvalidMatch, fOrig, aOrig)

proc linearMatch(m: var Match; f, a: var Cursor; flags: set[LinearMatchFlag] = {}) =
  let fOrig = f
  let aOrig = a
  linearMatchTree m, f, a, fOrig, aOrig, flags
  if m.err:
    # a mismatch (or an error latched before this call) may have left the
    # cursors mid-tree: resynchronize by skipping both whole trees. For a
    # successful match this lands on the exact same positions the match
    # produced, so it is safe when `m.err` was already set on entry.
    f = fOrig
    a = aOrig
    skip f
    skip a

type
  ProcProperties* = object
    cc*: CallConv
    usesRaises*: bool
    raisesType*: Cursor  # The actual exception type from .raises pragma
    usesClosure*: bool
    usesPassive*: bool

proc extractProcProps*(c: var Cursor): ProcProperties =
  result = ProcProperties(cc: Nimcall, usesRaises: false, usesClosure: false, usesPassive: false)
  if c.substructureKind == PragmasU:
    c.into:
      while c.hasMore:
        let res = callConvKind(c)
        if res != NoCallConv:
          result.cc = res
        elif c.pragmaKind == RaisesP:
          result.usesRaises = true
          # Extract the raises type from the pragma
          var raisesNode = c
          raisesNode = sub(raisesNode) # bounds it, so `hasMore` is exact
          if raisesNode.hasMore:
            result.raisesType = raisesNode
        elif c.pragmaKind == ClosureP:
          result.usesClosure = true
        elif c.pragmaKind == PassiveP:
          result.usesPassive = true
        skip c
  elif c.isDotToken:
    inc c
  else:
    bug "No pragmas found"

func skipRoutinePrefix*(n: var Cursor; kind: TypeKind) =
  ## Skips from a routine type's first child (just inside the opening tag)
  ## to its params slot; mirrors `skipToParams` sans the scope entry.
  if kind in {ProctypeT, ItertypeT}:
    skip n # nilability tag
  else:
    skip n # name
    skip n # export marker
    skip n # pattern
    skip n # generics

proc isRoutineValue(n: Cursor): bool =
  ## A routine symbol, a proc literal included (sem turns it into one). A proc
  ## *value* (a variable, a parameter, a field) has no static routine to give an
  ## env-taking thunk, so it does not convert implicitly to a closure.
  var n = n
  while n.exprKind == ExprX:
    n = sub(n)
    while not isLastSon(n): skip n
  if n.isSymbol:
    let res = tryLoadSym(n.symId)
    result = res.status == LacksNothing and res.decl.symKind in RoutineKinds
  else:
    result = false

proc procTypeMatch(m: var Match; f, a: var Cursor) =
  ## Matches two routine types structurally. `f` ends up past its whole
  ## type tree (also on the error paths); `a` is left just past its pragmas
  ## slot, still inside its tree — every caller works on a copy of `a`.
  ## `m.procArg` is set when `a` is the argument's own type, and is taken here
  ## so that a proc type nested in `a` (a parameter's type) is matched without
  ## it. Only an argument converts nimcall -> closure: the `(toClosure)` wraps
  ## the whole argument, so a proc type inside a tuple, array, pointer or
  ## another proc type is a `.closure` mismatch.
  assert f.typeKind in RoutineTypes
  let arg = m.procArg
  m.procArg = default(Cursor)
  let fKind = f.typeKind
  let fIsProctype = fKind in {ProctypeT, ItertypeT}
  let fStart = f
  f = sub(f)
  skipRoutinePrefix f, fKind
  assert a.typeKind in RoutineTypes
  let aKind = a.typeKind
  a = sub(a)
  skipRoutinePrefix a, aKind
  var hasParams = 0
  let fHasParamsList = f.substructureKind == ParamsU
  let aHasParamsList = a.substructureKind == ParamsU
  var fps = default(Cursor)
  var aps = default(Cursor)
  if fHasParamsList:
    fps = f
    f = sub(f)
    if f.hasMore: inc hasParams
  if aHasParamsList:
    aps = a
    a = sub(a)
    if a.hasMore: inc hasParams, 2
  if hasParams == 3:
    while f.hasMore and a.hasMore:
      var fParam = takeLocal(f, SkipFinalParRi)
      var aParam = takeLocal(a, SkipFinalParRi)
      assert isParamLike(fParam.kind)
      assert isParamLike(aParam.kind)
      linearMatch m, fParam.typ, aParam.typ
    if not f.hasMore:
      if not a.hasMore:
        discard "ok"
      else:
        m.error FormalParamsMismatch, f, a
        skipUntilEnd a
    else:
      m.error FormalParamsMismatch, f, a
      skipUntilEnd f
      skipUntilEnd a
  elif hasParams == 2:
    m.error FormalParamsMismatch, f, a
    skipUntilEnd a
  elif hasParams == 1:
    m.error FormalParamsMismatch, f, a
    skipUntilEnd f

  # close the params scopes; a DotToken params slot is just skipped:
  if fHasParamsList: f = fps; skip f
  else: inc f
  if aHasParamsList: a = aps; skip a
  else: inc a

  # match return types:
  let fret = typeKind f
  let aret = typeKind a
  if fret == aret and fret == VoidT:
    skip f
    skip a
  else:
    linearMatch m, f, a
  # match calling conventions:
  let fcc = extractProcProps(f)
  let acc = extractProcProps(a)
  if fcc.cc != acc.cc:
    m.error CallConvMismatch, f, a
  elif fcc.usesRaises != acc.usesRaises:
    m.error RaisesMismatch, f, a
  elif (fcc.usesClosure != acc.usesClosure) and
      (not fcc.usesClosure or acc.cc != Nimcall or cursorIsNil(arg)):
    m.error ClosureMismatch, f, a
  elif fcc.usesPassive != acc.usesPassive:
    m.error PassiveMismatch, f, a
  if not m.err and fcc.usesClosure and not acc.usesClosure and
      not isRoutineValue(arg):
    m.error NotARoutineToClosure, fStart, a
  if not m.err and fcc.usesClosure and not acc.usesClosure:
    m.args.addParLe ToClosureX, m.argInfo
    inc m.opened
    inc m.convCosts
  # XXX consider when f or a is (params):
  if not fIsProctype:
    skip f, SkipEffects # effects
    skip f, SkipBody # body
    #skip a # effects
    #skip a # body
  expectParRi m, f, fStart
  # `a` is deliberately left inside its tree (see the contract above)

func commonType(f, a: Cursor): Cursor =
  # XXX Refine
  result = a


proc useArg(m: var Match; arg: CallArg; f: Cursor) =
  if m.resolvedChoice != SymId(0):
    m.args.addSymUse(m.resolvedChoice, m.argInfo)
    m.resolvedChoice = SymId(0)
  elif f.typeKind == UntypedT and not cursorIsNil(arg.orig):
    # pass arg tree before semchecking to untyped args:
    m.args.addSubtree arg.orig
  else:
    m.args.addSubtree arg.n

proc singleArgImpl(m: var Match; f: var Cursor; arg: CallArg)
proc isEmptyContainer*(n: Cursor): bool

proc inheritedBase(fbase, asym: SymId; depth: var int): Cursor =
  ## Walks up the inheritance chain of the object type `asym` to the first
  ## parent that is `fbase` or an instance of the generic `fbase`. Returns that
  ## parent as written in the `object of` clause, without `ref`/`ptr`, and its
  ## distance from `asym` in `depth`; a nil cursor when there is none.
  result = default(Cursor)
  depth = 1
  var objbody = objtypeImpl(asym)
  while true:
    let od = asObjectDecl(objbody)
    if od.kind != ObjectT:
      return default(Cursor)
    var parent = od.parentType
    if parent.typeKind in {RefT, PtrT}:
      inc parent
    var psym = SymId(0)
    var pbase = SymId(0)
    if parent.typeKind == InvokeT:
      var base = parent
      inc base
      psym = base.symId
      pbase = psym
    elif parent.isSymbol:
      psym = parent.symId
      pbase = skipTypeInstSym(psym)
    else:
      return default(Cursor)
    if sameSymbol(fbase, pbase):
      return parent
    inc depth
    objbody = objtypeImpl(psym)

proc matchObjectInheritance*(m: var Match; f, a: Cursor; fsym, asym: SymId; ptrKind: TypeKind) =
  let fbase = skipTypeInstSym(fsym)
  var diff = 0
  let parent = inheritedBase(fbase, asym, diff)
  if cursorIsNil(parent):
    m.error InvalidMatch, f, a
    return
  let psym = if parent.typeKind == InvokeT: parent.childCursor.symId else: parent.symId
  if f.typeKind != InvokeT and fsym != fbase and psym != skipTypeInstSym(psym) and
      not sameSymbol(fsym, psym):
    # both are instances of the same generic: `Parent[int]` is not a
    # `Parent[string]`
    m.error InvalidMatch, f, a
    return
  if f.typeKind == InvokeT:
    # infer generic params
    # XXX might need to use something like `bindSubsInvokeArgs` here
    # if `parent` contains generic parameters of the object type
    var f2 = f
    var p2 = parent
    linearMatch m, f2, p2

  m.args.addParLe BaseobjX, m.argInfo
  if FlippedMatch in m.flags:
    if ptrKind != NoType: m.args.addParLe(ptrKind, a.info)
    m.args.addSubtree a
    if ptrKind != NoType: m.args.addParRi()
    m.args.addIntLit -diff, m.argInfo
    dec m.inheritanceCosts, diff
  else:
    if ptrKind != NoType: m.args.addParLe(ptrKind, f.info)
    m.args.addSubtree f
    if containsGenericParams(f):
      # needs to be instantiated, reuse GenericConverter
      m.flags.incl GenericConverter
    if ptrKind != NoType: m.args.addParRi()
    m.args.addIntLit diff, m.argInfo
    inc m.inheritanceCosts, diff
  inc m.opened
  if m.skippedMod == OutT:
    m.error UnavailableSubtypeRelation, f, a
  elif m.skippedMod == MutT and ptrKind != NoType:
    # a `var ptr B` / `var ref B` may be assigned a `B` the caller reads as `D`
    m.error InvalidMatch, f, a

proc matchObjectTypes(m: var Match; f: var Cursor, a: Cursor; ptrKind: TypeKind) =
  if f.isSymbol:
    # consider object sym as instantiated, can only match another object sym
    # (generic base sym case handled in `matchesConstraint`)
    if a.kind != Symbol:
      m.error InvalidMatch, f, a
    elif sameSymbol(f.symId, a.symId):
      discard "direct match, no annotation required"
    elif not isObjectType(a.symId):
      m.error InvalidMatch, f, a
    else:
      matchObjectInheritance m, f, a, f.symId, a.symId, ptrKind
    inc f
  elif f.typeKind == InvokeT:
    # check if the types are compatible first before checking for inheritance
    var aInvoke = a
    if a.isSymbol:
      let ad = getTypeSection(a.symId)
      if ad.kind == TypeY and ad.typevars.typeKind == InvokeT:
        aInvoke = ad.typevars
    var fBase = f
    inc fBase
    if aInvoke.typeKind == InvokeT:
      var aBase = aInvoke
      inc aBase
      if sameSymbol(fBase.symId, aBase.symId):
        linearMatch m, f, aInvoke
      else:
        let fsym = fBase.symId
        let asym = if a.isSymbol: a.symId else: aBase.symId
        matchObjectInheritance m, f, a, fsym, asym, ptrKind
        skip f
    else:
      # already checked that this is an object type
      assert a.isSymbol
      let fsym = fBase.symId
      let asym = a.symId
      matchObjectInheritance m, f, a, fsym, asym, ptrKind
      skip f

proc tryMatchEnumChoice*(choice: Cursor; enumTypeSym: SymId): SymId =
  ## Try to find a unique enum field in the OchoiceX that matches the given enum type.
  result = SymId(0)
  var matchCount = 0
  var a = choice.childCursor
  while a.hasMore:
    if a.isSymbol:
      let res = tryLoadSym(a.symId)
      if res.status == LacksNothing and res.decl.symKind == EfldY:
        let fieldType = asLocal(res.decl).typ
        if fieldType.isSymbol and sameSymbol(fieldType.symId, enumTypeSym):
          result = a.symId
          inc matchCount
    inc a
  if matchCount != 1:
    result = SymId(0)

proc procTypeOfRoutineSym(sym: SymId; buf: var TokenBuf): bool =
  ## Build the structural proc type of a routine symbol into `buf` so it can be
  ## compared against a formal proc type with `procTypeMatch`.
  let res = tryLoadSym(sym)
  result = false
  if res.status == LacksNothing and res.decl.symKind in RoutineKinds and
      not asRoutine(res.decl).hasNoAddress:
    let r = asRoutine(res.decl)
    buf.addParLe ProctypeT
    buf.addDotToken() # nilability tag
    buf.addSubtree r.params
    buf.addSubtree r.retType
    buf.addSubtree r.pragmas
    buf.addParRi()
    result = true

proc routineHasClosure(sym: SymId): bool =
  ## Whether the routine declaration itself carries `{.closure.}`.
  let res = tryLoadSym(sym)
  result = res.status == LacksNothing and res.decl.symKind in RoutineKinds and
           hasPragma(asRoutine(res.decl).pragmas, ClosureP)

proc typeHasClosure(t: Cursor): bool =
  var t = t
  if t.isSymbol:
    t = typeImpl(t.symId)
  result = procHasPragma(t, ClosureP)

proc needsClosureConversion*(formal: Cursor; sym: SymId): bool =
  ## A symbol choice narrowed against a routine type is emitted as the bare
  ## routine symbol, so the `toClosure` that `procTypeMatch` adds for a direct
  ## argument has to be added by the caller: the formal is a closure and the
  ## chosen routine is not.
  result = typeHasClosure(formal) and not routineHasClosure(sym)

proc tryMatchProcChoice*(context: ptr SemContext; choice, f: Cursor): SymId =
  ## Find the unique overload in the OchoiceX/CchoiceX `choice` whose proc type
  ## matches the formal proc type `f`, returning SymId(0) if zero or more than
  ## one candidate matches. Resolves an overloaded routine passed where a `proc`
  ## type is expected (nim-lang/nimony#1973).
  result = SymId(0)
  var matchCount = 0
  var a = choice.childCursor
  while a.hasMore:
    if a.isSymbol:
      var buf = createTokenBuf(16)
      if procTypeOfRoutineSym(a.symId, buf):
        var ac = beginRead(buf)
        if ac.typeKind in RoutineTypes:
          var trial = createMatch(context)
          var fc = f
          trial.procArg = a
          procTypeMatch(trial, fc, ac)
          if not trial.err:
            result = a.symId
            inc matchCount
    skip a
  if matchCount != 1:
    result = SymId(0)

proc tryNarrowChoice*(context: ptr SemContext; choice, expected: Cursor): SymId =
  ## Narrows a symbol choice by the expected type: an enum type selects the
  ## enum field of that type, a routine type selects the overload with that
  ## signature. A named type is followed to its implementation, so a formal
  ## declared as `MyIter` narrows exactly like the `iterator(...)` it aliases.
  ## Returns `SymId(0)` when the expectation leaves zero or several candidates.
  result = SymId(0)
  var t = expected
  if t.isSymbol:
    let s = t.symId
    let impl = typeImpl(s)
    if impl.typeKind in {EnumT, HoleyEnumT, AnumT}:
      result = tryMatchEnumChoice(choice, s)
    elif impl.typeKind in RoutineTypes:
      result = tryMatchProcChoice(context, choice, impl)
  elif t.typeKind in RoutineTypes:
    result = tryMatchProcChoice(context, choice, t)

proc matchSymbol(m: var Match; f: Cursor; arg: CallArg) =
  var a = skipModifier(arg.typ)
  let fs = f.symId
  if isTypevar(fs):
    m.flags.incl GenericArg
    # a typevar binds `owned X` as it is, so that `move` and friends keep
    # the ownership (RFC #575):
    a = arg.typ
    if a.isTagLit and a.typeKind in TypeModifiers: inc a
    if isStaticTypevar(fs):
      # a value parameter is not a type; it cannot be a parameter's type
      m.error InvalidMatch, f, a
    elif ConcreteMatch in m.flags:
      # generic param is from provided argument type
      # instead of considering inference, treat as a standalone value
      if not matchesConstraint(m, fs, a):
        m.error ConstraintMismatch, f, a
    elif m.inferred.contains(fs):
      var prev = m.inferred.getOrQuit(fs)
      if prev.isSymbol and isTypevar(prev.symId) and a.typeKind == InvokeT:
        m.errorTypevar InvalidRematch, prev, a, fs
      elif prev.isSymbol and isTypevar(prev.symId) and sameTrees(prev, a):
        discard "same typevar binding"
      else:
        m.flags.incl ConcreteMatch
        singleArgImpl(m, prev, arg)
        m.flags.excl ConcreteMatch
    elif IgnoreConstraints in m.flags or matchesConstraint(m, fs, a):
      # `IgnoreConstraints` is set only by `mutualGenericMatch`'s crosswise
      # specificity probe: there the candidates already matched the real call,
      # so we measure which formal is more specialized without re-validating
      # the constraint (a concrete `int` arg need not satisfy `T`'s concept).
      bindTypevar m, fs, a
    else:
      m.error ConstraintMismatch, f, a
  elif isObjectType(fs):
    var f = f
    matchObjectTypes m, f, a, NoType
  elif isConceptSym(fs):
    if not matchConceptSym(m, fs, a):
      m.error InvalidMatch, f, a
  else:
    if a.typeKind == RangetypeT and m.skippedMod notin {MutT, OutT}:
      inc a # subrange match: `range[T]` matches when `T` matches exactly
      inc m.inheritanceCosts
    # fast check that works for aliases too:
    if a.isSymbol and sameSymbol(a.symId, fs):
      discard "perfect match"
    elif (let fdecl = tryLoadSym(fs);
          fdecl.status != LacksNothing or fdecl.decl.stmtKind != TypeS):
      # `fs` names something that is not a type declaration — e.g. a template
      # parameter left in type position (`symKind == ParamY`) while a template
      # body is semchecked generically. It is not a valid formal type, so no
      # argument can match it: reject with the normal diagnostic rather than
      # asserting in `typeImpl`. (An instantiation with a concrete type binds
      # `fs` to a real type and never reaches this branch.)
      m.error InvalidMatch, f, a
    else:
      var impl = typeImpl(fs)
      if impl.isTagLit and impl.cursorTagId == nifpools.ErrT:
        m.error InvalidMatch, f, a
      else:
        if impl.typeKind == DistinctT:
          m.error InvalidMatch, f, a
        elif impl.typeKind in {EnumT, HoleyEnumT, AnumT}:
          if arg.n.exprKind == OchoiceX:
            let matchedSym = tryMatchEnumChoice(arg.n, fs)
            if matchedSym != SymId(0):
              m.resolvedChoice = matchedSym
              return
          m.error InvalidMatch, f, a
        else:
          singleArgImpl(m, impl, arg)

func incIntegralWidenCost(m: var Match; kind: TypeKind; narrowing, intLit, floatLit: bool) =
  ## Every widening costs the same, whatever its target width: preferring
  ## `int32` over `int64` for an `int16` argument is not decided here but by
  ## specificity in `mutualGenericMatch` (`int32` converts to `int64`, not the
  ## other way round). A per-width cost would let the platform type win any
  ## multi-argument call (nim-lang/nimony#2869).
  if intLit and kind in {IntT, UIntT, FloatT}:
    inc m.intLitCosts
  elif floatLit and kind == FloatT:
    inc m.intLitCosts
  elif narrowing:
    inc m.convCosts # `lenientFloats` narrowing loses precision
  else:
    inc m.intConvCosts

proc checkIntLitRange(context: ptr SemContext; f: Cursor; intLit: Cursor): bool =
  if f.typeKind == FloatT:
    result = true
  else:
    let i = createXint(intLit.intVal)
    result = i >= firstOrd(context[], f) and i <= lastOrd(context[], f)

func checkFloatLitRange(context: ptr SemContext; f: Cursor; floatLit: Cursor): bool =
  if f.typeKind in {IntT, UIntT}:
    result = false
  else:
    var f = f
    inc f # skip to size
    let bits = typebits(f.load)
    if bits == 32:
      # A float literal adapts to a `float32` operand like an int literal
      # adapts to an `int8` one: it must be in range, not exactly
      # representable -- `22.2'f32` is not exact either. An exactness rule
      # makes `x * 0.1` a `float64` while `x * 0.5` stays `float32`
      # (nim-lang/nimony#2864).
      let val = floatLit.floatVal
      result = abs(val) <= 3.4028234663852886e38 # float32.high
    else:
      result = true

func skipExpr*(n: Cursor): Cursor =
  result = n
  while result.exprKind in {ExprX, ParX}:
    result = sub(result) # bound the last-son scan below
    var next = result
    while next.hasMore:
      result = next
      skip next

proc matchIntegralType(m: var Match; f: var Cursor; arg: CallArg) =
  var a = skipModifier(arg.typ)
  # A range value matches its base type, but a `var`/`out` formal also
  # writes back, so it needs the exact type: the callee could store a
  # value outside the range.
  let fromRange = a.typeKind == RangetypeT
  if fromRange:
    inc a # skip to base type
  let ex = skipExpr(arg.n)
  let isIntLit = f.typeKind != CharT and
    ex.isIntLit and sameTrees(a, m.context.types.intType)
  let isFloatLit = f.typeKind != CharT and
    ex.kind == FloatLit and sameTrees(a, m.context.types.floatType)
  let sameKind = a.isTagLit and f.cursorTagId == a.cursorTagId
  let aType = a
  if sameKind or isIntLit or isFloatLit:
    inc a
  else:
    m.error InvalidMatch, f, a
    return
  let forig = f
  let fStart = f
  f = sub(f)
  let cmp = cmpTypeBits(m.context, f, a)
  # With `.feature: "lenientFloats".` a wider float *value* (not just a literal)
  # may be narrowed to a smaller float formal, e.g. a `float64` constant passed
  # to a `float32` parameter (nim-lang/nimony#1899). Float-only and opt-in,
  # since the narrowing can silently lose precision.
  let lenientFloat = sameKind and forig.typeKind == FloatT and cmp < 0 and
    m.context != nil and LenientFloatsFeature in m.context.features
  if cmp == 0 and sameKind:
    if fromRange and m.skippedMod in {MutT, OutT}:
      m.error InvalidMatch, forig, skipModifier(arg.typ)
  elif cmp > 0 or lenientFloat or
      (isIntLit and checkIntLitRange(m.context, forig, ex)) or
      (isFloatLit and checkFloatLitRange(m.context, forig, ex)):
    # f has more bits than a, great!
    if m.skippedMod in {MutT, OutT}:
      m.error ImplicitConversionNotMutable, forig, forig
    else:
      m.args.addParLe HconvX, m.argInfo
      m.args.addSubtree forig
      incIntegralWidenCost m, forig.typeKind, cmp < 0 and not (isIntLit or isFloatLit),
        isIntLit, isFloatLit
      inc m.opened
  else:
    m.error InvalidMatch, forig, aType
  if f.hasMore: inc f # past the bits
  while f.pragmaKind in {ImportcP, ImportcppP, HeaderP}:
    skip f
  expectParRi m, f, fStart

func symbolicArrayLength(f: Cursor): Cursor =
  ## `semArrayType` stores a still-symbolic array length as the canonical index
  ## range `0 .. len-1`, so that a generic `array[N, T]` has the same shape as
  ## every instance of it. Recover `len` from that shape -- overload resolution
  ## binds a value parameter from the actual's length and needs the bare
  ## expression back. The match is strict: only `(rangetype _ 0 (sub _ len 1))`
  ## yields a cursor, every other index type yields nil.
  result = default(Cursor)
  if f.typeKind == RangetypeT:
    var lo = f
    inc lo # tag
    skip lo # base type
    if lo.kind == IntLit and lo.intVal == 0:
      var hi = lo
      skip hi # first bound
      if hi.exprKind == SubX:
        var lenExpr = hi
        inc lenExpr # tag
        skip lenExpr # type
        var one = lenExpr
        skip one # the length expression
        if one.kind == IntLit and one.intVal == 1:
          result = lenExpr

proc matchArrayType(m: var Match; f: var Cursor; a: var Cursor;
                    flags: set[LinearMatchFlag] = {}) =
  if a.typeKind == ArrayT:
    var a1 = a
    var f1 = f
    inc a1
    inc f1
    skip a1
    skip f1
    # fold already-bound value typevars first (`array[R * C, T]`), falling back
    # to the plain array-length ordinal for concrete/rangetype lengths.
    var fLen = foldValueExpr(m, f1)
    if fLen.isNaN:
      fLen = lengthOrd(m.context[], f1)
    var aLen = foldValueExpr(m, a1)
    if aLen.isNaN:
      aLen = lengthOrd(m.context[], a1)
    if fLen.isNaN or aLen.isNaN:
      let fLenExpr = if fLen.isNaN: symbolicArrayLength(f1) else: default(Cursor)
      if not cursorIsNil(fLenExpr) and not aLen.isNaN:
        # The formal's length is still symbolic (`array[N, T]`, stored as
        # `0 .. N-1`) while the actual's is known: match the element types and
        # then bind the length from the actual's index type. `staticValueToBind`
        # turns that `rangetype` back into its length, so `N` binds `3` for an
        # `array[3, T]` argument -- which is what a plain `linearMatch` over the
        # index slot did before the slot was canonicalized.
        let fStart = f
        f = sub(f)
        inc a
        linearMatch m, f, a, flags # element types; `a` lands on the index type
        if not m.err:
          var fl = fLenExpr
          linearMatch m, fl, a
        skip f # index type
        expectParRi m, f, fStart
      else:
        # both lengths symbolic (a generic body checked against itself), or a
        # concrete formal against a symbolic actual: compare structurally.
        # Not `linearMatch`, which would route the array right back here.
        let fOrig = f
        let aOrig = a
        matchChildren m, f, a, fOrig, aOrig, flags
        if m.err:
          f = fOrig; skip f
          a = aOrig; skip a
    elif fLen == aLen:
      let fStart = f
      f = sub(f)
      inc a
      linearMatch m, f, a, flags # element types
      skip f # index type
      expectParRi m, f, fStart
    else:
      m.error InvalidMatch, f, a
  else:
    m.error InvalidMatch, f, a

proc tryTypeSymbolBase(a: var Cursor): bool =
  # returns false if non-type symbol declaration was found
  result = false
  var i = 0
  while a.isSymbol:
    let decl = getTypeSection(a.symId)
    if decl.kind == TypeY:
      if decl.body.isSymbol:
        a = decl.body
      else:
        a = decl.typevars
    else:
      return false
    inc i
    if i == 20: break
  result = true

proc isSomeSeqType*(a: Cursor, elemType: var Cursor): bool =
  # check that `a` is either an instantiation of seq or an invocation to it
  result = false
  var a = a
  if not tryTypeSymbolBase(a):
    return false
  if a.typeKind == InvokeT:
    inc a # tag
    result = a.isSymbol and pool.symString(a.symId) == SeqHeadName
    if result:
      inc a
      elemType = a

proc isSomeSeqType*(a: Cursor): bool {.inline.} =
  var dummy = default(Cursor)
  result = isSomeSeqType(a, dummy)

proc isArrayOrSeqType*(a: Cursor, elemType: var Cursor): bool =
  ## An array or seq: the containers that fill a `varargs` slot as an
  ## `openArray` when they are its only argument.
  if a.typeKind == ArrayT:
    elemType = a
    inc elemType
    result = true
  else:
    result = isSomeSeqType(a, elemType)

proc isSomeOpenArrayType*(a: Cursor, elemType: var Cursor): bool =
  # check that `a` is either an instantiation of openArray or an invocation to it
  result = false
  var a = a
  if not tryTypeSymbolBase(a):
    return false
  if a.typeKind == InvokeT:
    inc a # tag
    result = a.isSymbol and pool.symString(a.symId) == "openArray.0." & SystemModuleSuffix
    if result:
      inc a
      elemType = a

proc isSomeOpenArrayType*(a: Cursor): bool {.inline.} =
  var dummy = default(Cursor)
  result = isSomeOpenArrayType(a, dummy)

func getTupleFieldTypeSkipTypedesc(c: Cursor): Cursor =
  result = getTupleFieldType(c)
  if result.typeKind == TypedescT:
    inc result

proc isMutableLvalue(n: Cursor): bool =
  ## True for expressions that resolve to a mutable storage location, i.e.
  ## that can be passed to a `var T` / `out T` parameter. Mirrors old Nim's
  ## `isLValue` (assignable lvalue): VarY-class symbols and paths through
  ## them, params declared `var`/`out`/`lent`, and paths rooted at a call
  ## returning `var T` / `lent T`. Excludes `let`/`const` (addressable but
  ## not assignable). Local to sigmatch — derefs.nim's `isAddressable` is
  ## too permissive (accepts LetY) and lives behind a circular import.
  result = false
  var n = n
  while true:
    case n.exprKind
    of DotX, AtX, ArratX, TupatX, ParX, PatX, DdotX:
      inc n
    of DconvX:
      inc n
      skip n # type
    of BaseobjX:
      inc n
      skip n # intlit
      skip n # type
    of CallKinds:
      inc n # past CallKinds tag
      if n.kind != Symbol: return false
      let r = tryLoadSym(n.symId)
      if r.status != LacksNothing: return false
      var decl = r.decl
      if decl.typeKind notin RoutineTypes: return false
      skipToReturnType decl
      return decl.typeKind in {MutT, LentT}
    else: break
  if not (n.isSymbol or n.isSymbolDef):
    return false
  let res = tryLoadSym(n.symId)
  if res.status != LacksNothing: return false
  let local = asLocal(res.decl)
  case local.kind
  of VarY, GvarY, TvarY, ResultY, CursorY, PatternvarY:
    result = true
  of ParamY, StaticParamY:
    # plain-`T` params are immutable copies; `var`/`out`/`lent` aren't
    result = local.typ.typeKind in {MutT, OutT, LentT}
  else:
    result = false

proc inferArgTypevar(m: var Match; f: var Cursor; arg: CallArg; aSym: SymId) =
  ## The argument's type is the inferable typevar `aSym` (see
  ## `Match.inferable`): a first use binds it to the formal, a later use must
  ## agree with what it was bound to.
  if m.inferred.contains(aSym):
    let prev = m.inferred.getOrQuit(aSym)
    m.flags.incl ConcreteMatch
    singleArgImpl(m, f, CallArg(n: arg.n, typ: prev, orig: arg.orig))
    m.flags.excl ConcreteMatch
  elif matchesConstraint(m, aSym, f):
    m.inferred[aSym] = f
    skip f
  else:
    m.error ConstraintMismatch, f, arg.typ

proc inferableArgTypevar(m: Match; f: Cursor; arg: CallArg): SymId =
  ## The typevar to infer from `f`, or `NoSymId` when `arg` is not an inferable
  ## typevar or `f` is not yet the shape it can bind to: a modifier is peeled
  ## by `singleArgOnFormal` first, and a typevar formal binds the arg the usual
  ## way. An arg-side modifier is irrelevant to the binding and dropped.
  ## Under `ConcreteMatch` a typevar formal is the type an earlier argument
  ## bound it to, so it is a fixed type the arg can be bound to as well.
  result = NoSymId
  if m.inferable.len > 0:
    let a = skipModifier(arg.typ)
    if a.isSymbol and a.symId in m.inferable and
        f.typeKind notin {MutT, OutT, SinkT, LentT} and
        not (f.isSymbol and isTypevar(f.symId) and ConcreteMatch notin m.flags):
      result = a.symId

proc isFreshOwnable(n: Cursor): bool =
  ## Expressions that produce a reference nobody else holds yet. These may
  ## initialize an `owned` location even where the expression itself is not
  ## typed as `owned` (modules without `.feature: "ownedRefs"`, lambdas).
  var n = n
  while n.exprKind in {HconvX, ExprX, ParX}:
    let start = n
    n = sub(n) # bound the last-son scan
    if start.exprKind == HconvX: skip n # the type
    var next = n
    while next.hasMore:
      n = next
      skip next
  case n.kind
  of Symbol:
    let res = tryLoadSym(n.symId)
    result = res.status == LacksNothing and isRoutine(res.decl.symKind)
  of SymbolDef:
    result = false
  of TagLit:
    case n.exprKind
    of OconstrX, NewobjX, NewrefX, NilX: result = true
    else:
      result = n.stmtKind in {ProcS, FuncS, IteratorS}
  else:
    result = false

proc singleArgOnFormal(m: var Match; f: var Cursor; arg: CallArg)

proc singleArgImpl(m: var Match; f: var Cursor; arg: CallArg) =
  ## Entry for matching one argument against the formal `f`, and the point every
  ## refinement of the formal re-enters through: `singleArgOnFormal` peels a
  ## modifier, resolves an alias, replaces a bound typevar or picks a typeclass
  ## branch and comes back here with the narrower formal. The one decision
  ## taken here — is the argument an inferable typevar that this formal now
  ## binds? — depends on that shape, so it has to be re-asked at each step.
  let aSym = inferableArgTypevar(m, f, arg)
  if aSym != NoSymId:
    inferArgTypevar(m, f, arg, aSym)
  else:
    singleArgOnFormal(m, f, arg)

proc singleArgOnFormal(m: var Match; f: var Cursor; arg: CallArg) =
  ## Matches `arg` by the shape of the formal `f`. Every recursion goes through
  ## `singleArgImpl`, never directly back here.
  var fElem = default(Cursor)
  if arg.typ.typeKind == VarargsT and isSomeOpenArrayType(f, fElem):
    # a forwarded `varargs[U]` parameter is an `openArray[U]`, whether the
    # formal is spelled `(invoke openArray T)` or is an instance symbol
    var aElem = arg.typ
    aElem = sub(aElem) # bounded: nothing remains at a bare `(varargs)`
    if aElem.hasMore:
      linearMatch m, fElem, aElem
      # as in `varargsMatch`: an overload taking the slot as `varargs` wins
      inc m.convertedArgs
    else:
      m.error InvalidMatch, f, arg.typ
    skip f
    return
  case f.kind
  of Symbol:
    matchSymbol m, f, arg
    inc f
  of TagLit:
    let fk = f.typeKind
    case fk
    of OwnedT:
      # RFC #575: shared cannot be upgraded to unique, except for a fresh
      # value which has no other owner yet.
      var a = arg.typ
      if a.typeKind in {MutT, OutT, SinkT, LentT}:
        inc a
      if a.typeKind == OwnedT:
        inc a
      elif not isFreshOwnable(arg.n) and a.typeKind != NiltT:
        m.error InvalidMatch, f, a
      elif a.typeKind in RoutineTypes and not containsGenericParams(f):
        # keep the `owned` target visible as a conversion: once lambda lifting
        # has produced the environment, the duplifier checks that it is
        # acyclic, which `owned` closures promise:
        m.args.addParLe HconvX, m.argInfo
        m.args.addSubtree f
        inc m.opened
      let fStart = f
      f = sub(f)
      singleArgImpl m, f, CallArg(n: arg.n, typ: a, orig: arg.orig)
      expectParRi m, f, fStart
    of MutT, OutT, SinkT, LentT:
      var a = arg.typ
      m.skippedMod = f.typeKind
      if a.typeKind in {MutT, OutT, SinkT, LentT}:
        inc a
      else:
        if fk in {MutT, OutT} and m.context != nil and
            VarToverloadsFeature in m.context.features and
            not isMutableLvalue(arg.n):
          # Mirror old Nim's `kVarNeeded`: a `var T`/`out T` formal cannot
          # consume a non-lvalue arg. Without this rejection the new
          # `mutualGenericMatch` tiebreaker would always pick the `var T`
          # overload, leaving the immutable case for a later pass to
          # diagnose.
          m.error VarNeeded, f, arg.typ
      let fStart = f
      f = sub(f)
      singleArgImpl m, f, CallArg(n: arg.n, typ: a, orig: arg.orig)
      expectParRi m, f, fStart
    of IntT, UIntT, FloatT, CharT:
      matchIntegralType m, f, arg # consumes the whole tree, incl. the close
    of BoolT:
      var a = skipModifier(arg.typ)
      if a.typeKind == RangetypeT and m.skippedMod notin {MutT, OutT}:
        inc a # subrange match
        inc m.inheritanceCosts
      if a.typeKind != fk:
        m.error InvalidMatch, f, a
      let fStart = f
      f = sub(f)
      expectParRi m, f, fStart
    of InvokeT:
      var a = skipModifier(arg.typ)
      if isObjectType(f) and isObjectType(a):
        # specialized to handle inheritance
        matchObjectTypes m, f, a, NoType
      else:
        # handled in linearMatch
        linearMatch m, f, a
    of RangetypeT:
      # A `range[lo..hi]` matches structurally on its *base type* only; whether
      # a value actually fits the bounds (and whether one range is a subset of
      # another) is a proof obligation discharged later by the contracts engine
      # (see `checkRangeAssign` in contracts_njvl.nim), not a type-match failure
      # here. This deliberately accepts legal narrowings such as
      # `range[2..5]` -> `range[0..10]` that an exact-tree match would reject.
      var a = skipModifier(arg.typ)
      if m.skippedMod in {MutT, OutT}:
        # a `var`/`out` formal writes back: the argument must have
        # the same range, not only the same base type
        linearMatch m, f, a
      elif a.typeKind == RangetypeT:
        var fb = f
        var ab = a
        inc fb # -> formal base type
        inc ab # -> arg base type
        linearMatch m, fb, ab # base types must be compatible
        skip f # consume the whole formal range type
      else:
        let fStart = f # -> base type
        f = sub(f)
        if f.typeKind in {IntT, UIntT, FloatT} and not sameTrees(f, a) and
            skipExpr(arg.n).kind in {IntLit, FloatLit}:
          # a literal fits the base type as it fits that type itself:
          # `5` for `range[0'i8 .. 100'i8]`. The cost keeps `p(5)` picking
          # `p(x: int8)` over `p(x: range[0'i8 .. 100'i8])`.
          matchIntegralType m, f, arg # consumes the base type
          inc m.inheritanceCosts
        else:
          linearMatch m, f, a
        skip f # lo bound
        skip f # hi bound
        expectParRi m, f, fStart
    of ArrayT:
      var a = skipModifier(arg.typ)
      matchArrayType m, f, a
    of SetT, UarrayT:
      var a = skipModifier(arg.typ)
      linearMatch m, f, a
    of PluginCallT:
      var expanded = createTokenBuf(16)
      substituteTypevars(expanded, f, m.inferred)
      var deferred = cursorAt(expanded, 0)
      if m.context == nil or m.context.inGenericDefinition > 0 or
          m.context.reexpandDeferredType == nil:
        var a = skipModifier(arg.typ)
        linearMatch m, f, a
      else:
        var resultBuf = createTokenBuf(16)
        m.context.reexpandDeferredType(m.context[], deferred, resultBuf)
        var produced = cursorAt(resultBuf, 0)
        if produced.typeKind == ErrT:
          m.error InvalidMatch, produced, arg.typ
        elif produced.typeKind == PluginCallT:
          var a = skipModifier(arg.typ)
          linearMatch m, f, a
        else:
          var a = skipModifier(arg.typ)
          linearMatch m, produced, a
          skip f
    of CstringT:
      var a = skipModifier(arg.typ)
      if a.typeKind == NiltT:
        discard "ok"
        let fStart = f
        f = sub(f)
        expectPtrParRi m, f, fStart
      elif isStringType(a) and skipConstString(skipExpr(arg.n)).isStringLit:
        m.args.addParLe HconvX, m.argInfo
        m.args.addSubtree f
        inc m.opened
        inc m.convCosts
        let fStart = f
        f = sub(f)
        expectPtrParRi m, f, fStart
      elif a.typeKind == CstringT:
        let fStart = f
        f = sub(f)
        let aStart = a
        a = sub(a)
        expectPtrParRi m, f, fStart
        expectPtrParRi m, a, aStart
      else:
        m.error InvalidMatch, f, a
    of PointerT:
      var a = skipModifier(arg.typ)
      case a.typeKind
      of NiltT:
        discard "ok"
        let fStart = f
        f = sub(f)
        expectPtrParRi m, f, fStart
      of PtrT, CstringT, RoutineTypes:
        m.args.addParLe HconvX, m.argInfo
        m.args.addSubtree f
        inc m.opened
        inc m.convCosts
        let fStart = f
        f = sub(f)
        expectPtrParRi m, f, fStart
      of PointerT:
        let fStart = f
        f = sub(f)
        let aStart = a
        a = sub(a)
        expectPtrParRi m, f, fStart
        expectPtrParRi m, a, aStart
      else:
        m.error InvalidMatch, f, a
    of PtrT, RefT:
      var a = skipModifier(arg.typ)
      let ak = a.typeKind
      if ak == NiltT:
        discard "ok"
        let fStart = f
        f = sub(f)
        skip f # base type
        expectPtrParRi m, f, fStart
      elif ak == fk:
        let fStart = f
        f = sub(f)
        inc a
        if isObjectType(f) and isObjectType(a):
          # handle inheritance
          matchObjectTypes m, f, a, fk
        else:
          linearMatch m, f, a
        expectPtrParRi m, f, fStart
      else:
        m.error InvalidMatch, f, a
    of TypedescT:
      # do not skip modifier
      var a = arg.typ
      linearMatch m, f, a, {ExactBits}
    of VarargsT:
      discard "do not even advance f here"
      if m.firstVarargPosition < 0:
        m.firstVarargPosition = m.args.len
    of UntypedT, TypedT:
      # `typed` and `untyped` simply match everything:
      let fStart = f
      f = sub(f)
      expectParRi m, f, fStart
    of VoidT:
      let fStart = f
      f = sub(f)
      expectPtrParRi m, f, fStart
      var a = arg.typ
      if not isVoidType(a):
        m.error InvalidMatch, f, a
    of TupleT:
      let fOrig = f
      let aOrig = skipModifier(arg.typ)
      var a = aOrig
      if a.typeKind != TupleT:
        m.error InvalidMatch, fOrig, aOrig
        skip f
      else:
        # skip tags:
        let fStart = f
        f = sub(f)
        a = sub(a)
        while f.hasMore:
          if not a.hasMore:
            # len(f) > len(a)
            m.error InvalidMatch, fOrig, aOrig
            break
          # only the type of the field is important:
          var ffld = getTupleFieldTypeSkipTypedesc(f)
          var afld = getTupleFieldTypeSkipTypedesc(a)
          linearMatch m, ffld, afld
          # skip fields:
          skip f
          skip a
        if a.hasMore:
          # len(a) > len(f)
          m.error InvalidMatch, fOrig, aOrig
        if not f.hasMore:
          f = fStart; skip f # normalize: end past the tree like every branch
    of RoutineTypes:
      var a = skipModifier(arg.typ)
      case a.typeKind
      of NiltT:
        if procHasPragma(f, ClosureP):
          m.args.addParLe NilX, m.argInfo
          m.args.addSubtree f
          inc m.opened
        skip f
      of RoutineTypes:
        m.procArg = arg.n
        procTypeMatch m, f, a
      else:
        let chosen =
          if arg.n.exprKind in {OchoiceX, CchoiceX}: tryNarrowChoice(m.context, arg.n, f)
          else: SymId(0)
        if chosen != SymId(0):
          # An overloaded routine passed to a routine-typed parameter: the
          # formal picks the candidate (nim-lang/nimony#1973). Record it so
          # `useArg` emits the resolved symbol; wrapping the choice in an
          # `hconv` instead would hide an iterator symbol from the coroutine
          # lowering, which has to replace it by its wrapper proc.
          m.resolvedChoice = chosen
          # `useArg` emits the chosen symbol bare, so the conversion
          # `procTypeMatch` adds for a direct argument has to be added here.
          # Without it the closure slot holds the coroutine init wrapper.
          if needsClosureConversion(f, chosen):
            m.args.addParLe ToClosureX, m.argInfo
            inc m.opened
            inc m.convCosts
          skip f
        else:
          m.error InvalidMatch, f, a
    of OrT:
      # `f` is an `or`-typed parameter (e.g. `x: A | B | C`).
      #
      # Pass-through: if `arg.typ` is structurally the same OR type, accept
      # without iterating branches. This handles inner templates that
      # forward their own union-typed parameter (`template wrap*(x:
      # NimonyTagKind) = inner(x)` calling `inner(x: NimonyTagKind)`) —
      # without this, the per-branch matching would try to unify each
      # formal alternative with the whole arg-OR and reject at the first
      # mismatch.
      if arg.typ.typeKind == OrT and sameTrees(f, arg.typ):
        skip f
      else:
        # Try each alternative and accept the first that matches. We can't
        # snapshot `Match` (no `=copy`), so undo-on-failure using the args
        # buffer length and the `err` flag.
        var branches = f
        branches = sub(branches) # bound the alternatives walk
        let argsSave = m.args.len
        let errSave = m.err
        let openedSave = m.opened
        var matched = false
        while branches.hasMore:
          var branch = branches
          singleArgImpl(m, branch, arg)
          if not m.err:
            matched = true
            break
          m.args.shrink argsSave
          m.err = errSave
          m.opened = openedSave
          skip branches
        if matched:
          m.flags = m.flags + {TypeClassArg, GenericArg}
        else:
          m.error InvalidMatch, f, arg.typ
        skip f
    of TypekindT:
      # The meta type `typedesc` (nim-lang/nimony#2625): like `typed`, but it
      # only takes a type. Declarations admit no other bare type class here.
      let fOrig = f
      if matchTypeConstraint(m, f, arg.typ):
        m.flags = m.flags + {TypeClassArg, GenericArg}
      else:
        m.error InvalidMatch, fOrig, arg.typ
        f = fOrig
        skip f
    of NoType, ErrT, ObjectT, EnumT, HoleyEnumT, AnumT, NiltT, AndT, NotT,
        DistinctT, StaticT, AutoT, OrdinalT, ConceptT, SymkindT,
        ClosureTupleT:
      # `ClosureTupleT` is a hexer-internal lowering; it never reaches sem.
      m.error UnhandledTypeBug, f, f
  else:
    m.error MismatchBug, f, arg.typ

func isEmptyLiteral*(n: Cursor): bool =
  result = n.exprKind in {AconstrX, SetconstrX}
  if result:
    var n = n
    n = sub(n) # past the tag; bounded so the end check is exact
    skip n # type
    result = not n.hasMore

proc isEmptyCall*(n: Cursor): bool =
  # input needs to be semchecked, possibly in AllowEmpty context
  if n.exprKind notin CallKinds:
    return false
  var n = n
  n = sub(n) # bound the argument walk
  # overload of `@` with empty array param:
  result = n.isSymbol and pool.symString(n.symId) == "@.1." & SystemModuleSuffix
  inc n
  if not isEmptyLiteral(n):
    return false
  skip n
  if n.hasMore:
    return false

proc isEmptyContainer*(n: Cursor): bool =
  result = isEmptyLiteral(n) or isEmptyCall(n)

proc isEmptyOpenArrayCall*(n: Cursor): bool =
  if n.exprKind notin CallKinds:
    return false
  var n = n
  n = sub(n) # bound the argument walk
  result = n.isSymbol and
    # normal overload of `toOpenArray` for arrays:
    (pool.symString(n.symId) == "toOpenArray.0." & SystemModuleSuffix or
      # normal overload of `toOpenArray` for seqs:
      pool.symString(n.symId) == "toOpenArray.1." & SystemModuleSuffix)
  inc n
  if not isEmptyContainer(n):
    return false
  skip n
  if n.hasMore:
    return false

proc addEmptyRangeType(buf: var TokenBuf; c: ptr SemContext; info: NifLineInfo) =
  buf.addParLe(RangetypeT, info)
  buf.addSubtree c.types.intType
  buf.addIntLit(0, info)
  buf.addIntLit(-1, info)
  buf.addParRi()

proc matchEmptyContainer(m: var Match; f: var Cursor; arg: CallArg) =
  # If `f` is a modifier wrapping a typevar that was already inferred
  # (e.g. `sink V` where V became `seq[Sym]` from an earlier argument),
  # substitute it here so the shape checks below see the concrete target.
  # Otherwise `@[]` against `sink V` falls through to a linearMatch of
  # `seq[Sym]` vs `auto` and fails.
  block rebind:
    var g = f
    if g.typeKind in {MutT, OutT, SinkT, LentT}:
      inc g
    if g.isSymbol and isTypevar(g.symId) and m.inferred.contains(g.symId):
      var inferred = m.inferred.getOrQuit(g.symId)
      matchEmptyContainer(m, inferred, arg)
      return
  # The same holds for `sink` around a concrete type: the shape checks below
  # look at `f` itself, so `@[]`, `[]` or `{}` against `sink seq[int]`
  # matched `auto` against `(sink …)` and failed. A fresh literal is exactly
  # what a `sink` parameter takes, so match the inner type. (`var`/`out`/`lent`
  # stay as they are: a literal is no lvalue, and matching the inner type would
  # move the rejection into the expansion of `@`.)
  if f.typeKind == SinkT:
    inc f
  # XXX handle empty containers nested inside (expr)
  if (arg.n.exprKind == AconstrX and f.typeKind == ArrayT) or
      (arg.n.exprKind == SetconstrX and f.typeKind == SetT):
    # could also handle case where `f` is a typevar
    if arg.n.exprKind == AconstrX:
      # need to match index type
      var fIndex = f
      inc fIndex # skip tag
      skip fIndex # skip element type
      let fLen = lengthOrd(m.context[], fIndex)
      if fLen.isNaN:
        # create index type to match to
        var buf = createTokenBuf(8)
        let info = arg.n.info
        addEmptyRangeType(buf, m.context, info)
        # hoist it in case it gets inferred:
        var aIndex = typeToCursor(m.context[], buf, 0)
        linearMatch(m, fIndex, aIndex)
      elif fLen != zero():
        m.error(InvalidMatch, f, arg.typ)
    inc m.inheritanceCosts
    if not m.err:
      if containsGenericParams(f): # maybe restrict to params of this routine
        # element type needs to be instantiated:
        m.flags.incl RefineArgType
      m.args.addParLe(arg.n.cursorTagId, arg.n.info) # copy tag
      m.args.takeTree f
      m.args.addParRi()
  else:
    var elemType = default(Cursor)
    if (arg.n.exprKind in CallKinds and isSomeSeqType(f, elemType)):
      inc m.inheritanceCosts
      if not m.err:
        # call to `@` needs to be instantiated/template expanded,
        # also the element type needs to be instantiated if generic:
        m.flags.incl RefineArgType
        # keep the call to `@` but give the array constructor the element type:
        var call = arg.n
        m.args.takeInto call: # the call
          m.args.takeTree call # the `@` symbol
          assert call.exprKind == AconstrX
          m.args.takeInto call: # the array constructor
            # build our own array type:
            m.args.addParLe(ArrayT, call.info)
            m.args.addSubtree elemType
            addEmptyRangeType(m.args, m.context, call.info)
            m.args.addParRi()
            skip call # the original element type
    else:
      # match against `auto`, untyped/varargs should still match
      let fOrig = f
      singleArgImpl(m, f, arg)
      if not m.err:
        m.useArg arg, fOrig # since it was a match, copy it
        while m.opened > 0:
          m.args.addParRi()
          dec m.opened

func slotIsEmpty(m: Match): bool {.inline.} =
  ## No argument went into the varargs slot yet. `sigmatchLoop` sets the
  ## slot's start; a lone `typematch` against a varargs formal has none.
  m.firstVarargPosition < 0 or m.args.len == m.firstVarargPosition

proc varargsMatch(m: var Match; f: var Cursor; arg: CallArg) =
  # `(varargs T [conv])` — match each call-site arg against the element
  # type T. `sigmatchLoop` keeps `f` parked on the varargs param across
  # successive args, so this proc is reached once per varargs arg.
  # Short-circuit cases that accept the arg verbatim:
  #   * bare `(varargs)` from the `{.varargs.}` pragma (no element type;
  #     used by C importc procs and by the legacy template-`unpack` form)
  #   * `varargs[typed]`
  #   * `varargs[untyped]` — additionally `useArg` picks `arg.orig` here,
  #     preserving the raw pre-sem AST for template bodies.
  #   * the arg is already an `openArray[T]` — it occupies the whole
  #     varargs slot, including when forwarded from another routine
  # The `varargs[T, conv]` converter form is still handled by the
  # converter-retry path in `resolveOverloads` — it kicks in only when
  # the direct element match below has set `m.err`
  if BundledVarargs in m.flags:
    m.error(InvalidMatch, f, arg.typ)
    return
  var elem = f
  elem = sub(elem) # bounded: nothing remains at a bare `(varargs)`
  if not elem.hasMore or elem.typeKind in {UntypedT, TypedT}:
    m.useArg arg, elem
  else:
    let argTyp = skipModifier(arg.typ)
    var aElem = default(Cursor)
    var wholeSlot = isSomeOpenArrayType(argTyp, aElem)
    if argTyp.typeKind == VarargsT:
      # a forwarded `varargs[T']` parameter is an `openArray[T']`
      aElem = argTyp
      inc aElem
      wholeSlot = aElem.kind != ParRi
    if wholeSlot:
      # `openArray[T']` (`Symbol` or `(invoke openArray T')`) — accept
      # when T' matches `elem`, provided no individual elements preceded it
      var fElem = elem
      let argsSave = m.args.len
      let errSave = m.err
      linearMatch m, fElem, aElem
      if not m.err:
        if not slotIsEmpty(m):
          m.error(InvalidMatch, f, arg.typ)
          return
        m.flags.incl BundledVarargs
        if argTyp.typeKind != VarargsT:
          # final tiebreaker: an overload that does not take this
          # `openArray` argument through a `varargs` parameter wins
          inc m.convertedArgs
        m.useArg arg, argTyp
        return
      # element type didn't match — undo and fall through to per-element
      m.args.shrink argsSave
      m.err = errSave
    elif not m.err and SlotLastArg in m.flags and slotIsEmpty(m) and
        isArrayOrSeqType(argTyp, aElem):
      # the slot's only argument, an array or seq of its element type, is no
      # element even of a generic `varargs[T]`; converters do not apply to a
      # `varargs` slot, so it is a mismatch (`toOpenArray` passes it whole)
      var fElem = elem
      let argsSave = m.args.len
      linearMatch m, fElem, aElem
      if not m.err:
        m.error(InvalidMatch, f, arg.typ)
        return
      m.args.shrink argsSave
      m.err = false
    var elemMut = elem
    singleArg(m, elemMut, arg)

proc ownedFormal(m: Match; f: Cursor): bool =
  ## Does the formal take the `owned` argument as it is? A typevar binds it
  ## as it is, unless it is already bound to something unowned.
  var f = f
  if f.typeKind in {SinkT, LentT, MutT, OutT}: inc f
  if f.isSymbol and isTypevar(f.symId):
    if m.inferred.contains(f.symId):
      f = m.inferred.getOrQuit(f.symId)
      if f.typeKind in {SinkT, LentT}: inc f
    else:
      return true
  if f.isSymbol:
    # `type Cb = owned proc ...`
    let decl = getTypeSection(f.symId)
    if decl.kind == TypeY: f = decl.body
  result = f.typeKind == OwnedT

proc singleArgCore(m: var Match; f: var Cursor; arg: CallArg) =
  let fOrig = f
  var arg = arg
  var toUnowned = false
  var a = arg.typ
  if a.typeKind in {MutT, LentT, SinkT}: inc a
  if a.typeKind == OwnedT and not ownedFormal(m, f):
    # RFC #575: `owned X` converts to `X`, producing a counted reference.
    # A `var X` would allow storing an unowned reference into the owner:
    if f.typeKind in {MutT, OutT}:
      m.error InvalidMatch, f, arg.typ
      return
    inc a
    arg.typ = a
    toUnowned = true
  singleArgImpl(m, f, arg)
  if not m.err:
    if toUnowned:
      # visible to the duplifier, which then copies the unowned reference:
      m.args.addParLe HconvX, m.argInfo
      m.args.addSubtree arg.typ
      inc m.opened
    m.useArg arg, fOrig # since it was a match, copy it
    while m.opened > 0:
      m.args.addParRi()
      dec m.opened

proc singleArg(m: var Match; f: var Cursor; arg: CallArg) =
  if f.typeKind == VarargsT:
    # Must come before the `auto` cases: an argument that sem could not type
    # (an `(err …)` node, or anything untyped) is `auto`, and routing it
    # through `singleArgCore` would hand `useArg` the whole `(varargs T)` as
    # the formal type. `varargs[untyped]` would then copy the semchecked arg
    # instead of `arg.orig`, so a template — a plugin in particular — saw
    # sem's diagnostics where the user's own tree belongs. `varargsMatch`
    # re-dispatches on the element type, which brings the `auto` handling
    # below back for every element type that is not `untyped`/`typed`.
    varargsMatch(m, f, arg)
  elif arg.typ.typeKind == AutoT:
    if isEmptyContainer(arg.n):
      matchEmptyContainer(m, f, arg)
    elif isEmptyOpenArrayCall(arg.n):
      if isSomeOpenArrayType(f):
        # always match generated empty openarray converter call
        # argument will be instantiated after the call matches
        if not m.err:
          m.args.addSubtree arg.n
        return
      else:
        # should not happen, but still match as normal to give proper error
        singleArgCore(m, f, arg)
    else:
      singleArgCore(m, f, arg)
  else:
    singleArgCore(m, f, arg)

proc typematch*(m: var Match; formal: Cursor; arg: Item) =
  m.argInfo = arg.n.info
  var f = formal
  singleArg m, f, CallArg(n: arg.n, typ: arg.typ)

type
  TypeRelation* = enum
    NoMatch
    IntLitMatch
    IntConvMatch
    ConvertibleMatch
    SubtypeMatch
    GenericMatch
    EqualMatch

func conversionCosts(m: Match): int {.inline.} =
  result = abs(m.inheritanceCosts) + m.intLitCosts + m.intConvCosts + m.convCosts

func usesConversion*(m: Match): bool {.inline.} =
  result = conversionCosts(m) > 0

func classifyMatch*(m: Match): TypeRelation {.inline.} =
  if m.err:
    return NoMatch
  if m.convCosts != 0:
    return ConvertibleMatch
  if m.intConvCosts != 0:
    return IntConvMatch
  if m.intLitCosts != 0:
    return IntLitMatch
  if m.inheritanceCosts != 0:
    return SubtypeMatch
  if m.inferred.len != 0 or TypeClassArg in m.flags:
    # maybe a better way to track this
    return GenericMatch
  result = EqualMatch

proc isTypeclassConstraint*(f: TypeCursor): bool =
  var f = f
  if f.isSymbol:
    f = typeImpl(f.symId)
  result = f.typeKind in TypeclassKinds

proc isMatchForIs*(m: Match; formal: TypeCursor): bool =
  ## Whether `typematch(formal, arg)` should make `arg is formal` true.
  ## Unlike overload resolution, `is` requires exact types unless the
  ## formal is a typeclass / union constraint.
  if m.err:
    return false
  case classifyMatch(m)
  of NoMatch:
    return false
  of EqualMatch, GenericMatch, SubtypeMatch:
    return true
  of IntLitMatch, IntConvMatch, ConvertibleMatch:
    return isTypeclassConstraint(formal)

func varargsSlotEnd*(param: Cursor; i, argsLen: int): int =
  ## The varargs parameter at `param`, reached at argument `i`, takes
  ## `args[i ..< result]`: the arguments the parameters after it leave over.
  var after = param
  skip after
  var trailingParams = 0
  while after.hasMore:
    inc trailingParams
    skip after
  result = max(i, argsLen - trailingParams)

proc sigmatchLoop(m: var Match; f: var Cursor; args: openArray[CallArg]) =
  var i = 0
  var slotEnd = -1 # the varargs slot takes `args[i ..< slotEnd]`
  var slotSeen = false
  while f.hasMore:
    m.skippedMod = NoType

    assert isParamLike(f.symKind)
    let param = asLocal(f)
    var ftyp = param.typ
    # This is subtle but only this order of `i >= args.len` checks
    # is correct for all cases (varargs/too few args/too many args)
    if ftyp.tagEnum != VarargsTagId:
      if i >= args.len: break
      skip f
    else:
      if slotEnd < 0:
        if slotSeen:
          # a second varargs parameter: no call fills two slots
          m.error(InvalidMatch, ftyp, if i < args.len: args[i].typ else: ftyp)
          break
        slotSeen = true
        slotEnd = varargsSlotEnd(f, i, args.len)
        m.varargsCount = slotEnd - i
        if m.firstVarargPosition < 0:
          m.firstVarargPosition = m.args.len
        let elem = ftyp.childCursor
        if elem.hasMore: m.varargsElem = elem
      if i >= slotEnd:
        m.varargsEndPosition = m.args.len
        slotEnd = -1
        skip f
        continue
    if args[i].n.isDotToken:
      # default parameter
      if not param.val.isDotToken:
        m.args.addDotToken(param.val.info)
      else:
        # can end up here after named param ordering which doesn't check if params have default values
        # XXX error message should include param name
        m.error0 TooFewArguments
        break
    else:
      m.argInfo = args[i].n.info
      if i == slotEnd - 1: m.flags.incl SlotLastArg
      else: m.flags.excl SlotLastArg
      let costsBefore = conversionCosts(m)
      m.flags.excl GenericArg
      singleArg m, ftyp, args[i]
      if m.err: break
      if GenericArg notin m.flags and conversionCosts(m) == costsBefore:
        inc m.exactArgs
      if param.kind == StaticParamY:
        # matching used the plain element type; the static-ness is only the
        # restriction that the argument is a tier-1 constant
        if isConstantArg(args[i].n):
          inc m.staticArgs
        else:
          m.error0 NotAConstantArg
          break
    inc m.pos
    inc i


iterator genericParams*(sym: SymId): tuple[symId: SymId, kind: SymKind, elemType: Cursor] {.sideEffect.} =
  ## The generic parameters of a routine or a type, in declaration order, each paired with
  ## its kind (`TypevarY`/`StaticTypevarY`) and its declared constraint / value-parameter
  ## element type. Shared by both routine overload resolution and type instantiation.
  let res = tryLoadSym(sym)
  assert res.status == LacksNothing
  var tvs = default(Cursor)
  if isRoutine(res.decl.symKind):
    var c = res.decl
    inc c # skip routine tag
    for i in 1..3:
      skip c # name, export marker, pattern
    tvs = c
  elif res.decl.symKind == TypeY:
    tvs = asTypeDecl(res.decl).typevars
  if not cursorIsNil(tvs) and tvs.substructureKind == TypevarsU:
    tvs = sub(tvs) # bound the typevar walk
    while tvs.hasMore:
      if isTypevarLike(tvs.symKind):
        let tv = asTypevar(tvs)
        yield (tv.name.symId, tvs.symKind, tv.typ)
      skip tvs

iterator typeVars(fn: SymId): SymId {.sideEffect.} =
  for p in genericParams(fn):
    yield p.symId

func collectDefaultValues(m: var Match; f: Cursor): seq[CallArg] =
  var f = f
  result = @[]
  while isParamLike(f.symKind):
    let param = asLocal(f)
    if param.val.isDotToken: break
    m.flags.incl InsertedParam
    # add dot token
    result.add CallArg(n: emptyNode(m.context[]), typ: m.context.types.autoType)
    skip f

proc notATypeArg(e: Cursor): bool =
  ## True when the explicit generic argument `e` names something that is not a
  ## type at all — most often a template parameter still sitting in type
  ## position while a template body is semchecked generically (`symKind ==
  ## ParamY`), as in `newSeq[F](n)` inside `template def(F: untyped)`.
  ##
  ## Binding a typevar to such a symbol is what used to drag the whole generic
  ## body in behind it: `newSeq[F]` got instantiated with `T := F`, `F` became
  ## `(err)` inside the instance, and every generic that body touches
  ## (`capInBytes`, `memSizeInBytes`, the `seq` hooks) reported its own
  ## `got: ptr UncheckedArray[<type error>] but wanted: …` on the way down.
  ## Rejecting the binding here keeps the diagnostic at the call site.
  ##
  ## Typevars are legitimate arguments (a generic instantiated from inside
  ## another generic), and a non-symbol argument is a structural type tree.
  if not e.isSymbol: return false
  let res = tryLoadSym(e.symId)
  if res.status != LacksNothing: return false
  result = res.decl.stmtKind != TypeS and not isTypevarLike(res.decl.symKind)

proc matchExplicitGenericArg*(m: var Match; v: SymId; kind: SymKind;
                              elemType, e: Cursor) =
  ## Bind/validate a single explicit generic argument `e` against the generic
  ## parameter `v`. A value (`static`) parameter binds its canonical folded
  ## value (`2 + 3` -> `5`, an enum `const` -> its field symbol); a type
  ## parameter is validated against its constraint and bound verbatim. Either
  ## way `m.inferred[v]` is the canonical argument afterwards. Shared by
  ## routine overload resolution and type instantiation (`semInvoke`).
  m.argInfo = e.info # so a mismatch points at the argument, not the head
  if kind == StaticTypevarY:
    if not bindStaticTypevar(m, v, elemType, e):
      m.error ConstraintMismatch, elemType, e
  else:
    # a fresh set of unsatisfied concept requirements per argument, so a
    # later argument's `missing:` detail lines never leak into an earlier
    # (or unrelated) argument's diagnostic.
    m.missingConstraints.clear()
    if matchesConstraint(m, v, e):
      bindTypevar m, v, e
    elif notATypeArg(e):
      m.error ExplicitGenericArgNotAType, elemType, e
    else:
      m.error ConstraintMismatch, elemType, e

proc matchGenericExplicitArgs(m: var Match; fn: SymId; explicitArgs: Cursor) =
  ## A dot-token `explicitArgs` (no explicit generic args at the call site)
  ## leaves the parameters unbound for later inference.
  m.unbound = default(HashSet[SymId])
  var e = explicitArgs
  for (v, kind, elemType) in genericParams(fn):
    # an empty `openArray` converter comes with its typevars already bound
    if not m.inferred.hasKey(v): m.unbound.incl v
    if e.isDotToken: discard
    elif not e.hasMore:
      m.error0Typevar MissingExplicitGenericParameter, v
      break
    elif kind == TypevarY and isTypeClass(e):
      # `g[SomeInteger](x)`: a type class is never a generic argument
      # (doc/language.md, "Type positions")
      m.argInfo = e.info
      m.error InvalidGenericArg, e, e
      skip e
    else:
      matchExplicitGenericArg m, v, kind, elemType, e
      skip e
  if not e.isDotToken and e.hasMore:
    m.error0 ExtraGenericParameter

proc matchTypevars*(m: var Match; fn: FnCandidate; explicitTypeVars: Cursor) =
  if fn.kind in RoutineKinds:
    matchGenericExplicitArgs(m, fn.sym, explicitTypeVars)
  else:
    m.unbound = default(HashSet[SymId])
    if not explicitTypeVars.isDotToken:
      # aka there are explicit type vars on a non-generic routine
      m.error0 RoutineIsNotGeneric

proc inferTypevarsFromExpected(m: var Match) =
  ## Last chance to bind a generic routine's leftover typevars: unify its
  ## return type with the type the call site expects — `let r: Result[int,
  ## string] = ok(5)` infers `E` that way, as `ok`'s argument only mentions
  ## `T`. This is part of matching, not a touch-up applied to the winner
  ## afterwards: whether the expected type completes a candidate is exactly
  ## what separates one that can be instantiated from one that cannot, and the
  ## latter must not reach `pickBestMatch` at all. Merges only on a clean
  ## (non-converting) unify, so a conversion-to-expected — `commonType`'s job,
  ## much later — is left untouched.
  if m.fn.kind notin RoutineKinds or m.fn.sym == SymId(0): return
  if cursorIsNil(m.expected) or m.expected.isDotToken or
     m.expected.typeKind in {AutoT, VoidT} or containsGenericParams(m.expected): return
  if cursorIsNil(m.returnType) or m.returnType.isDotToken: return
  var rtMatch = createMatch(m.context)
  rtMatch.inferred = m.inferred # seed with the bindings already found from args
  var rt = m.returnType
  typematch(rtMatch, rt, Item(n: emptyNode(m.context[]), typ: m.expected))
  if not rtMatch.err and classifyMatch(rtMatch) in {EqualMatch, GenericMatch}:
    # `bindTypevar` rather than assigning `inferred` wholesale: it is what keeps
    # `unbound`, which the caller is about to test, honest.
    for v, inf in rtMatch.inferred:
      if not m.inferred.hasKey(v):
        bindTypevar m, v, inf

func anArgIsStillUntyped(args: openArray[CallArg]): bool =
  ## `auto` on an argument is not a type, it is "not decided yet": an empty
  ## literal (`@[]`) whose element type only the enclosing context can supply.
  ## A typevar the arguments left unbound is then unbound because the argument
  ## is unfinished, not because the candidate is uninstantiable — so the
  ## rejection below has nothing to say about it.
  result = false
  for a in args:
    if not cursorIsNil(a.typ) and a.typ.typeKind == AutoT: return true

proc sigmatch*(m: var Match; fn: FnCandidate; args: openArray[CallArg];
               explicitTypeVars: Cursor) =
  assert fn.kind != NoSym or fn.sym == SymId(0)
  m.fn = fn
  matchTypevars m, fn, explicitTypeVars

  var f = fn.typ
  if f.typeKind in RoutineTypes:
    skipToParams f
  assert f.substructureKind == ParamsU
  let paramsStart = f
  f = sub(f)
  sigmatchLoop m, f, args

  if m.pos < args.len:
    # not all arguments where used, error:
    m.error0 TooManyArguments
  elif f.hasMore:
    # use default values for these parameters
    let moreArgs = collectDefaultValues(m, f)
    sigmatchLoop m, f, moreArgs
    if f.hasMore:
      m.error0 TooFewArguments

  if not f.hasMore:
    f = paramsStart; skip f
    m.returnType = f # return type follows the parameters in the token stream

  if m.unbound.len > 0 and not m.err and InsertedParam notin m.flags and
      not anArgIsStillUntyped(args):
    # The arguments have had their say. Two things can still bind a typevar:
    # the call site's expected type, through the return type (right below),
    # and — when a parameter was left to its default — `addArgsInstConverters`,
    # which instantiates that default expression and matches it against the
    # formal (`proc foo6[T](x: T = 3)` called as `foo6()` infers `T` from the
    # `3`). Hence `InsertedParam` bows out here.
    inferTypevarsFromExpected m
    if m.unbound.len > 0:
      # A typevar still unbound now is one that nothing will ever bind, so the
      # candidate cannot be instantiated — and a candidate that cannot be
      # instantiated is not a match at all. Left in the running it either ties
      # a viable overload at `pickBestMatch` and turns a clear call into
      # "ambiguous call" (#2392), or outright beats it by binding fewer
      # typevars — `matrix[R, C: static int, T](fill: T)` swallowing the call
      # meant for `matrix(elems: array[R, array[C, T]])` and orphaning `R` and
      # `C` (#2442). Walking the typevars is confined to this failure path: it
      # only serves to name the culprit, in declaration order.
      for v in typeVars(m.fn.sym):
        if not m.inferred.hasKey(v):
          m.error0Typevar CouldNotInferTypeVar, v
          break

func allUninstantiable*(m: openArray[Match]): bool =
  ## Every candidate was dropped for the same reason: a type parameter nothing
  ## can bind (see the end of `sigmatch`). The overload-set "Type mismatch"
  ## report would then bury the one fact that matters under a position marker
  ## for an argument that matched fine, so `resolveOverloads` reports the first
  ## candidate's "could not infer type for T" on its own instead.
  result = m.len > 0
  for i in 0..<m.len:
    if not (m[i].err and m[i].error.kind == CouldNotInferTypeVar):
      return false

proc buildTypeArgs*(m: var Match) =
  # check all type vars have a value:
  if not m.err and m.fn.kind in RoutineKinds:
    for v in typeVars(m.fn.sym):
      let inf = m.inferred.getOrDefault(v)
      # Outside a generic definition a typevar bound to itself was bound by
      # nothing but its own mention, e.g. an omitted `step: V = V(1)`.
      if inf == default(Cursor) or (inf.isSymbol and inf.symId == v and
          m.context.inGenericDefinition == 0 and m.fn.kind notin {TemplateY, MacroY}):
        m.error0Typevar CouldNotInferTypeVar, v
        break
      m.typeArgs.addSubtree inf

type
  DisambiguationResult* = enum
    NobodyWins,
    FirstWins,
    SecondWins

proc isTypevarFormal(f: Cursor): bool {.inline.} =
  ## `var A` is as much a typevar formal as `A`: its constraint must still
  ## take part in the specificity comparison.
  let f = skipModifier(f)
  f.isSymbol and isTypevar(f.symId)

proc crosswiseRelation(c: ptr SemContext; formal, otherFormal: Cursor): TypeRelation =
  ## Does `formal` accept a value typed as `otherFormal`? Used to rank the two
  ## formals' specificity. Against a *concrete* `otherFormal` we set
  ## `IgnoreConstraints` so a typevar formal binds it regardless of its
  ## constraint — "concrete beats typevar" must hold even when the concrete
  ## type doesn't satisfy the constraint (e.g. `int` vs `T: StrictElem`).
  ## Against another *typevar* we keep the constraint, so constraint
  ## subsumption still decides (e.g. `OrdinalEnum ⊂ Ordinal`).
  var m = createMatch(c)
  if not isTypevarFormal(otherFormal): m.flags.incl IgnoreConstraints
  var f = formal
  singleArg m, f, CallArg(n: emptyNode(c[]), typ: otherFormal)
  classifyMatch(m)

type
  Specificity = enum
    Equivalent,   ## every pair of formals accepts each other
    Incomparable, ## neither signature is at least as specific as the other
    FirstMoreSpecific,
    SecondMoreSpecific

proc mutualGenericMatch(a, b: Match): Specificity =
  ## Same goal as `checkGeneric` in old compiler: compare the two formals
  ## crosswise. A concrete type is more specific than a typevar, which is
  ## derivable from the signatures alone (the call argument is irrelevant here).
  ##
  ## A signature is more specific only if it is at least as specific in *every*
  ## parameter. A parameter whose formals do not accept each other is thus not
  ## a tie the other parameters may decide: skipping it would permit cycles.
  result = Equivalent
  let c = a.context
  var aParams = a.fn.typ
  var bParams = b.fn.typ
  skipToParams aParams
  assert aParams.substructureKind == ParamsU
  skipToParams bParams
  assert bParams.substructureKind == ParamsU
  aParams = sub(aParams)
  bParams = sub(bParams)
  while aParams.hasMore and bParams.hasMore:
    let aParam = takeLocal(aParams, SkipFinalParRi)
    let bParam = takeLocal(bParams, SkipFinalParRi)
    let aFormal = aParam.typ
    let bFormal = bParam.typ
    let aMatch = crosswiseRelation(c, aFormal, bFormal)
    let bMatch = crosswiseRelation(c, bFormal, aFormal)
    if aMatch == IntConvMatch and bMatch in {NoMatch, ConvertibleMatch}:
      # b's formal widens implicitly to a's but not vice versa, e.g.
      # `int32` vs `int64`: b is the narrower and thus more specific one
      if result == FirstMoreSpecific: return Incomparable
      result = SecondMoreSpecific
    elif bMatch == IntConvMatch and aMatch in {NoMatch, ConvertibleMatch}:
      if result == SecondMoreSpecific: return Incomparable
      result = FirstMoreSpecific
    elif aMatch == GenericMatch and bMatch == NoMatch:
      # a accepts b's formal but not vice versa: b is more specific
      if result == FirstMoreSpecific: return Incomparable
      result = SecondMoreSpecific
    elif bMatch == GenericMatch and aMatch == NoMatch:
      # a is more specific
      if result == SecondMoreSpecific: return Incomparable
      result = FirstMoreSpecific
    elif c != nil and VarToverloadsFeature in c.features and
        (aFormal.typeKind in {MutT, OutT}) != (bFormal.typeKind in {MutT, OutT}):
      # Mirror old Nim's `sumGeneric` +1 for `tyVar`: a `var T` (or `out T`)
      # formal is more specific than a plain-`T` formal of the same base.
      # This is the whole point of the `varToverloads` gate — let two
      # routines that differ only in `var` on a parameter coexist as
      # distinct overloads, with the `var` one preferred at the call site.
      if aFormal.typeKind in {MutT, OutT}:
        if result == SecondMoreSpecific: return Incomparable
        result = FirstMoreSpecific
      else:
        if result == FirstMoreSpecific: return Incomparable
        result = SecondMoreSpecific
    elif aMatch == NoMatch or bMatch == NoMatch:
      return Incomparable

proc cmpMatches*(a, b: Match; preferIterators = false): DisambiguationResult =
  ## A strict partial order: transitive and free of cycles. Criteria that are
  ## numbers can be chained, a tie means "equal" there. `mutualGenericMatch` is
  ## only a partial order, so nothing may break a tie between signatures it
  ## calls `Incomparable`; new numeric criteria belong before it.
  assert not a.err
  assert not b.err
  if a.fn.typ.typeKind == IteratorT and b.fn.typ.typeKind != IteratorT:
    if preferIterators:
      result = FirstWins
    else:
      result = SecondWins
  elif b.fn.typ.typeKind == IteratorT and a.fn.typ.typeKind != IteratorT:
    if preferIterators:
      result = SecondWins
    else:
      result = FirstWins
  elif a.convCosts < b.convCosts:
    result = FirstWins
  elif a.convCosts > b.convCosts:
    result = SecondWins
  elif a.intConvCosts < b.intConvCosts:
    result = FirstWins
  elif a.intConvCosts > b.intConvCosts:
    result = SecondWins
  elif a.intLitCosts < b.intLitCosts:
    result = FirstWins
  elif a.intLitCosts > b.intLitCosts:
    result = SecondWins
  else:
    # `inheritanceCosts` is the only ranking dimension the implicit
    # `Scope` phantom parameter contributes to, so the scope bump is
    # only consulted here (lazy, on demand).
    let aInh = a.inheritanceCosts + scopeBump(a)
    let bInh = b.inheritanceCosts + scopeBump(b)
    if aInh < bInh:
      return FirstWins
    elif aInh > bInh:
      return SecondWins
    # Fewer converted arguments win (nimony-bugs-llms#331).
    if a.convertedArgs < b.convertedArgs:
      return FirstWins
    elif a.convertedArgs > b.convertedArgs:
      return SecondWins
    # Exact matches come before generic matches.
    if a.exactArgs > b.exactArgs:
      return FirstWins
    elif a.exactArgs < b.exactArgs:
      return SecondWins
    # The number of inferred typevars is deliberately not a criterion: it does
    # not measure specificity, `Box[A, B]` is more specific than `T: object`.
    result = NobodyWins
    if a.fn.typ.typeKind in RoutineTypes and b.fn.typ.typeKind in RoutineTypes:
      case mutualGenericMatch(a, b)
      of FirstMoreSpecific: result = FirstWins
      of SecondMoreSpecific: result = SecondWins
      of Incomparable: discard
      of Equivalent:
        if a.context != nil and StaticOverloadsFeature in a.context.features:
          # Nim 2's preference for the more-constant candidate, for signatures
          # that differ only in static-ness; ambiguous without the feature.
          if a.staticArgs > b.staticArgs:
            result = FirstWins
          elif a.staticArgs < b.staticArgs:
            result = SecondWins

type
  ParamsInfo = object
    len: int
    names: Table[StrId, int]
    isVarargs: seq[bool] # could also use a set or store the decls and check after

proc buildParamsInfo(params: Cursor): ParamsInfo =
  result = ParamsInfo(names: initTable[StrId, int](), len: 0)
  var f = params
  assert f.isParamsTag
  f = sub(f) # bound the param walk
  while f.hasMore:
    assert isParamLike(f.symKind)
    var param = takeLocal(f, SkipFinalParRi)
    let isVarargs = param.typ.tagEnum == VarargsTagId
    result.isVarargs.add isVarargs
    let name = getIdent(param.name)
    result.names[name] = result.len
    inc result.len

proc orderArgs*(m: var Match; paramsCursor: Cursor; args: openArray[CallArg]): seq[CallArg] =
  # The error paths below `return` before the real result is built, so bind it
  # up front: a `return` is a normal exit and owes an initialized `result`.
  result = @[]
  var params = buildParamsInfo(paramsCursor)
  var positions = newSeq[int](params.len)
  for i in 0 ..< positions.len: positions[i] = -1
  var cont: seq[bool] = @[] # could be a set but uses less memory for most common arg counts
  var inVarargs = false
  var fi = 0
  var ai = 0
  while ai < args.len:
    # original nim uses this for next positional argument regardless of named arg:
    let nextFi = fi + 1
    var n = args[ai].n
    if n.substructureKind == VvU:
      inc n
      let name = getIdent(n)
      if name in params.names:
        fi = params.names.getOrQuit(name)
        inVarargs = false
      else:
        swap m.pos, ai
        m.error0 NameNotFound
        swap m.pos, ai
        return
    elif fi >= params.len:
      swap m.pos, ai
      m.error0 TooManyArguments
      swap m.pos, ai
      return

    if inVarargs:
      if cont.len == 0:
        cont = newSeq[bool](args.len)
      assert ai != 0
      cont[ai - 1] = true
    elif positions[fi] < 0:
      positions[fi] = ai
    else:
      swap m.pos, ai
      m.error0 ParamAlreadyGiven
      swap m.pos, ai
      return

    if not params.isVarargs[fi]:
      fi = nextFi # will be checked on the next arg if it went over
    else:
      inVarargs = true
    inc ai

  result = newSeqOfCap[CallArg](args.len)
  fi = 0
  while fi < params.len:
    ai = positions[fi]
    if ai < 0 and params.isVarargs[fi]:
      discard "no argument goes into the varargs slot"
    elif ai < 0:
      # does not fail early here for missing default value
      m.flags.incl InsertedParam
      result.add CallArg(n: emptyNode(m.context[]), typ: m.context.types.autoType)
    else:
      while true:
        var arg = args[ai]
        # remove name:
        if arg.n.substructureKind == VvU:
          inc arg.n
          skip arg.n
        # `orig` (what an `untyped` parameter receives) carries the name too;
        # left in place, `t(a = 1)` substitutes `a = 1` for `a` in the body.
        if not cursorIsNil(arg.orig) and arg.orig.substructureKind == VvU:
          inc arg.orig
          skip arg.orig
        result.add arg
        if cont.len != 0 and cont[ai]:
          inc ai
          assert ai < args.len
        else:
          break
    inc fi

proc sigmatchNamedArgs*(m: var Match; fn: FnCandidate; args: openArray[CallArg];
                        explicitTypeVars: Cursor;
                        hasNamedArgs: bool) =
  if hasNamedArgs:
    var params = fn.typ
    if params.typeKind in RoutineTypes:
      skipToParams params
    assert params.substructureKind == ParamsU
    sigmatch m, fn, orderArgs(m, params, args), explicitTypeVars
  else:
    sigmatch m, fn, args, explicitTypeVars
