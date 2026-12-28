#       Nimony
# (c) Copyright 2024 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

##[

Inserts `haddr` and `hderef` nodes for the code generators or analysis passes that
need to care (move analyser, etc.).

Expressions
===========

There are 4 cases:

1. `var T` to `var T` transfer: Nothing to do.
2. `var T` to `T` transfer: Insert HiddenDeref instruction.
3. `T` to `var T` transfer: Insert HiddenAddr instruction.
4. `T` to `T` transfer: Nothing to do.

Now also does some simple checks for `raise` statements:
- Only a routine marked as `.raises` can call another routine marked as `.raises`.

Also adds lifetime tracking hooks to type declarations so that Hexer can find them
easily.

Also enforces .noSideEffect contexts.
Also checks that accesses to locals that indicate a closure are within an explicit
`.closure` proc. `.closure` is not inferred anymore by the compiler as it's fundamentally
incompatible with Nim's type checking: Type checking influences template expansions which
can lead to accessed locals which can lead to closures which we assumed not to exist for
type checking purposes.

We can then improve compat with Nim 2 by making all inner procs `.closure` by default.

]##

import std / [assertions, tables, hashes, sets]

when defined(nimony):
  {.feature: "lenientnils".}

include ".." / lib / nifprelude
include ".." / lib / compat2

import ".." / models / tags
import ".." / hexer / lifter
import nimony_model, programs, decls, typenav, sembasics, reporters, renderer, typeprops, vtables_frontend, semdata, builtintypes

type
  Expects = enum
    WantT
    WantTButSkipDeref
    WantVarT
    WantVarTResult
    WantMutableT  # `var openArray` does need derefs but mutable locations regardless
    WantForwarding

  RoutineProp = enum
    IsNoSideEffect, IsClosure, IsAssembler, IsReadonlyView

  RaisedType = object
    family: RaisesFamily
    typ: Cursor

  TryFrame = object
    ## What the `except` arms of one `try` catch, and what reached them.
    catchAll, catchesCode: bool
    refArms: seq[Cursor]       # the type of every typed `ref` arm
    reachesRef: bool           # a `ref` raise arrives at this `try`
    toCatchAll: seq[RaisedType] # what only the catch-all takes

  CurrentRoutine = object
    returnExpects: Expects
    resultIsLent: bool  # `lent T`: the result borrows, but never writes
    returnType: Cursor  # so `(ret (nil))` knows what the `nil` is
    firstParamIsCallers: bool ## the first parameter is the caller's storage:
                              ## `var`/`out`/`lent`, or passed by reference
                              ## (`firstParamPassedByRef`)
    props: set[RoutineProp]
    firstParam: SymId
    resultSym: SymId
    dangerousLocations: Table[SymId, NifLineInfo]
    readonlyViews: HashSet[SymId] ## the `dangerousLocations` that hold the
                                  ## result of a `.readonlyView` call
    raisesType: Cursor  # nil unless the routine is `.raises`
    tries: seq[TryFrame] # the `try` bodies being translated, innermost last
    armRaises: seq[seq[RaisedType]] # what a bare `raise` re-raises in each
                                    # `except` arm being translated
    inRoutine: bool # false for the module's toplevel statements
    mustBeUsed: seq[(SymId, NifLineInfo)]
      ## the let/var/const locals whose `LocalInfo.used` must not stay 0

  Context = object
    dest: TokenBuf
    r: CurrentRoutine
    typeCache: TypeCache
    hooks: ref Table[SymId, HooksPerType]
      ## The frontend hook table: this module's own, or the shared one of its
      ## `{.cyclic.}` group. The lifter both reads it and caches forged hooks
      ## there, so a hook is generated once per table, not once per module.
    classes: semdata.Classes # class entries with methods for vtables
    lifter: ref LiftingCtx
    typeSymBufs: seq[TokenBuf] # keeps Symbol cursors alive for lifter
    tmpCounter: int  # for fresh symbols in exception lowering
    errorCodeType: TokenBuf # `ErrorCode`, what a bare `(raises)` raises
    thisModule: StrId # the module suffix of this module's symbols
    inferredOwner: SymId
      ## the generic instance being translated, `NoSymId` outside of one
    inferredOwnerParam: Cursor
      ## its first parameter's type: the type a hook instance belongs to
    inLoopVars: bool
      ## translating the variables of a `for`: they may go unused, as in Nim
    lookedUp: HashSet[SymId]
      ## what sem's lookups resolved: a reference too, even when sem folded
      ## it away (`sizeof(x)`, `a.len`) or dropped it (a disabled `assert`)
    handlerStack: seq[tuple[errSym, eSym: SymId]]
      # stack of (`err`, `_e`) syms for synthesized ref-exception handlers; used to
      # rewrite bare `raise` into `exc = err; raise _e` so the original error code
      # is preserved when propagating past the handler.

proc takeTree(c: var Context; n: var Cursor) {.inline.} =
  c.dest.takeTree n

proc endsWithOpenHderef(dest: TokenBuf): bool =
  ## True when the buffer's last value is a freshly opened `(hderef` head.
  ## The head may be followed by line-info suffix tokens, so a raw
  ## `dest[dest.len-1].tag` read would compare suffix payload bits.
  result = false
  if dest.len > 0:
    let t = dest[lastValueStart(dest)]
    result = t.kind == TagLit and t.tagId == TagId(HderefTagId)

proc rootOf(n: Cursor): SymId =
  var n = n
  while true:
    case n.exprKind
    of DotX, AtX, ArratX, TupatX, ParX:
      inc n
    of DconvX:
      inc n
      skip n # skip the type
    of BaseobjX:
      inc n
      skip n # skip intlit
      skip n # skip type
    else: break
  case n.kind
  of Symbol, SymbolDef:
    result = n.symId
  else:
    result = NoSymId

proc callReturnsVarOrLent(n: Cursor): bool =
  ## True if the call at `n` resolves to a proc returning `var T` or `lent T`.
  var c = n
  inc c # past CallKinds tag
  if c.kind != Symbol:
    return false
  let r = tryLoadSym(c.symId)
  if r.status != LacksNothing:
    return false
  var decl = r.decl
  if decl.typeKind notin RoutineTypes:
    return false
  skipToReturnType decl
  result = decl.typeKind in {MutT, LentT}

proc isAddressable*(n: Cursor): bool =
  ## Addressable means that we can take the address of the expression.
  result = false
  let s = rootOf(n)
  if s != NoSymId:
    let res = tryLoadSym(s)
    assert res.status == LacksNothing
    let local = asLocal(res.decl)
    result = local.kind in {ParamY, StaticParamY, LetY, ResultY, VarY, CursorY, PatternvarY, ConstY, GletY, TletY, GvarY, TvarY}
    # Assignments to `ConstY` are prevented later.
  else:
    # A path through a dereference (`p[]`, `n.x`, `p[i]`) names the location
    # the pointer points to, an l-value whatever produced the pointer.
    # A path rooted at a call returning `var T` / `lent T` is addressable,
    # because field- and element-accesses through such a result preserve
    # the mutable-location property even after the type's MutT/LentT modifier
    # has been stripped by the dot expression's type computation.
    var cur = n
    while true:
      case cur.exprKind
      of DotX, AtX, ArratX, TupatX, ParX:
        inc cur
      of PatX, DdotX, DerefX, HderefX:
        result = true
        break
      of DconvX:
        inc cur
        skip cur # skip type
      of BaseobjX:
        inc cur
        skip cur # intlit
        skip cur # type
      of CallKinds:
        result = callReturnsVarOrLent(cur)
        break
      else:
        break

proc tr(c: var Context; n: var Cursor; e: Expects; expected: Cursor = default(Cursor))

proc trSons(c: var Context; n: var Cursor; e: Expects; expected: Cursor = default(Cursor)) =
  if not n.isTagLit:
    takeTree c, n
  else:
    takeInto c.dest, n:
      while n.hasMore:
        tr c, n, e, expected

const
  NilableTypes = {PtrT, RefT, PointerT, CstringT, ProctypeT}
    ## Pointer and proc types: a bare `nil` in a slot of one of them gets the
    ## slot's type (`trNil`). A `nil` of an iterator type stays bare.

proc resolvedTypeKind(typ: Cursor): TypeKind =
  ## `typ.typeKind`, but a type alias (`type PNode = ptr Node`) is followed to
  ## the type it names. Bounded so a broken cycle cannot hang the compiler.
  var t = skipModifier(typ)
  var counter = 20
  while counter > 0 and t.isSymbol:
    dec counter
    let res = tryLoadSym(t.symId)
    if res.status != LacksNothing: return NoType
    let decl = asTypeDecl(res.decl)
    if decl.kind != TypeY: return NoType
    t = skipModifier(decl.body)
  result = t.typeKind

proc typeForNil*(typ: Cursor): Cursor =
  ## The type a bare `(nil)` sitting in a slot declared as `typ` should carry,
  ## or a nil cursor when `typ` is nothing a `nil` can be typed with (`.`, an
  ## unresolved typevar, `nilt` itself, a non-pointer).
  result = default(Cursor)
  if cursorIsNil(typ) or typ.kind in {DotToken, UnknownToken, EofToken}:
    return
  var t = skipModifier(typ)
  if t.typeKind == VarargsT:
    t = t.childCursor
    if not t.hasMore: return
  if resolvedTypeKind(t) in NilableTypes:
    result = t

proc trNil(c: var Context; n: var Cursor; expected: Cursor) =
  ## `nil` is the language's one type-polymorphic literal, and this is the last
  ## place that still knows what it was written for: give it its type here so
  ## no later pass has to reconstruct one. A `(nil)` that gets *moved* — the
  ## intra-module inliner splices a literal argument at each use instead of
  ## binding it to a `(var :p T arg)` copy — otherwise arrives at the backend
  ## untyped, and `(dot (deref (nil)) f)` is `(*NIM_NIL).f` there. See
  ## nimony#2317.
  if n.childCursor.hasMore:
    # already typed: sigmatch writes `(nil <proctype> (nil))` for a closure.
    takeTree c, n
  else:
    let t = typeForNil(expected)
    if cursorIsNil(t):
      takeTree c, n
    else:
      c.dest.addParLe(NilX, n.info)
      c.dest.addSubtree t
      c.dest.addParRi()
      skip n

proc firstParamIsCallers(params: Cursor): bool =
  ## Is the first parameter of a routine with these `(params …)` the caller's
  ## storage? It is when it is an address (`var`, `out`, `lent`) or passed by
  ## reference (`firstParamPassedByRef`).
  var p = params
  inc p
  let t = asLocal(p).typ
  result = t.typeKind in {MutT, OutT, LentT} or firstParamPassedByRef(params)

proc callIsReadonlyView(c: var Context; call: Cursor): bool =
  ## Whether `call` is a call of a `.readonlyView` routine: its result is a
  ## view that never allows a write, whatever its first argument is (#2924).
  var callee = call
  callee = sub(callee)
  let fnType = skipProcTypeToParams(getType(c.typeCache, callee))
  if fnType.isParamsTag:
    var pragmas = fnType
    skip pragmas # the params
    skip pragmas # the return type
    result = hasPragma(pragmas, ReadonlyViewP)
  else:
    result = false

proc validBorrowsFrom(c: var Context; n: Cursor): bool =
  # --------------------------------------------------------------------------
  # We need to borrow from a location that is derived from the proc's
  # first parameter.
  # --------------------------------------------------------------------------
  var n = n
  var someIndirection = false
  while true:
    if n.isSymbol:
      # A sum-type field bound by a `case` pattern is a `PatternvarY` whose
      # local info stores the field path it aliases. See through it so that
      # returning such a field as `var T` follows the same rules as returning
      # the field directly (#3008).
      let local = c.typeCache.getLocalInfo(n.symId)
      if local.kind == PatternvarY and not cursorIsNil(local.val):
        n = local.val
        continue
    case n.exprKind
    of DotX, AtX, ArratX, TupatX, ParX:
      inc n
    of DerefX, DdotX, PatX:
      inc n
      let t = getType(c.typeCache, n, {SkipAliases})
      if t.typeKind in {PtrT, RefT, PointerT}:
        # The location is reached through a `ptr`/`ref`: we cannot tell where
        # it lives, so the rule that it derives from the first parameter is
        # not enforced. Returning such a location that does not derive from
        # it is not officially supported (spec, "Var return type"; #3482).
        return true
      someIndirection = true
    of HderefX, HaddrX, AddrX:
      inc n
      someIndirection = true
    of DconvX, ConvX, CastX:
      inc n
      skip n # skip the type
    of BaseobjX:
      inc n
      skip n # skip type
      skip n # skip intlit
    of ExprX:
      n = sub(n)
      while true:
        if isLastSon(n): break
        skip n
    of CallKinds:
      if not c.r.resultIsLent and callIsReadonlyView(c, n):
        # a `.readonlyView` result, such as a `string` as an `openArray`,
        # never allows a write: a `var T` cannot be derived from it (#2924).
        # A `lent T` never writes, so it borrows from the first argument.
        break
      n = sub(n)
      let fn = n
      skip n # skip the `fn`
      if n.hasMore:
        var fnType = skipProcTypeToParams(getType(c.typeCache, fn))
        assert fnType.isParamsTag
        let params = fnType
        inc fnType
        let firstParam = asLocal(fnType)
        if isParamLike(firstParam.kind) and not firstParamIsCallers(params):
          someIndirection = true
        # borrowing only work from first parameters:
        discard "n already at the correct position"
      else:
        break
    else:
      break
  if n.isSymbol:
    if isParamLike(c.typeCache.fetchSymKind(n.symId)) and n.symId == c.r.firstParam:
      # There is a difference between
      # proc forward(x: var int): var int = x
      # and
      # proc access(x: Table): var int = x[].field[0]
      # and we do not try to hide it!
      result = c.r.firstParamIsCallers or someIndirection
    else:
      result = false
  else:
    result = false

func tupleHasBorrowedField(t: Cursor): bool =
  ## `tuple[x: var int]`, or the `(lent K, var V)` an `mpairs` yields.
  result = false
  var f = t
  f = sub(f)
  while f.hasMore and not result:
    var ft = f
    if f.substructureKind == KvU:
      ft = sub(ft)
      skip ft # the field name
    result = ft.typeKind in {MutT, LentT}
    skip f

proc callReturnsLocation(c: var Context; call: Cursor): bool =
  ## Whether the result of `call` is a location rather than a temporary that
  ## a write would be lost in (#3161). A `var T`, `lent T` or view result, and
  ## an iterator's yield, borrow from the first argument (`s[i]` for a `seq`,
  ## `toOpenArray(s, a, b)`, `mpairs(t)`); a `ref`/`ptr` result points to the
  ## location.
  var callee = call
  callee = sub(callee)
  if callee.isSymbol and c.typeCache.fetchSymKind(callee.symId) == IteratorY:
    result = true
  else:
    let t = getType(c.typeCache, call, {SkipAliases})
    case t.typeKind
    of MutT, LentT, RefT, PtrT, PointerT:
      result = true
    of TupleT:
      result = tupleHasBorrowedField(t)
    else:
      result = isViewType(t)

proc skipToRoot(c: var Context; n: Cursor; throughView: var bool): Cursor =
  ## The location a path is rooted in. A call that returns a temporary is the
  ## root itself: what is written through it is lost (#3161). `throughView` is
  ## set when the path leaves the root's own storage through a view: `b.data[0]`
  ## does, `b.data` and `b.len` do not.
  var n = n
  while true:
    case n.exprKind
    of DotX, AtX, ArratX, TupatX, ParX:
      inc n
    of DconvX, HconvX, ConvX, CastX:
      inc n
      skip n
    of BaseobjX:
      inc n
      skip n # skip intlit
      skip n # skip type
    of ExprX:
      n = sub(n)
      while not isLastSon(n): skip n
    of CallKinds:
      # a `.readonlyView` result is a read-only root of its own: no view built
      # on top of it, `toOpenArray(s, a, b)` of a `string`, is writable (#2924)
      if not callReturnsLocation(c, n) or callIsReadonlyView(c, n): break
      var arg = sub(n)
      skip arg # skip the `fn`
      if not arg.hasMore: break
      # borrowing only works from first parameters. A writable result that
      # borrows from a `ptr`/`ref` points into its target, which is writable
      # no matter what holds the pointer (`let p = addr x; item(p, 1) = 5`,
      # #3483): the call is the root then.
      if getType(c.typeCache, n, {SkipAliases}).typeKind != LentT and
          getType(c.typeCache, arg, {SkipAliases}).typeKind in {PtrT, RefT, PointerT}:
        break
      if isViewType(skipModifier(getType(c.typeCache, arg))):
        throughView = true
      n = arg
    else:
      break
  result = n

proc skipToRoot(c: var Context; n: Cursor): Cursor =
  var throughView = false
  result = skipToRoot(c, n, throughView)

proc mutatesThroughPointer(c: var Context; n: Cursor): bool =
  ## Is the location `n` reached through a `ref`/`ptr` dereference? A `var`
  ## parameter at the head of the path does not change that: a `func` may write
  ## the own storage of its `var` parameter, not what the parameter points to.
  ## A call that returns `var T` or a view borrows from its first argument
  ## (`s[i]` for a `seq`, `toOpenArray(s, a, b)`), so the walk continues there,
  ## as it does into the last expression of a template's `(expr ...)`.
  result = false
  var n = n
  while true:
    case n.exprKind
    of DerefX, DdotX, PatX:
      result = true
      inc n
    of DotX, AtX, ArratX, TupatX, ParX, HderefX:
      inc n
    of ExprX:
      n = sub(n)
      while not isLastSon(n): skip n
    of CallKinds:
      let t = getType(c.typeCache, n)
      if t.typeKind != MutT and not isViewType(t): break
      n = sub(n)
      skip n # skip the `fn`
      if not n.hasMore: break
    of DconvX:
      inc n
      skip n # skip the type
    of BaseobjX:
      inc n
      skip n # skip intlit
      skip n # skip type
    else: break

proc checkPointerMutation(c: var Context; n: Cursor): bool =
  ## A `.noSideEffect` routine must not mutate state behind a `ref`/`ptr`;
  ## `{.cast(noSideEffect).}` lifts the restriction.
  result = IsNoSideEffect in c.r.props and mutatesThroughPointer(c, n)
  if result:
    buildLocalErr c.dest, n.info, "cannot mutate " & asNimCode(n) &
      " through a ref/ptr in a `.noSideEffect` context", n

proc varResultThroughPointer(c: var Context; n: Cursor): bool =
  ## A `.noSideEffect` routine must not hand out a `var T` view of a location
  ## behind a `ref`/`ptr` either: its caller would write there.
  result = IsNoSideEffect in c.r.props and c.r.returnType.typeKind == MutT and
    mutatesThroughPointer(c, n)

proc varResultErr(c: var Context; n: Cursor) =
  buildLocalErr c.dest, n.info, "cannot return " & asNimCode(n) &
    " as `var` through a ref/ptr in a `.noSideEffect` context"

const
  ValueExprs = {InfX, NeginfX, NanX, FalseX, TrueX, AndX, OrX, XorX, NotX, NegX,
    SizeofX, AlignofX, OffsetofX, AconstrX, BracketX, CurlyX, SetconstrX,
    AddX, SubX, MulX, DivX, ModX, ShrX, ShlX, AshrX, BitandX, BitorX, BitxorX, BitnotX,
    EqX, NeqX, LeX, LtX, PlussetX, MinussetX, MulsetX, XorsetX, EqsetX, LesetX,
    LtsetX, InsetX, CardX, SuccX, PredX, IsX, InstanceofX, EnumtostrX,
    HighX, LowX, DefaultobjX, DefaulttupX, DefaultdistinctX, AddrX, SufX}
    ## Expressions that produce a value, never a location: they cannot be
    ## passed to a `var`/`out` parameter. `SufX` is a literal like `5'i8`.

proc borrowsFromReadonly(c: var Context; n: Cursor; allowLet = false): bool =
  result = false
  let n = skipToRoot(c, n)
  if n.isSymbol:
    # Use the type cache rather than `tryLoadSym` so that local symbols
    # (anonymous ones like `n.2` lack a module suffix) cannot collide
    # across modules through the shared `pool.syms` interning.
    var local = c.typeCache.getLocalInfo(n.symId)
    if local.kind == NoSym:
      # Foreign module-suffixed symbol; safe to load from disk.
      let res = tryLoadSym(n.symId)
      if res.status == LacksNothing:
        let l = asLocal(res.decl)
        local = LocalInfo(kind: l.kind, typ: l.typ, val: l.val)
    case local.kind
    of ConstY:
      result = true
    of LetY, GletY, TletY:
      let tk = local.typ.typeKind
      if allowLet:
        result = tk == LentT # see VarY case
      else:
        result = tk notin {MutT, OutT, LentT}
        if result and isViewType(local.typ) and not cursorIsNil(local.val):
          # Special rule to make `toOpenArray` work:
          result = borrowsFromReadonly(c, local.val)
    of VarY, GvarY, TvarY:
      result = local.typ.typeKind == LentT
    of PatternvarY:
      if not cursorIsNil(local.val):
        result = borrowsFromReadonly(c, local.val)
    of ParamY, StaticParamY:
      result = local.typ.typeKind notin {MutT, OutT, LentT, SinkT}
    else:
      result = false
  elif n.hasMore and (n.kind in {StrLit, IntLit, UIntLit, FloatLit, CharLit} or
       n.exprKind in {SufX, OconstrX, NewobjX, AconstrX} + ValueExprs or
       (n.exprKind in CallKinds and
        (not callReturnsLocation(c, n) or callIsReadonlyView(c, n)))):
    result = true
  else:
    result = false

type
  LvalueStatus = enum
    Valid
    InvalidBorrow
    LocationIsConst

proc checkTupleConstrBorrowing(c: var Context; n: Cursor): LvalueStatus =
  result = Valid
  var n = n
  n = sub(n)

  var typ = n
  assert typ.typeKind == TupleT
  inc typ
  skip n
  while n.hasMore:
    let fieldType = getTupleFieldType(typ)
    skip typ
    let isKv = n.substructureKind == KvU
    var kvStart = default(Cursor)
    if isKv:
      kvStart = n; n = sub(n)
      skip n # skip key
    if fieldType.typeKind in {MutT, LentT, OutT}:
      if not validBorrowsFrom(c, n):
        buildLocalErr(c.dest, n.info, "cannot borrow from " & asNimCode(n))
        return InvalidBorrow

    skip n

    if isKv:
      n = kvStart; skip n

proc isPlainView(t: Cursor): bool {.inline.} =
  ## A view type such as `openArray[T]`, not a `var`/`out`/`lent` binding.
  result = not cursorIsNil(t) and t.typeKind notin {MutT, OutT, LentT} and isViewType(t)

type
  ViewOrigin = enum
    WritableView
    ImmutableView   ## made from a location that is immutable here
    ReadonlyView    ## made by a `.readonlyView` call

proc viewOrigin(c: var Context; n: Cursor): ViewOrigin =
  ## What the views in the value `n` allow. A constructor stores the views it
  ## is given, so it is as restricted as the most restricted of them (#3591).
  result = WritableView
  # the walk sees through conversions, field accesses and a template's
  # `(expr ...)`, as a write does (#3576)
  let root = skipToRoot(c, n)
  if root.isSymbol:
    if c.r.readonlyViews.contains(root.symId):
      result = ReadonlyView
    elif c.r.dangerousLocations.hasKey(root.symId) or
        (isViewType(getType(c.typeCache, root)) and borrowsFromReadonly(c, root)):
      result = ImmutableView
  elif root.exprKind in CallKinds:
    if callIsReadonlyView(c, root): result = ReadonlyView
  elif root.exprKind in {OconstrX, TupconstrX, AconstrX}:
    var elem = sub(root)
    skip elem # the type
    while elem.hasMore:
      var value = elem
      if value.substructureKind == KvU:
        value = sub(value)
        skip value # the field name
      if isPlainView(getType(c.typeCache, value)):
        result = max(result, viewOrigin(c, value))
      skip elem

proc returnsUnmarkedReadonlyView(c: var Context; dest, value: Cursor): bool =
  ## Does storing `value` in `dest`, a part of the result, hand out a
  ## read-only view the routine's signature does not tell the caller about?
  result = c.r.inRoutine and IsReadonlyView notin c.r.props and
    isPlainView(c.r.returnType) and isPlainView(getType(c.typeCache, value)) and
    (cursorIsNil(dest) or rootOf(dest) == c.r.resultSym) and
    viewOrigin(c, value) == ReadonlyView

proc unmarkedReadonlyViewErr(c: var Context; n: Cursor) =
  buildLocalErr c.dest, n.info, "cannot return the read-only view " & asNimCode(n) &
    " from a routine that is not marked as `.readonlyView`", n

proc varViewFromReadonly(c: var Context; n: Cursor): bool =
  ## A `var openArray` result is the view itself, so `validBorrowsFrom` does
  ## not see it; it must still not be made from a `.readonlyView` call, or
  ## from a variable bound to one (#2924).
  let rt = c.r.returnType
  if not cursorIsNil(rt) and rt.typeKind == MutT and varIsTheView(rt.childCursor):
    let root = skipToRoot(c, n)
    result = (root.exprKind in CallKinds and callIsReadonlyView(c, root)) or
      (root.isSymbol and c.r.dangerousLocations.hasKey(root.symId))
  else:
    result = false

proc isResultUsage(c: Context; n: Cursor): bool {.inline.} =
  result = false
  if n.isSymbol:
    result = n.symId == c.r.resultSym

proc trReturn(c: var Context; n: var Cursor) =
  takeInto c.dest, n:
    if isResultUsage(c, n):
      takeTree c.dest, n
    else:
      var err = (c.r.returnExpects == WantVarTResult and not validBorrowsFrom(c, n)) or
        varViewFromReadonly(c, n)
      if err:
        buildLocalErr(c.dest, n.info, "cannot borrow from " & asNimCode(n))
        skip n
      elif c.r.returnExpects == WantVarTResult and varResultThroughPointer(c, n):
        varResultErr(c, n)
        skip n
      elif returnsUnmarkedReadonlyView(c, default(Cursor), n):
        unmarkedReadonlyViewErr c, n
        skip n
      else:
        if n.exprKind == TupconstrX:
          if checkTupleConstrBorrowing(c, n) != Valid:
            err = true
        if not err:
          let returnType = c.r.returnType
          tr c, n, c.r.returnExpects, returnType
        else:
          skip n

func wantMutable(e: Expects): bool {.inline.} =
  e in {WantVarT, WantVarTResult, WantMutableT}

func wantWritable(c: Context; e: Expects): bool {.inline.} =
  ## A location is wanted, and something may write through it: anything but
  ## the result of a `lent` routine, which only borrows (#3426).
  e.wantMutable and not (e == WantVarTResult and c.r.resultIsLent)

proc trYield(c: var Context; n: var Cursor) =
  takeInto c.dest, n:
    if wantMutable(c.r.returnExpects):
      tr c, n, c.r.returnExpects
    else:
      tr c, n, WantForwarding # c.r.returnExpects

proc mightBeDangerous(c: var Context; n: Cursor; passedToVar: bool) =
  var throughView = false
  let rootLoc = skipToRoot(c, n, throughView)
  if rootLoc.isSymbol:
    let root = rootLoc.symId
    if c.r.dangerousLocations.hasKey(root) and
        # A view variable is only read-only behind its views. Its own storage,
        # `box.n` or the view `box.data` itself, can be replaced; a `var`
        # parameter of a type that holds a view can be written through (#3591).
        (throughView or not isPlainView(getType(c.typeCache, rootLoc)) or
         (passedToVar and isViewType(skipModifier(getType(c.typeCache, n))))):
      buildLocalErr c.dest, n.info, "cannot mutate " & asNimCode(n) &
          "; binding created here: " & infoToStr(c.r.dangerousLocations.getOrQuit(root))

proc checkForDangerousLocations(c: var Context; n: var Cursor) =
  template recurse =
    while n.hasMore:
      checkForDangerousLocations c, n

  case n.kind
  of Symbol, UnknownToken, EofToken, ParLe, ParRi, ExtendedSuffix, LineInfoLit, DotToken, Ident, SymbolDef, StrLit, CharLit, IntLit, UIntLit, FloatLit:
    inc n
  of TagLit:
    if isDeclarative(n) or n.symKind in RoutineKinds:
      # a routine's body is checked on its own, in `trProcDecl`; a generic
      # one is not instantiated and must not be checked at all:
      skip n
    elif n.stmtKind == AsgnS:
      n.into:
        mightBeDangerous(c, n, passedToVar = false)
        recurse()
    elif n.stmtKind in {IncS, DecS, InclS, ExclS}:
      n.into:
        skip n # the type
        mightBeDangerous(c, n, passedToVar = false)
        recurse()
    elif n.exprKind in CallKinds:
      n.into:
        let orig = n
        var fnType = skipProcTypeToParams(getType(c.typeCache, n))
        skip n # skip `fn`
        assert fnType.isParamsTag
        inc fnType
        while n.hasMore:
          let previousFormalParam = fnType
          let param = takeLocal(fnType, SkipFinalParRi)
          let pk = param.typ.typeKind
          if pk in {MutT, OutT, LentT}:
            mightBeDangerous(c, n, passedToVar = pk != LentT)
          elif pk == VarargsT:
            # do not advance formal parameter:
            fnType = previousFormalParam
          skip n
        n = orig
        recurse()
    else:
      n.into:
        recurse()
  else:
    bug "checkForDangerousLocations: ParRi"

proc raisesTypeOf(c: var Context; value: Cursor): Cursor

proc trProcPragmas(c: var Context; n: var Cursor) =
  # we also need to traverse the `requires` pragmas!
  if n.isDotToken:
    takeTree c, n
  else:
    takeInto c.dest, n: # pragmas
      while n.hasMore:
        let pk = n.pragmaKind
        if pk == RequiresP:
          tr c, n, WantT
        elif pk == RaisesP:
          var value = n
          inc value, SkipTag
          c.r.raisesType = c.raisesTypeOf(value)
          takeTree c.dest, n
        elif pk == NoSideEffectP:
          c.r.props.incl IsNoSideEffect
          takeTree c.dest, n
        elif pk == SideEffectP:
          c.r.props.excl IsNoSideEffect
          takeTree c.dest, n
        elif pk == ClosureP:
          c.r.props.incl IsClosure
          takeTree c.dest, n
        elif pk == AssemblerP:
          c.r.props.incl IsAssembler
          takeTree c.dest, n
        elif pk == ReadonlyViewP:
          c.r.props.incl IsReadonlyView
          takeTree c.dest, n
        else:
          takeTree c.dest, n

proc genericPragmaProps(c: var Context; n: Cursor) =
  ## The `.noSideEffect`/`.sideEffect` overrides of a generic routine, read
  ## without translating its pragmas: a generic decl is only copied.
  if n.substructureKind == PragmasU:
    var n = n
    n.into:
      while n.hasMore:
        case n.pragmaKind
        of NoSideEffectP: c.r.props.incl IsNoSideEffect
        of SideEffectP: c.r.props.excl IsNoSideEffect
        of AssemblerP: c.r.props.incl IsAssembler
        else: discard
        skip n

proc castsNoSideEffect(n: Cursor): bool =
  ## `n` is a `(pragmax ...)`: true for `{.cast(noSideEffect).}: body`.
  result = false
  var n = n
  inc n # past `pragmax`
  if n.substructureKind == PragmasU:
    n.into:
      while n.hasMore:
        if n.pragmaKind == CastP:
          var inner = sub(n)
          if inner.substructureKind == PragmasU:
            inner = sub(inner)
            while inner.hasMore:
              if inner.pragmaKind == NoSideEffectP: result = true
              skip inner
        skip n

proc boundCalleeHasSideEffect(c: var Context; callee: Cursor): bool =
  ## A call in a generic body whose callee sem already bound to a routine or
  ## to a parameter of routine type: its effect does not depend on the type
  ## parameters. Late-bound callees (identifiers, locals) and templates, which
  ## are expanded per instance, are left to the instances.
  result = false
  if callee.kind == Symbol:
    let k = c.typeCache.fetchSymKind(callee.symId)
    if k in {ProcY, FuncY, IteratorY, ConverterY, MethodY, ParamY}:
      let tt = getType(c.typeCache, callee)
      let fnType = skipProcTypeToParams(tt)
      if fnType.isParamsTag:
        var pragmas = fnType
        skip pragmas # params
        skip pragmas # return type
        result = calleeEffect(tt.skipModifier, pragmas) == HasSideEffect

proc noteLocal(c: var Context; local: Local) =
  ## A let/var/const local of a routine that nothing references is an error,
  ## reported when the routine is done (`reportUnusedLocals`). Exempt: a
  ## `(used)` local -- marked so, or declared by a template or macro
  ## expansion -- `_`, a compiler temporary, a `for` variable and the locals
  ## of a generic instance, which is checked as its generic.
  let name = local.name.symId
  c.typeCache.registerLocal(name, local.kind, local.typ, local.val)
  if c.r.inRoutine and local.kind in {LetY, VarY, ConstY, CursorY} and
      not c.inLoopVars and c.inferredOwner == NoSymId and
      not hasPragma(local.pragmas, UsedP):
    let basename = pool.symBasename(name)
    if basename.len > 0 and basename != "_" and basename[0] != '`':
      c.r.mustBeUsed.add (name, local.name.info)
      if c.lookedUp.contains(name): c.typeCache.markUsed(name)

proc reportUnusedLocals(c: var Context; bodyStart: int) =
  ## Appends the errors for the unused locals to the routine body that starts
  ## at `bodyStart`.
  var reopened = false
  for (name, info) in c.r.mustBeUsed:
    if c.typeCache.getLocalInfo(name).used == 0:
      if not reopened:
        c.dest.reopenLastTree bodyStart
        reopened = true
      buildLocalErr c.dest, info, "'" & pool.symBasename(name) &
        "' is declared but not used; mark it `{.used.}` if that is intended"
  if reopened: c.dest.addParRi()

proc checkFor(c: var Context; n: Cursor) =
  ## Every statement of an `.assembler` body is one instruction, and a `for`
  ## is whatever its iterator expands to.
  if n.stmtKind == ForS and IsAssembler in c.r.props:
    buildLocalErr c.dest, n.info, "an `.assembler` proc cannot contain a " &
      "`for` loop; use `while true` and `break`"

proc trGenericBody(c: var Context; n: var Cursor) =
  ## Copies the body of a generic routine. It notes its locals and what they
  ## reference: the instances are checked in full, but an unused local is
  ## reported once, at the generic. For a `.noSideEffect` routine it reports
  ## what violates `.noSideEffect` independently of the type parameters:
  ## calls of bound side-effecting routines and uses of global variables, so
  ## that the error does not depend on the generic being instantiated. For an
  ## `.assembler` routine it reports every `for` for the same reason.
  let noSideEffect = IsNoSideEffect in c.r.props
  case n.kind
  of Symbol:
    c.typeCache.markUsed(n.symId)
    if noSideEffect and c.typeCache.fetchSymKind(n.symId) in {GvarY, TvarY}:
      buildLocalErr c.dest, n.info, "use of global/thread-local variable '" & asNimCode(n) & "' in .noSideEffect context"
      inc n
    else:
      takeTree c.dest, n
  of TagLit:
    if isDeclarative(n) or n.symKind in RoutineKinds or
        (noSideEffect and n.stmtKind == PragmaxS and castsNoSideEffect(n)):
      takeTree c.dest, n
    elif noSideEffect and n.exprKind in CallKinds and
        boundCalleeHasSideEffect(c, n.childCursor):
      buildLocalErr c.dest, n.info, "cannot call a routine with side effects from a `.noSideEffect` context"
      skip n
    else:
      if n.symKind in {LetY, VarY, ConstY, CursorY} and n.childCursor.isSymbolDef:
        noteLocal c, asLocal(n)
      checkFor c, n
      let outerLoopVars = c.inLoopVars
      let outerProps = c.r.props
      if n.substructureKind in {UnpackflatU, UnpacktupU}: c.inLoopVars = true
      if n.symKind == ConstY: c.r.props.excl IsAssembler # evaluated at compile time
      takeInto c.dest, n:
        while n.hasMore:
          trGenericBody c, n
      c.inLoopVars = outerLoopVars
      c.r.props = outerProps
  else:
    takeTree c.dest, n

# ── `{.linearObligation(x, i, "reason").}` ──────────────────────────────────
# From the obligation to the end of its statement list, `x` may only be
# written element-wise, at `x[i]` or `x[i ± const]` with one offset, through
# built-in indexing or a `system.linear` accessor; and once it is written,
# no other element of it may be read. A code generator (the `std/parfor`
# plugin) emits it for what only this pass knows: which arguments a call
# takes by `var`, which calls return a location, which accessors are linear.

type
  ElemUse = object
    info: NifLineInfo
    off: int    ## the element is `x[i + off]`
    write: bool
  ObligationCheck = object
    root, index: SymId
    uses: seq[ElemUse]          ## the elements of `root` at a fine index
    reads: seq[NifLineInfo]     ## the other reads of `root`
    errors: seq[(NifLineInfo, string)]

proc hasLinearPragma(pragmas: Cursor): bool =
  ## Does the routine's pragma list carry `system.linear`, a custom pragma
  ## that sem keeps as `(pragma linear.0.sys…)`? A `linear` of another
  ## module is not it.
  const LinearName = "linear.0." & SystemModuleSuffix
  result = false
  if pragmas.substructureKind == PragmasU:
    var p = pragmas.childCursor
    while p.hasMore and not result:
      if p.pragmaKind == PragmaP:
        let s = p.childCursor
        result = s.isSymbol and pool.syms[s.symId] == LinearName
      skip p

proc indexOffset(n: Cursor; index: SymId; off: var int): bool =
  ## Is `n` `i`, `i + c`, `c + i` or `i - c`, with `c` an integer literal?
  result = false
  if n.isSymbol:
    if n.symId == index:
      off = 0
      result = true
  elif n.exprKind in {AddX, SubX}:
    var a = n.childCursor
    skip a # the type
    var b = a
    skip b
    if a.isSymbol and a.symId == index and b.kind == IntLit:
      off = int(b.intVal)
      if n.exprKind == SubX: off = -off
      result = true
    elif n.exprKind == AddX and b.isSymbol and b.symId == index and a.kind == IntLit:
      off = int(a.intVal)
      result = true

proc elementUse(o: var ObligationCheck; info: NifLineInfo; idx: Cursor; write: bool) =
  var off = 0
  if indexOffset(idx, o.index, off):
    o.uses.add ElemUse(info: info, off: off, write: write)
  elif write:
    o.errors.add (info, "cannot mutate `" & pool.symBasename(o.root) &
      "` at an index other than the loop index plus or minus a constant")
  else:
    o.reads.add info

proc checkObligation(c: var Context; o: var ObligationCheck; n: var Cursor; write: bool) =
  ## Walks `n`, a location that is mutated when `write` holds.
  template rest() =
    while n.hasMore: checkObligation(c, o, n, false)
  case n.kind
  of Symbol:
    if n.symId == o.root:
      if write:
        o.errors.add (n.info, "cannot mutate `" & pool.symBasename(o.root) &
          "` other than element-wise, through built-in indexing or a `.linear` accessor")
      else:
        o.reads.add n.info
    inc n
  of TagLit:
    if isDeclarative(n):
      skip n
    elif n.symKind in RoutineKinds and isGeneric(asRoutine(n)):
      skip n # not instantiated, not checked
    elif n.exprKind in {ArratX, AtX}:
      n.into:
        if n.isSymbol and n.symId == o.root:
          let info = n.info
          inc n
          elementUse(o, info, n, write)
        else:
          checkObligation(c, o, n, write)
        rest()
    elif n.exprKind in {DotX, TupatX, ParX}:
      n.into:
        checkObligation(c, o, n, write)
        rest()
    elif n.exprKind in {DconvX, HconvX, ConvX, CastX}:
      n.into:
        skip n # the type
        checkObligation(c, o, n, write)
        rest()
    elif n.stmtKind == AsgnS:
      n.into:
        checkObligation(c, o, n, true)
        rest()
    elif n.stmtKind in {IncS, DecS, InclS, ExclS}:
      n.into:
        skip n # the type
        checkObligation(c, o, n, true)
        rest()
    elif n.exprKind in CallKinds:
      var fnType = skipProcTypeToParams(getType(c.typeCache, n.childCursor))
      if not fnType.isParamsTag:
        n.into: rest()
        return
      var after = fnType
      skip after # the parameters
      # a view result, `toOpenArray(x)`, is written through its first argument
      let returnsLocation = after.typeKind in {MutT, LentT} or isViewType(after)
      skip after # the return type
      let linear = hasLinearPragma(after)
      inc fnType
      n.into:
        checkObligation(c, o, n, false) # the `fn`
        var first = true
        while n.hasMore:
          let previousFormalParam = fnType
          let pk = if fnType.hasMore: takeLocal(fnType, SkipFinalParRi).typ.typeKind
                   else: NoType
          if pk == VarargsT:
            fnType = previousFormalParam # do not advance the formal parameter
          let w = pk in {MutT, OutT} or (first and write and returnsLocation)
          if first and linear and n.isSymbol and n.symId == o.root:
            # `x[k] = v` or `x[k]` of a `.linear` accessor: the element `x[k]`
            let info = n.info
            inc n
            if n.hasMore:
              elementUse(o, info, n, w)
          else:
            checkObligation(c, o, n, w)
          first = false
    else:
      n.into: rest()
  else:
    inc n

proc trObligation(c: var Context; n: var Cursor) =
  ## `(pragmas (linearObligation X I STR?))`: checks the rest of the statement
  ## list, then is dropped.
  var p = n
  inc p # (linearObligation
  inc p
  if p.isSymbol and c.typeCache.fetchSymKind(p.symId) in
      {VarY, LetY, ParamY, ResultY, CursorY, GvarY, GletY, TvarY, TletY}:
    var o = ObligationCheck(root: p.symId)
    inc p
    if p.isSymbol:
      o.index = p.symId
      inc p
      let reason = if p.hasMore and p.kind == StrLit: pool.strings[p.strId]
                   else: "is under a `linearObligation`"
      var r = n
      skip r
      while r.hasMore:
        checkObligation(c, o, r, false)
      var written = false
      var wOff = 0
      for u in o.uses:
        if u.write:
          if not written:
            written = true
            wOff = u.off
          elif u.off != wOff:
            o.errors.add (u.info, "cannot mutate `" & pool.symBasename(o.root) &
              "` at two different offsets of the loop index")
      if written:
        for u in o.uses:
          if not u.write and u.off != wOff:
            o.reads.add u.info
        for info in o.reads:
          o.errors.add (info, "cannot read `" & pool.symBasename(o.root) &
            "` other than at the element that is written")
      for e in o.errors:
        buildLocalErr c.dest, e[0], e[1] & ": `" & pool.symBasename(o.root) &
          "` " & reason
  skip n

proc isObligation(n: Cursor): bool =
  result = false
  if n.stmtKind == PragmasS:
    let p = n.childCursor
    result = p.hasMore and p.pragmaKind == LinearObligationP

proc trProcDecl(c: var Context; n: var Cursor) =
  let decl = n
  c.typeCache.openScope(ProcScope)
  let props = if decl.stmtKind in {FuncS, IteratorS, ConverterS}: {IsNoSideEffect} else: {}
  var r = CurrentRoutine(returnExpects: WantT, props: props, inRoutine: true)
  swap c.r, r
  let outerOwner = c.inferredOwner
  takeInto c.dest, n:
    let symId = n.symId
    var isGeneric = false
    for i in 0..<BodyPos:
      if i == TypevarsPos:
        isGeneric = n.substructureKind == TypevarsU
        if n.typeKind == InvokeT and outerOwner == NoSymId:
          c.inferredOwner = symId
        takeTree c.dest, n
      elif i == ParamsPos:
        c.typeCache.registerParams(symId, decl, n)
        var params = n
        inc params
        let firstParam = asLocal(params)
        if c.inferredOwner == symId and isParamLike(firstParam.kind):
          c.inferredOwnerParam = firstParam.typ
        if isParamLike(firstParam.kind):
          c.r.firstParam = firstParam.name.symId
          # A generic body's borrows are checked in its instances.
          c.r.firstParamIsCallers = not isGeneric and firstParamIsCallers(n)
        takeTree c.dest, n
      elif i == ProcPragmasPos:
        if isGeneric:
          genericPragmaProps(c, n)
          takeTree c.dest, n
        else:
          trProcPragmas(c, n)
      elif i == ReturnTypePos:
        c.r.returnType = n
        # a `var`/`lent` view is the view itself, not a pointer to it (see
        # `lengcgen.trType`), so its result is not taken by address
        if n.typeKind == OutT or
            (n.typeKind in {MutT, LentT} and not varIsTheView(n.childCursor)):
          c.r.returnExpects = WantVarTResult
          c.r.resultIsLent = n.typeKind == LentT
        takeTree c.dest, n
      else:
        takeTree c.dest, n

    let bodyStart = c.dest.len
    if isGeneric:
      trGenericBody c, n
    else:
      var body = n
      tr c, n, c.r.returnExpects
      if c.r.dangerousLocations.len > 0:
        # reopen the body `(stmts)` just emitted by `tr` to append the
        # deferred dangerous-location checks:
        c.dest.reopenLastTree bodyStart
        checkForDangerousLocations c, body
        c.dest.addParRi()
    if c.r.mustBeUsed.len > 0:
      reportUnusedLocals c, bodyStart
  c.inferredOwner = outerOwner
  swap c.r, r
  c.typeCache.closeScope()

proc objKeyOf(s: SymId): SymId =
  ## The object type behind a `ref` exception type: `E = ref object of B`
  ## is its own key, `ref Exception` and an alias of either lead to theirs.
  var s = s
  for _ in 0 ..< 20:
    let res = tryLoadSym(s)
    if res.status != LacksNothing or res.decl.stmtKind != TypeS: return s
    var body = asTypeDecl(res.decl).body
    if body.typeKind == RefT: inc body
    if body.isSymbol: s = body.symId
    else: return s
  result = s

proc objKeyOf(t: Cursor): SymId =
  var t = t
  if t.typeKind == RefT: inc t
  result = if t.isSymbol: objKeyOf(t.symId) else: NoSymId

proc isRefSubtype(x, t: Cursor): bool =
  ## Whether every value of the `ref` type `x` is also a `t`.
  let xs = objKeyOf(x)
  let ts = objKeyOf(t)
  if xs == NoSymId or ts == NoSymId: return true # a generic instance: sem's call
  if pool.symSameEntity(xs, ts): return true
  for p in inheritanceChain(xs):
    if pool.symSameEntity(objKeyOf(p), ts): return true
  result = false

proc raisesTypeOf(c: var Context; value: Cursor): Cursor =
  ## The type a `(raises T)` pragma names, given its value position (what
  ## `extractPragma` returns); a bare `(raises)` is `ErrorCode`.
  result = if value.hasMore: value else: cursorAt(c.errorCodeType, 0)

proc checkRaise(c: var Context; x: RaisedType; info: NifLineInfo; reachesRoutine: bool) =
  ## `x` is raised here. The innermost `try` with an arm for it catches it; an
  ## `ErrorCode` arm takes only `ErrorCode`, a `ref` arm only its subtypes and
  ## the catch-all everything. What no arm catches leaves the routine, and must
  ## be what the routine raises: nothing translates one kind of error into the
  ## other. `reachesRoutine` is false for a `raise` statement, which sem has
  ## already compared with the routine.
  if x.family notin {CodeRaises, RefRaises}: return
  var i = c.r.tries.len - 1
  while i >= 0:
    if x.family == RefRaises:
      c.r.tries[i].reachesRef = true
      for t in c.r.tries[i].refArms:
        if isRefSubtype(x.typ, t): return
    elif c.r.tries[i].catchesCode:
      return
    if c.r.tries[i].catchAll:
      c.r.tries[i].toCatchAll.add x
      return
    dec i
  if not reachesRoutine: return
  if cursorIsNil(c.r.raisesType):
    if c.r.tries.len == 0 and c.r.armRaises.len == 0:
      buildLocalErr c.dest, info, "cannot call a routine marked as `.raises` outside of a `try`..`except` block"
    else:
      buildLocalErr c.dest, info, "`" & typeToString(x.typ) &
        "` raised here is not caught by any `except` arm, and the routine is not `.raises`"
  else:
    let rf = raisesFamily(c.r.raisesType)
    if rf == UnknownRaises: return
    if rf != x.family or (rf == RefRaises and not isRefSubtype(x.typ, c.r.raisesType)):
      buildLocalErr c.dest, info, "`" & typeToString(x.typ) &
        "` raised here cannot leave a routine that raises `" &
        typeToString(c.r.raisesType) & "`, and nothing converts one into the other"

proc callCanRaise(c: var Context; raisesValue: Cursor; info: NifLineInfo) =
  let t = c.raisesTypeOf(raisesValue)
  checkRaise c, RaisedType(family: raisesFamily(t), typ: t), info, true

proc trCallArgs(c: var Context; n: var Cursor; fnType: Cursor; info: NifLineInfo) =
  var fnType = skipProcTypeToParams(fnType)
  assert fnType.isParamsTag
  fnType.into:
    while n.hasMore:
      var e = WantT
      let previousFormalParam = fnType
      let param = takeLocal(fnType, SkipFinalParRi)
      var pk = param.typ.typeKind
      if pk in {MutT, LentT}:
        var elemType = param.typ
        inc elemType
        if varIsTheView(elemType):
          e = WantMutableT
        else:
          e = WantVarT
      elif pk == OutT:
        e = WantVarT
      elif pk == VarargsT:
        # do not advance formal parameter:
        fnType = previousFormalParam
      if pk in {MutT, OutT} and checkPointerMutation(c, n):
        skip n
      else:
        tr c, n, e, param.typ
    while fnType.hasMore: skip fnType
  # skip return type:
  skip fnType
  # now at the pragmas position:
  let raisesValue = extractPragma(fnType, RaisesP)
  if not cursorIsNil(raisesValue):
    callCanRaise(c, raisesValue, info)

proc firstArgIsMutable(c: var Context; n: Cursor): bool =
  assert n.exprKind in CallKinds
  var n = n
  n = sub(n)
  assert n.hasMore
  skip n
  if n.hasMore:
    result = not borrowsFromReadonly(c, n)
  else:
    result = false

proc cannotPassToVar(dest: var TokenBuf; info: NifLineInfo; arg: Cursor) =
  let msg = "cannot pass " & asNimCode(arg) & " to var/out T parameter"
  when defined(debug):
    writeStackTrace()
    echo infoToStr(info) & " Error: " & msg
    quit msg
  dest.buildTree ErrT, info:
    dest.addSubtree arg
    dest.addStrLit(msg, info)

proc trPragmaBlock(c: var Context; n: var Cursor) =
  takeInto c.dest, n: # pragmax
    var isCast = false
    var disableNoSideEffect = false
    takeInto c.dest, n: # pragmas
      while n.hasMore:
        if n.pragmaKind == KeepOverflowFlagP:
          c.dest.takeTree n # keepOverflowFlag
        elif n.pragmaKind == CastP:
          # Look at the inner pragma list of `(cast (pragmas X*))` to decide which
          # routine props to suppress. Only `noSideEffect` clears `IsNoSideEffect`;
          # other recognized cast pragmas (e.g. `uncheckedAssign`) are passed through
          # without touching props.
          isCast = true
          var inner = n
          inner = sub(inner) # past `cast`
          if inner.substructureKind == PragmasU:
            inner = sub(inner)
            while inner.hasMore:
              if inner.pragmaKind == NoSideEffectP:
                disableNoSideEffect = true
              skip inner
          c.dest.takeTree n # cast pragma
        else:
          bug "unknown pragma block: " & toString(n, false)
    if isCast:
      let oldProps = c.r.props
      if disableNoSideEffect:
        c.r.props.excl IsNoSideEffect
      tr(c, n, WantT)
      c.r.props = oldProps
    else:
      tr(c, n, WantT)

proc trCall(c: var Context; n: var Cursor; e: Expects; dangerous: var bool) =
  let info = n.info
  let callExpr = n

  var callBuf = createTokenBuf()

  swap c.dest, callBuf
  let head = n.load()
  let callStart = n
  n = sub(n)
  template bailCannotPassToVar() =
    while n.hasMore: skip n
    n = callStart; skip n # leave the call without emitting into callBuf
    swap c.dest, callBuf # restore original dest; discard partial callBuf
    cannotPassToVar c.dest, info, callExpr
    return

  let tt = getType(c.typeCache, n)
  let fnType = skipProcTypeToParams(tt)
  if not fnType.isParamsTag:
    bug "derefs trCall: callee type not params at " & infoToStr(n.info)
  # Declared here (not up top) so its body can see `fnType`: Nimony resolves
  # template-body identifiers eagerly, so a template referencing a
  # later-declared local fails to self-host.
  template finishCallArgs() =
    trCallArgs(c, n, fnType, info)
    c.dest.addParRi(n.endInfo)
    n = callStart; skip n
  var retType = fnType
  skip retType
  var pragmas = retType
  skip pragmas
  if IsNoSideEffect in c.r.props:
    if calleeEffect(tt.skipModifier, pragmas) == HasSideEffect:
      swap c.dest, callBuf
      buildLocalErr c.dest, n.info, "cannot call a routine with side effects from a `.noSideEffect` context"
      n = callExpr
      skip n
      return

  # (call) at the `fn`'s position; a `fn` without one (a plugin's `bindSym`
  # choice) leaves the call's own
  c.dest.addParLe(head.tagId, if n.info.isValid: n.info else: info)
  tr c, n, WantT # `fn` part of the call

  var needHderef = false
  if retType.typeKind in {MutT, LentT}:
    if e in {WantT, WantForwarding}:
      needHderef = not varIsTheView(retType.childCursor)
      finishCallArgs()
    elif retType.typeKind == LentT and wantWritable(c, e):
      # a `lent` result is a read-only borrow, whatever the first argument is
      bailCannotPassToVar()
    elif e in {WantVarTResult, WantTButSkipDeref} or firstArgIsMutable(c, callExpr):
      finishCallArgs()
    elif not dangerous:
      # Danger zone here! Consider: `for d in items(a)` where `a` is immutable.
      # Which is turned to `var d: var T = a[i]`.
      # Wether we can allow this or not depends on whether `d` is used later on for mutations!
      # Thus we mark the binding as "dangerous". In a second pass we then look for the pattern
      # `passedToVar(d)` or `d[] = value` and flag them as errornous.
      dangerous = true
      finishCallArgs()
    else:
      bailCannotPassToVar()
  elif e.wantMutable:
    # a `.readonlyView` routine's result is never mutable, see #2924
    if isViewType(retType) and not hasPragma(pragmas, ReadonlyViewP) and
        firstArgIsMutable(c, callExpr):
      finishCallArgs()
    else:
      bailCannotPassToVar()
  else:
    finishCallArgs()

  swap c.dest, callBuf
  if needHderef and not endsWithOpenHderef(c.dest):
    c.dest.addParLe(HderefX, info)
    c.dest.add callBuf
    c.dest.addParRi()
  else:
    c.dest.add callBuf

proc readonlyViewBinding(c: var Context; le, ri: Cursor; expected: Cursor) =
  ## A view variable bound to a read-only view, such as the result of a
  ## `.readonlyView` call or another such variable, must not be written
  ## through (#3295). The property sticks to the variable: every write through
  ## it is rejected at the end of the routine, wherever it is.
  let isAsgn = le.kind != SymbolDef
  if isPlainView(expected) or
      (isAsgn and not cursorIsNil(expected) and isViewType(skipModifier(expected))):
    # `box.data = view` restricts `box`: the property is not tracked per field
    let dest = if isAsgn: skipToRoot(c, le) else: le
    if dest.kind == SymbolDef or dest.isSymbol:
      let origin = viewOrigin(c, ri)
      # A `var` parameter hands the view to the caller, who does not see the
      # restriction: the store itself is rejected then, but only for a
      # `.readonlyView` result.
      let minOrigin =
        if isAsgn and not isPlainView(getType(c.typeCache, dest)): ReadonlyView
        else: ImmutableView
      if origin >= minOrigin:
        if not c.r.dangerousLocations.hasKey(dest.symId):
          c.r.dangerousLocations[dest.symId] = ri.info
        if origin == ReadonlyView:
          c.r.readonlyViews.incl dest.symId

proc trAsgnRhs(c: var Context; le: Cursor; ri: var Cursor; e: Expects;
               expected: Cursor = default(Cursor)) =
  readonlyViewBinding c, le, ri, expected
  if ri.exprKind in CallKinds:
    var dangerous = false
    trCall c, ri, e, dangerous
    if dangerous:
      let s = rootOf(le)
      if s != NoSymId:
        c.r.dangerousLocations[s] = ri.info
  else:
    tr c, ri, e, expected

proc trIncDec(c: var Context; n: var Cursor) =
  ## `(inc T x y?)` mutates the location `x` in place, as the call it used to
  ## be did through its `var` parameter: the same checks apply, a `let` or a
  ## `ref` reached from a `.noSideEffect` routine cannot be stepped.
  takeInto c.dest, n:
    takeTree c.dest, n # the type
    if checkPointerMutation(c, n):
      skip n # the error stands in for the location
    elif n.exprKind in {HconvX, ConvX, CastX} or borrowsFromReadonly(c, n):
      # a conversion to another type is a value, as for a `var` argument
      cannotPassToVar c.dest, n.info, n
      skip n
    else:
      tr c, n, WantT
    while n.hasMore:
      tr c, n, WantT # the step

proc trAsgn(c: var Context; n: var Cursor) =
  takeInto c.dest, n:
    var e = WantT
    var err = Valid
    var errAlreadyEmitted = false
    let le = n
    if isResultUsage(c, le):
      e = c.r.returnExpects
      if e == WantVarTResult:
        tr c, n, e
        if not validBorrowsFrom(c, n):
          err = InvalidBorrow
        elif varResultThroughPointer(c, n):
          errAlreadyEmitted = true
          varResultErr(c, n)
          skip n
      else:
        tr c, n, e
        if varViewFromReadonly(c, n):
          err = InvalidBorrow
        elif n.exprKind == TupconstrX:
          if checkTupleConstrBorrowing(c, n) != Valid:
            # already emitted an error:
            errAlreadyEmitted = true
            skip n
    elif checkPointerMutation(c, le):
      errAlreadyEmitted = true
      skip n
      tr c, n, WantT
    elif borrowsFromReadonly(c, n, allowLet = le.isSymbol):
      # A bare-symbol destination is a whole-variable (re)assignment, handled by
      # the definite-assignment pass in contracts_fir; a projection (`a.field`,
      # `a[i]`) of a `let` mutates its contents and must be rejected here.
      err = LocationIsConst
    else:
      tr c, n, e
    if not errAlreadyEmitted and err == Valid and returnsUnmarkedReadonlyView(c, le, n):
      errAlreadyEmitted = true
      unmarkedReadonlyViewErr c, n
      skip n
    if not errAlreadyEmitted:
      case err
      of InvalidBorrow:
        buildLocalErr c.dest, n.info, "cannot borrow from " & asNimCode(n)
        skip n
      of LocationIsConst:
        buildLocalErr c.dest, n.info, "cannot mutate expression " & asNimCode(n)
        tr c, n, e
        skip n
        #tr c, n, e
      else:
        trAsgnRhs c, le, n, e, getType(c.typeCache, le)

proc trSonsLocation(c: var Context; n: var Cursor; e: Expects) =
  if not n.isTagLit:
    takeTree c, n
  elif n.exprKind in {DotX, DdotX}:
    takeInto c.dest, n:
      tr c, n, e
      while n.hasMore:
        takeTree c.dest, n
  else:
    takeInto c.dest, n:
      while n.hasMore:
        tr c, n, e

proc trLocation(c: var Context; n: var Cursor; e: Expects) =
  # Idea: A variable like `x` does not own its value as it can be read multiple times.
  let typ = getType(c.typeCache, n)
  let k = typ.typeKind
  if k in {MutT, OutT, LentT}:
    if e.wantMutable:
      # Consider `fvar(returnsVar(someLet))`: We must not allow this.
      if wantWritable(c, e) and borrowsFromReadonly(c, n):
        cannotPassToVar c.dest, n.info, n
        skip n
      else:
        trSonsLocation c, n, WantT
    else:
      if (k in {MutT, LentT} and not varIsTheView(typ.childCursor)) or k == OutT:
        if endsWithOpenHderef(c.dest):
          trSonsLocation c, n, WantT
        else:
          c.dest.addParLe(HderefX, n.info)
          trSonsLocation c, n, WantT
          c.dest.addParRi()
      else:
        trSonsLocation c, n, WantT
  elif e.wantMutable:
    if e == WantVarTResult:
      c.dest.addParLe(HaddrX, n.info)
      if n.isSymbol:
        takeTree c, n
      else:
        trSonsLocation c, n, WantT
      c.dest.addParRi()
    elif borrowsFromReadonly(c, n):
      cannotPassToVar c.dest, n.info, n
      skip n
    elif e == WantMutableT:
      # a `var openArray` is passed by value, like the view it is
      trSonsLocation c, n, WantT
    else:
      c.dest.addParLe(HaddrX, n.info)
      trSonsLocation c, n, WantT
      c.dest.addParRi()
  else:
    trSonsLocation c, n, WantT

proc trRoutineGlobalInit(c: var Context; le: Cursor; ri: var Cursor; e: Expects;
                         typ: Cursor) =
  ## A routine's `.global`/`.threadvar` is initialized once, before the
  ## module's toplevel statements (`xelim.trLocal`): its initializer is module
  ## level code, which no `try` of the routine encloses and no error can leave
  ## through the routine.
  var tries: seq[TryFrame] = @[]
  var armRaises: seq[seq[RaisedType]] = @[]
  var raisesType = default(Cursor)
  swap c.r.tries, tries
  swap c.r.armRaises, armRaises
  swap c.r.raisesType, raisesType
  trAsgnRhs c, le, ri, e, typ
  swap c.r.tries, tries
  swap c.r.armRaises, armRaises
  swap c.r.raisesType, raisesType

proc trLocal(c: var Context; n: var Cursor) =
  let kind = n.symKind
  let local = asLocal(n)
  takeInto c.dest, n:
    let name = n
    if kind == ResultY:
      c.r.resultSym = name.symId
    for i in 0..<LocalTypePos:
      takeTree c.dest, n
    let typ = n
    takeTree c.dest, n
    noteLocal c, local
    if kind == PatternvarY:
      c.dest.addParLe(HaddrX, n.info)
      tr c, n, WantT
      c.dest.addParRi()
    else:
      let e = if typ.typeKind in {OutT, MutT, LentT}: WantVarT else: WantT
      if c.r.inRoutine and kind in {GvarY, GletY, TvarY, TletY}:
        trRoutineGlobalInit c, name, n, e, typ
      else:
        trAsgnRhs c, name, n, e, typ
    when defined(debugSigmatch):
      if n.hasMore:
        let u = n.info
        echo "LOCAL LEFTOVER kind=", n.kind,
          (if n.isTagLit: " tag=" & globalTags.tags[n.tagId] else: ""),
          " at ", realFile(pool.filenames[u.file]), ":", u.line, ":", u.col

proc trStmtListExpr(c: var Context; n: var Cursor; outerE: Expects;
                    expected: Cursor = default(Cursor)) =
  takeInto c.dest, n:
    while n.hasMore:
      if isLastSon(n):
        tr c, n, outerE, expected
      else:
        tr c, n, WantT

func fieldMode(k: TypeKind; outerE: Expects): Expects {.inline.} =
  if k in {MutT, OutT, LentT}:
    (if outerE == WantForwarding: WantVarTResult else: WantVarT)
  else:
    WantT

proc trObjConstr(c: var Context; n: var Cursor; outerE: Expects) =
  takeInto c.dest, n:
    let objType = n
    takeTree c.dest, n # type
    while n.hasMore:
      assert n.substructureKind == KvU
      takeInto c.dest, n:
        # Look up the *field's declared type* before consuming the key, so
        # `tr` knows whether to insert HderefX/HaddrX coercions for fields
        # that legitimately carry `lent`/`var`/`out`/`mut` qualifiers.
        # `tryLoadSym` does not reliably resolve field symbols (they live
        # inside the owning type decl), so use `typenav.lookupField` which
        # walks the object body.
        var fieldKind: TypeKind = NoType
        var fieldType = default(Cursor)
        if n.isSymbol:
          fieldType = lookupField(c.typeCache, objType, n.symId)
          if not cursorIsNil(fieldType):
            fieldKind = fieldType.typeKind
        takeTree c.dest, n # key
        tr c, n, fieldMode(fieldKind, outerE), fieldType
        if n.hasMore:
          # optional inheritance
          takeTree c.dest, n

proc trTupleConstr(c: var Context; n: var Cursor; outerE: Expects) =
  takeInto c.dest, n:
    var typ = n
    assert typ.typeKind == TupleT
    inc typ
    takeTree c.dest, n # type
    while n.hasMore:
      let fieldType = getTupleFieldType(typ)
      skip typ
      let e = fieldMode(fieldType.typeKind, outerE)
      if n.substructureKind == KvU:
        takeInto c.dest, n:
          takeTree c.dest, n # skip key
          tr c, n, e, fieldType
      else:
        tr c, n, e, fieldType

proc hookOf(c: var Context; op: AttachedOp; s: SymId): SymId =
  result = NoSymId
  if c.hooks[].hasKey(s):
    result = c.hooks[].getOrQuit(s).a[op]
  if result == NoSymId:
    result = tryLoadHook(op, s)

proc isErrorHook(c: var Context; fn: SymId): bool =
  if fn in c.lifter.errorInstances:
    result = true
  else:
    let res = tryLoadSym(fn)
    result = res.status == LacksNothing and res.decl.symKind.isRoutine and
      hasPragma(asRoutine(res.decl).pragmas, ErrorP)

proc collectCopyHooks(c: var Context; op: AttachedOp; t: Cursor;
                      hooks: var seq[SymId]; copiesOwned: var bool;
                      visited: var HashSet[SymId]) =
  ## The hooks a copy of type `t` runs: `t`'s own `=dup`/`=copy` (its
  ## sibling when it has only one) or, for a type whose hooks the lifter
  ## derives, the ones of its fields and elements.
  var t = t
  while t.typeKind in {MutT, LentT, SinkT, OutT}: t = t.childCursor
  if t.isSymbol:
    let s = t.symId
    if s in visited: return
    visited.incl s
    let sibling = if op == attachedDup: attachedCopy else: attachedDup
    var hook = hookOf(c, op, s)
    if hook == NoSymId: hook = hookOf(c, sibling, s)
    if hook != NoSymId:
      hooks.add hook
    elif pool.sym(s).module == c.thisModule:
      # another module's type without hooks is trivial: its module forged
      # the ones it needs. Only this module's types may not have them yet.
      let d = tryLoadSym(s)
      if d.status == LacksNothing and d.decl.symKind == TypeY:
        let decl = asTypeDecl(d.decl)
        if decl.typevars.substructureKind != TypevarsU:
          collectCopyHooks(c, op, decl.body, hooks, copiesOwned, visited)
    return
  case t.typeKind
  of ObjectT:
    var n = sub(t) # bounds the walk to the object body
    if not n.isDotToken:
      collectCopyHooks(c, op, n, hooks, copiesOwned, visited) # the base type
    skip n
    var iter = initObjFieldIter()
    while nextField(iter, n):
      let field = takeLocal(n, SkipFinalParRi)
      # a `.cursor` field is bit-copied by the derived hooks:
      if field.kind in {FldY, GfldY} and not hasPragma(field.pragmas, CursorP):
        collectCopyHooks(c, op, field.typ, hooks, copiesOwned, visited)
  of TupleT:
    var n = sub(t)
    while n.hasMore:
      collectCopyHooks(c, op, getTupleFieldType(n), hooks, copiesOwned, visited)
      skip n
  of ArrayT, DistinctT:
    collectCopyHooks(c, op, t.childCursor, hooks, copiesOwned, visited)
  of OwnedT:
    copiesOwned = true
  else:
    discard

proc markErrorInstance(c: var Context) =
  ## The generic instance being translated copies a value that cannot be
  ## copied. A type's `=copy` is unavailable when its `=dup` is and the other
  ## way round, as for the lifter's hooks: seq's `=copy` only calls
  ## `copyImpl`, it is `.error` because seq's `=dup` is.
  let fn = c.inferredOwner
  c.lifter.errorInstances.incl fn
  var t = c.inferredOwnerParam
  if t.typeKind == MutT: t = t.childCursor
  if t.isSymbol:
    let dup = hookOf(c, attachedDup, t.symId)
    let copy = hookOf(c, attachedCopy, t.symId)
    if fn == dup and copy != NoSymId:
      c.lifter.errorInstances.incl copy
    elif fn == copy and dup != NoSymId:
      c.lifter.errorInstances.incl dup

proc noteCopy(c: var Context; op: AttachedOp; n: Cursor) =
  ## `n` is `(dup x)` or `(copy a b)` in a generic instance: when the copy
  ## runs an `.error` hook, the instance is `.error`. The instances of the
  ## hooks of `x`'s type come before this one, sem instantiates a type's
  ## arguments first.
  let fn = c.inferredOwner
  if fn == NoSymId or fn in c.lifter.errorInstances: return
  let typ = getType(c.typeCache, n.childCursor)
  var hooks: seq[SymId] = @[]
  var copiesOwned = false
  var visited = initHashSet[SymId]()
  collectCopyHooks(c, op, typ, hooks, copiesOwned, visited)
  var isError = copiesOwned
  for h in hooks:
    if not isError and isErrorHook(c, h): isError = true
  if isError: markErrorInstance(c)

proc trVarHook(c: var Context; n: var Cursor) =
  takeInto c.dest, n:
    tr c, n, WantVarT
    if n.hasMore:
      tr c, n, WantT

proc isRefTypeFollow(t: Cursor): bool =
  ## Walk type aliases and report whether `t` resolves to a ref type.
  var t = t
  var counter = 20
  while counter > 0:
    dec counter
    if cursorIsNil(t): return false
    if t.typeKind == RefT: return true
    if t.kind != Symbol: return false
    let res = tryLoadSym(t.symId)
    if res.status != LacksNothing: return false
    if res.decl.stmtKind != TypeS: return false
    let decl = asTypeDecl(res.decl)
    t = decl.body
  result = false

type
  ExceptArm = object
    isCatchAll: bool
    isRef: bool
    declType: Cursor   # type cursor (only if not catchall)
    bindSym: SymId     # NoSymId if no `as e`
    bodyStart: Cursor  # cursor at first body stmt of the arm

proc parseExceptArm(armCur: Cursor): ExceptArm =
  ## armCur points just inside `(except ...`, at the type/decl/dot.
  var n = armCur
  if n.isDotToken:
    var bodyN = n
    inc bodyN
    return ExceptArm(isCatchAll: true, bodyStart: bodyN)
  if n.stmtKind == LetS:
    var inner = n
    inc inner  # past `(let`
    var bindSym = NoSymId
    if inner.isSymbolDef:
      bindSym = inner.symId
    skip inner  # name
    skip inner  # export marker
    skip inner  # pragmas
    let typ = inner
    var bodyN = n
    skip bodyN  # past the let decl
    return ExceptArm(isCatchAll: false, isRef: isRefTypeFollow(typ),
                     declType: typ, bindSym: bindSym, bodyStart: bodyN)
  let typ = n
  var bodyN = n
  skip bodyN
  return ExceptArm(isCatchAll: false, isRef: isRefTypeFollow(typ),
                   declType: typ, bindSym: NoSymId, bodyStart: bodyN)

proc emitRefExceptionType(dest: var TokenBuf; info: NifLineInfo) =
  ## Emits `(ref Exception)` into `dest`.
  dest.copyIntoKind RefT, info:
    dest.addSymUse pool.symId(ExceptionName), info

proc trArmBody(c: var Context; body: Cursor) =
  var bodyCur = body
  if bodyCur.isTagLit and bodyCur.stmtKind == StmtsS:
    bodyCur.into:
      while bodyCur.hasMore:
        tr c, bodyCur, WantT
  else:
    while bodyCur.hasMore:
      tr c, bodyCur, WantT

proc armRaise(arm: ExceptArm; frame: TryFrame): seq[RaisedType] =
  ## What a bare `raise` in `arm` re-raises.
  if arm.isCatchAll: frame.toCatchAll
  else: @[RaisedType(family: raisesFamily(arm.declType), typ: arm.declType)]

proc errIsNil(c: var Context; kind: ExprKind; errSym: SymId; info: NifLineInfo) =
  ## `(eq err nil)` or `(neq err nil)`.
  c.dest.copyIntoKind kind, info:
    emitRefExceptionType(c.dest, info)
    c.dest.addSymUse errSym, info
    c.dest.copyIntoKind NilX, info:
      discard

proc emitDispatcher(c: var Context; arms: seq[ExceptArm]; frame: TryFrame;
                    info: NifLineInfo) =
  ## The `except` arms of a `try` that a `ref` raise can reach, as the one
  ## catch-all arm the eraiser lowers:
  ##
  ##   (except (let :`code ErrorCode)      # every raise lands here
  ##     (let `err = exc) (asgn exc nil)
  ##     (if (elif (and (neq err nil) (instanceof err T1)) <arm 1>) …
  ##         (elif (eq err nil) <the ErrorCode arm>)
  ##         (else <the catch-all, or the re-raise>)))
  ##
  ## A `ref` raise signals `Failure` and leaves the exception in `exc`; an
  ## `ErrorCode` raise leaves `exc` nil. That is all it takes to tell them apart,
  ## so a plain code never reaches an `of` test (#2679).
  ##
  ## In a `try` expression sem tags an arm that yields the value `(expr …)`;
  ## such an arm, and the dispatcher around it, stay `(expr …)` so that xelim
  ## assigns their value to the `try`'s temporary.
  func bodyTag(arm: ExceptArm): TagId =
    TagId(if arm.bodyStart.exprKind == ExprX: ExprTagId else: StmtsTagId)
  inc c.tmpCounter
  let errSym = pool.symId("`err." & $c.tmpCounter)
  let codeSym = pool.symId("`code." & $c.tmpCounter)
  let excSym = pool.symId(ExcThreadVarName)
  let errorCode = cursorAt(c.errorCodeType, 0)

  c.dest.addParLe ExceptU, info
  c.typeCache.registerLocal(codeSym, LetY, errorCode)
  c.dest.copyIntoKind LetS, info:
    c.dest.addSymDef codeSym, info
    c.dest.addDotToken()
    c.dest.addDotToken()
    c.dest.addSubtree errorCode
    c.dest.addDotToken()
  var outerTag = TagId(StmtsTagId)
  for arm in arms:
    if arm.bodyTag == TagId(ExprTagId): outerTag = arm.bodyTag
  c.dest.addParLe outerTag, info

  # `let err = exc` followed by `exc = nil` — equivalent to a move but
  # expressed without `(emove ...)` so the duplifier does not have to reason
  # about moving from a thread-local global.
  c.dest.copyIntoKind LetS, info:
    c.dest.addSymDef errSym, info
    c.dest.addDotToken()
    c.dest.addDotToken()
    emitRefExceptionType(c.dest, info)
    c.dest.addSymUse excSym, info
  c.dest.copyIntoKind AsgnS, info:
    c.dest.addSymUse excSym, info
    c.dest.copyIntoKind NilX, info:
      discard

  # Push handler stack so that bare `raise` inside arm bodies restores `exc = err`.
  c.handlerStack.add (errSym: errSym, eSym: NoSymId)

  var catchAll = -1
  var lastArm = -1
  for i in 0 ..< arms.len:
    if arms[i].isCatchAll:
      if catchAll < 0: catchAll = i
    elif raisesFamily(arms[i].declType) in {RefRaises, CodeRaises}:
      lastArm = i
  # What no typed arm takes: the catch-all, or on to the next handler. Without
  # one to reach — no enclosing `try` and a routine that does not raise — the
  # checks at the raise sites have proven this path dead, so the last typed
  # arm takes it: a `try` expression has a value on every path. Being inside
  # another `try`'s arm is no receiver: a raise there leaves that `try` (#3044
  # item 9).
  let reraise = catchAll < 0 and
    (c.r.tries.len > 0 or not cursorIsNil(c.r.raisesType))
  let hasElse = catchAll >= 0 or reraise
  var branches = 0
  for i in 0 ..< arms.len:
    let arm = arms[i]
    let fam = if arm.isCatchAll: NotRaisable else: raisesFamily(arm.declType)
    if fam notin {RefRaises, CodeRaises}: continue
    let takesRest = i == lastArm and not hasElse
    if branches == 0 and not takesRest: c.dest.addParLe IfS, info
    if takesRest:
      if branches > 0: c.dest.addParLe ElseU, info
    else:
      inc branches
      c.dest.addParLe ElifU, info
      if fam == RefRaises:
        c.dest.copyIntoKind AndX, info:
          errIsNil(c, NeqX, errSym, info)
          c.dest.copyIntoKind InstanceofX, info:
            c.dest.addSymUse errSym, info
            c.dest.addSubtree arm.declType
      else:
        errIsNil(c, EqX, errSym, info)
    c.dest.addParLe arm.bodyTag, info
    if arm.bindSym != NoSymId:
      if fam == RefRaises:
        # `cursor e = (hconv T err)` — non-owning view of `err` typed as the
        # user's declared T. The dynamic type was just proven by the
        # surrounding `(instanceof err T)` check, so the narrowing is sound.
        # `cursor` keeps `err` as the sole owner of the in-flight exception
        # so that a bare `raise` inside the body can faithfully restore
        # `exc = err` without the duplifier turning the read into a move.
        c.typeCache.registerLocal(arm.bindSym, CursorY, arm.declType)
        c.dest.copyIntoKind CursorS, info:
          c.dest.addSymDef arm.bindSym, info
          c.dest.addDotToken()
          c.dest.addDotToken()
          c.dest.addSubtree arm.declType
          c.dest.copyIntoKind HconvX, info:
            c.dest.addSubtree arm.declType
            c.dest.addSymUse errSym, info
      else:
        c.typeCache.registerLocal(arm.bindSym, LetY, arm.declType)
        c.dest.copyIntoKind LetS, info:
          c.dest.addSymDef arm.bindSym, info
          c.dest.addDotToken()
          c.dest.addDotToken()
          c.dest.addSubtree arm.declType
          c.dest.addSymUse codeSym, info
    c.r.armRaises.add armRaise(arm, frame)
    trArmBody c, arm.bodyStart
    discard c.r.armRaises.pop()
    c.dest.addParRi() # stmts
    if branches > 0: c.dest.addParRi() # elif or else

  if hasElse:
    if branches > 0:
      c.dest.addParLe ElseU, info
    let elseTag = if catchAll >= 0: arms[catchAll].bodyTag else: TagId(StmtsTagId)
    c.dest.addParLe elseTag, info
    if catchAll >= 0:
      c.r.armRaises.add armRaise(arms[catchAll], frame)
      trArmBody c, arms[catchAll].bodyStart
      discard c.r.armRaises.pop()
    else:
      c.dest.copyIntoKind AsgnS, info:
        c.dest.addSymUse excSym, info
        c.dest.addSymUse errSym, info
      # Bare re-raise: the eraiser re-raises `code`, the code that got here.
      c.dest.copyIntoKind RaiseS, info:
        c.dest.addDotToken()
    c.dest.addParRi() # stmts
    if branches > 0:
      c.dest.addParRi() # else
  if branches > 0:
    c.dest.addParRi() # if

  discard c.handlerStack.pop()
  c.dest.addParRi() # arm body stmts
  c.dest.addParRi() # except

proc trTry(c: var Context; n: var Cursor) =
  ## The body is translated first: the raises that reach this `try` decide its
  ## lowering. Only `ErrorCode` arms, and only `ErrorCode` raises reaching
  ## them, keep their shape; the eraiser jumps to the first arm. Otherwise the
  ## arms become one dispatcher (see `emitDispatcher`).
  let info = n.info
  var frame = TryFrame()
  var arms: seq[ExceptArm] = @[]
  var probe = n
  probe = sub(probe) # past `(try`
  skip probe         # the body
  while probe.substructureKind == ExceptU:
    var a = probe
    a = sub(a)
    let arm = parseExceptArm(a)
    if arm.isCatchAll:
      frame.catchAll = true
    else:
      case raisesFamily(arm.declType)
      of RefRaises: frame.refArms.add arm.declType
      of CodeRaises: frame.catchesCode = true
      of NotRaisable, RefLacksRtti, UnknownRaises: discard # sem reported it
    arms.add arm
    skip probe

  c.dest.addParLe(n.cursorTagId, info)
  n.into:
    # A `try` without `except` (what `defer` lowers to) catches nothing.
    if arms.len > 0:
      c.r.tries.add frame
      tr c, n, WantT # the body
      frame = c.r.tries.pop()
    else:
      tr c, n, WantT
    if frame.refArms.len > 0 or frame.reachesRef:
      emitDispatcher c, arms, frame, info
      while n.substructureKind == ExceptU: skip n
    else:
      var i = 0
      while n.substructureKind == ExceptU:
        takeInto c.dest, n:
          tr c, n, WantT # the `E as e` binding, the type, or `.`
          c.r.armRaises.add armRaise(arms[i], frame)
          while n.hasMore:
            tr c, n, WantT
          discard c.r.armRaises.pop()
        inc i
    if n.substructureKind == FinU:
      tr c, n, WantT
    c.dest.addParRi(n.endInfo) # close try

proc trRaise(c: var Context; n: var Cursor) =
  ## Lowers `(raise <ref-expr>)` to `(stmts (asgn exc <expr>) (raise Failure))`
  ## and rewrites bare `(raise .)` inside a synthesized handler to first
  ## restore `exc = err` and reraise with the original error code so the
  ## outer try sees the same `errorTracker` value. Other forms pass through
  ## unchanged.
  let info = n.info
  var lookahead = n
  inc lookahead  # past `(raise` tag

  if lookahead.isDotToken:
    if c.r.armRaises.len > 0:
      let reraised = c.r.armRaises[^1]
      for x in reraised:
        checkRaise c, x, info, true
    if c.handlerStack.len > 0:
      let h = c.handlerStack[^1]
      let excSym = pool.symId(ExcThreadVarName)
      c.dest.copyIntoKind StmtsS, info:
        c.dest.copyIntoKind AsgnS, info:
          c.dest.addSymUse excSym, info
          c.dest.addSymUse h.errSym, info
        c.dest.copyIntoKind RaiseS, info:
          c.dest.addDotToken()
      # consume the original `(raise .)`
      n.into:
        inc n  # past `.`
      return
    # No active handler — pass through unchanged.
    takeInto c.dest, n:  # `(raise`
      takeTree c, n  # `.`
    return

  let opType = getType(c.typeCache, lookahead, {SkipAliases})
  checkRaise c, RaisedType(family: raisesFamily(opType), typ: opType), info, false
  if opType.typeKind == RefT:
    let excSym = pool.symId(ExcThreadVarName)
    let failureSym = pool.symId(FailureName)
    c.dest.copyIntoKind StmtsS, info:
      c.dest.addParLe AsgnS, info
      c.dest.addSymUse excSym, info
      # Cast the operand from its (possibly subtype) `ref T` to `ref Exception`
      # so the C codegen does not warn about incompatible pointer types when
      # writing it into the threadvar.
      c.dest.addParLe CastX, info
      emitRefExceptionType(c.dest, info)
      n.into:  # the original `(raise ...)`
        tr c, n, WantT  # transform and consume operand
      c.dest.addParRi()  # close cast
      c.dest.addParRi()  # close asgn
      c.dest.copyIntoKind RaiseS, info:
        c.dest.addSymUse failureSym, info
    return

  # Legacy enum/value-typed raise — pass through unchanged.
  takeInto c.dest, n:  # `(raise`
    while n.hasMore:
      tr c, n, WantT

proc loopContainerIsReadonly(c: var Context; n: Cursor): bool =
  ## True when a loop variable that views the container `n` must not write to
  ## it: `n` is rooted in a `let` (any type but `var`/`out`), in a `lent`
  ## binding (only `allowLet` answers that one), or in a binding that is a
  ## read-only view itself, such as the variable of an enclosing loop over a
  ## `let`. Both readings of `borrowsFromReadonly` are asked because neither
  ## covers both kinds of `let`, and the helper cannot simply count a `lent`
  ## binding as read-only: `trLocation` asks it too when a `lent` result
  ## forwards a borrow (`yield k` in `sets.items`).
  let root = skipToRoot(c, n)
  result = borrowsFromReadonly(c, n) or borrowsFromReadonly(c, n, allowLet=true) or
    (root.isSymbol and c.r.dangerousLocations.hasKey(root.symId))

proc trForHelper(c: var Context; n: var Cursor; dangerous: seq[SymId]) =
  takeInto c.dest, n:
    if dangerous.len > 0:
      if loopContainerIsReadonly(c, n):
        for s in dangerous:
          c.r.dangerousLocations[s] = n.info
    tr c, n, WantT # iterator call
    c.inLoopVars = true
    trSons c, n, WantT # decls
    c.inLoopVars = false
    trSons c, n, WantT # loop body

proc collectDangerousLoopVars(nn: var Cursor; dangerous: var seq[SymId]) =
  ## `nn` sits at an `(unpackflat …)`/`(unpacktup …)` node whose children are
  ## local decls — or, for `for i, (a, b) in …`, nested unpack nodes.
  nn.into:
    while nn.hasMore:
      if substructureKind(nn) in {UnpackflatU, UnpacktupU}:
        collectDangerousLoopVars nn, dangerous
      else:
        nn.into: # LetS etc.
          let s = nn.symId
          for i in 0..<LocalTypePos:
            skip nn
          if nn.typeKind in {OutT, MutT, LentT}:
            dangerous.add(s)
          skip nn, SkipType # type
          skip nn, SkipValue # value

proc trFor(c: var Context; n: var Cursor) =
  #[
  (for
    (call items.0.tem6twvye1
     (cmd toOpenArray.0.tem6twvye1
      (dot c.0 paths.0.tem6twvye1 +0)))
    (unpackflat
     (let :p.0 . .
      (mut string.0.sysvq0asl) .)) ]#
  var nn = n.childCursor
  skip nn # iterator
  case substructureKind(nn)
  of UnpackflatU, UnpacktupU:
    var dangerous: seq[SymId] = @[]
    collectDangerousLoopVars nn, dangerous
    # now work with `n`, not `nn`
    trForHelper c, n, dangerous
  else:
    bug "illformed for loop"

proc addHookDecls(dest: var TokenBuf; hooks: HooksPerType) =
  for op in low(AttachedOp)..high(AttachedOp):
    let s = hooks.a[op]
    if s != SymId(0):
      dest.addParLe hookToTag(op), NoLineInfo
      dest.addSymUse s, NoLineInfo
      dest.addParRi()

proc addMethodsDecl(dest: var TokenBuf; methods: seq[(string, SymId)]) =
  if methods.len > 0:
    dest.addParLe MethodsP, NoLineInfo
    for (key, sym) in methods:
      dest.addParLe KvU, NoLineInfo
      dest.addStrLit key, NoLineInfo
      dest.addSymUse sym, NoLineInfo
      dest.addParRi()
    dest.addParRi()

proc trType(c: var Context; n: var Cursor) =
  ## Processes type declarations, adding hook pragmas for nominal types.
  ## For types with custom hooks (from sem), use those.
  ## For non-generic nominal types (objects/distincts), generate hooks via lifter.
  let info = n.info
  c.dest.addParLe(n.cursorTagId, n.info)
  n.into: # (type
    var s = SymId(0)
    if n.isSymbolDef:
      s = n.symId
    c.dest.takeTree n # the symbol definition
    c.dest.takeTree n # exported
    let isGeneric = n.substructureKind == TypevarsU
    c.dest.takeTree n # typevars

    # Check if this is a non-generic nominal type that needs hooks generated
    var needsForgedHooks = false
    if not isGeneric and s != SymId(0):
      # Check if it's a nominal type (object, distinct)
      var checkBody = n
      skip checkBody # skip pragmas
      let bk = checkBody.typeKind
      needsForgedHooks = bk in {ObjectT, DistinctT, RefT}

    # Check if type has methods (for vtables)
    # Use the new c.classes table for method information
    var hasMethods = false
    var methodsToAdd: seq[(string, SymId)] = @[]
    if s != SymId(0) and s in c.classes:
      hasMethods = true
      # Convert MethodIndexEntry to (string, SymId) format for addMethodsDecl
      for entry in c.classes.getOrQuit(s).methods:
        let sig = pool.strings[entry.signature]
        methodsToAdd.add (sig, entry.fn)

    # pragmas:
    if s != SymId(0) and (c.hooks[].hasKey(s) or hasMethods):
      # Type has custom hooks or methods from semantic analysis
      if n.isDotToken:
        c.dest.addParLe PragmasU, info
        inc n
      else:
        c.dest.addParLe(n.cursorTagId, n.info) # existing pragma tag
        n.into:
          while n.hasMore:
            c.dest.takeTree n # existing individual pragmas
      if c.hooks[].hasKey(s):
        addHookDecls c.dest, c.hooks[].getOrQuit(s)
      # RTTI classes: the object-level `=destroy` hook is virtual (generated as a
      # method, see lifter.genMissingHooks). It must live in the exported
      # `(methods)` vtable and be discoverable as a `(destroy)` hook pragma —
      # otherwise a foreign consumer that materializes a destroy of this class
      # forges its own module-suffixed hook, which is not in the class's vtable
      # ("method `=destroy_...` not found in class"). Publishing the owner's
      # symbol lets the consumer reuse it (via loadHook/tryLoadHook) so the
      # dispatched method is in the vtable.
      #
      # `=trace` joins it only under `--mm:orc`, where the cycle collector
      # traces a cell through its static type's `=trace` and so needs the
      # dynamic type's one in the vtable. Otherwise nothing calls it.
      if hasMethods and not isGeneric and hasRtti(s):
        var buf = createTokenBuf(1)
        buf.addSymUse s, info
        let typeCursor = cursorAt(buf, 0)
        c.typeSymBufs.add buf
        let existing = if c.hooks[].hasKey(s): c.hooks[].getOrQuit(s)
                       else: default(HooksPerType)
        for op in [attachedDestroy, attachedTrace]:
          if op == attachedTrace and not c.lifter.cycles: continue
          let hookProc = getHook(c.lifter[], op, typeCursor, info)
          if hookProc != SymId(0):
            if existing.a[op] == SymId(0):
              # not already emitted from c.hooks above
              c.dest.addParLe hookToTag(op), NoLineInfo
              c.dest.addSymUse hookProc, NoLineInfo
              c.dest.addParRi()
            let key = if op == attachedDestroy: destroyMethodKey() else: traceMethodKey()
            var dup = false
            for (k, _) in methodsToAdd:
              if k == key: dup = true; break
            if not dup:
              methodsToAdd.add (key, hookProc)
      if hasMethods:
        addMethodsDecl c.dest, methodsToAdd
      c.dest.addParRi()
    elif needsForgedHooks:
      # Non-generic nominal type - generate hooks via lifter
      if n.isDotToken:
        c.dest.addParLe PragmasU, info
        inc n
      else:
        c.dest.addParLe(n.cursorTagId, n.info) # existing pragma tag
        n.into:
          while n.hasMore:
            c.dest.takeTree n # existing individual pragmas
      # Generate hooks via lifter - create Symbol buffer that stays alive:
      var buf = createTokenBuf(1)
      buf.addSymUse s, info
      let typeCursor = cursorAt(buf, 0)
      c.typeSymBufs.add buf
      # Collect methods for RTTI types (destroy/trace need to be methods)
      let isRtti = hasRtti(s)
      var rttiMethods = default seq[(string, SymId)]
      for op in low(AttachedOp)..high(AttachedOp):
        let hookProc = getHook(c.lifter[], op, typeCursor, info)
        if hookProc != SymId(0):
          c.dest.addParLe hookToTag(op), NoLineInfo
          c.dest.addSymUse hookProc, NoLineInfo
          c.dest.addParRi()
          # For RTTI types, destroy/trace are methods - add them with known signature
          if isRtti and op in {attachedDestroy, attachedTrace}:
            let key = case op
              of attachedDestroy: destroyMethodKey()
              of attachedTrace: traceMethodKey()
              else: ""
            rttiMethods.add((key, hookProc))
      # Emit methods pragma for RTTI types
      if rttiMethods.len > 0:
        addMethodsDecl c.dest, rttiMethods
      c.dest.addParRi() # close pragmas
    else:
      c.dest.takeTree n # pragmas
    c.dest.takeTree n # body
    c.dest.addParRi(n.endInfo)

proc isChainedStringConcatCall(n: Cursor): bool =
  ## A `string.&` with a `string.&` for an operand: at least three leaves. A
  ## single `a & b` is left to `&` itself.
  result = false
  if isStringConcatCall(n):
    var c = n
    inc c                       # past the call tag
    skip c                      # the callee
    if isStringConcatCall(c):
      result = true
    else:
      skip c                    # the first operand
      result = isStringConcatCall(c)

proc collectConcatLeaves(n: var Cursor; leaves: var seq[Cursor]) =
  ## The operands of a nested `string.&` chain that are not `&` themselves,
  ## left to right.
  n.into:
    skip n                      # the callee
    for _ in 0..1:
      if isStringConcatCall(n):
        collectConcatLeaves(n, leaves)
      else:
        leaves.add n
        skip n

proc literalLen(leaf: var TokenBuf): int =
  ## The length of a string-literal leaf, or -1 for anything else.
  var n = beginRead(leaf)
  result = if n.kind == StrLit: pool.strings[n.strId].len else: -1
  endRead(n)

proc emitLenSum(dest: var TokenBuf; intType: Cursor; lenSym: SymId;
                leaves: var seq[TokenBuf]; info: NifLineInfo) =
  ## `len(a) + … + len(z)`, left-associated. The string literals among the
  ## leaves add up to one constant at the end: `len("…")` on a literal would
  ## otherwise stay a call, because the inliner refuses to splice a call
  ## whose argument became a string constructor.
  var lits = 0
  var dyn: seq[int] = @[]
  for i in 0 ..< leaves.len:
    let k = literalLen(leaves[i])
    if k >= 0: inc lits, k
    else: dyn.add i
  let terms = dyn.len + (if lits > 0 or dyn.len == 0: 1 else: 0)
  for _ in 1 ..< terms:
    dest.addParLe AddX, info
    dest.addSubtree intType
  for j, i in dyn:
    dest.copyIntoKind CallX, info:
      dest.addSymUse lenSym, info
      dest.add leaves[i]
    if j > 0: dest.addParRi()
  if terms > dyn.len:
    dest.addIntLit lits, info
    if dyn.len > 0: dest.addParRi()

proc trStringConcatChain(c: var Context; n: var Cursor) =
  ## `a & b & c & d`, a chain of `string.&`, becomes one allocation:
  ##
  ##   (expr
  ##     (var :t0 . . string a)          # only a leaf that is not a plain
  ##     …                               # location: it is read twice below
  ##     (var :s . . string (call newStringOfCap (add len(a) … len(d))))
  ##     (call add (haddr s) a) … (call add (haddr s) d)
  ##     s)
  ##
  ## Done here rather than in the backend because this is Nimony IR with
  ## `derefs`' spelling already known — the `(haddr s)` a `var string`
  ## parameter wants — and so the lowering meets ordinary statements instead
  ## of a nested call it would have to keep nested for someone else to fold.
  let info = n.info
  var leaves: seq[Cursor] = @[]
  collectConcatLeaves(n, leaves)
  let stringType = c.typeCache.builtins.stringType
  # Forged symbol names — indices match declaration order across the system
  # module's includes (setops/seqimpl/stringimpl/openarrays). If an overload
  # with the same identifier is inserted earlier in system, these numbers must
  # shift. (`len(string)` is `len.4`, not `.5`: object fields no longer share
  # the global per-name counter.)
  let newStrSym = pool.symId("newStringOfCap.0." & SystemModuleSuffix)
  let lenSym    = pool.symId("len.4."           & SystemModuleSuffix)
  let addSym    = pool.symId("add.2."           & SystemModuleSuffix)
  c.dest.addParLe ExprX, info
  var uses: seq[TokenBuf] = @[]
  for leaf in leaves:
    var l = leaf
    var translated = createTokenBuf(16)
    swap c.dest, translated
    tr c, l, WantT
    swap c.dest, translated
    var use = createTokenBuf(4)
    if needsTemp(beginRead(translated)):
      inc c.tmpCounter
      let tmp = pool.symId("`dc." & $c.tmpCounter)
      c.dest.copyIntoKind VarS, info:
        c.dest.addSymDef tmp, info
        c.dest.addDotToken() # not exported
        c.dest.addDotToken() # no pragmas
        c.dest.addSubtree stringType
        c.dest.add translated
      use.addSymUse tmp, info
    else:
      use = ensureMove translated
    uses.add ensureMove use
  inc c.tmpCounter
  let s = pool.symId("`dc." & $c.tmpCounter)
  c.dest.copyIntoKind VarS, info:
    c.dest.addSymDef s, info
    c.dest.addDotToken() # not exported
    c.dest.addDotToken() # no pragmas
    c.dest.addSubtree stringType
    c.dest.copyIntoKind CallX, info:
      c.dest.addSymUse newStrSym, info
      emitLenSum(c.dest, c.typeCache.builtins.intType, lenSym, uses, info)
  for u in uses:
    c.dest.copyIntoKind CallS, info:
      c.dest.addSymUse addSym, info
      c.dest.copyIntoKind HaddrX, info:
        c.dest.addSymUse s, info
      c.dest.add u
  c.dest.addSymUse s, info
  c.dest.addParRi()

proc tr(c: var Context; n: var Cursor; e: Expects; expected: Cursor = default(Cursor)) =
  case n.kind
  of Symbol:
    c.typeCache.markUsed(n.symId)
    # Closures are now implemented
    let localInfo = c.typeCache.getLocalInfo(n.symId)
    if localInfo.crossedProc > 0 and localInfo.kind in {VarY, LetY, ParamY, ResultY} and
        IsClosure notin c.r.props:
      # The symbol stays in the `(err …)`: the lowering still asks for its
      # type (`b.f(a)` in a `yield` needs the call's type for a temporary).
      buildLocalErr c.dest, n.info, "cannot access local variable `" & asNimCode(n) & "` from another routine; mark the proc with `.closure`", n
      skip n
      return

    if IsNoSideEffect in c.r.props:
      if c.typeCache.fetchSymKind(n.symId) in {GvarY, TvarY}:
        buildLocalErr c.dest, n.info, "use of global/thread-local variable '" & asNimCode(n) & "' in .noSideEffect context"
        skip n
        return
    trLocation c, n, e
  of IntLit, UIntLit, FloatLit, CharLit, StrLit:
    if e.wantMutable:
      # Consider `fvar(returnsVar(someLet))`: We must not allow this.
      cannotPassToVar c.dest, n.info, n
      inc n
    else:
      takeTree c, n
  of TagLit:
    if e.wantMutable and n.exprKind in ValueExprs:
      # `bump(1 + 2)`: an arithmetic, logical or constructor expression is a
      # value, not a location; a `var`/`out` parameter would write into a
      # temporary and the write would be lost (nimony#2906).
      cannotPassToVar c.dest, n.info, n
      skip n
      return
    case n.exprKind
    of CallKinds:
      if not e.wantMutable and isChainedStringConcatCall(n):
        trStringConcatChain c, n
      else:
        var disallowDangerous = true
        trCall c, n, e, disallowDangerous
    of PragmaxX:
      trPragmaBlock c, n
    of CanFormCyclesX:
      # `canFormCycles(T)`: answered here, where the lifter can say it
      let info = n.info
      var t = n
      inc t
      let traced = needsTraceOf(c.lifter[], t)
      skip n
      c.dest.addParLe(if traced: TrueX else: FalseX, info)
      c.dest.addParRi()
    of DotX, DdotX, AtX, ArratX, TupatX, PatX:
      trLocation c, n, e
    of OconstrX, NewobjX:
      if e.wantMutable:
        cannotPassToVar c.dest, n.info, n
        skip n
      else:
        trObjConstr c, n, e
    of TupconstrX:
      if e.wantMutable:
        cannotPassToVar c.dest, n.info, n
        skip n
      else:
        trTupleConstr c, n, e
    of ExprX:
      trStmtListExpr c, n, e, expected
    of NilX:
      trNil c, n, expected
    of DconvX:
      takeInto c.dest, n:
        let target = n
        takeTree c.dest, n # takes the type as it is
        tr c, n, e, target
    of BaseobjX:
      if e.wantMutable:
        # Passing a derived location to a `var Base` parameter: take the
        # address of the base subobject (`(haddr (baseobj ...))`), otherwise
        # the base portion is passed by value and codegen dereferences a
        # non-pointer. Mirror `trLocation`'s mutable handling, including the
        # readonly check so a `let`-rooted up-conversion is rejected.
        if borrowsFromReadonly(c, n):
          cannotPassToVar c.dest, n.info, n
          skip n
        else:
          c.dest.addParLe(HaddrX, n.info)
          trSons c, n, WantT
          c.dest.addParRi()
      else:
        trSons c, n, WantT
    of ParX:
      trSons c, n, e, expected
    of EmoveX:
      trSons c, n, WantT, expected
    of CopyX, WasmovedX, SinkhX, TraceX:
      if n.exprKind == CopyX: noteCopy(c, attachedCopy, n)
      trVarHook c, n
    of DupX, DestroyX:
      if n.exprKind == DupX: noteCopy(c, attachedDup, n)
      trSons c, n, WantT
    of HconvX, ConvX, CastX:
      if e.wantMutable:
        cannotPassToVar c.dest, n.info, n
        skip n
      else:
        # `(conv T X)`: the target type is what a bare `nil` operand is.
        takeInto c.dest, n:
          let target = n
          takeTree c.dest, n # the type slot is a type, never an expression
          while n.hasMore:
            tr c, n, WantT, target
    of DerefX:
      if e.wantMutable:
        # allows ptr indirection: e.g. `inc x.id[]` for `id: ptr int`
        c.dest.addParLe(HaddrX, n.info)
        trSons c, n, WantT
        c.dest.addParRi()
      else:
        trSons c, n, WantT

    of KvX:
      if e.wantMutable:
        cannotPassToVar c.dest, n.info, n
        skip n
      else:
        trSons c, n, e, expected

    of EqX, NeqX, LeX, LtX:
      # `(eq T X X)` and friends carry the operand type up front: that is what
      # tells the `nil` in `p == nil` which pointer it is.
      takeInto c.dest, n:
        let opType = n
        takeTree c.dest, n
        while n.hasMore:
          tr c, n, WantT, opType

    of AconstrX:
      # `(aconstr (array E N) X*)`
      takeInto c.dest, n:
        var elemType = n
        if elemType.typeKind == ArrayT:
          elemType = elemType.childCursor
        else:
          elemType = default(Cursor)
        takeTree c.dest, n
        while n.hasMore:
          tr c, n, WantT, elemType

    else:
      if e.wantMutable and n.stmtKind in {IfS, CaseS, TryS, BlockS}:
        # An `if`/`case`/`try`/`block` expression yields a value, not a
        # location: passing it to a `var`/`out` parameter would mutate a
        # temporary.
        cannotPassToVar c.dest, n.info, n
        skip n
        return
      case n.stmtKind
      of RetS:
        trReturn(c, n)
      of YldS:
        trYield(c, n)
      of AsgnS:
        trAsgn c, n
      of IncS, DecS:
        trIncDec c, n
      of LocalDecls:
        trLocal c, n
      of ForS:
        checkFor c, n
        trFor c, n
      of TryS:
        trTry c, n
      of RaiseS:
        trRaise c, n
      of ProcS, FuncS, MethodS, ConverterS, IteratorS:
        trProcDecl c, n
      of MacroS:
        # Macros are compile-time only — the body lives in the separate
        # plugin binary (see compileMacroPlugin), not in the user's compile
        # output. Skip body analysis so we don't trip on raw (untyped)
        # parameters or unsem'd identifiers.
        takeTree c.dest, n
      of ScopeS:
        c.typeCache.openScope()
        trSons c, n, WantT
        c.typeCache.closeScope()
      of DiscardS:
        # A discarded `var T`/`lent T` call result is a reference that is
        # dropped, not a value that is read: dereferencing it would make later
        # phases copy the referenced location.
        takeInto c.dest, n:
          while n.hasMore:
            tr c, n, (if n.exprKind in CallKinds: WantTButSkipDeref else: WantT)
      of TypeS:
        trType c, n
      of PragmasS:
        if isObligation(n):
          trObligation c, n
        elif isDeclarative(n):
          takeTree c.dest, n
        else:
          trSons c, n, WantT
      else:
        if isDeclarative(n):
          takeTree c.dest, n
        else:
          trSons c, n, WantT
  else:
    # atoms (UnknownToken/EofToken/DotToken/Ident/SymbolDef) plus, in the
    # classic model, a real ParRi scope-close: copy the token verbatim.
    takeTree c, n

proc addErrorPragma(dest: var TokenBuf; n: var Cursor) =
  ## Copies the routine at `n`, with `(error)` added to its pragmas.
  takeInto dest, n:
    for i in 0..<BodyPos:
      if i == ProcPragmasPos:
        let info = n.info
        if n.isDotToken:
          dest.addParLe PragmasU, info
          inc n
        else:
          dest.addParLe(n.cursorTagId, info)
          n.into:
            while n.hasMore: dest.takeTree n
        dest.addParLe(cast[TagId](uint32(ord(ErrorP))), info)
        dest.addParRi()
        dest.addParRi()
      else:
        dest.takeTree n
    while n.hasMore: dest.takeTree n

proc addErrorPragmas(c: var Context) =
  ## Writes `(error)` into the pragmas of the generic instances found
  ## `.error`: every module that calls one, through any type that names it in
  ## a hook slot, reports the copy. The lifter marked its own hooks already.
  if c.lifter.errorInstances.len == 0: return
  var dest = createTokenBuf(c.dest.len + 8)
  var n = beginRead(c.dest)
  takeInto dest, n:
    while n.hasMore:
      if n.symKind.isRoutine and n.childCursor.isSymbolDef and
          n.childCursor.symId in c.lifter.errorInstances and
          not hasPragma(asRoutine(n).pragmas, ErrorP):
        addErrorPragma(dest, n)
      else:
        dest.takeTree n
  c.dest = ensureMove(dest)

proc injectDerefs*(n: Cursor; hooks: ref Table[SymId, HooksPerType];
                   classes: sink Classes;
                   lookedUp: sink HashSet[SymId];
                   thisModuleSuffix: string; bits: int; cycles = false): TokenBuf =
  ## `cycles`: the runtime collects cycles (`NifConfig.cycles`).
  ## `hooks`: the frontend hooks the lifter consults. A `{.cyclic.}` group
  ## hands every member the same table; anything else hands its own.
  let inputWidth = subtreeWidth(n)
  var c = Context(typeCache: createTypeCache(bits),
    r: CurrentRoutine(returnExpects: WantT, firstParam: NoSymId),
    dest: createTokenBuf(inputWidth + inputWidth div 4), # about 1.12x the input
    hooks: hooks,
    thisModule: pool.strings.getOrIncl(thisModuleSuffix),
    classes: ensureMove(classes),
    lookedUp: ensureMove(lookedUp),
    lifter: nil) # set below
  c.errorCodeType = createTokenBuf(1)
  c.errorCodeType.addSymUse pool.symId(ErrorCodeName), NoLineInfo
  # the lifter shares the hook table: it reads it and caches forged hooks there
  c.lifter = createLiftingCtx(thisModuleSuffix, bits, c.hooks, cycles = cycles)
  c.typeCache.openScope()
  var n2 = n
  var n3 = n
  c.dest.addParLe(n2.cursorTagId, n2.info)
  n2 = sub(n2)
  while n2.hasMore:
    # clean up dots that sem might have introduced for moving inner generic instances:
    if n2.isDotToken: inc n2
    else: tr(c, n2, WantT)
  genMissingHooks c.lifter[], c.dest
  if c.r.dangerousLocations.len > 0:
    checkForDangerousLocations(c, n3)
  # Must close the `(stmts)` here **after** `checkForDangerousLocations`
  # because the latter may add error nodes.
  c.dest.addParRi()
  c.typeCache.closeScope()
  addErrorPragmas c
  result = ensureMove(c.dest)
