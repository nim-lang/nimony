#
#
#           Hexer Compiler
#        (c) Copyright 2025 Andreas Rumpf
#
#    See the file "license.txt", included in this
#    distribution, for details about the copyright.
#

##[

The duplifier runs before `to_stmts` as it makes heavy use
of `StmtListExpr`. After `to_stmts` destructor injections
and assignment rewrites are performed. This is done in `destroyer`.

Expressions
===========

There are 4 cases:

1. Owner to owner transfer (`var x = f()`): Nothing to do.
2. Owner to unowner transfer (`f g()`): Transform to `var tmp = g(); f(tmp)`.
3. Unowner to owner transfer (`f_sink(x)`): Transform to `f_sink(=dup(x))`.
   Or to `f_sink(x); =wasMoved(x)`.
4. Unowner to unowner transfer (`f(x)`): Nothing to do.

It follows that we're only interested in Call expressions here, or similar
(object constructors etc).

]##

import std / [assertions, tables, hashes, sets, syncio]
from std / strutils import find
when defined(nimony):
  {.feature: "lenientnils".}
include ".." / lib / nifprelude
include ".." / lib / compat2
import ".." / lib / [nifindexes, symparser, treemangler]
import lifter, mover, hexer_context, passes, closuretypes, defaultvalues
import ".." / finalir / finalir_model
import ".." / nimony / [nimony_model, programs, decls, typenav, renderer, reporters, builtintypes, typekeys, aliasing]
include ".." / nimony / nif_annotations

type
  ContextFlag = enum
    ReportLastUse, CanRaise

  LoopInfo = object
    start: int ## where the loop begins in `c.dest`
    droppedHook: bool ## its body called a trivial hook

  Context = object
    dest: TokenBuf
    loops: seq[LoopInfo] ## the loops being translated, see `trLoop`
    routine: Cursor ## the routine being translated, or the module
    lifter: ref LiftingCtx
    flags: set[ContextFlag]
    typeCache: TypeCache
    tmpCounter: int
    resultSym: SymId
    retType: Cursor
      ## Return type of the routine being translated, as its signature already
      ## spells it — exception lowering ran before this pass, so for a
      ## `.raises` routine this is the success tuple, not the source-level `T`.
      ## Only `genOutOfMemCheck` needs it.
    source: ptr TokenBuf
    moduleSuffix: string
    callTemps: Table[SymId, Cursor]
      ## `xelim`'s `{.inline.}` temps with their calls. Such a temp stands
      ## for its call: `hderef tmp` reaches whatever the call's arguments reach.
    mover: MoverContext
    constr: Cursor
      ## The outermost constructing expression currently being translated, or
      ## nil. `genLastRead` asks it whether a sibling operand also reads the
      ## location it is about to move.
    pendingMoves: seq[TokenBuf]
      ## `=wasMoved` calls `genLastRead` deferred. `trConstructing` schedules
      ## them after `constr`; `trStmts` is the fallback when `constr` had no
      ## value to hang them off.
    hoisted: TokenBuf
      ## Statements that must run *before* the statement currently being
      ## emitted: the temp declarations (and their setup) that `bindToTemp`
      ## used to wrap into an `(expr (stmts ...) tmp)` in expression position.
      ## `trStmts` splices this in front of each statement it just translated,
      ## so the duplifier's output is already statement-based and needs no
      ## follow-up `xelim` run to flatten it (see `doc/final_ir.md`).
    unassigned: HashSet[SymId]
      ## Locals declared without a value that nothing translated so far
      ## mentions: an assignment to one of them is its first, so it stores
      ## into nothing and needs no `=destroy` of the old value. `trStmts`
      ## forgets what each statement mentions once it is done; the arms of an
      ## `ite`/`case` each start from the state after the condition; a `loop`
      ## forgets what it mentions before its body is walked, as the back-edge
      ## brings the previous iteration's values. A path that never assigns
      ## still destroys the local at the scope's end, which is why its
      ## declaration keeps its `=wasMoved`.

    aliased: HashSet[SymId]
      ## Locals of `routine` that can be reached without naming them. Computed
      ## on demand, see `isAddrTaken`.
    aliasedValid: bool

  Expects = enum
    DontCare,
    WillBeOwned,
    WantNonOwner,
    WantOwner

# -------------- helpers ----------------------------------------

proc isLastRead(c: var Context; n: Cursor): bool =
  # This is a hack to make sure that the type cache is populated for the
  # expression we are analysing:
  discard getType(c.typeCache, n)
  var n = n
  while n.exprKind == ExprX:
    n = sub(n)  # throwaway copy; bounds the walk under vpr
    while n.hasMore and not isLastSon(n): skip n

  if n.exprKind == EmoveX: inc n

  let r = rootOf(n, CannotFollowDerefs)
  result = false
  if r != NoSymId:
    var canAnalyse = false
    let v = c.typeCache.getLocalInfo(r)
    if isParamLike(v.kind):
      # an `owned` parameter is borrowed like any other parameter, only
      # `sink owned` takes over the ownership (RFC #575)
      canAnalyse = v.typ.typeKind == SinkT
    elif v.kind in {VarY, LetY}:
      # CursorY omitted here on purpose as we cannot steal ownership from a cursor
      # as it doesn't have any.
      canAnalyse = true
    else:
      # Globals (GvarY/TvarY/GletY/TletY), cursors, params (non-sink), etc.
      # `getLocalInfo` returns `NoSym` for globals because they live outside
      # any local scope; treat them all as unanalyzable so the caller emits a
      # copy rather than a move.
      canAnalyse = false
    if canAnalyse:
      var otherUsage = NoLineInfo
      result = isLastUse(n, c.source[], otherUsage, c.mover)
      if ReportLastUse in c.flags:
        echo infoToStr(n.info), " LastUse: ", result

const
  ConstructingExprs = CallKinds + {OconstrX, NewobjX, AconstrX, TupconstrX, TupX, NewrefX}

func constructsValue*(n: Cursor; derefConstructs = true): bool =
  var n = n
  while true:
    case n.exprKind
    of CastX, ConvX, HconvX, DconvX:
      inc n
      skip n
    of DerefX, HderefX:
      if not derefConstructs:
        return false
      inc n
    of BaseobjX:
      inc n
      skip n
      skip n # skip intlit
    of ExprX:
      inc n
      while not isLastSon(n): skip n
    of ErrX, SufX, AtX, DotX, PatX, ParX, AddrX, NilX, InfX,
        NeginfX, NanX, FalseX, TrueX, AndX, OrX, XorX, NotX, NegX,
        SizeofX, CanFormCyclesX, SupportsCopyMemX, AlignofX, OffsetofX, OconstrX, AconstrX, BracketX,
        CurlyX, CurlyatX, OvfX, AddX, SubX, SuccX, PredX, MulX, DivX, ModX,
        ShrX, ShlX, BitandX, BitorX, BitxorX, BitnotX, EqX, NeqX,
        LeX, LtX, CallX, CmdX, CchoiceX, OchoiceX, PragmaxX,
        QuotedX, DdotX, HaddrX, NewrefX, NewobjX, TupX, TupconstrX,
        SetconstrX, TabconstrX, AshrX, CallstrlitX, InfixX, PrefixX,
        HcallX, CompilesX, StaticX, DeclaredX, DefinedX, AstToStrX, BindSymX, BindSymNameX,
        InstanceofX, ProccallX, HighX, LowX, TypeofX, UnpackX,
        FieldsX, FieldpairsX, EnumtostrX, IsmainmoduleX, InstantiationinfoX,
        DefaultobjX, DefaulttupX, DefaultdistinctX, DelayX, Delay0X,
        SuspendX, DoX, ArratX, TupatX, PlussetX, MinussetX, MulsetX,
        XorsetX, EqsetX, LesetX, LtsetX, InsetX, CardX, EmoveX,
        DestroyX, DupX, CopyX, WasmovedX, SinkhX, TraceX,
        InternalTypeNameX, InternalFieldPairsX, FailedX, IsX, EnvpX,
        KvX, ToClosureX, PluginCallX, NoExpr: break
  result = n.exprKind in ConstructingExprs or n.isIntLit or n.isFloatLit or
           n.isStringLit or n.isCharLit

proc lvalueRoot(n: Cursor; hdrefs: var bool): SymId =
  var n = n
  while true:
    case n.exprKind
    of DotX, TupatX, AtX, ArratX: inc n
    of HderefX:
      hdrefs = true
      inc n
    of ErrX, SufX, DerefX, PatX, ParX, AddrX, NilX, InfX, NeginfX,
        NanX, FalseX, TrueX, AndX, OrX, XorX, NotX, NegX, SizeofX, CanFormCyclesX, SupportsCopyMemX,
        AlignofX, OffsetofX, OconstrX, AconstrX, BracketX, CurlyX,
        CurlyatX, OvfX, AddX, SubX, SuccX, PredX, MulX, DivX, ModX, ShrX, ShlX,
        BitandX, BitorX, BitxorX, BitnotX, EqX, NeqX, LeX, LtX,
        CastX, ConvX, CallX, CmdX, CchoiceX, OchoiceX, PragmaxX,
        QuotedX, DdotX, HaddrX, NewrefX, NewobjX, TupX, TupconstrX,
        SetconstrX, TabconstrX, AshrX, BaseobjX, HconvX, DconvX,
        CallstrlitX, InfixX, PrefixX, HcallX, CompilesX, StaticX, DeclaredX,
        DefinedX, AstToStrX, BindSymX, BindSymNameX, InstanceofX, ProccallX, HighX, LowX,
        TypeofX, UnpackX, FieldsX, FieldpairsX, EnumtostrX,
        IsmainmoduleX, InstantiationinfoX, DefaultobjX, DefaulttupX, DefaultdistinctX,
        DelayX, Delay0X, SuspendX, ExprX, DoX, PlussetX, MinussetX,
        MulsetX, XorsetX, EqsetX, LesetX, LtsetX, InsetX, CardX,
        EmoveX, DestroyX, DupX, CopyX, WasmovedX, SinkhX, TraceX,
        InternalTypeNameX, InternalFieldPairsX, FailedX, IsX, EnvpX,
        KvX, ToClosureX, PluginCallX, NoExpr: break
  if n.kind == Symbol:
    result = n.symId
  else:
    result = NoSymId

proc containsSym(n: Cursor; d: SymId): bool =
  var n = n
  case n.kind
  of Symbol:
    result = n.symId == d
  of TagLit:
    result = false
    n.loopInto:
      if containsSym(n, d): return true
      skip n
  else:
    result = false

proc countSym(n: Cursor; d: SymId; count: var int) =
  var n = n
  case n.kind
  of Symbol:
    if n.symId == d: inc count
  of TagLit:
    n.loopInto:
      countSym(n, d, count)
      skip n
  else:
    discard

proc readTwice(n: Cursor; d: SymId): bool =
  ## Does `d` occur more than once in `n`? Then moving it out of one operand
  ## invalidates what another operand reads.
  var count = 0
  countSym(n, d, count)
  result = count > 1

proc collectAddrOperands(n: Cursor; inAddr: bool; inits: Table[SymId, Cursor];
                         dest: var HashSet[SymId]) =
  ## The variables named in the operand of an `addr`. Unlike the prover's
  ## `collectAliased` this includes the `s` of `addr s[i]` for a `seq`: the
  ## element is no part of the variable, but destroying `s` frees it. An
  ## inline temp stands for its value (`inits`).
  if n.kind == Symbol:
    if inAddr and not dest.containsOrIncl(n.symId) and n.symId in inits:
      collectAddrOperands inits.getOrQuit(n.symId), true, inits, dest
  elif n.isTagLit:
    let inAddr = inAddr or n.exprKind == AddrX
    var it = sub(n)   # peek only, never left
    while it.hasMore:
      collectAddrOperands(it, inAddr, inits, dest)
      skip it

proc isAddrTaken(c: var Context; s: SymId): bool =
  ## Is there a pointer to the local `s` or to something it owns, or does a
  ## nested routine name it?
  if not c.aliasedValid:
    c.aliasedValid = true
    var inits = initTable[SymId, Cursor]()
    let isRoutine = c.routine.symKind.isRoutine
    let body = if isRoutine: asRoutine(c.routine, SkipInclBody).body else: c.routine
    var n = body
    if isRoutine:
      collectAliased c.typeCache, n, inits, c.aliased
    else:
      collectAliasedToplevel c.typeCache, n, inits, c.aliased
    # `collectAliased` may have added a temp without what it stands for
    var operands = initHashSet[SymId]()
    collectAddrOperands body, false, inits, operands
    for s in operands: c.aliased.incl s
  result = s in c.aliased

type
  DestReach = enum ## who else can get at the destination of an assignment
    OnlyByName,    ## a local without a pointer to it or into what it owns
    ByOthers,      ## a global, any other local
    Unnamed        ## a location of the caller (`var` parameter) or on the heap

  DestroyFirst = object
    ## The proof that `x = y` may destroy `x` before it evaluates `y`: that
    ## `y` reads nothing that is a part of `x` or that `x` keeps alive.
    root: SymId
    reach: DestReach
    quietDestroy: bool ## the `=destroy` of `x` changes nothing but `x`

const
  GlobalKinds = {GvarY, TvarY, GletY, TletY}

proc isScalar(typ: Cursor): bool {.inline.} =
  result = typ.typeKind in {IntT, UIntT, FloatT, CharT, BoolT}

proc readsElsewhere(c: var Context; p: DestroyFirst; s: SymId): bool =
  ## Is it proven that reading the variable `s` reads nothing of `p.root`?
  if s == p.root: return false
  let kind = c.typeCache.fetchSymKind(s)
  case kind
  of ProcY, FuncY, ConverterY, TypeY, EfldY, ConstY:
    # A routine is judged where it is called. A constant is never destroyed.
    result = true
  of ParamY, VarY, LetY, ResultY, GvarY, TvarY, GletY, TletY:
    var t = getLocalInfo(c.typeCache, s).typ
    if cursorIsNil(t):
      # not of the scopes we are in: a global that has to be loaded
      let res = tryLoadSym(s)
      if res.status == LacksNothing: t = asLocal(res.decl).typ
    if cursorIsNil(t):
      result = false
    elif isScalar(t):
      result = true
    elif t.typeKind in {MutT, OutT, LentT}:
      # A parameter names storage of the caller, which has no name for our
      # locals. Any other such variable can stand for a part of `p.root`.
      result = kind == ParamY and p.reach == OnlyByName and
        ownsAllItReaches(c.lifter[], t.childCursor)
    elif kind == ParamY and t.typeKind != SinkT:
      # borrowed: what it holds can belong to the variable the caller passed
      result = p.reach == OnlyByName and ownsAllItReaches(c.lifter[], t)
    elif kind in GlobalKinds:
      result = p.reach != Unnamed and p.quietDestroy and
        ownsAllItReaches(c.lifter[], t)
    else:
      result = ownsAllItReaches(c.lifter[], t)
  else:
    # a `cursor` borrows; everything else is not understood
    result = false

proc readsElsewhere(c: var Context; p: DestroyFirst; n: Cursor): bool

proc operandsReadElsewhere(c: var Context; p: DestroyFirst; n: Cursor; first: int): bool =
  ## The operands of `n` from the `first` on.
  var it = sub(n)   # peek only, never left
  var i = 0
  result = true
  while it.hasMore and result:
    if i >= first: result = readsElsewhere(c, p, it)
    inc i
    skip it

proc readsElsewhere(c: var Context; p: DestroyFirst; n: Cursor): bool =
  ## Is it proven that evaluating `n` reads nothing of `p.root`?
  ## Strict: whatever is not listed is not proven.
  case n.kind
  of Symbol:
    result = readsElsewhere(c, p, n.symId)
  of IntLit, UIntLit, FloatLit, CharLit, StrLit:
    result = true
  of TagLit:
    case n.exprKind
    of NilX, TrueX, FalseX, InfX, NeginfX, NanX, SufX, SizeofX, AlignofX, OffsetofX:
      result = true
    of DotX, TupatX:
      # object, field, inheritance depth
      result = readsElsewhere(c, p, n.childCursor)
    of ArratX, AtX, ParX, HaddrX, HderefX, AndX, OrX, XorX, NotX, EmoveX:
      result = operandsReadElsewhere(c, p, n, 0)
    of KvX:
      result = operandsReadElsewhere(c, p, n, 1)
    of CastX, ConvX, HconvX, DconvX, OconstrX, AconstrX, TupconstrX, SetconstrX,
       NewobjX, AddX, SubX, MulX, DivX, ModX, ShrX, ShlX, AshrX, BitandX, BitorX,
       BitxorX, BitnotX, NegX, EqX, NeqX, LeX, LtX:
      # a type comes first
      result = operandsReadElsewhere(c, p, n, 1)
    of BaseobjX:
      result = operandsReadElsewhere(c, p, n, 2)
    of DerefX:
      # The cell of a `ref` lives as long as the count that the operand holds,
      # but the cell can be where an unnamed destination is.
      let r = n.childCursor
      result = p.reach != Unnamed and p.quietDestroy and
        skipTypeAliases(skipOwned(getType(c.typeCache, r, {SkipAliases}))).typeKind == RefT and
        readsElsewhere(c, p, r)
    of CallKinds:
      # A `func` reads what it is passed, everything else can read globals and
      # what a pointer leads to.
      result = (not isBarrierCallee(c.typeCache, n.childCursor) or
                (p.reach == OnlyByName and p.quietDestroy)) and
        operandsReadElsewhere(c, p, n, 0)
    of ErrX, PatX, AddrX, CanFormCyclesX, SupportsCopyMemX, BracketX, CurlyX,
       CurlyatX, OvfX, SuccX, PredX, CchoiceX, OchoiceX, PragmaxX, QuotedX,
       DdotX, NewrefX, TupX, TabconstrX, CompilesX, StaticX, DeclaredX,
       DefinedX, AstToStrX, BindSymX, BindSymNameX, InstanceofX, HighX, LowX,
       TypeofX, UnpackX, FieldsX, FieldpairsX, EnumtostrX, IsmainmoduleX,
       InstantiationinfoX, DefaultobjX, DefaulttupX, DefaultdistinctX,
       Delay0X, SuspendX, ExprX, DoX, PlussetX, MinussetX, MulsetX, XorsetX,
       EqsetX, LesetX, LtsetX, InsetX, CardX, DestroyX, DupX, CopyX, WasmovedX,
       SinkhX, TraceX, InternalTypeNameX, InternalFieldPairsX, FailedX, IsX,
       EnvpX, ToClosureX, PluginCallX, NoExpr:
      result = false
  else:
    result = false

proc canDestroyFirst(c: var Context; le, ri: Cursor; leType: Cursor): bool =
  ## May `le = ri` be `=destroy(le); le =bitcopy ri`? If in doubt the old value
  ## has to live until `ri` is evaluated.
  var hdrefs = false
  let d = lvalueRoot(le, hdrefs)
  if d == NoSymId or containsSym(ri, d):
    result = false
  else:
    var p = DestroyFirst(root: d, reach: Unnamed,
                         quietDestroy: not destroyHasSideEffect(c.lifter[], leType))
    if not hdrefs:
      case c.typeCache.fetchSymKind(d)
      of GlobalKinds:
        p.reach = ByOthers
      of VarY, LetY, ResultY, ParamY:
        p.reach = if isAddrTaken(c, d): ByOthers else: OnlyByName
      else: discard
    result = readsElsewhere(c, p, ri)

# -----------------------------------------------------------

when not defined(nimony):
  proc tr(c: var Context; n: var Cursor; e: Expects)
    {.ensuresNif: addedAny(c.dest).}

proc trSons(c: var Context; n: var Cursor; e: Expects)
    {.ensuresNif: addedAny(c.dest).} =
  assert n.isTagLit
  takeInto c.dest, n:
    while n.hasMore:
      tr(c, n, e)

proc mentionsCallTemp(c: Context; n: Cursor): bool =
  result = false
  if n.kind == Symbol:
    result = n.symId in c.callTemps
  elif n.isTagLit:
    var it = sub(n)   # peek only, never left
    while it.hasMore and not result:
      result = mentionsCallTemp(c, it)
      skip it

proc expandCallTemps(c: var Context; dest: var TokenBuf; n: Cursor) =
  ## `n` with every call temp replaced by its call, for the aliasing
  ## predicates: they judge a place by its root, and a temp's root is its own.
  var n = n
  if n.kind == Symbol and n.symId in c.callTemps:
    let call = c.callTemps.getOrQuit(n.symId)
    expandCallTemps c, dest, call
  elif n.isTagLit:
    dest.addParLe(n.cursorTagId, n.info)
    n = sub(n)   # peek only, never left
    while n.hasMore:
      expandCallTemps c, dest, n
      skip n
    dest.addParRi()
  else:
    dest.addSubtree n

proc isResultUsage(c: Context; n: Cursor): bool {.inline.} =
  result = false
  if n.isSymbol:
    result = n.symId == c.resultSym

proc forgetMentions(c: var Context; n: Cursor) =
  ## Every local `n` mentions may hold a value from here on.
  if c.unassigned.len > 0:
    var n = n
    case n.kind
    of Symbol:
      c.unassigned.excl n.symId
    of TagLit:
      # A field name is no mention: it can share its symbol with a local.
      if n.exprKind in {DotX, DdotX}:
        forgetMentions c, n.childCursor
      else:
        var fieldName = n.substructureKind == KvU
        n.loopInto:
          if not fieldName:
            forgetMentions c, n
          fieldName = false
          skip n
    else:
      discard

proc isEmptySeqCall(n: Cursor): bool =
  ## `newSeqUninit[T](0)`, which `default(seq[T])` and `@[]` are: no payload.
  var n = n
  inc n # the call tag
  if n.kind != Symbol: return false
  let res = tryLoadSym(n.symId)
  if res.status != LacksNothing or not isRoutine(res.decl.symKind) or
      not hasPragmaOfValue(asRoutine(res.decl).pragmas, SemanticsP, "newSeqUninit"):
    return false
  inc n
  if n.exprKind == SufX: inc n
  result = n.kind == IntLit and n.intVal == 0

proc isDefaultValue(c: Context; n: Cursor): bool =
  ## Whether `n` is a value whose `=destroy` is a no-op, as `default(T)` spells
  ## it: a zero, `nil`, `false`, `""`, an empty seq, or a constructor all of
  ## whose parts are such values.
  case n.kind
  of IntLit: result = n.intVal == 0
  of UIntLit: result = n.uintVal == 0'u64
  of FloatLit: result = n.floatVal == 0.0
  of CharLit: result = n.charLit == '\0'
  of StrLit: result = pool.strings[n.strId].len == 0
  of Symbol:
    # an `{.inline.}` temp stands for its call
    result = n.symId in c.callTemps and isEmptySeqCall(c.callTemps.getOrQuit(n.symId))
  of TagLit:
    let k = n.exprKind
    if k in {NilX, FalseX}:
      result = true
    elif k in {SufX} + ConvKinds:
      var it = n
      inc it
      if k != SufX: skip it # the type
      result = isDefaultValue(c, it)
    elif k in {OconstrX, TupconstrX, AconstrX}:
      var it = sub(n)
      skip it # the type
      result = true
      while result and it.hasMore:
        if it.substructureKind == KvU:
          var kv = sub(it)
          skip kv # the field
          result = isDefaultValue(c, kv)
        else:
          result = isDefaultValue(c, it)
        skip it
    else:
      result = k in CallKinds and isEmptySeqCall(n)
  else:
    result = false

proc isFirstAsgn(c: Context; le, ri: Cursor): bool =
  ## Whether `le = ri` is the first store into the local `le`.
  ## `x = f(x)` is not: it reads the old value.
  result = le.kind == Symbol and le.symId in c.unassigned and
    not containsSym(ri, le.symId)

func isSimpleExpression(n: var Cursor): bool =
  ## expressions that can be returned safely
  case n.kind
  of Symbol, UIntLit, StrLit, IntLit, FloatLit, CharLit, DotToken, Ident:
    result = true
    inc n
  of TagLit:
    case n.exprKind
    of FalseX, TrueX, InfX, NeginfX, NanX, NilX, SufX:
      result = true
      skip n
    of CastX, ConvX, HconvX, DconvX:
      result = true
      n.into:
        skip n # type
        while n.hasMore:
          if not isSimpleExpression(n): return false
    of ExprX:
      let exprStart = n
      n = sub(n)
      var inner = n
      skip n
      if not n.hasMore:
        result = isSimpleExpression(inner)
        n = exprStart; skip n
      else:
        result = false
    of ErrX, AtX, DerefX, DotX, PatX, ParX, AddrX, AndX, OrX, XorX,
        NotX, NegX, SizeofX, CanFormCyclesX, SupportsCopyMemX, AlignofX, OffsetofX, OconstrX, AconstrX,
        BracketX, CurlyX, CurlyatX, OvfX, AddX, SubX, SuccX, PredX, MulX, DivX,
        ModX, ShrX, ShlX, BitandX, BitorX, BitxorX, BitnotX, EqX,
        NeqX, LeX, LtX, CallX, CmdX, CchoiceX, OchoiceX, PragmaxX,
        QuotedX, HderefX, DdotX, HaddrX, NewrefX, NewobjX, TupX,
        TupconstrX, SetconstrX, TabconstrX, AshrX, BaseobjX,
        CallstrlitX, InfixX, PrefixX, HcallX, CompilesX, StaticX, DeclaredX,
        DefinedX, AstToStrX, BindSymX, BindSymNameX, InstanceofX, ProccallX, HighX, LowX,
        TypeofX, UnpackX, FieldsX, FieldpairsX, EnumtostrX,
        IsmainmoduleX, InstantiationinfoX, DefaultobjX, DefaulttupX, DefaultdistinctX,
        DelayX, Delay0X, SuspendX, DoX, ArratX, TupatX, PlussetX,
        MinussetX, MulsetX, XorsetX, EqsetX, LesetX, LtsetX, InsetX,
        CardX, EmoveX, DestroyX, DupX, CopyX, WasmovedX, SinkhX,
        TraceX, InternalTypeNameX, InternalFieldPairsX, FailedX, IsX,
        EnvpX, ToClosureX, KvX, PluginCallX, NoExpr:
      result = false
      skip n
  else: # SymbolDef + suffix kinds; classic: also a physical ParRi
    result = false
    inc n

proc trAsgn(c: var Context; le: Cursor; n: var Cursor; info: NifLineInfo;
            isFirstAsgn: bool)

proc trReturn(c: var Context; n: var Cursor) =
  let retVal = n.childCursor
  var exp = retVal
  if isResultUsage(c, retVal) or retVal.kind == DotToken:
    takeTree c.dest, n
  elif c.resultSym == NoSymId or
      (c.resultSym in c.unassigned and isSimpleExpression(exp)):
    # no old `result` to destroy:
    copyInto(c.dest, n):
      tr c, n, WantOwner
  else:
    # `return expr` is `result = expr; return result` (language.md):
    let info = n.info
    var res = createTokenBuf(1)
    res.addSymUse(c.resultSym, info)
    let le = beginRead(res)
    n.into:
      c.dest.addParLe StmtsS, info
      trAsgn c, le, n, info, isFirstAsgn(c, le, n)
      c.dest.addParLe(RetS, info)
      c.dest.addSymUse(c.resultSym, info)
      c.dest.addParRi() # end of RetS
      c.dest.addParRi() # end of StmtsS

proc hoistTail(c: var Context; pos: int) =
  ## Move `c.dest[pos ..< ^0]` — a sequence of complete statements — to the
  ## front of the statement under construction.
  if c.dest.len <= pos: return
  var tail = cursorAt(c.dest, pos)
  while tail.hasMore:
    takeTree c.hoisted, tail
  endRead tail
  c.dest.shrink pos

proc tempType(c: var Context; typ: Cursor): Cursor =
  ## The type a temp this pass invents is declared with: the type of the value,
  ## except where that is a foreign decl's `.closure` proctype -- or a
  ## structural type holding one, a `tuple` of callbacks say. Such a type was
  ## never rewritten by lambdalifting (see `closuretypes`), so declaring the
  ## temp with it has lengcgen lay the temp out as a bare function pointer
  ## while the value it receives is the (fn, env) pair: the env is dropped and
  ## the hooks disagree about what they are copying.
  closureValueType(typ)

proc derefsBoxedRef(c: var Context; ptrOperand: Cursor): bool =
  ## The pointer inside a `(deref ptrOperand)` has boxed `ref` type, so a field
  ## read through the deref has to hop through the object payload (`d`) rather
  ## than name the field on the ref cell itself.
  var typ = getType(c.typeCache, ptrOperand, {SkipAliases})
  if typ.isTagLit and typ.typeKind == SinkT:
    inc typ
  typ = skipTypeAliases(skipOwned(typ))
  result = not cursorIsNil(typ) and typ.typeKind == RefT

proc evalLeftHandSide(c: var Context; le: var Cursor): TokenBuf =
  result = createTokenBuf(10)
  if le.kind == Symbol or (le.exprKind in {DerefX, HderefX} and le.childCursor.kind == Symbol and
      not derefsBoxedRef(c, le.childCursor)):
    # simple enough. A deref of a boxed `ref` is not: copied verbatim it would
    # miss the payload hop (`d`) that `trDeref` adds, so it takes the
    # address-temp path below which translates it (#3478).
    takeTree result, le
  else:
    # the temp holds the address of the target; `tempType` makes that a `ptr`
    # to the (fn, env) tuple when the target is a foreign `.closure` field
    let typ = c.tempType(getType(c.typeCache, le))
    let info = le.info
    let tmp = pool.symId("`lhs." & $c.tmpCounter)
    inc c.tmpCounter
    # The decl is a plain statement and must precede whatever the right hand
    # side hoists in front of this assignment: an RHS that moves out of a
    # location the target's address expression still has to read (a closure
    # capturing the env its own `=wasMoved` empties, #2357) would otherwise
    # compute that address from the emptied location. `c.hoisted` is appended
    # to in emission order, so hoisting the decl here keeps it in front.
    let pos = c.dest.len
    copyIntoKind c.dest, VarS, info:
      addSymDef c.dest, tmp, info
      c.dest.addEmpty2 info # export marker, pragma
      copyIntoKind c.dest, PtrT, info: # type
        copyTree c.dest, typ
      copyIntoKind c.dest, AddrX, info:
        tr c, le, DontCare
    hoistTail c, pos

    copyIntoKind result, DerefX, info:
      copyIntoSymUse result, tmp, info
    c.typeCache.registerLocalPtrOf(tmp, VarY, typ)

proc callDestroy(c: var Context; destroyProc: SymId; arg: TokenBuf; typ: Cursor) =
  let info = readonlyCursorAt(arg, 0).info
  let staticCall = skipOwned(typ).typeKind notin {RefT, PtrT}
  template emitArgs(dest: var TokenBuf) =
    copyIntoSymUse dest, destroyProc, info
    if isMutFirstParam(destroyProc):
      copyIntoKind dest, HaddrX, info:
        copyTree dest, arg
    else:
      copyTree dest, arg
  if staticCall:
    copyIntoKind c.dest, ProccallX, info: emitArgs(c.dest)
  else:
    copyIntoKind c.dest, CallS, info: emitArgs(c.dest)

proc callDestroy(c: var Context; destroyProc: SymId; arg: SymId; info: NifLineInfo; typ: Cursor) =
  let staticCall = skipOwned(typ).typeKind notin {RefT, PtrT}
  template emitArgs(dest: var TokenBuf) =
    copyIntoSymUse dest, destroyProc, info
    if isMutFirstParam(destroyProc):
      copyIntoKind dest, HaddrX, info:
        copyIntoSymUse dest, arg, info
    else:
      copyIntoSymUse dest, arg, info
  if staticCall:
    copyIntoKind c.dest, ProccallX, info: emitArgs(c.dest)
  else:
    copyIntoKind c.dest, CallS, info: emitArgs(c.dest)

proc tempOfTrArg(c: var Context; n: Cursor; typ: Cursor): SymId =
  var n = n
  let typ = c.tempType(typ)
  let info = n.info
  result = pool.symId("`lhs." & $c.tmpCounter)
  inc c.tmpCounter
  copyIntoKind c.dest, CursorS, info:
    addSymDef c.dest, result, info
    c.dest.addEmpty2 info # export marker, pragma
    copyTree c.dest, typ
    tr c, n, WillBeOwned
  c.typeCache.registerLocal(result, CursorY, typ)

proc ownedBase(t: Cursor): Cursor =
  ## The `X` of an `owned X`, also when spelled via an alias; nil otherwise.
  var t = t
  if t.typeKind == SinkT: inc t
  let impl = skipTypeAliases(t)
  result = if impl.typeKind == OwnedT: impl.childCursor else: default(Cursor)

proc callDup(c: var Context; arg: var Cursor; destType = default(Cursor))
    {.ensuresNif: addedAny(c.dest).} =
  ## `destType`: when it is known and unowned, an `owned` argument is copied
  ## as the unowned reference it is converted to (RFC #575).
  if arg.exprKind == EmoveX:
    # `=dup` on an `ensureMove(x)` is always wrong: the user has asserted
    # this is a move, so calling `=dup` on top would emit a bogus
    # `=dup_T(ensureMove …)` that the destroyer would later pair with
    # one too many `=destroy`. `trEnsureMove` enforces the proof
    # obligation: if the inner expression isn't a constructing rvalue or
    # a provable last-read, it produces an `(err …)` node here.
    tr c, arg, WillBeOwned
    return
  var typ = getType(c.typeCache, arg)
  if not cursorIsNil(destType) and cursorIsNil(ownedBase(destType)):
    let b = ownedBase(typ)
    if not cursorIsNil(b): typ = b
  if typ.typeKind == NiltT:
    tr c, arg, DontCare
  else:
    let info = arg.info
    let hookProc = getHook(c.lifter[], attachedDup, typ, info)
    if hookProc != NoSymId and not arg.isStringLit:
      copyIntoKind c.dest, CallS, info:
        copyIntoSymUse c.dest, hookProc, info
        tr c, arg, WillBeOwned
    else:
      tr c, arg, WillBeOwned

proc callWasMoved(c: var Context; arg: Cursor; typ: Cursor) =
  var n = arg
  if n.exprKind == ExprX:
    n = sub(n)  # throwaway copy; bounds the walk under vpr
    while n.hasMore:
      if isLastSon(n):
        break
      else:
        skip n
  if n.exprKind == EmoveX: inc n
  # `=wasMoved` mutates its argument in place, so we have to take its address.
  # Peel any conversion wrappers — `(hconv T x)` / `(conv T x)` / `(cast T x)`
  # / `(baseobj T depth x)` — so we land on the underlying lvalue. The
  # destination type that was passed in is no longer the right one to look up
  # the hook with, since the location we are zeroing is the (pre-conversion)
  # source: re-derive the type from the peeled cursor.
  var hookTyp = typ
  if n.exprKind in ConvKinds or n.exprKind == BaseobjX:
    while true:
      if n.exprKind in ConvKinds:
        inc n
        skip n  # skip the target type
      elif n.exprKind == BaseobjX:
        inc n
        skip n  # skip the target type
        skip n  # skip the inheritance-depth literal
      else:
        break
    hookTyp = getType(c.typeCache, n)

  let info = n.info
  let hookProc = getHook(c.lifter[], attachedWasMoved, hookTyp, info)
  if hookProc != NoSymId:
    copyIntoKind c.dest, CallS, info:
      copyIntoSymUse c.dest, hookProc, info
      copyIntoKind c.dest, HaddrX, info:
        tr c, n, WillBeOwned

proc callWasMoved(c: var Context; sym: SymId; info: NifLineInfo; typ: Cursor) =
  let hookProc = getHook(c.lifter[], attachedWasMoved, typ, info)
  if hookProc != NoSymId:
    copyIntoKind c.dest, CallS, info:
      copyIntoSymUse c.dest, hookProc, info
      copyIntoKind c.dest, HaddrX, info:
        copyIntoSymUse c.dest, sym, info

proc writesThroughCursorField(c: var Context; le: Cursor): bool =
  ## True when the assignment target `le` is a write through a `{.cursor.}`
  ## object field, e.g. `obj.cursorField = x`. Such a field is a non-owning
  ## alias: the store must be a raw bitcopy (no `=destroy` of the old value,
  ## no `=dup`/`=copy` of the new), matching the constructor-side handling in
  ## `isCursorField` / trObjConstr and the lifter's `unravelObjField`. Without
  ## this, a captured `{.cursor.}` local hoisted into a closure environment
  ## (see lambdalifting) would get `=dup`'d into its env field, re-forming the
  ## exact ref cycle the cursor was written to break.
  ##
  ## The field is resolved through the object's type (typenav's
  ## `lookupFieldDecl`), never via `tryLoadSym` — a field symbol is owned by
  ## its type declaration, not the global symbol table.
  if le.exprKind != DotX: return false
  var obj = le
  inc obj          # into the dot: object operand
  var f = obj
  skip f           # skip the object operand -> field symbol
  if f.kind != Symbol: return false
  let objTyp = getType(c.typeCache, obj)
  if cursorIsNil(objTyp): return false
  let decl = lookupFieldDecl(c.typeCache, objTyp, f.symId)
  result = not cursorIsNil(decl.typ) and hasPragma(decl.pragmas, CursorP)

proc trAsgn(c: var Context; le: Cursor; n: var Cursor; info: NifLineInfo;
            isFirstAsgn: bool) =
  ## `le = n`, emitted as `(asgn ...)` plus its hooks; `n` is consumed.
  #[
  The old value of `x` can be what `y` or `f` reads, so it lives until the new
  one is there:

    `x = f()`:       `let tmp = f(); =destroy(x); x =bitcopy tmp`
    `x = lastUse y`: `let tmp = y; =wasMoved(y); =destroy(x); x =bitcopy tmp`
    `x = someUse y`: `let tmp = x; x =bitcopy =dup(y); =destroy(tmp)`

  Only if `canDestroyFirst` proves that they read nothing of `x`, or if `x`
  holds nothing yet, it is destroyed first and there is no `tmp`:

    `x = f()`:       `=destroy(x); x =bitcopy f()`
    `x = lastUse y`: `=destroy(x); x =bitcopy y; =wasMoved(y)`
    `x = someUse y`: `=destroy(x); x =bitcopy =dup(y)`

  But we should really prefer to call `=copy(x, y)` here for some of these cases.
  ]#
  let ri = n
  let leType = getType(c.typeCache, le)
  assert leType.typeKind != AutoT, "could not compute type of: " & toString(le, false)

  let destructor = getDestructor(c.lifter[], leType, info)
  # A `{.cursor.}` variable is non-owning: trLocal already skipped the `=dup`
  # at its declaration, so per-asgn `=destroy(old) … =dup(rhs)` would
  # over-decrement the rc on a value the cursor never claimed ownership of
  # (and matching =destroy at end of scope was suppressed for the same
  # reason). Treat cursor lhs's like the no-destructor case — raw bitcopy.
  let lhsIsCursor = (le.kind == Symbol and
                     c.typeCache.getLocalInfo(le.symId).kind == CursorY) or
                    writesThroughCursorField(c, le)
  if destructor == NoSymId or lhsIsCursor:
    # the type has no destructor, there is nothing interesting to do:
    c.dest.addParLe AsgnS, info
    var le = le
    tr c, le, DontCare
    tr c, n, DontCare
    c.dest.addParRi()

  else:
    let isNotFirstAsgn = not isFirstAsgn
    var leCopy = le
    var lhs = evalLeftHandSide(c, leCopy)
    # Aliasing is judged by a place's root; for a call temp that is the call.
    var aliasBuf = createTokenBuf(0)
    var aliasLe = le
    var aliasRi = ri
    if mentionsCallTemp(c, le) or mentionsCallTemp(c, ri):
      expandCallTemps c, aliasBuf, le
      expandCallTemps c, aliasBuf, ri
      aliasLe = beginRead(aliasBuf)
      aliasRi = aliasLe
      skip aliasRi
    if constructsValue(ri, derefConstructs = false):
      if isFirstAsgn or canDestroyFirst(c, aliasLe, aliasRi, leType):
        # `x = f()` is turned into `=destroy(x); x =bitcopy f()`.
        if isNotFirstAsgn:
          callDestroy(c, destructor, lhs, leType)
        copyIntoKind c.dest, AsgnS, info:
          copyTree c.dest, lhs
          tr c, n, WillBeOwned
      else:
        # `x = f()` is turned into `let tmp = f(); =destroy(x); x =bitcopy tmp`.
        let tmp = tempOfTrArg(c, ri, leType)
        if isNotFirstAsgn:
          callDestroy(c, destructor, lhs, leType)
        copyIntoKind c.dest, AsgnS, info:
          copyTree c.dest, lhs
          copyIntoSymUse c.dest, tmp, ri.info
          skip n # ri
    elif isLastRead(c, ri):
      if isNotFirstAsgn and not canDestroyFirst(c, aliasLe, aliasRi, leType):
        # `let tmp = y; =wasMoved(y); =destroy(x); x =bitcopy tmp`
        let tmp = tempOfTrArg(c, ri, leType)
        callWasMoved c, ri, leType
        callDestroy(c, destructor, lhs, leType)
        copyIntoKind c.dest, AsgnS, info:
          var lhsAsCursor = cursorAt(lhs, 0)
          tr c, lhsAsCursor, DontCare
          copyIntoSymUse c.dest, tmp, ri.info
          skip n # ri
      else:
        if isNotFirstAsgn:
          callDestroy(c, destructor, lhs, leType)
        copyIntoKind c.dest, AsgnS, info:
          copyTree c.dest, lhs
          tr c, n, WillBeOwned
        callWasMoved c, ri, leType
    else:
      # XXX We should really prefer to simply call `=copy(x, y)` here.
      if isNotFirstAsgn and not canDestroyFirst(c, aliasLe, aliasRi, leType):
        # `let tmp = x; x =bitcopy =dup(y); =destroy(tmp)`
        let tmp = tempOfTrArg(c, le, leType)
        copyIntoKind c.dest, AsgnS, info:
          var lhsAsCursor = cursorAt(lhs, 0)
          tr c, lhsAsCursor, DontCare
          callDup c, n, leType
        callDestroy(c, destructor, tmp, le.info, leType)
      else:
        if isNotFirstAsgn:
          callDestroy(c, destructor, lhs, leType)
        copyIntoKind c.dest, AsgnS, info:
          var lhsAsCursor = cursorAt(lhs, 0)
          tr c, lhsAsCursor, DontCare
          callDup c, n, leType

proc trAsgn(c: var Context; n: var Cursor; mayBeFirst = false) =
  let info = n.info
  n.into:
    let le = n
    skip n
    trAsgn c, le, n, info, mayBeFirst and isFirstAsgn(c, le, n)

proc getHookType(c: var Context; n: Cursor): Cursor =
  var n = n
  inc n
  if n.exprKind == HaddrX:
    # skips `HaddrX` to get the correct type; otherwise
    # we get a `ptr` type
    inc n
  result = skipModifier(getType(c.typeCache, n))

proc dropHook(c: var Context) =
  if c.loops.len > 0: c.loops[^1].droppedHook = true

proc trExplicitDestroy(c: var Context; n: var Cursor) =
  let typ = getHookType(c, n)
  let info = n.info
  let destructor = getDestructor(c.lifter[], typ, info)
  n.into:
    if destructor == NoSymId:
      dropHook c
      c.dest.addEmpty info
      skip n, SkipFull
    else:
      let needsAddr = isMutFirstParam(destructor)
      copyIntoKind c.dest, CallS, info:
        copyIntoSymUse c.dest, destructor, info
        if needsAddr:
          copyIntoKind c.dest, HaddrX, info:
            tr c, n, DontCare
        else:
          tr c, n, DontCare

proc trExplicitDup(c: var Context; n: var Cursor; e: Expects) =
  let typ = getHookType(c, n)
  let info = n.info
  let hookProc = getHook(c.lifter[], attachedDup, typ, info)
  n.into:
    if hookProc != NoSymId:
      copyIntoKind c.dest, CallS, info:
        copyIntoSymUse c.dest, hookProc, info
        tr c, n, DontCare
    else:
      let e2 = if e == WillBeOwned: WantOwner else: e
      tr c, n, e2

proc trExplicitCopy(c: var Context; n: var Cursor; op: AttachedOp) =
  let typ = getHookType(c, n)
  let info = n.info
  let hookProc = getHook(c.lifter[], op, typ, info)
  n.into:
    if hookProc != NoSymId:
      # (the classic code emitted the input's close *and* `copyIntoKind`'s own
      # here — a double close; the balanced form is what was always intended)
      copyIntoKind c.dest, CallS, info:
        copyIntoSymUse c.dest, hookProc, info
        tr c, n, DontCare
        # `=copy`'s source is a non-sink `T`: a value built there
        # (`W(s: f().s)`) is a temp that (nested-function-call) destroys.
        let e2 = if op == attachedCopy: WantNonOwner else: DontCare
        while n.hasMore:
          tr c, n, e2
    else:
      c.dest.addParLe AsgnS, info
      if n.exprKind == HaddrX:
        n.into:
          tr c, n, DontCare
      else:
        # `dest: var T`: a hook-less copy is a bitwise copy into the location
        copyIntoKind c.dest, HderefX, info:
          tr c, n, DontCare
      tr c, n, DontCare
      c.dest.addParRi(n.endInfo)

proc trExplicitWasMoved(c: var Context; n: var Cursor) =
  let typ = getHookType(c, n)
  let info = n.info
  let hookProc = getHook(c.lifter[], attachedWasMoved, typ, info)
  n.into:
    if hookProc != NoSymId:
      copyIntoKind c.dest, CallS, info:
        copyIntoSymUse c.dest, hookProc, info
        tr c, n, DontCare
    else:
      dropHook c
      skip n, SkipFull

proc trExplicitTrace(c: var Context; n: var Cursor) =
  let typ = getHookType(c, n)
  let info = n.info
  let hookProc = getHook(c.lifter[], attachedTrace, typ, info)
  n.into:
    if hookProc != NoSymId:
      copyIntoKind c.dest, CallS, info:
        copyIntoSymUse c.dest, hookProc, info
        tr c, n, DontCare
        tr c, n, DontCare
    else:
      dropHook c
      skip n, SkipFull
      skip n, SkipFull

when not defined(nimony):
  proc trProcDecl(c: var Context; n: var Cursor; parentNodestroy = false)
  proc trOnlyEssentials(c: var Context; n: var Cursor)
  proc trStmts(c: var Context; n: var Cursor; nodestroy = false)
  proc trNewobj(c: var Context; n: var Cursor; e: Expects; kind: ExprKind; nodestroy = false)

proc mentions(n: Cursor; s: SymId): int =
  result = 0
  if n.kind == Symbol:
    if n.symId == s: result = 1
  elif n.kind == TagLit:
    var n = n
    n.loopInto:
      result += mentions(n, s)
      skip n

proc onlyCounts(c: var Context; n, loop: Cursor; exit: SymId): bool =
  ## Nothing in `n` has an effect that is visible outside of `loop`: it only
  ## assigns to locals that are used nowhere else and jumps only to `exit`.
  result = true
  if n.kind == TagLit:
    if n.stmtKind == AsgnS:
      let x = n.childCursor
      result = x.kind == Symbol and c.typeCache.getLocalInfo(x.symId).kind == VarY and
        mentions(c.routine, x.symId) == mentions(loop, x.symId)
    elif n.stmtKind == JmpS:
      result = n.childCursor.symId == exit
    else:
      result = n.stmtKind in {ScopeS, StmtsS, ContinueS, VarS, LetS, LabS} or
        n.finalIrKind in {IteV, LoopV} or
        n.exprKind in {LeX, LtX, EqX, NeqX, NotX, AddX, SubX, MulX, ParX, SufX,
                       ConvX, HconvX, DotX, DerefX, HderefX, TrueX, FalseX} or
        n.typeKind in {IT, UT, CT, FT, BoolT}
    var n = n
    n.loopInto:
      if result: result = onlyCounts(c, n, loop, exit)
      skip n

proc trLoop(c: var Context; n: var Cursor; nodestroy: bool) =
  ## `while i < s.len: =destroy(s[i]); inc i` exists to run the hook: if that is
  ## trivial and only the counting is left, the loop is deleted. No later pass
  ## could do it, it would have to prove that the loop terminates.
  let loop = n
  c.loops.add LoopInfo(start: c.dest.len, droppedHook: false)
  copyInto c.dest, n:
    while n.hasMore:
      if nodestroy: trOnlyEssentials c, n
      else: tr c, n, WantNonOwner
  let info = c.loops.pop()
  if info.droppedHook and n.hasMore and n.stmtKind == LabS:
    var body = cursorAt(c.dest, info.start)
    let dead = onlyCounts(c, body, loop, n.childCursor.symId)
    endRead body
    if dead:
      c.dest.shrink info.start
      c.dest.addEmpty loop.info
      dropHook c # for the enclosing loop

proc addDataFieldHop(c: var Context; info: NifLineInfo) =
  ## Emit the `d 0` that follows an already-emitted `(deref refptr)` to reach the
  ## object payload of a boxed `ref` cell.
  c.dest.addSymUse(pool.symId(DataField), info)
  c.dest.addIntLit(0, info) # inheritance

proc namesCellField(obj: Cursor): bool =
  ## `obj` is the object operand of a `dot` that selects a field of the ref
  ## cell itself, not one of the payload.
  var field = obj
  skip field
  result = field.kind == Symbol and
    (field.symId == pool.symId(DataField) or field.symId == pool.symId(RcField))

proc trCellDeref(c: var Context; n: var Cursor) =
  ## `(deref p)` as it is; for a boxed `ref` that is its cell.
  copyInto c.dest, n:
    while n.hasMore: trOnlyEssentials c, n

proc trOnlyEssentials(c: var Context; n: var Cursor)
    {.ensuresNif: addedAny(c.dest).} =
  case n.kind
  of Symbol, UIntLit, StrLit, IntLit, FloatLit, CharLit, SymbolDef, UnknownToken, EofToken, ParLe, ParRi, ExtendedSuffix, LineInfoLit, DotToken, Ident:
    takeTree c.dest, n
  of TagLit:
    case n.exprKind
    of DestroyX:
      trExplicitDestroy c, n
    of DupX:
      trExplicitDup c, n, DontCare
    of CopyX:
      trExplicitCopy c, n, attachedCopy
    of SinkhX:
      trExplicitCopy c, n, attachedSink
    of WasmovedX:
      trExplicitWasMoved c, n
    of TraceX:
      trExplicitTrace c, n
    of EmoveX:
      # `ensureMove` implies no runtime operation, and in `.nodestroy` an
      # assignment is a bitwise copy: drop the annotation.
      n.into:
        trOnlyEssentials c, n
    of NoExpr:
      case n.stmtKind
      of LocalDecls:
        let kind = n.symKind
        if n.stmtKind == ResultS:
          c.resultSym = n.childCursor.symId # for `genOutOfMemCheck`
        copyInto c.dest, n:
          c.typeCache.takeLocalHeader(c.dest, n, kind)
          while n.hasMore:
            trOnlyEssentials c, n
      of ProcS, FuncS, ConverterS, MethodS:
        trProcDecl c, n, parentNodestroy = true
      of MacroS:
        # Macro bodies live in the out-of-process plugin binary; pass
        # the whole decl through opaquely.
        takeTree c.dest, n
      of ScopeS:
        c.typeCache.openScope()
        trStmts c, n, nodestroy = true
        c.typeCache.closeScope()
      of StmtsS:
        trStmts c, n, nodestroy = true
      of CallS, CmdS, IteratorS, TemplateS, TypeS, BlockS,
          EmitS, AsgnS, IfS, WhenS, BreakS, ContinueS, ForS,
          WhileS, CoroforS, CaseS, RetS, YldS, AlwaysS, PragmasS,
          PragmaxS, InclS, ExclS, IncS, DecS, IncludeS, ImportS, ImportasS,
          FromimportS, ImportexceptS, ExportS, ExportexceptS,
          CommentS, DiscardS, TryS, RaiseS, UnpackdeclS, AssumeS,
          AssertS, InvariantS, CallstrlitS, InfixS, PrefixS, HcallS,
          StaticstmtS, BindS, MixinS, UsingS, AsmS, DeferS,
          LabS, JmpS, NoStmt:
        if n.finalIrKind == LoopV:
          trLoop c, n, nodestroy = true
        else:
          # generic statement: copy the head and recurse into the children
          copyInto c.dest, n:
            while n.hasMore: trOnlyEssentials c, n
    of NewobjX, NewrefX:
      trNewobj c, n, DontCare, n.exprKind, nodestroy = true
    of DerefX, HderefX:
      # A boxed `ref` is reached through its cell: `p[]` is the cell's payload,
      # exactly as in `trDeref`.
      if derefsBoxedRef(c, n.childCursor):
        let info = n.info
        c.dest.addParLe DotX, info
        trCellDeref c, n
        addDataFieldHop c, info
        c.dest.addParRi()
      else:
        trCellDeref c, n
    of DotX:
      copyInto c.dest, n:
        # Lifter-emitted hooks spell out the cell's own `d`/`r` fields:
        if n.exprKind in {DerefX, HderefX} and namesCellField(n):
          trCellDeref c, n
        while n.hasMore: trOnlyEssentials c, n
    of ErrX, SufX, AtX, PatX, ParX, AddrX, NilX,
        InfX, NeginfX, NanX, FalseX, TrueX, AndX, OrX, XorX,
        NotX, NegX, SizeofX, CanFormCyclesX, SupportsCopyMemX, AlignofX, OffsetofX, OconstrX,
        AconstrX, BracketX, CurlyX, CurlyatX, OvfX, AddX, SubX, SuccX, PredX,
        MulX, DivX, ModX, ShrX, ShlX, BitandX, BitorX, BitxorX,
        BitnotX, EqX, NeqX, LeX, LtX, CastX, ConvX, CallX, CmdX,
        CchoiceX, OchoiceX, PragmaxX, QuotedX, DdotX,
        HaddrX, TupX, TupconstrX, SetconstrX,
        TabconstrX, AshrX, BaseobjX, HconvX, DconvX, CallstrlitX,
        InfixX, PrefixX, HcallX, CompilesX, StaticX, DeclaredX, DefinedX,
        AstToStrX, BindSymX, BindSymNameX, InstanceofX, ProccallX, HighX, LowX, TypeofX,
        UnpackX, FieldsX, FieldpairsX, EnumtostrX, IsmainmoduleX, InstantiationinfoX,
        DefaultobjX, DefaulttupX, DefaultdistinctX, DelayX,
        Delay0X, SuspendX, ExprX, DoX, ArratX, TupatX, PlussetX,
        MinussetX, MulsetX, XorsetX, EqsetX, LesetX, LtsetX,
        InsetX, CardX, InternalTypeNameX,
        InternalFieldPairsX, FailedX, IsX, EnvpX, KvX, ToClosureX, PluginCallX:
      # all other expression kinds: copy the head and recurse into the children
      copyInto c.dest, n:
        while n.hasMore: trOnlyEssentials c, n
  else:
    raiseAssert "BUG: unexpected ParRi in duplifier.trOnlyEssentials"

proc trProcDecl(c: var Context; n: var Cursor; parentNodestroy = false) =
  c.dest.addParLe(n.cursorTagId, n.info)
  let oldResultSym = c.resultSym
  let oldFlags = c.flags
  let oldRetType = c.retType
  let oldRoutine = c.routine
  c.routine = n
  var oldAliased = move c.aliased
  let oldAliasedValid = c.aliasedValid
  c.aliasedValid = false
  c.resultSym = NoSymId
  c.flags = {}
  var oldUnassigned = move c.unassigned
  # Local names are unique only within one routine (`ii.3` recurs in each).
  var oldCallTemps = move c.callTemps
  let decl = n
  var r = takeRoutine(n, SkipFinalParRi)
  let symId = r.name.symId
  if isLocalDecl(symId):
    c.typeCache.registerLocal(symId, r.kind, decl)
  if hasPragmaOfValue(r.pragmas, ReportP, "lastuse"):
    c.flags.incl ReportLastUse
  if hasPragma(r.pragmas, RaisesP):
    c.flags.incl CanRaise
  copyTree c.dest, r.name
  copyTree c.dest, r.exported
  copyTree c.dest, r.pattern
  copyTree c.dest, r.typevars
  copyTree c.dest, r.params
  copyTree c.dest, r.retType
  c.retType = r.retType
  copyTree c.dest, r.pragmas
  copyTree c.dest, r.effects
  if r.body.stmtKind == StmtsS and not isGeneric(r):
    c.typeCache.openScope()
    c.typeCache.registerParams(r.name.symId, decl, r.params)
    if parentNodestroy or hasPragma(r.pragmas, NodestroyP):
      trOnlyEssentials c, r.body
    else:
      tr c, r.body, DontCare
      assert c.pendingMoves.len == 0, "deferred =wasMoved escaped " & pool.symString(r.name.symId)
    c.typeCache.closeScope()
  else:
    copyTree c.dest, r.body
  c.dest.addParRi()
  c.resultSym = oldResultSym
  c.flags = oldFlags
  c.retType = oldRetType
  c.routine = oldRoutine
  c.aliased = move oldAliased
  c.aliasedValid = oldAliasedValid
  c.unassigned = move oldUnassigned
  c.callTemps = move oldCallTemps

proc hasDestructor(c: Context; typ: Cursor): bool {.inline.} =
  # `isTrivial(c.lifter[], typ)` consults `c.lifter[].op`, which floats
  # with each `getHook(...)` call (e.g. a sibling sink-arg's `=dup`
  # lookup mid-trCall): a follow-up call asks "does `T` have an op?" and
  # gets answered against the other op, misclassifying types that define
  # `=destroy` but no `=dup` (e.g. TokenBuf) as trivial. `hasDestroyHook`
  # pins the query to `attachedDestroy` regardless of context.
  hasDestroyHook(c.lifter[], typ)

type
  OwningTemp = object
    active: bool
    s: SymId
    info: NifLineInfo
    pos: int
      ## Where in `c.dest` the temp's statements begin. `finishOwningTemp`
      ## moves everything from here to the end of `c.dest` into `c.hoisted`.

template owningTempDefault(): OwningTemp =
  OwningTemp(active: false, s: NoSymId, info: NoLineInfo, pos: 0)

proc bindToTemp(c: var Context; typ: Cursor; info: NifLineInfo; kind = VarS): OwningTemp =
  ## Open a temporary that the value about to be emitted binds to. The decl is
  ## written at the end of `c.dest` and `finishOwningTemp` relocates it (plus
  ## any further statements the caller emitted for it, e.g. `trNewobj`'s OOM
  ## check and payload assignment) into `c.hoisted`, replacing it in the
  ## expression by a bare use of the temp. No `(expr (stmts ...) tmp)` is ever
  ## built, so nothing downstream has to flatten one back out.
  let s = pool.symId("`tmp." & $c.tmpCounter)
  inc c.tmpCounter

  result = OwningTemp(active: true, s: s, info: info, pos: c.dest.len)

  c.dest.addParLe kind, info
  addSymDef c.dest, s, info
  c.dest.addEmpty2 info # export marker, pragmas
  copyTree c.dest, c.tempType(typ)
  # value is filled in by the caller!

proc finishOwningTemp(c: var Context; ow: OwningTemp) =
  if ow.active:
    c.dest.addParRi() # finish the VarS
    hoistTail c, ow.pos
    c.dest.copyIntoSymUse ow.s, ow.info

proc trCall(c: var Context; n: var Cursor; e: Expects)
    {.ensuresNif: addedAny(c.dest).} =
  var ow = owningTempDefault()
  let retType = getType(c.typeCache, n)
  if hasDestructor(c, retType) and e == WantNonOwner:
    ow = bindToTemp(c, retType, n.info)

  takeInto c.dest, n: # take `(call)`
    var fnType = skipProcTypeToParams(getType(c.typeCache, n))

    tr c, n, DontCare # transforms `fn` because it may be an expression that requires further handling
    assert fnType.substructureKind == ParamsU
    fnType = sub(fnType) # peek walk, never left
    while n.hasMore:
      let previousFormalParam = fnType
      var e2 = WantNonOwner
      if not fnType.hasMore:
        discard "this can happen for closure parameters"
      else:
        let param = takeLocal(fnType, SkipFinalParRi)
        let pk = param.typ.typeKind
        if pk == SinkT:
          e2 = WantOwner
        elif pk == VarargsT:
          # do not advance formal parameter:
          fnType = previousFormalParam
      tr c, n, e2
  finishOwningTemp c, ow

proc trRawConstructor(c: var Context; n: var Cursor; e: Expects)
    {.ensuresNif: addedAny(c.dest).} =
  # Idioms like `echo ["ab", myvar, "xyz"]` are important to translate well.
  let e2 = if e == WillBeOwned: WantOwner else: e
  takeInto c.dest, n:
    while n.hasMore:
      tr c, n, e2

proc trLocation(c: var Context; n: var Cursor; e: Expects; unowned = false)

proc isOwnedToUnowned(c: var Context; n: Cursor): bool =
  ## `(hconv T x)` that sigmatch put around an `owned T` location `x` that is
  ## passed where an unowned `T` is wanted.
  result = false
  if n.exprKind == HconvX:
    var x = n
    inc x
    if x.typeKind != OwnedT:
      skip x
      if x.isSymbol or x.exprKind in {DotX, AtX, ArratX, PatX, TupatX}:
        result = getType(c.typeCache, x).typeKind == OwnedT

proc ownedClosureError(c: var Context; n: Cursor): string =
  ## `(hconv (owned T) closure)`: sigmatch keeps the `owned` target of a fresh
  ## closure visible so that its environment, known now that lambda lifting
  ## has run, can be checked to be acyclic (RFC #575).
  result = ""
  var x = n
  inc x
  if skipTypeAliases(x).typeKind != OwnedT: return
  skip x
  if x.exprKind != TupconstrX: return
  var env = x
  inc env
  if not isLiftedClosureTuple(env): return
  skip env # the type
  skip env # the fn
  # the environment is passed as `(cast (ref RootObj) env)`:
  while env.exprKind in {CastX, HconvX, ConvX}:
    inc env
    skip env # the type
  if env.exprKind == NilX: return
  let culprit = ownedClosureEnvCulprit(c.lifter[], getType(c.typeCache, env))
  if not cursorIsNil(culprit):
    var name = pool.symBasename(culprit.symId)
    # lambdalifting names the field `<captured>`f`:
    let suffix = name.find("`f")
    if suffix > 0: name.setLen suffix
    result = "cannot produce an 'owned' closure: its environment can be part " &
      "of a cycle via the captured '" & name & "'"

proc trConvExprImpl(c: var Context; n: var Cursor; e: Expects)

proc trConvExpr(c: var Context; n: var Cursor; e: Expects) =
  let err = if n.exprKind == HconvX: ownedClosureError(c, n) else: ""
  if err.len > 0:
    let info = n.info
    c.dest.buildTree nifpools.ErrT, info:
      trConvExprImpl c, n, e
      c.dest.addStrLit(pool.strings.getOrIncl(err), info)
  else:
    trConvExprImpl c, n, e

proc trConvExprImpl(c: var Context; n: var Cursor; e: Expects) =
  # `WillBeOwned`: the caller already copies the converted value, see `callDup`
  if e == WantOwner and isOwnedToUnowned(c, n):
    copyInto c.dest, n:
      takeTree c.dest, n # type
      trLocation c, n, WantOwner, unowned = true
    return
  # A conversion to a type without a destructor (`cast[pointer](x)` of a `ref`) does not take ownership of
  # its operand: asking the operand for `WantOwner` moved or copied the `ref` into a value nothing destroys.
  let convType = getType(c.typeCache, n)
  let operand = if e in {WantOwner, WillBeOwned} and not cursorIsNil(convType) and not hasDestructor(c, convType):
                  WantNonOwner
                else:
                  e
  copyInto c.dest, n:
    takeTree c.dest, n # type
    while n.hasMore:
      tr c, n, operand

proc isCursorField(c: var Context; objType, fieldKey: Cursor): bool =
  ## Whether the field `fieldKey` of a constructor for `objType` is
  ## `{.cursor.}`. Resolved through the object's type, like
  ## `writesThroughCursorField`: a field symbol is owned by its type
  ## declaration, so `tryLoadSym` cannot find it.
  if fieldKey.kind != Symbol: return false
  let decl = lookupFieldDecl(c.typeCache, objType, fieldKey.symId)
  result = not cursorIsNil(decl.typ) and hasPragma(decl.pragmas, CursorP)

func hasStaticPayload(n: Cursor): bool =
  ## True when a field of the object constructor `n` points at static
  ## storage, i.e. carries the `(addr (aconstr (uarray T) …))` payload
  ## `exprexec` emits for an evaluated const. Only the direct fields are
  ## inspected; a payload nested inside another constructor is reached by
  ## `trObjConstr` recursing into that field.
  result = false
  var n = n
  inc n # tag
  skip n # type
  while n.hasMore and n.substructureKind == KvU:
    var v = n
    inc v # kv
    skip v # field
    if isAddrOfAconstrUarray(v):
      result = true
      break
    skip n

proc trObjConstr(c: var Context; n: var Cursor; e: Expects) =
  var ow = owningTempDefault()
  let typ = n.childCursor
  if hasDestructor(c, typ) and hasStaticPayload(n):
    # An evaluated const/static value whose payload is static storage:
    # owning it would `dealloc` that storage, so treat it like a const
    # symbol read and deep copy it where ownership is required.
    let info = n.info
    let hookProc = if e in {WantOwner, WillBeOwned}: getHook(c.lifter[], attachedDup, typ, info)
                   else: NoSymId
    if hookProc != NoSymId:
      copyIntoKind c.dest, CallS, info:
        copyIntoSymUse c.dest, hookProc, info
        takeTree c.dest, n
    else:
      takeTree c.dest, n
    return
  if hasDestructor(c, typ) and e == WantNonOwner:
    ow = bindToTemp(c, typ, n.info)
  copyInto c.dest, n:
    takeTree c.dest, n
    while n.hasMore:
      assert n.substructureKind == KvU
      copyInto c.dest, n:
        let fieldKey = n
        takeTree c.dest, n
        # `{.cursor.}` fields are non-owning aliases — they don't bump
        # rc on assignment, and the auto-derived `=destroy` doesn't
        # recurse into them. Pass `WantNonOwner` so `tr → trLocation`
        # emits a plain read instead of splicing an `=dup` hook around
        # the value. Without this, `LocalInfo(typ: someCursor)` would
        # `=dup_Cursor(someCursor)` (rc+1) and the matching
        # `=destroy(typ)` at scope exit would `rc-` — net rc+0, but a
        # mismatched =wasMoved on the source would over-count, exactly
        # the shape of the open stage-2 TypeCache UAF.
        let kind = if isCursorField(c, typ, fieldKey): WantNonOwner else: WantOwner
        tr c, n, kind
        if n.hasMore:
          # optional inheritance
          takeTree c.dest, n
  finishOwningTemp c, ow

proc trNewobjFields(c: var Context; n: var Cursor; objType: Cursor; nodestroy: bool) =
  # drains the constructor fields; the enclosing scope's close is consumed
  # by `trNewobj`
  while n.hasMore:
    if n.substructureKind == KvU:
      copyInto c.dest, n:
        let fieldKey = n
        takeTree c.dest, n # keep field name
        let kind = if isCursorField(c, objType, fieldKey): WantNonOwner else: WantOwner
        if nodestroy: trOnlyEssentials c, n
        else: tr(c, n, kind)
        if n.hasMore:
          # optional inheritance
          takeTree c.dest, n
    else:
      tr(c, n, WantOwner)

proc genOutOfMemCheck(c: var Context; ow: OwningTemp; info: NifLineInfo) =
  ## Only reached inside a `.raises` routine (see the call site). Exception
  ## lowering has already run, so this raise is emitted in its finished form —
  ## `addRaisedCode` pairs the code with the result slot the way the routine's
  ## Leng signature demands.
  var lowered = createTokenBuf(4)
  addSuccessTupleType(lowered, c.retType, info)
  copyIntoKind c.dest, IteV, info:
    copyIntoKind c.dest, EqX, info:
      copyIntoKind c.dest, PointerT, info: discard
      c.dest.addSymUse(ow.s, info)
      copyIntoKind c.dest, NilX, info: discard
    copyIntoKind c.dest, StmtsS, info:
      copyIntoKind c.dest, RaiseS, info:
        addRaisedCode(c.dest, beginRead(lowered),
                      pool.symId("OutOfMemError.0." & SystemModuleSuffix),
                      c.resultSym, info)
    c.dest.addDotToken() # no else

proc genOutOfMemPanic(c: var Context; ow: OwningTemp; info: NifLineInfo) =
  ## The default: with no error channel in scope and a not-nil `ref` to produce,
  ## there is no value to continue with, so the only report left is termination
  ## (`doc/internals/failure_modes.md`). Without this the `rc` store `trNewobj`
  ## emits next would go through the `nil`. A destination that would rather have
  ## the `nil` says so by declaring itself `nil T`, which is the case below.
  copyIntoKind c.dest, IteV, info:
    copyIntoKind c.dest, EqX, info:
      copyIntoKind c.dest, PointerT, info: discard
      c.dest.addSymUse(ow.s, info)
      copyIntoKind c.dest, NilX, info: discard
    copyIntoKind c.dest, StmtsS, info:
      copyIntoKind c.dest, CallS, info:
        c.dest.addSymUse(pool.symId("panicOutOfMem.0." & SystemModuleSuffix), info)
    c.dest.addDotToken() # no else

func asksForNil(typ: Cursor): bool =
  ## Whether the allocation's own type spells `nil T` or `unchecked T`: the first
  ## is the destination asking to be handed the `nil` (sem stamps it there, see
  ## `sem.nilableAllocResult`), the second is what `lenientnils` stamps. Both mean
  ## "do not panic, the caller wants the pointer as it is". Shaped like
  ## `contracts_fir.markedAs`, which is the reader of the same marker on the other
  ## side of the pass boundary.
  var t = typ
  while t.typeKind in {SinkT, MutT, LentT, OutT, OwnedT}:
    inc t
  if t.typeKind != RefT: return false
  var marker = t.childCursor
  skip marker # the element type
  result = marker.hasMore and marker.substructureKind in {NilU, UncheckedU}

proc trNewobj(c: var Context; n: var Cursor; e: Expects; kind: ExprKind; nodestroy = false)
    {.ensuresNif: addedAny(c.dest).} =
  let info = n.info
  let objStart = n
  n = sub(n)
  let refType = n
  assert refType.typeKind == RefT

  var ow = bindToTemp(c, refType, info, if e == WantNonOwner: VarS else: CursorS)

  let baseType = refType.childCursor
  var refTypeCopy = refType
  let typeKey = takeMangle(refTypeCopy, Frontend, c.lifter.bits)
  let typeSym = pool.symId(genericTypeName(typeKey, c.moduleSuffix))

  copyIntoKind c.dest, CastX, info:
    c.dest.addSubtree refType
    copyIntoKind c.dest, CallX, info:
      c.dest.addSymUse(pool.symId("allocFixed.0." & SystemModuleSuffix), info)
      copyIntoKind c.dest, SizeofX, info:
        c.dest.addSymUse(typeSym, info)
  c.dest.addParRi() # finish temp declaration

  # `doc/internals/failure_modes.md`, in priority order. A `.raises` signature can
  # carry the failure, so map it and return -- that also overrides an explicit
  # `nil` destination, and it is what lets the body below treat the pointer as
  # not-nil, which is what `contracts_fir` assumes for a `newobj` in such a
  # routine. Otherwise: panic, unless the type says the caller wants the `nil`.
  let raising = CanRaise in c.flags
  let guardStores = not raising and asksForNil(refType)
  if raising:
    genOutOfMemCheck(c, ow, info)
  elif not guardStores:
    genOutOfMemPanic(c, ow, info)
  else:
    # The caller gets the `nil` and deals with it. What is not theirs to deal with
    # is the initialization this pass emits -- a construction that faulted before
    # returning would leave them nothing to check -- so guard exactly those
    # stores. `nil T` and `lenientnils`' `unchecked T` emit the same code and
    # differ only in what the prover then demands, so there is no `lenientnils`
    # arm.
    c.dest.addParLe(IteV, info)
    copyIntoKind c.dest, NotX, info:
      copyIntoKind c.dest, EqX, info:
        copyIntoKind c.dest, PointerT, info: discard
        c.dest.addSymUse(ow.s, info)
        copyIntoKind c.dest, NilX, info: discard
    c.dest.addParLe(StmtsS, info)

  copyIntoKind c.dest, AsgnS, info:
    copyIntoKind c.dest, DerefX, info:
      c.dest.addSymUse(ow.s, info)
    copyIntoKind c.dest, OconstrX, info:
      c.dest.addSymUse(typeSym, info)
      copyIntoKind c.dest, KvU, info:
        let rcField = pool.symId(RcField)
        c.dest.addSymUse(rcField, info)
        c.dest.addIntLit(0, info)
      if c.lifter.cycles:
        copyIntoKind c.dest, KvU, info:
          c.dest.addSymUse(pool.symId(RootIdxField), info)
          c.dest.addIntLit(0, info)
      copyIntoKind c.dest, KvU, info:
        let dataField = pool.symId(DataField)
        c.dest.addSymUse(dataField, info)
        if kind == NewobjX:
          skip n, SkipType
          if n.hasMore:
            copyIntoKind c.dest, OconstrX, info:
              c.dest.addSubtree baseType
              trNewobjFields(c, n, baseType, nodestroy)
          else:
            # A `newobj` that a hexer pass synthesized for a type it invented (a
            # closure environment, a coroutine frame) names no fields. The payload
            # is fresh, uninitialized memory, and an `oconstr` is total
            # (`doc/tags.md`): the native back end stores exactly what is listed,
            # so an empty one left the frame's fields holding whatever the stack
            # temp it is built in held.
            addDefaultValue(c.dest, baseType, info, c.lifter.bits div 8)
        else:
          skip n, SkipType
          # process default(T) call
          if nodestroy: trOnlyEssentials c, n
          else: tr c, n, WantOwner
  if guardStores:
    c.dest.addParRi()      # close the `stmts` of the guard
    c.dest.addDotToken()   # no else
    c.dest.addParRi()      # close the `ite`
  n = objStart; skip n

  # The decl, the OOM check and the payload assignment are all plain
  # statements: relocate them in front of the current statement and leave a
  # bare `tmp` behind.
  hoistTail c, ow.pos
  c.dest.copyIntoSymUse ow.s, ow.info

proc genLastRead(c: var Context; n: var Cursor; typ: Cursor)
    {.ensuresNif: addedAny(c.dest).} =
  let ex = n
  let info = n.info
  # translate it to: `(var tmp = location; wasMoved(location); tmp)`
  var ow = bindToTemp(c, typ, info, CursorS)
  takeTree c.dest, n

  c.dest.addParRi() # finish the VarDecl

  let hookProc = getHook(c.lifter[], attachedWasMoved, typ, info)
  if hookProc != NoSymId:
    # These statements do not stay here: `xelim` hoists them in front of the
    # whole enclosing expression. That is fine for the bitcopy above (a pure
    # read), but not for the `=wasMoved` when a sibling operand reads the same
    # location — it would read the emptied one (`tmoved_seq_sibling_field`).
    # Hand the move to `trConstructing`, which schedules it *after* the
    # expression, by which time every operand has read. The bitcopy above
    # already owns the value, so the delay is invisible to everything else.
    let root = rootOf(ex, CannotFollowDerefs)
    if root != NoSymId and not c.constr.cursorIsNil and readTwice(c.constr, root):
      var pending = createTokenBuf(8)
      copyIntoKind pending, CallS, info:
        copyIntoSymUse pending, hookProc, info
        copyIntoKind pending, HaddrX, info:
          copyTree pending, ex
      c.pendingMoves.add ensureMove(pending)
    else:
      copyIntoKind c.dest, CallS, info:
        copyIntoSymUse c.dest, hookProc, info
        copyIntoKind c.dest, HaddrX, info:
          copyTree c.dest, ex

  hoistTail c, ow.pos
  c.dest.copyIntoSymUse ow.s, ow.info

proc trLocationNonOwner(c: var Context; n: var Cursor) =
  if n.isTagLit and n.exprKind == DotX:
    takeInto c.dest, n:
      tr c, n, WantNonOwner
      while n.hasMore:
        takeTree c.dest, n
  else:
    takeInto c.dest, n:
      tr c, n, WantNonOwner
      while n.hasMore:
        tr(c, n, DontCare)

proc trLocation(c: var Context; n: var Cursor; e: Expects; unowned = false)
    {.ensuresNif: addedAny(c.dest).} =
  # `x` does not own its value as it can be read multiple times.
  # `unowned`: `x` is `owned`, but is converted to an unowned reference, so
  # its copy is a counted copy of that, not one of the owner (RFC #575).
  let typ = if unowned: skipOwned(getType(c.typeCache, n))
            else: getType(c.typeCache, n)
  if e == WantOwner and hasDestructor(c, typ):
    if isLastRead(c, n):
      genLastRead(c, n, typ)
    else:
      let info = n.info
      # translate `x` to `=dup(x)`:
      let hookProc = getHook(c.lifter[], attachedDup, typ, info)
      if hookProc != NoSymId:
        copyIntoKind c.dest, CallS, info:
          copyIntoSymUse c.dest, hookProc, info
          if isAtom(n):
            takeTree c.dest, n
          else:
            trLocationNonOwner c, n
      elif isAtom(n):
        takeTree c.dest, n
      else:
        trLocationNonOwner c, n
  elif isAtom(n):
    takeTree c.dest, n
  else:
    trLocationNonOwner c, n

proc trValue(c: var Context; n: Cursor; e: Expects) =
  var n = n
  tr c, n, e

proc trLocal(c: var Context; n: var Cursor; k: StmtKind) =
  let kind = n.symKind
  c.dest.addParLe(n.cursorTagId, n.info)
  let r = takeLocal(n, SkipFinalParRi)
  if k == ResultS and r.name.isSymbolDef:
    c.resultSym = r.name.symId
  copyTree c.dest, r.name
  copyTree c.dest, r.exported
  copyTree c.dest, r.pragmas
  copyTree c.dest, r.typ
  c.typeCache.registerLocal(r.name.symId, kind, r.typ)
  if r.val.exprKind in CallKinds and hasPragma(r.pragmas, InlineP):
    c.callTemps[r.name.symId] = r.val

  if r.val.kind == DotToken:
    copyTree c.dest, r.val
    c.dest.addParRi()
    callWasMoved c, r.name.symId, r.name.info, r.typ
    if k in {VarS, LetS, ResultS}:
      c.unassigned.incl r.name.symId
  elif k == ConstS:
    # static data: nothing to own, dup or destroy
    copyTree c.dest, r.val
    c.dest.addParRi()
  else:
    if k in {VarS, LetS, ResultS} and isDefaultValue(c, r.val):
      c.unassigned.incl r.name.symId
    let destructor = getDestructor(c.lifter[], r.typ, n.endInfo)
    if destructor != NoSymId:
      if k == CursorS:
        trValue c, r.val, DontCare
        c.dest.addParRi()
      elif constructsValue(r.val, derefConstructs = false):
        trValue c, r.val, WillBeOwned
        c.dest.addParRi()
      elif isLastRead(c, r.val):
        trValue c, r.val, WillBeOwned
        c.dest.addParRi()
        callWasMoved c, r.val, r.typ
      else:
        var rval = r.val
        callDup c, rval, r.typ
        c.dest.addParRi()
    else:
      trValue c, r.val, WillBeOwned
      c.dest.addParRi()

proc trStmtListExpr(c: var Context; n: var Cursor; e: Expects)
    {.ensuresNif: addedAny(c.dest).} =
  # The rest of the enclosing statement has not been looked at yet: it may
  # store into a local before this part runs.
  var outerUnassigned = move c.unassigned
  takeInto c.dest, n:
    while n.hasMore:
      if isLastSon(n):
        tr(c, n, e)
      else:
        tr(c, n, WantNonOwner)
  c.unassigned = move outerUnassigned

proc trEnsureMove(c: var Context; n: var Cursor; e: Expects)
    {.ensuresNif: addedAny(c.dest).} =
  let typ = getType(c.typeCache, n)
  let arg = n.childCursor
  let info = n.info
  # `hderef tmp` of a call temp is `hderef call`: a place reached through an
  # accessor, like the case `constructsValue` accepts below.
  var throughCallTemp = false
  if arg.exprKind in {DerefX, HderefX}:
    let inner = arg.childCursor
    throughCallTemp = inner.kind == Symbol and inner.symId in c.callTemps
  # `ensureMove(hderef (call subscript x i))` reads an lvalue through a
  # `var V`-returning accessor. With the old `derefConstructs=true` check
  # this fell into the "constructor" branch and was just copied (no
  # `=wasMoved` on the source) — fine for non-destructor element types
  # but a guaranteed double-free for destructor types: the seq slot and
  # the temp both end up owning the same payload. Force the genLastRead
  # (bitcopy + `=wasMoved(addr inner)`) path when (a) the argument goes
  # through a deref and (b) the result owns resources we'd otherwise
  # alias.
  if arg.exprKind in {DerefX, HderefX} and
      e in {WantOwner, WillBeOwned} and hasDestructor(c, typ):
    n.into:
      genLastRead(c, n, typ)
  elif throughCallTemp or constructsValue(arg, derefConstructs = true):
    # we allow rather silly code like `ensureMove(234)`.
    # Seems very useful for generic programming as this can come up
    # from template expansions:
    n.into:
      tr c, n, e
  elif isLastRead(c, arg):
    if e == WantOwner and hasDestructor(c, typ):
      n.into:
        genLastRead(c, n, typ)
    else:
      n.into:
        tr c, n, e
  else:
    let m = "not the last usage of: " & asNimCode(arg)
    c.dest.buildTree nifpools.ErrT, info:
      c.dest.addSubtree n
      c.dest.addStrLit(pool.strings.getOrIncl(m), info)
    skip n, SkipFull

proc trDeref(c: var Context; n: var Cursor; e: Expects)
    {.ensuresNif: addedAny(c.dest).} =
  # `(deref ptr)` produces a value of the dereffed type. When the
  # caller wants to own it (e.g. an `Item(field: deref ptr)` field
  # value, or any other `WantOwner` slot), we have to splice in the
  # type's `=dup` hook the same way `trLocation` does for symbol/dot
  # reads — otherwise the slot is initialized via raw struct copy with
  # no rc bump, and the matching `=destroy` later under-counts the
  # owner's refcount and frees the underlying buffer prematurely.
  let info = n.info
  let derefedTyp = getType(c.typeCache, n) # type of the whole `(deref …)` expr
  let needsDup = e == WantOwner and not cursorIsNil(derefedTyp) and
                 hasDestructor(c, derefedTyp) and not isLastRead(c, n)
  var dupHook = NoSymId
  if needsDup:
    dupHook = getHook(c.lifter[], attachedDup, derefedTyp, info)
  let wrapDup = needsDup and dupHook != NoSymId
  if wrapDup:
    c.dest.addParLe CallS, info
    c.dest.addSymUse(dupHook, info)
  n.into:
    let isRef = derefsBoxedRef(c, n)
    if isRef:
      c.dest.addParLe DotX, info
    c.dest.addParLe DerefX, info
    tr c, n, WantNonOwner
    if isRef:
      c.dest.addParRi() # close deref
      addDataFieldHop c, info
    c.dest.addParRi(n.endInfo)
  if wrapDup:
    c.dest.addParRi()

proc trCoroFor(c: var Context; n: var Cursor)
proc trTry(c: var Context; n: var Cursor)
proc trBranches(c: var Context; n: var Cursor)

proc trStmts(c: var Context; n: var Cursor; nodestroy = false) {.ensuresNif: addedAny(c.dest).} =
  ## Statement position is where a deferred move goes when the expression it
  ## came out of had no value to bind it to — see `trConstructing`.
  ##
  ## It is also the statement-insertion point that lets this pass stay
  ## statement-based: whatever `bindToTemp` collected in `c.hoisted` while
  ## translating one statement is spliced in front of that statement here.
  ## The enclosing statement's own hoists are parked across the descent (a
  ## `(if cond (stmts ...))` accumulates the condition's temps *before* the
  ## body is walked, and those belong in front of the `if`, not in front of
  ## the body's first statement).
  ##
  ## `nodestroy`: the statements belong to a `.nodestroy` routine. It gets no
  ## hooks, but its allocations and the operands of its explicit hook calls are
  ## hoisted like any other.
  var outerHoisted = createTokenBuf(16)
  swap(outerHoisted, c.hoisted)
  takeInto c.dest, n:
    while n.hasMore:
      let stmtStart = c.dest.len
      let stmt = n
      if nodestroy:
        trOnlyEssentials c, n
      elif n.stmtKind == AsgnS:
        trAsgn c, n, mayBeFirst = true
      else:
        tr c, n, WantNonOwner
      forgetMentions c, stmt
      if c.hoisted.len > 0:
        # `stmtStart` is past every still-open tag, so the splice cannot
        # invalidate an enclosing scope's bookkeeping: `closeTag` recomputes
        # the jump from the buffer length it sees at close time.
        c.dest.insert(c.hoisted, stmtStart)
        c.hoisted.shrink 0
      for i in 0 ..< c.pendingMoves.len:
        c.dest.add c.pendingMoves[i]
      c.pendingMoves.setLen 0
  swap(c.hoisted, outerHoisted)

proc bindPendingMoves(c: var Context; start: int; typ: Cursor; info: NifLineInfo) =
  ## Re-wrap the constructing expression `c.dest[start ..< ^0]` holds into
  ## `(expr (stmts (cursor :`tmp T <it>) <the deferred moves>) `tmp)`, so the
  ## moves run once the expression has read everything it needs. The temp is a
  ## `cursor` for the same reason `genLastRead`'s is: whatever consumes this
  ## expression is the rightful owner of the value.
  let typ = c.tempType(typ)
  let tmp = pool.symId("`tmp." & $c.tmpCounter)
  inc c.tmpCounter
  var wrapped = createTokenBuf(64)
  copyIntoKind wrapped, ExprX, info:
    copyIntoKind wrapped, StmtsS, info:
      copyIntoKind wrapped, CursorS, info:
        addSymDef wrapped, tmp, info
        wrapped.addEmpty2 info # export marker, pragmas
        copyTree wrapped, typ
        var constrExpr = cursorAt(c.dest, start)
        copyTree wrapped, constrExpr
        endRead constrExpr
      for i in 0 ..< c.pendingMoves.len:
        wrapped.add c.pendingMoves[i]
    wrapped.copyIntoSymUse tmp, info
  c.dest.shrink start
  c.dest.add wrapped
  c.typeCache.registerLocal(tmp, CursorY, typ)
  c.pendingMoves.setLen 0

proc trConstructing(c: var Context; n: var Cursor; e: Expects; k: ExprKind)
    {.ensuresNif: addedAny(c.dest).} =
  ## A constructing expression is where an operand that moves a location and an
  ## operand that merely reads it meet, so it is also where a deferred move gets
  ## scheduled. Only the outermost one does the scheduling: `xelim` hoists the
  ## whole nest out together, so an inner one is no barrier at all.
  let outermost = cursorIsNil(c.constr)
  let constrNode = n
  let start = c.dest.len
  if outermost:
    c.constr = n
  case k
  of OconstrX: trObjConstr c, n, e
  of NewobjX, NewrefX: trNewobj c, n, e, k
  of AconstrX, TupconstrX: trRawConstructor c, n, e
  else: trCall c, n, e
  if outermost:
    c.constr = default(Cursor)
    if c.pendingMoves.len > 0:
      # Ask for the type only now: `getType` hands out a cursor into the type
      # cache, and the translation above grows that cache — a type read before
      # the dispatch dangles by the time we would copy it.
      # Signatures are nimsem's (`T` plus `.raises`), but the eraiser ran
      # already: a raising call's value is the success tuple.
      let raising = k == CallX and procHasPragma(
        getType(c.typeCache, constrNode.childCursor, {SkipAliases}), RaisesP)
      let typ = getType(c.typeCache, constrNode)
      if not cursorIsNil(typ) and typ.typeKind != VoidT:
        if raising:
          var tup = createTokenBuf(6)
          addSuccessTupleType(tup, typ, constrNode.info)
          bindPendingMoves c, start, cursorAt(tup, 0), constrNode.info
        else:
          bindPendingMoves c, start, typ, constrNode.info
      # else: a void call has no value to bind to. It only ever appears as a
      # statement (or as the initializer of the `canRaise` temp the eraiser puts
      # in front of one), so `trStmts` runs the moves after that statement.

proc tr(c: var Context; n: var Cursor; e: Expects) =
  if n.isSymbol:
    trLocation c, n, e
  elif n.isIdent or n.isSymbolDef or n.isIntLit or n.isUIntLit or n.isCharLit or
      n.isStringLit or n.isFloatLit or n.isDotToken or isDeclarative(n):
    takeTree c.dest, n
  else:
    case n.exprKind
    of CallKinds:
      trConstructing c, n, e, CallX
    of DestroyX:
      trExplicitDestroy c, n
    of DupX:
      trExplicitDup c, n, e
    of CopyX:
      trExplicitCopy c, n, attachedCopy
    of WasmovedX:
      trExplicitWasMoved c, n
    of SinkhX:
      trExplicitCopy c, n, attachedSink
    of TraceX:
      trExplicitTrace c, n
    of ConvKinds, BaseobjX, SufX:
      trConvExpr c, n, e
    of OconstrX:
      trConstructing c, n, e, OconstrX
    of NewobjX:
      trConstructing c, n, e, NewobjX
    of NewrefX:
      trConstructing c, n, e, NewrefX
    of DotX, AtX, ArratX, PatX, TupatX:
      trLocation c, n, e
    of ParX:
      trSons c, n, e
    of ExprX:
      trStmtListExpr c, n, e
    of EmoveX:
      trEnsureMove c, n, e
    of AconstrX, TupconstrX:
      trConstructing c, n, e, n.exprKind
    of NilX, FalseX, TrueX, AndX, OrX, NotX, NegX, SizeofX, CanFormCyclesX, SupportsCopyMemX, SetconstrX,
       OchoiceX, CchoiceX, XorX,
       AddX, SubX, SuccX, PredX, MulX, DivX, ModX, ShrX, ShlX, AshrX, BitandX, BitorX, BitxorX, BitnotX,
       PlussetX, MinussetX, MulsetX, XorsetX, EqsetX, LesetX, LtsetX, InsetX, CardX,
       EqX, NeqX, LeX, LtX, InfX, NeginfX, NanX, CompilesX, StaticX, DeclaredX,
       DefinedX, AstToStrX, BindSymX, BindSymNameX, HighX, LowX, TypeofX, UnpackX, FieldsX, FieldpairsX, EnumtostrX, IsmainmoduleX, InstantiationinfoX, QuotedX,
       AddrX, HaddrX, AlignofX, OffsetofX, ErrX, OvfX, InstanceofX, InternalTypeNameX,
       InternalFieldPairsX, IsX, ToClosureX, PluginCallX:
      trSons c, n, WantNonOwner
    of DerefX, HderefX:
      trDeref c, n, e
    of DdotX:
      bug "nodekind should have been eliminated in desugar.nim"
    of EnvpX:
      bug "envp should have been eliminated in lambdalifting.nim"
    of DefaultobjX, DefaulttupX, DefaultdistinctX, BracketX, CurlyX, TupX:
      bug "nodekind should have been eliminated in sem.nim"
    of PragmaxX, CurlyatX, TabconstrX, DoX, FailedX, Delay0X, SuspendX:
      trSons c, n, e
    of KvX:
      copyInto c.dest, n:
        takeTree c.dest, n
        tr c, n, e
        if n.hasMore:
          takeTree c.dest, n
    of NoExpr:
      let k = n.stmtKind
      case k
      of RetS:
        trReturn c, n
      of AsgnS:
        trAsgn c, n
      of LocalDecls:
        trLocal c, n, k
      of ProcS, FuncS, ConverterS, MethodS:
        trProcDecl c, n
      of ScopeS:
        c.typeCache.openScope()
        trStmts c, n
        c.typeCache.closeScope()
      of StmtsS:
        trStmts c, n
      of BreakS, ContinueS, LabS, JmpS, MacroS, TemplateS:
        # Macros are compiled into out-of-process plugins by `nimony`
        # itself; templates are expanded at call-sites. Neither has a
        # body that participates in the regular lowering pipeline, so
        # pass the decl through verbatim.
        takeTree c.dest, n
      of IteratorS:
        # iterinliner passes only `.closure` and `.passive` iterators through
        # to hexer. Their bodies need duplifier's hook injection on every
        # asgn (especially the synthesized `result = v` at each yield).
        # Inline iters that slip through should be passed verbatim.
        var probe = n
        let routine = asRoutine(probe, SkipExclBody)
        if hasPragma(routine.pragmas, ClosureP) or hasPragma(routine.pragmas, PassiveP):
          trProcDecl c, n
        else:
          takeTree c.dest, n
      of CoroforS:
        trCoroFor c, n
      of TryS:
        trTry c, n
      of CaseS:
        trBranches c, n
      else:
        case n.finalIrKind
        of IteV:
          trBranches c, n
        of LoopV:
          forgetMentions c, n # the back-edge
          trLoop c, n, nodestroy = false
        else:
          trSons c, n, WantNonOwner

proc trCoroFor(c: var Context; n: var Cursor) =
  ## The iter call is consumed by cps.nim's trCoroFor (rewritten to the
  ## init wrapper call). Don't =dup/extract it here. Just descend into the
  ## body.
  forgetMentions c, n # the body runs once per iteration
  takeInto c.dest, n: # corofor tag
    takeTree c.dest, n # iter call verbatim
    tr c, n, WantNonOwner # body

proc trBranches(c: var Context; n: var Cursor) =
  ## `(ite cond then else)` and `(case sel (of ...)* (else ...)?)`: no arm
  ## runs after another, so each starts from the state after `cond`/`sel`.
  ## `trStmts` forgets what any arm mentions once the whole statement is done.
  takeInto c.dest, n:
    let cond = n
    tr c, n, WantNonOwner
    forgetMentions c, cond
    let before = c.unassigned
    while n.hasMore:
      c.unassigned = before
      tr c, n, WantNonOwner

proc trTry(c: var Context; n: var Cursor) =
  # copy the `E as e` declaration verbatim: `trLocal` would append
  # `=wasMoved(e)` as a sibling, breaking `(except)`'s arity (#2099)
  takeInto c.dest, n:
    let body = n
    tr c, n, WantNonOwner # try body
    forgetMentions c, body # a handler runs after any part of it
    while n.substructureKind == ExceptU:
      takeInto c.dest, n:
        if n.stmtKind == LetS:
          let r = asLocal(n)
          c.typeCache.registerLocal(r.name.symId, r.kind, r.typ)
        takeTree c.dest, n # `E as e`
        tr c, n, WantNonOwner
    if n.substructureKind == FinU:
      takeInto c.dest, n:
        tr c, n, WantNonOwner

proc readableHookname(fn: SymId): string =
  result = pool.symBasename(fn)
  if result.len > 2 and result[0] == '=' and result[1] in {'a'..'z'}:
    var i = 2
    while i < result.len and result[i] != '_':
      inc i
    setLen result, i

type
  ErrorScan = object
    r: Reporter
    inferred: seq[(SymId, Cursor)] ## generic instances and derived hooks
    errors: HashSet[SymId] ## the `inferred` routines that became `.error`

proc isErrorRoutine(s: ErrorScan; fn: SymId): bool =
  if fn in s.errors:
    result = true
  else:
    let res = tryLoadSym(fn)
    result = res.status == LacksNothing and res.decl.symKind.isRoutine and
      hasPragma(asRoutine(res.decl).pragmas, ErrorP)

proc callsErrorRoutine(s: ErrorScan; n: var Cursor): bool =
  ## Scans the tree at `n`, advancing past it.
  result = false
  if n.kind == TagLit:
    if n.exprKind in CallKinds:
      let fn = n.childCursor
      if fn.isSymbol and isErrorRoutine(s, fn.symId):
        result = true
    n.loopInto:
      if callsErrorRoutine(s, n): result = true
  else:
    inc n

proc isInferred(r: Routine): bool =
  ## A generic instance exists for every instantiation of the generic, used or
  ## not -- seq's `=dup` for a `T` that cannot be copied -- and a derived hook
  ## for every type that needs one: an `.error` call in either does not report
  ## but makes the routine itself `.error`, reported where it is called.
  result = r.typevars.typeKind == InvokeT or hasPragma(r.pragmas, LiftedP)

proc collectInferred(s: var ErrorScan; n: Cursor) =
  var n = n
  n.loopInto:
    if isRoutine(symKind n):
      let routine = asRoutine(n, SkipInclBody)
      if routine.name.isSymbolDef and routine.body.isTagLit and isInferred(routine):
        s.inferred.add (routine.name.symId, routine.body)
    skip n

proc inferErrors(s: var ErrorScan) =
  var changed = true
  while changed:
    changed = false
    for i in 0 ..< s.inferred.len:
      let fn = s.inferred[i][0]
      if fn notin s.errors:
        var body = s.inferred[i][1]
        if callsErrorRoutine(s, body):
          s.errors.incl fn
          changed = true

proc checkForErrorRoutine(s: var ErrorScan; fn: SymId; info: NifLineInfo): int =
  result = 0
  if isErrorRoutine(s, fn):
    let res = tryLoadSym(fn)
    let fnName = readableHookname(fn)
    var m = "'" & fnName & "' is not available"
    if res.status == LacksNothing:
      # `{.error: "message".}` says itself why the routine is not available
      # (an overload that catches the calls the others reject: its first
      # parameter is what the call got wrong)
      let msg = extractPragma(asRoutine(res.decl).pragmas, ErrorP)
      let custom = not cursorIsNil(msg) and msg.kind == StrLit
      if custom:
        m = pool.strings[msg.strId]
      var arg = asRoutine(res.decl).params
      if arg.substructureKind == ParamsU:
        arg = sub(arg)  # throwaway copy; bounds the peek under vpr
        if arg.hasMore:
          let param = asLocal(arg)
          m.add((if custom: " (got <" else: " for type <") & typeToString(param.typ) &
                (if custom: ">)" else: ">"))
    try:
      s.r.error infoToStr(info), m
    except:
      quit 1
    inc result

proc checkForMoveTypesImpl(n: var Cursor; s: var ErrorScan): int =
  ## Scans the single tree/token at `n` for `.error` hook calls, advancing
  ## past it.
  result = 0
  case n.kind
  of TagLit:
    if isRoutine(symKind n):
      var probe = n
      if isInferred(asRoutine(probe)):
        skip n
        return
    let ek = n.exprKind
    if ek == ErrX:
      let info = n.info
      n.into:
        skip n
        while n.isDotToken: inc n
        if n.isStringLit:
          try:
            s.r.error infoToStr(info), pool.strings[n.strId]
          except:
            quit 1
          inc result
          inc n
        while n.hasMore:
          result += checkForMoveTypesImpl(n, s)
    else:
      if ek in CallKinds:
        let fn = n.childCursor
        if fn.isSymbol:
          result += checkForErrorRoutine(s, fn.symId, n.info)
      n.loopInto:
        result += checkForMoveTypesImpl(n, s)
  else:
    inc n

proc checkForMoveTypes(c: var Context; n: Cursor): int =
  var s = ErrorScan(r: Reporter(verbosity: 2, noColors: not useColors()))
  collectInferred(s, n)
  # the hooks lifted in this pass are a sequence of routines, not one tree:
  var hooks = createTokenBuf(c.lifter.dest.len + 2)
  hooks.addParLe StmtsS, NoLineInfo
  for i in 0 ..< c.lifter.dest.len: hooks.add c.lifter.dest[i]
  hooks.addParRi()
  collectInferred(s, beginRead(hooks))
  inferErrors(s)
  var n = n
  result = checkForMoveTypesImpl(n, s)

proc injectDups*(pass: var Pass; lifter: ref LiftingCtx) =
  var n = pass.n  # Extract cursor locally
  var c = Context(lifter: lifter, typeCache: createTypeCache(pass.bits, keepOwned = true),
    dest: move(pass.dest), source: addr pass.buf, moduleSuffix: pass.moduleSuffix,
    hoisted: createTokenBuf(16), mover: MoverContext(),
    callTemps: initTable[SymId, Cursor]())
  c.routine = n
  c.typeCache.openScope()
  tr(c, n, WantNonOwner)
  genMissingHooks lifter[]

  var ndest = beginRead(c.dest)
  let errorCount = checkForMoveTypes(c, ndest)
  c.typeCache.closeScope()

  if errorCount > 0:
    quit 1

  pass.dest = ensureMove(c.dest)
