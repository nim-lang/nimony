# removes abstractions like set ops and ref object constructors

when defined(nimony):
  {.feature: "untyped".}
  {.feature: "lenientnils".}
else:
  {.pragma: untyped.}

import std / [assertions, tables, hashes, sets, syncio]
include ".." / lib / nifprelude
include ".." / lib / compat2
import ".." / nimony / [nimony_model, decls, programs, typenav, typeprops, sizeof, expreval, xints, builtintypes, langmodes, renderer, reporters, typekeys]
import hexer_context, passes, closuretypes, lifter
import ".." / finalir / finalir_model
include ".." / nimony / nif_annotations

type
  ArrayLitUse = object
    ## The array literal of an `x in [a, b, c]`, see `matchArrayLit`.
    elems: seq[TokenBuf]
    cmp: TokenBuf  ## the comparison `find` performs for this element type
    elemParam: SymId ## `find`'s `elem` parameter: stands for `x` in `cmp`

  Context = object
    counter: int
    typeCache: TypeCache
    thisModuleSuffix: string
    tempUseBufStack: seq[TokenBuf]
    activeChecks: set[CheckMode]
    pending: TokenBuf
    constDecls: TokenBuf
      ## module-level `const`s minted for set literals; emitted before the
      ## module body so the C backend sees them declared before their uses
    bits: int  ## target `int` width, handed to the const evaluator
    pre: TokenBuf
      ## Statements to run before the current statement; `trStmt` splices
      ## them in. Nothing lowers this pass's output again, so expansions
      ## use this instead of `(expr …)` and spell control flow as Final IR.
    lifter: ref LiftingCtx
      ## only asked whether a type has a `=destroy` (`delayWrapper`)
    delayWrappers: Table[SymId, SymId]
    enumToStrProcs: Table[SymId, SymId] ## enum type -> its `$`, one per module
      ## callee -> its `delay` wrapper, one per callee and module
    zeroArrays: Table[SymId, Cursor]
      ## xelim temp -> its array type, for a temp holding a zero
      ## `default(array)`; every use becomes `(aconstr T)`. Per routine.
    arrayLits: Table[SymId, ArrayLitUse]
      ## xelim temp -> the array literal behind it, for a temp whose only use
      ## is a `contains` call that `trArrayContains` expands

proc freshLabel(c: var Context): SymId =
  result = pool.symId("`desugarL." & $c.counter)
  inc c.counter

proc openLoop(c: var Context; dest: var TokenBuf; info: NifLineInfo): SymId =
  ## `while <cond>: <body>`: `openLoop`, `<cond>`, `openLoopBody`, `<body>`,
  ## `closeLoop`. Returns the exit label for `emitBreak`.
  result = freshLabel(c)
  dest.addParLe LoopV, info
  dest.addParLe ScopeS, info
  dest.addParLe IteV, info

proc openLoopBody(dest: var TokenBuf; info: NifLineInfo) =
  dest.addParLe StmtsS, info

proc emitBreak(dest: var TokenBuf; exitLab: SymId; info: NifLineInfo) =
  copyIntoKind dest, JmpS, info:
    dest.addSymUse exitLab, info

proc closeLoop(dest: var TokenBuf; exitLab: SymId; info: NifLineInfo) =
  dest.addParRi() # body
  copyIntoKind dest, StmtsS, info:
    emitBreak dest, exitLab, info
  dest.addParRi() # ite
  copyIntoKind dest, ContinueV, info:
    dest.addDotToken()
  dest.addParRi() # scope
  dest.addParRi() # loop
  copyIntoKind dest, LabS, info:
    dest.addSymDef exitLab, info

proc openIf(dest: var TokenBuf; info: NifLineInfo) =
  ## `if <cond>: <body>`: `openIf`, `<cond>`, `openIfBody`, `<body>`, `closeIf`.
  dest.addParLe IteV, info

proc openIfBody(dest: var TokenBuf; info: NifLineInfo) =
  dest.addParLe StmtsS, info

proc closeIf(dest: var TokenBuf) =
  dest.addParRi() # body
  dest.addDotToken() # no else
  dest.addParRi() # ite

proc emitValue(c: var Context; dest: var TokenBuf; pre, val: var TokenBuf) =
  ## An expansion's result: the statements it needs first, and its value.
  c.pre.add pre
  dest.add val

proc declareTemp(c: var Context; dest: var TokenBuf; typ: Cursor; info: NifLineInfo): SymId =
  let s = "`desugar." & $c.counter
  inc c.counter
  result = pool.symId(s)
  dest.addParLe("var", info)
  dest.addSymDef result, info
  dest.addDotToken() # export, pragmas
  dest.addDotToken()
  copyTree dest, typ # type

proc tr(c: var Context; dest: var TokenBuf; n: var Cursor; isTopScope = false)
  {.ensuresNif: addedAny(dest).}

proc trSons(c: var Context; dest: var TokenBuf; n: var Cursor; isTopScope = false) =
  if n.substructureKind == KvU:
    takeInto dest, n:
      dest.takeTree n # key
      while n.hasMore:
        tr(c, dest, n, isTopScope)
  elif n.exprKind in {DotX, DdotX}:
    takeInto dest, n:
      tr(c, dest, n, isTopScope)
      while n.hasMore:
        dest.takeTree n
  else:
    copyInto dest, n:
      while n.hasMore:
        tr(c, dest, n, isTopScope)

proc isZeroDefault(t: Cursor): bool =
  ## Is `default(t)` all zero bits? Decided by the type alone, so it only
  ## admits types whose `default` the user does not overload: an object,
  ## tuple or distinct type can bring its own, and a field default (`x = 5`)
  ## or an RTTI slot is not zero either. Those keep the call.
  let impl = toTypeImpl(t)
  let k = impl.typeKind
  if k in {IntT, UIntT, FloatT, CharT, BoolT, PtrT, RefT, PointerT, CstringT,
           NiltT, SetT} + RoutineTypes:
    result = true
  elif k in {EnumT, HoleyEnumT, AnumT}:
    result = enumBounds(impl).lo == createXint(0'i64)
  elif k == RangetypeT:
    var lo = impl
    inc lo # tag
    skip lo # base type
    result = (lo.kind == IntLit and lo.intVal == 0) or
             (lo.kind == UIntLit and lo.uintVal == 0'u64)
  elif k == ArrayT:
    result = isZeroDefault(impl.childCursor)
  else:
    result = false

proc zeroArrayDefault(local: Local): bool =
  ## `(let :tmp . (pragmas (inline)) T (call default T))` where `default` is
  ## `system`'s `.semantics: "arrayDefault"` and the elements default to zero.
  ## The `inline` pragma is xelim's: the temp is its own, written once and
  ## only read, so its uses can each be the value itself.
  if not hasPragma(local.pragmas, InlineP): return false
  var call = local.val
  if call.kind != TagLit or call.exprKind notin CallKinds: return false
  inc call
  if call.kind != Symbol: return false
  let res = tryLoadSym(call.symId)
  result = res.status == LacksNothing and isRoutine(res.decl.symKind) and
    hasPragmaOfValue(asRoutine(res.decl).pragmas, SemanticsP, "arrayDefault") and
    isZeroDefault(local.typ)

# ---------------------------------------------------------------------
# nimony#3746: `x in [a, b, c]` is `x == a or x == b or x == c`. It arrives as
#
#   (let :tmp . (pragmas (inline)) openArray (hcall toOpenArray (aconstr T a b c)))
#   ... (call contains tmp x) ...
#
# `matchArrayLit` drops the `let` and remembers the elements; `trArrayContains`
# expands the call. The literal is evaluated before `x`, so an element that
# something in between could change is bound to a temp where the array was.
# ---------------------------------------------------------------------

const
  MaxArrayLitElems = 32
    ## a longer literal keeps the array and the loop over it

proc isStable(c: var Context; n: Cursor): bool =
  ## Can `n` be evaluated later, and more than once, with the same outcome?
  case n.kind
  of IntLit, UIntLit, FloatLit, CharLit, StrLit:
    result = true
  of Symbol:
    case c.typeCache.fetchSymKind(n.symId)
    of LetY, GletY, ConstY, EfldY:
      result = true
    of ParamY:
      let typ = c.typeCache.lookupSymbol(n.symId)
      result = not cursorIsNil(typ) and typ.typeKind notin TypeModifiers
    else:
      result = false
  of TagLit:
    let k = n.exprKind
    if k in {TrueX, FalseX, NilX, SufX, InfX, NeginfX, NanX}:
      result = true
    elif k == DotX:
      result = isStable(c, n.childCursor)
    else:
      result = false
  else:
    result = false

proc isPath(n: Cursor): bool =
  ## A location reached without a call or a check. It may be read repeatedly
  ## as long as nothing else runs in between.
  var n = n
  while n.kind == TagLit and n.exprKind in {DotX, DdotX, DerefX, HderefX}:
    inc n
  result = n.kind == Symbol

proc countUses(n: Cursor; s: SymId): int =
  if n.kind == Symbol:
    result = ord(n.symId == s)
  elif n.kind == TagLit:
    result = 0
    var it = sub(n)
    while it.hasMore:
      result += countUses(it, s)
      skip it
  else:
    result = 0

proc isArrayContains(n: Cursor): bool =
  ## Is `n` a call of `system`'s `contains(openArray[T], T)`?
  result = false
  if n.kind == TagLit and n.exprKind in CallKinds:
    let fn = n.childCursor
    if fn.kind == Symbol:
      let res = tryLoadSym(fn.symId)
      result = res.status == LacksNothing and isRoutine(res.decl.symKind) and
        hasPragmaOfValue(asRoutine(res.decl).pragmas, SemanticsP, "arrayContains")

proc findArrayContains(n: Cursor; tmp: SymId): Cursor =
  ## The call `(call contains tmp x)` within `n`, or a nil cursor.
  result = default(Cursor)
  if n.kind == TagLit:
    var it = sub(n)
    if it.hasMore and n.exprKind in CallKinds:
      skip it # callee
      if it.hasMore and it.kind == Symbol and it.symId == tmp:
        if isArrayContains(n): result = n
        return
      it = sub(n)
    while it.hasMore and cursorIsNil(result):
      result = findArrayContains(it, tmp)
      skip it

proc findCall(n: Cursor): Cursor =
  ## The first call within `n`, or a nil cursor.
  result = default(Cursor)
  if n.kind == TagLit:
    if n.exprKind in CallKinds:
      result = n
    else:
      var it = sub(n)
      while it.hasMore and cursorIsNil(result):
        result = findCall(it)
        skip it

proc findComparison(n: Cursor; elem: SymId): Cursor =
  ## The comparison with `elem` in the body of `find`: an `(eq ...)` or a
  ## call of the `==` that the instantiation picked.
  result = default(Cursor)
  if n.kind == TagLit:
    if (n.exprKind == EqX or n.exprKind in CallKinds) and countUses(n, elem) > 0:
      result = n
    else:
      var it = sub(n)
      while it.hasMore and cursorIsNil(result):
        result = findComparison(it, elem)
        skip it

proc countElemReads(n: Cursor): int =
  ## How often does `find`'s comparison read `a[i]`, that is `(hderef tmp)`?
  result = 0
  if n.kind == TagLit:
    if n.exprKind == HderefX and n.childCursor.kind == Symbol:
      result = 1
    else:
      var it = sub(n)
      while it.hasMore:
        result += countElemReads(it)
        skip it

proc loadComparison(contains: Cursor; dest: var ArrayLitUse): bool =
  ## Which `==` applies was decided when `find` was instantiated, so it is
  ## taken from there: `contains` is `find(a, elem) >= 0`.
  result = false
  let outer = tryLoadSym(contains.childCursor.symId)
  let call = findCall(asRoutine(outer.decl, SkipInclBody).body)
  if not cursorIsNil(call) and call.childCursor.kind == Symbol:
    let res = tryLoadSym(call.childCursor.symId)
    if res.status == LacksNothing and isRoutine(res.decl.symKind):
      let find = asRoutine(res.decl, SkipInclBody)
      if find.params.substructureKind == ParamsU:
        var p = sub(find.params)
        if p.hasMore: skip p # the openArray
        if p.hasMore:
          let elem = asLocal(p).name.symId
          let cmp = findComparison(find.body, elem)
          if not cursorIsNil(cmp) and countUses(cmp, elem) == 1 and countElemReads(cmp) == 1:
            dest.elemParam = elem
            dest.cmp = createTokenBuf(16)
            dest.cmp.addSubtree cmp
            result = true

proc bindToLet(c: var Context; n: Cursor; typ: Cursor): TokenBuf =
  ## Evaluates `n` in front of the current statement; returns the temp's use.
  let info = n.info
  let tmp = pool.symId("`desugar." & $c.counter)
  inc c.counter
  var val = createTokenBuf(8)
  var it = n
  tr c, val, it
  copyIntoKind c.pre, LetS, info:
    c.pre.addSymDef tmp, info
    c.pre.addDotToken() # export
    c.pre.addDotToken() # pragmas
    c.pre.copyTree typ
    c.pre.add val
  c.typeCache.registerLocal(tmp, LetY, typ)
  result = createTokenBuf(1)
  result.addSymUse tmp, info

proc arrayLitOf(local: Local): Cursor =
  ## The `(aconstr ...)` of `(let :tmp . (pragmas (inline)) T (hcall
  ## toOpenArray (aconstr ...)))`, or a nil cursor.
  result = default(Cursor)
  if hasPragma(local.pragmas, InlineP) and local.val.kind == TagLit and
      local.val.exprKind == HcallX:
    var arg = sub(local.val)
    skip arg # the converter
    if arg.hasMore and arg.exprKind == AconstrX:
      result = arg

proc runsFirst(stmt, call: Cursor): bool =
  ## Is `call` the value that the statement `stmt` computes and stores?
  result = false
  if stmt.stmtKind in {LetS, VarS, AsgnS, RetS, DiscardS}:
    var it = sub(stmt)
    if stmt.stmtKind == AsgnS and it.kind != Symbol: return false
    while it.hasMore:
      result = it == call
      skip it

proc matchArrayLit(c: var Context; n: Cursor): bool =
  ## `n` is a `let`. If it binds the array literal of an `x in [a, b, c]`,
  ## record the literal for `trArrayContains`; the `let` is then not needed.
  result = false
  let local = asLocal(n)
  let lit = arrayLitOf(local)
  if cursorIsNil(lit): return false

  let tmp = local.name.symId
  var rest = n
  skip rest
  let next = rest
  var call = default(Cursor)
  var uses = 0
  while rest.hasMore and cursorIsNil(call) and uses == 0:
    call = findArrayContains(rest, tmp)
    uses += countUses(rest, tmp)
    skip rest
  if cursorIsNil(call): return false
  while rest.hasMore:
    uses += countUses(rest, tmp)
    skip rest
  if uses != 1: return false

  var elems = sub(lit)
  let elemType = elems.childCursor # of `(array T range)`
  skip elems
  let owning = hasDestroyHook(c.lifter[], elemType)
  let adjacent = runsFirst(next, call)

  var needle = sub(call)
  skip needle
  skip needle
  if owning and not (isStable(c, needle) or isPath(needle)): return false
  var count = 0
  var probe = elems
  while probe.hasMore:
    if owning and not (isStable(c, probe) or (adjacent and isPath(probe))): return false
    inc count
    skip probe
  if count == 0 or count > MaxArrayLitElems: return false

  var use = ArrayLitUse(elems: @[], cmp: createTokenBuf(0), elemParam: NoSymId)
  if loadComparison(call, use):
    while elems.hasMore:
      if isStable(c, elems) or (adjacent and isPath(elems)):
        var e = createTokenBuf(4)
        e.addSubtree elems
        use.elems.add e
      else:
        use.elems.add bindToLet(c, elems, elemType)
      skip elems
    c.arrayLits[tmp] = ensureMove use
    result = true

proc instantiateComparison(dest: var TokenBuf; cmp: Cursor; elemParam: SymId;
                           needle, elem: TokenBuf) =
  ## `cmp` with `needle` for `find`'s `elem` and `elem` for its `a[i]`.
  if cmp.kind == Symbol and cmp.symId == elemParam:
    dest.add needle
  elif cmp.kind == TagLit:
    if cmp.exprKind == HderefX and cmp.childCursor.kind == Symbol:
      dest.add elem
    else:
      var it = cmp
      copyInto dest, it:
        while it.hasMore:
          instantiateComparison dest, it, elemParam, needle, elem
          skip it
  else:
    dest.addSubtree cmp

proc trArrayContains(c: var Context; dest: var TokenBuf; n: var Cursor): bool =
  ## `(call contains tmp x)` for a `tmp` that `matchArrayLit` recorded.
  var arg = sub(n)
  skip arg # callee
  if not arg.hasMore or arg.kind != Symbol or not c.arrayLits.hasKey(arg.symId):
    return false
  let info = n.info
  var use = default(ArrayLitUse)
  discard c.arrayLits.pop(arg.symId, use)
  skip arg
  var needle = createTokenBuf(4)
  if isStable(c, arg) or isPath(arg):
    needle.addSubtree arg
  else:
    let find = asRoutine(tryLoadSym(n.childCursor.symId).decl)
    var p = sub(find.params)
    skip p
    needle = bindToLet(c, arg, asLocal(p).typ)
  skip n

  let last = use.elems.len - 1
  var vals: seq[TokenBuf] = @[]
  var pres: seq[TokenBuf] = @[]
  var isExpr = true # `eq`s that need no statements can form an `or`
  for i in 0..last:
    var raw = createTokenBuf(16)
    instantiateComparison raw, cursorAt(use.cmp, 0), use.elemParam, needle, use.elems[i]
    var stmts = createTokenBuf(0)
    var val = createTokenBuf(16)
    swap stmts, c.pre
    var r = beginRead(raw)
    if r.exprKind != EqX: isExpr = false
    tr c, val, r
    swap stmts, c.pre
    if stmts.len > 0: isExpr = false
    vals.add val
    pres.add stmts

  if isExpr:
    for i in 0..<last:
      dest.addParLe OrX, info
      dest.add vals[i]
    dest.add vals[last]
    for i in 0..<last: dest.addParRi()
  else:
    #   var t = x == a
    #   if not t:
    #     t = x == b
    #     if not t: t = x == c
    var stmts = createTokenBuf(32)
    stmts.add pres[0]
    let boolType = c.typeCache.builtins.boolType
    let t = declareTemp(c, stmts, boolType, info)
    stmts.add vals[0]
    stmts.addParRi()
    for i in 1..last:
      openIf stmts, info
      copyIntoKind stmts, NotX, info:
        stmts.addSymUse t, info
      openIfBody stmts, info
      stmts.add pres[i]
      copyIntoKind stmts, AsgnS, info:
        stmts.addSymUse t, info
        stmts.add vals[i]
    for i in 1..last: closeIf stmts
    c.pre.add stmts
    dest.addSymUse t, info
  result = true

proc trLocal(c: var Context; dest: var TokenBuf; n: var Cursor) =
  let kind = n.symKind
  if kind == LetY:
    let local = asLocal(n)
    if zeroArrayDefault(local):
      # nimony#2846: `Node()` with a huge array field bound the array to this
      # temp and copied it into the heap object, overflowing the stack. The
      # temp goes away and its uses read `(aconstr T)`, the all-zero array,
      # which the back ends fill in place. This runs before the duplifier,
      # destroyer and cps, so no hook, `=destroy` or frame slot ever names it.
      c.zeroArrays[local.name.symId] = local.typ
      dest.addParLe StmtsS, n.info
      dest.addParRi()
      skip n
      return
    if matchArrayLit(c, n):
      dest.addParLe StmtsS, n.info
      dest.addParRi()
      skip n
      return
  # Any other declaration of the name ends the substitution: an inlined
  # body can declare a local of the same name.
  let name = n.childCursor
  if name.kind == SymbolDef:
    c.zeroArrays.del name.symId
  copyInto dest, n:
    c.typeCache.takeLocalHeader(dest, n, kind)
    tr(c, dest, n)

proc trStmt(c: var Context; dest: var TokenBuf; n: var Cursor; isTopScope = false) =
  ## One statement, preceded by whatever its translation put in `pre`. The
  ## enclosing statement's `pre` is parked across the descent.
  var outer = createTokenBuf(0)
  swap outer, c.pre
  let start = dest.len
  tr(c, dest, n, isTopScope)
  if c.pre.len > 0:
    dest.insert(c.pre, start)
  swap outer, c.pre

proc trStmtList(c: var Context; dest: var TokenBuf; n: var Cursor; isTopScope = false) =
  copyInto dest, n:
    while n.hasMore:
      trStmt(c, dest, n, isTopScope)

proc trProcBody(c: var Context; dest: var TokenBuf; n: var Cursor) =
  n.into:
    while n.hasMore:
      trStmt(c, dest, n)

proc trRoutineHeader(c: var Context; dest: var TokenBuf; decl: Cursor; n: var Cursor; pragmas: var Cursor): bool =
  # returns false if the routine is generic
  result = true # assume it is concrete
  let sym = n.symId
  for i in 0..<BodyPos:
    if i == ParamsPos:
      c.typeCache.registerParams(sym, decl, n)
    elif i == TypevarsPos:
      result = n.substructureKind != TypevarsU
    elif i == ProcPragmasPos:
      pragmas = n
    takeTree dest, n

proc emitRequiresGuard(c: var Context; dest: var TokenBuf; cond: Cursor;
                      msg: string; info: NifLineInfo) =
  openIf dest, info
  dest.copyIntoKind NotX, info:
    var n = cond
    tr(c, dest, n)
  openIfBody dest, info
  dest.copyIntoKind CallS, info:
    dest.addSymUse pool.symId("panic.0." & SystemModuleSuffix), info
    dest.addStrLit msg, info
  closeIf dest

proc emitRequires(c: var Context; dest: var TokenBuf; cond: Cursor;
                  where: string; info: NifLineInfo) =
  ## `.requires: a and b` becomes two guards, not one guard on a conjunction.
  ##
  ## `panic` does not return, so `if not a: panic` followed by `if not b: panic`
  ## is exactly equivalent — but it costs a compare and a branch each, where the
  ## conjunction costs a *materialized boolean*: the short-circuit lowering
  ## builds `x` in a diamond (`setle`, `and 1`, `jmp`, `mov 0`) and then
  ## re-tests it (`cmp x, 0; jne`). Measured on the x64 back end that is 11
  ## instructions on the fast path against gcc's 2, and it is on the fast path
  ## of every `seq[int]` index check — the single biggest item in the 44 % of
  ## the hot loop these checks cost
  ## ([[destination_measured_bounds_checks_not_inlining]]).
  ##
  ## Splitting also lets the redundant-guard pass (`shoggoth/bce`) match the
  ## conjuncts independently, which one opaque bool temp never allowed.
  if cond.exprKind == AndX:
    var a = cond
    inc a
    var b = a
    skip b
    emitRequires(c, dest, a, where, info)
    emitRequires(c, dest, b, where, info)
  else:
    # Each half reports only the half that failed, which is strictly better
    # diagnostics than naming the whole conjunction.
    emitRequiresGuard(c, dest, cond,
                      where & ": " & asNimCode(cond) & " [AssertionDefect]\n", info)

proc trRequires(c: var Context; dest: var TokenBuf; pragmas: Cursor) =
  if not cursorIsNil(pragmas) and BoundCheck in c.activeChecks:
    let req = extractPragma(pragmas, RequiresP)
    if not cursorIsNil(req):
      let info = req.info
      emitRequires(c, dest, req, infoToStr(pragmas.info), info)

proc isCoroutine(n: Cursor): bool =
  ## Does this `(iterator …)` decl survive as a real routine? `.closure` and
  ## `.passive` become state machines (`coro_transform`); everything else is
  ## inlined away by `elimForLoops` before this pass. The test mirrors the one
  ## `transformCoroutineDecl` makes.
  let r = asRoutine(n)
  result = r.kind == IteratorY and
           (hasPragma(r.pragmas, ClosureP) or hasPragma(r.pragmas, PassiveP))

proc trAsmBody(dest: var TokenBuf; n: var Cursor) =
  ## An `{.assembler.}` body is taken verbatim except for `p.f`, whose
  ## `ddot` is a front-end node: it becomes `(dot (deref p) f)` like elsewhere.
  if n.isTagLit:
    if n.exprKind == DdotX:
      dest.addParLe("dot", n.info)
      dest.addParLe("deref", n.info)
      n.into:
        trAsmBody dest, n
        dest.addParRi() # deref
        takeTree dest, n # field
        takeTree dest, n # inheritance depth
        if n.isStringLit:
          skip n # access-token marker
        dest.addParRi(n.endInfo)
    else:
      takeInto dest, n:
        while n.hasMore:
          trAsmBody dest, n
  else:
    takeTree dest, n

proc trProc(c: var Context; dest: var TokenBuf; n: var Cursor) =
  c.typeCache.openScope()
  let decl = n
  # xelim's temp names are unique within a routine only: another routine's
  # `x.N` is a different local, so its uses must not become `(aconstr T)`.
  var outerZeroArrays = initTable[SymId, Cursor]()
  swap outerZeroArrays, c.zeroArrays
  copyInto dest, n:
    var pragmas = default(Cursor)
    let isConcrete = c.trRoutineHeader(dest, decl, n, pragmas)
    # An `{.assembler.}` body is machine code, passed through verbatim (its
    # `while true`/`break` are the back end's, not lowered constructs).
    let isAsm = hasPragma(asRoutine(decl, SkipExclBody).pragmas, AssemblerP)
    if isConcrete and n.stmtKind == StmtsS and not isAsm:
      dest.addParLe(n.cursorTagId, n.info) # (stmts)
      # the guards are statements of the body: what they need first goes in
      # front of them, not in front of the routine
      var outer = createTokenBuf(0)
      swap outer, c.pre
      let guardStart = dest.len
      trRequires(c, dest, pragmas)
      if c.pre.len > 0:
        dest.insert(c.pre, guardStart)
      swap outer, c.pre
      trProcBody(c, dest, n)
      dest.addParRi()
    elif isAsm:
      trAsmBody dest, n
    else:
      takeTree dest, n
  swap outerZeroArrays, c.zeroArrays
  c.typeCache.closeScope()

proc addUIntType(buf: var TokenBuf; bits: int; info: NifLineInfo) =
  buf.addParLe("u", info)
  buf.addIntLit(bits, info)
  buf.addParRi()

proc addIntType(buf: var TokenBuf; bits: int; info: NifLineInfo) =
  buf.addParLe("i", info)
  buf.addIntLit(bits, info)
  buf.addParRi()

proc addSetType(buf: var TokenBuf; size: int; info: NifLineInfo) =
  case size
  of 1, 2, 4, 8:
    buf.addUIntType(size * 8, info)
  else:
    buf.addParLe("array", info)
    buf.addUIntType(8, info)
    buf.addIntLit(size, info)
    buf.addParRi()

proc trSetType(c: var Context; dest: var TokenBuf; n: var Cursor) =
  let info = n.info
  n.into:
    let sizeOrig = bitsetSizeInBytes(n)
    var err = false
    let size = asSigned(sizeOrig, err)
    if err:
      error "invalid set element type: ", n
    else:
      addSetType dest, int size, info
    skip n

proc liftTemp(c: var Context; dest: var TokenBuf; n: Cursor; typ: Cursor; info: NifLineInfo): Cursor =
  let tmp = declareTemp(c, dest, typ, n.info)
  dest.addSubtree n
  dest.addParRi()
  c.tempUseBufStack.add createTokenBuf(4)
  c.tempUseBufStack[^1].addSymUse(tmp, n.info)
  result = beginRead(c.tempUseBufStack[^1])

proc liftTempAddr(c: var Context; dest: var TokenBuf; n: Cursor; typ: Cursor; info: NifLineInfo): Cursor =
  var ptrTypeBuf = createTokenBuf(8)
  copyIntoKind ptrTypeBuf, PtrT, typ.info:
    ptrTypeBuf.addSubtree typ
  let ptrType = beginRead(ptrTypeBuf)
  let tmp = declareTemp(c, dest, ptrType, n.info)
  copyIntoKind dest, AddrX, n.info:
    dest.addSubtree n
  dest.addParRi()
  c.tempUseBufStack.add createTokenBuf(4)
  copyIntoKind c.tempUseBufStack[^1], DerefX, n.info:
    c.tempUseBufStack[^1].addSymUse(tmp, n.info)
  result = beginRead(c.tempUseBufStack[^1])

template addTypedOp(dest: var TokenBuf; kind: ExprKind|StmtKind; typ: Cursor; info: NifLineInfo; body: typed) {.untyped.} =
  copyIntoKind dest, kind, info:
    dest.addSubtree typ
    body

template addUIntTypedOp(dest: var TokenBuf; kind: ExprKind|StmtKind; bits: int; info: NifLineInfo; body: typed) {.untyped.} =
  copyIntoKind dest, kind, info:
    dest.addUIntType(bits, info)
    body

template addIntTypedOp(dest: var TokenBuf; kind: ExprKind|StmtKind; bits: int; info: NifLineInfo; body: typed) {.untyped.} =
  copyIntoKind dest, kind, info:
    dest.addIntType(bits, info)
    body

proc openRange(c: var Context; dest: var TokenBuf; i: Cursor; bound: int;
               info: NifLineInfo): SymId =
  ## `while i < bound:` — the body follows, then `closeRange`.
  result = openLoop(c, dest, info)
  addIntTypedOp dest, LtX, -1, info:
    dest.addSubtree i
    dest.addIntLit(bound, info)
  openLoopBody dest, info

proc closeRange(c: var Context; dest: var TokenBuf; i: Cursor; exitLab: SymId;
                info: NifLineInfo) =
  copyIntoKind dest, AsgnS, info:
    dest.addSubtree i
    addIntTypedOp dest, AddX, -1, info:
      dest.addSubtree i
      dest.addIntLit(1, info)
  closeLoop dest, exitLab, info

proc arrayToPointer(dest: var TokenBuf; arr: Cursor; info: NifLineInfo) =
  copyIntoKind dest, AddrX, info:
    copyIntoKind dest, ArratX, info:
      dest.addSubtree arr
      dest.addIntLit(0, info)

proc setOffset(elemTyp: Cursor): int64 =
  var err = false
  result = asSigned(bitsetOffset(elemTyp), err)
  assert not err

template addSetBit(dest: var TokenBuf; offset: int64; info: NifLineInfo; elem: typed) {.untyped.} =
  ## The bit of a set element as a `uint`: `elem - offset` (see `bitsetOffset`).
  ## A negative `elem` is widened to `int` first: the cast zero-extends.
  if offset == 0:
    addUIntTypedOp dest, CastX, -1, info, elem
  else:
    addUIntTypedOp dest, SubX, -1, info:
      addUIntTypedOp dest, CastX, -1, info:
        addIntTypedOp dest, ConvX, -1, info, elem
      dest.addUIntLit(cast[uint64](offset), info)

proc genSetElem(c: var Context; dest: var TokenBuf; n: var Cursor; offset: int64) =
  let info = n.info
  addSetBit dest, offset, info, tr(c, dest, n)

proc isConstSym(n: Cursor): bool =
  ## Does `n` name a `const`? Such a symbol survives any side effect the other
  ## operand of a set op might have, so it never needs to be snapshotted.
  result = false
  if n.kind == Symbol:
    let res = tryLoadSym(n.symId)
    if res.status == LacksNothing:
      result = asLocal(res.decl).kind == ConstY

func isLiteralSet(n: Cursor): bool =
  ## Is `n` the `(aconstr <type> <lit>...)` that `genSetConstr` emits for a set
  ## literal whose elements were all known at compile time?
  result = false
  if n.kind == TagLit and n.exprKind == AconstrX:
    var it = n
    it = sub(it)  # throwaway copy; bounds the walk under vpr
    skip it       # the type
    result = true
    while it.hasMore:
      if it.kind notin {IntLit, UIntLit, CharLit}:
        return false
      inc it

proc hoistConstSet(c: var Context; n: Cursor; info: NifLineInfo): SymId =
  ## Turn a constant set literal into a module-level `const` and return its
  ## symbol. Left inline the literal is bound to a local, so every evaluation of
  ## the enclosing set op rebuilds all of its bytes on the stack — 32 stores for
  ## a `set[char]` — only to read a single one of them back.
  # `<name>.<disambiguator>.<module-suffix>`, the shape nif-spec.md gives every
  # global symbol — same as `lengcgen`'s `Dl.<lib>.<n>.<main>`. Spelling the
  # suffix out is not optional just because the writer elides it again for the
  # module that owns the symbol: a reader expands a trailing-dot name with the
  # suffix of the file it itself is reading, so the elided form is only ever a
  # serialization of a name that was complete in the pool. Interning the elided
  # form instead would collide with any other module's `setlit.0.` that a later
  # `tryLoadSym` pulls into the same pool.
  let s = "`setlit." & $c.counter & "." & c.thisModuleSuffix
  inc c.counter
  result = pool.symId(s)
  var typ = n
  typ = sub(typ)  # throwaway copy; bounds the peek under vpr
  c.constDecls.addParLe("const", info)
  c.constDecls.addSymDef result, info
  c.constDecls.addDotToken() # export
  c.constDecls.addDotToken() # pragmas
  c.constDecls.addSubtree typ
  c.constDecls.addSubtree n
  c.constDecls.addParRi()

proc genSetOp(c: var Context; dest: var TokenBuf; n: var Cursor) =
  let info = n.info
  let kind = n.exprKind
  let opStart = n
  n = sub(n)
  let typ = n
  if typ.typeKind != SetT:
    error "expected set type for set op", n
  var baseType = typ
  inc baseType
  var argsBuf = createTokenBuf(16)
  swap dest, argsBuf
  let typeStart = dest.len
  trSetType(c, dest, n)
  let aStart = dest.len
  tr(c, dest, n)
  let bStart = dest.len
  if kind == InsetX:
    genSetElem(c, dest, n, setOffset(baseType))
  else:
    tr(c, dest, n)
  swap dest, argsBuf
  n = opStart; skip n
  let cType = cursorAt(argsBuf, typeStart)
  let aOrig = cursorAt(argsBuf, aStart)
  let bOrig = cursorAt(argsBuf, bStart)
  # `b` is a scalar, but `a` is a whole set, so lifting it copies every byte —
  # 32 of them for a `set[char]`, which the expansion below then reads at a
  # single index. A constant set needs no copy at all: it cannot change under
  # `b`'s evaluation and re-reading it is free, so keep it in read-only data,
  # hoisting a bare literal to a `const` to get it there.
  let aIsConst = isConstSym(aOrig) or isLiteralSet(aOrig)
  let liftB = needsTemp(bOrig) or (needsTemp(aOrig) and not aIsConst)
  let liftA = not aIsConst and (needsTemp(aOrig) or needsTemp(bOrig))
  let useTemp = liftA or liftB
  let oldBufStackLen = c.tempUseBufStack.len
  var a: Cursor
  var b = bOrig
  if aIsConst and isLiteralSet(aOrig):
    let s = hoistConstSet(c, aOrig, info)
    c.tempUseBufStack.add createTokenBuf(4)
    c.tempUseBufStack[^1].addSymUse(s, info)
    a = beginRead(c.tempUseBufStack[^1])
  else:
    a = aOrig
  # `pre`: what has to run first; `val`: the value (see `emitValue`).
  var pre = createTokenBuf(16)
  var val = createTokenBuf(16)
  if useTemp:
    # lift both so (n, (n = 123; n)) works
    if liftA:
      a = liftTemp(c, pre, aOrig, typ, info)
    if liftB:
      b = liftTemp(c, pre, bOrig, if kind == InsetX: c.typeCache.builtins.uintType else: typ, info)
  var err = false
  let size = int asSigned(bitsetSizeInBytes(baseType), err)
  assert not err
  case size
  of 1, 2, 4, 8:
    case kind
    of LtsetX:
      copyIntoKind val, AndX, info:
        addTypedOp val, EqX, cType, info:
          addTypedOp val, BitandX, cType, info:
            val.addSubtree a
            addTypedOp val, BitnotX, cType, info:
              val.addSubtree b
          val.addIntLit(0, info)
        addTypedOp val, NeqX, cType, info:
          val.addSubtree a
          val.addSubtree b
    of LesetX:
      addTypedOp val, EqX, cType, info:
        addTypedOp val, BitandX, cType, info:
          val.addSubtree a
          addTypedOp val, BitnotX, cType, info:
            val.addSubtree b
        val.addIntLit(0, info)
    of EqsetX:
      addTypedOp val, EqX, cType, info:
        val.addSubtree a
        val.addSubtree b
    of MulsetX:
      addTypedOp val, BitandX, cType, info:
        val.addSubtree a
        val.addSubtree b
    of PlussetX:
      addTypedOp val, BitorX, cType, info:
        val.addSubtree a
        val.addSubtree b
    of MinussetX:
      addTypedOp val, BitandX, cType, info:
        val.addSubtree a
        addTypedOp val, BitnotX, cType, info:
          val.addSubtree b
    of XorsetX:
      addTypedOp val, BitxorX, cType, info:
        val.addSubtree a
        val.addSubtree b
    of InsetX:
      let mask = size * 8 - 1
      addTypedOp val, NeqX, cType, info:
        addTypedOp val, BitandX, cType, info:
          val.addSubtree a
          addTypedOp val, ShlX, cType, info:
            addTypedOp val, CastX, cType, info:
              val.addIntLit(1, info)
            addUIntTypedOp val, BitandX, -1, info:
              addUIntTypedOp val, CastX, -1, info:
                val.addSubtree b
              val.addUIntLit(uint64(mask), info)
        val.addUIntLit(0, info)
    else:
      bug("unreachable")
  else:
    case kind
    of LtsetX, LesetX:
      var resValueBuf = createTokenBuf(2)
      resValueBuf.addParLe(TrueX, info)
      resValueBuf.addParRi()
      let boolType = c.typeCache.builtins.boolType
      let res = liftTemp(c, pre, beginRead(resValueBuf), boolType, info)
      var iValueBuf = createTokenBuf(2)
      iValueBuf.addIntLit(0, info)
      let intType = c.typeCache.builtins.intType
      let i = liftTemp(c, pre, beginRead(iValueBuf), intType, info)
      let exitLab = openRange(c, pre, i, size, info)
      copyIntoKind pre, AsgnS, info:
        pre.addSubtree res
        addUIntTypedOp pre, EqX, 8, info:
          addUIntTypedOp pre, BitandX, 8, info:
            copyIntoKind pre, ArratX, info:
              pre.addSubtree a
              pre.addSubtree i
            addUIntTypedOp pre, BitnotX, 8, info:
              copyIntoKind pre, ArratX, info:
                pre.addSubtree b
                pre.addSubtree i
          pre.addIntLit(0, info)
      openIf pre, info
      copyIntoKind pre, NotX, info:
        pre.addSubtree res
      openIfBody pre, info
      emitBreak pre, exitLab, info
      closeIf pre
      closeRange c, pre, i, exitLab, info
      if kind == LtsetX:
        openIf pre, info
        pre.addSubtree res
        openIfBody pre, info
        copyIntoKind pre, AsgnS, info:
          pre.addSubtree res
          addIntTypedOp pre, NeqX, -1, info:
            copyIntoKind pre, CallX, info:
              pre.addSymUse(pool.symId("cmpMem.0." & SystemModuleSuffix), info)
              pre.arrayToPointer(a, info)
              pre.arrayToPointer(b, info)
              pre.addIntLit(size, info)
            pre.addIntLit(0, info)
        closeIf pre
      val.addSubtree res
    of EqsetX:
      addIntTypedOp val, EqX, -1, info:
        copyIntoKind val, CallX, info:
          val.addSymUse(pool.symId("cmpMem.0." & SystemModuleSuffix), info)
          val.arrayToPointer(a, info)
          val.arrayToPointer(b, info)
          val.addIntLit(size, info)
        val.addIntLit(0, info)
    of MulsetX, PlussetX, MinussetX, XorsetX:
      var resValueBuf = createTokenBuf(2)
      resValueBuf.addDotToken(info)
      let res = liftTemp(c, pre, beginRead(resValueBuf), cType, info)
      var iValueBuf = createTokenBuf(2)
      iValueBuf.addIntLit(0, info)
      let intType = c.typeCache.builtins.intType
      let i = liftTemp(c, pre, beginRead(iValueBuf), intType, info)
      let exitLab = openRange(c, pre, i, size, info)
      copyIntoKind pre, AsgnS, info:
        copyIntoKind pre, ArratX, info:
          pre.addSubtree res
          pre.addSubtree i
        let op =
          case kind
          of PlussetX: BitorX
          of XorsetX: BitxorX
          of MulsetX, MinussetX: BitandX
          else: bug("unreachable")
        addUIntTypedOp pre, op, 8, info:
          copyIntoKind pre, ArratX, info:
            pre.addSubtree a
            pre.addSubtree i
          if kind == MinussetX:
            addUIntTypedOp pre, BitnotX, 8, info:
              copyIntoKind pre, ArratX, info:
                pre.addSubtree b
                pre.addSubtree i
          else:
            copyIntoKind pre, ArratX, info:
              pre.addSubtree b
              pre.addSubtree i
      closeRange c, pre, i, exitLab, info
      val.addSubtree res
    of InsetX:
      addUIntTypedOp val, NeqX, 8, info:
        addUIntTypedOp val, BitandX, 8, info:
          copyIntoKind val, ArratX, info:
            val.addSubtree a
            addUIntTypedOp val, ShrX, -1, info:
              addUIntTypedOp val, CastX, -1, info:
                val.addSubtree b
              val.addUIntLit(3, info)
          addUIntTypedOp val, ShlX, 8, info:
            val.addUIntLit(1, info)
            addUIntTypedOp val, BitandX, -1, info:
              addUIntTypedOp val, CastX, -1, info:
                val.addSubtree b
              val.addUIntLit(7, info)
        val.addUIntLit(0, info)
    else:
      bug("unreachable")
  emitValue c, dest, pre, val
  # unconditional: a hoisted set literal parks its symbol use on this stack even
  # when nothing was lifted
  c.tempUseBufStack.shrink(oldBufStackLen)

proc genCard(c: var Context; dest: var TokenBuf; n: var Cursor) =
  let info = n.info
  let cardStart = n
  n = sub(n)
  let typ = n
  if typ.typeKind != SetT:
    error "expected set type for set op", n
  var baseType = typ
  inc baseType
  var argsBuf = createTokenBuf(16)
  swap dest, argsBuf
  skip n # nothing to do with set type
  let aStart = dest.len
  tr(c, dest, n)
  swap dest, argsBuf
  n = cardStart; skip n
  let a = cursorAt(argsBuf, aStart) # no temp needed
  var err = false
  let size = asSigned(bitsetSizeInBytes(baseType), err)
  assert not err
  case size
  of 1, 2:
    copyIntoKind dest, CallX, info:
      dest.addSymUse(pool.symId("countBits32.0." & SystemModuleSuffix), info)
      addUIntTypedOp dest, CastX, 32, info:
        dest.addSubtree a
  of 4:
    copyIntoKind dest, CallX, info:
      dest.addSymUse(pool.symId("countBits32.0." & SystemModuleSuffix), info)
      dest.addSubtree a
  of 8:
    copyIntoKind dest, CallX, info:
      dest.addSymUse(pool.symId("countBits64.0." & SystemModuleSuffix), info)
      dest.addSubtree a
  else:
    copyIntoKind dest, CallX, info:
      dest.addSymUse(pool.symId("cardSet.0." & SystemModuleSuffix), info)
      dest.arrayToPointer(a, info)
      dest.addIntLit(size, info)

proc genSingleInclSmall(dest: var TokenBuf; s, elem: Cursor; size: int; info: NifLineInfo) =
  let bits = size * 8
  copyIntoKind dest, AsgnS, info:
    dest.addSubtree s
    addUIntTypedOp dest, BitorX, bits, info:
      dest.addSubtree s
      addUIntTypedOp dest, ShlX, bits, info:
        addUIntTypedOp dest, CastX, bits, info:
          dest.addIntLit(1, info)
        # `elem` is a `uint` (64-bit) temp; narrow it to the operation's own
        # type first. `bits` divides 2^bits, so the truncation does not change
        # the result, and an untyped mismatch here is only hidden by C's
        # implicit conversions: nifasm rejects it (`kqueuePoll`'s `{dir}`).
        addUIntTypedOp dest, ModX, bits, info:
          addUIntTypedOp dest, CastX, bits, info:
            dest.addSubtree elem
          dest.addUIntLit(uint64(bits), info)

proc genSingleInclBig(dest: var TokenBuf; s, elem: Cursor; info: NifLineInfo) =
  template addLhs() =
    copyIntoKind dest, ArratX, info:
      dest.addSubtree s
      addUIntTypedOp dest, ShrX, -1, info:
        addUIntTypedOp dest, CastX, -1, info:
          dest.addSubtree elem
        dest.addUIntLit(3, info)
  copyIntoKind dest, AsgnS, info:
    addLhs()
    addUIntTypedOp dest, BitorX, 8, info:
      addLhs()
      addUIntTypedOp dest, ShlX, 8, info:
        dest.addUIntLit(1, info)
        addUIntTypedOp dest, BitandX, -1, info:
          addUIntTypedOp dest, CastX, -1, info:
            dest.addSubtree elem
          dest.addUIntLit(7, info)

proc genSetConstrRuntime(c: var Context; dest: var TokenBuf; n: var Cursor) =
  let info = n.info
  var pre = createTokenBuf(32) # see `emitValue`
  let constrStart = n # tag
  n = sub(n)
  let typ = n
  skip n
  var elemTyp = typ
  inc elemTyp
  var err = false
  let size = int asSigned(bitsetSizeInBytes(elemTyp), err)
  assert not err
  var typBuf = createTokenBuf(16)
  addSetType typBuf, size, info
  let cType = beginRead(typBuf)
  # Not `size > 8`: a 3-, 5-, 6- or 7-byte set is a byte array too (`addSetType`),
  # and treating it as a word emitted a nonexistent `NU40` for `set[0..39]`.
  let big = size notin [1, 2, 4, 8]
  var resValueBuf = createTokenBuf(2)
  if big: resValueBuf.addDotToken(info)
  else: resValueBuf.addUIntLit(0, info)
  let res = liftTemp(c, pre, beginRead(resValueBuf), cType, info)
  if big:
    copyIntoKind pre, CallS, info:
      pre.addSymUse(pool.symId("zeroMem.0." & SystemModuleSuffix), info)
      pre.arrayToPointer(res, info)
      pre.addIntLit(size, info)
  while n.hasMore:
    let elemInfo = n.info
    if n.substructureKind == RangeU:
      # A set element fits in an `int`, so `a..b` is walked as `int`s whatever the
      # element type's signedness (-2'i8..2'i8 crosses zero); each one is then
      # converted back and placed like a single element.
      let rangeStart = n
      n = sub(n)
      var argsBuf = createTokenBuf(16)
      let aStart = argsBuf.len
      addIntTypedOp argsBuf, ConvX, -1, n.info, tr(c, argsBuf, n)
      let bStart = argsBuf.len
      addIntTypedOp argsBuf, ConvX, -1, n.info, tr(c, argsBuf, n)
      n = rangeStart; skip n
      # a is used once, no need for temp:
      let a = cursorAt(argsBuf, aStart)
      let bOrig = cursorAt(argsBuf, bStart)
      let intType = c.typeCache.builtins.intType
      let b = if needsTemp(bOrig): liftTemp(c, pre, bOrig, intType, elemInfo) else: bOrig
      let i = liftTemp(c, pre, a, intType, elemInfo)
      var elemBuf = createTokenBuf(8)
      addSetBit elemBuf, setOffset(elemTyp), elemInfo:
        copyIntoKind elemBuf, ConvX, elemInfo:
          elemBuf.addSubtree elemTyp
          elemBuf.addSubtree i
      let elem = beginRead(elemBuf)
      let exitLab = openLoop(c, pre, elemInfo)
      addIntTypedOp pre, LeX, -1, elemInfo:
        pre.addSubtree i
        pre.addSubtree b
      openLoopBody pre, elemInfo
      if big:
        genSingleInclBig(pre, res, elem, elemInfo)
      else:
        genSingleInclSmall(pre, res, elem, size, elemInfo)
      copyIntoKind pre, AsgnS, elemInfo:
        pre.addSubtree i
        addIntTypedOp pre, AddX, -1, elemInfo:
          pre.addSubtree i
          pre.addIntLit(1, elemInfo)
      closeLoop pre, exitLab, elemInfo
    else:
      var argsBuf = createTokenBuf(16)
      let aStart = argsBuf.len
      genSetElem(c, argsBuf, n, setOffset(elemTyp))
      let aOrig = cursorAt(argsBuf, aStart)
      let useTemp = needsTemp(aOrig)
      let a: Cursor
      if useTemp:
        let uintType = c.typeCache.builtins.uintType
        a = liftTemp(c, pre, aOrig, uintType, elemInfo)
      else:
        a = aOrig
      if big:
        genSingleInclBig(pre, res, a, elemInfo)
      else:
        genSingleInclSmall(pre, res, a, size, elemInfo)
  n = constrStart; skip n
  var val = createTokenBuf(4)
  val.addSubtree res
  emitValue c, dest, pre, val

proc genSetConstr(c: var Context; dest: var TokenBuf; n: var Cursor) =
  let info = n.info
  var typ = c.typeCache.getType(n)
  var bytes = evalBitSet(n, typ, c.bits)
  case bytes.len
  of 0:
    # not constant
    genSetConstrRuntime(c, dest, n)
  of 1, 2, 4, 8:
    # A word-sized set is its bit pattern, so the constant folds to one unsigned
    # literal — suffixed with the set's own width. Unsuffixed, the literal is
    # polymorphic and everything downstream has to guess: `xelim`'s `declareTemp`
    # asks `getType` for the type of the `if` expression it is hoisting, gets `u64`
    # off a bare `2u`, and declares a `u64` temp for a `set[RoutineProp]` that is one
    # byte wide. C narrows that on assignment without a word, so the C backend never
    # saw it; nifasm types its registers and rejected the `(mov props.0 (u 8) <-
    # x.16 (u 64))` it became — `derefs.trProcDecl`'s
    # `if …: {IsNoSideEffect} else: {}`, which is what kept `nimony.nim` off the
    # native bootstrap ladder. The suffix is how sem writes literals in
    # `defaults.nim`, and how `hexer/defaultvalues` writes its zeros.
    let width = bytes.len * 8
    bytes.setLen(8)
    dest.addParLe(SufX, info)
    dest.addUIntLit(cast[ptr uint64](addr bytes[0])[], info)
    dest.addStrLit("u" & $width, info)
    dest.addParRi()
    skip n
  else:
    dest.addParLe(AconstrX, info)
    trSetType(c, dest, typ)
    for b in bytes:
      dest.addUIntLit(b, info)
    dest.addParRi()
    skip n

proc genInclExcl(c: var Context; dest: var TokenBuf; n: var Cursor) =
  let info = n.info
  let kind = n.stmtKind
  let inclStart = n
  n = sub(n)
  let typ = n
  if typ.typeKind != SetT:
    error "expected set type for incl/excl", n
  var baseType = typ
  inc baseType
  var argsBuf = createTokenBuf(16)
  swap dest, argsBuf
  let typeStart = dest.len
  trSetType(c, dest, n)
  let aStart = dest.len
  tr(c, dest, n)
  let bStart = dest.len
  tr(c, dest, n)
  swap dest, argsBuf
  n = inclStart; skip n
  let cType = cursorAt(argsBuf, typeStart)
  let aOrig = cursorAt(argsBuf, aStart)
  let bOrig = cursorAt(argsBuf, bStart)
  let useTemp = needsTemp(aOrig) or needsTemp(bOrig)
  let oldBufStackLen = c.tempUseBufStack.len
  let a: Cursor
  let b: Cursor
  if useTemp:
    dest.addParLe(StmtsS, info)
    # lift both so (n, (n = 123; n)) works
    a = liftTempAddr(c, dest, aOrig, typ, info)
    b = liftTemp(c, dest, bOrig, typ.childCursor, info)
  else:
    a = aOrig
    b = bOrig
  var err = false
  let size = asSigned(bitsetSizeInBytes(baseType), err)
  assert not err
  var bitBuf = createTokenBuf(8)
  addSetBit bitBuf, setOffset(baseType), info, bitBuf.addSubtree(b)
  let bit = beginRead(bitBuf)
  case size
  of 1, 2, 4, 8:
    let mask = size * 8 - 1
    copyIntoKind dest, AsgnS, info:
      dest.addSubtree a
      if kind == InclS:
        dest.addParLe(BitorX, info)
        dest.addSubtree cType
        dest.addSubtree a
      else:
        dest.addParLe(BitandX, info)
        dest.addSubtree cType
        dest.addSubtree a
        dest.addParLe(BitnotX, info)
        dest.addSubtree cType
      addTypedOp dest, ShlX, cType, info:
        addTypedOp dest, CastX, cType, info:
          dest.addIntLit(1, info)
        addUIntTypedOp dest, BitandX, -1, info:
          dest.addSubtree bit
          dest.addIntLit(mask, info)
      if kind == InclS:
        dest.addParRi() # bitor
      else:
        dest.addParRi() # bitand
        dest.addParRi() # bitnot
  else:
    template addLhs() =
      copyIntoKind dest, ArratX, info:
        dest.addSubtree a
        addUIntTypedOp dest, ShrX, -1, info:
          dest.addSubtree bit
          dest.addUIntLit(3)
    copyIntoKind dest, AsgnS, info:
      addLhs()
      addUIntTypedOp dest, if kind == InclS: BitorX else: BitandX, 8, info:
        addLhs()
        if kind == ExclS:
          dest.addParLe BitnotX, info
          dest.addUIntType(8, info)
        addUIntTypedOp dest, ShlX, 8, info:
          dest.addUIntLit(1, info)
          addUIntTypedOp dest, BitandX, -1, info:
            dest.addSubtree bit
            dest.addUIntLit(7, info)
        if kind == ExclS:
          dest.addParRi()
  if useTemp:
    dest.addParRi()
    c.tempUseBufStack.shrink(oldBufStackLen)

proc addStepOne(dest: var TokenBuf; typ: Cursor; info: NifLineInfo) =
  ## The step `succ`/`inc` take when none is written: 1 of `typ`'s base type,
  ## as a plain literal where that is an integer, like a hand-written `i - 1`.
  var base = toTypeImpl(typ)
  if base.typeKind == RangetypeT:
    inc base
    base = toTypeImpl(base)
  if base.typeKind == IntT:
    dest.addIntLit(1, info)
  elif base.typeKind == UIntT:
    dest.addUIntLit(1'u64, info)
  else:
    dest.addParLe(ConvX, info)
    dest.addSubtree typ
    dest.addIntLit(1, info)
    dest.addParRi()

proc genSuccPred(c: var Context; dest: var TokenBuf; n: var Cursor) =
  ## `(succ T x y?)` is `(add T x y)` and `pred` is `sub`: that the result is
  ## in `T`'s range was proven by the contract analysis.
  let info = n.info
  let start = n
  dest.addParLe((if n.exprKind == SuccX: AddX else: SubX), info)
  n = sub(n)
  let typ = n
  tr(c, dest, n) # the type
  tr(c, dest, n) # the operand
  if n.hasMore: tr(c, dest, n)
  else: addStepOne(dest, typ, info)
  dest.addParRi()
  n = start; skip n

proc genIncDec(c: var Context; dest: var TokenBuf; n: var Cursor) =
  ## `(inc T x y?)` is `x = x + y`, evaluating the location `x` once.
  let info = n.info
  let isInc = n.stmtKind == IncS
  let start = n
  n = sub(n)
  let typ = n
  var argsBuf = createTokenBuf(16)
  swap dest, argsBuf
  let typeStart = dest.len
  tr(c, dest, n)
  let aStart = dest.len
  tr(c, dest, n)
  let hasStep = n.hasMore
  let bStart = dest.len
  if hasStep: tr(c, dest, n)
  swap dest, argsBuf
  n = start; skip n
  let tType = cursorAt(argsBuf, typeStart)
  let aOrig = cursorAt(argsBuf, aStart)
  let useTemp = needsTemp(aOrig)
  let oldBufStackLen = c.tempUseBufStack.len
  var a = aOrig
  if useTemp:
    dest.addParLe(StmtsS, info)
    a = liftTempAddr(c, dest, aOrig, tType, info)
  copyIntoKind dest, AsgnS, info:
    dest.addSubtree a
    dest.addParLe((if isInc: AddX else: SubX), info)
    dest.addSubtree tType
    dest.addSubtree a
    if hasStep: dest.addSubtree cursorAt(argsBuf, bStart)
    else: addStepOne(dest, typ, info)
    dest.addParRi()
  if useTemp:
    dest.addParRi()
    c.tempUseBufStack.shrink(oldBufStackLen)

const FoldableFloatExprs = {AddX, SubX, MulX, DivX, NegX, EqX, LeX, LtX}

func floatOpBits(n: Cursor): int =
  ## `AddX` & co. carry their type as the first child, so one look decides
  ## whether this is a float op and at which width. Returns 0 for anything
  ## that is not one, which is the "do not fold" answer.
  result = 0
  if n.kind == TagLit and n.exprKind in FoldableFloatExprs:
    var ty = sub(n)
    if ty.typeKind == FloatT:
      inc ty
      result = typebits(ty.load)

proc tryFoldFloatExpr(dest: var TokenBuf; exprStart: int; targetBits: int) =
  ## fixes nim-lang/nimony#1626: folds a float expression over compile-time
  ## operands, computing at maximum (float64) precision like `const`
  ## evaluation does. This keeps runtime and `const` results consistent with
  ## doc/language.md's "maximum precision" rule, e.g.
  ## `0.09'f32 + 0.01'f32 == 0.09'f64 + 0.01'f64` folds to `true`.
  ## Runs here in hexer (not in nimsem) so sem only const-evals on demand.
  ## `targetBits` is the target `int` width (for any `shl`/`not` nested in
  ## the expression), distinct from the float width returned below.
  var probe = cursorAt(dest, exprStart)
  let floatBits = floatOpBits(probe)
  if floatBits == 0:
    endRead probe
    return
  # `eval` decides what is constant; it already reports "cannot evaluate"
  # instead of failing, so no structural pre-check is needed here. The
  # SemContext is nil (hexer has none) and `noExecute` keeps it from
  # reaching for one via a sub-compile.
  var ec = initEvalContext(nil, noExecute = true, bits = targetBits)
  var n = probe
  var val = eval(ec, n)
  var isFloat = false
  var f = 0.0
  var isBool = false
  var truthy = false
  if val.kind == FloatLit:
    isFloat = true
    f = val.floatVal
  elif val.kind == TagLit and val.exprKind in {TrueX, FalseX}:
    isBool = true
    truthy = val.exprKind == TrueX
  let info = probe.info
  # release every cursor into `dest` before mutating it:
  endRead n
  endRead val
  endRead probe
  if isFloat and (f != f or f == Inf or f == -Inf):
    # non-finite results stay unfolded; the runtime computes the same
    # Inf/NaN and we avoid encoding them as raw FloatLits
    return
  if not (isFloat or isBool): return
  expectUnique dest
  shrink dest, exprStart
  if isFloat:
    dest.addParLe(SufX, info)
    dest.addFloatLit(f, info)
    dest.addStrLit("f" & $floatBits, info)
    dest.addParRi()
  else:
    dest.addParLe(if truthy: TrueX else: FalseX, info)
    dest.addParRi()

proc tryClosureCompare(c: var Context; dest: var TokenBuf; n: var Cursor): bool =
  ## `(eq|neq <closure> a b)` -> compare the fn slots and the env slots.
  ##
  ## Both halves, because two closures are equal when they are the same
  ## function over the same environment — the same `proc` captured twice is
  ## not the same closure. Against `nil` this still does the right thing: a
  ## nil closure is nil in both slots, so the added env test is true for the
  ## nil literal and cannot make a non-nil closure compare equal to it.
  let head = n
  var probe = n
  probe = sub(probe)
  let typ = probe
  if not isClosureValueType(typ): return false

  let info = head.info
  let isNeq = head.exprKind == NeqX
  skip probe                     # past the type
  var lhs = probe; skip probe
  var rhs = probe

  # (and (eq fn fn) (eq env env))   /   (or (neq …) (neq …)) for `!=`
  let outer = if isNeq: OrX else: AndX
  let inner = if isNeq: NeqX else: EqX
  copyIntoKind dest, outer, info:
    for slot in 0..1:
      # `(pointer)` for both halves: the fn slot is a function pointer and the
      # env slot a `ref RootObj`, and identity is all either comparison means.
      copyIntoKind dest, inner, info:
        dest.addParPair PointerT, info
        for side in [lhs, rhs]:
          var e = side
          dest.copyIntoKind TupatX, info:
            tr(c, dest, e)
            dest.addIntLit slot, info
  n = head; skip n
  result = true

proc trFloatArith(c: var Context; dest: var TokenBuf; n: var Cursor) =
  ## Emits an arithmetic/comparison node normally, then attempts a
  ## max-precision constant fold over the finished subtree. Children fold
  ## first (inside `trSons`), so nesting works bottom-up.
  let start = dest.len
  trSons(c, dest, n)
  tryFoldFloatExpr(dest, start, c.bits)

proc trDivMod(c: var Context; dest: var TokenBuf; n: var Cursor) =
  ## An integer divisor owes `!= 0`. Unless the prover discharged that (a
  ## trailing `.`, `contracts_fir.analyseDivMod`, which goes no further than
  ## here) it goes through `nimCheckDiv`, in place, so the dividend is still
  ## evaluated first.
  var d = sub(n) # bounded: `hasMore` then asks about the prover's `.` only
  let typ = d
  skip d
  skip d
  skip d
  let checked = RangeCheck in c.activeChecks and typ.typeKind in {IntT, UIntT} and not d.hasMore
  let info = n.info
  let start = dest.len
  copyInto dest, n:
    tr(c, dest, n) # type
    tr(c, dest, n) # dividend
    if checked:
      copyIntoKind dest, ConvX, info:
        dest.copyTree typ
        copyIntoKind dest, CallX, info:
          dest.addSymUse pool.symId("nimCheckDiv.0." & SystemModuleSuffix), info
          addIntTypedOp dest, ConvX, 64, info, tr(c, dest, n)
    else:
      tr(c, dest, n)
    if n.hasMore: inc n # the prover's `.`
  if not checked: tryFoldFloatExpr(dest, start, c.bits)

# ---------------------------------------------------------------------
# `delay(f(args))` hands `f`'s frame to a scheduler: it outlives the
# statement that created it. A borrowed parameter of an owning type would
# then point at the caller's location without holding a reference, so the
# caller's destructor frees what the frame still reads. Like Malebolgia's
# `spawn`, the call goes through a wrapper that takes these parameters as
# `sink` and passes them on to `f`:
#
#   proc f`dw(a: sink A; b: B) {.passive.} = f(a, b)
#
# The wrapper's frame owns its arguments until `f` completes; an ordinary
# passive call keeps borrowing.
# ---------------------------------------------------------------------

proc ownsDelayedArg(c: var Context; typ: Cursor): bool =
  ## Does a parameter of type `typ` have to be owned by a delayed frame?
  ## `var`/`out`/`lent` are rejected by sem, `sink` already is owned.
  result = typ.typeKind notin TypeModifiers + {VarargsT} and
           hasDestroyHook(c.lifter[], typ)

proc borrowsOwnedArg(c: var Context; r: Routine): bool =
  ## Does a delayed call of `r` need a wrapper: does `r` borrow a parameter
  ## the delayed frame has to own?
  result = false
  if r.params.substructureKind == ParamsU:
    var p = sub(r.params)
    while p.hasMore and not result:
      result = ownsDelayedArg(c, asLocal(p).typ)
      skip p

proc emitDelayWrapper(c: var Context; fn: SymId; r: Routine; info: NifLineInfo): SymId =
  ## `proc f`dw(a: sink A; b: B) {.passive.} = f(a, b)` into `c.pending`.
  result = pool.symId("`dw." & $c.counter & "." & c.thisModuleSuffix)
  inc c.counter
  var args: seq[SymId] = @[]
  let start = c.pending.len
  copyIntoKind c.pending, ProcS, info:
    c.pending.addSymDef result, info
    c.pending.addDotToken() # exported
    c.pending.addDotToken() # pattern
    c.pending.addDotToken() # typevars
    copyIntoKind c.pending, ParamsU, info:
      var p = sub(r.params)
      while p.hasMore:
        let param = asLocal(p)
        let a = pool.symId("`dwp." & $c.counter)
        inc c.counter
        args.add a
        copyIntoKind c.pending, ParamU, info:
          c.pending.addSymDef a, info
          c.pending.addDotToken() # exported
          c.pending.addDotToken() # pragmas
          if ownsDelayedArg(c, param.typ):
            copyIntoKind c.pending, SinkT, info:
              c.pending.copyTree param.typ
          else:
            c.pending.copyTree param.typ
          c.pending.addDotToken() # default value
        skip p
    # sem lets `delay` through only for a callee without a result or errors
    c.pending.addDotToken() # return type
    copyIntoKind c.pending, PragmasU, info:
      c.pending.addParPair PassiveP, info
    c.pending.addDotToken() # effects
    copyIntoKind c.pending, StmtsS, info:
      copyIntoKind c.pending, CallX, info:
        c.pending.addSymUse fn, info
        for a in args: c.pending.addSymUse a, info
  programs.publish result, c.pending, start

proc delayWrapper(c: var Context; fn: SymId; info: NifLineInfo): SymId =
  ## The wrapper `delay(fn(...))` calls, or `NoSymId` when `fn` borrows nothing
  ## that needs owning. One wrapper per callee and module.
  result = c.delayWrappers.getOrDefault(fn, NoSymId)
  if result == NoSymId:
    let res = tryLoadSym(fn)
    if res.status == LacksNothing and isRoutine(res.decl.symKind):
      let r = asRoutine(res.decl)
      if borrowsOwnedArg(c, r):
        result = emitDelayWrapper(c, fn, r, info)
        c.delayWrappers[fn] = result

proc trDelay(c: var Context; dest: var TokenBuf; n: var Cursor) =
  let fn = n.childCursor
  let wrapper = if fn.kind == Symbol: delayWrapper(c, fn.symId, n.info) else: NoSymId
  if wrapper == NoSymId:
    trSons c, dest, n
  else:
    copyInto dest, n:
      dest.addSymUse wrapper, n.info
      inc n # the callee, now called by the wrapper
      while n.hasMore:
        tr c, dest, n

proc emitEnumToStr(c: var Context; enumType: SymId; info: NifLineInfo): SymId =
  ## The `$` of `enumType`, into `c.pending`:
  ## `proc $(e: E): string = case e of A: return "A" ...`.
  ## Its name has the instantiation form `dollar.0.I<key>.<module>` with the
  ## mangled type as the key, so DCE keeps one copy program-wide, however many
  ## modules turn the same enum into a string.
  var typ = createTokenBuf(1)
  typ.addSymUse enumType, info
  result = pool.symId("`dollar.0.I" & mangle(cursorAt(typ, 0), Frontend, c.bits) &
    "." & c.thisModuleSuffix)
  let res = tryLoadSym(enumType)
  assert res.status == LacksNothing
  let decl = asTypeDecl(res.decl)
  let param = pool.symId("e.0")
  let resultSym = pool.symId("result.0")
  let start = c.pending.len
  copyIntoKind c.pending, ProcS, info:
    c.pending.addSymDef result, info
    c.pending.addDotToken() # exported
    c.pending.addDotToken() # pattern
    c.pending.addDotToken() # typevars
    copyIntoKind c.pending, ParamsU, info:
      copyIntoKind c.pending, ParamU, info:
        c.pending.addSymDef param, info
        c.pending.addDotToken() # exported
        c.pending.addDotToken() # pragmas
        c.pending.addSymUse enumType, info
        c.pending.addDotToken() # default value
    c.pending.addSymUse pool.symId(StringName), info
    c.pending.addDotToken() # pragmas
    c.pending.addDotToken() # effects
    copyIntoKind c.pending, StmtsS, info:
      copyIntoKind c.pending, ResultS, info:
        c.pending.addSymDef resultSym, info
        c.pending.addDotToken() # exported
        c.pending.addDotToken() # pragmas
        c.pending.addSymUse pool.symId(StringName), info
        c.pending.addDotToken() # value
      copyIntoKind c.pending, CaseS, info:
        c.pending.addSymUse param, info
        var fld = decl.body
        fld.into:
          skip fld # base type
          while fld.hasMore:
            let field = asLocal(fld)
            var name = field.val
            inc name # the `tup`'s ordinal value
            skip name
            copyIntoKind c.pending, OfU, info:
              copyIntoKind c.pending, RangesU, info:
                c.pending.addSymUse field.name.symId, info
              copyIntoKind c.pending, ScopeS, info:
                copyIntoKind c.pending, RetS, info:
                  c.pending.addSubtree name
            skip fld
      copyIntoKind c.pending, RetS, info:
        c.pending.addSymUse resultSym, info
  programs.publish result, c.pending, start

proc trEnumToStr(c: var Context; dest: var TokenBuf; n: var Cursor) =
  ## `(enumtostr x)` becomes a call of the `$` of `x`'s enum type.
  let info = n.info
  var typ = getType(c.typeCache, n.childCursor).skipModifier
  if typ.typeKind == RangetypeT:
    inc typ # a subrange is rendered by its base enum's `$`
  assert typ.kind == Symbol
  let enumType = typ.symId
  var fn = c.enumToStrProcs.getOrDefault(enumType, NoSymId)
  if fn == NoSymId:
    fn = emitEnumToStr(c, enumType, info)
    c.enumToStrProcs[enumType] = fn
  copyIntoKind dest, CallX, info:
    dest.addSymUse fn, info
    n.into:
      tr c, dest, n

proc trExpr(c: var Context; dest: var TokenBuf; n: var Cursor) =
  # Simplify (expr (expr ...)) to (expr (...)) so that our
  # controlflow graph can handle them easily:
  dest.addParLe(n.cursorTagId, n.info)
  var scopes: seq[Cursor] = @[]
  scopes.add n; n = sub(n)
  while n.exprKind == ExprX:
    scopes.add n; n = sub(n)
  while n.hasMore:
    tr(c, dest, n)
  dest.addParRi()
  while scopes.len > 0:
    n = scopes.pop(); skip n, SkipFull

proc trTupleStores(c: var Context; dest: var TokenBuf; lhs: Cursor;
                   src: TokenBuf; info: NifLineInfo) =
  ## `(asgn a_i (tupat src i))` for each element `a_i` of the tuple
  ## constructor `lhs`; a nested tuple destination recurses with
  ## `(tupat src i)` as its source.
  var n = sub(lhs)
  skip n # the constructor's type
  var i = 0
  while n.hasMore:
    var elemSrc = createTokenBuf(src.len + 4)
    elemSrc.addParLe TupatX, info
    elemSrc.add src
    elemSrc.addIntLit(i, info)
    elemSrc.addParRi()
    if n.exprKind in {TupX, TupconstrX}:
      trTupleStores c, dest, n, elemSrc, info
      skip n
    else:
      dest.addParLe AsgnS, info
      tr c, dest, n
      dest.add elemSrc
      dest.addParRi()
    inc i

proc trTupleAsgn(c: var Context; dest: var TokenBuf; n: var Cursor) =
  ## Lower `(a, b, ...) = rhs` (LHS is `tup`/`tupconstr`) into:
  ##   (stmts (var :tmp <tupleType> <rhs>)
  ##          (asgn a (tupat tmp 0))
  ##          (asgn b (tupat tmp 1))
  ##          ...)
  ## NIFC rejects the naive `(asgn (oconstr ...) rhs)` because an oconstr
  ## is not a valid L-value, so the destructuring assignment must be
  ## broken apart before codegen sees it. A nested tuple destination reads
  ## `(tupat (tupat tmp i) j)`: every value is in `tmp` before any store.
  let info = n.info
  let asgnStart = n # past `asgn` tag
  n = sub(n)
  let lhsTagInfo = n.info
  let lhs = n
  # The tuple constructor's first child is the type (a `(tuple ...)`
  # subtree); the remaining children are the actual element expressions.
  let tupleType = sub(n)
  skip n # past LHS

  dest.addParLe StmtsS, info

  let tmp = declareTemp(c, dest, tupleType, lhsTagInfo)
  tr c, dest, n       # the RHS is the var's initial value
  dest.addParRi()     # close `(var ...)`

  n = asgnStart; skip n # close original `(asgn ...)`

  var src = createTokenBuf(4)
  src.addSymUse(tmp, info)
  trTupleStores c, dest, lhs, src, info

  dest.addParRi()     # close stmts

proc emitCheckedIndex(c: var Context; dest: var TokenBuf; chk: var TokenBuf;
                      isUnsigned: bool; info: NifLineInfo) =
  ## Binds the check call `chk` to an `{.inline.}` temp in `pre`, the shape
  ## the intra-module inliner can splice.
  let tmp = pool.symId("`desugar." & $c.counter)
  inc c.counter
  copyIntoKind c.pre, LetS, info:
    c.pre.addSymDef tmp, info
    c.pre.addDotToken() # no export marker
    copyIntoKind c.pre, PragmasS, info:
      copyIntoKind c.pre, InlineP, info: discard
    if isUnsigned:
      c.pre.addUIntType(-1, info)
    else:
      c.pre.addIntType(-1, info)
    c.pre.add chk
  dest.addSymUse tmp, info

func isWordInt(t: Cursor; unsigned: bool): bool =
  ## Is `t` exactly `(i -1)` (or `(u -1)` when `unsigned`)?
  if t.kind != ParLe: return false
  if unsigned:
    if t.typeKind != UIntT: return false
  elif t.typeKind != IntT: return false
  var b = t
  inc b
  result = b.kind == IntLit and b.intVal == -1

proc trAsWord(c: var Context; dest: var TokenBuf; n: var Cursor; unsigned: bool) =
  ## Translate the index-like operand `n` as a machine-word integer: Leng has no
  ## implicit integer promotion, so an enum / `int8` / `char` index handed to
  ## `nimIcheckB(i, b: int)` or to a `(sub (i -1) …)` is a `conv`, not a C-style
  ## widening the backend is left to guess (lengc's C hides it; arkham does not).
  if n.kind in {IntLit, UIntLit} or isWordInt(getType(c.typeCache, n), unsigned):
    tr(c, dest, n)
  elif unsigned:
    addUIntTypedOp dest, ConvX, -1, n.info, tr(c, dest, n)
  else:
    addIntTypedOp dest, ConvX, -1, n.info, tr(c, dest, n)

proc trArrAt(c: var Context; dest: var TokenBuf; n: var Cursor) =
  ## Lower the array-index bound check here rather than in `nifcgen`. Sem
  ## attaches the (compile-time) bounds to `(arrat arr idx [hi [lo]])`; we
  ## rewrite that to `(arrat arr <checkedIndex>)` where `<checkedIndex>` is
  ## either a `(call nimIcheckAB …)`/`(call nimIcheckB …)` (bound checks on)
  ## or the bare/`(sub …)`-adjusted index (checks off). Doing it in desugar —
  ## before the `xelim` passes — lets `xelim` hoist the check call into a
  ## `(var :tmp … (call …))`, which is the only shape the intra-module
  ## inliner can splice; emitted late in `nifcgen` the call stays buried in
  ## the `(at …)` index expression and never gets inlined.
  let info = n.info
  dest.addParLe(ArratX, info)
  n.into:
    tr(c, dest, n)  # array operand
    # `isUnsigned` is decided from the index's type, exactly as nifcgen did.
    let isUnsigned = getType(c.typeCache, n).typeKind in {UIntT, CharT}
    var idxBuf = createTokenBuf(8)
    trAsWord(c, idxBuf, n, isUnsigned)
    if n.hasMore and n.isDotToken:
      # `(arrat arr idx . [lo])`: the prover proved the index, so no check.
      # `lo` stays: NIFC arrays are zero-based, so we index at `i - lo`.
      inc n
      if n.hasMore:
        var loBuf = createTokenBuf(8)
        trAsWord(c, loBuf, n, isUnsigned)
        if isUnsigned:
          addUIntTypedOp dest, SubX, -1, info:
            dest.add idxBuf
            dest.add loBuf
        else:
          addIntTypedOp dest, SubX, -1, info:
            dest.add idxBuf
            dest.add loBuf
      else:
        dest.add idxBuf
    elif n.hasMore:
      # `(arrat arr idx hi [lo])` — `hi` is the inclusive upper bound, `lo`
      # the optional lower bound. nimIcheckAB(i, a, b) wants (i, lo, hi).
      var hiBuf = createTokenBuf(8)
      trAsWord(c, hiBuf, n, isUnsigned)
      if n.hasMore:
        var loBuf = createTokenBuf(8)
        trAsWord(c, loBuf, n, isUnsigned)
        if BoundCheck in c.activeChecks:
          let p = pool.symId(
            (if isUnsigned: "nimUcheckAB" else: "nimIcheckAB") & ".0." & SystemModuleSuffix)
          var chk = createTokenBuf(16)
          copyIntoKind chk, CallX, info:
            chk.addSymUse p, info
            chk.add idxBuf
            chk.add loBuf
            chk.add hiBuf
          emitCheckedIndex c, dest, chk, isUnsigned, info
        else:
          # The subtraction is needed regardless of checks: NIFC arrays are
          # zero-based, so a `lo..hi` Nim array indexes at `i - lo`.
          if isUnsigned:
            addUIntTypedOp dest, SubX, -1, info:
              dest.add idxBuf
              dest.add loBuf
          else:
            addIntTypedOp dest, SubX, -1, info:
              dest.add idxBuf
              dest.add loBuf
      else:
        if BoundCheck in c.activeChecks:
          let p = pool.symId(
            (if isUnsigned: "nimUcheckB" else: "nimIcheckB") & ".0." & SystemModuleSuffix)
          var chk = createTokenBuf(16)
          copyIntoKind chk, CallX, info:
            chk.addSymUse p, info
            chk.add idxBuf
            chk.add hiBuf
          emitCheckedIndex c, dest, chk, isUnsigned, info
        else:
          dest.add idxBuf
    else:
      dest.add idxBuf
    dest.addParRi(n.endInfo)

proc trShortCircuit(c: var Context; dest: var TokenBuf; n: var Cursor) =
  ## `a and b` / `a or b`. `b` may not run, so its `pre` cannot go in front
  ## of the statement. If it has one, the operator becomes:
  ##
  ##   var t = a
  ##   if t: <b's pre>; t = b          # `or`: if not t
  ##   ... t ...
  let info = n.info
  let tag = n.cursorTagId
  let isAnd = n.exprKind == AndX
  var a = createTokenBuf(8)
  var b = createTokenBuf(8)
  var bPre = createTokenBuf(0)
  n.into:
    tr(c, a, n) # always runs: its `pre` stays where it is
    swap bPre, c.pre
    tr(c, b, n)
    swap bPre, c.pre
  if bPre.len == 0:
    dest.addParLe(tag, info)
    dest.add a
    dest.add b
    dest.addParRi()
  else:
    var stmts = createTokenBuf(32)
    let boolType = c.typeCache.builtins.boolType
    let t = declareTemp(c, stmts, boolType, info)
    stmts.add a
    stmts.addParRi()
    openIf stmts, info
    if isAnd:
      stmts.addSymUse t, info
    else:
      copyIntoKind stmts, NotX, info:
        stmts.addSymUse t, info
    openIfBody stmts, info
    stmts.add bPre
    copyIntoKind stmts, AsgnS, info:
      stmts.addSymUse t, info
      stmts.add b
    closeIf stmts
    c.pre.add stmts
    dest.addSymUse t, info

proc tr(c: var Context; dest: var TokenBuf; n: var Cursor; isTopScope = false) =
  case n.kind
  of Symbol:
    let typ = c.zeroArrays.getOrDefault(n.symId)
    if cursorIsNil(typ):
      takeTree dest, n
    else:
      dest.addParLe AconstrX, n.info
      dest.addSubtree typ
      dest.addParRi()
      inc n
  of DotToken, UnknownToken, EofToken, ParLe, ParRi, ExtendedSuffix, LineInfoLit, Ident, SymbolDef, IntLit, UIntLit, FloatLit, CharLit, StrLit:
    takeTree dest, n
  of TagLit:
    case n.exprKind
    of NoExpr:
      case n.stmtKind
      of NoStmt:
        case n.typeKind
        of SetT:
          #trSetType(c, dest, n)
          # leave this to nifcgen
          trSons(c, dest, n)
        of ErrT, AtT, AndT, OrT, NotT, ProcT, FuncT, IteratorT,
            ConverterT, MethodT, MacroT, TemplateT, ObjectT,
            EnumT, ProctypeT, IT, UT, FT, CT, BoolT, VoidT,
            PtrT, ArrayT, VarargsT, StaticT, TupleT, ClosureTupleT, OnumT,
            AnumT, RefT, MutT, OutT, LentT, SinkT, OwnedT, NiltT,
            ConceptT, DistinctT, ItertypeT, RangetypeT, UarrayT,
            AutoT, SymkindT, TypekindT, TypedescT, UntypedT,
            TypedT, CstringT, PointerT, OrdinalT, PluginCallT, NoType:
          trSons(c, dest, n)
      of InclS, ExclS:
        genInclExcl(c, dest, n)
      of IncS, DecS:
        genIncDec(c, dest, n)
      of CaseS:
        copyInto dest, n:
          while n.hasMore:
            case n.substructureKind
            of OfU:
              copyInto dest, n:
                takeTree dest, n # keep set constructor
                tr(c, dest, n)
            of NilU, NotnilU, KvU, VvU, RangeU, RangesU, ParamU, StaticParamU,
                TypevarU, StaticTypevarU, EfldU, FldU, WhenU, ElifU, ElseU,
                TypevarsU, CaseU, StmtsU, ParamsU, PragmasU,
                EitherU, JoinU, UnpackflatU, UnpacktupU, ExceptU,
                FinU, UncheckedU, GfldU, CallargsU, ForcallU, DeferexpansionU, NeedtypesU, NoSub:
              tr(c, dest, n)
      of LocalDecls:
        trLocal c, dest, n
      of ProcS, FuncS, MethodS, ConverterS:
        trProc c, dest, n
      of IteratorS:
        # An inline iterator's decl is dead by the time desugar runs —
        # `elimForLoops` spliced its body into each caller before this pass, and
        # what is left reaches no back end — so lowering it would be wasted work,
        # which is why iterators sat with the macros and templates below.
        #
        # A coroutine iterator is not that. `.closure` (and `.passive`) survive as
        # real routines: lambdalifting and cps turn the body into a state machine
        # and it goes all the way to `lengcgen`. Skipping it meant nothing ever
        # lowered the constructs desugar owns, so a `set` literal in a closure
        # iterator reached the back end as a live `(setconstr …)` and died there
        # ("BUG: not eliminated"). The same held for every other form this pass is
        # responsible for — set operations, `card`, `incl`/`excl`.
        if isCoroutine(n):
          trProc c, dest, n
        else:
          takeTree dest, n
      of BreakS:
        bug "`break` reached Hexer: the Final IR lowers every `break` to a `jmp`", n
      of MacroS, TemplateS, ContinueS,
        ForS, IncludeS, ImportS, FromimportS, ImportexceptS,
        ExportS, CommentS,
        PragmasS, LabS, JmpS:
        takeTree dest, n
      of AssumeS, AssertS, InvariantS:
        # A proposition, not code. Dropped before the duplifier and `xelim` hoist
        # copies and temps out of it that would outlive the statement.
        skip n, SkipFull
      of TypeS:
        if isTopScope:
          takeTree dest, n
        else:
          takeTree c.pending, n
      of ScopeS:
        c.typeCache.openScope()
        trStmtList(c, dest, n)
        c.typeCache.closeScope()
      of StmtsS, AlwaysS:
        trStmtList(c, dest, n, isTopScope = isTopScope)
      of AsgnS:
        # Tuple-LHS assignments need to be split into per-field stores;
        # otherwise NIFC chokes on `(asgn (tupconstr ...) ...)`.
        var peek = n
        inc peek
        if peek.exprKind in {TupX, TupconstrX}:
          trTupleAsgn(c, dest, n)
        else:
          trSons(c, dest, n)
      of CallS, CmdS, BlockS, IfS, WhenS, WhileS, CoroforS, RetS, YldS,
          PragmaxS, ImportasS, ExportexceptS, DiscardS,
          TryS, RaiseS, UnpackdeclS,
          CallstrlitS, InfixS, PrefixS, HcallS, StaticstmtS,
          BindS, MixinS, UsingS, AsmS, EmitS, DeferS:
        trSons(c, dest, n)
    of SetconstrX:
      genSetConstr(c, dest, n)
    of PlussetX, MinussetX, MulsetX, XorsetX, EqsetX, LesetX, LtsetX, InsetX:
      genSetOp(c, dest, n)
    of CardX:
      genCard(c, dest, n)
    of TypeofX:
      takeTree dest, n
    of ArratX:
      trArrAt(c, dest, n)
    of DdotX:
      dest.addParLe("dot", n.info)
      dest.addParLe("deref", n.info)
      n.into: # skip tag
        tr c, dest, n
        dest.addParRi() # deref
        tr c, dest, n
        tr c, dest, n # inheritance depth
        if n.isStringLit:
          # drop optional access-token marker; no visibility in NIFC.
          skip n
        dest.addParRi(n.endInfo)
    of ExprX:
      trExpr c, dest, n
    of CallX, CallstrlitX, CmdX, PrefixX, InfixX, HcallX:
      if not trArrayContains(c, dest, n):
        trSons(c, dest, n)
    of EqX, NeqX:
      # A `.closure` value is an (fn, env) pair, so C's `==` cannot compare it:
      # the operands are structs. Project the halves and compare those instead.
      #
      # This belongs here, on the typed `(eq <type> a b)` node, because the type
      # is right there — no need to guess from the shape of the operand
      # expression. An earlier attempt did exactly that, in coro_transform,
      # by intercepting the `(hconv (pointer …) g)` that sem used to emit for
      # `g == nil` and pattern-matching the inner expression against a list of
      # value shapes (symbol, field, tupat…). Every new shape that could hold a
      # closure — a seq element read through an inlined `for`, say — had to be
      # added to that list. Comparing is the comparator's job.
      if not tryClosureCompare(c, dest, n):
        trFloatArith(c, dest, n)
    of AddX, SubX, MulX, NegX, LeX, LtX:
      trFloatArith(c, dest, n)
    of DivX, ModX:
      trDivMod(c, dest, n)
    of SuccX, PredX:
      genSuccPred(c, dest, n)
    of AndX, OrX:
      trShortCircuit(c, dest, n)
    of EnumtostrX:
      trEnumToStr c, dest, n
    of DelayX:
      trDelay(c, dest, n)
    of ErrX, SufX, AtX, DerefX, DotX, PatX, ParX, AddrX, NilX,
        InfX, NeginfX, NanX, FalseX, TrueX, XorX,
        NotX, SizeofX, CanFormCyclesX, SupportsCopyMemX, AlignofX, OffsetofX, OconstrX,
        AconstrX, BracketX, CurlyX, CurlyatX, OvfX,
        ShrX, ShlX, BitandX, BitorX, BitxorX,
        BitnotX, CastX,
        CchoiceX, OchoiceX, PragmaxX, QuotedX, HderefX,
        HaddrX, NewrefX, NewobjX, TupX, TupconstrX, TabconstrX,
        AshrX, BaseobjX, DconvX, HconvX, ConvX,
        CompilesX, StaticX, DeclaredX, DefinedX, ProccallX,
        AstToStrX, BindSymX, BindSymNameX, InstanceofX, HighX, LowX, UnpackX,
        FieldsX, FieldpairsX, IsmainmoduleX, InstantiationinfoX,
        DefaultobjX, DefaulttupX, DefaultdistinctX,
        Delay0X, SuspendX, DoX, TupatX, EmoveX,
        DestroyX, DupX, CopyX, WasmovedX, SinkhX, TraceX,
        InternalTypeNameX, InternalFieldPairsX, FailedX, IsX,
        EnvpX, KvX, ToClosureX, PluginCallX:
      trSons(c, dest, n)
  else:
    bug "unexpected ')' inside"

proc desugar*(pass: var Pass; activeChecks: set[CheckMode]; lifter: ref LiftingCtx) =
  var n = pass.n  # Extract cursor locally
  var c = Context(counter: 0, typeCache: createTypeCache(pass.bits), thisModuleSuffix: pass.moduleSuffix, activeChecks: activeChecks, pending: createTokenBuf(), constDecls: createTokenBuf(), bits: pass.bits,
                  pre: createTokenBuf(), lifter: lifter)
  c.typeCache.openScope()
  # Process the root `(stmts` manually (mirroring trSons' copyInto) but
  # keep it open until `pending` has been appended: an emitted close
  # cannot be rolled back under `-d:virtualParRi` (it seals the tag and
  # is elided), so the old "close, shrink away, re-close" dance is
  # impossible.
  assert n.stmtKind == StmtsS
  let rootTag = n.cursorTagId
  let rootInfo = n.info
  # The body is built aside so the `const`s hoisted out of it can be emitted
  # ahead of it: a `const` the C backend meets only after the function reading
  # it is a use before declaration.
  var body = createTokenBuf()
  n.into:
    while n.hasMore:
      trStmt c, body, n, isTopScope = true

  pass.dest.addParLe(rootTag, rootInfo)
  pass.dest.add c.constDecls
  pass.dest.add body
  pass.dest.add c.pending
  pass.dest.addParRi()

  c.typeCache.closeScope()
