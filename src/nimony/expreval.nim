#       Nimony
# (c) Copyright 2024 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

## expression evaluator for simple constant expressions, not meant to be complete

when defined(nimony):
  {.feature: "untyped".}
  {.feature: "lenientnils".}

import std / [assertions, syncio]
from std / os import `/`, absolutePath, parentDir, isAbsolute, getCurrentDir

include ".." / lib / nifprelude
import nimony_model, decls, programs, xints, semdata, renderer, builtintypes, typeprops, langmodes, typenav
import ".." / lib / symparser

type
  EvalContext* = object
    c: ptr SemContext
    trueValue, falseValue: Cursor
    expectedType*: TypeCursor # used as the result type when forwarding
                             # complex const initialisers (e.g. `block:`)
                             # to `executeExpr`. Default-constructed when
                             # no type context is available.
    noExecute*: bool         # when true the evaluator never shells out to
                             # `executeExpr` (which re-runs the full nimony
                             # pipeline in a sub-compile); anything that would
                             # need it yields a "cannot evaluate" result. Used
                             # by callers such as overload resolution that must
                             # stay in-process and cheap.
    keepEnumFields*: bool    # when true an enum constant folds to its field
                             # symbol (the canonical typed value) instead of
                             # collapsing to its bare ordinal, which would drop
                             # the enum type. Used when folding a `static` enum
                             # argument so a `const` alias canonicalizes to the
                             # same value as the literal field it names.
    bits: int                # target `int` width, for shift/bitnot masking.
                             # Cannot always come from `c`: that is nil for
                             # callers outside sem (hexer), which pass their
                             # own `Pass.bits` instead.

func isConstBoolValue*(n: Cursor): bool =
  n.exprKind in {TrueX, FalseX}

func isConstIntValue*(n: Cursor): bool =
  n.isIntLit

func isConstUIntValue*(n: Cursor): bool =
  n.kind == UIntLit

func isConstStringValue*(n: Cursor): bool =
  n.isStringLit

func isConstCharValue*(n: Cursor): bool =
  n.kind == CharLit

func initEvalContext*(c: ptr SemContext; noExecute = false; bits = 0): EvalContext =
  ## `bits` is the target `int` width. It defaults to the `SemContext`'s
  ## config; callers that have no `SemContext` must supply it themselves.
  result = EvalContext(c: c, noExecute: noExecute,
                       bits: if bits != 0: bits
                             elif c != nil: c.g.config.bits
                             else: 0)

proc error(c: var EvalContext, msg: string, info: NifLineInfo): Cursor =
  var buf = createTokenBuf(4)
  buf.addParLe nifpools.ErrT, info
  buf.addDotToken()
  buf.addStrLit msg
  buf.addParRi()
  result = cursorAt(buf, 0)

proc getTrueValue(c: var EvalContext): Cursor =
  if c.trueValue == default(Cursor):
    var buf = createTokenBuf(2)
    buf.addParLe(TrueX, NoLineInfo)
    buf.addParRi()
    c.trueValue = cursorAt(buf, 0)
  result = c.trueValue

proc getFalseValue(c: var EvalContext): Cursor =
  if c.falseValue == default(Cursor):
    var buf = createTokenBuf(2)
    buf.addParLe(FalseX, NoLineInfo)
    buf.addParRi()
    c.falseValue = cursorAt(buf, 0)
  result = c.falseValue

func getConstOrdinalValue*(val: Cursor): xint =
  case val.kind
  of CharLit:
    result = createXint val.uoperand
  of IntLit:
    result = createXint val.intVal
  of UIntLit:
    result = createXint val.uintVal
  of TagLit:
    case val.exprKind
    of FalseX:
      result = createXint(0'i64)
    of TrueX:
      result = createXint(1'i64)
    else:
      result = createNaN()
  else:
    result = createNaN()

proc singleToken*(c: var EvalContext; tok: NifToken): Cursor =
  var buf = createTokenBuf(1)
  buf.add tok
  result = cursorAt(buf, 0)

proc stringValue(c: var EvalContext; s: string; info: NifLineInfo): Cursor {.inline.} =
  var buf = createTokenBuf(2)
  buf.addStrLit(s, info)
  result = cursorAt(buf, 0)

proc intValue(c: var EvalContext; i: int64; info: NifLineInfo): Cursor {.inline.} =
  var buf = createTokenBuf(2)
  buf.addIntLit(i, info)
  result = cursorAt(buf, 0)

proc uintValue(c: var EvalContext; u: uint64; info: NifLineInfo): Cursor {.inline.} =
  var buf = createTokenBuf(2)
  buf.addUIntLit(u, info)
  result = cursorAt(buf, 0)

proc floatValue(c: var EvalContext; f: float; info: NifLineInfo): Cursor {.inline.} =
  var buf = createTokenBuf(2)
  buf.addFloatLit(f, info)
  result = cursorAt(buf, 0)

proc charValue(c: var EvalContext; ch: char; info: NifLineInfo): Cursor {.inline.} =
  var buf = createTokenBuf(2)
  buf.addCharLit(ch, info)
  result = cursorAt(buf, 0)

proc boolValue(c: var EvalContext; val: bool): Cursor {.inline.} =
  if val:
    result = getTrueValue(c)
  else:
    result = getFalseValue(c)

template error(msg: string; info: NifLineInfo) {.dirty.} =
  result = c.error(msg, info)

template cannotEval(n: Cursor) {.dirty.} =
  result = c.error("cannot evaluate expression at compile time: " & asNimCode(n), n.info)

proc eval*(c: var EvalContext; n: var Cursor): Cursor

proc findObjectField(objType: Cursor; fieldSym: SymId; typ: var Cursor; exported: var bool): bool

proc constSourceDir(info: NifLineInfo): string =
  ## Directory of the source file that a `slurp`/`staticRead` path is resolved
  ## against, mirroring `exprexec`'s `absoluteParentDir(getFile(info))`.
  ## `absolutePath`/`getCurrentDir` are `.raises`, so wrap them; on failure the
  ## empty result leaves the path CWD-relative.
  result = ""
  let fid = info.file
  try:
    if fid.isValid:
      result = realFile(pool.filenames[fid]).absolutePath().parentDir()
    else:
      result = getCurrentDir()
  except:
    result = ""

proc seqValue(c: var EvalContext; seqType, elems: Cursor; info: NifLineInfo): Cursor =
  ## Builds the constant value for a `seq[T]`. With `elems` nil it is the empty
  ## seq (`@[]`), `(oconstr seq[T] (kv len 0) (kv data (nil)))`. Otherwise
  ## `elems` is an evaluated `(aconstr (array T …) e1 … eN)` and the value is
  ## `(oconstr seq[T] (kv len N) (kv data (addr (aconstr (uarray T) e1 … eN))))`,
  ## the shape exprexec's sub-compile would serialise. The object-constructor
  ## type slot is later replaced by `annotateConstantType`, but the field
  ## symbols (`len`, `data`) must match the concrete `seq[T]` object so that
  ## `findObjectField` resolves them; they are read from the type itself.
  var t = skipModifier(seqType)
  # An instantiated `newSeqUninit[T]` has return type `seq[T]`, spelled as the
  # invocation `(at seq T)`; unwrap it to the generic `seq` head symbol. Its
  # object body carries the `len`/`data` field symbols, which are
  # instantiation-independent (`len.0`/`data.0`), so they match the concrete
  # `seq[T]` used later by `annotateConstantType`.
  if t.exprKind == AtX and not t.isSymbol:
    var head = t
    inc head # descend past the `at` tag to the `seq` head symbol
    if head.isSymbol:
      t = head
  var objBody = default(Cursor)
  if t.isSymbol:
    let res = tryLoadSym(t.symId)
    if res.status == LacksNothing:
      objBody = asTypeDecl(res.decl).body
  elif t.typeKind == ObjectT:
    objBody = t
  if cursorIsNil(objBody) or objBody.typeKind != ObjectT:
    return c.error("cannot evaluate seq at compile time", info)
  var lenSym = SymId(0)
  var dataSym = SymId(0)
  var walk = sub(objBody)
  skip walk # parent type
  var iter = initObjFieldIter()
  while nextField(iter, walk):
    let r = takeLocal(walk, SkipFinalParRi)
    if r.kind in {FldY, GfldY} and r.name.isSymbolDef:
      if lenSym == SymId(0): lenSym = r.name.symId
      elif dataSym == SymId(0): dataSym = r.name.symId
  if lenSym == SymId(0) or dataSym == SymId(0):
    return c.error("cannot evaluate seq at compile time", info)
  var count = 0
  if not cursorIsNil(elems):
    var e = elems
    e.into:
      skip e # array type
      while e.hasMore:
        inc count
        skip e
  var buf = createTokenBuf(16)
  buf.addParLe(OconstrX, info)
  buf.addSubtree seqType # type slot, replaced by `annotateConstantType`
  buf.copyIntoKind(KvU, info):
    buf.addSymUse(lenSym, info)
    buf.addIntLit(count, info)
  buf.copyIntoKind(KvU, info):
    buf.addSymUse(dataSym, info)
    if count == 0:
      buf.copyIntoKind(NilX, info): discard
    else:
      var e = elems
      buf.copyIntoKind(AddrX, info):
        buf.copyIntoKind(AconstrX, info):
          e.into:
            var arrType = e
            inc arrType # past the `array` tag to the element type
            buf.copyIntoKind(UarrayT, info):
              buf.addSubtree arrType
            skip e # array type
            while e.hasMore:
              buf.takeTree e
  buf.addParRi() # oconstr
  result = cursorAt(buf, 0)

func isPlainArrayValue(n: Cursor): bool =
  ## True for an evaluated `(aconstr (array T …) e1 … eN)` without indexed
  ## `(kv i e)` entries, the only array shape `seqValue` turns into a seq.
  result = n.exprKind == AconstrX
  if result:
    var e = n
    e.peekInto:
      result = e.typeKind == ArrayT
      skip e
      while result and e.hasMore:
        if e.substructureKind == KvU: result = false
        skip e

proc executeRetType(c: EvalContext; routineRetType: TypeCursor): Cursor =
  ## Pick the result type passed to `executeExpr`. A concrete routine return
  ## type is used as-is; `auto`, `untyped`, or generic returns fall back to
  ## `expectedType`, and finally to `auto` so an untyped plugin can expand
  ## first and the sub-compile can infer the serialised type.
  result = skipModifier(routineRetType)
  if result.typeKind in {AutoT, UntypedT} or containsGenericParams(result):
    if not cursorIsNil(c.expectedType):
      result = skipModifier(c.expectedType)
    elif c.c != nil:
      result = c.c[].types.autoType

proc pluginExecuteRetType(c: EvalContext; templateSym: Cursor): Cursor =
  ## Result type for re-driving a parked `(pluginCall <template> …)` through
  ## `executeExpr`, mirroring `forwardToExecute`.
  if templateSym.kind == Symbol:
    let res = tryLoadSym(templateSym.symId)
    if res.status == LacksNothing and res.decl.symKind in RoutineKinds:
      result = executeRetType(c, asRoutine(res.decl).retType)
      return
  if not cursorIsNil(c.expectedType):
    result = skipModifier(c.expectedType)
  elif c.c != nil:
    result = c.c[].types.autoType
  else:
    result = default(Cursor)

proc forwardToExecute(c: var EvalContext; n: Cursor; routine: Routine;
                      args: var Cursor): Cursor =
  ## Reconstructs `(call routine args...)` from `args` (positioned at the first
  ## argument) and runs it through `executeExpr`'s sub-compile. Used as the
  ## fallback for calls that `evalCall` cannot fold in-process.
  if c.c == nil or c.c.executeExpr == nil or c.noExecute:
    return c.error("cannot evaluate expression at compile time: " & asNimCode(n), n.info)
  # Forward args to `executeExpr` verbatim. Running `eval` here would strip
  # distinct/conversion wrappers (e.g. `TagId(1)` → `1`), and the sub-compile
  # would then fail to match the callee's formal parameter types.
  # `executeExpr` re-runs the full nimony pipeline and can resolve constants
  # itself via `rewriteSymsToIdents`.
  var evaluatedCall = createTokenBuf(16)
  evaluatedCall.addParLe CallS, n.info
  evaluatedCall.addSymUse routine.name.symId, n.info
  while args.hasMore:
    evaluatedCall.takeTree args
  evaluatedCall.addParRi()

  var resultBuf = createTokenBuf(12)
  assert c.c.executeExpr != nil
  # Prefer the routine's concrete return type so nested calls inside a
  # distinct conversion (e.g. `Answer(int.fourtytwo)`) are not serialised
  # with the outer const's type. Keep `expectedType` for generic return
  # types such as `@[]` → `newSeqUninit[T](0)` where T comes from context.
  let retType = executeRetType(c, routine.retType)
  let errorMsg = c.c.executeExpr(c.c[], cursorAt(evaluatedCall, 0),
                                 retType, resultBuf, n.info)
  if errorMsg.len == 0:
    result = cursorAt(resultBuf, 0)
  else:
    result = c.error("cannot evaluate expression at compile time: " & asNimCode(n) & "\n\n" & errorMsg, n.info)

proc evalEnumToStr(c: var EvalContext; n: Cursor): Cursor =
  ## `(enumtostr x)`: the string of the enum field `x` folds to. Anything else
  ## (`$E(i)`) goes to the sub-compile, which lowers it like any other module.
  var x = n.childCursor
  let keep = c.keepEnumFields
  c.keepEnumFields = true
  let v = eval(c, x)
  c.keepEnumFields = keep
  var field = default(LoadResult)
  if v.kind == Symbol:
    field = tryLoadSym(v.symId)
  if field.status == LacksNothing and field.decl.symKind == EfldY:
    var name = asLocal(field.decl).val
    inc name # the field's ordinal value
    skip name
    result = name
  elif c.c == nil or c.c.executeExpr == nil or c.noExecute:
    cannotEval(n)
  else:
    var resultBuf = createTokenBuf(12)
    let retType = c.c[].types.stringType
    let errorMsg = c.c.executeExpr(c.c[], n, retType, resultBuf, n.info)
    if errorMsg.len == 0:
      result = cursorAt(resultBuf, 0)
    else:
      result = c.error("cannot evaluate expression at compile time: " &
        asNimCode(n) & "\n\n" & errorMsg, n.info)

proc evalCall(c: var EvalContext; n: Cursor): Cursor =
  var callee = n
  inc callee
  if callee.kind != Symbol:
    # Only explicit generic instantiation `(at T U ...)` needs the sub-compile.
    # Other non-symbol callees (e.g. infix `shl` before overload resolution)
    # are handled elsewhere or via `cannotEval` + `semEnumOrdinalValue`.
    if callee.exprKind != AtX:
      cannotEval(n)
      return
    if c.c == nil or c.c.executeExpr == nil or c.noExecute:
      cannotEval(n)
      return
    var resultBuf = createTokenBuf(12)
    let retType =
      if not cursorIsNil(c.expectedType): skipModifier(c.expectedType)
      else: c.c[].types.autoType
    let errorMsg = c.c.executeExpr(c.c[], n, retType, resultBuf, n.info)
    if errorMsg.len == 0:
      result = cursorAt(resultBuf, 0)
    else:
      result = c.error("cannot evaluate expression at compile time: " & asNimCode(n) & "\n\n" & errorMsg, n.info)
    return
  let res = tryLoadSym(callee.symId)
  if res.status != LacksNothing or not isRoutine(res.decl.symKind):
    cannotEval(n)
    return
  let routine = asRoutine(res.decl)
  var op = ""
  var pragmas = routine.pragmas
  if pragmas.substructureKind == PragmasU:
    pragmas.peekInto:
      while pragmas.hasMore:
        var prag = pragmas
        if prag.pragmaKind == SemanticsP:
          inc prag
          if prag.isIdent or prag.isStringLit:
            op = pool.strings[prag.strId]
            break
        skip pragmas
  var args = n
  args.peekInto:
    skip args # the callee
    case op
    of "string.&":
      let a = eval(c, args)
      let b = eval(c, args)
      if a.kind != StrLit or b.kind != StrLit or args.hasMore:
        cannotEval(n)
        return
      let val = pool.strings[a.strId] & pool.strings[b.strId]
      result = stringValue(c, val, n.info)
    of "string.==":
      let a = eval(c, args)
      let b = eval(c, args)
      if a.kind != StrLit or b.kind != StrLit or args.hasMore:
        cannotEval(n)
        return
      let val = pool.strings[a.strId] == pool.strings[b.strId]
      result = boolValue(c, val)
    of "string.len":
      let a = eval(c, args)
      if a.kind != StrLit or args.hasMore:
        cannotEval(n)
        return
      let val = pool.strings[a.strId].len
      result = intValue(c, val, n.info)
    of "slurp":
      # `slurp`/`staticRead` reads a file at compile time. Fold it natively so
      # a small file (e.g. `doc/version.md`) does not trigger a full nested
      # sub-compile. Paths are resolved relative to the source file, matching
      # `exprexec`'s sub-compile behaviour. A file that cannot be read is an
      # error at the call, as in Nim 2.
      if c.c == nil or c.noExecute:
        # No `SemContext` to record the file dependency in (hexer/FIR
        # callers): leave the call to `slurp`'s body, a runtime `readFile`.
        cannotEval(n)
        return
      let a = eval(c, args)
      if a.kind != StrLit or args.hasMore:
        cannotEval(n)
        return
      let relPath = pool.strings[a.strId]
      let full = if isAbsolute(relPath): relPath
                 else: constSourceDir(n.info) / relPath
      try:
        let contents = readFile(full)
        # Same bookkeeping as a plugin's `dependsOn`: without it the module's
        # `.s.nif` is never rebuilt when the file changes (nim-lang/nimony#1378).
        recordFileDep c.c[], full
        result = stringValue(c, contents, n.info)
      except:
        result = c.error("cannot open file: " & relPath, n.info)
    of "newSeqUninit":
      # `@[]` lowers to `newSeqUninit[T](0)`. Fold the empty case natively to an
      # empty `seq[T]` value; a non-zero size yields uninitialised memory and
      # cannot be a constant, so forward it to the sub-compile instead.
      var probe = args
      let sz = eval(c, probe)
      if isConstIntValue(sz) and sz.intVal == 0 and not probe.hasMore:
        result = seqValue(c, skipModifier(routine.retType), default(Cursor), n.info)
      else:
        result = forwardToExecute(c, n, routine, args)
    of "arrayToSeq":
      # `@[a, b, …]` on a constant array: build the seq value in-process.
      # A sub-compile per `@` costs a full native build, which made const
      # tables of seqs take minutes.
      var probe = args
      let arr = eval(c, probe)
      if isPlainArrayValue(arr) and not probe.hasMore:
        result = seqValue(c, skipModifier(routine.retType), arr, n.info)
      else:
        result = forwardToExecute(c, n, routine, args)
    else:
      result = forwardToExecute(c, n, routine, args)

func signedWidth(c: EvalContext; t: Cursor): int =
  ## The bit width of the integer type `t`: `(i 8)`, or `(i -1)` for
  ## `int`, which is as wide as the target's pointer.
  var w = t
  inc w
  result = if w.kind == IntLit and w.intVal > 0: int(w.intVal) else: c.bits

func fitsSigned(v: int64; width: int): bool =
  ## A constant outside its type would be a different value at run time,
  ## where signed arithmetic wraps: `127'i8 + 1'i8` is an overflow.
  result = width >= 64 or
    (v >= -(1'i64 shl (width - 1)) and v <= (1'i64 shl (width - 1)) - 1)

template evalOrdBinOp(c: var EvalContext; n: var Cursor; opr: untyped) {.dirty.} =
  let orig = n
  var isSigned = false
  var a = createNaN()
  var b = createNaN()
  var width = 64
  n.into:
    isSigned = n.typeKind == IntT
    width = signedWidth(c, n)
    skip n, SkipType # type
    a = getConstOrdinalValue propagateError eval(c, n)
    b = getConstOrdinalValue propagateError eval(c, n)
    if n.hasMore: skip n # the `.` of a proven divisor (doc/tags.md)
  if not isNaN(a) and not isNaN(b):
    var err = false
    if isSigned:
      let ri = asSigned(opr(a, b), err)
      if err or not fitsSigned(ri, width):
        error "expression overflow at compile time: " & asNimCode(orig), orig.info
      else:
        result = intValue(c, ri, orig.info)
    else:
      let ua = asUnsigned(a, err)
      let ub = asUnsigned(b, err)
      if err or (ub == 0'u64 and orig.exprKind in {DivX, ModX}):
        error "expression overflow at compile time: " & asNimCode(orig), orig.info
      else:
        # unsigned arithmetic wraps around, as at run time
        result = uintValue(c, asUnsigned(mask(createXint(opr(ua, ub)), width), err), orig.info)
  else:
    cannotEval orig

template evalSuccPred(c: var EvalContext; n: var Cursor; opr: untyped) {.dirty.} =
  ## `(succ T x y?)` / `(pred T x y?)`: like `add`/`sub` with a step of 1 when
  ## none is given, and for a `range` `T` the result has to lie in the range.
  let orig = n
  var a = createNaN()
  var b = createXint(1'i64)
  var base = default(Cursor)
  var lo = createNaN()
  var hi = createNaN()
  n.into:
    base = toTypeImpl(n)
    if base.typeKind == RangetypeT:
      var r = base
      inc r
      base = r
      skip r # base type
      if r.kind == IntLit: lo = createXint(r.intVal)
      elif r.kind == UIntLit: lo = createXint(r.uintVal)
      inc r
      if r.kind == IntLit: hi = createXint(r.intVal)
      elif r.kind == UIntLit: hi = createXint(r.uintVal)
    skip n, SkipType # type
    a = getConstOrdinalValue propagateError eval(c, n)
    if n.hasMore:
      b = getConstOrdinalValue propagateError eval(c, n)
  if not isNaN(a) and not isNaN(b):
    let rx = opr(a, b)
    var err = false
    if (not isNaN(lo) and rx < lo) or (not isNaN(hi) and hi < rx):
      error "value out of range: " & asNimCode(orig), orig.info
    elif base.typeKind == IntT:
      let ri = asSigned(rx, err)
      if err or not fitsSigned(ri, signedWidth(c, base)):
        error "expression overflow at compile time: " & asNimCode(orig), orig.info
      else:
        result = intValue(c, ri, orig.info)
    elif base.typeKind == UIntT:
      let ru = opr(asUnsigned(a, err), asUnsigned(b, err))
      if err:
        error "expression overflow at compile time: " & asNimCode(orig), orig.info
      else:
        result = uintValue(c, asUnsigned(mask(createXint(ru), signedWidth(c, base)), err), orig.info)
    else:
      let ru = asUnsigned(rx, err)
      if err:
        error "expression overflow at compile time: " & asNimCode(orig), orig.info
      else:
        result = uintValue(c, ru, orig.info)
  else:
    cannotEval orig

template evalFloatBinOp(c: var EvalContext; n: var Cursor; opr: untyped) {.dirty.} =
  let orig = n
  var a = default(Cursor)
  var b = default(Cursor)
  n.into:
    skip n, SkipType # type
    a = propagateError eval(c, n)
    b = propagateError eval(c, n)
  if a.kind == FloatLit and b.kind == FloatLit:
    let rf = opr(a.floatVal, b.floatVal)
    result = floatValue(c, rf, orig.info)
  else:
    cannotEval orig

func nilOrder(val: Cursor): xint =
  ## The place of a pointer constant in a comparison with `nil`: 0 for `nil`
  ## itself, 1 for a string literal. An `addr` has none: `addr p[0]` is `nil`
  ## for a `nil` `p`.
  if val.exprKind == NilX: result = zero()
  elif val.isStringLit: result = createXint(1'i64)
  else: result = createNaN()

proc skipPtrConv(n: Cursor): Cursor =
  ## The operand of conversions to a pointer type, which keep whether it is `nil`.
  result = n
  while result.exprKind in {ConvX, HconvX}:
    var operand = result.childCursor
    var isDistinct = false
    let target = toTypeImpl(skipDistinct(operand, isDistinct))
    if target.typeKind notin {CstringT, PointerT, PtrT, RefT}: break
    skip operand
    result = operand

template evalCmpOp(c: var EvalContext; n: var Cursor; opr: untyped) {.dirty.} =
  let orig = n
  n.into:
    let t = n
    skip n, SkipType # type
    if t.typeKind == FloatT:
      let a = propagateError eval(c, n)
      let b = propagateError eval(c, n)
      if a.kind == FloatLit and b.kind == FloatLit:
        let rf = opr(a.floatVal, b.floatVal)
        result = boolValue(c, rf)
      else:
        cannotEval orig
    else:
      var opA = skipPtrConv(n)
      skip n
      var opB = skipPtrConv(n)
      skip n
      let va = propagateError eval(c, opA)
      let vb = propagateError eval(c, opB)
      let withNil = va.exprKind == NilX or vb.exprKind == NilX
      let a = if withNil: nilOrder(va) else: getConstOrdinalValue(va)
      let b = if withNil: nilOrder(vb) else: getConstOrdinalValue(vb)
      if not isNaN(a) and not isNaN(b):
        let rx = opr(a, b)
        result = boolValue(c, rx)
      else:
        cannotEval orig

template evalBinOp(c: var EvalContext; n: var Cursor; opr: untyped) {.dirty.} =
  var t = n
  inc t
  if t.typeKind == FloatT:
    evalFloatBinOp(c, n, opr)
  else:
    evalOrdBinOp(c, n, opr)

template evalOrdUnOp(c: var EvalContext; n: var Cursor; opr: untyped) {.dirty.} =
  let orig = n
  var isSigned = false
  var a = createNaN()
  var width = 64
  n.into:
    isSigned = n.typeKind == IntT
    if isSigned: width = signedWidth(c, n)
    skip n, SkipType # type
    a = getConstOrdinalValue propagateError eval(c, n)
  if not isNaN(a):
    let rx = opr(a)
    var err = false
    if isSigned:
      let ri = asSigned(rx, err)
      if err or not fitsSigned(ri, width):
        error "expression overflow at compile time: " & asNimCode(orig), orig.info
      else:
        result = intValue(c, ri, orig.info)
    else:
      let ru = asUnsigned(rx, err)
      if err:
        error "expression overflow at compile time: " & asNimCode(orig), orig.info
      else:
        result = uintValue(c, ru, orig.info)
  else:
    cannotEval orig

template evalFloatUnOp(c: var EvalContext; n: var Cursor; opr: untyped) {.dirty.} =
  let orig = n
  var a = default(Cursor)
  n.into:
    skip n, SkipType # type
    a = propagateError eval(c, n)
  if a.kind == FloatLit:
    let rf = opr(a.floatVal)
    result = floatValue(c, rf, orig.info)
  else:
    cannotEval orig

template evalUnOp(c: var EvalContext; n: var Cursor; opr: untyped) {.dirty.} =
  var t = n
  inc t
  if t.typeKind == FloatT:
    evalFloatUnOp(c, n, opr)
  else:
    evalOrdUnOp(c, n, opr)

template evalShiftOp(c0: var EvalContext; n: var Cursor; opr: untyped) {.dirty.} =
  let orig = n
  var isSigned = false
  var bits = c0.bits
  var a = createNaN()
  var b = createNaN()
  n.into:
    isSigned = n.typeKind == IntT
    case n.typeKind
    of IntT, UIntT:
      n.into:
        bits = typebits(n.load)
        while n.hasMore: skip n
    else:
      error "expected int or uint type for shift operation, got: " & typeToString(n), n.info
    a = getConstOrdinalValue propagateError eval(c0, n)
    b = getConstOrdinalValue propagateError eval(c0, n)
  if not isNaN(a) and not isNaN(b):
    var err = false
    var operand = asSigned(b, err)
    if err or operand > high(int).int64:
      error "expression overflow at compile time: " & asNimCode(orig), orig.info
    # `shl` drops the bits shifted out of the type, as at run time
    let rx = mask(if orig.exprKind == ShlX: shlWrap(a, operand.int) else: opr(a, operand.int),
                  bits, isSigned)
    if isSigned:
      let ri = asSigned(rx, err)
      if err:
        error "expression overflow at compile time: " & asNimCode(orig), orig.info
      else:
        result = intValue(c0, ri, orig.info)
    else:
      let ru = asUnsigned(rx, err)
      if err:
        error "expression overflow at compile time: " & asNimCode(orig), orig.info
      else:
        result = uintValue(c0, ru, orig.info)
  else:
    cannotEval orig

template evalBitnot(c0: var EvalContext; n: var Cursor) {.dirty.} =
  let orig = n
  var isSigned = false
  var bits = c0.bits
  var a = createNaN()
  n.into:
    isSigned = n.typeKind == IntT
    case n.typeKind
    of IntT, UIntT:
      n.into:
        bits = typebits(n.load)
        while n.hasMore: skip n
    else:
      error "expected int or uint type for shl, got: " & typeToString(n), n.info
    a = getConstOrdinalValue propagateError eval(c, n)
  if not isNaN(a):
    var err = false
    let rx = mask(not a, bits, isSigned)
    if isSigned:
      let ri = asSigned(rx, err)
      if err:
        error "expression overflow at compile time: " & asNimCode(orig), orig.info
      else:
        result = intValue(c, ri, orig.info)
    else:
      let ru = asUnsigned(rx, err)
      if err:
        error "expression overflow at compile time: " & asNimCode(orig), orig.info
      else:
        result = uintValue(c, ru, orig.info)
  else:
    cannotEval orig

proc ordinalImpl(typ: Cursor): Cursor =
  ## The implementation of a set element type, with `distinct` layers removed.
  result = toTypeImpl(typ)
  while result.typeKind == DistinctT: result = toTypeImpl(result.childCursor)

proc intToToken(result: var TokenBuf; x: int; typ: Cursor) =
  let typ = ordinalImpl(typ)
  case typ.typeKind
  of RangetypeT:
    result.intToToken x, typ.childCursor
  of IntT, EnumT, HoleyEnumT, AnumT:
    result.addIntLit x
  of UIntT:
    result.addUIntLit uint x
  of CharT:
    result.addCharLit(char x, NoLineInfo)
  of BoolT:
    result.addParPair(if x != 0: TrueX else: FalseX)
  else:
    assert false, "Got unexpected type: " & toString(typ)

proc runToTokens(result: var TokenBuf; first, last: int; elementTyp: Cursor) =
  ## Emits the elements `first..last`: one by one for a short run, as a range otherwise.
  if last - first < 4:
    for k in first .. last:
      result.intToToken k, elementTyp
  else:
    result.addParLe RangeU
    result.intToToken first, elementTyp
    result.intToToken last, elementTyp
    result.addParRi

proc bitsetOffset*(baseType: Cursor): xint

proc bitSetToTokens(result: var TokenBuf; x: seq[uint8]; elementTyp: Cursor; info: NifLineInfo) =
  result.addParLe SetconstrX, info
  result.copyInto(TagId(SetT), NoLineInfo):
    result.addSubtree elementTyp

  let bitCount = x.len * 8
  var err = false
  let first = int asSigned(bitsetOffset(elementTyp), err)
  var start = first - 1 # first element of the run being collected, below `first` outside of a run
  for val in first ..< first + bitCount:
    let bit = val - first
    if (x[bit shr 3] and (1'u8 shl (bit and 7))) != 0:
      if start < first: start = val
    elif start >= first:
      runToTokens result, start, val - 1, elementTyp
      start = first - 1
  if start >= first:
    # the run reaches the last bit, so no zero bit ended it
    runToTokens result, start, first + bitCount - 1, elementTyp

  result.addParRi

proc evalBitSetImpl(n, typ: Cursor; bits: int): seq[uint8]

proc evalOrdinal(c: ptr SemContext, n: Cursor; bits = 0): xint

proc evalInSet(c: var EvalContext; n: var Cursor): Cursor =
  let orig = n
  var a = default(Cursor)
  var b = createNaN()
  n.into:
    assert n.typeKind == SetT
    skip n # skip type
    # Each operand is read through a copy and skipped structurally: an operand
    # that does not fold leaves its cursor wherever it gave up, and `into`
    # insists on the whole node being consumed.
    var operand = n
    a = eval(c, operand)
    skip n
    b = evalOrdinal(nil, n, c.bits)
    skip n # skips b
  if a.exprKind != SetconstrX or b.isNaN:
    cannotEval orig
    return

  var isInSet = false
  a.peekInto:
    skip a # skip set type
    while a.hasMore:
      if a.substructureKind == RangeU:
        var xa = createNaN()
        var xb = createNaN()
        a.into:
          xa = evalOrdinal(nil, a, c.bits)
          skip a
          xb = evalOrdinal(nil, a, c.bits)
          skip a
        if b >= xa and b <= xb:
          isInSet = true
          break
      else:
        let xa = evalOrdinal(nil, a, c.bits)
        if xa == b:
          isInSet = true
          break
        skip a

  result = boolValue(c, isInSet)

func countSetBits(x: uint8): uint8 {.inline.} =
  # Previously realised via a 256-entry lookup table built in a `const block:`
  # but that forced `expreval.eval` to shell out to `executeExpr` at sem time
  # (the only const on this path, ~6s per clean rebuild). A straightforward
  # per-byte formula is fine for set cardinality.
  ( x and 0b00000001'u8) +
    ((x and 0b00000010'u8) shr 1) +
    ((x and 0b00000100'u8) shr 2) +
    ((x and 0b00001000'u8) shr 3) +
    ((x and 0b00010000'u8) shr 4) +
    ((x and 0b00100000'u8) shr 5) +
    ((x and 0b01000000'u8) shr 6) +
    ((x and 0b10000000'u8) shr 7)

func bitSetCard(x: seq[uint8]): BiggestInt =
  result = 0
  for it in x:
    result.inc int(countSetBits(it))

proc evalCardSet(c: var EvalContext; n: var Cursor): Cursor =
  let info = n.info
  let orig = n
  var a = default(Cursor)
  n.into:
    assert n.typeKind == SetT
    skip n # skip type
    a = eval(c, n)
  if a.exprKind != SetconstrX:
    # a set only known at run time
    cannotEval orig
    return
  var typeA = a
  inc typeA

  let setA = evalBitSetImpl(a, typeA, c.bits)
  result = intValue(c, bitSetCard(setA), info)

proc evalSetOp(c: var EvalContext; n: var Cursor; op: ExprKind): Cursor =
  let info = n.info
  let orig = n
  var elementTyp = default(Cursor)
  var a = default(Cursor)
  var b = default(Cursor)
  n.into:
    assert n.typeKind == SetT
    elementTyp = n
    inc elementTyp
    skip n # skip type
    a = eval(c, n)
    b = eval(c, n)
  if a.exprKind != SetconstrX or b.exprKind != SetconstrX:
    # a set only known at run time
    cannotEval orig
    return
  var typeA = a
  inc typeA
  var typeB = b
  inc typeB
  assert sameTrees(typeA, typeB)  # must be the same type
  let setA = evalBitSetImpl(a, typeA, c.bits)
  let setB = evalBitSetImpl(b, typeB, c.bits)
  assert setA.len == setB.len
  var setRes = newSeq[uint8](setA.len)
  case op
  of PlussetX:
    for i in 0 ..< setA.len:
      setRes[i] = setA[i] or setB[i]
  of MinussetX:
    for i in 0 ..< setA.len:
      setRes[i] = setA[i] and not setB[i]
  of XorsetX:
    for i in 0 ..< setA.len:
      setRes[i] = setA[i] xor setB[i]
  of MulsetX:
    for i in 0 ..< setA.len:
      setRes[i] = setA[i] and setB[i]
  of EqsetX, LesetX, LtsetX:
    var isSubset = true
    var isEqual = true
    for i in 0 ..< setA.len:
      if (setA[i] and not setB[i]) != 0'u8: isSubset = false
      if setA[i] != setB[i]: isEqual = false
    case op
    of EqsetX: return boolValue(c, isEqual)
    of LesetX: return boolValue(c, isSubset)
    else: return boolValue(c, isSubset and not isEqual)
  else:
    assert false, "unexpected operation: " & $op

  var buf = createTokenBuf()
  buf.bitSetToTokens(setRes, elementTyp, info)
  result = cursorAt(buf, 0)

proc typeBits(typ: Cursor; bits: int): int =
  ## The `N` of `(f N)` / `(i N)` / `(u N)`, also under `distinct`; `bits` for
  ## the platform-width `-1`.
  result = -1
  var typ = typ
  while typ.typeKind in {DistinctT, RangetypeT, EnumT, HoleyEnumT, AnumT}:
    typ = toTypeImpl(typ.childCursor) # the base type holds the bits
  if typ.kind == TagLit and typ.typeKind in {FloatT, IntT, UIntT, CharT}:
    var b = typ
    inc b
    if b.kind == IntLit:
      result = int(b.intVal)
      if result <= 0: result = bits

proc exprType(c: EvalContext; n: Cursor): Cursor =
  ## The type of `n` before evaluation.
  var types = createTypeCache(c.bits)
  types.openScope() # for the locals `n` declares
  result = skipModifier(getType(types, n))

proc operandBits(c: var EvalContext; n: Cursor): int =
  ## The bit width of the cast operand `n` before evaluation, from its type, or
  ## -1. The evaluated value has lost it: `0.25'f32` and `0.25` evaluate alike,
  ## but their bit patterns do not. Integers too.
  if n.kind == Symbol:
    result = -1
    let res = tryLoadSym(n.symId)
    if res.status == LacksNothing and res.decl.symKind in {ConstY, LetY, VarY, GletY, GvarY, EfldY}:
      result = typeBits(toTypeImpl(asLocal(res.decl).typ), c.bits)
  else:
    result = typeBits(toTypeImpl(exprType(c, n)), c.bits)

proc evalCast(c: var EvalContext; typ, val, opnd, nOrig: Cursor): Cursor =
  ## `opnd` is the operand before evaluation: a cast is a bit reinterpretation,
  ## so the widths on both sides matter, not only the values.
  var targetType = toTypeImpl(typ)
  while targetType.typeKind == DistinctT:
    targetType = toTypeImpl(targetType.childCursor)
  let dtk = targetType.typeKind
  if dtk == FloatT:
    let tb = typeBits(targetType, c.bits)
    if val.kind == FloatLit:
      if operandBits(c, opnd) == tb: result = val
      else: cannotEval nOrig
    elif val.isIntLit or val.kind == UIntLit:
      var bits = if val.isIntLit: cast[uint64](val.intVal) else: val.uintVal
      # The source's bit pattern; a wider target's remaining bits are zeroed.
      let sb = operandBits(c, opnd)
      if sb > 0 and sb < 64: bits = bits and ((1'u64 shl sb) - 1'u64)
      if tb == 32:
        result = floatValue(c, float64(cast[float32](uint32(bits and 0xffffffff'u64))), nOrig.info)
      elif tb == 64:
        result = floatValue(c, cast[float64](bits), nOrig.info)
      else:
        cannotEval nOrig
    else:
      cannotEval nOrig
  elif dtk in {IntT, UIntT}:
    if val.kind == FloatLit:
      # The float's bit pattern: a narrower target keeps its low bytes, as
      # `copyMem` of the target's size does at run time on a little-endian
      # target; a wider target's remaining bits are zeroed.
      let sb = operandBits(c, opnd)
      let tb = typeBits(targetType, c.bits)
      var bits = if sb == 32: uint64(cast[uint32](float32(val.floatVal)))
                 else: cast[uint64](val.floatVal)
      if sb notin [32, 64] or tb <= 0:
        cannotEval nOrig
      else:
        if tb < 64: bits = bits and ((1'u64 shl tb) - 1'u64)
        if dtk == UIntT: result = uintValue(c, bits, nOrig.info)
        else:
          if tb < 64 and (bits shr (tb - 1)) != 0'u64: bits = bits or not ((1'u64 shl tb) - 1'u64)
          result = intValue(c, cast[int64](bits), nOrig.info)
    else:
      var x = getConstOrdinalValue(val)
      let isAddress = val.exprKind == CastX
      if isAddress:
        # a pointer constant `cast[ptr U](n)`: the address `n`, pointer-wide
        var address = val.childCursor
        skip address # pointer type
        x = getConstOrdinalValue(address)
      if isNaN(x):
        cannotEval nOrig
      else:
        let sb = if isAddress: c.bits else: operandBits(c, opnd)
        let tb = typeBits(targetType, c.bits)
        if sb > 0:
          # The source's bit pattern; a wider target's remaining bits are
          # zeroed, a narrower one keeps the low bytes.
          var err = false
          var bits = if x.isNegative: cast[uint64](asSigned(x, err)) else: asUnsigned(x, err)
          if sb < 64: bits = bits and ((1'u64 shl sb) - 1'u64)
          if tb < 64: bits = bits and ((1'u64 shl tb) - 1'u64)
          if err: cannotEval nOrig
          elif dtk == UIntT: result = uintValue(c, bits, nOrig.info)
          else:
            if tb < 64 and (bits shr (tb - 1)) != 0'u64: bits = bits or not ((1'u64 shl tb) - 1'u64)
            result = intValue(c, cast[int64](bits), nOrig.info)
        else:
          var err = false
          if dtk == IntT:
            let i = asSigned(x, err)
            if err: cannotEval nOrig
            else: result = intValue(c, i, nOrig.info)
          else:
            let u = asUnsigned(x, err)
            if err: cannotEval nOrig
            else: result = uintValue(c, u, nOrig.info)
  elif dtk == CharT:
    # the low byte, as a cast to `uint8` keeps it
    var byteType = createTokenBuf(3)
    byteType.addParLe(UT, nOrig.info)
    byteType.addIntLit(8, nOrig.info)
    byteType.addParRi()
    result = evalCast(c, cursorAt(byteType, 0), val, opnd, nOrig)
    if result.kind == UIntLit:
      result = charValue(c, char(result.uintVal and 0xff'u64), nOrig.info)
  elif dtk == BoolT:
    let x = getConstOrdinalValue(val)
    if isNaN(x):
      cannotEval nOrig
    else:
      result = boolValue(c, x != zero())
  elif dtk in {EnumT, HoleyEnumT, AnumT}:
    let x = getConstOrdinalValue(val)
    if isNaN(x):
      cannotEval nOrig
    else:
      result = val
  elif dtk in {PointerT, PtrT, RefT, CstringT}:
    if val.exprKind == NilX:
      result = val
    elif val.exprKind == AddrX:
      # `cast[ptr U](addr X)` is a pure pointer retag at compile time —
      # preserve the cast wrapper so the new (declared) pointer type flows
      # to codegen. Lengc turns it into `(U*)&X`, which C accepts as a
      # constant initializer for a static.
      result = nOrig
    elif dtk in {PointerT, PtrT} and (val.isIntLit or val.kind == UIntLit):
      # `cast[ptr U](32512)`: an address given as a number, kept as a cast
      # of the folded number
      var buf = createTokenBuf(4)
      buf.addParLe(CastX, nOrig.info)
      buf.addSubtree typ
      buf.addSubtree val
      buf.addParRi()
      result = cursorAt(buf, 0)
    else:
      cannotEval nOrig
  else:
    cannotEval nOrig

proc truncFloat(c: var EvalContext; intType: Cursor; f: float64; n: Cursor): Cursor =
  ## `f` converted to the integer type `intType`: truncates toward zero; a value
  ## the type cannot hold does not fold. `-half - 1.0` rounds to `-half` at 64
  ## bits, hence `f == -half`.
  let half = float64(1'u64 shl (signedWidth(c, intType) - 1))
  if intType.typeKind == IntT and (f == -half or f > -half - 1.0) and f < half:
    result = intValue(c, int64(f), n.info)
  elif intType.typeKind == UIntT and f > -1.0 and f < 2.0 * half:
    result = uintValue(c, uint64(f), n.info)
  else:
    cannotEval n

proc evalImpl(c: var EvalContext; n: var Cursor): Cursor

proc eval*(c: var EvalContext; n: var Cursor): Cursor =
  ## Folds `n` and moves past it, whether it folded or not: an operand that
  ## does not fold leaves the cursor wherever the evaluation gave up, and every
  ## caller walking a node's children needs the next one, not that place.
  var operand = n
  result = evalImpl(c, operand)
  skip n
  # `(inf)`, `(neginf)` and `(nan)` are how NIF spells a non-finite float
  # literal, e.g. in a sub-compile's result; fold them as the float they are.
  case result.exprKind
  of InfX: result = floatValue(c, Inf, result.info)
  of NeginfX: result = floatValue(c, -Inf, result.info)
  of NanX: result = floatValue(c, NaN, result.info)
  else:
    if (result.kind == Symbol and not c.keepEnumFields) or result.exprKind in {ConvX, HconvX}:
      # a sub-compile spells an enum value as its field, and a value of a
      # range or distinct type as a conversion
      var value = result
      result = evalImpl(c, value)

proc evalImpl(c: var EvalContext; n: var Cursor): Cursor =
  result = default(Cursor)
  template propagateError(r: Cursor): Cursor =
    let val = r
    if val.isTagLit and val.cursorTagId == nifpools.ErrT:
      return val
    else:
      val
  case n.kind
  of Ident:
    error "cannot evaluate undeclared ident: " & pool.strings[n.strId], n.info
    inc n
  of Symbol:
    let symId = n.symId
    let info = n.info
    let symCursor = n
    inc n
    let sym = tryLoadSym(symId)
    if sym.status == LacksNothing:
      var local = asLocal(sym.decl)
      case local.kind
      of ConstY:
        return eval(c, local.val)
      of EfldY:
        if c.keepEnumFields:
          # keep the field symbol: it is the canonical typed value of its enum
          # type, so folding stops here instead of losing the type to `inc`.
          return symCursor
        inc local.val # takes the first counter field
        return eval(c, local.val)
      of StaticParamY:
        # a `static` parameter restricts the call site only; the routine is
        # not specialized per value, so the body has no value to fold
        let name = pool.symBasename(symId)
        error "cannot evaluate `static` parameter '" & name &
          "' at compile time: it only requires a constant argument at the " &
          "call site; use a generic value parameter `[" & name &
          ": static[T]]` for a compile-time value", info
        return
      else: discard
    error "cannot evaluate at compile time: " & pool.symBasename(symId), info
  of StrLit, CharLit, IntLit, UIntLit, FloatLit:
    result = n
    inc n
  of TagLit:
    let exprKind = n.exprKind
    case exprKind
    of TrueX, FalseX, NanX, InfX, NeginfX, NilX:
      result = n
      skip n
    of AndX:
      n.peekInto:
        let a = propagateError eval(c, n)
        if a.exprKind == FalseX:
          result = a
        elif a.exprKind != TrueX:
          error "expected bool for operand of `and` but got: " & asNimCode(a), n.info
          return
        else:
          let b = propagateError eval(c, n)
          if not isConstBoolValue(b):
            error "expected bool for operand of `and` but got: " & asNimCode(b), n.info
            return
          result = b
      return result
    of OrX:
      n.peekInto:
        let a = propagateError eval(c, n)
        if a.exprKind == TrueX:
          result = a
        elif a.exprKind != FalseX:
          error "expected bool for operand of `or` but got: " & asNimCode(a), n.info
          return
        else:
          let b = propagateError eval(c, n)
          if not isConstBoolValue(b):
            error "expected bool for operand of `or` but got: " & asNimCode(b), n.info
            return
          result = b
      return result
    of NotX:
      n.into:
        let a = propagateError eval(c, n)
        if a.exprKind == TrueX:
          result = c.getFalseValue()
        elif a.exprKind == FalseX:
          result = c.getTrueValue()
        else:
          error "expected bool for operand of `not` but got: " & asNimCode(a), n.info
          return
      return result
    of SufX:
      # we only need raw value
      n.peekInto:
        result = n
    of ConvX, HconvX:
      let nOrig = n
      var isDistinct = false
      var targetType = default(Cursor)
      var val = default(Cursor)
      n.into:
        var typ = skipDistinct(n, isDistinct)
        targetType = toTypeImpl(typ)
        skip n
        val = propagateError eval(c, n)
      if targetType.typeKind == CstringT and val.isStringLit:
        result = val
      elif targetType.typeKind in {IntT, UIntT} and val.kind == FloatLit:
        result = truncFloat(c, targetType, val.floatVal, nOrig)
      elif targetType.typeKind == FloatT:
        if val.kind == FloatLit:
          result = val
        else:
          # treats it as an ordinal value
          let x = getConstOrdinalValue(val)
          let f = toFloat64(x)
          result = floatValue(c, f, nOrig.info)
      elif targetType.typeKind == UIntT:
        # conversions to unsigned wrap around: `uint32(-1)` is `high(uint32)`
        let x = mask(getConstOrdinalValue(val), signedWidth(c, targetType))
        var err = false
        let u = asUnsigned(x, err)
        if err:
          cannotEval nOrig
        else:
          result = uintValue(c, u, nOrig.info)
      elif targetType.typeKind == IntT:
        let x = getConstOrdinalValue(val)
        var err = false
        let i = asSigned(x, err)
        if err:
          cannotEval nOrig
        elif not fitsSigned(i, signedWidth(c, targetType)):
          error "value out of range: " & asNimCode(nOrig), nOrig.info
        else:
          result = intValue(c, i, nOrig.info)
      elif targetType.typeKind == CharT:
        let x = getConstOrdinalValue(val)
        var err = false
        let ch = asUnsigned(x, err)
        if err or ch >= 256u:
          cannotEval nOrig
        else:
          result = charValue(c, char(ch), nOrig.info)
      elif targetType.typeKind == BoolT:
        let x = getConstOrdinalValue(val)
        if isNaN(x):
          cannotEval nOrig
        else:
          result = boolValue(c, x != zero())
      elif targetType.typeKind in {EnumT, HoleyEnumT, AnumT}:
        let x = getConstOrdinalValue(val)
        if isNaN(x):
          cannotEval nOrig
        else:
          result = val
      elif targetType.typeKind == RangetypeT:
        # a range value is spelled as a literal of the range's base type
        var bound = targetType.childCursor
        if val.kind == FloatLit:
          val = propagateError truncFloat(c, toTypeImpl(bound), val.floatVal, nOrig)
        skip bound # base type
        let x = getConstOrdinalValue(val)
        let lo = getConstOrdinalValue(bound)
        skip bound
        if isNaN(x) or isNaN(lo): cannotEval nOrig
        elif x < lo or getConstOrdinalValue(bound) < x: error "value out of range: " & asNimCode(nOrig), nOrig.info
        else: result = val
      elif targetType.typeKind in {TupleT, ArrayT, SetT, ObjectT}:
        # the value keeps its shape (`string` and `seq` are objects):
        # `annotateConstantType` gives it the target's type
        result = val
      elif isDistinct:
        # a distinct of a type without a conversion here keeps the operand
        result = val
      else:
        # other conversions not implemented
        cannotEval nOrig
    of CastX:
      let nOrig = n
      var typ = default(Cursor)
      var val = default(Cursor)
      var opnd = default(Cursor)
      n.into:
        typ = n
        skip n
        opnd = n
        val = propagateError eval(c, n)
      result = evalCast(c, typ, val, opnd, nOrig)
    of DconvX:
      n.into:
        skip n, SkipType # type
        result = eval(c, n)
    of ExprX:
      let orig = n
      var foldable = true
      n.peekInto:
        while n.hasMore and n.stmtKind == StmtsS:
          var inner = n
          var innerIsEmpty = false
          inner.peekInto:
            innerIsEmpty = not inner.hasMore
          if innerIsEmpty:   # empty `(stmts)` → skip it
            skip n
          else:
            foldable = false
            break
        if foldable and n.hasMore:
          result = propagateError eval(c, n)   # the trailing value
          if n.hasMore:
            foldable = false
        else:
          foldable = false
      if not foldable:
        cannotEval orig
    of NegX:
      evalUnOp(c, n, `-`)
    of MulX:
      evalBinOp(c, n, `*`)
    of AddX:
      evalBinOp(c, n, `+`)
    of SubX:
      evalBinOp(c, n, `-`)
    of SuccX:
      evalSuccPred(c, n, `+`)
    of PredX:
      evalSuccPred(c, n, `-`)
    of DivX:
      var t = n
      inc t
      if t.typeKind == FloatT:
        evalFloatBinOp(c, n, `/`)
      else:
        evalOrdBinOp(c, n, `div`)
    of ModX:
      evalOrdBinOp(c, n, `mod`)
    of BitorX:
      evalOrdBinOp(c, n, `or`)
    of BitandX:
      evalOrdBinOp(c, n, `and`)
    of BitxorX:
      evalOrdBinOp(c, n, `xor`)
    of BitnotX:
      evalBitnot(c, n)
    of ShlX:
      evalShiftOp(c, n, `shl`)
    of ShrX:
      var typ = n
      inc typ
      if typ.typeKind == IntT:
        error "logical right shift not implemented for signed integers", n.info
      # for uints, ashr and shr are the same
      evalShiftOp(c, n, `shr`)
    of AshrX:
      # xints.shr is an arithmetic shift (rounds toward negative infinity)
      evalShiftOp(c, n, `shr`)
    of EqX:
      evalCmpOp(c, n, `==`)
    of LeX:
      evalCmpOp(c, n, `<=`)
    of LtX:
      evalCmpOp(c, n, `<`)
    of InstantiationinfoX:
      # folded by sem (semInstantiationInfo) before any constant evaluation
      cannotEval n
      skip n
    of IsmainmoduleX:
      skip n
      if c.c == nil:
        cannotEval n
      else:
        let val = IsMain in c.c.moduleFlags
        c.c.flags.incl QueriedIsMain
        result = boolValue(c, val)
    of AconstrX, SetconstrX, TupconstrX,
        BracketX, CurlyX, TupX:
      # Each element is evaluated with its own type as the expected type,
      # not with the type of the whole value.
      let savedExpected = c.expectedType
      c.expectedType = default(Cursor)
      var fieldTypes = default(Cursor)
      var buf = createTokenBuf(16)
      copyInto buf, n:
        if exprKind in {AconstrX, SetconstrX, TupconstrX}:
          let t = toTypeImpl(n)
          if t.typeKind in {ArrayT, SetT}:
            c.expectedType = t.childCursor
          elif t.typeKind == TupleT:
            fieldTypes = t.childCursor
          # add type
          takeTree buf, n
        while n.hasMore:
          if not cursorIsNil(fieldTypes) and fieldTypes.kind != ParRi:
            c.expectedType = getTupleFieldType(fieldTypes)
            skip fieldTypes
          if (exprKind == SetconstrX and n.substructureKind == RangeU) or
             (exprKind == AconstrX and n.substructureKind == KvU):
            copyInto buf, n:
              var a = propagateError eval(c, n)
              buf.addSubtree a
              var b = propagateError eval(c, n)
              buf.addSubtree b
          elif exprKind == TupconstrX:
            let isKv = n.substructureKind == KvU
            if isKv:
              n.into:
                skip n # key
                let elem = propagateError eval(c, n)
                buf.addSubtree elem
            else:
              let elem = propagateError eval(c, n)
              buf.addSubtree elem
          else:
            let elem = propagateError eval(c, n)
            buf.addSubtree elem
      c.expectedType = savedExpected
      result = cursorAt(buf, 0)
    of OconstrX:
      # an already-evaluated object literal: re-emit verbatim, evaluating
      # each field's value. This path is taken on second sem passes that
      # see the value produced by `annotateConstantType`.
      var buf = createTokenBuf(16)
      copyInto buf, n:
        var objBody = skipModifier(n)
        if objBody.isSymbol:
          let res = tryLoadSym(objBody.symId)
          if res.status == LacksNothing:
            objBody = asTypeDecl(res.decl).body
        takeTree buf, n # type
        let savedExpected = c.expectedType
        while n.hasMore:
          if n.substructureKind == KvU:
            copyInto buf, n:
              var fieldSym = SymId(0)
              if n.isSymbol:
                fieldSym = n.symId
              buf.takeTree n # field sym/ident
              var fieldType = default(Cursor)
              var fieldExported = false
              if findObjectField(objBody, fieldSym, fieldType, fieldExported):
                c.expectedType = fieldType
              let v = propagateError eval(c, n)
              c.expectedType = savedExpected
              buf.addSubtree v
              if n.hasMore:
                # optional inheritance level
                buf.takeTree n
          else:
            cannotEval n
            return
      result = cursorAt(buf, 0)
    of ArratX, TupatX:
      # `c[i]` of a constant array or tuple: the element of the folded value.
      # `(arrat a i high low?)`: the element's position is `i - low`.
      let orig = n
      var val = default(Cursor)
      var pos = createNaN()
      n.into:
        val = propagateError eval(c, n)
        pos = getConstOrdinalValue propagateError eval(c, n)
        if n.hasMore: skip n # high
        if n.hasMore: pos = pos - getConstOrdinalValue propagateError eval(c, n)
      var err = isNaN(pos) or not (isPlainArrayValue(val) or val.exprKind == TupconstrX)
      var k = if err: -1'i64 else: asSigned(pos, err)
      if not err and k >= 0:
        val.peekInto:
          skip val # type
          while k > 0 and val.hasMore:
            skip val
            dec k
          if k == 0 and val.hasMore: result = val
      if cursorIsNil(result): cannotEval orig
    of PatX:
      # `c[i]` of a constant `cstring`, its terminating zero included
      let orig = n
      var val = default(Cursor)
      var pos = createNaN()
      n.into:
        val = propagateError eval(c, n)
        pos = getConstOrdinalValue propagateError eval(c, n)
      var err = isNaN(pos) or not val.isStringLit
      let i = if err: -1'i64 else: asSigned(pos, err)
      if err or i < 0 or i > pool.strings[val.strId].len:
        cannotEval orig
      else:
        let s = pool.strings[val.strId]
        result = charValue(c, if i < s.len: s[int i] else: '\0', orig.info)
    of DotX:
      # `x.f` of a constant object: the value of its constructor's `(kv f v)`.
      # A field held in a nested parent constructor does not fold.
      let orig = n
      var val = default(Cursor)
      var field = default(Cursor)
      n.peekInto:
        val = propagateError eval(c, n)
        field = n
      if val.exprKind == OconstrX and field.isSymbol:
        val.peekInto:
          skip val # type
          while val.hasMore and cursorIsNil(result):
            if val.substructureKind == KvU:
              var kv = val.childCursor
              if kv.isSymbol and kv.symId == field.symId:
                skip kv
                result = kv
            skip val
      if cursorIsNil(result): cannotEval orig
    of AddrX:
      # Pass-through: `addr X` folds to itself, preserving the inner
      # symbol/path verbatim. Recursing into `eval` would replace a `ConstY`
      # symbol with its initializer (see the Symbol arm above) — losing the
      # very reference we want to address. Leng accepts `&staticSym` as a
      # constant initializer for a static, so no further lowering is needed
      # to make `const p = addr someConst` work end-to-end.
      # `HaddrX` is the hidden mutable-borrow form (yields `var T`/MutT, not
      # `ptr T`) and intentionally not handled here.
      result = n
      skip n
    of CallKinds:
      result = evalCall(c, n)
      skip n
    of EnumtostrX:
      result = evalEnumToStr(c, n)
      skip n
    of PluginCallX:
      # A parked deferred plugin call `(pluginCall <template> <args>…)`. Once its
      # arguments are concrete, re-drive the plugin by reconstructing the call and
      # forwarding to the sub-compile, exactly as `semPluginCall` does after
      # instantiation. Guarded like the other shell-out arms (`AtX` in `evalCall`).
      if c.c == nil or c.c.executeExpr == nil or c.noExecute:
        cannotEval n
        skip n
      else:
        var ch = n
        inc ch # template symbol, then args
        let retType = pluginExecuteRetType(c, ch)
        var callBuf = createTokenBuf(16)
        callBuf.addParLe(CallS, n.info)
        var arg = ch
        while arg.hasMore:
          callBuf.addSubtree arg
          skip arg
        callBuf.addParRi()
        var resultBuf = createTokenBuf(12)
        let errorMsg = c.c.executeExpr(c.c[], cursorAt(callBuf, 0), retType, resultBuf, n.info)
        if errorMsg.len == 0:
          result = cursorAt(resultBuf, 0)
        else:
          result = c.error("cannot evaluate expression at compile time: " &
            asNimCode(n) & "\n\n" & errorMsg, n.info)
        skip n
    of SizeofX:
      # `c.c` is nil for callers that evaluate outside sem (hexer's constant
      # folding); sizes are only computable with a SemContext, so fold fails
      # here like the other `c.c == nil` arms do.
      if c.c == nil:
        cannotEval n
        skip n
      else:
        let s = c.c.semGetSize(c.c[], n.childCursor)
        var err = false
        let value = asSigned(s, err)
        if err:
          cannotEval n
        else:
          result = intValue(c, value, n.info)
        skip n
    of PlussetX, MinussetX, XorsetX, MulsetX, EqsetX, LesetX, LtsetX:
      result = evalSetOp(c, n, n.exprKind)
    of InsetX:
      result = evalInSet(c, n)
    of CardX:
      result = evalCardSet(c, n)
    else:
      if n.cursorTagId == nifpools.ErrT:
        result = n
        skip n
      elif n.stmtKind in {BlockS, StmtsS, IfS, CaseS, TryS} and
           not cursorIsNil(c.expectedType) and c.c != nil and
           c.c.executeExpr != nil and not c.noExecute:
        # Const initialisers such as
        #   `const x: T = block: ...; var ...; for ...; expr`
        # cannot be folded by the in-process evaluator. Forward the whole
        # expression to a sub-compile via `executeExpr`, which builds a tiny
        # wrapper program that runs the block and serialises its result. The
        # expression can be an operand (`float(if a: 1 else: 2)`), so its own
        # type counts, not `expectedType`, which is the whole constant's.
        let info = n.info
        var resultBuf = createTokenBuf(12)
        let exprStart = n
        let errMsg = c.c.executeExpr(c.c[], exprStart, exprType(c, exprStart), resultBuf, info)
        skip n
        if errMsg.len == 0:
          # a range or distinct value arrives as a `conv`, an enum value as a field
          var value = cursorAt(resultBuf, 0)
          result = eval(c, value)
        else:
          result = c.error("cannot evaluate expression at compile time: " &
            asNimCode(exprStart) & "\n\n" & errMsg, info)
      elif n.stmtKind == BlockS:
        # `(block: 2 + 2 == 4)`: a label and a value expression; `(expr ...)`
        # above still refuses a body with statements or a runtime value.
        n.into:
          skip n # the label
          result = propagateError eval(c, n)
      else:
        cannotEval n
  else:
    cannotEval n

proc evalExpr*(c: var SemContext, n: var Cursor;
               expectedType: TypeCursor = default(Cursor);
               keepEnumFields = false): TokenBuf =
  ## When `keepEnumFields` is set, an enum constant folds to its field symbol
  ## rather than its bare ordinal, preserving the enum type.
  recordFoldedUses c, n
  var ec = initEvalContext(addr c)
  ec.expectedType = expectedType
  ec.keepEnumFields = keepEnumFields
  let val = eval(ec, n)
  result = createTokenBuf(val.subtreeWidth)
  result.addSubtree val

proc evalOrdinal(c: ptr SemContext, n: Cursor; bits = 0): xint =
  var ec = initEvalContext(c, bits = bits)
  var n0 = n
  let val = eval(ec, n0)
  result = getConstOrdinalValue(val)

proc evalOrdinal*(c: var SemContext, n: Cursor): xint =
  evalOrdinal(addr c, n)

proc tryEvalOrdinal*(bits: int; n: Cursor): xint =
  ## Fold a compile-time ordinal without a `SemContext` (hexer/FIR callers).
  ## Returns NaN when the expression is not foldable; never shells out to
  ## sub-compile.
  var ec = initEvalContext(nil, noExecute = true, bits = bits)
  var cur = n
  let val = eval(ec, cur)
  if val.isTagLit and val.cursorTagId == nifpools.ErrT:
    result = createNaN()
  else:
    result = getConstOrdinalValue(val)

proc rangesContain*(ranges: Cursor; value: xint; bits: int): bool =
  ## Does the `(ranges ...)` of a case object's `of` branch hold `value`?
  ## Compared by value, not by spelling: a discriminator can be a constant,
  ## a declared default or `default(T)`. False when `value` is NaN.
  result = false
  if not value.isNaN:
    var n = sub(ranges)
    while n.hasMore and not result:
      if n.substructureKind == RangeU:
        var b = sub(n)
        let lo = tryEvalOrdinal(bits, b)
        skip b
        let hi = tryEvalOrdinal(bits, b)
        result = not lo.isNaN and not hi.isNaN and lo <= value and value <= hi
      else:
        let v = tryEvalOrdinal(bits, n)
        result = not v.isNaN and v == value
      skip n

const MaxConstChain = 64 ## hops `skipConstString` follows before it gives up

proc skipConstString*(n: Cursor): Cursor =
  ## Follows `const` symbols, `const b = a` chains included, to the string
  ## literal they stand for. Anything else is returned unchanged. A `const`
  ## string is a compile-time string just like a literal, so it converts to
  ## `cstring` the same way (#3216).
  ##
  ## Sem rejects a cyclic `const`, but the chain is bounded anyway: a longer
  ## one ends on a symbol, which is not a literal, so nothing converts.
  result = n
  var fuel = MaxConstChain
  while fuel > 0 and result.kind == Symbol:
    dec fuel
    let res = tryLoadSym(result.symId)
    if res.status != LacksNothing: return
    let local = asLocal(res.decl)
    if local.kind != ConstY or not (local.val.isStringLit or local.val.kind == Symbol):
      return
    result = local.val

proc getConstStringValue*(val: Cursor): StrId =
  if val.isStringLit:
    result = val.strId
  else:
    result = StrId(0)

proc evalString(c: ptr SemContext, n: Cursor): StrId =
  var ec = initEvalContext(c)
  var n0 = n
  let val = eval(ec, n0)
  result = getConstStringValue(val)

proc evalString*(c: var SemContext, n: Cursor): StrId =
  evalString(addr c, n)

proc annotateOrdinal(buf: var TokenBuf; typ: var Cursor; n: Cursor; err: var bool) =
  var ordinal = getConstOrdinalValue(n)
  if isNaN(ordinal):
    err = true
    return
  let kind = typ.typeKind
  case kind
  of IntT, UIntT, FloatT:
    inc typ
    let bits = typebits(typ.load)
    var suf: string
    var litBuf = createTokenBuf(2)
    case kind
    of IntT:
      suf = "i"
      let val = asSigned(ordinal, err)
      if err: return
      litBuf.addIntLit(val, n.info)
    of UIntT:
      suf = "u"
      let val = asUnsigned(ordinal, err)
      if err: return
      litBuf.addUIntLit(val, n.info)
    of FloatT:
      suf = "f"
      let negative = isNegative(ordinal)
      if negative: negate(ordinal)
      var val = float64(asUnsigned(ordinal, err))
      if err: return
      if negative:
        val = -val
      litBuf.addFloatLit(val, n.info)
    else: bug("unreachable")
    suf.addInt(bits)
    buf.addParLe(SufX, n.info)
    var litCur = beginRead(litBuf)
    while litCur.hasMore:
      buf.addSubtree litCur
      skip litCur
    buf.addStrLit(suf, n.info)
    buf.addParRi()
  of BoolT:
    if n.exprKind in {TrueX, FalseX}:
      buf.addSubtree n
    elif ordinal == zero():
      buf.addParLe(FalseX, n.info)
      buf.addParRi()
    elif ordinal == createXint(1'i64):
      buf.addParLe(TrueX, n.info)
      buf.addParRi()
    else: err = true
  of CharT:
    if n.kind == CharLit:
      buf.addSubtree n
    else:
      let val = asUnsigned(ordinal, err)
      err = err or val < 0 or val > uint64(char.high)
      if not err:
        buf.addCharLit(char(val), n.info)
  of EnumT, HoleyEnumT, AnumT:
    # finds the field sym but could also generate a conversion
    let decl = asEnumDecl(typ)
    var fields = decl.body
    err = true
    fields.into:
      skip fields, SkipType
      if decl.kind == AnumT:
        skip fields, AnyType
      var done = false
      while fields.hasMore and not done:
        let field = takeLocal(fields, SkipFinalParRi)
        var val = field.val
        inc val # skip tuple tag
        let x = getConstOrdinalValue(val)
        if ordinal == x:
          err = false
          buf.addSymUse(field.name.symId, n.info)
          done = true
      while fields.hasMore: skip fields  # mop-up so into closes cleanly
  else:
    err = true

proc findObjectField(objType: Cursor; fieldSym: SymId; typ: var Cursor; exported: var bool): bool =
  ## Walks an object body to find the type and export-status of `fieldSym`.
  ## Returns false if the field is not found. Object fields are nested
  ## inside their owning type and never published as standalone top-level
  ## entries in `prog.mem`, so `tryLoadSym(fieldSym)` cannot resolve them.
  var n = objType
  if n.typeKind != ObjectT: return false
  n = sub(n) # bound the walk to the object body; `n` is a copy
  if not n.isDotToken:
    # an inherited field: a constant's `(kv x v depth)` names it as well
    var parent = n
    if parent.typeKind in {RefT, PtrT}: inc parent
    if findObjectField(toTypeImpl(parent), fieldSym, typ, exported): return true
  skip n # parent type
  var iter = initObjFieldIter()
  while nextField(iter, n):
    let r = takeLocal(n, SkipFinalParRi)
    if r.kind in {FldY, GfldY} and r.name.isSymbolDef and r.name.symId == fieldSym:
      typ = r.typ
      exported = not r.exported.isDotToken
      return true
  return false

proc annotateConstantType*(buf: var TokenBuf; typ, n: Cursor) =
  if n.isTagLit and n.cursorTagId == nifpools.ErrT:
    buf.addSubtree n
    return
  let orig = typ
  let start = buf.len
  var n = n
  var typ = skipModifier(typ)
  var symType = default(Cursor)
  var opened = 0
  while typ.isSymbol:
    let sym = typ.symId
    let res = tryLoadSym(sym)
    if res.status == LacksNothing:
      let decl = asTypeDecl(res.decl)
      if decl.body.typeKind == DistinctT:
        buf.addParLe(DconvX, n.info)
        buf.addSymUse(sym, n.info)
        inc opened
        # a value computed by compile-time execution arrives as a `conv`
        # to the distinct type (#2926); the `dconv` above replaces it
        if n.isTagLit and n.exprKind in {ConvX, HconvX}:
          inc n
          skip n # type
        typ = decl.body
        inc typ # distinct tag
        continue
      else:
        symType = typ
        typ = decl.body
    break

  if typ.typeKind == RangetypeT:
    # a range constant is spelled as a literal of the range's base type
    # (case labels need a literal); a value computed by compile-time
    # execution arrives as a `conv` to the range
    var val = n
    if n.isTagLit and n.exprKind in {ConvX, HconvX}:
      inc val
      skip val # type
    annotateConstantType(buf, typ.childCursor, val)
    while opened > 0:
      buf.addParRi()
      dec opened
    return

  var err = false
  case n.kind
  of IntLit, UIntLit, CharLit:
    annotateOrdinal(buf, typ, n, err)
  of FloatLit:
    if typ.typeKind == FloatT:
      inc typ
      let bits = typebits(typ.load)
      if bits == 64:
        buf.addSubtree n
      else:
        buf.addParLe(SufX, n.info)
        buf.addSubtree n
        buf.addStrLit("f" & $bits, n.info)
        buf.addParRi()
    else: err = true
  of StrLit:
    if not cursorIsNil(symType) and isStringType(symType):
      buf.addSubtree n
    elif typ.typeKind == CstringT:
      buf.addParLe(SufX, n.info)
      buf.addSubtree n
      buf.addStrLit("C", n.info)
      buf.addParRi()
    else: err = true
  of Symbol:
    let res = tryLoadSym(n.symId)
    if res.status == LacksNothing:
      case res.decl.symKind
      of EfldY:
        let field = asLocal(res.decl)
        if field.typ.isSymbol and not cursorIsNil(symType) and
            field.typ.symId == symType.symId:
          # same type as expected
          buf.addSubtree n
        else:
          # might need conversion
          var val = field.val
          inc val # skip tuple tag
          annotateOrdinal(buf, typ, val, err)
      else:
        # other syms are not valid literals
        err = true
    else: err = true
  of TagLit:
    let exprKind = n.exprKind
    case exprKind
    of TrueX, FalseX:
      if typ.typeKind == BoolT:
        buf.addSubtree n
      else:
        # might need conversion
        annotateOrdinal(buf, typ, n, err)
    of SufX:
      var raw = n
      inc raw # skip tag
      annotateConstantType(buf, typ, raw)
    of NilX:
      case typ.typeKind
      of PointerT, PtrT, RefT, CstringT, RoutineTypes, NiltT:
        buf.addSubtree n
      else: err = true
    of AddrX:
      # `addr X` is a valid pointer constant when the target type is a
      # plain pointer. Element-type checking has already happened in
      # `semAddr`; here we only need to validate the constant's shape
      # against the declared pointer kind.
      # `HaddrX` carries a `var T` (MutT) type — not a `ptr T` constant —
      # so it is intentionally not accepted here.
      case typ.typeKind
      of PtrT, PointerT:
        # Special-case `(addr (aconstr (uarray T) e1 ... eN))` (the shape
        # exprexec's ptr-to-nif rule emits): recurse element-wise so any
        # inner OconstrX gets its inline-body type slot replaced with the
        # element type's Symbol. Without this, sem later sees an oconstr
        # with `(object . ...)` as its type slot and rejects with
        # "expected type symbol for object constructor".
        var inner = n
        inc inner # past addr tag
        var isAconstrUarray = false
        if inner.exprKind == AconstrX:
          var t = inner
          inc t # past aconstr tag
          if t.typeKind == UarrayT:
            isAconstrUarray = true
        if isAconstrUarray:
          var aconstr = n
          inc aconstr # past addr tag
          var typSlot = aconstr
          inc typSlot # past aconstr tag → uarray T
          var elemType = typSlot
          inc elemType # past uarray tag → element type
          buf.addParLe(AddrX, n.info)
          buf.addParLe(AconstrX, aconstr.info)
          buf.addSubtree typSlot
          var vals = aconstr
          vals.into:
            skip vals # past uarray type slot
            while vals.hasMore:
              annotateConstantType(buf, elemType, vals)
              skip vals
          buf.addParRi() # close aconstr
          buf.addParRi() # close addr
        else:
          buf.addSubtree n
      else: err = true
    of CastX:
      # `cast[ptr U](addr X)` keeps its cast wrapper through eval; the
      # cast carries the user-declared pointer type that codegen needs.
      # Validate that we're slotting it into a pointer-typed const and
      # pass the whole expression through.
      case typ.typeKind
      of PtrT, PointerT:
        buf.addSubtree n
      else: err = true
    of NanX, InfX, NeginfX:
      if typ.typeKind == FloatT:
        buf.addSubtree n
      else: err = true
    of TupX, TupconstrX:
      if typ.typeKind == TupleT:
        let start = buf.len
        buf.addParLe(TupconstrX, n.info)
        buf.addSubtree typ
        var vals = n
        vals.peekInto:
          if exprKind == TupconstrX:
            skip vals # skip type
          typ.peekInto:
            while vals.hasMore:
              if not typ.hasMore:
                err = true
                break
              annotateConstantType(buf, getTupleFieldType(typ), vals)
              skip typ
              skip vals
            if typ.hasMore: err = true
        if err:
          buf.shrink start
        else:
          buf.addParRi()
      else: err = true
    of BracketX, AconstrX:
      if typ.typeKind == ArrayT: # XXX seq?
        buf.addParLe(AconstrX, n.info)
        buf.addSubtree typ
        var vals = n
        inc typ # tag, get to element type
        vals.peekInto:
          if exprKind == AconstrX:
            skip vals # skip type
          while vals.hasMore:
            annotateConstantType(buf, typ, vals)
            skip vals
        buf.addParRi()
      else: err = true
    of CurlyX, SetconstrX:
      if typ.typeKind == SetT:
        buf.addParLe(SetconstrX, n.info)
        buf.addSubtree typ
        var vals = n
        inc typ # tag, get to element type
        vals.peekInto:
          if exprKind == SetconstrX:
            skip vals # skip type
          while vals.hasMore:
            if vals.substructureKind == RangeU:
              copyInto buf, vals:
                annotateConstantType(buf, typ, vals)
                skip vals
                annotateConstantType(buf, typ, vals)
                skip vals
            else:
              annotateConstantType(buf, typ, vals)
              skip vals
        buf.addParRi()
      else: err = true
    of OconstrX:
      var slot = n
      inc slot # the constructor's own type
      if typ.typeKind == ObjectT and not cursorIsNil(symType) and
          (not slot.isSymbol or pool.symSameEntity(slot.symId, symType.symId)):
        # expect object sym type for object constructor. A constructor that
        # names its type already must name this one: matching fields by name
        # would turn an `Other` into a `Mask` with the same layout (#3585).
        # Only a placeholder, such as `seqValue`'s `(at seq T)`, is retyped.
        # The field's declared type is read from the object body via
        # `findObjectField` because field syms are nested inside their
        # owning type and not loadable through `tryLoadSym`.
        let start = buf.len
        buf.addParLe(OconstrX, n.info)
        buf.addSubtree symType
        var vals = n
        vals.peekInto:
          skip vals # skip type
          while vals.hasMore:
            err = true
            if vals.substructureKind == KvU:
              buf.addParLe(vals.cursorTagId, vals.info)
              vals.peekInto:
                if vals.isSymbol:
                  let fieldSym = vals.symId
                  var fieldType = default(Cursor)
                  var fieldExported = false
                  if findObjectField(typ, fieldSym, fieldType, fieldExported):
                    err = false
                    buf.addSubtree vals
                    inc vals
                    annotateConstantType(buf, fieldType, vals)
                    skip vals
                    if vals.hasMore:
                      # optional inheritance
                      takeTree buf, vals
              if not err:
                buf.addParRi()
            if err: break
        if err:
          buf.shrink start
        else:
          buf.addParRi()
      else: err = true
    else:
      # not a literal
      err = true
  else:
    err = true

  if err:
    # drop the `(dconv T` prefixes opened above
    buf.shrink start
    buf.addParLe nifpools.ErrT, n.info
    buf.addDotToken()
    let msg = "cannot annotate constant " & asNimCode(n) & " with type " & typeToString(orig)
    buf.addStrLit(msg, n.info)
    buf.addParRi()
  else:
    while opened > 0:
      buf.addParRi()
      dec opened

type
  Bounds* = object
    lo*, hi*: xint

proc enumBounds*(n: Cursor): Bounds =
  assert n.typeKind in {EnumT, HoleyEnumT, AnumT}
  var n = n
  let kind = n.typeKind
  result = Bounds(lo: createNaN(), hi: createNaN())
  n.into:
    skip n # Basetype
    if kind == AnumT:
      skip n # owner object type sym (or dot)
    while n.hasMore:
      let enumField = takeLocal(n, SkipFinalParRi)
      var val = enumField.val
      inc val # skip tuple tag
      let x = evalOrdinal(nil, val)
      if isNaN(result.lo) or x < result.lo: result.lo = x
      if isNaN(result.hi) or x > result.hi: result.hi = x

func div8Roundup(a: int64): int64 =
  if (a and 7) == 0:
    result = a shr 3
  else:
    result = (a shr 3) + 1

proc bitsetOffset*(baseType: Cursor): xint =
  ## The value at bit 0 of a `set[baseType]`: `min(low(baseType), 0)`. Element
  ## `v` is bit `v - bitsetOffset`, so a type without negative values keeps
  ## bit `v` (a flag set casts to the C bit mask) and a negative value gets a
  ## bit of its own.
  let t = ordinalImpl(baseType)
  case t.typeKind
  of IntT:
    result = createXint(0'i64) - (createXint(1'i64) shl (int(t.childCursor.intVal) - 1))
  of EnumT, HoleyEnumT, AnumT:
    result = enumBounds(t).lo
  of RangetypeT:
    var lo = t
    inc lo # tag
    skip lo # basetype
    result = evalOrdinal(nil, lo)
  else:
    result = createXint(0'i64)
  if result > createXint(0'i64): result = createXint(0'i64)

proc bitsetSizeInBytes*(baseType: Cursor): xint =
  var baseType = toTypeImpl baseType
  case baseType.typeKind
  of IntT, UIntT:
    let bits = int baseType.childCursor.intVal
    # - 3 because we do `div 8` as a byte has 8 bits:
    result = createXint(1'i64) shl (bits - 3)
  of CharT:
    result = createXint(256'i64 div 8'i64)
  of BoolT:
    result = createXint(1'i64)
  of EnumT, HoleyEnumT, AnumT:
    let b = enumBounds(baseType)
    var err = false
    let m = asSigned(b.hi - bitsetOffset(baseType), err) + 1'i64
    if err: result = createNaN()
    else:
      result = createXint div8Roundup(m)
      # If the enum has an explicit .size pragma, its base type may be
      # wider than the field values need. Use the base type's byte width
      # as a minimum for set storage.
      var bt = baseType
      inc bt  # skip EnumT/HoleyEnumT/AnumT tag
      if bt.typeKind in {IntT, UIntT}:
        let baseBits = int bt.childCursor.intVal
        let baseBytes = baseBits div 8
        if baseBytes > 0 and result < createXint(baseBytes):
          # IntT with negative field values is the compiler's default
          # for signed enums (not from .size). Only apply when UIntT
          # or when no negative values exist.
          let hasNegativeValues = not isNaN(b.lo) and (b.lo < createXint(0'i64))
          if bt.typeKind == UIntT or not hasNegativeValues:
            result = createXint(baseBytes)
  of RangetypeT:
    var index = baseType
    inc index # tag
    skip index # basetype
    skip index # lo
    let hi = evalOrdinal(nil, index)
    var err = false
    let m = asSigned(hi - bitsetOffset(baseType), err) + 1'i64
    if err: result = createNaN()
    else: result = createXint div8Roundup(m)
  of DistinctT:
    result = bitsetSizeInBytes(baseType.childCursor)
  else:
    result = createNaN()

proc countEnumValues*(n: Cursor): xint =
  result = createNaN()
  if n.isSymbol:
    let sym = tryLoadSym(n.symId)
    if sym.status == LacksNothing:
      var local = asTypeDecl(sym.decl)
      if local.kind == TypeY and local.body.typeKind in {EnumT, HoleyEnumT, AnumT}:
        let b = enumBounds(local.body)
        result = b.hi - b.lo + createXint(1'i64)

proc getArrayIndexLen*(index: Cursor): xint =
  # `(array T 32)`: the lowered spelling, with the element count itself. What a
  # `set` becomes once it is bytes, and what a pass running after that lowering
  # (the coroutine lifting of a `.passive` proc) hands back here.
  if index.kind == IntLit: return createXint(index.intVal)
  var index = toTypeImpl index
  case index.typeKind
  of EnumT:
    result = countEnumValues(index)
  of IntT, UIntT:
    let bits = int index.childCursor.intVal
    result = createXint(1'i64) shl bits
  of CharT:
    result = createXint 256'i64
  of BoolT:
    result = createXint 2'i64
  of RangetypeT:
    inc index # RangetypeT
    skip index # basetype is irrelevant, we care about the length
    let first = evalOrdinal(nil, index)
    skip index
    let last = evalOrdinal(nil, index)
    result = last - first + createXint(1'i64)
  else:
    result = createNaN()

proc getArrayLen*(n: Cursor): xint =
  # Returns -1 in case of an error.
  assert n.typeKind == ArrayT
  var n = n
  inc n
  skip n # skip basetype
  result = getArrayIndexLen(n)

proc evalBitSetImpl(n, typ: Cursor; bits: int): seq[uint8] =
  ## returns @[] if it could not be evaluated. `bits` is the target `int`
  ## width, needed when an element is a shift or bitnot expression.
  assert n.exprKind == SetconstrX
  assert typ.typeKind == SetT
  let size = bitsetSizeInBytes(typ.childCursor)
  var err = false
  let s = asSigned(size, err)
  if err:
    return @[]
  result = newSeq[uint8](s)
  let offset = asSigned(bitsetOffset(typ.childCursor), err)
  template incl(x: int64) =
    let i = x - offset
    if i >= 0 and i < s * 8:
      result[i shr 3] = result[i shr 3] or (1'u8 shl (i and 7))
    else:
      err = true
  var n = n
  n.into:
    skip n # skip set type
    while n.hasMore:
      if n.substructureKind == RangeU:
        var xa = createNaN()
        var xb = createNaN()
        n.into:
          xa = evalOrdinal(nil, n, bits)
          skip n
          xb = evalOrdinal(nil, n, bits)
          skip n
        if not xa.isNaN and not xb.isNaN:
          for x in asSigned(xa, err) .. asSigned(xb, err): incl x
        else:
          err = true
      else:
        let xa = evalOrdinal(nil, n, bits)
        skip n
        if not xa.isNaN:
          incl asSigned(xa, err)
        else:
          err = true
  if err:
    return @[]

proc evalBitSet*(n, typ: Cursor; bits: int): seq[uint8] = evalBitSetImpl(n, typ, bits)
