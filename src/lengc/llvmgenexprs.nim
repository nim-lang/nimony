#
#
#           Leng Compiler
#        (c) Copyright 2024 Andreas Rumpf
#
#    See the file "license.txt", included in this
#    distribution, for details about the copyright.
#

# included from llvmcodegen.nim
# Generates LLVM IR for expressions. Each expression returns an LLValue
# and may emit LLInstr instructions to the current block.

func zeroVal(typ: LLType): LLValue {.inline.} =
  if typ != nil and typ.kind == llPtr: llNull(typ) else: llIntTextC("0", typ)

func isFloatType(t: LLType): bool {.inline.} =
  t != nil and t.kind == llFloat

proc scalarTypeKind(c: var LLVMCode; typ: Cursor): LengType =
  var t = navigateToObjectBody(c.m, typ)
  if t.typeKind == EnumT:
    inc t
    t = navigateToObjectBody(c.m, t)
  result = t.typeKind

proc pointeeType(c: var LLVMCode; typ: Cursor): Cursor =
  let t = navigateToObjectBody(c.m, typ)
  if t.typeKind in {PtrT, AptrT, FlexarrayT}:
    result = t.firstSon
  else:
    result = default(Cursor)


proc coerceInPlace(c: var LLVMCode; val: var LLValue;
                   srcTypeCursor, destTypeCursor: Cursor) =
  ## Coerce `val` to `destTypeCursor`, overwriting it. `coerceValueLLVM` returns
  ## through a `var` out-param, and handing it the same variable as both the
  ## (immutable) input and the output aliases the two -- route it through a
  ## temporary instead.
  var coerced = LLValue()
  coerceValueLLVM(c, val, srcTypeCursor, destTypeCursor, coerced)
  val = coerced

proc signedBinOp(c: var LLVMCode; n: var Cursor; op: string;
    result: var LLValue) =
  n.into:
    let typCursor = n
    let typLL = genTypeLLVM(c, n)
    let srcLhs = getType(c.m, n)
    var lhs = LLValue(); genExprLLVM(c, n, lhs)
    let srcRhs = getType(c.m, n)
    var rhs = LLValue(); genExprLLVM(c, n, rhs)
    if not typeEq(lhs.typ, typLL):
      coerceInPlace(c, lhs, srcLhs, typCursor)
    if not typeEq(rhs.typ, typLL):
      coerceInPlace(c, rhs, srcRhs, typCursor)
    let t = c.nextTemp()
    let res = llReg(t, typLL)
    c.emit newLLBinInstr(res = res, binOp = op,
                         binLhs = lhs, binRhs = rhs)
    result = res
    while n.hasMore: skip n

proc unsignedBinOp(c: var LLVMCode; n: var Cursor; signedOp, unsignedOp: string;
    result: var LLValue) =
  n.into:
    let isUnsigned = n.typeKind == UT
    let typCursor = n
    let typLL = genTypeLLVM(c, n)
    let srcLhs = getType(c.m, n)
    var lhs = LLValue(); genExprLLVM(c, n, lhs)
    let srcRhs = getType(c.m, n)
    var rhs = LLValue(); genExprLLVM(c, n, rhs)
    if not typeEq(lhs.typ, typLL):
      coerceInPlace(c, lhs, srcLhs, typCursor)
    if not typeEq(rhs.typ, typLL):
      coerceInPlace(c, rhs, srcRhs, typCursor)
    let op = if isUnsigned: unsignedOp else: signedOp
    # A signed `div`/`mod` is total: `low(T) div -1` is `low(T)` and
    # `low(T) mod -1` is 0, but `sdiv`/`srem` are undefined there. Divide by 1
    # instead of -1 (`srem a, 1` is already the 0), and negate a quotient.
    let guardDiv = op in ["sdiv", "srem"] and not isFloatType(typLL) and
        not (rhs.kind == llvInt and rhs.intText != "-1")
    var isNegOne = LLValue()
    if guardDiv:
      isNegOne = llReg(c.nextTemp(), c.prim.i1)
      c.emit LLInstr(kind: llIcmp, result: isNegOne, icmpPred: "eq",
                     icmpLhs: rhs, icmpRhs: llIntTextC("-1", typLL))
      let safeRhs = llReg(c.nextTemp(), typLL)
      c.emit LLInstr(kind: llSelect, result: safeRhs, selCond: isNegOne,
                     selTrue: llIntTextC("1", typLL), selFalse: rhs)
      rhs = safeRhs
    let t = c.nextTemp()
    let res = llReg(t, typLL)
    c.emit newLLBinInstr(res = res, binOp = op,
                         binLhs = lhs, binRhs = rhs)
    result = res
    if guardDiv and op == "sdiv":
      let negated = llReg(c.nextTemp(), typLL)
      c.emit newLLBinInstr(res = negated, binOp = "sub",
                           binLhs = llIntTextC("0", typLL), binRhs = lhs)
      result = llReg(c.nextTemp(), typLL)
      c.emit LLInstr(kind: llSelect, result: result, selCond: isNegOne,
                     selTrue: negated, selFalse: res)
    while n.hasMore: skip n

proc cmpOp(c: var LLVMCode; n: var Cursor; signedPred, unsignedPred: string;
    result: var LLValue) =
  let cmpInfo = n.info
  n.into:
    let lhsExpr = n
    let lhsType = getType(c.m, lhsExpr)
    let lhsTK = scalarTypeKind(c, lhsType)
    var lhs = LLValue(); genExprLLVM(c, n, lhs)
    let rhsExpr = n
    let rhsType = getType(c.m, rhsExpr)
    var rhs = LLValue(); genExprLLVM(c, n, rhs)
    # LLVM cmp needs both operands at one type: widen the narrower one.
    if not typeEq(lhs.typ, rhs.typ):
      if typeSizeBits(c, lhsType) < typeSizeBits(c, rhsType):
        coerceInPlace(c, lhs, lhsType, rhsType)
      else:
        coerceInPlace(c, rhs, rhsType, lhsType)
    let t = c.nextTemp()
    if isFloatType(lhs.typ):
      let fpPred = case signedPred
        of "eq": "oeq"
        of "ne": "one"
        of "slt": "olt"
        of "sle": "ole"
        else: signedPred
      let res = llReg(t, c.prim.i1)
      c.setLoc(cmpInfo)
      c.emit LLInstr(kind: llFcmp, result: res, fcmpPred: fpPred,
                     fcmpLhs: lhs, fcmpRhs: rhs)
      result = res
    else:
      # An address compares unsigned (`ult`), like `u`/`c`/`bool`.
      let pred = if unsignedPred != "" and lhsTK in {UT, CT, BoolT, PtrT, AptrT, ProctypeT}:
                   unsignedPred
                 else:
                   signedPred
      let res = llReg(t, c.prim.i1)
      c.setLoc(cmpInfo)
      c.emit LLInstr(kind: llIcmp, result: res, icmpPred: pred,
                     icmpLhs: lhs, icmpRhs: rhs)
      result = res
    while n.hasMore: skip n

proc genBoolCmpOp(c: var LLVMCode; n: var Cursor; signedPred,
    unsignedPred: string; result: var LLValue) =
  var cmp = LLValue(); cmpOp(c, n, signedPred, unsignedPred, cmp)
  let t = c.nextTemp()
  let res = llReg(t, c.prim.i8)
  c.emit LLInstr(kind: llZext, result: res, castOp: "zext", castSrc: cmp,
                 castDstType: c.prim.i8)
  result = res

proc getExternName(c: var LLVMCode; s: SymId): string =
  let d = c.m.getDeclOrNil(s)
  if d != nil and d.extern != StrId(0) and d.isImport:
    result = c.m.pool.strings[d.extern]
  else:
    result = ""

func memoryOrderToLLVM(val: LLValue): LLAtomicOrdering =
  result = llaoSeqCst

func atomicAlign(c: var LLVMCode; typ: LLType): int {.inline.} =
  if typ == nil: c.bits div 8
  elif typ.kind == llPtr: c.bits div 8
  elif typ.kind == llInt:
    case typ.intBits
    of 8: 1
    of 16: 2
    of 32: 4
    of 64: 8
    else: c.bits div 8
  else: c.bits div 8

func declareExtern(c: var LLVMCode; e: LLExternDecl) =
  if e.name notin c.declaredExterns:
    c.declaredExterns.incl e.name
    c.module.externs.add e

proc genAtomicCall(c: var LLVMCode; externName: string; args: seq[LLValue];
    retType: LLType; result: var LLValue) =
  let ordering = memoryOrderToLLVM(args[^1])
  let align = atomicAlign(c, retType)
  case externName
  of "__atomic_load_n":
    let t = c.nextTemp()
    let res = llReg(t, retType)
    c.emit LLInstr(kind: llLoad, result: res, loadPtr: args[0],
                   loadAtomic: true, loadOrdering: ordering, loadAlign: align)
    result = res
  of "__atomic_store_n":
    c.emit LLInstr(kind: llStore, storeValue: args[1], storePtr: args[0],
                   storeAtomic: true, storeOrdering: ordering,
                   storeAlign: atomicAlign(c, args[1].typ))
    result = llNoneVal()
  of "__atomic_exchange_n":
    let t = c.nextTemp()
    let res = llReg(t, retType)
    c.emit LLInstr(kind: llAtomicrmw, result: res, armwOp: llrmwXchg,
                   armwPtr: args[0], armwVal: args[1], armwOrdering: ordering,
                   armwAlign: align)
    result = res
  of "__atomic_compare_exchange_n":
    let valTyp = args[2].typ
    let valAlign = atomicAlign(c, valTyp)
    let le = c.nextTemp()
    let leRes = llReg(le, valTyp)
    c.emit LLInstr(kind: llLoad, result: leRes, loadPtr: args[1])
    let t = c.nextTemp()
    let aggTyp = LLType(kind: llStruct,
        structFields: @[LLStructField(typ: valTyp), LLStructField(
            typ: c.prim.i1)])
    let cmpxRes = llReg(t, aggTyp)
    c.emit LLInstr(kind: llCmpxchg, result: cmpxRes, cxPtr: args[0],
                   cxExpected: leRes, cxDesired: args[2], cxAggType: aggTyp,
                   cxSuccessOrdering: ordering, cxFailureOrdering: ordering,
                   cxAlign: valAlign)
    let success = c.nextTemp()
    let succRes = llReg(success, c.prim.i1)
    c.emit LLInstr(kind: llExtractValue, result: succRes, evAggregate: cmpxRes,
                   evAggType: aggTyp, evIndex: 1)
    let oldVal = c.nextTemp()
    let oldRes = llReg(oldVal, valTyp)
    c.emit LLInstr(kind: llExtractValue, result: oldRes, evAggregate: cmpxRes,
                   evAggType: aggTyp, evIndex: 0)
    c.emitStore(oldRes, args[1])
    let r = c.nextTemp()
    let rRes = llReg(r, c.prim.i8)
    c.emit LLInstr(kind: llZext, result: rRes, castOp: "zext", castSrc: succRes,
                   castDstType: c.prim.i8)
    result = rRes
  of "__atomic_add_fetch":
    let t = c.nextTemp()
    let res = llReg(t, retType)
    c.emit LLInstr(kind: llAtomicrmw, result: res, armwOp: llrmwAdd,
                   armwPtr: args[0], armwVal: args[1], armwOrdering: ordering,
                   armwAlign: align)
    let r = c.nextTemp()
    let rRes = llReg(r, retType)
    c.emit LLInstr(kind: llBinOp, result: rRes, binOp: "add", binLhs: res,
        binRhs: args[1])
    result = rRes
  of "__atomic_sub_fetch":
    let t = c.nextTemp()
    let res = llReg(t, retType)
    c.emit LLInstr(kind: llAtomicrmw, result: res, armwOp: llrmwSub,
                   armwPtr: args[0], armwVal: args[1], armwOrdering: ordering,
                   armwAlign: align)
    let r = c.nextTemp()
    let rRes = llReg(r, retType)
    c.emit LLInstr(kind: llBinOp, result: rRes, binOp: "sub", binLhs: res,
        binRhs: args[1])
    result = rRes
  of "__atomic_fetch_add":
    let t = c.nextTemp()
    let res = llReg(t, retType)
    c.emit LLInstr(kind: llAtomicrmw, result: res, armwOp: llrmwAdd,
                   armwPtr: args[0], armwVal: args[1], armwOrdering: ordering,
                   armwAlign: align)
    result = res
  of "__atomic_fetch_sub":
    let t = c.nextTemp()
    let res = llReg(t, retType)
    c.emit LLInstr(kind: llAtomicrmw, result: res, armwOp: llrmwSub,
                   armwPtr: args[0], armwVal: args[1], armwOrdering: ordering,
                   armwAlign: align)
    result = res
  of "__atomic_fetch_and":
    let t = c.nextTemp()
    let res = llReg(t, retType)
    c.emit LLInstr(kind: llAtomicrmw, result: res, armwOp: llrmwAnd,
                   armwPtr: args[0], armwVal: args[1], armwOrdering: ordering,
                   armwAlign: align)
    result = res
  of "__atomic_fetch_or":
    let t = c.nextTemp()
    let res = llReg(t, retType)
    c.emit LLInstr(kind: llAtomicrmw, result: res, armwOp: llrmwOr,
                   armwPtr: args[0], armwVal: args[1], armwOrdering: ordering,
                   armwAlign: align)
    result = res
  of "__atomic_fetch_xor":
    let t = c.nextTemp()
    let res = llReg(t, retType)
    c.emit LLInstr(kind: llAtomicrmw, result: res, armwOp: llrmwXor,
                   armwPtr: args[0], armwVal: args[1], armwOrdering: ordering,
                   armwAlign: align)
    result = res
  of "__atomic_test_and_set":
    let t = c.nextTemp()
    let res = llReg(t, c.prim.i8)
    c.emit LLInstr(kind: llAtomicrmw, result: res, armwOp: llrmwXchg,
                   armwPtr: args[0], armwVal: llIntTextC("1", c.prim.i8),
                   armwOrdering: ordering, armwAlign: 1)
    let r = c.nextTemp()
    let rRes = llReg(r, c.prim.i1)
    c.emit LLInstr(kind: llIcmp, result: rRes, icmpPred: "ne",
                   icmpLhs: res, icmpRhs: llIntTextC("0", c.prim.i8))
    let r2 = c.nextTemp()
    let r2Res = llReg(r2, c.prim.i8)
    c.emit LLInstr(kind: llZext, result: r2Res, castOp: "zext", castSrc: rRes,
                   castDstType: c.prim.i8)
    result = r2Res
  of "__atomic_clear":
    c.emit LLInstr(kind: llStore, storeValue: llIntTextC("0", c.prim.i8),
                   storePtr: args[0], storeAtomic: true,
                       storeOrdering: ordering,
                   storeAlign: 1)
    result = llNoneVal()
  of "__atomic_thread_fence":
    c.emit LLInstr(kind: llFence, fenceOrdering: ordering)
    result = llNoneVal()
  of "__atomic_signal_fence":
    c.emit LLInstr(kind: llFence, fenceOrdering: ordering,
                   fenceSyncscope: "singlethread")
    result = llNoneVal()
  else:
    var argStr = ""
    for i, a in args:
      if i > 0: argStr.add ", "
      operand(a, argStr)
    if retType.kind == llVoid:
      c.emit LLInstr(kind: llCall, callCallee: llGlobalRef(externName, c.prim.ptrT),
                     callRetType: retType, callArgs: args)
      result = llNoneVal()
    else:
      let t = c.nextTemp()
      let res = llReg(t, retType)
      c.emit LLInstr(kind: llCall, result: res, callCallee: llGlobalRef(externName, c.prim.ptrT),
                     callRetType: retType, callArgs: args)
      result = res

func sizeToI64(c: var LLVMCode; v: LLValue): LLValue =
  ## The `llvm.mem*` intrinsics take an `i64` length; a Leng size expression
  ## is whatever integer the target's `int` is. Sizes are never negative, so a
  ## narrower one zero-extends.
  if v.kind == llvInt or (v.typ.kind == llInt and v.typ.intBits == 64):
    result = v.withType(c.prim.i64)
  else:
    let t = c.nextTemp()
    result = llReg(t, c.prim.i64)
    c.emit LLInstr(kind: llZext, result: result, castOp: "zext", castSrc: v,
                   castDstType: c.prim.i64)

proc genMemIntrinsicCall(c: var LLVMCode; externName: string; args: seq[
    LLValue]; retType: LLType; result: var LLValue) =
  case externName
  of "memcpy":
    c.emit LLInstr(kind: llCall,
      callCallee: llGlobalRef("llvm.memcpy.p0.p0.i64", c.prim.ptrT),
      callRetType: c.prim.voidT,
      callArgs: @[args[0], args[1], args[2], llIntTextC("0", c.prim.i1)])
    declareExtern(c, LLExternDecl(name: "llvm.memcpy.p0.p0.i64",
      raw: "declare void @llvm.memcpy.p0.p0.i64(ptr noalias nocapture writeonly, ptr noalias nocapture readonly, i64, i1 immarg)"))
    result = args[0].withType(c.prim.ptrT)
  of "memmove":
    c.emit LLInstr(kind: llCall,
      callCallee: llGlobalRef("llvm.memmove.p0.p0.i64", c.prim.ptrT),
      callRetType: c.prim.voidT,
      callArgs: @[args[0], args[1], args[2], llIntTextC("0", c.prim.i1)])
    declareExtern(c, LLExternDecl(name: "llvm.memmove.p0.p0.i64",
      raw: "declare void @llvm.memmove.p0.p0.i64(ptr nocapture writeonly, ptr nocapture readonly, i64, i1 immarg)"))
    result = args[0].withType(c.prim.ptrT)
  of "memset":
    let val8 = c.nextTemp()
    let val8Res = llReg(val8, c.prim.i8)
    c.emit LLInstr(kind: llTrunc, result: val8Res, castOp: "trunc",
                   castSrc: args[1], castDstType: c.prim.i8)
    c.emit LLInstr(kind: llCall,
      callCallee: llGlobalRef("llvm.memset.p0.i64", c.prim.ptrT),
      callRetType: c.prim.voidT,
      callArgs: @[args[0], val8Res, args[2], llIntTextC("0", c.prim.i1)])
    declareExtern(c, LLExternDecl(name: "llvm.memset.p0.i64",
      raw: "declare void @llvm.memset.p0.i64(ptr nocapture writeonly, i8, i64, i1 immarg)"))
    result = args[0].withType(c.prim.ptrT)
  of "memcmp":
    let t = c.nextTemp()
    let res = llReg(t, c.prim.i32)
    c.emit LLInstr(kind: llCall, result: res,
      callCallee: llGlobalRef("memcmp", c.prim.ptrT),
      callRetType: c.prim.i32, callArgs: @[args[0], args[1], args[2]])
    declareExtern(c, LLExternDecl(name: "memcmp",
      raw: "declare i32 @memcmp(ptr nocapture, ptr nocapture, i64)"))
    result = res
  else:
    var argStr = ""
    for i, a in args:
      if i > 0: argStr.add ", "
      operand(a, argStr)
    if retType.kind == llVoid:
      c.emit LLInstr(kind: llCall, callCallee: llGlobalRef(externName, c.prim.ptrT),
                     callRetType: retType, callArgs: args)
      result = llNoneVal()
    else:
      let t = c.nextTemp()
      let res = llReg(t, retType)
      c.emit LLInstr(kind: llCall, result: res, callCallee: llGlobalRef(externName, c.prim.ptrT),
                     callRetType: retType, callArgs: args)
      result = res

const
  AtomicBuiltins = [
    "__atomic_load_n", "__atomic_store_n", "__atomic_exchange_n",
    "__atomic_compare_exchange_n",
    "__atomic_add_fetch", "__atomic_sub_fetch",
    "__atomic_fetch_add", "__atomic_fetch_sub",
    "__atomic_fetch_and", "__atomic_fetch_or", "__atomic_fetch_xor",
    "__atomic_test_and_set", "__atomic_clear",
    "__atomic_thread_fence", "__atomic_signal_fence"
  ]
  MemIntrinsics = ["memcpy", "memmove", "memset", "memcmp"]
  GccBuiltins = [
    "__builtin_ctzll", "__builtin_ctz",
    "__builtin_clzll", "__builtin_clz",
    "__builtin_popcountll", "__builtin_popcount",
    "__builtin_bswap16", "__builtin_bswap32", "__builtin_bswap64",
    "__builtin_expect"
  ]

func genGccBuiltinCall(c: var LLVMCode; externName: string; args: seq[LLValue];
    retType: LLType; result: var LLValue) =
  let isI32 = retType.kind == llInt and retType.intBits == 32
  template callIntrinsic(iname: string; rtype: LLType): LLValue =
    let t = c.nextTemp()
    let res = llReg(t, rtype)
    c.emit LLInstr(kind: llCall, result: res,
      callCallee: llGlobalRef(iname, c.prim.ptrT),
      callRetType: rtype, callArgs: @[args[0], llIntTextC("0", c.prim.i1)])
    res
  template callUnary(iname: string; rtype: LLType): LLValue =
    # `llvm.ctpop` and `llvm.bswap` take the value alone: no `is_zero_poison` flag
    let t = c.nextTemp()
    let res = llReg(t, rtype)
    c.emit LLInstr(kind: llCall, result: res,
      callCallee: llGlobalRef(iname, c.prim.ptrT),
      callRetType: rtype, callArgs: @[args[0]])
    res
  case externName
  of "__builtin_ctzll":
    let r = callIntrinsic("llvm.cttz.i64", c.prim.i64)
    if isI32:
      let t = c.nextTemp(); let res = llReg(t, c.prim.i32)
      c.emit LLInstr(kind: llTrunc, result: res, castOp: "trunc", castSrc: r,
          castDstType: c.prim.i32)
      result = res
    else: result = r
  of "__builtin_ctz":
    result = callIntrinsic("llvm.cttz.i32", c.prim.i32)
  of "__builtin_clzll":
    let r = callIntrinsic("llvm.ctlz.i64", c.prim.i64)
    if isI32:
      let t = c.nextTemp(); let res = llReg(t, c.prim.i32)
      c.emit LLInstr(kind: llTrunc, result: res, castOp: "trunc", castSrc: r,
          castDstType: c.prim.i32)
      result = res
    else: result = r
  of "__builtin_clz":
    result = callIntrinsic("llvm.ctlz.i32", c.prim.i32)
  of "__builtin_popcountll":
    let r = callUnary("llvm.ctpop.i64", c.prim.i64)
    if isI32:
      let t = c.nextTemp(); let res = llReg(t, c.prim.i32)
      c.emit LLInstr(kind: llTrunc, result: res, castOp: "trunc", castSrc: r,
          castDstType: c.prim.i32)
      result = res
    else: result = r
  of "__builtin_popcount":
    result = callUnary("llvm.ctpop.i32", c.prim.i32)
  of "__builtin_bswap16":
    result = callUnary("llvm.bswap.i16", c.prim.i16)
  of "__builtin_bswap32":
    result = callUnary("llvm.bswap.i32", c.prim.i32)
  of "__builtin_bswap64":
    result = callUnary("llvm.bswap.i64", c.prim.i64)
  of "__builtin_expect":
    result = args[0]
  of "__builtin_sqrt", "__builtin_sqrtf", "__builtin_floor", "__builtin_floorf",
     "__builtin_ceil", "__builtin_ceilf", "__builtin_trunc", "__builtin_truncf",
     "__builtin_round", "__builtin_roundf":
    # `__builtin_floorf` → `llvm.floor.f32`: the one-operand float intrinsics.
    let single = externName[^1] == 'f'
    let stem = externName.substr(len("__builtin_"),
                                 externName.len - 1 - ord(single))
    let t = c.nextTemp()
    let res = llReg(t, retType)
    c.emit LLInstr(kind: llCall, result: res,
      callCallee: llGlobalRef("llvm." & stem & (if single: ".f32" else: ".f64"),
                              c.prim.ptrT),
      callRetType: retType, callArgs: @[args[0]])
    result = res
  else:
    discard

proc genInstrLLVM(c: var LLVMCode; n: var Cursor; result: var LLValue) =
  # A builtin-backed row lowers exactly like the GCC builtin it stands for, and
  # `genGccBuiltinCall` already emits those: the `llvm.cttz`/`ctlz`/`ctpop`/
  # `bswap` call, the `i1 is_zero_poison` operand, and the i64→i32 truncation.
  # It is keyed on the builtin name, which is what `cBuiltinFor` returns, so
  # `(instr …)` needs no lowering of its own — resolve the row and reuse it.
  # A target-pinned row has no portable spelling by construction, so there
  # `cBuiltinFor` yields "" and this rejects rather than substituting.
  let start = n
  let retType = genTypeLLVMReadOnly(c, getType(c.m, start))    
  n.into:
    var bits = 0
    let op = intrinsicOfCallee(c.m, n, bits)   # `n` is at the callee symbol
    if op == NoIntrinsicOp:
      error c.m, "callee of (instr ...) carries no instruction/intrinsic pragma: ", start

    var args: seq[LLValue] = @[]
    skip n                                  # the callee symbol
    let firstArg = n
    let nLocs = if op.isMemOp: memLocOperands(op) else: 0
    while n.hasMore:
      var a = LLValue()
      if args.len < nLocs and n.exprKind != HaddrC:
        # a block-memory row's read location, a bare lvalue: pass its address
        var lv = LLValue()
        genLvalueLLVM(c, n, lv)
        a = lv.withType(c.prim.ptrT)
      else:
        genExprLLVM(c, n, a)
      args.add a

    c.setLoc(start.info)
    if op.isVolatile:
      # A device register needs one access at the pointee’s width, never
      # split into several accesses or widened to the size of the value.
      let cell = pointeeType(c, getType(c.m, firstArg))
      if cursorIsNil(cell): error c.m, "expected a volatile cell pointer: ", firstArg
      let typ = genTypeLLVMReadOnly(c, cell)
      if typ.kind != llPtr and (typ.kind != llInt or typ.intBits notin [8, 16, 32, 64] or
                               typ.intBits > c.bits):
        error c.m, "volatile access requires a single machine load or store: ", start
      if op == VolatileLoadOp:
        result = llReg(c.nextTemp(), typ)
        c.emit LLInstr(kind: llLoad, result: result, loadPtr: args[0], loadVolatile: true)
      else:
        var value = firstArg
        skip value
        coerceInPlace(c, args[1], getType(c.m, value), cell)
        c.emit LLInstr(kind: llStore, storeValue: args[1], storePtr: args[0], storeVolatile: true)
        result = llNoneVal()
    elif op.isAtomic:
      genAtomicCall(c, cBuiltinFor(op, bits), args, retType, result)
    elif op.isMemOp:
      # The same lowering as a call to the importc'd C function of that name. The
      # location operands are pointers here (`(haddr L)`, or a bare lvalue's
      # address); an absent byte count is the size of the first location's type.
      let nLoc = memLocOperands(op)
      var size: LLValue
      if args.len > nLoc:
        size = sizeToI64(c, args[nLoc])
      else:
        var inner = firstArg
        if inner.exprKind == HaddrC: inc inner
        let typ = genTypeLLVMReadOnly(c, getType(c.m, inner))
        let t1 = c.emitGEP(typ, llNull(c.prim.ptrT), [llIntTextC("1", c.prim.i32)],
            inbounds = false)
        let t2 = c.nextTemp()
        let res = llReg(t2, c.llIntBits(c.bits))
        c.emit LLInstr(kind: llPtrtoint, result: res, castOp: "ptrtoint", castSrc: t1,
                       castDstType: c.llIntBits(c.bits))
        size = sizeToI64(c, res)
      let callArgs =
        if op == ZeroMemOp: @[args[0], llIntTextC("0", c.prim.i32), size]
        else: @[args[0], args[1], size]
      let name = case op
                 of ZeroMemOp: "memset"
                 of CopyMemOp: "memcpy"
                 else: "memcmp"
      genMemIntrinsicCall(c, name, callArgs, retType, result)

    else:
      let builtin = cBuiltinFor(op, bits)
      if builtin.len == 0:
        # We can't find gcc builtin for it, but it means that intrinsic is
        # target specific and currently unsupported

        error c.m, "the LLVM backend has no lowering for this instruction: ", start

      genGccBuiltinCall(c, builtin, args, retType, result)


proc genCallWithType(c: var LLVMCode; n: var Cursor; retType: LLType;
    result: var LLValue) =
  let callInfo = n.info
  n.into:

    var callee = LLValue()
    var calleeExtern = ""
    if n.kind == Symbol:
      let calleeSym = n.symId
      c.requestedSyms.incl calleeSym
      calleeExtern = getExternName(c, calleeSym)
      let decl = c.m.getDeclOrNil(calleeSym)
      if decl != nil and decl.kind == ProcY:
        let bare = mangleSym(c, calleeSym)
        let ftype = genFuncTypeLLVM(c, decl.pos)
        callee = llGlobalRef(bare, ftype)
        inc n
      else:
        genExprLLVM(c, n, callee)
    else:
      genExprLLVM(c, n, callee)

    var args: seq[LLValue] = @[]
    while n.hasMore:
      var arg = LLValue(); genExprLLVM(c, n, arg)
      args.add arg
    while n.hasMore: skip n

  if calleeExtern != "":
    if calleeExtern in AtomicBuiltins:
      genAtomicCall(c, calleeExtern, args, retType, result)
      return
    if calleeExtern in MemIntrinsics:
      genMemIntrinsicCall(c, calleeExtern, args, retType, result)
      return
    if calleeExtern in GccBuiltins:
      genGccBuiltinCall(c, calleeExtern, args, retType, result)
      return

  if retType.kind == llVoid:
    c.setLoc(callInfo)
    c.emit LLInstr(kind: llCall, callCallee: callee, callRetType: retType,
                   callArgs: args)
    result = llNoneVal()
  else:
    let t = c.nextTemp()
    let res = llReg(t, retType)
    c.setLoc(callInfo)
    c.emit LLInstr(kind: llCall, result: res, callCallee: callee,
                   callRetType: retType, callArgs: args)
    result = res

proc genCallLLVM(c: var LLVMCode; n: var Cursor; result: var LLValue) =
  let ptrT = c.prim.ptrT
  genCallWithType(c, n, ptrT, result)

proc genCallExprLLVM(c: var LLVMCode; n: var Cursor; result: var LLValue) =
  genCallLLVM(c, n, result)

func isLengInt(tk: LengType): bool {.inline.} =
  tk in {IT, UT, CT, BoolT, EnumT}

func isLengFloat(tk: LengType): bool {.inline.} =
  tk == FT

func isLengPtr(tk: LengType): bool {.inline.} =
  tk in {PtrT, AptrT, ProctypeT}

func wrapInt(x: uint64; bits: int; unsigned: bool): uint64 =
  ## `x` truncated to `bits`, then zero- or sign-extended back to 64 bits.
  result = x
  if bits < 64:
    let mask = (1'u64 shl bits) - 1'u64
    if unsigned or ((x shr (bits - 1)) and 1'u64) == 0'u64: result = x and mask
    else: result = x or not mask

func intLiteralBits(text: string): uint64 =
  ## Canonical integer text as a 64-bit bit pattern, including negative values.
  let neg = text.len > 0 and text[0] == '-'
  var x = 0'u64
  for i in (if neg: 1 else: 0) ..< text.len:
    x = x * 10'u64 + uint64(ord(text[i]) - ord('0'))
  if neg: x = 0'u64 - x
  result = x

func foldIntConst(text: string; srcBits: int; srcUnsigned: bool;
                  destTyp: LLType; destUnsigned: bool): LLValue =
  ## The decimal integer constant `text` of a `srcBits` wide type, converted to
  ## `destTyp` as `trunc`, `zext` or `sext` would convert it.
  var x = intLiteralBits(text)
  x = wrapInt(wrapInt(x, srcBits, srcUnsigned), destTyp.intBits, destUnsigned)
  result = llIntTextC(if destUnsigned: $x else: $cast[int64](x), destTyp)

proc coerceValueLLVM(c: var LLVMCode; val: LLValue; srcTypeCursor, destTypeCursor: Cursor;
                     result: var LLValue) =
  let destTyp = genTypeLLVMReadOnly(c, destTypeCursor)
  let destTK = scalarTypeKind(c, destTypeCursor)
  if destTK == BoolT and scalarTypeKind(c, srcTypeCursor) in
      {IT, UT, CT, FT, PtrT, AptrT, ProctypeT}:
    # A bool is `x != 0`, as a C cast to `bool` makes it; a `trunc` (or no
    # instruction, from an `i8`) would keep the low byte: 256 gave false, 2 a
    # bool that is neither.
    let nonZero = llReg(c.nextTemp(), c.prim.i1)
    if isFloatType(val.typ):
      c.emit LLInstr(kind: llFcmp, result: nonZero, fcmpPred: "une",
                     fcmpLhs: val, fcmpRhs: llFloatText("0.0", val.typ))
    else:
      c.emit LLInstr(kind: llIcmp, result: nonZero, icmpPred: "ne",
                     icmpLhs: val, icmpRhs: zeroVal(val.typ))
    result = llReg(c.nextTemp(), destTyp)
    c.emit LLInstr(kind: llZext, result: result, castOp: "zext",
                   castSrc: nonZero, castDstType: destTyp)
    return
  if typeEq(val.typ, destTyp):
    result = val
    return
  let srcTK = scalarTypeKind(c, srcTypeCursor)
  let t = c.nextTemp()

  if isLengPtr(srcTK) and isLengPtr(destTK):
    result = val.withType(destTyp)
    return
  elif isLengPtr(destTK) and isLengInt(srcTK):
    let res = llReg(t, destTyp)
    c.emit LLInstr(kind: llInttoptr, result: res, castOp: "inttoptr",
        castSrc: val, castDstType: destTyp)
    result = res
  elif isLengInt(destTK) and isLengPtr(srcTK):
    let res = llReg(t, destTyp)
    c.emit LLInstr(kind: llPtrtoint, result: res, castOp: "ptrtoint",
        castSrc: val, castDstType: destTyp)
    result = res
  elif isLengFloat(srcTK) and isLengFloat(destTK):
    let srcBits = typeSizeBits(c, srcTypeCursor)
    let destBits = typeSizeBits(c, destTypeCursor)
    let res = llReg(t, destTyp)
    if srcBits < destBits:
      c.emit LLInstr(kind: llFpext, result: res, castOp: "fpext", castSrc: val,
          castDstType: destTyp)
    else:
      c.emit LLInstr(kind: llFptrunc, result: res, castOp: "fptrunc",
          castSrc: val, castDstType: destTyp)
    result = res
  elif isLengFloat(srcTK) and isLengInt(destTK):
    let res = llReg(t, destTyp)
    if destTK in {UT, CT, BoolT}:
      c.emit LLInstr(kind: llFptoui, result: res, castOp: "fptoui",
          castSrc: val, castDstType: destTyp)
    else:
      c.emit LLInstr(kind: llFptosi, result: res, castOp: "fptosi",
          castSrc: val, castDstType: destTyp)
    result = res
  elif isLengInt(srcTK) and isLengFloat(destTK):
    let res = llReg(t, destTyp)
    if srcTK in {UT, CT, BoolT}:
      c.emit LLInstr(kind: llUitofp, result: res, castOp: "uitofp",
          castSrc: val, castDstType: destTyp)
    else:
      c.emit LLInstr(kind: llSitofp, result: res, castOp: "sitofp",
          castSrc: val, castDstType: destTyp)
    result = res
  elif isLengInt(srcTK) and isLengInt(destTK):
    # Constant integer casts fold to the target type with no instruction.
    if val.kind == llvInt:
      result = foldIntConst(val.intText, val.typ.intBits, srcTK in {UT, CT, BoolT},
                            destTyp, destTK in {UT, CT, BoolT})
      return
    let srcBits = typeSizeBits(c, srcTypeCursor)
    let destBits = typeSizeBits(c, destTypeCursor)
    if srcBits < destBits:
      let res = llReg(t, destTyp)
      if srcTK in {UT, CT, BoolT}:
        c.emit LLInstr(kind: llZext, result: res, castOp: "zext", castSrc: val,
            castDstType: destTyp)
      else:
        c.emit LLInstr(kind: llSext, result: res, castOp: "sext", castSrc: val,
            castDstType: destTyp)
      result = res
    elif srcBits > destBits:
      let res = llReg(t, destTyp)
      c.emit LLInstr(kind: llTrunc, result: res, castOp: "trunc", castSrc: val,
          castDstType: destTyp)
      result = res
    else:
      result = val.withType(destTyp)
      return
  else:
    var destResolved = navigateToObjectBody(c.m, destTypeCursor)
    let anonDestType = genTypeLLVMReadOnly(c, destResolved)
    if typeEq(anonDestType, val.typ):
      result = val.withType(destTyp)
      return

    # scalars already checked
    # This means that frontend forgot to generate memcpy
    # and old bitcast generation in this branch was wrong
    error c.m,
      "the LLVM backend cannot convert " & serialize(val.typ) & " to: ",
      destTypeCursor

proc genConvOrCast(c: var LLVMCode; n: var Cursor; result: var LLValue) =
  n.into:
    let destTypeCursor = n
    skip n
    let srcTypeCursor = getType(c.m, n)
    var val = LLValue(); genExprLLVM(c, n, val)
    coerceValueLLVM(c, val, srcTypeCursor, destTypeCursor, result)
    while n.hasMore: skip n

proc genAddrLLVM(c: var LLVMCode; n: var Cursor; result: var LLValue) =
  var lval = LLValue()
  n.into:
    genLvalueLLVM(c, n, lval)
    if n.hasMore and n.typeQual == CpprefQ:
      skip n
    while n.hasMore: skip n
  result = lval.withType(c.prim.ptrT)

proc genFieldPtrLLVM(c: var LLVMCode; objBody: Cursor; fldSym: SymId;
                     gepType: LLType; gepTarget: LLValue): LLValue =
  let access = fieldAccessLLVM(c, objBody, fldSym)
  let idx0 = llIntTextC("0", c.prim.i32)
  if access.isBranch:
    let unionPtr = c.emitGEP(gepType, gepTarget, [idx0, llIntTextC(
        $access.index, c.prim.i32)])
    result = c.emitGEP(access.branchType, unionPtr, [idx0, llIntTextC(
        $access.branchIndex, c.prim.i32)])
  else:
    result = c.emitGEP(gepType, gepTarget, [idx0, llIntTextC($access.index,
        c.prim.i32)])

proc emitBaseGEP(c: var LLVMCode; objType: LLType; baseValue: LLValue;
                 nifBody: var Cursor; inhDepth: int): (LLType, LLValue) =
  result = (objType, baseValue)
  var curBody = nifBody
  for i in 0 ..< inhDepth:
    let baseTypeCursor = baseTypeOfObject(c.m, curBody)
    result = (genTypeLLVMReadOnly(c, baseTypeCursor),
              c.emitGEP(result[0], result[1],
                        [llIntTextC("0", c.prim.i32), llIntTextC("0", c.prim.i32)]))
    if not cursorIsNil(baseTypeCursor):
      curBody = navigateToObjectBody(c.m, baseTypeCursor)
  nifBody = curBody

func isAddressableExpr(n: Cursor): bool {.inline.} =
  ## True iff `genLvalueLLVM` can take `n`'s address directly; false ⇒ it's a
  ## pure rvalue (aconstr/oconstr/par/call) that must be materialised into a temp.
  case n.exprKind
  of NoExpr: result = n.kind == Symbol
  of DerefC, AtC, PatC, DotC, ErrvC, OvfC, BaseobjC: result = true
  else: result = false

proc genAggregateBase(c: var LLVMCode; n: var Cursor; result: var LLValue) =
  if isAddressableExpr(n):
    genLvalueLLVM(c, n, result)
  else:
    # Evaluate an rvalue exactly once and give it an address for the GEP.
    var val = LLValue()
    genExprLLVM(c, n, val)
    result = llReg(c.nextTemp(), c.prim.ptrT)
    c.emitAlloca(result.regName, val.typ)
    c.emitStore(val, result)

proc genDotLLVM(c: var LLVMCode; n: var Cursor; result: var LLValue) =
  var objType: Cursor
  var obj = LLValue()
  var fldSym: SymId
  var inhDepth = 0
  n.into:
    objType = getNominalType(c.m, n)
    genAggregateBase(c, n, obj)
    fldSym = n.symId
    skip n
    # A `dot` only carries an inheritance depth when it has one. After the
    # field symbol the bounded scope can be empty, so do not read `kind`
    # past it: the next tree's literal would be mistaken for a depth.
    if n.hasMore and n.kind == IntLit:
      inhDepth = int(intVal(n))
      inc n
    while n.hasMore: skip n

  var curType = objType
  var curBody = navigateToObjectBody(c.m, curType)
  let objTypeLL = genTypeLLVMReadOnly(c, curType)
  var gepTarget = obj
  var gepType = objTypeLL
  for i in 0 ..< inhDepth:
    gepTarget = c.emitGEP(gepType, gepTarget, [llIntTextC("0", c.prim.i32),
        llIntTextC("0", c.prim.i32)])
    let baseTypeCursor = baseTypeOfObject(c.m, curBody)
    if not cursorIsNil(baseTypeCursor):
      curType = baseTypeCursor
      curBody = navigateToObjectBody(c.m, curType)
      gepType = genTypeLLVMReadOnly(c, curType)
  result = genFieldPtrLLVM(c, curBody, fldSym, gepType, gepTarget).withType(c.prim.ptrT)

proc genIndexLLVM(c: var LLVMCode; n: var Cursor; result: var LLValue) =
  ## C's integer promotion (`byte` 200 must not become -56).
  ## Other backends also do it, but integer promotion might be incorrect.
  let typ = scalarTypeKind(c, getType(c.m, n))
  genExprLLVM(c, n, result)
  if typ in {UT, CT, BoolT} and result.typ.kind == llInt and
      result.typ.intBits < c.bits:
    let wide = llReg(c.nextTemp(), c.llIntBits(c.bits))
    c.emit LLInstr(kind: llZext, result: wide, castOp: "zext", castSrc: result,
                   castDstType: wide.typ)
    result = wide

proc genAtLLVM(c: var LLVMCode; n: var Cursor; result: var LLValue) =
  var arrType: Cursor
  var arr = LLValue()
  var idx = LLValue()
  n.into:
    arrType = getType(c.m, n)
    genAggregateBase(c, n, arr)
    genIndexLLVM(c, n, idx)
    while n.hasMore: skip n
  let arrTypeName = genTypeLLVMReadOnly(c, arrType)
  result = c.emitGEP(arrTypeName, arr,
            [llIntTextC("0", c.prim.i32), idx]).withType(c.prim.ptrT)

proc genPatLLVM(c: var LLVMCode; n: var Cursor; result: var LLValue) =
  var baseType: Cursor
  var base = LLValue()
  var idx = LLValue()
  n.into:
    baseType = getType(c.m, n)
    genExprLLVM(c, n, base)
    genIndexLLVM(c, n, idx)
    while n.hasMore: skip n
  let elemCursor = pointeeType(c, baseType)
  if cursorIsNil(elemCursor):
    error c.m, "expected pointer type for `pat` but got: ", baseType
  let elemType = genTypeLLVMReadOnly(c, elemCursor)
  result = c.emitGEP(elemType, base, [idx], inbounds = false).withType(c.prim.ptrT)

proc genSizeofLLVM(c: var LLVMCode; n: var Cursor; result: var LLValue) =
  var typ: LLType
  n.into:
    typ = genTypeLLVM(c, n)
    while n.hasMore: skip n
  let t1 = c.emitGEP(typ, llNull(c.prim.ptrT), [llIntTextC("1", c.prim.i32)],
      inbounds = false)
  let t2 = c.nextTemp()
  let res = llReg(t2, c.llIntBits(c.bits))
  c.emit LLInstr(kind: llPtrtoint, result: res, castOp: "ptrtoint", castSrc: t1,
                 castDstType: c.llIntBits(c.bits))
  result = res

proc isGlobalSym(c: var LLVMCode; s: SymId): bool =
  let d = c.m.getDeclOrNil(s)
  result = (d != nil and d.kind in {GvarY, TvarY, ConstY, ProcY}) or
           s in c.emittedConsts

proc genLvalueLLVM(c: var LLVMCode; n: var Cursor; result: var LLValue) =
  case n.exprKind
  of NoExpr:
    if n.kind == Symbol:
      let s = n.symId
      c.requestedSyms.incl s
      let name = mangleSym(c, s)
      inc n
      if isGlobalSym(c, s):
        result = llGlobalRef(name, c.prim.ptrT)
      else:
        result = llReg(name, c.prim.ptrT)
    else:
      error c.m, "expected expression but got: ", n
  of DerefC:
    var ptrVal = LLValue()
    n.into:
      genExprLLVM(c, n, ptrVal)
      if n.hasMore and n.typeQual == CpprefQ:
        skip n
      while n.hasMore: skip n
    result = ptrVal.withType(c.prim.ptrT)
  of AtC:
    genAtLLVM(c, n, result)
  of PatC:
    genPatLLVM(c, n, result)
  of DotC:
    genDotLLVM(c, n, result)
  of ErrvC:
    result = llGlobalRef("LENGC_ERR_", c.prim.ptrT)
    skip n
  of OvfC:
    result = llGlobalRef("LENGC_OVF_", c.prim.ptrT)
    skip n
  of BaseobjC:
    n.into:
      skip n
      skip n
      genLvalueLLVM(c, n, result)
      while n.hasMore: skip n
  of SufC, ParC, AddrC, HaddrC, NilC, InfC, NeginfC, NanC, FalseC, TrueC, DefinedC,
     AndC, OrC, NotC, NegC, SizeofC, AlignofC, OffsetofC,
     OconstrC, AconstrC,
     AddC, SubC, MulC, DivC, ModC, ShrC, ShlC,
     BitandC, BitorC, BitxorC, BitnotC,
     EqC, NeqC, LeC, LtC, CastC, ConvC, CallC, InstrC:
    error c.m, "not an lvalue: ", n

proc genExprLLVM(c: var LLVMCode; n: var Cursor; result: var LLValue) =
  # Expression-producing templates are the common case (`>=` is one), so the
  # frame has to open here too, not just on statements (#1987).
  withExpansionFrames(c, n.info):
    genExprBodyLLVM(c, n, result)

proc genExprBodyLLVM(c: var LLVMCode; n: var Cursor; result: var LLValue) =
  case n.exprKind
  of NoExpr:
    case n.kind
    of IntLit:
      let i = intVal(n)
      inc n
      result = llIntTextC($i, c.llIntBits(c.bits))
    of UIntLit:
      let i = uintVal(n)
      inc n
      result = llIntTextC($i, c.llIntBits(c.bits))
    of FloatLit:
      let f = floatVal(n)
      inc n
      result = LLValue(kind: llvFloat, floatText: llFloatHexText(f),
          typ: c.prim.f64)
    of CharLit:
      let ch = n.charLit
      inc n
      result = llIntTextC($ord(ch), c.prim.i8)
    of StrLit:
      let s = c.m.pool.strings[n.litId]
      inc n
      let globalName = ".str." & $c.strLitCounter
      inc c.strLitCounter
      var escaped = newStringOfCap(s.len + 10)
      for ch in s:
        let o = ord(ch)
        if o < 32 or o > 126 or ch == '"' or ch == '\\':
          escaped.add '\\'
          escaped.add "0123456789ABCDEF"[o shr 4]
          escaped.add "0123456789ABCDEF"[o and 0xF]
        else:
          escaped.add ch
      let arrTyp = newLLArrayType(s.len + 1, c.prim.i8)
      c.module.globals.add LLGlobal(name: globalName,
        typ: arrTyp, initVal: LLValue(kind: llvCString,
          strVal: escaped & "\\00", typ: arrTyp), isConstant: true,
          isPrivate: true)
      result = llGlobalRef(globalName, c.prim.ptrT)
    of Symbol:
      let s = n.symId
      c.requestedSyms.incl s
      let name = mangleSym(c, s)
      let symType = getType(c.m, n)
      let decl = c.m.getDeclOrNil(s)
      inc n
      if symType.typeKind == EnumT and decl != nil and decl.kind notin {VarY,
          GvarY, TvarY}:
        var enumBody = symType
        inc enumBody
        let baseTyp = genTypeLLVMReadOnly(c, enumBody)
        skip enumBody
        while enumBody.hasMore:
          if enumBody.substructureKind == EfldU:
            enumBody.into:
              if enumBody.kind == SymbolDef and enumBody.symId == s:
                inc enumBody
                if enumBody.kind == IntLit:
                  result = llIntTextC($intVal(enumBody), baseTyp)
                elif enumBody.kind == UIntLit:
                  result = llIntTextC($uintVal(enumBody), baseTyp)
                else:
                  result = llIntTextC("0", baseTyp)
                return
              while enumBody.hasMore: skip enumBody
          else:
            skip enumBody
        result = llIntTextC("0", baseTyp)
        return
      if decl != nil and decl.kind == ProcY:
        # A proc value is a function pointer — plain `ptr` under opaque pointers.
        # `getType` of a proc symbol returns its `params` cursor, not a type, so
        # don't feed it to genTypeLLVM (it rejects ParamsT).
        result = llGlobalRef(name, c.prim.ptrT)
        return
      let typ = genTypeLLVMReadOnly(c, symType)
      let prefix = if isGlobalSym(c, s): "@" else: "%"
      let base = if prefix == "@": llGlobalRef(name, c.prim.ptrT)
                 else: llReg(name, c.prim.ptrT)
      result = c.emitLoad(base, typ)
    else:
      let exprType = getType(c.m, n)
      let typ = genTypeLLVMReadOnly(c, exprType)
      var lval = LLValue(); genLvalueLLVM(c, n, lval)
      result = c.emitLoad(lval, typ)
  of FalseC:
    skip n
    result = llIntTextC("0", c.prim.i8)
  of TrueC:
    skip n
    result = llIntTextC("1", c.prim.i8)
  of DefinedC:
    # a platform test outside an `ite` condition: just its value
    result = llIntTextC(if platformTestHolds(n, c.m.facts): "1" else: "0", c.prim.i8)
    skip n
  of NilC:
    skip n
    result = llNull(c.prim.ptrT)
  of InfC, NeginfC, NanC:
    result = specialFloat(n.exprKind, c.prim.f64)
    skip n
  of AddC: signedBinOp(c, n, "add", result)
  of SubC: signedBinOp(c, n, "sub", result)
  of MulC: signedBinOp(c, n, "mul", result)
  of DivC: unsignedBinOp(c, n, "sdiv", "udiv", result)
  of ModC: unsignedBinOp(c, n, "srem", "urem", result)
  of ShlC: signedBinOp(c, n, "shl", result)
  of ShrC: unsignedBinOp(c, n, "ashr", "lshr", result)
  of BitandC: signedBinOp(c, n, "and", result)
  of BitorC: signedBinOp(c, n, "or", result)
  of BitxorC: signedBinOp(c, n, "xor", result)
  of BitnotC:
    var typ: LLType
    var val = LLValue()
    n.into:
      let typCursor = n
      typ = genTypeLLVM(c, n)
      let srcType = getType(c.m, n)
      genExprLLVM(c, n, val)
      if not typeEq(val.typ, typ):
        coerceInPlace(c, val, srcType, typCursor)
      while n.hasMore: skip n
    let t = c.nextTemp()
    let res = llReg(t, typ)
    c.emit LLInstr(kind: llBinOp, result: res, binOp: "xor", binLhs: val,
                   binRhs: llIntTextC("-1", typ))
    result = res
  of NegC:
    var typ: LLType
    var val = LLValue()
    n.into:
      typ = genTypeLLVM(c, n)
      genExprLLVM(c, n, val)
      while n.hasMore: skip n
    let t = c.nextTemp()
    let res = llReg(t, typ)
    if isFloatType(typ):
      c.emit LLInstr(kind: llFneg, result: res, fnegVal: val)
      result = res
    else:
      c.emit LLInstr(kind: llBinOp, result: res, binOp: "sub",
                     binLhs: llIntTextC("0", typ), binRhs: val)
      result = res
  of EqC: genBoolCmpOp(c, n, "eq", "eq", result)
  of NeqC: genBoolCmpOp(c, n, "ne", "ne", result)
  of LeC: genBoolCmpOp(c, n, "sle", "ule", result)
  of LtC: genBoolCmpOp(c, n, "slt", "ult", result)
  of AndC:
    let andInfo = n.info
    let resName = c.nextTemp()
    var lhs = LLValue()
    var rhs = LLValue()
    n.into:
      let i8 = c.prim.i8
      c.emitAlloca(resName, i8)
      c.emitStore(llIntTextC("0", c.prim.i8), llReg(resName, c.prim.ptrT))
      genExprLLVM(c, n, lhs)
      let lhsBool = c.nextTemp()
      let lhsBoolRes = llReg(lhsBool, c.prim.i1)
      c.setLoc(andInfo)
      c.emit LLInstr(kind: llIcmp, result: lhsBoolRes, icmpPred: "ne",
                     icmpLhs: lhs, icmpRhs: zeroVal(lhs.typ))
      let rhsLabel = c.nextLabel()
      let endLabel = c.nextLabel()
      c.emit LLInstr(kind: llCondBr, condBrCond: lhsBoolRes,
                     condBrTrue: rhsLabel, condBrFalse: endLabel)
      discard c.startBlock(rhsLabel)
      genExprLLVM(c, n, rhs)
      let rhsBool = c.nextTemp()
      let rhsBoolRes = llReg(rhsBool, c.prim.i1)
      c.setLoc(andInfo)
      c.emit LLInstr(kind: llIcmp, result: rhsBoolRes, icmpPred: "ne",
                     icmpLhs: rhs, icmpRhs: zeroVal(rhs.typ))
      let rhsExt = c.nextTemp()
      let rhsExtRes = llReg(rhsExt, c.prim.i8)
      c.emit LLInstr(kind: llZext, result: rhsExtRes, castOp: "zext",
                     castSrc: rhsBoolRes, castDstType: c.prim.i8)
      c.emitStore(rhsExtRes, llReg(resName, c.prim.ptrT))
      c.setLoc(andInfo)
      c.emit LLInstr(kind: llBr, brTarget: endLabel)
      discard c.startBlock(endLabel)
      result = c.emitLoad(llReg(resName, c.prim.ptrT), i8)
      while n.hasMore: skip n
  of OrC:
    let orInfo = n.info
    let resName = c.nextTemp()
    var lhs = LLValue()
    var rhs = LLValue()
    n.into:
      let i8 = c.prim.i8
      c.emitAlloca(resName, i8)
      c.emitStore(llIntTextC("1", c.prim.i8), llReg(resName, c.prim.ptrT))
      genExprLLVM(c, n, lhs)
      let lhsBool = c.nextTemp()
      let lhsBoolRes = llReg(lhsBool, c.prim.i1)
      c.setLoc(orInfo)
      c.emit LLInstr(kind: llIcmp, result: lhsBoolRes, icmpPred: "ne",
                     icmpLhs: lhs, icmpRhs: zeroVal(lhs.typ))
      let rhsLabel = c.nextLabel()
      let endLabel = c.nextLabel()
      c.emit LLInstr(kind: llCondBr, condBrCond: lhsBoolRes,
                     condBrTrue: endLabel, condBrFalse: rhsLabel)
      discard c.startBlock(rhsLabel)
      genExprLLVM(c, n, rhs)
      let rhsBool = c.nextTemp()
      let rhsBoolRes = llReg(rhsBool, c.prim.i1)
      c.setLoc(orInfo)
      c.emit LLInstr(kind: llIcmp, result: rhsBoolRes, icmpPred: "ne",
                     icmpLhs: rhs, icmpRhs: zeroVal(rhs.typ))
      let rhsExt = c.nextTemp()
      let rhsExtRes = llReg(rhsExt, c.prim.i8)
      c.emit LLInstr(kind: llZext, result: rhsExtRes, castOp: "zext",
                     castSrc: rhsBoolRes, castDstType: c.prim.i8)
      c.emitStore(rhsExtRes, llReg(resName, c.prim.ptrT))
      c.setLoc(orInfo)
      c.emit LLInstr(kind: llBr, brTarget: endLabel)
      discard c.startBlock(endLabel)
      result = c.emitLoad(llReg(resName, c.prim.ptrT), i8)
      while n.hasMore: skip n
  of NotC:
    let notInfo = n.info
    var val = LLValue()
    n.into:
      genExprLLVM(c, n, val)
      while n.hasMore: skip n
    let t1 = c.nextTemp()
    let t1Res = llReg(t1, c.prim.i1)
    c.setLoc(notInfo)
    c.emit LLInstr(kind: llIcmp, result: t1Res, icmpPred: "eq",
                   icmpLhs: val, icmpRhs: zeroVal(val.typ))
    let t2 = c.nextTemp()
    let t2Res = llReg(t2, c.prim.i8)
    c.emit LLInstr(kind: llZext, result: t2Res, castOp: "zext", castSrc: t1Res,
                   castDstType: c.prim.i8)
    result = t2Res
  of CastC, ConvC:
    genConvOrCast(c, n, result)
  of CallC:
    let retTypeCursor = getType(c.m, n)
    let retType = genTypeLLVMReadOnly(c, retTypeCursor)
    genCallWithType(c, n, retType, result)
  of InstrC:
    genInstrLLVM(c, n, result)
  of AddrC, HaddrC:
    genAddrLLVM(c, n, result)
  of DerefC:
    let derefType = getType(c.m, n)
    let loadType = genTypeLLVMReadOnly(c, derefType)
    var ptrVal = LLValue()
    n.into:
      genExprLLVM(c, n, ptrVal)
      if n.hasMore and n.typeQual == CpprefQ:
        skip n
      while n.hasMore: skip n
    result = c.emitLoad(ptrVal, loadType)
  of AtC:
    let elemType = getType(c.m, n)
    let loadType = genTypeLLVMReadOnly(c, elemType)
    var lval = LLValue(); genAtLLVM(c, n, lval)
    result = c.emitLoad(lval, loadType)
  of PatC:
    let elemType = getType(c.m, n)
    let loadType = genTypeLLVMReadOnly(c, elemType)
    var lval = LLValue(); genPatLLVM(c, n, lval)
    result = c.emitLoad(lval, loadType)
  of DotC:
    let fldType = getType(c.m, n)
    let loadType = genTypeLLVMReadOnly(c, fldType)
    var lval = LLValue(); genDotLLVM(c, n, lval)
    if fldType.typeKind == FlexarrayT:
      result = lval.withType(c.prim.ptrT)
    else:
      result = c.emitLoad(lval, loadType)
  of SizeofC:
    genSizeofLLVM(c, n, result)
  of AlignofC:
    genSizeofLLVM(c, n, result)
  of OffsetofC:
    var typCursor: Cursor
    var fldSym: SymId
    var typ: LLType
    n.into:
      typCursor = n
      typ = genTypeLLVM(c, n)
      fldSym = n.symId
      inc n
      while n.hasMore: skip n
    let objBody = navigateToObjectBody(c.m, typCursor)
    let fldIdx = fieldIndex(c, objBody, fldSym)
    let t1 = c.emitGEP(typ, llNull(c.prim.ptrT),
            [llIntTextC("0", c.prim.i32), llIntTextC($fldIdx, c.prim.i32)],
                inbounds = false)
    let t2 = c.nextTemp()
    let res = llReg(t2, c.llIntBits(c.bits))
    c.emit LLInstr(kind: llPtrtoint, result: res, castOp: "ptrtoint", castSrc: t1,
                   castDstType: c.llIntBits(c.bits))
    result = res
  of ParC:
    n.into:
      genExprLLVM(c, n, result)
      while n.hasMore: skip n
  of SufC:
    var value: Cursor
    var suffix: Cursor
    var suffixStr: string
    n.into:
      value = n
      skip n
      suffix = n
      suffixStr = c.m.pool.strings[suffix.litId]
      while n.hasMore: skip n
    if value.kind == StrLit:
      genExprLLVM(c, value, result)
    else:
      var val = LLValue(); genExprLLVM(c, value, val)
      var targetTyp = c.prim.i64
      case suffixStr
      of "i64", "u64": targetTyp = c.prim.i64
      of "i32", "u32": targetTyp = c.prim.i32
      of "i16", "u16": targetTyp = c.prim.i16
      of "i8", "u8": targetTyp = c.prim.i8
      of "f64": targetTyp = c.prim.f64
      of "f32": targetTyp = c.prim.f32
      else: discard
      if typeEq(val.typ, targetTyp):
        result = val
      elif val.kind == llvInt and not isFloatType(targetTyp):
        # A suffixed integer literal is a constant of its suffix type.
        result = foldIntConst(val.intText, 64, value.kind == UIntLit, targetTyp,
                              suffixStr.startsWith("u"))
      else:
        let t = c.nextTemp()
        let res = llReg(t, targetTyp)
        if isFloatType(targetTyp):
          # Pick the opcode by the source value's kind: float→float
          # narrows/widens (fptrunc/fpext), int→float is sitofp.
          let srcIsFloat = isFloatType(val.typ)
          if srcIsFloat and val.typ.floatBits > targetTyp.floatBits:
            c.emit LLInstr(kind: llFptrunc, result: res, castOp: "fptrunc",
                           castSrc: val, castDstType: targetTyp)
          elif srcIsFloat:
            c.emit LLInstr(kind: llFpext, result: res, castOp: "fpext",
                           castSrc: val, castDstType: targetTyp)
          else:
            c.emit LLInstr(kind: llSitofp, result: res, castOp: "sitofp",
                           castSrc: val, castDstType: targetTyp)
        else:
          let destBits = case suffixStr
            of "i8", "u8": 8
            of "i16", "u16": 16
            of "i32", "u32": 32
            else: 64
          if c.bits < destBits:
            c.emit LLInstr(kind: llSext, result: res, castOp: "sext",
                           castSrc: val, castDstType: targetTyp)
          elif c.bits > destBits:
            c.emit LLInstr(kind: llTrunc, result: res, castOp: "trunc",
                           castSrc: val, castDstType: targetTyp)
          else:
            result = val
            return
        result = res
  of OconstrC:
    var objTypeCursor: Cursor
    var typ: LLType
    var tmpName: string
    n.into:
      objTypeCursor = n
      typ = genTypeLLVM(c, n)
      tmpName = c.nextTemp()
      c.emitAlloca(tmpName, typ)
      c.emitStore(llZeroInit(typ), llReg(tmpName, c.prim.ptrT))
      while n.hasMore:
        if n.substructureKind == KvU:
          n.into:
            let fldSym = n.symId
            skip n
            let srcType = getType(c.m, n)
            var fieldVal = LLValue(); genExprLLVM(c, n, fieldVal)
            let inhDepth = if n.hasMore and n.kind == IntLit: (let d = int(
                intVal(n)); skip n; d) else: 0
            var curType = objTypeCursor
            var curBody = navigateToObjectBody(c.m, curType)
            var gepType = genTypeLLVMReadOnly(c, curType)
            var gepTarget = llReg(tmpName, c.prim.ptrT)
            for i in 0 ..< inhDepth:
              gepTarget = c.emitGEP(gepType, gepTarget,
                [llIntTextC("0", c.prim.i32), llIntTextC("0", c.prim.i32)])
              let baseTypeCursor = baseTypeOfObject(c.m, curBody)
              if not cursorIsNil(baseTypeCursor):
                curType = baseTypeCursor
                curBody = navigateToObjectBody(c.m, curType)
                gepType = genTypeLLVMReadOnly(c, curType)
            let fldPtr = genFieldPtrLLVM(c, curBody, fldSym, gepType, gepTarget)
            let fldType = typeOfField(c.m, curBody, fldSym)
            coerceInPlace(c, fieldVal, srcType, fldType)
            c.emitStore(fieldVal, fldPtr)
            while n.hasMore: skip n
        else:
          var baseVal = LLValue(); genExprLLVM(c, n, baseVal)
          let basePtr = c.emitGEP(typ, llReg(tmpName, c.prim.ptrT),
            [llIntTextC("0", c.prim.i32), llIntTextC("0", c.prim.i32)])
          c.emitStore(baseVal, basePtr)
      result = c.emitLoad(llReg(tmpName, c.prim.ptrT), typ)
  of AconstrC:
    var arrayTypeCursor: Cursor
    var typ: LLType
    var expectedLen: int
    n.into:
      arrayTypeCursor = n
      typ = genTypeLLVM(c, n)
      expectedLen = fixedArrayLen(c.m, arrayTypeCursor)
      var elemBody = navigateToObjectBody(c.m, arrayTypeCursor)
      inc elemBody
      let elemTyp = genTypeLLVMReadOnly(c, elemBody)
      var current = llUndef(typ)
      var idx = 0
      while n.hasMore:
        var elemVal = LLValue(); genExprLLVM(c, n, elemVal)
        if elemVal.kind == llvInt:
          elemVal.typ = elemTyp
        let t = c.nextTemp()
        let res = llReg(t, typ)
        c.emit LLInstr(kind: llInsertValue, result: res, ivAggregate: current,
                       ivElement: elemVal, ivAggType: typ, ivIndex: idx)
        current = res
        inc idx
      if idx == 0:
        # `(aconstr T)`: the all-zero array, whatever `T`'s length
        result = llZeroInit(typ)
      else:
        if expectedLen >= 0 and idx != expectedLen:
          error c.m, "array literal element count does not match its declared length: ", arrayTypeCursor
        result = current
  of BaseobjC:
    let loadType = genTypeLLVMReadOnly(c, getType(c.m, n))
    var lval = LLValue(); genLvalueLLVM(c, n, lval)
    result = c.emitLoad(lval, loadType)
  of ErrvC, OvfC:
    var lval = LLValue(); genLvalueLLVM(c, n, lval)
    let i8 = c.prim.i8
    result = c.emitLoad(lval, i8)

proc genCondLLVM(c: var LLVMCode; n: var Cursor; result: var LLValue) =
  let condInfo = n.info
  genExprLLVM(c, n, result)
  if result.typ == c.prim.i1:
    return
  let t = c.nextTemp()
  let res = llReg(t, c.prim.i1)
  c.setLoc(condInfo)
  c.emit LLInstr(kind: llIcmp, result: res, icmpPred: "ne",
                 icmpLhs: result, icmpRhs: zeroVal(result.typ))
  result = res
