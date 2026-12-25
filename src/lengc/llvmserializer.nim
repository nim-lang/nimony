#
#
#           Leng Compiler
#        (c) Copyright 2024 Andreas Rumpf
#
#    See the file "license.txt", included in this
#    distribution, for details about the copyright.
#

## LLVM IR serializer: turns the structured `LLModule` into `.ll` text.
##
## This is the *only* place that knows how LLVM IR is spelled. Because
## `LLValue` is a tagged union, value rendering switches on `kind` and never
## inspects string prefixes.

import llvmirmodel

func floatBinOpName(binOp: string): string =
  case binOp
  of "add": "fadd"
  of "sub": "fsub"
  of "mul": "fmul"
  of "sdiv", "udiv": "fdiv"
  of "srem", "urem": "frem"
  else: binOp

const OrderingStr*: array[LLAtomicOrdering, string] = [
  "unordered", "monotonic", "acquire", "release", "acq_rel", "seq_cst"]

const RmwOpStr*: array[LLAtomicrmwOp, string] = [
  "xchg", "add", "sub", "and", "or", "xor",
  "nand", "min", "max", "umin", "umax"]

proc serialize*(typ: LLType; result: var string) =
  ## Append the LLVM type string to `result`. Uses `var string` to avoid
  ## exponential allocation when serializing nested pointer/array/struct types.
  if typ == nil:
    result.add "ptr" # treat nil pointee as opaque ptr
  case typ.kind
  of llVoid: result.add "void"
  of llInt: result.add "i" & $typ.intBits
  of llFloat:
    case typ.floatBits
    of 32: result.add "float"
    of 64: result.add "double"
    of 128: result.add "fp128"
    else: result.add "double"
  of llPtr: result.add "ptr"
  of llArray:
    result.add "[" & $typ.arrLen & " x "
    serialize(typ.arrElem, result)
    result.add "]"
  of llStruct:
    if typ.name.len > 0:
      result.add "%" & typ.name
    else:
      if typ.structPacked: result.add "<"
      result.add "{ "
      for i in 0 ..< typ.structFields.len:
        let f = typ.structFields[i]
        if i > 0: result.add ", "
        serialize(f.typ, result)
      result.add " }"
      if typ.structPacked: result.add ">"
  of llUnion: serialize(typ.repType, result)
  of llFunc: result.add "ptr"

proc serialize*(typ: LLType): string =
  ## Convenience overload. Prefer `serialize(typ, result)` when building into an
  ## existing string to avoid an extra allocation.
  result = ""
  serialize(typ, result)

proc appendParamList*(params: openArray[LLType]; isVarargs: bool;
    result: var string) =
  ## Append a parameter-type list `(t1, t2, ...)` — the shared spelling behind
  ## `declare` lines and varargs call annotations.
  result.add "("
  for i, p in params:
    if i > 0: result.add ", "
    serialize(p, result)
  if isVarargs:
    if params.len > 0: result.add ", "
    result.add "..."
  result.add ")"

proc serializeNamedTypeDef*(nt: LLNamedType; result: var string) =
  ## Render `%Name = type <body>` (or `= type opaque` for forward refs). The
  ## only place that spells named-type-definition syntax.
  result.add "%" & nt.name & " = type "
  if nt.body == nil:
    result.add "opaque"
  elif nt.body.kind == llFunc:
    # function-pointer type definition: `ret (params)*`
    serialize(nt.body.funcRetType, result)
    result.add " ("
    for i in 0 ..< nt.body.funcParamTypes.len:
      let p = nt.body.funcParamTypes[i]
      if i > 0: result.add ", "
      serialize(p, result)
    result.add ")*"
  else:
    var bodyStr = ""
    serialize(nt.body, bodyStr)
    if nt.packed: result.add "<" & bodyStr & ">"
    else: result.add bodyStr
  result.add "\n"

func serializeUnqualified*(v: LLValue; result: var string) =
  ## Append the bare value text without its type prefix.
  case v.kind
  of llvReg: result.add "%" & v.regName
  of llvInt: result.add v.intText
  of llvFloat: result.add v.floatText
  of llvBool: result.add (if v.boolVal: "1" else: "0")
  of llvGlobal: result.add "@" & v.globalName
  of llvNull: result.add "null"
  of llvUndef: result.add "undef"
  of llvZero: result.add "zeroinitializer"
  of llvPoison: result.add "poison"
  of llvCString: result.add "c\"" & v.strVal & "\""
  of llvRawText: result.add v.rawText
  of llvNone: discard

proc operand*(v: LLValue; result: var string) =
  ## Append typed operand: "<type> <value>".
  if v.kind == llvNone: return
  serialize(v.typ, result)
  result.add " "
  serializeUnqualified(v, result)

func resultPrefix(i: LLInstr; result: var string) =
  if i.result.kind != llvNone:
    result.add "%" & i.result.regName & " = "

proc serialize*(i: LLInstr; result: var string) =
  ## Append a single instruction without leading indentation or trailing
  ## newline. The caller adds those.
  case i.kind
  of llBinOp:
    resultPrefix(i, result)
    let isFloat = i.binLhs.typ != nil and i.binLhs.typ.kind == llFloat
    result.add (if isFloat: floatBinOpName(i.binOp) else: i.binOp)
    if not isFloat:
      if i.binNuw: result.add " nuw"
      if i.binNsw: result.add " nsw"
    result.add " "
    operand(i.binLhs, result)
    result.add ", "
    serializeUnqualified(i.binRhs, result)
  of llIcmp:
    resultPrefix(i, result)
    result.add "icmp " & i.icmpPred & " "
    operand(i.icmpLhs, result)
    result.add ", "
    serializeUnqualified(i.icmpRhs, result)
  of llFcmp:
    resultPrefix(i, result)
    result.add "fcmp " & i.fcmpPred & " "
    operand(i.fcmpLhs, result)
    result.add ", "
    serializeUnqualified(i.fcmpRhs, result)
  of llZext, llSext, llTrunc, llFpext, llFptrunc, llSitofp, llUitofp,
     llFptosi, llFptoui, llBitcast, llInttoptr, llPtrtoint:
    resultPrefix(i, result)
    result.add i.castOp & " "
    operand(i.castSrc, result)
    result.add " to "
    serialize(i.castDstType, result)
  of llAlloca:
    resultPrefix(i, result)
    result.add "alloca "
    serialize(i.allocaType, result)
    if i.allocaNumElts.kind != llvNone:
      result.add ", "
      serialize(i.allocaType, result)
      result.add " "
      serializeUnqualified(i.allocaNumElts, result)
    if i.allocaAlign > 0:
      result.add ", align " & $i.allocaAlign
  of llLoad:
    resultPrefix(i, result)
    result.add "load"
    if i.loadAtomic: result.add " atomic"
    if i.loadVolatile: result.add " volatile"
    result.add " "
    serialize(i.result.typ, result)
    result.add ", ptr "
    serializeUnqualified(i.loadPtr, result)
    if i.loadAtomic:
      result.add " " & OrderingStr[i.loadOrdering]
      if i.loadAlign > 0: result.add ", align " & $i.loadAlign
  of llStore:
    result.add "store"
    if i.storeAtomic: result.add " atomic"
    if i.storeVolatile: result.add " volatile"
    result.add " "
    operand(i.storeValue, result)
    result.add ", ptr "
    serializeUnqualified(i.storePtr, result)
    if i.storeAtomic:
      result.add " " & OrderingStr[i.storeOrdering]
      if i.storeAlign > 0: result.add ", align " & $i.storeAlign
  of llGep:
    resultPrefix(i, result)
    result.add "getelementptr "
    if i.gepInbounds: result.add "inbounds "
    serialize(i.gepBaseType, result)
    result.add ", ptr "
    serializeUnqualified(i.gepBase, result)
    for idx in i.gepIndices:
      result.add ", "
      operand(idx, result)
  of llCall:
    if i.result.kind != llvNone:
      result.add "%" & i.result.regName & " = "
    result.add "call "
    serialize(i.callRetType, result)
    if i.callCallee.typ != nil and i.callCallee.typ.kind == llFunc and
       i.callCallee.typ.funcIsVarargs:
      result.add " "
      appendParamList(i.callCallee.typ.funcParamTypes,
                    i.callCallee.typ.funcIsVarargs, result)
    result.add " "
    serializeUnqualified(i.callCallee, result)
    result.add "("
    for j, a in i.callArgs:
      if j > 0: result.add ", "
      operand(a, result)
    result.add ")"
  of llExtractValue:
    resultPrefix(i, result)
    result.add "extractvalue "
    serialize(i.evAggType, result)
    result.add " "
    serializeUnqualified(i.evAggregate, result)
    result.add ", " & $i.evIndex
  of llInsertValue:
    resultPrefix(i, result)
    result.add "insertvalue "
    serialize(i.ivAggType, result)
    result.add " "
    serializeUnqualified(i.ivAggregate, result)
    result.add ", "
    operand(i.ivElement, result)
    result.add ", " & $i.ivIndex
  of llPhi:
    resultPrefix(i, result)
    result.add "phi "
    serialize(i.result.typ, result)
    for j, (val, label) in i.phiIncoming:
      if j > 0: result.add ", "
      result.add " [ "
      serializeUnqualified(val, result)
      result.add ", %" & label & " ]"
  of llSelect:
    resultPrefix(i, result)
    result.add "select i1 "
    serializeUnqualified(i.selCond, result)
    result.add ", "
    operand(i.selTrue, result)
    result.add ", "
    operand(i.selFalse, result)
  of llFneg:
    resultPrefix(i, result)
    result.add "fneg "
    operand(i.fnegVal, result)
  of llRet:
    result.add "ret"
    if i.retVal.kind == llvNone:
      result.add " void"
    else:
      result.add " "
      operand(i.retVal, result)
  of llBr:
    result.add "br label %" & i.brTarget
  of llCondBr:
    result.add "br i1 "
    serializeUnqualified(i.condBrCond, result)
    result.add ", label %" & i.condBrTrue & ", label %" & i.condBrFalse
  of llSwitch:
    result.add "switch "
    serialize(i.switchValType, result)
    result.add " "
    serializeUnqualified(i.switchVal, result)
    result.add ", label %" & i.switchDefault
    result.add " [\n"
    for (cv, label) in i.switchCases:
      result.add "    "
      serialize(i.switchValType, result)
      result.add " "
      serializeUnqualified(cv, result)
      result.add ", label %" & label & "\n"
    result.add "  ]"
  of llUnreachable:
    result.add "unreachable"
  of llAtomicrmw:
    resultPrefix(i, result)
    result.add "atomicrmw " & RmwOpStr[i.armwOp]
    if i.armwSyncscope.len > 0:
      result.add " syncscope(\"" & i.armwSyncscope & "\")"
    result.add " ptr "
    serializeUnqualified(i.armwPtr, result)
    result.add ", "
    operand(i.armwVal, result)
    result.add " " & OrderingStr[i.armwOrdering]
    if i.armwAlign > 0: result.add ", align " & $i.armwAlign
  of llCmpxchg:
    resultPrefix(i, result)
    result.add "cmpxchg"
    if i.cxSyncscope.len > 0:
      result.add " syncscope(\"" & i.cxSyncscope & "\")"
    result.add " ptr "
    serializeUnqualified(i.cxPtr, result)
    result.add ", "
    operand(i.cxExpected, result)
    result.add ", "
    operand(i.cxDesired, result)
    result.add " " & OrderingStr[i.cxSuccessOrdering]
    result.add " " & OrderingStr[i.cxFailureOrdering]
    if i.cxWeak: result.add " weak"
    if i.cxAlign > 0: result.add ", align " & $i.cxAlign
  of llFence:
    result.add "fence"
    if i.fenceSyncscope.len > 0:
      result.add " syncscope(\"" & i.fenceSyncscope & "\")"
    result.add " " & OrderingStr[i.fenceOrdering]
  of llRaw:
    result.add i.rawText

proc serialize*(blk: LLBlock; result: var string) =
  result.add blk.label & ":\n"
  for instr in blk.instrs:
    result.add "  "
    serialize(instr, result)
    if instr.kind != llRaw:
      result.add instr.dbgLoc
    result.add "\n"

proc paramText(f: LLFunc; result: var string) =
  for i, (name, typ) in f.params:
    if i > 0: result.add ", "
    serialize(typ, result)
    result.add " %" & name & ".param"
  if f.isVarargs:
    if f.params.len > 0: result.add ", "
    result.add "..."

proc serialize*(f: LLFunc; result: var string) =
  result.add "define "
  serialize(f.retType, result)
  result.add " @" & f.name & "("
  paramText(f, result)
  result.add ")"
  if f.alwaysInline: result.add " alwaysinline"
  if f.noInline: result.add " noinline"
  if f.metadata.subprogramId != 0:
    result.add " !dbg !" & $f.metadata.subprogramId
  result.add " {\n"
  for i, blk in f.blocks:
    if i == 0:
      result.add blk.label & ":\n"
      for a in f.entryAllocas:
        result.add "  "
        serialize(a, result)
        result.add a.dbgLoc
        result.add "\n"
      for instr in blk.instrs:
        result.add "  "
        serialize(instr, result)
        if instr.kind != llRaw:
          result.add instr.dbgLoc
        result.add "\n"
    else:
      serialize(blk, result)
  result.add "}\n"

proc serialize*(g: LLGlobal; result: var string) =
  result.add "@" & g.name & " = "
  if g.isPrivate: result.add "private "
  if g.isExternal:
    result.add "external "
    if g.isThreadLocal: result.add "thread_local "
    result.add "global "
    serialize(g.typ, result)
  else:
    if g.isThreadLocal: result.add "thread_local "
    result.add (if g.isConstant: "constant " else: "global ")
    serialize(g.typ, result)
    result.add " "
    serializeUnqualified(g.initVal, result)
  if g.align > 0: result.add ", align " & $g.align
  if g.dbgLoc.len > 0: result.add g.dbgLoc

proc serializeExtern*(e: LLExternDecl; result: var string) =
  ## Append a `declare` line. Builtins whose attributes (nocapture/immarg/...)
  ## don't fit the structured form carry a verbatim `raw` line.
  if e.raw.len > 0:
    result.add e.raw
  else:
    result.add "declare "
    serialize(e.retType, result)
    result.add " @" & e.name
    appendParamList(e.params, e.isVarargs, result)

# We use the normal ABI from platforms, so we don't need a datalayout, LLVM infers this info from the triple
const TargetTriple =
  when defined(linux) and defined(amd64): "x86_64-pc-linux-gnu"
  elif defined(linux) and defined(arm64): "aarch64-unknown-linux-gnu"
  elif defined(macosx) and defined(arm64): "arm64-apple-macosx"
  elif defined(macosx) and defined(amd64): "x86_64-apple-macosx"
  elif defined(windows) and defined(amd64): "x86_64-w64-windows-gnu"
  else: ""

proc serializeModule*(llmod: LLModule): string =
  ## Render the whole `.ll` module — the single owner of top-level structure
  ## (header, target, section ordering, metadata emission). Codegen builds the
  ## `LLModule` and hands it here.
  result = "; LLVM IR generated by Lengc\n"
  if TargetTriple.len > 0:
    result.add "target triple = \"" & TargetTriple & "\"\n"
  else:
    result.add "; target triple should be set for your platform\n"
  result.add "\n"

  for td in llmod.typeDefs:
    serializeNamedTypeDef(td, result)
  if llmod.typeDefs.len > 0: result.add "\n"

  for e in llmod.externs:
    serializeExtern(e, result)
    result.add "\n"
  if llmod.externs.len > 0: result.add "\n"

  for g in llmod.globals:
    serialize(g, result)
    result.add "\n"
  if llmod.globals.len > 0: result.add "\n"

  for fn in llmod.funcs:
    serialize(fn, result)
    result.add "\n\n"

  if llmod.hasInitBody:
    serialize(llmod.initFunc, result)
    result.add "\n"
    result.add "@llvm.global_ctors = appending global [1 x { i32, ptr, ptr }] [{ i32, ptr, ptr } { i32 65535, ptr @lengc_init, ptr null }]\n"

  if llmod.metadata.len > 0:
    result.add "\n"
    result.add "!llvm.dbg.cu = !{!" & $llmod.cuId & "}\n"
    result.add "!llvm.module.flags = !{!" & $llmod.dwarfVerId & ", !" &
        $llmod.diVerId & "}\n"
    for i, md in llmod.metadata:
      result.add "!" & $i & " = " & md & "\n"
