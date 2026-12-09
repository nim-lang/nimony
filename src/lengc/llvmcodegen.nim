#
#
#           Leng Compiler
#        (c) Copyright 2024 Andreas Rumpf
#
#    See the file "license.txt", included in this
#    distribution, for details about the copyright.
#

# We produce LLVM IR via a structured model (llvmirmodel.nim) which a
# serializer (llvmserializer.nim) renders to .ll text. All LLVM syntax
# knowledge lives in the serializer.

when defined(nimony):
  # See llvmirmodel.nim: a nil `LLType` means "no type here"; the generators
  # (all `include`d into this module) rely on that throughout.
  {.feature: "lenientnils".}

import std / [assertions, syncio, sets, formatfloat,
    strutils, sequtils, tables]
from std / os import changeFileExt, splitFile, extractFilename, fileExists,
    getCurrentDir, absolutePath
import ".." / lib / vfs

import ".." / lib / nifcoreparse # re-exports nifcore
import ".." / lib / nifcdecl # leng_model replacement
import mangler
import noptions
import ".." / lib / symparser
import typenav, nifmodules # nifcore MainModule + getType (local)
import llvmirmodel, llvmserializer

# nifcore compatibility shims (see shoggoth/codegen.nim for rationale).
proc litId(c: Cursor): StrId {.inline.} = strId(c)
func info(c: Cursor): NifLineInfo {.inline.} = rawLineInfo(c)
func firstSon(c: Cursor): Cursor {.inline.} =
  result = c
  inc result
proc toString(c: Cursor; spaces: bool): string =
  var buf = createTokenBuf(8, c.pool, c.tags)
  buf.addSubtree c
  result = nifcoreparse.toString(buf)

const InitFuncIdx* = -1

type
  LLVMGenFlag* = enum
    gfMainModule

  LLVMCurrentProc* = object
    funcIdx*: int            # index into module.funcs (InitFuncIdx for init func)
    dbgLoc*: string          # current debug location for next instruction
    needsTerminator*: bool
    breakStack*: seq[string] # loop-end labels for `break`
    loopHeads*: seq[string]  # loop-header labels for a `(continue …)` back-edge
    vflags*: HashSet[SymId]
    retType*: LLType
    retTypeCursor*: Cursor
    spName*: string
    spLine*: int
    spScopeLine*: int
    subprogramId*: int
    subprogramFileId*: int
    retainedNodes*: seq[int]
    frameStack*: seq[CrucialOrigin] # active template expansions, outermost first;
                                    # pushed when the walk enters a node whose
                                    # head info carries a forged filename

  DebugInfo* = object
    nextMetadataId*: int
    metadata*: seq[string]                # accumulated metadata nodes
    fileIds*: Table[int, int]             # FileId (as int) -> DIFile metadata id
    cuId*: int                            # DICompileUnit metadata id
    diTypeCache*: Table[SymId, int]       # SymId -> DIType metadata id
    diBasicTypeCache*: Table[string, int] # "i32"/"float"/… -> DIBasicType id
    compositeTypeDone*: HashSet[SymId]    # symIds with fully built DICompositeType
    globalExprs*: seq[int] # DIGlobalVariableExpression IDs for DICompileUnit globals
    fileIdsByName*: Table[string, int]  # source path -> DIFile meta
    inlineSpCache*: Table[string, int] # expanded routine (mangled) -> spId
    nullSigId*: int # shared `!DISubroutineType(types: !{null})` for template SPs

type
  PrimTypes* = object
    voidT*, i1*, i8*, i16*, i32*, i64*, ptrT*, f32*, f64*: LLType

  LLVMCode* = object
    m: MainModule
    module*: LLModule
    currentBlockIdx*: int
    nextTempCounter*: int
    nextLabelCounter*: int
    prim*: PrimTypes
    bits: int
    flags: set[LLVMGenFlag]
    requestedSyms*: HashSet[SymId]
    declaredExterns*: HashSet[string] # to avoid duplicate extern declarations
    emittedConsts*: HashSet[SymId]    # local consts emitted as global constants
    inToplevel: bool
    currentProc: LLVMCurrentProc
    strLitCounter*: int               # global counter for string literal names
    debug*: DebugInfo

func initPrimTypes*(): PrimTypes =
  result = default(PrimTypes)
  result.voidT = newLLVoidType()
  result.i1 = newLLIntType(1)
  result.i8 = newLLIntType(8)
  result.i16 = newLLIntType(16)
  result.i32 = newLLIntType(32)
  result.i64 = newLLIntType(64)
  result.ptrT = newLLPtrType()
  result.f32 = newLLFloatType(32)
  result.f64 = newLLFloatType(64)

func initLLVMCode*(m: sink MainModule; flags: set[LLVMGenFlag];
    bits: int): LLVMCode =
  result = LLVMCode(m: m, flags: flags, bits: bits, inToplevel: true,
                    prim: initPrimTypes())

func llIntBits*(c: LLVMCode; n: int): LLType =
  case n
  of 1: c.prim.i1
  of 8: c.prim.i8
  of 16: c.prim.i16
  of 32: c.prim.i32
  of 64: c.prim.i64
  else: newLLIntType(n)

proc errorAt(m: MainModule; msg: string; n: Cursor) {.noreturn.} =
  ## `error` without the trailing render of `n`, for a message that already names
  ## what is wrong in prose (the render would append the raw mangled symbol).
  let info = rawLineInfo(n)
  if info.isValid:
    write stdout, realFile(m.pool.filenames[info.file])
    write stdout, "(" & $info.line & ", " & $(info.col+1) & ") "
  # `Error: `, not the `[Error] ` of the rendering `error` above: this is a
  # user-facing diagnostic, and that is the spelling every other user-facing
  # nimony error uses (the test harness keys the expected exit code off it).
  write stdout, "Error: "
  writeLine stdout, msg
  when defined(debug):
    echo getStackTrace()
  quit 1

proc error(m: MainModule; msg: string; n: Cursor) {.noreturn.} =
  let info = rawLineInfo(n)
  if info.isValid:
    write stdout, realFile(m.pool.filenames[info.file])
    write stdout, "(" & $info.line & ", " & $(info.col+1) & ") "
  write stdout, "[Error] "
  write stdout, msg
  writeLine stdout, toString(n, false)
  when defined(debug):
    echo getStackTrace()
  quit 1

# `strutils.parseInt` and `os.absolutePath` are `.raises` (ValueError) under
# Nimony. Their inputs here come from the front end (digit strings) and from the
# file table, so a failure is an internal error -- catch it locally instead of
# spreading `raises` through the whole generator (see doc/porting.md).

proc parseIntOrQuit(s: string): int =
  result = 0
  try:
    result = parseInt(s)
  except:
    quit "lengc: expected an integer literal but got: '" & s & "'"

proc absoluteDirOrQuit(dir: string): string =
  ## Absolute spelling of `dir`, the current directory for an empty one. Both
  ## `getCurrentDir` and `absolutePath` (whose `root` default calls it) raise.
  result = ""
  try:
    result = if dir == "": getCurrentDir() else: absolutePath(dir)
  except:
    quit "lengc: cannot resolve the absolute path of: '" & dir & "'"

# ---- Block / emission helpers ----

proc dbgLocation(c: var LLVMCode; info: NifLineInfo): string

func pushExpansionFrames(c: var LLVMCode; info: NifLineInfo): int =
  ## Enter the template expansions named by `info`'s filename, if it is a
  ## forged one, and return how many levels were pushed so the caller can pop
  ## exactly that many. Zero for ordinary code, which is the common case.
  ##
  ## The frame is a property of a *region* of the tree, not of one token: the
  ## front end marks only the head of an expansion (see
  ## `templates.forgeExpansionInfo`), and everything the walk reaches while
  ## that head is open belongs to the same expansion. Instructions lowered
  ## from inside it therefore get the frame even though their own tokens carry
  ## plain line info.
  result = 0
  if not info.isValid or not info.file.isValid: return
  let fname = c.m.pool.filenames[info.file]
  if not isCrucialFile(fname): return
  for origin in crucialOrigins(fname):
    c.currentProc.frameStack.add origin
    inc result

func popExpansionFrames(c: var LLVMCode; n: int) {.inline.} =
  for i in 0 ..< n: discard c.currentProc.frameStack.pop()

template withExpansionFrames(c: var LLVMCode; info: NifLineInfo; body: untyped) =
  ## Run `body` with `info`'s expansion frames active. The pop is unconditional
  ## rather than in a `finally`: the generator quits the process on error, so
  ## there is no unwinding path to protect against.
  let pushed = pushExpansionFrames(c, info)
  body
  popExpansionFrames(c, pushed)

func funcByIndex(c: var LLVMCode; idx: int): var LLFunc {.inline.} =
  if idx == InitFuncIdx:
    result = c.module.initFunc
  else:
    result = c.module.funcs[idx]

template currentFunc(c: var LLVMCode): var LLFunc =
  funcByIndex(c, c.currentProc.funcIdx)

template currentBlock(c: var LLVMCode): var LLBlock =
  currentFunc(c).blocks[c.currentBlockIdx]

func nextTemp*(c: var LLVMCode): string {.inline.} =
  result = "t" & $c.nextTempCounter
  inc c.nextTempCounter

func nextLabel*(c: var LLVMCode): string {.inline.} =
  result = "L" & $c.nextLabelCounter
  inc c.nextLabelCounter

func newBlock*(c: var LLVMCode; label: string): int {.inline.} =
  ## Append a new block to the current function, return its index.
  currentFunc(c).blocks.add LLBlock(label: label)
  result = currentFunc(c).blocks.high

func switchToBlock*(c: var LLVMCode; idx: int) {.inline.} =
  c.currentBlockIdx = idx

func startBlock*(c: var LLVMCode; label: string): int {.inline.} =
  ## Create a new block, switch to it, reset terminator state. Returns index.
  result = c.newBlock(label)
  c.currentBlockIdx = result
  c.currentProc.needsTerminator = false

proc setLoc*(c: var LLVMCode; info: NifLineInfo) =
  c.currentProc.dbgLoc = dbgLocation(c, info)

const
  Terminators = {llBr, llCondBr, llSwitch, llRet, llUnreachable}

func emit*(c: var LLVMCode; instr: sink LLInstr) =
  instr.dbgLoc = c.currentProc.dbgLoc
  currentBlock(c).instrs.add instr
  if instr.kind in Terminators:
    c.currentProc.needsTerminator = true

func emitRaw*(c: var LLVMCode; text: string) =
  var instr = LLInstr(kind: llRaw, rawText: text)
  instr.dbgLoc = c.currentProc.dbgLoc
  currentBlock(c).instrs.add instr

func emitAlloca*(c: var LLVMCode; name: string; typ: LLType; align: int64 = 0) =
  var instr = LLInstr(kind: llAlloca, result: llReg(name, c.prim.ptrT),
                      allocaType: typ, allocaAlign: int align)
  currentFunc(c).entryAllocas.add instr

proc emitGEP*(c: var LLVMCode; baseType: LLType; base: LLValue;
              indices: openArray[LLValue]; inbounds = true): LLValue =
  let t = c.nextTemp()
  result = llReg(t, c.prim.ptrT)
  var idxs: seq[LLValue] = @[]
  for x in indices: idxs.add x
  c.emit LLInstr(kind: llGep, result: result, gepBaseType: baseType,
                 gepBase: base, gepIndices: idxs, gepInbounds: inbounds)

func emitLoad*(c: var LLVMCode; ptrVal: LLValue; typ: LLType): LLValue =
  let t = c.nextTemp()
  result = llReg(t, typ)
  c.emit LLInstr(kind: llLoad, result: result, loadPtr: ptrVal)

func emitStore*(c: var LLVMCode; value, ptrVal: LLValue) =
  c.emit LLInstr(kind: llStore, storeValue: value, storePtr: ptrVal)

func llIntTextC*(text: string; typ: LLType): LLValue {.inline.} =
  LLValue(kind: llvInt, intText: text, typ: typ)

# ---- Type / value helpers ----

proc typeEq*(a, b: LLType): bool {.inline.} =
  ## Structural type equality. Fast path on pointer identity for interned types.
  if system.`==`(a, b): return true
  if a == nil or b == nil: return false
  serialize(a) == serialize(b)

func withType*(v: LLValue; typ: LLType): LLValue {.inline.} =
  result = v
  result.typ = typ

func disp*(v: LLValue): string {.inline.} =
  ## Display text of a value (for building callee names / signatures).
  result = ""
  serializeUnqualified(v, result)

proc mangleSym(c: var LLVMCode; s: SymId): string =
  ## extern name if declared, else mangleToC. Shared-SymId locals (inlined copies
  ## of one source var) are dedup'd at the alloca site, not here.
  let x = c.m.getDeclOrNil(s)
  if x != nil and x.extern != StrId(0):
    result = c.m.pool.strings[x.extern]
  else:
    result = mangleToC(c.m.pool.symString(s))

func nifSymBaseName*(c: var LLVMCode; symId: SymId): string =
  ## Extract the original Nim identifier from a NIF symbol like
  ## ``myVar.0.module`` → ``myVar``.
  result = c.m.pool.symBasename(symId)
  if result.len == 0:
    result = c.m.pool.symString(symId)

# ---- Pragma / type helpers ----

proc extractWasPragma(n: Cursor): string =
  result = ""
  if n.substructureKind == PragmasU:
    var p = n
    p.loopInto:
      if p.pragmaKind == WasP:
        p.into:
          if p.kind in {StrLit, Ident}:
            result = strVal(p)
          while p.hasMore: skip p
        return
      skip p

func extractAlignValue(pragmas: Cursor): int64 =
  result = 0
  if pragmas.substructureKind == PragmasU:
    var p = pragmas
    p.loopInto:
      if p.pragmaKind == AlignP:
        p.into:
          result = intVal(p)
          while p.hasMore: skip p
        return
      skip p

func extractBitfieldBits(pragmas: Cursor): int64 =
  result = 0
  if pragmas.substructureKind == PragmasU:
    var p = pragmas
    p.loopInto:
      if p.pragmaKind == BitsP:
        p.into:
          result = intVal(p)
          while p.hasMore: skip p
        return
      skip p

func baseTypeOfObject*(m: var MainModule; objBody: Cursor): Cursor =
  ## For an object type with inheritance, return the cursor to the base type symbol.
  result = default(Cursor)
  if objBody.typeKind == ObjectT:
    var body = objBody
    inc body
    if body.kind == Symbol:
      result = body

# ---- Forward declarations (visible to included files) ----

proc genStmtLLVM(c: var LLVMCode; n: var Cursor)
proc genStmtBodyLLVM(c: var LLVMCode; n: var Cursor)
proc genExprLLVM(c: var LLVMCode; n: var Cursor; result: var LLValue)
proc genExprBodyLLVM(c: var LLVMCode; n: var Cursor; result: var LLValue)
proc genLvalueLLVM(c: var LLVMCode; n: var Cursor; result: var LLValue)
proc genCondLLVM(c: var LLVMCode; n: var Cursor; result: var LLValue)
proc genOnErrorLLVM(c: var LLVMCode; n: var Cursor)
proc genTypeLLVM(c: var LLVMCode; n: var Cursor): LLType
proc genTypeLLVMReadOnly(c: var LLVMCode; n: Cursor): LLType
proc genDITypeReadOnly(c: var LLVMCode; n: Cursor): int
proc genGlobalConstr(c: var LLVMCode; n: var Cursor;
    declaredType: Cursor): LLValue
proc coerceValueLLVM(c: var LLVMCode; val: LLValue; srcTypeCursor, destTypeCursor: Cursor;
                     result: var LLValue)
proc genCallWithType(c: var LLVMCode; n: var Cursor; retType: LLType;
    result: var LLValue)
proc genCallExprLLVM(c: var LLVMCode; n: var Cursor; result: var LLValue)

func llFloatHexText(f: float): string =
  # LLVM float literal as hex: `0x` + IEEE-754 bits — exact, avoids the decimal-point rule.
  # Spelled out rather than via `strutils.toHex`, which Nimony does not have.
  const HexChars = "0123456789ABCDEF"
  let bits = cast[uint64](f)
  result = "0x"
  for i in countdown(15, 0):
    result.add HexChars[int((bits shr (i*4)) and 0xF'u64)]

# ---- Type generation ----

include llvmgentypes

# ---- Func type helper (used by genexprs call-site) ----

proc genFuncTypeLLVM*(c: var LLVMCode; procDecl: Cursor): LLType =
  ## Build an llFunc type signature from a ProcS decl (type only).
  var n = procDecl
  let prc = takeProcDecl(n)
  var retType: LLType
  if prc.returnType.kind == DotToken:
    retType = c.prim.voidT
  else:
    var rt = prc.returnType
    retType = genTypeLLVM(c, rt)
  var paramTypes: seq[LLType] = @[]
  var isVarargs = false
  if prc.params.kind != DotToken:
    var p = prc.params
    p.loopInto:
      var d = takeParamDecl(p)
      if d.typ.typeKind == VarargsT:
        isVarargs = true
      else:
        var t = d.typ
        paramTypes.add genTypeLLVM(c, t)
  result = newLLFuncType(retType, paramTypes, isVarargs)

# ---- DWARF debug info (metadata infra + type generation) ----

include llvmdebug

# ---- Expression generation ----

include llvmgenexprs

# ---- Variable declarations (needed by stmts) ----

proc genVarPragmasLLVM(c: var LLVMCode; n: var Cursor): set[LengPragma] =
  result = {}
  if n.kind == DotToken:
    inc n
  elif n.substructureKind == PragmasU:
    n.loopInto:
      let pk = n.pragmaKind
      case pk
      of AlignP, AttrP, WasP:
        skip n
      of HeaderP:
        n.into:
          if n.kind == StrLit:
            inc n
          else:
            error c.m, "expected string literal in header pragma but got: ", n
          while n.hasMore: skip n
      of StaticP, ImportcP, ImportcppP, ExportcP, NodeclP:
        result.incl pk
        skip n
      else:
        error c.m, "invalid pragma: ", n
  else:
    error c.m, "expected pragmas but got: ", n

type
  VarKindLLVM = enum
    IsLocal, IsGlobal, IsThreadlocal, IsConst

proc genGlobalVarDeclLLVM(c: var LLVMCode; n: var Cursor; vk: VarKindLLVM;
    toExtern = false) =
  let varInfo = n.info
  var d = takeVarDecl(n)
  if d.name.kind == SymbolDef:
    let lit = d.name.symId
    c.m.registerLocal(lit, d.typ)
    var diType = 0
    if not toExtern:
      diType = genDITypeReadOnly(c, d.typ)

    var externName = StrId(0)
    var isImport = false
    var isNodecl = false
    let alignVal = extractAlignValue(d.pragmas)
    if d.pragmas.substructureKind == PragmasU:
      var p = d.pragmas
      p.loopInto:
        case p.pragmaKind
        of ImportcP, ImportcppP:
          externName = nifmodules.externName(lit, p)
          isImport = true
        of ExportcP:
          externName = nifmodules.externName(lit, p)
        of NodeclP:
          isNodecl = true
        of HeaderP:
          discard
        else: discard
        skip p

    discard genVarPragmasLLVM(c, d.pragmas)
    if isNodecl and isImport and externName != StrId(0):
      let extName = c.m.pool.strings[externName]
      var t = d.typ
      let typ = genTypeLLVM(c, t)
      const AtomicOrderNames = ["__ATOMIC_RELAXED", "__ATOMIC_CONSUME",
        "__ATOMIC_ACQUIRE", "__ATOMIC_RELEASE", "__ATOMIC_ACQ_REL",
        "__ATOMIC_SEQ_CST"]
      var idx = -1
      for i, nm in AtomicOrderNames:
        if nm == extName:
          idx = i
          break
      if idx >= 0:
        # In C these are predefined macros, so there is no symbol at all.
        # But if we made it public, we would get duplicate symbols, so it's private.
        c.module.globals.add LLGlobal(name: extName, typ: typ,
            initVal: llIntText($idx, typ), isConstant: true, isPrivate: true)
      skip d.value
      return

    let name = if externName != StrId(0): c.m.pool.strings[externName]
               else: mangleToC(c.m.pool.symString(lit))

    var t = d.typ
    let typ = genTypeLLVM(c, t)

    let dbgvSuffix = if not toExtern and not isImport:
                       emitGlobalDbgVar(c, name, varInfo, lit, diType) else: ""
    if toExtern or isImport:
      var g = LLGlobal(name: name, typ: typ, isExternal: true,
          isThreadLocal: (vk == IsThreadlocal), align: int alignVal,
          dbgLoc: dbgvSuffix)
      g.initVal = llZeroInit(typ)
      c.module.globals.add g
    else:
      # Module-private constants (plain `const`, string literals) hide their
      # global; exportc/importc/template keep external linkage.
      let isPriv = vk == IsConst and externName == StrId(0) and not c.inToplevel
      if d.value.kind != DotToken:
        var v = d.value
        let initVal = genGlobalConstr(c, v, d.typ)
        c.module.globals.add LLGlobal(name: name, typ: initVal.typ,
            initVal: initVal, isThreadLocal: (vk == IsThreadlocal),
            isConstant: (vk == IsConst), isPrivate: isPriv,
            align: int alignVal, dbgLoc: dbgvSuffix)
      else:
        skip d.value
        let zeroVal = llDefaultZero(typ)
        c.module.globals.add LLGlobal(name: name, typ: typ, initVal: zeroVal,
            isThreadLocal: (vk == IsThreadlocal),
            isConstant: (vk == IsConst), isPrivate: isPriv,
            align: int alignVal, dbgLoc: dbgvSuffix)
    if vk == IsConst:
      c.emittedConsts.incl lit
  else:
    error c.m, "expected SymbolDef but got: ", d.name

proc genLocalVarDeclLLVM(c: var LLVMCode; n: var Cursor) =
  let varInfo = n.info
  var d = takeVarDecl(n)
  if d.name.kind == SymbolDef:
    let lit = d.name.symId
    c.m.registerLocal(lit, d.typ)

    let wasName = extractWasPragma(d.pragmas)
    let alignVal = extractAlignValue(d.pragmas)
    let flags = genVarPragmasLLVM(c, d.pragmas)
    if NodeclP in flags:
      skip d.value
      return

    let name = mangleSym(c, lit)
    var t = d.typ
    let diType = genDITypeReadOnly(c, t)
    let typ = genTypeLLVM(c, t)
    let localName = "%" & name
    c.emitAlloca(name, typ, alignVal)
    emitDbgDeclare(c, localName, lit, wasName, varInfo, diType, llvmTyp = typ)

    if d.value.kind != DotToken:
      if d.value.stmtKind == OnerrS:
        var onErr = d.value
        inc onErr
        var onErrAction = onErr
        var val = LLValue(); genCallExprLLVM(c, d.value, val)
        c.setLoc(varInfo)
        c.emit LLInstr(kind: llStore, storeValue: val,
                       storePtr: llReg(name, c.prim.ptrT))
        if onErrAction.kind != DotToken:
          genOnErrorLLVM(c, onErrAction)
      else:
        let srcType = getType(c.m, d.value)
        var val = LLValue(); genExprLLVM(c, d.value, val)
        coerceInPlace(c, val, srcType, d.typ)
        c.setLoc(varInfo)
        c.emit LLInstr(kind: llStore, storeValue: val,
                       storePtr: llReg(name, c.prim.ptrT))
    else:
      inc d.value
      let zeroVal = llDefaultZero(typ)
      c.setLoc(varInfo)
      c.emit LLInstr(kind: llStore, storeValue: zeroVal,
                     storePtr: llReg(name, c.prim.ptrT))
  else:
    error c.m, "expected SymbolDef but got: ", d.name

# ---- Statement generation ----

include llvmgenstmts

# ---- Proc and toplevel generation ----

type
  PragmaInfo = object
    flags: set[LengPragma]
    extern: StrId
    callConv: CallConv
    wasName: string

proc parseProcPragmasLLVM(c: var LLVMCode; n: var Cursor): PragmaInfo =
  result = PragmaInfo()
  if n.kind == DotToken:
    inc n
  elif n.substructureKind == PragmasU:
    n.loopInto:
      let pk = n.pragmaKind
      case pk
      of NoPragma, AlignP, BitsP, VectorP, StaticP, PackedP:
        if n.callConvKind != NoCallConv:
          result.callConv = n.callConvKind
          skip n
        else:
          error c.m, "invalid proc pragma: ", n
      of NodeclP:
        result.flags.incl NodeclP
        skip n
      of DynlibP:
        # Static-import library annotation for the native backend (arkham);
        # meaningless for LLVM output — the linker resolves the symbol.
        skip n
      of ConstrefP:
        # A parameter pragma; never legal on a proc.
        error c.m, "invalid proc pragma: ", n
      of ImportjsP:
        # As in codegen.parseProcPragmas: the splice template is jorogumo's
        # question, and there is nothing to lower it to here.
        errorAt c.m, "importjs is a JS-backend pragma and has no LLVM lowering", n
      of ImportcppP, ImportcP, ExportcP:
        n.into:
          if n.kind == StrLit:
            result.extern = n.litId
            inc n
          result.flags.incl pk
          while n.hasMore: skip n
      of HeaderP:
        n.into:
          if n.kind != StrLit:
            error c.m, "expected string literal in header pragma but got: ", n
          else:
            inc n
          while n.hasMore: skip n
      of SelectanyP:
        result.flags.incl pk
        skip n
      of InstructionP, IntrinsicP:
        # An intrinsic declares a machine instruction, not a callable: there is
        # nothing to emit for the declaration itself.
        result.flags.incl pk
        skip n
      of InterruptP:
        # No interrupt table here either; see the C backend's `parseProcPragmas`.
        result.flags.incl pk
        skip n
      of AssemblerP, NakedP, RegisterP, StackP:
        # `{.assembler.}` bodies are arkham's; the location pins are assertions
        # inside one. See the C backend's `parseProcPragmas` for the reasoning.
        result.flags.incl pk
        skip n
      of WasP:
        n.into:
          result.wasName = toString(n, false)
          while n.hasMore: skip n
      of ErrsP, RaisesP, SmryP:
        skip n
      of InlineP:
        result.flags.incl pk
        skip n
      of AlwaysInlineP, NoinlineP:
        result.flags.incl pk
        skip n
      of AttrP:
        skip n
  else:
    error c.m, "expected proc pragmas but got: ", n

proc genSymDefLLVM(c: var LLVMCode; n: Cursor; prag: PragmaInfo): string =
  if n.kind == SymbolDef:
    let lit = n.symId
    if {ImportcP, ImportcppP, ExportcP} * prag.flags != {}:
      if prag.extern != StrId(0):
        result = c.m.pool.strings[prag.extern]
      else:
        result = c.m.pool.symBasename(lit)
    else:
      result = mangleToC(c.m.pool.symString(lit))
  else:
    result = ""
    error c.m, "expected SymbolDef but got: ", n

proc genParamPragmasLLVM(c: var LLVMCode; n: var Cursor) =
  if n.kind == DotToken:
    inc n
  elif n.substructureKind == PragmasU:
    n.loopInto:
      case n.pragmaKind
      of AttrP, WasP:
        skip n
      of ConstrefP:
        # Provenance only (see `doc/tags.md`): the pointer stands for a
        # by-value source parameter. Nothing to emit — it exists for
        # `funcsummary`/the optimizer.
        skip n
      else:
        error c.m, "invalid pragma: ", n
  else:
    error c.m, "expected pragmas but got: ", n

proc genProcDeclLLVM(c: var LLVMCode; n: var Cursor; isExtern: bool) =
  c.m.openScope()
  c.inToplevel = false
  let oldProc = c.currentProc
  let oldBlock = c.currentBlockIdx
  c.currentProc = LLVMCurrentProc(funcIdx: 0, needsTerminator: false)
  c.nextTempCounter = 0
  c.nextLabelCounter = 0

  let procInfo = n.info
  var prc = takeProcDecl(n)
  let prag = parseProcPragmasLLVM(c, prc.pragmas)
  if prag.flags * {InstructionP, IntrinsicP} != {}:
    # An intrinsic declares an instruction, not a callable: there is nothing to
    # emit for the declaration itself, and its body slot is empty. Falling
    # through would build an `LLFunc` with an entry block and no terminator —
    # invalid IR. The C backend has the same guard in `genProcDecl`.
    c.m.closeScope()
    c.inToplevel = true
    c.currentProc = oldProc
    c.currentBlockIdx = oldBlock
    return
  if prag.flags * {AssemblerP, NakedP} != {}:
    # Same reasoning as the C backend (see its `genProcDecl`): an `{.assembler.}`
    # body names machine registers and promises a one-to-one instruction mapping,
    # which no IR-level backend can honour. Refuse it by name instead of emitting
    # a body that silently means something else.
    errorAt c.m, "the LLVM backend cannot compile an `{.assembler.}` proc; it must " &
      "be assembled by arkham and linked as an object (see doc/asm-c-interop.md)",
      prc.name
  if InterruptP in prag.flags:
    errorAt c.m, "the LLVM backend has no interrupt table to install an " &
      "`{.interrupt.}` handler in; use `{.exportc: \"...\".}` to bind one by name " &
      "against a startup file, or compile it with arkham",
      prc.name
  if {ImportcP, ImportcppP} * prag.flags != {} and InlineP notin prag.flags and
      prc.body.kind != DotToken:
    # The back end emits only a declaration for an imported proc; a body here
    # is a hexer bug, not something to drop silently.
    errorAt c.m, "BUG: imported proc reached Leng with a body", prc.name

  let name = genSymDefLLVM(c, prc.name, prag)

  var retType: LLType
  if prc.returnType.kind == DotToken:
    retType = c.prim.voidT
  else:
    var rt = prc.returnType
    retType = genTypeLLVM(c, rt)

  var isVarargs = false
  var paramTypes: seq[LLType] = @[]
  var paramNames: seq[string] = @[]
  var paramWasNames: seq[string] = @[]
  var paramSyms: seq[SymId] = @[]
  var paramDITypes: seq[int] = @[]
  if prc.params.kind != DotToken:
    var p = prc.params
    p.loopInto:
      assert p.substructureKind == ParamU
      var d = takeParamDecl(p)
      if d.name.kind == SymbolDef:
        let s = d.name.symId
        c.m.registerLocal(s, d.typ)
        var t = d.typ
        let paramType = genTypeLLVM(c, t)
        if d.typ.typeKind != VarargsT:
          paramTypes.add paramType
          let paramName = mangleToC(c.m.pool.symString(s))
          paramNames.add paramName
          paramWasNames.add extractWasPragma(d.pragmas)
          paramSyms.add s
          var pdi = genDITypeReadOnly(c, d.typ)
          if pdi == 0:
            let bits = bitsFromLLVMType(paramType, c.bits)
            pdi = genDIBasicType(c, "int " & $bits, bits, DW_ATE_signed)
          paramDITypes.add pdi
          genParamPragmasLLVM(c, d.pragmas)
        else:
          isVarargs = true
      else:
        error c.m, "expected SymbolDef but got: ", d.name

  if {NodeclP, HeaderP} * prag.flags != {}:
    discard
  elif isExtern or {ImportcP, ImportcppP} * prag.flags != {}:
    let externName = name
    if externName notin c.declaredExterns:
      c.declaredExterns.incl externName
      c.module.externs.add LLExternDecl(name: externName, retType: retType,
          params: paramTypes, isVarargs: isVarargs)
  else:
    # Function definition: build an LLFunc
    let displayName = if prag.wasName.len > 0: prag.wasName else: name
    let spId = createSubprogram(c, displayName, procInfo)
    c.currentProc.subprogramId = spId

    var f = LLFunc(name: name, retType: retType, isVarargs: isVarargs,
        alwaysInline: (InlineP in prag.flags),
        noInline: (NoinlineP in prag.flags))
    var params: seq[(string, LLType)] = @[]
    for i, pn in paramNames:
      params.add (pn, paramTypes[i])
    f.params = move params
    f.metadata.subprogramId = spId
    f.blocks.add LLBlock(label: "entry") # entry block
    c.module.funcs.add f
    c.currentProc.funcIdx = c.module.funcs.high
    c.currentProc.retType = retType
    c.currentProc.retTypeCursor = prc.returnType
    c.currentBlockIdx = 0

    # Alloca + store for each parameter
    for i, pn in paramNames:
      c.emitAlloca(pn, paramTypes[i])
      let paramVal = llReg(pn & ".param", paramTypes[i])
      c.emit LLInstr(kind: llStore, storeValue: paramVal,
                     storePtr: llReg(pn, c.prim.ptrT))
      let pdi = if i < paramDITypes.len: paramDITypes[i] else: 0
      let psym = if i < paramSyms.len: paramSyms[i] else: SymId(0)
      emitDbgDeclare(c, "%" & pn, psym, paramWasNames[i], procInfo, pdi,
          argNo = i+1, llvmTyp = paramTypes[i])

    # Generate body
    genStmtLLVM c, prc.body

    let retainedNodes = c.currentProc.retainedNodes
    finalizeSubprogram(c, spId, paramDITypes, retainedNodes)

    if not c.currentProc.needsTerminator:
      if prc.returnType.kind == DotToken:
        c.setLoc(procInfo)
        c.emit LLInstr(kind: llRet, retVal: llNoneVal())
      else:
        let zeroVal = llDefaultZero(retType)
        c.setLoc(procInfo)
        c.emit LLInstr(kind: llRet, retVal: zeroVal)

  c.m.closeScope()
  c.inToplevel = true
  c.currentProc = oldProc
  c.currentBlockIdx = oldBlock

proc genImportedSymsLLVM(c: var LLVMCode) =
  while true:
    let fsyms = move c.m.requestedForeignSyms
    if fsyms.len == 0: break
    for fsym in fsyms:
      var n = fsym
      case fsym.stmtKind
      of ProcS:
        genProcDeclLLVM c, n, true
      of VarS:
        discard
      of GvarS:
        genGlobalVarDeclLLVM c, n, IsGlobal, true
      of TvarS:
        genGlobalVarDeclLLVM c, n, IsThreadlocal, true
      of ConstS:
        genGlobalVarDeclLLVM c, n, IsConst, true
      else:
        discard

proc genToplevelLLVM(c: var LLVMCode; n: var Cursor) =
  case n.stmtKind
  of ProcS: genProcDeclLLVM c, n, false
  of GvarS:
    genGlobalVarDeclLLVM c, n, IsGlobal
  of TvarS:
    genGlobalVarDeclLLVM c, n, IsThreadlocal
  of ConstS:
    genGlobalVarDeclLLVM c, n, IsConst
  of VarS:
    genGlobalVarDeclLLVM c, n, IsGlobal
  of TypeS:
    discard "handled in a different pass"
    skip n
  of EmitS:
    skip n
  of DiscardS, AsgnS, KeepovfS, ScopeS, IfS,
      WhileS, CaseS, LabS, JmpS, TryS, RaiseS, CallS, OnerrS:
    # Route into the init function.
    let savedFunc = c.currentProc.funcIdx
    let savedBlock = c.currentBlockIdx
    let savedLoc = c.currentProc.dbgLoc
    if not c.module.hasInitBody:
      c.module.initFunc.blocks.add LLBlock(label: "entry")
      c.module.hasInitBody = true
    c.currentProc.funcIdx = InitFuncIdx
    c.currentProc.needsTerminator = false
    c.currentBlockIdx = c.module.initFunc.blocks.high
    genStmtLLVM c, n
    c.currentProc.funcIdx = savedFunc
    c.currentBlockIdx = savedBlock
    c.currentProc.dbgLoc = savedLoc
  of StmtsS:
    n.loopInto: genToplevelLLVM c, n
  else:
    error c.m, "expected top level construct but got: ", n

proc traverseCodeLLVM(c: var LLVMCode; n: var Cursor) =
  if n.stmtKind == StmtsS:
    n.loopInto: genToplevelLLVM(c, n)
    genImportedSymsLLVM c
  else:
    error c.m, "expected `stmts` but got: ", n

# Named types are registered lazily by genTypeLLVM via ensureTypeDef
# (see llvmgentypes.nim) — no separate type-emission pass.

proc generateLLVMCode*(s: var State; inp, outp: string; flags: set[LLVMGenFlag]) =
  var m = load(inp)
  m.config = s.config
  m.facts = s.facts
  var c = initLLVMCode(m, flags, s.bits)
  c.m.openScope()

  initDebugInfo(c, inp)

  var n = beginRead(c.m.src)
  traverseCodeLLVM c, n

  # Add runtime globals as structured LLGlobal
  let isMain = gfMainModule in c.flags
  c.module.globals.add LLGlobal(name: "LENGC_ERR_", typ: c.prim.i8,
      isThreadLocal: true, isExternal: not isMain, initVal: llIntText("0", c.prim.i8))
  c.module.globals.add LLGlobal(name: "LENGC_OVF_", typ: c.prim.i8,
      isThreadLocal: true, isExternal: not isMain, initVal: llIntText("0", c.prim.i8))

  # Patch debug metadata onto the module before serialization
  if c.debug.metadata.len > 0:
    if c.debug.globalExprs.len > 0:
      var gList = ""
      for i, gid in c.debug.globalExprs:
        if i > 0: gList.add ", "
        gList.add "!" & $gid
      let globalsId = c.addMetadata("!{" & gList & "}")
      let oldCu = c.debug.metadata[c.debug.cuId]
      c.debug.metadata[c.debug.cuId] =
        oldCu[0..^2] & ", globals: !" & $globalsId & ", splitDebugInlining: false)"

    let dwarfId = c.addMetadata("!{i32 7, !\"Dwarf Version\", i32 4}")
    let diVersionId = c.addMetadata("!{i32 2, !\"Debug Info Version\", i32 3}")
    c.module.cuId = c.debug.cuId
    c.module.dwarfVerId = dwarfId
    c.module.diVerId = diVersionId
    c.module.metadata = move c.debug.metadata
    c.module.globalExprIds = move c.debug.globalExprs

  if c.module.hasInitBody:
    c.module.initFunc.name = "lengc_init"
    c.module.initFunc.retType = c.prim.voidT

  let llText = serializeModule(c.module)

  # Written only when it changed, as the C backend's `.c` (doc/internals/ic.md).
  if vfsExists(outp) and vfsRead(outp) == llText:
    discard "unchanged, keep mtime for incremental builds"
  else:
    vfsWrite outp, llText

  c.m.closeScope()
