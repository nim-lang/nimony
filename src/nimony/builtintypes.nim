#       Nimony
# (c) Copyright 2024 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

include ".." / lib / nifprelude
import nimony_model

type
  BuiltinTypes* = object
    mem: TokenBuf
    autoType*, stringType*, intType*, uintType*, floatType*, boolType*, charType*: Cursor
    voidType*, nilType*: Cursor
    int8Type*, int16Type*, int32Type*, int64Type*: Cursor
    uint8Type*, uint16Type*, uint32Type*, uint64Type*: Cursor
    float32Type*, float64Type*: Cursor
    emptyTupleType*: Cursor
    untypedType*: Cursor
    cstringType*: Cursor
    vtableType*: Cursor # UncheckedArray[pointer]
    continuationType*: Cursor

const
  sso* = true ## set to true to enable SSO string implementation

const
  SystemModuleSuffix* = "sysvq0asl" # "sys9azlf"
  HeapSafepoint* = "heapSafepoint.0." & SystemModuleSuffix
    ## what a loop calls in every round (`hexer/dce2`)
  StringName* = "string.0." & SystemModuleSuffix

when sso:
  const
    LongStringName* = "LongString.0." & SystemModuleSuffix
    StringBytesField* = "bytes.0"
    StringMoreField* = "more.0"
    LongStringFullLenField* = "fullLen.0"
    LongStringRcField* = "rc.0"
    LongStringCapImplField* = "capImpl.0"
    LongStringDataField* = "data.0"
else:
  const
    StringAField* = "a.0"
    StringIField* = "i.0"

const
  ErrorCodeName* = "ErrorCode.0." & SystemModuleSuffix
  SuccessName* = "Success.0." & SystemModuleSuffix
  FailureName* = "Failure.0." & SystemModuleSuffix
  ExceptionName* = "Exception.0." & SystemModuleSuffix
  ExcThreadVarName* = "exc.0." & SystemModuleSuffix
  ContinuationName* = "Continuation.0." & SystemModuleSuffix
  BareRootObjName* = "RootObj.0." & SystemModuleSuffix
    ## The system's real `RootObj`: the env slot of a lowered closure tuple and
    ## of an iter value, and what `typenav` answers for that slot. "Bare"
    ## disambiguates it from `coro_transform.RootObjName`, which despite its
    ## name is `CoroutineBase`.
  OpenArrayHeadName* = "openArray.0." & SystemModuleSuffix
  SeqHeadName* = "seq.0." & SystemModuleSuffix

proc addSuccessTupleType*(dest: var TokenBuf; retType: Cursor; info: NifLineInfo) =
  ## The type a `.raises` routine's result actually travels in: `ErrorCode`
  ## alone when the routine returns nothing, `(tuple ErrorCode T)` when it
  ## returns a `T`. Prefer `addLengReturnType` unless the caller has already
  ## established that the routine raises.
  if retType.isDotToken or retType.typeKind == VoidT:
    dest.addSymUse pool.symId(ErrorCodeName), info
  else:
    dest.addParLe TupleT, info
    dest.addSymUse pool.symId(ErrorCodeName), info
    dest.addSubtree retType
    dest.addParRi()

proc addRaisedCode*(dest: var TokenBuf; loweredRetType: Cursor; code, resultSym: SymId;
                    info: NifLineInfo) =
  ## The operand of a `(raise ...)` emitted into a routine whose signature has
  ## already been through `addSuccessTupleType`: a bare `ErrorCode` when the
  ## routine returns nothing, else `(code, result[1])` — the code paired with
  ## whatever the result slot holds so far.
  ##
  ## Exception lowering happens once, early. A pass that runs after it and
  ## still needs to signal an error — the duplifier's out-of-memory check is
  ## the only such case — cannot emit a bare `(raise code)` and leave the
  ## typing to somebody downstream, because there is no longer anybody
  ## downstream. It emits the finished payload through here.
  if loweredRetType.typeKind != TupleT:
    dest.addSymUse code, info
  else:
    dest.addParLe TupconstrX, info
    dest.addSubtree loweredRetType
    dest.addSymUse code, info
    if resultSym != SymId(0):
      dest.addParLe TupatX, info
      dest.addSymUse resultSym, info
      dest.addIntLit 1, info
      dest.addParRi()
    dest.addParRi()

proc addExcMoveOut*(dest: var TokenBuf; saved: SymId; info: NifLineInfo) =
  ## `let saved = exc; exc = nil`: moves a `ref` error in flight out of the
  ## threadvar `exc` while cleanup code runs that is free to use `exc` itself.
  ## Pair with `addExcMoveBack`. A move written without `(emove ...)`, the
  ## form `derefs` uses for an `except` binding, so the duplifier and the
  ## bitcopy semantics after it both read it as one.
  dest.copyIntoKind LetS, info:
    dest.addSymDef saved, info
    dest.addEmpty2 info # export marker, pragmas
    dest.copyIntoKind RefT, info:
      dest.addSymUse pool.symId(ExceptionName), info
    dest.addSymUse pool.symId(ExcThreadVarName), info
  dest.copyIntoKind AsgnS, info:
    dest.addSymUse pool.symId(ExcThreadVarName), info
    dest.copyIntoKind NilX, info:
      discard

proc addExcMoveBack*(dest: var TokenBuf; saved: SymId; info: NifLineInfo) =
  ## `exc = saved`, closing an `addExcMoveOut`.
  dest.copyIntoKind AsgnS, info:
    dest.addSymUse pool.symId(ExcThreadVarName), info
    dest.addSymUse saved, info

proc addLengReturnType*(dest: var TokenBuf; retType, pragmas: Cursor;
                        info: NifLineInfo) =
  ## The mapping from a routine's Nimony return type to its Leng one, and the
  ## only place it is decided.
  ##
  ## Hexer keeps asking the Nimony type system what things are, and that answer
  ## stays in Nimony's terms: a `.raises` routine returns `T` and says so with
  ## a pragma. Leng has no exceptions, so at the boundary that becomes a value
  ## and a code travelling together. Whoever crosses the boundary applies this,
  ## and everyone who does agrees by construction — which is the whole
  ## requirement, because the two type systems are allowed to differ and are
  ## not allowed to differ INCONSISTENTLY. A signature rewritten one way and a
  ## proctype rewritten the other is a function pointer that does not match its
  ## function, and nothing but the C compiler is going to notice.
  ##
  ## Nothing bakes the answer into a signature before `lengcgen`: hexer's
  ## passes keep nimsem's signatures, `.raises` included, for the module's own
  ## routines and the imported ones alike. `cps` for a coroutine's result slot,
  ## `xelim` for the temp of a raising call and `lengcgen` for declarations and
  ## proctypes all come back here for the same answer.
  if hasPragma(pragmas, RaisesP):
    addSuccessTupleType(dest, retType, info)
  else:
    dest.addSubtree retType

proc addPragmasWithoutRaises*(dest: var TokenBuf; pragmas: Cursor) =
  ## Copy a pragma list minus `(raises)`. Used on the procs `cps` generates
  ## for a coroutine, which return a `Continuation` and never fail: the error
  ## travels through the result slot instead.
  if pragmas.isDotToken or not pragmas.isTagLit:
    dest.addDotToken()
    return
  var n = pragmas
  dest.addParLe(n.cursorTagId, n.info)
  n = sub(n)
  while n.hasMore:
    if n.pragmaKind == RaisesP: skip n
    else: dest.takeTree n
  dest.addParRi()

proc createBuiltinTypes*(bits: int): BuiltinTypes =
  # Positions are recorded while building rather than hardcoded, so the
  # layout stays correct when `-d:virtualParRi` elides the `)` tokens.
  result = BuiltinTypes(mem: createTokenBuf(30))

  let autoPos = result.mem.len
  result.mem.addParLe "auto"
  result.mem.addParRi()

  let stringPos = result.mem.len
  when true:
    result.mem.addSymUse(pool.symId(StringName), NoLineInfo)
    result.mem.addDotToken()
  else:
    result.mem.addParLe "string"
    result.mem.addParRi()

  let boolPos = result.mem.len
  result.mem.addParLe "bool"
  result.mem.addParRi()

  let configBits = bits
  let intPos = result.mem.len
  result.mem.addParLe "i"
  result.mem.addIntLit(configBits, NoLineInfo)
  result.mem.addParRi()

  let uintPos = result.mem.len
  result.mem.addParLe "u"
  result.mem.addIntLit(configBits, NoLineInfo)
  result.mem.addParRi()

  let floatPos = result.mem.len
  result.mem.addParLe "f"
  result.mem.addIntLit(64, NoLineInfo)
  result.mem.addParRi()

  let charPos = result.mem.len
  result.mem.addParLe "c"
  result.mem.addIntLit(8, NoLineInfo)
  result.mem.addParRi()

  let voidPos = result.mem.len
  result.mem.addDotToken(NoLineInfo)

  let niltPos = result.mem.len
  result.mem.addParLe "nilt"
  result.mem.addParRi()

  template addBitsType(tag: string, bits: int): int =
    let pos = result.mem.len
    result.mem.addParLe(tag)
    result.mem.addIntLit(bits, NoLineInfo)
    result.mem.addParRi()
    pos

  let int8Pos = addBitsType("i", 8)
  let int16Pos = addBitsType("i", 16)
  let int32Pos = addBitsType("i", 32)
  let int64Pos = addBitsType("i", 64)

  let uint8Pos = addBitsType("u", 8)
  let uint16Pos = addBitsType("u", 16)
  let uint32Pos = addBitsType("u", 32)
  let uint64Pos = addBitsType("u", 64)

  let float32Pos = addBitsType("f", 32)
  let float64Pos = addBitsType("f", 64)

  let tuplePos = result.mem.len
  result.mem.addParLe "tuple"
  result.mem.addParRi()

  let untypedPos = result.mem.len
  result.mem.addParLe "untyped"
  result.mem.addParRi()

  let cstringPos = result.mem.len
  result.mem.addParLe "cstring"
  result.mem.addParLe "notnil"
  result.mem.addParRi() # close notnil
  result.mem.addParRi() # close cstring

  # UncheckedArray[pointer] = (uarray (ptr (void)))
  let vtablePos = result.mem.len
  result.mem.addParLe "uarray"
  result.mem.addParLe "ptr"
  result.mem.addParLe "void"
  result.mem.addParRi() # close void
  result.mem.addParRi() # close ptr
  result.mem.addParRi() # close uarray

  let continuationPos = result.mem.len
  result.mem.addSymUse(pool.symId(ContinuationName), NoLineInfo)


  result.autoType = result.mem.cursorAt(autoPos)
  result.stringType = result.mem.cursorAt(stringPos)
  result.boolType = result.mem.cursorAt(boolPos)
  result.intType = result.mem.cursorAt(intPos)
  result.uintType = result.mem.cursorAt(uintPos)
  result.floatType = result.mem.cursorAt(floatPos)
  result.charType = result.mem.cursorAt(charPos)
  result.voidType = result.mem.cursorAt(voidPos)
  result.nilType = result.mem.cursorAt(niltPos)
  result.int8Type = result.mem.cursorAt(int8Pos)
  result.int16Type = result.mem.cursorAt(int16Pos)
  result.int32Type = result.mem.cursorAt(int32Pos)
  result.int64Type = result.mem.cursorAt(int64Pos)
  result.uint8Type = result.mem.cursorAt(uint8Pos)
  result.uint16Type = result.mem.cursorAt(uint16Pos)
  result.uint32Type = result.mem.cursorAt(uint32Pos)
  result.uint64Type = result.mem.cursorAt(uint64Pos)
  result.float32Type = result.mem.cursorAt(float32Pos)
  result.float64Type = result.mem.cursorAt(float64Pos)
  result.emptyTupleType = result.mem.cursorAt(tuplePos)
  result.untypedType = result.mem.cursorAt(untypedPos)
  result.cstringType = result.mem.cursorAt(cstringPos)
  result.vtableType = result.mem.cursorAt(vtablePos)
  result.continuationType = result.mem.cursorAt(continuationPos)

proc isStringType*(a: Cursor): bool {.inline.} =
  result = a.isSymbol and a.symId == pool.symId(StringName)
  #a.typeKind == StringT: StringT now unused!

proc isSomeStringType*(a: Cursor): bool {.inline.} =
  result = a.typeKind == CstringT or isStringType(a)
