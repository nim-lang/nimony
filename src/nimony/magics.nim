#       Nimony
# (c) Copyright 2024 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

## Magics, somewhat compatible with Nim 2.0, but it's neither required nor desirable.

import ".." / models / tags
import ".." / lib / [nifpools]
import nimony_model

when defined(nimony):
  {.feature: "untyped".}

template res(t: ExprKind | StmtKind | TypeKind; bits = 0): (string, int) = ($t, bits)

const
  TypedMagic* = -3

func magicToTag*(m: string; bits: int): (string, int) =
  case m
  of "Defined": res DefinedX
  of "Declared": res DeclaredX
  of "AstToStr": res AstToStrX
  of "IsMainModule": res IsmainmoduleX
  of "InstantiationInfo": res InstantiationinfoX
  of "Compiles": res CompilesX
  of "Static": res StaticX
  of "ArrGet": res AtX
  of "ArrAt": res ArratX
  of "ArrAtBack":
    # the literal marks an index that counts from the end; `semTypedAt` drops it
    res ArratX, 1
  of "Pat": res PatX
  of "TupAt": res TupatX
  of "Asgn": res AsgnS
  of "AddI", "AddU", "AddF64": res AddX, TypedMagic
  of "SubI", "SubU", "SubF64": res SubX, TypedMagic
  of "Succ": res SuccX, TypedMagic
  of "Pred": res PredX, TypedMagic
  of "Inc": res IncS, TypedMagic
  of "Dec": res DecS, TypedMagic
  of "MulI", "MulU", "MulF64": res MulX, TypedMagic
  of "DivI", "DivU", "DivF64": res DivX, TypedMagic
  of "ModI", "ModU": res ModX, TypedMagic
  of "ShrI": res ShrX, TypedMagic
  of "AshrI": res AshrX, TypedMagic
  of "ShlI": res ShlX, TypedMagic
  of "BitandI": res BitandX, TypedMagic
  of "BitorI": res BitorX, TypedMagic
  of "BitxorI": res BitxorX, TypedMagic
  of "BitnotI": res BitnotX, TypedMagic
  of "UnaryMinusI", "UnaryMinusF64": res NegX, TypedMagic
  of "Delay": res DelayX
  of "Suspend": res SuspendX
  of "And": res AndX
  of "Or": res OrX
  of "Not": res NotX
  of "Xor": res XorX
  of "SizeOf": res SizeofX
  of "CanFormCycles": res CanFormCyclesX
  of "SupportsCopyMem": res SupportsCopyMemX
  of "Type", "TypeOf": res TypeofX
  of "Addr": res AddrX
  of "Deref": res DerefX
  of "EqI", "EqB", "EqCh", "EqF64", "EqRef", "EqEnum", "EqProc": res EqX, TypedMagic
  of "LeI", "LeU", "LeB", "LeCh", "LeF64", "LePtr", "LeEnum": res LeX, TypedMagic
  of "LtI", "LtU", "LtB", "LtCh", "LtF64", "LtPtr", "LtEnum": res LtX, TypedMagic
  of "Low": res LowX
  of "High": res HighX
  of "EnumToStr": res EnumtostrX
  of "Array": res ArrayT
  of "Range": res RangetypeT
  of "Set": res SetT
  of "Varargs": res VarargsT
  of "Ref": res RefT
  of "Ptr": res PtrT
  of "Var": res MutT
  of "Distinct": res DistinctT
  of "Void": res VoidT
  of "Tuple": res TupleT
  of "Ordinal": res OrdinalT
  of "IterableType": res IteratorT
  of "Int": res IntT, bits
  of "Int8": res IntT, 8
  of "Int16": res IntT, 16
  of "Int32": res IntT, 32
  of "Int64": res IntT, 64
  of "UInt": res UIntT, bits
  of "UInt8": res UIntT, 8
  of "UInt16": res UIntT, 16
  of "UInt32": res UIntT, 32
  of "UInt64": res UIntT, 64
  of "Float": res FloatT, 64
  of "Float32": res FloatT, 32
  of "Float64": res FloatT, 64
  of "Float128": res FloatT, 128
  of "Bool": res BoolT
  of "Char": res CharT, 8
  of "TypeDesc": res TypedescT
  of "VoidType": res VoidT
  of "Unpack": res UnpackX
  of "Expr": res UntypedT
  of "Stmt": res TypedT
  of "Cstring": res CstringT
  of "Pointer": res PointerT
  of "DefaultObj": res DefaultobjX
  of "DefaultTup": res DefaulttupX
  of "DefaultDistinct": res DefaultdistinctX
  of "PlusSet": res PlussetX, TypedMagic
  of "MinusSet": res MinussetX, TypedMagic
  of "MulSet": res MulsetX, TypedMagic
  of "XorSet": res XorsetX, TypedMagic
  of "EqSet": res EqsetX, TypedMagic
  of "LeSet": res LesetX, TypedMagic
  of "LtSet": res LtsetX, TypedMagic
  of "InSet": res InsetX, TypedMagic
  of "Card": res CardX, TypedMagic
  of "Incl": res InclS, TypedMagic
  of "Excl": res ExclS, TypedMagic
  of "EnsureMove": res EmoveX
  of "UncheckedArray": res UarrayT
  of "Sink": res SinkT
  of "Owned": res OwnedT
  of "Lent": res LentT
  of "Destroy": res DestroyX
  of "SinkHook": res SinkhX
  of "Dup": res DupX
  of "Copy": res CopyX
  of "WasMoved": res WasmovedX
  of "Trace": res TraceX
  of "NewRef": res NewrefX, TypedMagic
  of "OverflowFlag": res OvfX
  of "Fields": res FieldsX, TypedMagic
  of "FieldPairs": res FieldpairsX, TypedMagic
  of "Of": res InstanceofX
  of "ProcCall":
    # the literal marks the magic's input `(proccall 1 (call F A*))`: without
    # it, that is shaped like `semProccall`'s own output `(proccall F A*)`
    res ProccallX, 1
  of "InternalTypeName": res InternalTypeNameX
  of "InternalFieldPairs": res InternalFieldPairsX, TypedMagic
  of "OrdinalEnum": res EnumT
  of "HoleyEnum": res HoleyEnumT
  of "SumTypeEnum": res AnumT
  of "NaN": res NanX
  of "Inf": res InfX
  of "NegInf": res NeginfX
  of "Is": res IsX
  of "BindSym": res BindSymX
  of "BindSymName": res BindSymNameX
  else: ("", 0)
