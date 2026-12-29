## Test that `cast` does bit-reinterpretation (memcpy), not C-level type conversion.
## See https://github.com/nim-lang/nimony/issues/1589

import std/assertions

# --- Runtime casts ---

# cast[float](42) must NOT produce 42.0 (that would be a C-level conversion).
# It must reinterpret the bits of the int as a float.
var x: int = 42
let y = cast[float](x)
assert y != 42.0

# Round-trip: cast to float and back must preserve the original int value.
let z = cast[int](y)
assert z == 42

# Zero round-trip
var zero: int = 0
let fzero = cast[float](zero)
assert fzero == 0.0
let izero = cast[int](fzero)
assert izero == 0

# --- Compile-time casts ---

const cf = cast[float](42)
assert cf != 42.0

const crt = cast[int](cf)
assert crt == 42

const cf0 = cast[float](0)
assert cf0 == 0.0

const ci0 = cast[int](cf0)
assert ci0 == 0

# Compile-time and runtime must agree
var rx: int = 42
assert cast[float](rx) == cf
assert cast[int](cast[float](rx)) == crt

# cast[ptr int](nil) should work at compile time
const np = cast[nil ptr int](nil)
assert np == nil

# An integer cast to a pointer is a pointer constant, and a cast of it back
# to an integer folds to the address, truncated to a narrower type.
const cp = cast[ptr uint16](32513)
const cpi = cast[int](cp)
const cp8 = cast[int8](cp)
assert cast[int](cp) == 32513
assert cpi == 32513
assert cp8 == 1'i8
const x8 = int(cast[int8](32513))
assert x8 == 1

# A compile-time cast keeps the bit pattern and zeroes the remaining memory
# too (planetis-m/nimony-bugs-llms#226).
const ck = cast[int16](-2'i8)
const cm = cast[int](-1'i32)
const cu = cast[uint16](-2'i8)
const cneg = cast[int8](254'u8) < 0
const cnot = cast[int16](not 1'i8)
assert ck == 254'i16
assert cm == 0xFFFF_FFFF
assert cu == 254'u16
assert cneg
assert cnot == 254'i16

# A `char`, enum or `range` operand has the bits of its base type: a narrower
# target keeps their low bytes (planetis-m/nimony-bugs-llms#972).
type
  E200 = enum ez0, ez200 = 200
  R300 = range[-300..300]
const kch = int(cast[int8]('\xFF'))
const ken = int(cast[int8](ez200))
const krn = int(cast[int8](R300(-300)))
assert kch == -1
assert ken == -56
assert krn == -44

# A `char` target keeps the low byte of any operand.
const chWide = cast[char](300)
const chNeg = cast[char](-1)
const chFloat = cast[char](1.1)
const chPtr = cast[char](cp)
const chFits = cast[char](255)
assert chWide == char(44)
assert chNeg == char(255)
assert chFloat == char(0x9A) # the low byte of 0x3FF199999999999A
assert chPtr == char(1)
assert chFits == char(255)

# A cast to a larger type zeroes the remaining memory: a signed source is not
# sign-extended (planetis-m/nimony-bugs-llms#203).
type Neg = enum
  nm = -2, nz = 0
var i8 = -2'i8
var i32 = -1'i32
var en = nm
func notI8(x: int8): uint16 = cast[uint16](not x)
assert notI8(1) == 254'u16
assert cast[int16](i8) == 254'i16
assert cast[uint64](i32) == 0xFFFF_FFFF'u64
assert cast[int](i32) == 0xFFFF_FFFF
assert cast[uint64](en) == 0xFFFF_FFFE'u64 # an enum with a negative value is 32 bits

# A cast between an integer and a float of a larger size copies only the
# source's bytes and zeroes the rest (planetis-m/nimony-bugs-llms#230).
# `nb` and `na` put non-zero bytes next to the sources.
var nb = -1'i64
var bo = true
var na = -1'i64
assert cast[uint64](cast[float](bo)) == 1'u64
assert cast[uint64](cast[float](i32)) == 0xFFFF_FFFF'u64

# A cast of an enum, `distinct` or `range` value reinterprets the bits of its
# base type, in both directions, for a variable, a field or a const operand.
type
  E3 = enum e0, e1, e2
  H3 = enum h5 = 5, h300 = 300
  DI32 = distinct int32
  R100 = range[0..100]
  DF = distinct float
var e = e2
var di = DI32(-1)
var r: R100 = 7
var seven = 7
var denorm = cast[float](2'i64)
const ke = e2
assert cast[uint64](cast[float](e)) == 2'u64
assert cast[uint64](cast[float](e2)) == 2'u64
assert cast[uint64](cast[float](ke)) == 2'u64
assert cast[uint64](cast[float](h300)) == 300'u64
assert cast[uint64](cast[float](di)) == 0xFFFF_FFFF'u64
assert cast[uint64](cast[float](r)) == 7'u64
assert cast[float](cast[DF](seven)) == cast[float](seven)
assert cast[E3](denorm) == e2
assert cast[R100](denorm) == 2
assert cast[int64](DF(denorm)) == 2

# The same holds for a `sink` parameter.
func sinkToFloat(x: sink int): float = cast[float](x)
func sinkToInt(x: sink float): int = cast[int](x)
assert cast[uint64](sinkToFloat(2)) == 2'u64
assert sinkToInt(denorm) == 2

# A compile-time cast of an integer to a larger float zeroes the remaining
# memory too, and a `distinct` operand has the width of its base type.
const cf32 = cast[float](-1'i32)
const cf16 = cast[float32](-1'i16)
const cdf = cast[float](DI32(-1))
const cdu = cast[uint64](DI32(-1))
assert cast[uint64](cf32) == 0xFFFF_FFFF'u64
assert cast[uint32](cf16) == 0xFFFF'u32
assert cast[uint64](cdf) == 0xFFFF_FFFF'u64
assert cdu == 0xFFFF_FFFF'u64

# A compile-time cast to a `distinct` type gives the value of a cast to its
# base type.
type
  DU8 = distinct uint8
  DE3 = distinct E3
  DDU8 = distinct DU8
const kdi = cast[DI32](5)
const kdf = cast[DF](0x3FF0_0000_0000_0000'i64)
const kdu8 = cast[DU8](257)
const kde = cast[DE3](2)
const kddu8 = cast[DDU8](258)
assert int32(kdi) == 5
assert float(kdf) == 1.0
assert uint8(kdu8) == 1
assert E3(kde) == e2
assert uint8(DU8(kddu8)) == 2

# The width comes from the operand's type, whatever its form; a narrower
# integer target keeps the float's low bytes.
func minusOne(): int32 = -1
const arr32 = [-1'i32]
const ccall = cast[float](minusOne())
const csub = cast[float](arr32[0])
const cnarrow = cast[int32](cast[float](0x1_0000_0007'i64))
assert cast[uint64](ccall) == 0xFFFF_FFFF'u64
assert cast[uint64](csub) == 0xFFFF_FFFF'u64
assert cnarrow == 7'i32

# The same holds for an operand that declares a local.
const big = true
const clet = cast[int8]((if big: (let x = 300'i16; x) else: 4'i16))
const cvar = cast[int8](block:
  var s = 0'i16
  for i in 0'i16..<3'i16: s = s + 100'i16
  s)
assert clet == 44'i8
assert cvar == 44'i8

# A cast between a float and a pointer copies the bits too: C refuses a cast
# between them in either direction.
func floatToPtr(x: float): ptr int = cast[ptr int](x)
func ptrToFloat(p: ptr int): float = cast[float](p)
assert cast[int](floatToPtr(denorm)) == 2
assert cast[int](ptrToFloat(cast[ptr int](2))) == 2

# So does a cast between a float and any other type, such as a set or a proc.
type
  Bits = set[range[0'u8..63'u8]]
  IntProc = proc (x: int): int {.nimcall.}
func twice(x: int): int = 2*x
func floatToBits(x: float): Bits = cast[Bits](x)
func procToFloat(p: IntProc): float = cast[float](p)
func floatToProc(x: float): IntProc = cast[IntProc](x)
assert cast[int](floatToBits(denorm)) == 2
assert floatToProc(procToFloat(twice))(21) == 42

# The remaining memory is zero, not that of the target type's default value.
type NegWide {.size: 8.} = enum
  nwMinus = -1, nwZero, nwFive = 5
func floatToEnum(x: float32): NegWide = cast[NegWide](x)
assert floatToEnum(cast[float32](5'u32)) == nwFive
