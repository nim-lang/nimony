# Every label of a `case` on a narrow selector is a constant of the
# selector's type (#52).
import std/syncio
proc i8(x: int8) =
  case x
  of -128: echo "i8 min"
  else: echo "i8 other"
proc u8(x: uint8) =
  case x
  of 255: echo "u8 max"
  else: echo "u8 other"
proc i16(x: int16) =
  case x
  of -300: echo "i16 -300"
  else: echo "i16 other"
proc u32(x: uint32) =
  case x
  of 4294967295'u32: echo "u32 max"
  else: echo "u32 other"
i8(-128); u8(255); i16(-300); u32(4294967295'u32); i8(0)

# Exercise both expanded and range-checked labels above high(int64).
func bucket(x: uint64): int =
  case x
  of 0'u64 .. 0x8000000000000001'u64: 1
  of 0xfffffffffffffffd'u64 .. 0xffffffffffffffff'u64: 2
  else: 0
echo bucket(0x8000000000000001'u64), bucket(0x8000000000000002'u64), bucket(high(uint64))

# Distance is computed unsigned even for signed ranges crossing zero.
func nearZero(x: int64): bool =
  case x
  of -2'i64 .. 1'i64: true
  else: false
echo nearZero(-2), nearZero(0), nearZero(2)
