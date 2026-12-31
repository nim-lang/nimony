# The signed `x mod 2^k` truncates towards zero. It takes one register besides that of
# `x`: in `cell` no second one is free.
import std/syncio

type
  Cell = object
    p0: int
    v: array[8, array[1, int16]]

var gl = [3, 1, 4, 1, 5, 9, 2, 6]

proc cell(dst: ptr UncheckedArray[Cell]; n, i, k, x: int; q0: ptr UncheckedArray[int]; s0, s1, s2, s3, s4, s5, s6: int) {.noinline.} =
  {.cast(assumeSync).}:
    dst[k].v[s0 and 7] = [int16((gl[(i + k) and 7] * gl[x mod 8]) and 32767)]

proc small(x: int): int {.noinline.} = x mod 8 + 100 * (x mod 2) + 10000 * (x mod 1024)
proc large(x: int): int {.noinline.} = x mod 1073741824 + x mod 4611686018427387904
proc mod32(x: int32): int32 {.noinline.} = x mod 16'i32
proc mod16(x: int16): int16 {.noinline.} = x mod 256'i16
proc mod8(x: int8): int8 {.noinline.} = x mod 4'i8

var cells = default(array[8, Cell])
cell(cast[ptr UncheckedArray[Cell]](addr cells[0]), 5, 2, 3, 77, cast[ptr UncheckedArray[int]](addr gl[0]), 2, 3, 4, 5, 6, 7, 8)
echo cells[3].v[2][0]

for x in [low(int), low(int) + 1, low(int) + 7, -1025, -9, -8, -1, 0, 1, 8, 9, 1025, high(int) - 7, high(int)]:
  echo small(x), " ", large(x)
for x in [low(int32), -17'i32, -16'i32, -1'i32, 17'i32, high(int32)]: echo mod32(x)
for x in [low(int16), -257'i16, -256'i16, -1'i16, 257'i16, high(int16)]: echo mod16(x)
for x in [low(int8), -5'i8, -4'i8, -1'i8, 5'i8, high(int8)]: echo mod8(x)
