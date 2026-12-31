# `dst[k and 7].v[..] = [m[..] * m[x div n]]` in a proc without a free register: the
# address of the element is held while its value is computed.
import std/syncio

type
  Cell = object
    p0: int
    v: array[8, array[1, int16]]

var gl = [3, 1, 4, 1, 5, 9, 2, 6]

proc put(dst: ptr UncheckedArray[Cell]; n, i, k, x: int; q0: ptr UncheckedArray[int]; s0, s1, s2, s3, s4, s5, s6: int) {.noinline.} =
  {.cast(assumeSync).}:
    dst[k and 7].v[(s0 + i) and 7] = [int16((gl[(i + k) and 7] * gl[(x div n) and 7]) and 32767)]

var cells = default(array[8, Cell])
put(cast[ptr UncheckedArray[Cell]](addr cells[0]), 5, 2, 3, 77, cast[ptr UncheckedArray[int]](addr gl[0]), 2, 3, 4, 5, 6, 7, 8)
for i in 0 ..< 8:
  for j in 0 ..< 8:
    if cells[i].v[j][0] != 0'i16: echo i, " ", j, " ", cells[i].v[j][0]
