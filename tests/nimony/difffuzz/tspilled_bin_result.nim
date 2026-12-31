# `b - m[(x div n) and 7]` in a proc without a free register: the index is divided
# while the left operand is already in the register of the result.
import std/syncio

type
  Pixel = object
    r, g, b: uint8
  PixelRow = array[4, Pixel]
  Rows = ptr UncheckedArray[array[8, PixelRow]]
  Cell = object
    h: array[3, int]
    v: array[8, array[3, array[2, uint16]]]

var gl = [3, 1, 4, 1, 5, 9, 2, 6]

# The division overwrote the left operand.
proc put(dst: Rows; n, i, k, x, a, b, c, d: int): PixelRow {.noinline.} =
  result = default(PixelRow)
  {.cast(assumeSync).}:
    dst[k][i][2] = Pixel(r: uint8(c), g: uint8(gl[a and 7]), b: uint8(gl[a and 7]))
    dst[k][i][3] = Pixel(r: uint8(k), g: uint8(b - gl[(x div n) and 7]), b: uint8(gl[a and 7]))
    result[2] = Pixel(r: uint8(b), g: uint8(gl[i]), b: 1)

# The last index, `j mod 3`, is in a register already: loading the first one leaves
# rax and rdx usable.
proc row(e, t, i, y, w, s, h, n, x: int; d: ptr UncheckedArray[Cell]; c: int; m: ptr UncheckedArray[int]; u: int): int {.noinline.} =
  var k = 1
  for j in 0 ..< 3:
    d[m[s and 7] and 3].v[1][j mod 3] = [uint16(n), uint16((m[w and 7] div n) and 1023)]
    k = (k * 5 + j) and 63
  result = k + s

var rows = default(array[8, array[8, PixelRow]])
let r = put(cast[Rows](addr rows[0]), 5, 2, 3, 77, 2, 50, 4, 5)
echo rows[3][2][3].r, " ", rows[3][2][3].g, " ", rows[3][2][3].b, " ", r[2].r, " ", r[2].g

var cells = default(array[4, Cell])
var m = [3, 140, 15, 90, 26, 5, 35, 8]
echo row(14, 60, 52, 41, 27, 46, 44, 34, 44, cast[ptr UncheckedArray[Cell]](addr cells[0]), 32, cast[ptr UncheckedArray[int]](addr m[0]), 29)
for l in 0 ..< 3:
  echo cells[3].v[1][l][0], " ", cells[3].v[1][l][1]
