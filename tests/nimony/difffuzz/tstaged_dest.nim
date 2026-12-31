# `t[(p[] - key[k and 7]) and 7]` in a proc without a free register: the index is
# computed in a scratch register, and the index of `key`, read as the right operand,
# must not go to the same one.
{.feature: "assumeSync".}
import std/syncio

type
  Row = array[8, array[3, array[2, uint16]]]
  Rows = ptr UncheckedArray[Row]
  Table = array[4, array[2, array[3, array[2, uint16]]]]
  Ints = ptr UncheckedArray[int]

# The left operand was overwritten: the wrong element.
proc look(t, key: array[16, int]; p: ptr int; k, a, b, c, d, e, f: int): int {.noinline.} =
  let v = t[(p[] - key[k and 15]) and 15]
  result = v + a + b + c + d + e + f

# The same, for the address of an element.
proc mark(t: var array[128, uint8]; key: array[8, uint64]; p: ptr uint64; k, a, b, c, d, e, f: int): uint8 {.noinline.} =
  let cell = addr t[int((p[] - key[k and 7]) and 127'u64)]
  cell[] = 9'u8
  result = uint8((a + b + c + d + e + f + k) and 1)

# 32 bits wide: the register had lost its name before the subtraction.
proc look32(t, key: array[16, int32]; p: ptr int32; k, a, b, c, d, e, f: int): int32 {.noinline.} =
  let v = t[(p[] - key[k and 15]) and 15]
  result = v + int32(a + b + c + d + e + f)

# The memory operand is the left one.
proc put(a, b, c, d, e: int; m: ptr UncheckedArray[int]; f, n, h: int; dst: Rows; g: int): int {.noinline.} =
  var k = 1
  for j in 0 ..< 2:
    dst[k and 3][m[k and 7] and 7][0] = [uint16(n div h), uint16(b)]
  result = k

# The left operand `m[..]` is read into the register that its own index was put in;
# releasing the index took the name off the result.
proc pair(c: int; m: Ints; t, y, w, x, i, u: int; d: ptr UncheckedArray[Table]; s, e, n: int): int {.noinline.} =
  var k = 1
  for j in 0 ..< 6:
    d[j and 3][c and 3][m[s and 7] and 1][m[u and 7] and 2] = [uint16((s div n) and 1023), uint16((m[t and 7] mod n) and 1023)]
    k = (k * 5 + j) and 63
  result = k + w + e + x + n

var width = 5

# The address of a row is computed for the loop: the pointer and the scaled index
# went to one register, and nifasm refused the type or the address was wrong.
proc sumRows(a, b, c, d, e, f: int; img: Ints; rows: int): int {.noinline.} =
  result = 0
  for y in 0 ..< rows:
    let row = y*9
    for x in 0 ..< width:
      result += img[row+x] + a
      result += b * c + d * e + f

proc sumOpen(a, b, c, d, e, f: int; img: openArray[int]; rows: int): int {.noinline.} =
  var lo = 0
  var hi = 0
  for y in 0 ..< rows:
    let row = y*9
    for x in 0 ..< width:
      lo += a + img[row+x]
      hi += b * c + d * e + f
  result = lo + hi*3

proc main =
  var t = default(array[16, int])
  var key = default(array[16, int])
  var t32 = default(array[16, int32])
  var key32 = default(array[16, int32])
  for i in 0 ..< 16:
    t[i] = i
    key[i] = i
    t32[i] = int32(i)
    key32[i] = int32(i)
  var x = 11
  echo look(t, key, addr x, 1, 0, 0, 0, 0, 0, 0)
  var x32 = 11'i32
  echo look32(t32, key32, addr x32, 1, 0, 0, 0, 0, 0, 0)

  var bytes = default(array[128, uint8])
  var ukey = default(array[8, uint64])
  for i in 0 ..< 8: ukey[i] = uint64(i)
  var u = 27'u64
  echo mark(bytes, ukey, addr u, 1, 2, 3, 4, 5, 6, 7), " ", bytes[26], " ", bytes[0]

  var rows = default(array[4, Row])
  var m = [3, 5]
  echo put(1, 45, 3, 4, 5, cast[ptr UncheckedArray[int]](addr m[0]), 6, 35, 7, cast[Rows](addr rows[0]), 8)
  echo rows[1][5][0][0], " ", rows[1][5][0][1]

  var tables = default(array[4, Table])
  var idx = [3, 14, 15, 9, 26, 5, 35, 8]
  echo pair(15, cast[Ints](addr idx[0]), 53, 21, 56, 59, 39, 56, cast[ptr UncheckedArray[Table]](addr tables[0]), 15, 9, 44)
  for i in 0 ..< 4: echo tables[i][3][0][2][0], " ", tables[i][3][0][2][1]

  var img = default(array[64, int])
  for i in 0 ..< 64: img[i] = i
  echo sumRows(1, 2, 3, 4, 5, 6, cast[Ints](addr img[0]), 3)
  echo sumOpen(1, 2, 3, 4, 5, 6, img, 3)

main()
