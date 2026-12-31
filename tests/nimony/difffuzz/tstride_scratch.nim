# `dst[n].c[k] = [x div y, ..]`: the address of the array is scaled in a scratch
# register, which must not be the one that already holds a part of the address.
import std/syncio

type
  Triple = array[3, int]
  Rec = object
    a: Triple
    c: array[2, Triple]
  Px = object
    a, b, c, d, e: uint8
  Bytes = ptr UncheckedArray[uint8]

proc fill(o: ptr Rec; dst: ptr UncheckedArray[Rec]; arr: ptr Triple; r: ptr UncheckedArray[Px]; q0, q1, q2: Bytes; n, s0, s1: int) {.noinline.} =
  var k = 0
  for i in 0 ..< n:
    dst[n].c[k] = [(int(r[n - i].c) div (int(q0[i]) + 1)) or int(q1[i]), dst[i].a[0], int(q2[k]) shl int(q0[s1])]

var recs = default(array[12, Rec])
var px = default(array[12, Px])
var bytes = default(array[12, uint8])
for i in 0 ..< 12:
  px[i].c = uint8(i)
  bytes[i] = uint8(i and 3)
let b = cast[Bytes](addr bytes[0])
fill(addr recs[0], cast[ptr UncheckedArray[Rec]](addr recs[0]), addr recs[0].a, cast[ptr UncheckedArray[Px]](addr px[0]), b, b, b, 8, 1, 2)
echo recs[8].c[0][0], " ", recs[8].c[0][1], " ", recs[8].c[0][2]
