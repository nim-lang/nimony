# Sums of 8-bit elements under the vectorizer, whose rows widen a byte without
# its sign: any other term must be added as the source says. The rows are
# arm64-only.

import std / syncio

proc sum(a: openArray[int8]): int {.noinline.} =
  result = 0
  for i in 0 ..< a.len: result += int(a[i])

proc sumLocal(a: openArray[int8]): int {.noinline.} =
  result = 0
  for i in 0 ..< a.len:
    let e = a[i]
    result += int(e)

proc sum32(a: openArray[int8]): int32 {.noinline.} =
  result = 0'i32
  for i in 0 ..< a.len: result += int32(a[i])

proc sumFlag(a: openArray[int8]; neg: bool): int {.noinline.} =
  result = 0
  for i in 0 ..< a.len:
    if neg: result -= int(a[i])
    else: result += int(a[i])

proc sumViaUint32(a: openArray[int8]): int64 {.noinline.} =
  result = 0
  for i in 0 ..< a.len: result += int64(uint32(a[i]))

proc sumViaUint8(a: openArray[int8]): int {.noinline.} =
  result = 0
  for i in 0 ..< a.len: result += int(uint8(a[i]))

proc countNonZero(a: openArray[uint8]): int {.noinline.} =
  result = 0
  for i in 0 ..< a.len: result += int(bool(a[i]))

proc sumBytes(a: openArray[uint8]): int {.noinline.} =
  result = 0
  for i in 0 ..< a.len: result += int(int32(a[i]))

# 17 elements: one vector and the scalar rest
var a = newSeq[int8](17)
var b = newSeq[uint8](17)
for i in 0 ..< a.len:
  a[i] = -1'i8
  b[i] = 200'u8
echo "int8 ", sum(a), " ", sumLocal(a), " ", sum32(a)
echo "flag ", sumFlag(a, false), " ", sumFlag(a, true)
echo "uint32 ", sumViaUint32(a)
echo "uint8 ", sumViaUint8(a)
echo "bool ", countNonZero(b)
echo "bytes ", sumBytes(b)
