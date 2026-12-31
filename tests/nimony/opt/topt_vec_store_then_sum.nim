# A loop that stores an element and also sums elements, under the vectorizer:
# a read after the store sees the new element, a read before it the old one.

import std / syncio

proc scaleSum[T](a: var openArray[T]; k: T): T {.untyped, noinline.} =
  result = T(0)
  for i in 0 ..< a.len:
    a[i] = a[i] * k
    result += a[i]

proc scaleRow(a: var openArray[float64]; k: float64; double: bool): float64 {.noinline.} =
  # the invariant `if` is moved out of the loop, and each copy is vectorized
  result = 0.0
  for i in 0 ..< a.len:
    if double: a[i] = a[i] * k + a[i] * k
    else: a[i] = a[i] * k
    result += a[i]

proc fillSum(a: var openArray[float64]; k: float64): float64 {.noinline.} =
  result = 0.0
  for i in 0 ..< a.len:
    a[i] = k
    result += a[i]

proc localAfter(a: var openArray[float64]; k: float64): float64 {.noinline.} =
  result = 0.0
  for i in 0 ..< a.len:
    a[i] = a[i] * k
    let v = a[i]
    result += v * v

proc oldAndNew(a: var openArray[float64]; k: float64; old: var float64): float64 {.noinline.} =
  result = 0.0
  var t = 0.0
  for i in 0 ..< a.len:
    t += a[i]
    a[i] = a[i] * k
    result += a[i]
  old = t

proc productBefore(a: var openArray[float64]; x: openArray[float64]): float64 {.noinline.} =
  # the product is of the old element, although it is added after the store
  result = 0.0
  for i in 0 ..< a.len:
    let t = a[i] * x[i]
    a[i] = x[i]
    result += t

proc twoSums(a: var openArray[float64]; x, y: openArray[float64]; start: float64): float64 {.noinline.} =
  # `t` is added before the store, but reaches `result` after the sum of `x`
  result = start
  for i in 0 ..< a.len:
    let t = a[i] * y[i]
    a[i] = y[i]
    result += x[i]
    result += t

proc addSum(a: var openArray[int]; k: int): int {.noinline.} =
  result = 0
  for i in 0 ..< a.len:
    a[i] = a[i] + k
    result += a[i]

proc copyBytes(a: var openArray[uint8]; b: openArray[uint8]): int {.noinline.} =
  result = 0
  for i in 0 ..< a.len:
    a[i] = b[i]
    let v = a[i]
    result += int(v)

# 19 elements: the vector loops and the scalar rest
var a = newSeq[float64](19)
var x = newSeq[float64](19)
for i in 0 ..< x.len: x[i] = 2.0

proc reset(a: var seq[float64]) =
  for i in 0 ..< a.len: a[i] = float64(i)     # adds up to 171

reset(a)
echo "scale ", scaleSum(a, 3.0)
reset(a)
echo "row ", scaleRow(a, 3.0, false), " ", scaleRow(a, 1.0, true)
reset(a)
echo "fill ", fillSum(a, 3.0)
reset(a)
echo "local ", localAfter(a, 2.0)
reset(a)
var old = 0.0
let new = oldAndNew(a, 3.0, old)
echo "old ", old, " new ", new
reset(a)
echo "product ", productBefore(a, x)

# 1.0 is lost when it is added to -1e16, not when it is added to 0.0
var small = newSeq[float64](4)
var big = newSeq[float64](4)
var one = newSeq[float64](4)
small[0] = 1.0
big[0] = 1e16
one[0] = 1.0
echo "two ", twoSums(small, big, one, -1e16)

var f = newSeq[float32](19)
for i in 0 ..< f.len: f[i] = 1'f32
echo "float32 ", scaleSum(f, 3'f32)

var n = newSeq[int](19)
echo "int ", addSum(n, 5)

var p = newSeq[uint8](40)
var q = newSeq[uint8](40)
for i in 0 ..< q.len: q[i] = 200'u8
echo "bytes ", copyBytes(p, q)
