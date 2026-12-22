# Integer loops under the vectorizer: an integer add or fill must not use a
# float row, and every access must be as wide as the loop's lanes. The values
# are negative or wrap: small positive ones add up the same as floats.

import std / syncio

template show(r: untyped) =
  for i in 0 ..< r.len: write stdout, $r[i] & " "
  echo ""

proc addAll[T](r: var openArray[T]; a, b: openArray[T]) {.untyped, noinline.} =
  if a.len < r.len or b.len < r.len: return
  for i in 0 ..< r.len: r[i] = a[i] + b[i]

proc addScalar[T](r: var openArray[T]; a: openArray[T]; k: T) {.untyped, noinline.} =
  if a.len < r.len: return
  for i in 0 ..< r.len: r[i] = a[i] + k

proc fill[T](r: var openArray[T]; k: T) {.untyped, noinline.} =
  for i in 0 ..< r.len: r[i] = k

proc elementwise[T](x, y, k: T) {.untyped.} =
  var r = default(array[19, T])
  var a = default(array[19, T])
  var b = default(array[19, T])
  for i in 0 ..< 19:
    a[i] = x
    b[i] = y
  addAll(r, a, b)
  show r
  addScalar(r, a, k)
  show r
  fill(r, k)
  show r

proc sum(a: openArray[int32]): int32 {.noinline.} =
  result = 0'i32
  for i in 0 ..< a.len: result = result + a[i]

# A store next to a sum of another type.

proc addAndSum(r, a: ptr UncheckedArray[int32]; f: ptr UncheckedArray[float32];
               n: int): float32 {.noinline.} =
  result = 0'f32
  for i in 0 ..< n:
    r[i] = a[i] + a[i]
    result = result + f[i]

proc fillAndSum[T](r: ptr UncheckedArray[T]; f: ptr UncheckedArray[float64];
                   n: int; k: T): float64 {.noinline.} =
  result = 0.0
  for i in 0 ..< n:
    r[i] = k
    result = result + f[i]

proc copyAndSum(r, a: ptr UncheckedArray[int16]; f: ptr UncheckedArray[float32];
                n: int): float32 {.noinline.} =
  result = 0'f32
  for i in 0 ..< n:
    r[i] = a[i]
    result = result + f[i]

proc main =
  elementwise(-1'i8, 1'i8, -3'i8)
  elementwise(1_000_000_000'i32, 7'i32, -5'i32)
  elementwise(4_000_000_000'u32, 1'u32, 300_000_000'u32)
  elementwise(-1'i64, 1'i64, -5'i64)

  var a32 = default(array[16, int32])
  var a16 = default(array[16, int16])
  var f32 = default(array[16, float32])
  var f64 = default(array[16, float64])
  for i in 0 ..< 16:
    a32[i] = -1'i32
    a16[i] = -2'i16
    f32[i] = 1'f32
    f64[i] = 1.0
  echo sum(a32)
  # the first nine elements are written, the others stay as they are
  var r32 = default(array[16, int32])
  var r16 = default(array[16, int16])
  var rb = default(array[16, bool])
  let pr32 = cast[ptr UncheckedArray[int32]](addr r32[0])
  let pr16 = cast[ptr UncheckedArray[int16]](addr r16[0])
  let prb = cast[ptr UncheckedArray[bool]](addr rb[0])
  let pa32 = cast[ptr UncheckedArray[int32]](addr a32[0])
  let pa16 = cast[ptr UncheckedArray[int16]](addr a16[0])
  let pf32 = cast[ptr UncheckedArray[float32]](addr f32[0])
  let pf64 = cast[ptr UncheckedArray[float64]](addr f64[0])
  echo addAndSum(pr32, pa32, pf32, 9)
  show r32
  echo fillAndSum(pr32, pf64, 9, -5'i32)
  show r32
  echo fillAndSum(prb, pf64, 9, true)
  show rb
  echo copyAndSum(pr16, pa16, pf32, 9)
  show r16

main()
