# Loop vectorizer access shapes: a store through a bound pointer temp (what an
# inlined `[]=` leaves), direct pointer indexing, and a scalar fill whose lane
# width is inferred from the declared symbol rather than a literal leaf.
#
# The runtime values are checked through the C and native runners. The
# assertion that the loops are actually rewritten lives in the vectorizer and
# optdriver self-tests, since a scalar fallback prints the same values.

import std / syncio

proc fillView(dst: var openArray[float64]; value: float64) {.noinline.} =
  let n = dst.len
  for i in 0 ..< n:
    dst[i] = value

proc addScaledView(dst: var openArray[float64]; src: openArray[float64];
                   factor: float64) {.noinline.} =
  let n = dst.len
  for i in 0 ..< n:
    dst[i] = dst[i] + factor * src[i]

proc fillPtr(dst: ptr UncheckedArray[float64]; n: int;
             value: float64) {.noinline.} =
  for i in 0 ..< n:
    dst[i] = value

proc addScaledPtr(dst, src: ptr UncheckedArray[float64]; n: int;
                  factor: float64) {.noinline.} =
  for i in 0 ..< n:
    dst[i] = dst[i] + factor * src[i]

# More vectors than one loop leaves registers for: four streams, their products,
# and scalar floats that are live across the loop.
proc dot4(a, b, c, d: seq[float32]; n: int): float32 {.noinline.} =
  result = 0'f32
  for i in 0 ..< n:
    result = result + (a[i] * b[i] + c[i] * d[i])

proc dotAmongScalars(a, b, c, d: seq[float32]; n: int; seed: float32): float32 {.noinline.} =
  var s0 = seed
  var s1 = seed + 1'f32
  let s2 = seed + 2'f32
  let s3 = seed + 3'f32
  let s4 = seed + 4'f32
  let s5 = seed + 5'f32
  block:
    let t6 = seed + 6'f32
    let t7 = seed + 7'f32
    s1 = s1 + t6 * 0.5'f32 + t7 * 0.25'f32
  for i in 0 ..< n:
    s0 = s0 + (a[i] * b[i] + c[i] * d[i])
  result = s0 + s1 + s2 + s3 + s4 + s5

# The broadcast literal has the lane's width: as a double it filled with 0.0.
proc fillLit(dst: ptr UncheckedArray[float32]; n: int) {.noinline.} =
  for i in 0 ..< n:
    dst[i] = 1.5'f32

proc pressure =
  var a = newSeq[float32](16)
  var b = newSeq[float32](16)
  var c = newSeq[float32](16)
  for i in 0 ..< 16:
    a[i] = float32(i + 1)
    b[i] = float32(16 - i)
    c[i] = float32(i + 2)
  echo dot4(a, b, c, b, 16), " ", dotAmongScalars(a, b, c, b, 16, 0'f32)
  fillLit(cast[ptr UncheckedArray[float32]](addr a[0]), 16)
  echo a[0], " ", a[15]

proc show(a: openArray[float64]): string {.noinline.} =
  result = ""
  for i in 0 ..< a.len:
    if i > 0: result.add " "
    result.add $a[i]

proc main =
  var a = [1.0'f64, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0, 8.0]
  var b = [8.0'f64, 7.0, 6.0, 5.0, 4.0, 3.0, 2.0, 1.0]
  fillView(a, 2.5)
  addScaledView(b, a, 2.0)
  echo show(a), " | ", show(b)
  fillPtr(cast[ptr UncheckedArray[float64]](addr a[0]), a.len, 1.5)
  addScaledPtr(cast[ptr UncheckedArray[float64]](addr b[0]),
               cast[ptr UncheckedArray[float64]](addr a[0]), a.len, 0.5)
  echo show(a), " | ", show(b)

main()
pressure()
