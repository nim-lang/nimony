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
