# A loop whose index is a conversion of the counter: `t[uint8(i)]` wraps around
# at 256, so it must not be vectorized as if it were `t[i]`.

import std / syncio

type
  Floats = ptr UncheckedArray[float64]
  Ints = ptr UncheckedArray[int64]
  Padded = object
    table, behind: array[256, float64]

proc sumTable(t: array[256, float64]; n: int): float64 {.noinline.} =
  result = 0.0
  for i in 0 ..< n:
    result = result + t[uint8(i)]

proc sumPtr(t: Floats; n: int): float64 {.noinline.} =
  result = 0.0
  for i in 0 ..< n:
    result = result + t[int(uint8(i))]

proc sumInts(t: Ints; n: int): int64 {.noinline.} =
  result = 0
  for i in 0 ..< n:
    result = result + t[int(uint8(i))]

proc sumLet(t: Floats; n: int): float64 {.noinline.} =
  result = 0.0
  for i in 0 ..< n:
    let j = int(uint8(i))
    result = result + t[j]

proc sumOffset(t: Floats; n, k: int): float64 {.noinline.} =
  result = 0.0
  for i in 0 ..< n:
    result = result + t[int(uint8(i + k))]

# above 2^24 a `float32` holds only every other integer
proc sumRounded(t: Floats; first, n: int): float64 {.noinline.} =
  result = 0.0
  for i in first ..< first + n:
    result = result + t[int(float32(i))]

proc fill(d: Floats; n: int) {.noinline.} =
  for i in 0 ..< n:
    d[int(uint8(i))] = 1.0

# conversions that keep the element
proc sumPlain(t: openArray[float64]; n: int): float64 {.noinline.} =
  result = 0.0
  for i in 0 ..< n:
    result = result + t[i]

proc sumUint(t: Floats; n: int): float64 {.noinline.} =
  result = 0.0
  for i in 0 ..< n:
    result = result + t[int(uint(i))]

proc main =
  var padded = default(Padded)
  var a = default(array[512, float64])
  var b = default(array[512, int64])
  for i in 0 ..< 256:
    padded.table[i] = 1.0
    padded.behind[i] = 1000.0
  for i in 0 ..< 512:
    a[i] = if i < 256: 1.0 else: 1000.0
    b[i] = if i < 256: 1 else: 1000
  let p = cast[Floats](addr a[0])
  echo sumTable(padded.table, 512)
  echo sumPtr(p, 512), " ", sumInts(cast[Ints](addr b[0]), 512)
  echo sumLet(p, 512), " ", sumOffset(p, 400, 3)
  echo sumPlain(a, 512), " ", sumUint(p, 512)
  fill(p, 512)
  echo a[255], " ", a[256], " ", a[511]

  for i in 0 ..< 512: a[i] = float64(i)
  const first = 1 shl 24
  let shifted = cast[Floats](cast[uint](p) - uint(first * sizeof(float64)))
  echo sumRounded(shifted, first, 6)     # 0 + 0 + 2 + 4 + 4 + 4

main()
