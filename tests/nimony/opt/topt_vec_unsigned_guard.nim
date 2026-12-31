# `uint(i) < len` also rejects a negative `i`. A vectorized loop must not skip
# that check when its counter starts below 0.

import std / [syncio, assertions]

type
  Floats = ptr UncheckedArray[float64]
  View = object
    data: Floats
    len: uint

func `[]`(v: View; i: int): var float64 {.inline, requires: uint(i) < v.len.} =
  {.cast(noSideEffect).}: result = v.data[i]

proc sum(v: View; first, last: int): float64 {.noinline.} =
  result = 0.0
  for i in first ..< last:
    result = result + v[i]

proc main =
  var a = default(array[512, float64])
  for i in 0 ..< 512: a[i] = 1.0
  let v = View(data: cast[Floats](addr a[100]), len: 200)
  assert sum(v, 0, 100) == 100.0
  echo sum(v, -20, 100)

main()
