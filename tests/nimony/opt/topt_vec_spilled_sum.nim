# A vectorized loop with more live float vectors than registers to spare: the
# spilled operands of each sum have to be loaded into different registers.

import std / syncio

proc p(a: var openArray[float64]; x0, x1, x2: openArray[float64]): float64 {.noinline.} =
  var s0 = 0.0
  var s1 = 0.0
  var s2 = 0.0
  var s3 = 0.0
  var s4 = 0.0
  for i in 0 ..< a.len:
    let t0 = x0[i] * x1[i]
    let t1 = x1[i] * x2[i]
    let t2 = x2[i] * x0[i]
    a[i] = (a[i] + x1[i]) * (x2[i] + x0[i]) + (x0[i] + a[i]) * (x1[i] + x2[i])
    s0 += t0
    s1 += t1
    s2 += t2
    s3 += t0 + t1 + t2
    s4 += x0[i]
  echo "s0 ", s0
  echo "s1 ", s1
  echo "s2 ", s2
  echo "s3 ", s3
  echo "s4 ", s4
  result = 0.0
  for i in 0 ..< a.len: result = result * 0.5 + a[i]
var a = newSeq[float64](19)
var x = newSeq[float64](19)
var y = newSeq[float64](19)
var z = newSeq[float64](19)
for i in 0 ..< 19:
  a[i] = 1.0; x[i] = float64(i); y[i] = 2.0; z[i] = float64(i+1)
echo p(a, x, y, z), " ", a[18]
