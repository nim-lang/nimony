# A scalar float local borrowed from the emitter's SIMD scratch pool before the
# vectorized loop is freed when the block closes, but its home remains in the
# plan's whole-proc home set. The emitter must not keep treating that dead home
# as occupied: the vector locals need their homes and the loop needs SIMD
# scratch, which the freed registers provide once their live ranges have ended.

import std / syncio

proc dotBorrow(a, b, c, d: seq[float32]; n: int; seed: float32): float32 {.noinline.} =
  var s0 = seed
  var s1 = seed + 1'f32
  var s2 = seed + 2'f32
  var s3 = seed + 3'f32
  var s4 = seed + 4'f32
  var s5 = seed + 5'f32
  block:
    var t6 = seed + 6'f32
    var t7 = seed + 7'f32
    s1 = s1 + t6 * 0.5'f32 + t7 * 0.25'f32
  for i in 0 ..< n:
    s0 = s0 + (a[i] * b[i] + c[i] * d[i])
  result = s0 + s1 + s2 + s3 + s4 + s5

proc main() =
  var a = newSeq[float32](16)
  var b = newSeq[float32](16)
  var c = newSeq[float32](16)
  var d = newSeq[float32](16)
  for i in 0 ..< 16:
    a[i] = float32(i + 1)
    b[i] = float32(16 - i)
    c[i] = float32(i + 2)
    d[i] = float32(16 - i)
  echo dotBorrow(a, b, c, d, 16, 0.0'f32)

main()
