# Several independent array loads in one vectorized reduction keep multiple
# (f 128) locals in a single proc. Their homes are dead by the time the vaddv
# reduction epilogue needs SIMD scratch; the emitter must reuse registers whose
# owners' live intervals ended instead of treating the whole-proc home union as
# occupied forever (which failed with "out of SIMD registers for a vaddv result").

import std / syncio

proc dot4(a, b, c, d: seq[float32]; n: int): float32 {.noinline.} =
  var s = 0'f32
  for i in 0 ..< n:
    s = s + (a[i] * b[i] + c[i] * d[i])
  result = s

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
  echo dot4(a, b, c, d, 16)

main()
