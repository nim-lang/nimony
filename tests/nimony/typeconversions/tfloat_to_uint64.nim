# A float of 2^63 or more fits an unsigned 64-bit integer: the native x86-64 back end
# converted all of them to 2^63.
import std/syncio

proc f64(x: float): uint64 {.noinline.} = uint64(x)
proc f32(x: float32): uint64 {.noinline.} = uint64(x)
proc isBig(x: float): bool {.noinline.} = uint64(x) > 10000000000000000000'u64
proc stillLive(x: float): float {.noinline.} =
  let u = uint64(x)
  result = x + float(u)
proc small(x: float) {.noinline.} =
  echo uint32(x), " ", int64(x), " ", int64(-x)

type Words = ptr UncheckedArray[uint64]
proc fullRegisters(a, b, c, d, e, f: uint64; t: Words; i: int; x: float): uint64 {.noinline.} =
  # No register is free at the conversion but its destination.
  var h0 = f * 3 + d
  var h1 = e * 4 + d
  var h2 = d * 5 + c
  var h3 = e * 6 + e
  var h4 = f * 7 + f
  var h5 = f * 8 + a
  var h6 = d * 9 + f
  var h7 = b * 10 + f
  for it in 0..<3:
    h0 = h0 xor ((h1 + h2) - (t[i and 3] + t[int(uint64(x) shr 61)]))
  result = a + h0 + h1 + h2 + h3 + h4 + h5 + h6 + h7

for x in [0.5, 5.0, 9223372036854774784.0, 9223372036854775808.0,
          9223372036854777856.0, 1.8e19, 18446744073709549568.0]:
  echo f64(x)
for x in [0.5'f32, 5.0'f32, 9223371487098961920.0'f32, 9223372036854775808.0'f32,
          9223373136366403584.0'f32, 1.5e19'f32, 18446742974197923840.0'f32]:
  echo f32(x)
echo isBig(1.8e19), " ", isBig(9.5e18)
echo stillLive(1.8e19)
small 4e9
var words = [1'u64, 2, 3, 4, 5, 6, 7, 8]
for x in [5.0, 1.8e19]:
  echo fullRegisters(1, 2, 3, 4, 5, 6, cast[Words](addr words), 2, x)
