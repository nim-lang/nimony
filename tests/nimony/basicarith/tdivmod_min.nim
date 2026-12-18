import std/syncio

# `low(T) div -1` is `low(T)` (the quotient wraps, as `+`, `-` and `*` do) and
# `low(T) mod -1` is 0, at every width.
# x86's `idiv` and wasm's `div_s` trap there and C leaves both undefined, so
# each back end keeps a divisor of -1 away from the instruction; arm64's
# `sdiv` does not trap but left a narrow quotient outside its type.

proc negOne(): int {.noinline.} = -1   # a divisor no back end folds

proc d64(a, b: int64): int64 {.noinline.} = a div b
proc m64(a, b: int64): int64 {.noinline.} = a mod b
proc d32(a, b: int32): int32 {.noinline.} = a div b
proc m32(a, b: int32): int32 {.noinline.} = a mod b
proc d16(a, b: int16): int16 {.noinline.} = a div b
proc m16(a, b: int16): int16 {.noinline.} = a mod b
proc d8(a, b: int8): int8 {.noinline.} = a div b
proc m8(a, b: int8): int8 {.noinline.} = a mod b

block:
  let lo = low(int64)
  let n = int64(negOne())
  echo "int64: ", d64(lo, n), " ", m64(lo, n), " ", lo div n, " ", lo mod n,
    " ", lo div -1, " ", lo mod -1, " ", d64(lo, 1), " ", m64(lo, 1)
  # other divisors are unchanged: `div` truncates toward zero
  echo "int64: ", d64(int64(7), n), " ", m64(int64(7), n), " ", d64(int64(-7), int64(2)), " ", m64(int64(-7), int64(2))
  var s = ""
  for i in -2 .. 2:
    if i != 0:
      s.add $(lo div int64(i))
      s.add ' '
      s.add $(lo mod int64(i))
      s.add ' '
  echo "int64: ", s
block:
  let lo = low(int32)
  let n = int32(negOne())
  echo "int32: ", d32(lo, n), " ", m32(lo, n), " ", lo div n, " ", lo mod n,
    " ", lo div -1, " ", lo mod -1, " ", d32(lo, 1), " ", m32(lo, 1)
  # other divisors are unchanged: `div` truncates toward zero
  echo "int32: ", d32(int32(7), n), " ", m32(int32(7), n), " ", d32(int32(-7), int32(2)), " ", m32(int32(-7), int32(2))
  var s = ""
  for i in -2 .. 2:
    if i != 0:
      s.add $(lo div int32(i))
      s.add ' '
      s.add $(lo mod int32(i))
      s.add ' '
  echo "int32: ", s
block:
  let lo = low(int16)
  let n = int16(negOne())
  echo "int16: ", d16(lo, n), " ", m16(lo, n), " ", lo div n, " ", lo mod n,
    " ", lo div -1, " ", lo mod -1, " ", d16(lo, 1), " ", m16(lo, 1)
  # other divisors are unchanged: `div` truncates toward zero
  echo "int16: ", d16(int16(7), n), " ", m16(int16(7), n), " ", d16(int16(-7), int16(2)), " ", m16(int16(-7), int16(2))
  var s = ""
  for i in -2 .. 2:
    if i != 0:
      s.add $(lo div int16(i))
      s.add ' '
      s.add $(lo mod int16(i))
      s.add ' '
  echo "int16: ", s
block:
  let lo = low(int8)
  let n = int8(negOne())
  echo "int8: ", d8(lo, n), " ", m8(lo, n), " ", lo div n, " ", lo mod n,
    " ", lo div -1, " ", lo mod -1, " ", d8(lo, 1), " ", m8(lo, 1)
  # other divisors are unchanged: `div` truncates toward zero
  echo "int8: ", d8(int8(7), n), " ", m8(int8(7), n), " ", d8(int8(-7), int8(2)), " ", m8(int8(-7), int8(2))
  var s = ""
  for i in -2 .. 2:
    if i != 0:
      s.add $(lo div int8(i))
      s.add ' '
      s.add $(lo mod int8(i))
      s.add ' '
  echo "int8: ", s

# `int`, compared rather than printed: its width is the target's.
let n = negOne()
echo low(int) div n == low(int), " ", low(int) mod n == 0, " ", low(int) div -1 == low(int)
