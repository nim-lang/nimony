import std/assertions

# `addr` of a scalar `const` must name the constant's storage, not take the
# address of its inlined literal value.

const A: array[4, uint16] = [65'u16, 66'u16, 67'u16, 0'u16]
const B: array[2, uint16] = [88'u16, 0'u16]

proc f[K: static uint16](): ptr uint16 =
  const src = case K
    of 1'u16: A[0]
    else: B[0]
  result = cast[ptr uint16](unsafeAddr src)

assert f[1'u16]()[] == 65'u16
assert f[2'u16]()[] == 88'u16

const g = 42
let p = addr g
assert p[] == 42
