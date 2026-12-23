import std/syncio

# Conversions and casts to a narrower type, with the result used directly, bound
# to a local, passed on, compared, and with the source read again afterwards.

type E = enum ea, eb, ec

block: # `bool(e)` of a one-byte value: normalized, and `e` keeps its value
  proc pairU(e: uint8): (bool, uint8) {.noinline.} = (bool(e), e)
  proc pairE(e: E): (bool, E) {.noinline.} = (bool(e), e)
  proc letU(e: uint8): int {.noinline.} =
    let b = bool(e)
    result = ord(b)
  proc letE(e: E): int {.noinline.} =
    let b = bool(e)
    result = ord(b)
  let u = pairU(2)
  let e = pairE(ec)
  echo ord(u[0]), " ", u[1], " ", ord(e[0]), " ", e[1]
  echo letU(2), " ", letE(ec), " ", letU(0), " ", letE(ea)

block: # a pointer cast to a narrower integer
  proc show(v: uint32) {.noinline.} = echo v
  proc narrow(p: pointer) {.noinline.} =
    show cast[uint32](p)
    echo cast[uint8](p), " ", cast[int8](p), " ", cast[uint16](p), " ", cast[int16](p),
      " ", int64(cast[int32](p)), " ", cast[uint32](p) == 0x9ABC_DEF0'u32
  narrow cast[pointer](0x1_9ABC_DEF0'u64)
