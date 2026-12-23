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

block: # a float cast to a narrower integer
  proc show(v: int8) {.noinline.} = echo v
  proc narrow64(f: float) {.noinline.} =
    show cast[int8](f)
    echo cast[uint8](f), " ", cast[int16](f), " ", cast[uint16](f), " ", cast[int32](f),
      " ", cast[uint32](f), " ", ord(cast[char](f)), " ", int64(cast[int32](f))
  proc lowByte(f: float) {.noinline.} = echo ord(cast[bool](f))
  proc narrow32(f: float32) {.noinline.} =
    show cast[int8](f)
    echo cast[uint8](f), " ", cast[int16](f), " ", cast[uint16](f), " ", cast[int32](f),
      " ", cast[uint32](f), " ", ord(cast[char](f)), " ", int64(cast[int32](f))
  narrow64 -1.1
  narrow32 -1.1'f32
  lowByte 1.5
  lowByte cast[float](0x101'i64)
