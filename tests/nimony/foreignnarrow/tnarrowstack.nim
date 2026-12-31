# A narrow parameter of a `cdecl` callback that arrives on the stack: C defines only
# its low bits. The register twin is in `tforeignnarrow`.

import std/syncio

{.compile: "narrowstack.c".}

proc callWithRaw(cb: pointer; raw: int64): int64 {.importc: "callWithRaw", cdecl.}

proc cb32(a, b, c, d, e, f, g, h: int64; i: int32): int64 {.cdecl.} = i.int64
proc cb8(a, b, c, d, e, f, g, h: int64; i: int8): int64 {.cdecl.} = i.int64
proc cbU16(a, b, c, d, e, f, g, h: int64; i: uint16): int64 {.cdecl.} = i.int64

const raw = 0x7777_7777_FFFF_FFFB'i64
echo callWithRaw(cast[pointer](cb32), raw)
echo callWithRaw(cast[pointer](cb8), raw)
echo callWithRaw(cast[pointer](cbU16), raw)
