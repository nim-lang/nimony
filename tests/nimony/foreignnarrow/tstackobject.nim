# An object that does not fit in the argument registers that are left goes to the
# stack. On AArch64 the integer after it does so as well, for C code: it does not
# take the last register.

import std/syncio

{.compile: "stackobject.c".}

type S16 {.bycopy.} = object
  a, b: int64

proc afterObject(a, b, c, d, e, f, g: int64; s: S16; k: int64): int64 {.importc: "afterObject", cdecl.}
proc callAfterObject(cb: pointer): int64 {.importc: "callAfterObject", cdecl.}

proc cb(a, b, c, d, e, f, g: int64; s: S16; k: int64): int64 {.cdecl.} =
  g * 1000000 + s.a * 10000 + s.b * 100 + k

echo afterObject(1, 2, 3, 4, 5, 6, 7, S16(a: 21, b: 22), 9)
echo callAfterObject(cast[pointer](cb))
