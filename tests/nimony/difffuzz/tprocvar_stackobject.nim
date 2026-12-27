# A call through a proc variable with an object on the stack. On AArch64 the
# signature named argument registers for it, and the call did not assemble.

import std/syncio

type
  S16 = object
    a, b: int64
  S24 = object
    a, b, c: int64

proc small(a, b, c, d, e, f, g: int64; s: S16; k: int64): int64 {.noinline.} =
  s.a * 100 + s.b * 10 + k
proc large(a, b, c, d, e, f, g, h: int64; s: S24; k: int64): int64 {.noinline.} =
  s.a * 1000 + s.b * 100 + s.c * 10 + k

proc main() {.noinline.} =
  let s = S16(a: 1, b: 2)
  let t = S24(a: 1, b: 2, c: 3)
  let p = small
  let q = large
  echo p(1, 2, 3, 4, 5, 6, 7, s, 9)
  echo q(1, 2, 3, 4, 5, 6, 7, 8, t, 9)

main()
