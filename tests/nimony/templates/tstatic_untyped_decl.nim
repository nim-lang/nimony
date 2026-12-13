# `static T` / `static[T]` in a routine an `{.untyped.}` template declares:
# the `static` is already bound to the magic when the routine is checked.
import std/syncio

template declare(a, b, c: untyped) {.untyped.} =
  func a[N: static int](): int = N
  func b[N: static[int]](): int = N
  proc c(x: static int): int = x

declare(f, g, h)
echo f[1](), g[2](), h(3)
