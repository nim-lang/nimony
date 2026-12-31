# A `for` over a `.passive` iterator calls it, and that may suspend.
import std/syncio
iterator phelper(): int {.passive, sideEffect.} =
  yield 300
iterator c(): int {.closure, sideEffect.} =
  for y in phelper(): yield y
for x in c(): echo x
