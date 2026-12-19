# The `.passive` call arrives through an inlined iterator.
import std/syncio
proc work(x: int): int {.passive.} = x * 2
iterator inl(): int {.inline, sideEffect.} =
  yield work(1)
iterator c(): int {.closure, sideEffect.} =
  for y in inl(): yield y
for x in c(): echo x
