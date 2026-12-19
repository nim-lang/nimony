# The `.passive` call arrives through a template.
import std/syncio
proc work(x: int): int {.passive.} = x * 2
template tw(v: int): int = work(v)
iterator c(): int {.closure, sideEffect.} =
  yield 0
  echo tw(5)
for x in c(): echo x
