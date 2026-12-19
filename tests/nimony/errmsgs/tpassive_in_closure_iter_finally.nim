# A `.passive` call in a `finally`, which also runs when the loop closes
# the iterator.
import std/syncio
proc work(x: int): int {.passive.} = x * 2
iterator c(): int {.closure, sideEffect.} =
  try:
    yield 1
  finally:
    echo work(2)
for x in c(): echo x
