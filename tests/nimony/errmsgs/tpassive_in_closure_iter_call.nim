# A `.closure` iterator is resumed by a loop that cannot wait, so it cannot
# call a `.passive` routine, which may suspend.
import std/syncio
proc work(x: int): int {.passive.} = x * 2
iterator c(): int {.closure, sideEffect.} =
  yield work(1)
for x in c(): echo x
