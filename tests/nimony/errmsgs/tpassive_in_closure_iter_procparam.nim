# A `.passive` proc passed in as a parameter.
import std/syncio
proc work(x: int): int {.passive.} = x * 2
iterator c(f: proc (x: int): int {.passive.}): int {.closure, sideEffect.} =
  yield f(1)
for x in c(work): echo x
