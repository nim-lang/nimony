# A loop over a `.passive` iterator passed in as a value.
import std/syncio
iterator phelper(): int {.passive, sideEffect.} =
  yield 300
iterator c(p: iterator(): int {.passive.}): int {.closure, sideEffect.} =
  for y in p(): yield y
for x in c(phelper): echo x
