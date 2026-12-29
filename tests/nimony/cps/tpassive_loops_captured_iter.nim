# A `.passive` proc loops over a `.closure` iterator that captures its local.
import std/syncio
proc p() {.passive.} =
  var k = 5
  iterator inner(): int {.closure.} =
    yield k
    yield k + 1
  for x in inner(): echo x
p()
