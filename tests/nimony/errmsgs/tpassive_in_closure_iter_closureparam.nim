# A `.passive` closure passed in as a parameter.
import std/syncio
iterator c(f: proc (x: int): int {.passive, closure.}): int {.closure, sideEffect.} =
  yield f(1)
proc main =
  var k = 3
  let f = proc (x: int): int {.passive, closure.} = x + k
  for x in c(f): echo x
main()
