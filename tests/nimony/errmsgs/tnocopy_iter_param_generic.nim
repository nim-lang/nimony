# A generic coroutine iterator whose instance takes a by-value parameter it
# cannot copy is refused where the instance is used, like any generic instance
# that needs an unavailable hook.
import std/syncio
type U = object
  p: int
proc `=destroy`(u: U) = discard
proc `=wasMoved`(u: var U) = u.p = 0
proc `=copy`(d: var U; s: U) {.error.}
proc `=dup`(s: U): U {.error.}
iterator gi[T](x: T): int {.closure, sideEffect.} =
  yield 1
proc main =
  for x in gi(U(p: 1)): echo x
iterator outer(): int {.closure, sideEffect.} =
  for x in gi(U(p: 2)): yield x
proc unused[T](x: T) =
  for y in gi(x): echo y
main()
for x in outer(): echo x
unused(3)
