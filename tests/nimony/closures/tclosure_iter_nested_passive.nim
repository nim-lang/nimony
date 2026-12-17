# A `.closure` iterator cannot call a `.passive` routine itself, but a proc or
# lambda nested in it is a routine of its own and may; so may a generic
# closure iterator that is never instantiated.
import std/syncio

proc work(x: int): int {.passive.} = x * 2

iterator phelper(): int {.passive, sideEffect.} =
  yield 300
  yield 400

iterator nested(): int {.closure, sideEffect.} =
  proc inner(v: int): int = work(v)
  yield inner(1)
  yield inner(2)

iterator lambda(): int {.closure, sideEffect.} =
  let f = proc (): int =
    var s = 0
    for y in phelper(): s += y
    s
  yield f()

iterator uninstantiated[T](a: T): T {.closure, sideEffect.} =
  echo work(3)
  yield a

proc main =
  for x in nested(): echo "nested ", x
  for x in lambda(): echo "lambda ", x
  echo "end"
main()
