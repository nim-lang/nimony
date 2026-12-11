# A `.passive` routine as a first-class closure value (issue #3316).
#
# The routine name is overloaded, so the argument reaches the matcher as a
# symbol choice and is narrowed to one overload. The narrowing emitted the
# chosen routine bare, losing the `toClosure` conversion: the closure slot
# then held the coroutine init wrapper instead of an env-taking thunk. The
# same applied to an annotated `let`.
#
# The last cases keep the neighbouring paths honest: a type alias formal, a
# template that re-sems an `untyped` argument, a generic passive instance and
# an overloaded passive iterator (which is not a closure and must not be
# wrapped).

import std / syncio

func step(x: int): int {.passive.} = x + 1
func step(x: string): int {.passive.} = x.len

proc take(a: proc (x: int): int {.passive, closure.}): int = a(3)

func chain(a: proc (x: int): int {.passive, closure.}):
           proc (x: int): int {.passive, closure.} =
  result = proc (x: int): int {.passive, closure.} =
    result = a(x)

let g: proc (x: int): int {.passive, closure.} = step
echo take(step)
echo g(3)
let f = chain(step)
echo f(3)

type Cb = proc (x: int): int {.passive, closure.}
proc takeAlias(a: Cb): int = a(3)
echo takeAlias(step)

template forward(x: untyped): untyped = take(x)
echo forward(step)

proc stepG[T](x: T): T {.passive.} = x
echo take(stepG[int])

iterator countup(a, b: int): int {.passive.} =
  var i = a
  while i <= b:
    yield i
    inc i
iterator countup(a: string): int {.passive.} = discard
func consume(g: iterator(a, b: int): int {.passive.}): int =
  result = 0
  for v in g(1, 3):
    result = result + v
echo consume(countup)
