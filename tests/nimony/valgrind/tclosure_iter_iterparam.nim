# A `.closure` iterator type in a `.closure` iterator's signature: as a
# parameter, nested in a parameter's tuple, and as the return type. Its values
# are the iterator-value tuple wherever the type is written.
import std/syncio

iterator gen(): int {.closure.} =
  yield 1
  yield 2

iterator outer(inner: iterator (): int {.closure.}): int {.closure.} =
  for x in inner(): yield x * 10

iterator outerTup(t: (int, iterator (): int {.closure.})): int {.closure.} =
  let k = t[0]
  let g = t[1]
  for x in g(): yield x * 10 + k

iterator outerRet(): (iterator (): int {.closure.}) {.closure.} =
  yield gen

proc main =
  for x in outer(gen): echo x
  for x in outerTup((3, gen)): echo x
  for g in outerRet():
    for x in g(): echo x
  let v = outer
  for x in v(gen): echo x
main()
