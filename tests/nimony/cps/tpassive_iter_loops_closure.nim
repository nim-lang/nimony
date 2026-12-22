# A `.passive` iterator that loops over a `.closure` iterator: in its body,
# with a yield and a passive call inside the loop, and in a `finally` that
# runs when the loop over the passive iterator ends early or normally.
import std/syncio

iterator helper(): int {.closure, sideEffect.} =
  yield 100
  yield 200

proc work(x: int): int {.passive.} = x + 1

iterator plain(): int {.passive, sideEffect.} =
  for y in helper(): echo "plain ", y
  yield 1

iterator yielding(): int {.passive, sideEffect.} =
  for y in helper():
    yield work(y)
    if y == 100: echo "mid"
  yield 1

iterator closing(): int {.passive, sideEffect.} =
  try:
    yield 1
    yield 2
  finally:
    for y in helper(): echo "fin ", y

proc main =
  for x in plain(): echo x
  for x in yielding(): echo x
  for x in yielding():
    echo x
    break
  for x in closing():
    echo x
    break
  for x in closing(): echo x
  echo "end"
main()
