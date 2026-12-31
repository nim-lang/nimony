# A `.passive` iterator that loops over a `.raises` `.closure` iterator: the
# loop's variable is the iterator's success value, and an error it raises
# reaches the passive iterator's `except`.
import std/syncio

iterator helper(): int {.closure, sideEffect, raises.} =
  yield 1
  yield 2

iterator failing(): int {.closure, sideEffect, raises.} =
  yield 1
  raise ValueError

iterator plain(): int {.passive, sideEffect, raises.} =
  for y in helper(): yield y

iterator catching(): int {.passive, sideEffect, raises.} =
  try:
    for y in failing(): yield y
  except:
    echo "caught"
  yield 99

proc main {.raises.} =
  for x in plain(): echo x
  for x in catching(): echo x

try: main()
except: echo "outer"
