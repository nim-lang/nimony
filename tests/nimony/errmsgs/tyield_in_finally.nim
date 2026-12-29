# Closing an iterator runs its `finally`, and nobody is there to take a value.
iterator it(): int {.closure.} =
  try:
    yield 1
  finally:
    yield 2
for x in it(): discard x
