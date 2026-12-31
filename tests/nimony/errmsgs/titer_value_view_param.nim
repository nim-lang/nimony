# The parameter holds the view inside a tuple, and the iterator is a literal.
proc make(): iterator (b: (int, openArray[int])): int {.closure.} =
  result = iterator (b: (int, openArray[int])): int {.closure.} =
    yield b[1].len
discard make()
