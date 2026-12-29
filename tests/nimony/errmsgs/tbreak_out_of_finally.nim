# A jump out of the `finally` would keep a closed iterator from returning.
iterator it(): int {.passive.} =
  while true:
    try:
      yield 1
    finally:
      break
for x in it(): discard x
