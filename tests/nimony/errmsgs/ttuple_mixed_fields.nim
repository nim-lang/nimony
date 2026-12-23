block:
  let value = (first: 1, 2)
  discard value

block:
  let value = (first: 1, second: 2, 3)
  discard value

block:
  let value = (outer: (inner: 1, 2))
  discard value

# `tuple` or `distinct` alone is a type class, which has no default value (llms#544).
let d = default(tuple)
let e = default(distinct)

# A type is a tuple field only in a tuple of types alone (llms#808, llms#466).
discard (int, 1)
discard sizeof((a: int, b: float))
