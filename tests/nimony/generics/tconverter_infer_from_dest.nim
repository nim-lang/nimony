import std/assertions

type Box[N: static[int]] = object
  value: int

converter toBox[N: static[int]](x: int): Box[N] =
  Box[N](value: x)

let a: Box[17] = 3
assert a.value == 3

type
  Meters = object
  Tagged[T, Tag] = object
    v: T

converter toTagged[T, Tag](x: T): Tagged[T, Tag] =
  Tagged[T, Tag](v: x)

let t: Tagged[int, Meters] = 5
assert t.v == 5

proc takesBox(b: Box[4]): int = b.value
assert takesBox(9) == 9
