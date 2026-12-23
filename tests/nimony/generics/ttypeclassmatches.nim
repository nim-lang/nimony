template foo*[T: proc](x: typedesc[T]) =
  discard

foo(proc (s: int))

import std/assertions

# `default(T)` for a type class constrained parameter waits for the instantiation
type
  Pair = tuple[a: int, b: string]
  Obj = object
    x: int
  Dist = distinct int

proc defTuple[T: tuple](): T = default(T)
proc defObject[T: object](): T = default(T)
proc defDistinct[T: distinct](x: T): T = default(T)

assert defTuple[Pair]().a == 0
assert defObject[Obj]().x == 0
assert int(defDistinct(Dist(3))) == 0
