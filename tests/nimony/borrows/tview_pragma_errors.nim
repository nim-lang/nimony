# A nominal type that holds a view by value must be marked `.view` (#3251).

type
  D = distinct openArray[int]
  O = object
    a: int
    v: openArray[int]
  G[T] = object
    v: openArray[T]
  Tup = object
    t: (int, openArray[int])
  Ok1 {.view.} = distinct openArray[int]
  Ok2 = object
    s: seq[int]
    p: ptr openArray[int]
  Ok3[T] = object
    x: T

# a use of the refused type reports nothing more
proc p(d: D): int = 1
var x = [1, 2]
discard p(D(x.toOpenArray(0, 1)))
