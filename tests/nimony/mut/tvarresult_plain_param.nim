# issue #3482: a `var T` result must be derived from the first parameter; a
# plain value (no `ptr`, `ref`, `seq`, `string`, view in it) cannot be
# borrowed from, so the signature itself is an error, whatever the body does.
{.feature: "assumeSync".}
type
  O = object
    a: array[1, int]
  D = distinct array[1, int]
  E = enum e1, e2
  P = object
    items: seq[int]

var store = P(items: @[1, 2, 3])

proc forward(x: int): var int = x
proc direct(a: array[1, int]): var int = a[0]
proc atField(o: O): var int = o.a[0]
proc atTuple(t: (array[1, int], int)): var int = t[0][0]
proc atDistinct(d: D): var int = array[1, int](d)[0]
proc directInt(i: int): var int = (addr i)[]
proc fwe(x: E): var int =
  let p = addr store
  result = p.items[0]
proc generic[T](x: T): var T = x

var vi = 1
generic(vi) = 10
