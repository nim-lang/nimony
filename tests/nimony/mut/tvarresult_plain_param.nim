# issue #3482: a `var T` result must be derived from the first parameter; a
# plain value (no `ptr`, `ref`, `seq`, `string`, view in it) cannot be
# borrowed from, so the signature itself is an error.
{.feature: "assumeSync".}
type
  O = object
    a: int
  D = distinct int
  E = enum e1, e2
  P = object
    items: seq[int]

var store = P(items: @[1, 2, 3])

proc forward(x: int): var int = x
proc fwo(x: O): var int = x.a
proc fwd(x: D): var int =
  let p = addr store
  result = p.items[0]
proc fwe(x: E): var int =
  let p = addr store
  result = p.items[0]
proc fwt(x: (int, float)): var int =
  let p = addr store
  result = p.items[0]
