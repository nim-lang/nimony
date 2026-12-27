# A variable's own field seen as its base is at a fixed address.
import std/assertions
type
  B = object of RootObj
    x: int
  D = object of B

proc grow(s: var seq[D]; d: var D): int =
  s.add d
  d.x = 7
  result = 21

var s = @[D(x: 1)]
var d = D(x: 2)
B(d).x = grow(s, d)
assert d.x == 21
