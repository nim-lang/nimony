# The value of `cell(g).v = g.c.v + 1` reads `g.c.v` as it was before the
# store. That the stored value is at most 3 says nothing about the new `g.c.v`.
import std/syncio
type
  Small = range[0..3]
  Cell = object
    v: Small
  Group = object
    items: seq[int]
    c: Cell
func cell(g: Group): var Cell = g.c
proc main(n: Small; d: array[3, int]) =
  var g = Group(items: @[1], c: Cell(v: n))
  if g.c.v < 3:
    cell(g).v = g.c.v + 1
    echo d[g.c.v]
main(2, [1, 2, 3])
