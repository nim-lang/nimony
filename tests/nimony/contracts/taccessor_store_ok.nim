# The value is computed before the store: `g.p < 3` still holds for it and
# proves that `g.p + 1` stays in range.
import std/syncio
type
  Small = range[0..3]
  Group = object
    items: seq[int]
    p: Small
func pos(g: Group): var Small = g.p
proc main(n: Small) =
  var g = Group(items: @[1], p: n)
  if g.p < 3:
    pos(g) = g.p + 1
  if g.p < 3:
    inc pos(g)
  echo g.p
main(1)
