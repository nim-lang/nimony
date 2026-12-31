# The `var T` result of a routine is part of its first argument
# (doc/language.md, "Var return type"): `num(g) = v` writes `g.n`.
import std/syncio
type
  Group = object
    items: seq[int]
    n: int
func num(g: Group): var int = g.n
proc main(n: int; d: array[4, int]) =
  var g = Group(items: @[1], n: n)
  if g.n >= 0 and g.n < 4:
    num(g) = 100000000
    echo d[g.n]
main(2, [1, 2, 3, 4])
