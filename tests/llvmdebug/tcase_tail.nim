# The field following a case belongs to the outer object, not the union (#3596).
import std/syncio

type Choice = object
  case active: bool
  of true: x: int
  of false: discard
  tail: int

proc make(n: int): Choice = Choice(active: true, x: n, tail: 9)

let item = make(7)
echo item.tail
