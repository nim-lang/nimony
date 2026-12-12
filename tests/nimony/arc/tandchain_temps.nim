# The right operand of a complex `and` / `or` in a value position creates
# temporaries with destructors; on the short-circuited path they are never
# created, so they must not be destroyed either (#3422 follow-up).
import std/syncio

var created {.threadvar.}: int
var destroyed {.threadvar.}: int

type
  Tok = object
    id: int

proc `=destroy`(t: Tok) =
  if t.id != 0: inc destroyed

proc `=wasMoved`(t: var Tok) = t.id = 0
proc `=copy`(dst: var Tok; src: Tok) {.error.}
proc `=dup`(src: Tok): Tok {.error.}

proc mk(id: int): Tok =
  inc created
  Tok(id: id)

proc f(x: int): bool = x > 0

proc andChain(a, b: int): bool =
  f(a) and f(b) and mk(1).id == 1 and mk(2).id == 2

proc orChain(a, b: int): bool =
  f(a) or f(b) or mk(3).id == 3 or mk(4).id == 4

proc main =
  for (a, b) in [(1, 1), (1, 0), (0, 1), (0, 0)]:
    echo andChain(a, b), " ", orChain(a, b)
  echo "created ", created, " destroyed ", destroyed

main()
