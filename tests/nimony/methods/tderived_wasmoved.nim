# The lifted `=wasMoved` of a derived object
# calls the base's one, so nothing is destroyed twice, and leaves the derived
# class's type header in place
import std/syncio
type
  B {.inheritable.} = object
    id: int
  D = object of B
    x: int
  E = object of D
    s: string
proc `=destroy`(x: B) =
  if x.id != 0: echo "destroy ", x.id
proc `=wasMoved`(x: var B) = x.id = 0
method who(x: B): string {.base.} = "B"
method who(x: D): string = "D"
method who(x: E): string = "E" & x.s
proc call(x: ptr B): string = who x[]
proc eat(x: sink D) = echo "eat ", x.x
proc moved(c: bool) =
  var d = D(id: 10, x: 1)
  if c: eat(ensureMove d)
  echo "end"
proc header =
  var e = E(id: 20, x: 2, s: "!")
  let p = cast[ptr B](addr e)
  echo call(p)
  `=wasMoved`(e)
  echo call(p), " ", e.id, " ", p[] of E
moved(true)
moved(false)
header()
