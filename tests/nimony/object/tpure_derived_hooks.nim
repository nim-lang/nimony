# The lifted `=wasMoved` of an object derived
# from a `pure` type calls the base's one
import std/syncio
type
  B {.inheritable, pure.} = object
    id: int
  D = object of B
    x: int
  E = object of D
  G[T] {.inheritable, pure.} = object
    id: int
    v: T
  GD[T] = object of G[T]
    w: T
proc `=destroy`(x: B) =
  if x.id != 0: echo "destroy ", x.id
proc `=wasMoved`(x: var B) = x.id = 0
proc `=destroy`[T](x: G[T]) =
  if x.id != 0: echo "destroy G ", x.id
proc `=wasMoved`[T](x: var G[T]) = x.id = 0
proc eat[T](x: sink T) = echo "eat"

proc local =
  var d = D(id: 5, x: 6)
  echo d.x
proc moved(c: bool) =
  var d = D(id: 10, x: 1)
  var e = E(id: 11, x: 2)
  var g = GD[string](id: 12, v: "v", w: "w")
  if c:
    eat(ensureMove d)
    eat(ensureMove e)
    eat(ensureMove g)
  echo "end"
proc explicit =
  var e = E(id: 20)
  `=wasMoved`(e)
  echo e.id
proc elements =
  var s = @[E(id: 30)]
  s.add E(id: 31)
  echo s.len
local()
moved(true)
moved(false)
explicit()
elements()
