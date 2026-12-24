# A `pure` type has no type header, so its
# `=destroy` is called directly, wherever the object is stored
import std/syncio
type
  B {.inheritable, pure.} = object
    id: int
  W = object
    b: B
  C = object
    case k: bool
    of true: b: B
    of false: n: int
  R = ref object
    b: B
  G[T] = object
    v: T
proc `=destroy`(x: B) =
  if x.id != 0: echo "destroy ", x.id
proc `=wasMoved`(x: var B) = x.id = 0
proc mk(i: int): B = B(id: i)

proc field =
  var w = W(b: mk(1))
  echo w.b.id
  w.b = mk(2)
  let g = G[B](v: mk(3))
  echo g.v.id
proc branch =
  var c = C(k: true, b: mk(4))
  c = C(k: false, n: 5)
  echo c.n
proc containers =
  let r = R(b: mk(6))
  let g = G[W](v: W(b: mk(7)))
  let a = [mk(8), mk(9)]
  let t = (mk(10), 0)
  var s = @[mk(11)]
  s.add mk(12)
  echo r.b.id, g.v.b.id, a[1].id, t[0].id, s.len
proc explicit(w: var W; p: ptr B) =
  `=destroy`(w.b)
  `=wasMoved`(w.b)
  `=destroy`(p[])
  `=wasMoved`(p[])
proc run =
  field()
  branch()
  containers()
  var w = W(b: mk(13))
  var b = mk(14)
  explicit w, addr b
  echo "end"
run()
