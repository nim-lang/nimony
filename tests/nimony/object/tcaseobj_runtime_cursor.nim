# A constructor with a run-time case selector borrows the value of a `.cursor`
# field, like one with a constant selector: no copy, and only the owner
# destroys it. The field `own` beside it still takes ownership.
import std/syncio

type
  Res = object
    id: int

proc `=destroy`(r: Res) =
  if r.id != 0: echo "  destroy ", r.id
proc `=wasMoved`(r: var Res) = r.id = 0
proc `=copy`(d: var Res; s: Res) =
  echo "  copy ", s.id
  d.id = s.id
proc `=dup`(s: Res): Res =
  echo "  dup ", s.id
  Res(id: s.id)

type
  Base = object of RootObj
    d {.cursor.}: Res
  Obj = object of Base
    case k: bool
    of true: a: int
    of false: discard
    own: Res
  Gen[T] = object
    case k: bool
    of true: a: int
    of false: discard
    d {.cursor.}: T
  Node = ref object
    case k: bool
    of true: a: int
    of false: discard
    d {.cursor.}: Res

proc mk(id: int): Res {.noinline.} = Res(id: id)

proc param(r, s: Res; k: bool) {.noinline.} =
  let o = Obj(k: k, d: r, own: s)
  echo "param ", o.d.id, " ", o.own.id

proc temporary(k: bool) {.noinline.} =
  let o = Obj(k: k, d: mk(3))
  echo "temporary ", o.d.id

proc generic[T](r: T; k: bool): Gen[T] {.noinline.} =
  result = Gen[T](k: k, d: r)

proc viaRef(r: Res; k: bool) {.noinline.} =
  let o = Node(k: k, d: r)
  echo "ref ", o.d.id

proc main =
  let r = mk(1)
  let s = mk(2)
  param(r, s, true)
  temporary(false)
  echo "generic ", generic(r, true).d.id
  viaRef(r, false)
  echo "end"
main()
