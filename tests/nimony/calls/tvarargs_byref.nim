import std/syncio

# Parameters after a `varargs[T]` slot are passed as after any other parameter.

type
  Big = object
    a: array[20, int]
  Base = object of RootObj
    v: int
  Derived = object of Base
    w: int
  Res = object
    name: string
  C = ref object of RootObj

proc `=wasMoved`(x: var Res) = x.name = ""
proc `=destroy`(x: Res) =
  if x.name.len > 0: echo "destroy ", x.name

proc setVar(xs: varargs[int]; y: var int) = y = xs.len * 10
proc setOut(xs: varargs[int]; y: out int) = y = xs.len
proc big(xs: varargs[int]; b: Big): int = xs.len + b.a[3]
proc base(xs: varargs[int]; b: Base): int = xs.len + b.v
proc view(xs: varargs[int]; b: openArray[int]): int = xs.len * 10 + b.len
proc consume(xs: varargs[string]; r: sink Res) = echo r.name, " ", xs.len
proc mixed(xs: varargs[int]; s: sink seq[int]; t: var string; y: int): int =
  t.add "x"
  s.len + xs.len + y
proc generic[T](xs: varargs[T]; y: var T) = y = xs[0]
method m(c: C; xs: varargs[int]; y: var int) {.base.} = y = xs.len
iterator each(xs: varargs[int]; sum: var int): int =
  for x in xs:
    sum += x
    yield x

proc values() =
  var z = 0
  setVar(1, 2, z)
  echo z
  setVar(z)
  echo z
  var o: int
  setOut(1, 2, 3, o)
  echo o
  var b = Big()
  b.a[3] = 7
  echo big(1, 2, b)
  echo base(1, Base(v: 3)), " ", base(1, 2, Derived(v: 5, w: 1))
  echo view(1, 2, [1, 2, 3])
  generic(7, 8, z)
  echo z
  C().m(1, 2, 3, z)
  echo z
  let p = setVar
  p(1, z)
  echo z
  z = 0
  for x in each(1, 2, z): echo x, " ", z
  var t = ""
  let q = @[1, 2]
  echo mixed(1, 2, 3, q, t, 5), " ", t, " ", q.len

proc owners() =
  # each object is destroyed once
  var moved = Res(name: "moved")
  consume("a", "b", moved)
  let kept = Res(name: "kept")
  consume(kept)
  echo "still ", kept.name

values()
owners()
