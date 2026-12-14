import std/assertions

type
  Ref = ref object
    id: int

  RefCustom = object
    id: ptr int

func `=dup`(x: RefCustom): RefCustom =
  # `id` is a not-nil `ptr int`, so `RefCustom()` has no value to give it.
  result = RefCustom(id: x.id)

proc inc(x: sink Ref) =
  inc x.id

proc inc(x: sink RefCustom) =
  inc x.id[]

proc foo =
  var x = Ref(id: 8)
  inc(x)
  inc(x)

  var id = 777
  var s = RefCustom(id: addr id)
  inc s
  inc s

foo()

proc foo2 =
  var x = Ref(id: 8)
  inc(x)
  assert x.id == 9
  inc(x)
  assert x.id == 10

  var id = 777
  var s = RefCustom(id: addr id)
  inc s
  assert s.id[] == 778
  inc s
  assert s.id[] == 779

foo2()

{.feature: "assumeSync".}
# the derived `=dup` of a type with a written `=copy` calls `=wasMoved` on
# `result` first, so the `=copy` sees the empty state and not zeroed bytes
type Fd = object
  fd: int
var closedFds: seq[int] = @[]
proc `=destroy`(x: Fd) =
  if x.fd != -1: closedFds.add x.fd
proc `=wasMoved`(x: var Fd) = x.fd = -1
proc `=copy`(d: var Fd; s: Fd) =
  if d.fd == s.fd: return
  `=destroy`(d)
  d.fd = s.fd + 100

proc dupFd =
  var a = Fd(fd: 3)
  var b = a
  assert closedFds.len == 0
  assert b.fd == 103
  assert a.fd == 3 # keeps `a` alive: the copy is a real `=dup`

dupFd()
assert closedFds == @[103, 3]

# only a field's type has a written `=wasMoved`: the derived one runs first
type FdBox = object
  f: Fd
proc `=copy`(d: var FdBox; s: FdBox) =
  d.f = s.f

proc dupFdBox =
  var a = FdBox(f: Fd(fd: 4))
  var b = a
  assert closedFds == @[103, 3]
  assert b.f.fd == 104
  assert a.f.fd == 4

dupFdBox()
assert closedFds == @[103, 3, 104, 4]
