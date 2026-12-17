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

# discarding a `var T`/`lent T` result must not copy (`=dup`) the referenced
# location, must not keep the argument borrowed, and must work for raising calls
type
  DiscObj = object
    data: seq[int]
    dups: ptr int
  DiscData = ref object
    x: int
  DiscInput = object
    s: string
  DiscBuilder = object
    n: int
    data: DiscData
    input: DiscInput
    names: seq[string]
  DiscError = ref object of Exception

proc `=dup`(x: DiscObj): DiscObj =
  inc x.dups[]
  result = DiscObj(data: x.data, dups: x.dups)

proc push(b: var DiscObj; x: int): var DiscObj {.discardable.} =
  b.data.add x
  b

proc pushTwice(b: var DiscObj; x: int): var DiscObj {.discardable.} =
  discard b.push(x)
  b.push(x)
  b

proc beginNode(b: var DiscBuilder): var DiscBuilder {.discardable.} =
  inc b.n
  b

proc maybeFail(b: var DiscBuilder; fail: bool): var DiscBuilder {.discardable, raises: DiscError.} =
  if fail: raise DiscError()
  inc b.n
  b

proc firstName(b: DiscBuilder): lent string =
  b.names[0]

proc discardVarResult =
  var dups = 0
  var o = DiscObj(data: @[], dups: addr dups)
  discard o.push(1)
  o.push(2)
  o.pushTwice(3)
  assert o.data.len == 4
  assert dups == 0

  var b = DiscBuilder(data: DiscData(x: 1), input: DiscInput(s: "a"), names: @["a"])
  discard b.beginNode()
  b.n = b.n + 10 # the discarded result does not keep `b` borrowed
  discard b.beginNode()
  try:
    discard b.maybeFail(false)
    discard b.maybeFail(true)
  except:
    inc b.n
  discard b.firstName()
  let d = b.data
  let input = b.input
  let names = b.names
  assert b.n == 14
  assert d.x == 1 and input.s == "a" and names.len == 1

discardVarResult()
