import std/assertions

type
  TextBox = object
    id: int
    text: string
  NestedBox = object
    inner: TextBox
  Hooked = object
    value: int
  HookedBox = object
    inner: Hooked
  Res = object
    freed: nil ptr int
  ResBox = object
    id: int
    res: Res
  Plain = object of RootObj
    x: int
  PlainDerived = object of Plain
    s: string

func `=copy`(dest: var Hooked; src: Hooked) =
  dest.value = src.value + 1

func `=sink`(dest: var Hooked; src: Hooked) =
  dest.value = src.value + 2

func checkObjects() =
  let src = TextBox(id: 42, text: "a string long enough to require heap storage")
  var dest = TextBox(id: 1, text: "old")
  `=copy`(dest, src)
  assert dest.id == 42
  assert dest.text == src.text
  assert src.text.len > 0

  let nested = NestedBox(inner: src)
  var copied = NestedBox(inner: TextBox(id: 0, text: ""))
  `=copy`(copied, nested)
  assert copied.inner.id == 42
  assert copied.inner.text == nested.inner.text

func checkArrays() =
  let src = ["a string long enough to require heap storage", "second"]
  var dest = ["old", "contents"]
  `=copy`(dest, src)
  assert dest[0] == src[0]
  assert dest[1] == src[1]
  assert src[0].len > 0

func checkTuples() =
  let src = (42, "a string long enough to require heap storage")
  var dest = (1, "old")
  `=copy`(dest, src)
  assert dest[0] == 42
  assert dest[1] == src[1]
  assert src[1].len > 0

func checkCustomHooks() =
  let src = HookedBox(inner: Hooked(value: 10))
  var dest = HookedBox(inner: Hooked(value: 0))
  `=copy`(dest, src)
  assert dest.inner.value == 11
  assert src.inner.value == 10

  var moved = HookedBox(inner: Hooked(value: 20))
  `=sink`(dest, moved)
  `=wasMoved`(moved)
  assert dest.inner.value == 22

func checkPlainParent() =
  let src = PlainDerived(x: 42, s: "a string long enough to require heap storage")
  var dest = PlainDerived(x: 1, s: "old")
  `=copy`(dest, src)
  assert dest.x == 42 and dest.s == src.s
  var moved = PlainDerived(x: 43, s: "moved")
  `=sink`(dest, moved)
  `=wasMoved`(moved)
  assert dest.x == 43 and dest.s == "moved"

proc `=destroy`(x: Res) =
  let p = x.freed
  if p != nil: inc p[]

func `=wasMoved`(x: var Res) = x.freed = nil

func checkSinkDestroysDest() =
  # no `=sink` is provided: it is `=destroy(dest)` plus `copyMem`
  var freed = 0
  var a = Res(freed: addr freed)
  var b = Res(freed: nil)
  `=sink`(a, b)
  `=wasMoved`(b)
  assert freed == 1
  var x = ResBox(id: 1, res: Res(freed: addr freed))
  var y = ResBox(id: 2, res: Res(freed: nil))
  `=sink`(x, y)
  `=wasMoved`(y)
  assert freed == 2
  assert x.id == 2

checkObjects()
checkPlainParent()
checkArrays()
checkTuples()
checkCustomHooks()
checkSinkDestroysDest()
