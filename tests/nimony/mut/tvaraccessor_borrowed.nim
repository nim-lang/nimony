# A `var T` accessor can be called on whatever leads to a mutable location: the
# variable of a loop, a `lent` result, a returned view, a `ref` in a `let`.
import std/[syncio, tables]

type
  Handle = object
    p: ptr int
  Node = ref object
    n: int
    s: seq[int]
  Holder = object
    r: Node
  Owner = object
    h: Handle
  View {.view.} = object
    p: ptr int
  Viewer = object
    v: View
  Slice = object
    d: MutOpenArray[int]

var counter {.threadvar.}: int

proc at(h: Handle): var int = h.p[]
proc at(v: Viewer): var int = v.v.p[]
proc at(s: Slice; i: int): var int = s.d[i]
proc num(n: Node): var int = n.n
proc num(h: Holder): var int = h.r.n
proc whole(n: Node): Slice = Slice(d: toMutOpenArray(n.s))
proc viewer(x: var int): Viewer = Viewer(v: View(p: addr x))
proc handle(o: Owner): lent Handle = o.h
proc first(s: seq[Handle]): lent Handle = s[0]
proc count(): var int = (addr counter)[]
proc count(key: string): var int =
  discard key.len
  (addr counter)[]
proc bump(x: var int) = x += 5
iterator cells(h: Handle): var int = yield h.p[]

proc loops() =
  var x = 1
  var hs = @[Handle(p: addr x)]
  for h in hs:
    bump(at(h))
    inc at(h)
  echo x
  for i, h in pairs(hs): at(h) = i + 8
  echo x
  let ls = [Handle(p: addr x)]
  for h in ls: at(h) = 9
  echo x
  for z in cells(if x == 9: hs[0] else: ls[0]): z = 10
  echo x
  var t = initTable[string, Handle]()
  t["a"] = Handle(p: addr x)
  for k, h in pairs(t): at(h) = 11
  for h in values(t): at(h) += 1
  echo x
  let ns = @[Holder(r: Node(n: 1))]
  for h in ns: num(h) = 5
  echo ns[0].r.n

proc borrows() =
  var x = 1
  var hs = @[Handle(p: addr x)]
  at(first(hs)) = 5
  echo x
  var o = Owner(h: Handle(p: addr x))
  bump(at(handle(o)))
  echo x

proc views() =
  var x = 1
  at(viewer(x)) = 5
  let v = viewer(x)
  bump(at(v))
  echo x
  let n = Node(n: 1, s: @[1, 2])
  at(whole(n), 1) = 7
  bump(num(n))
  echo n.s[1], " ", n.n

proc words() =
  let ws = @["a", "b"]
  for w in ws: inc count(w)
  count() += 5
  echo count()

proc swaps() =
  var a = @[1, 2]
  var b = 3
  (a[0], b) = (b, a[0])
  echo a[0], " ", b
  let late: int
  if b == 1: late = 4 else: late = 5
  echo late

loops()
borrows()
views()
words()
swaps()
