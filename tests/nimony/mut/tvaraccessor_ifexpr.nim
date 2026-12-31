# planetis-m/nimony-bugs-llms#703: an `if`/`case`/`try`/`block` expression is a
# value, but a write through a `ptr`, `ref`, view or `var` field in it reaches
# its target.
import std/syncio

type
  Node = ref object
    n: int
  Handle = object
    p: ptr int
  View {.view.} = object
    p: ptr int

proc num(b: Node): var int = b.n
proc at(h: Handle): var int = h.p[]
proc at(v: View): var int = v.p[]
proc viewOf(x: var int): View = View(p: addr x)
proc pair(a, b: var int): tuple[x: var int, y: int] = (a, b)
proc bump(x: var int) = x += 1

proc refs(c: bool) =
  var r = Node(n: 1)
  var q = Node(n: 2)
  (if c: r else: q).n = 10
  num(if c: r else: q) += 1
  bump(num(if c: r else: q))
  bump(num(block: q))
  let d = r
  bump(num(d))
  echo r.n, " ", q.n

proc handles(c: bool) =
  var x = 1
  var y = 2
  var h = Handle(p: addr x)
  var g = Handle(p: addr y)
  at(if c: h else: g) = 10
  bump(at(case c
          of true: h
          of false: g))
  bump(at(try: g except: h))
  (if c: addr x else: addr y)[] += 1
  echo x, " ", y

proc views(c: bool) =
  var x = 1
  var y = 2
  at(if c: viewOf(x) else: viewOf(y)) = 10
  let v = if c: viewOf(x) else: viewOf(y)
  bump(at(v))
  let w = block:
    let inner = viewOf(y)
    inner
  at(w) = 20
  echo x, " ", y

proc varFields(c: bool) =
  var x = 1
  var y = 2
  (if c: pair(x, y) else: pair(y, x)).x = 10
  echo x, " ", y

refs(true)
handles(true)
views(true)
varFields(true)
