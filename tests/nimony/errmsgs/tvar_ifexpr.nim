# An `if`/`case`/`try`/`block` expression is a value, not a location: neither it
# nor a part of it can be passed to a `var` parameter or assigned to.

proc bump(x: var int) =
  inc x

proc main(c: bool; k: int) =
  var a = 0
  var b = 0
  bump(if c: a else: b)
  bump(case k
       of 0: a
       else: b)

main(true, 0)

type
  Cell = object
    n: int
    s: seq[int]
  Grid = object
    a, b: Cell
  View {.view.} = object
    p: ptr int
    k: int

proc left(g: var Grid): var Cell = g.a
proc right(g: var Grid): var Cell = g.b
proc viewOf(x: var int): View = View(p: addr x, k: 0)

proc stores(c: bool) =
  var a = Cell(n: 1, s: @[1])
  var b = Cell(n: 2, s: @[2])
  var g = Grid(a: a, b: b)
  var x = 1
  var y = 2
  (block: x) = 5
  (if c: a else: b).n = 5
  (case c
   of true: left(g)
   of false: right(g)).n = 5
  (try: x except: y) = 5
  (discard 0; (if c: a else: b)).n = 5
  inc (if c: g.a.n else: g.b.n), 5
  (if c: x else: y) += 5
  bump((if c: a else: b).n)
  (if c: a else: b).s.add 5
  # a view is written through, not into:
  (if c: viewOf(x) else: viewOf(y)).k = 5
  (if c: viewOf(x) else: viewOf(y)) = viewOf(x)

stores(true)
