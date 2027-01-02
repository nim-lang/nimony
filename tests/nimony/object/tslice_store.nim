# Object slicing: a derived object stored into a location of its base type
# writes the base part and nothing after it, whatever the location.
import std/syncio

type
  Base = object of RootObj
    a: int
  Mid = object of Base
    m: int
  Derived = object of Mid
    b: int
  Holder = object
    pre: int
    f: Base
    post: int
  Named = object of RootObj
    s: string
    n: int
  Tagged = object of Named
    t: string
  Huge = object of Base
    buf: array[2_000_000, int]

proc derived(i: int): Derived = Derived(a: i, m: 77, b: 78)

# --- module-level destinations
var d = derived(1)
var x: Base = d
echo x.a
x = Mid(a: 2, m: 77)
echo x.a
x = derived(3)
echo x.a
var ds = [derived(4), derived(5)]
var i = 1
x = ds[i]
echo x.a

var h = Holder(pre: 10, f: Base(a: 0), post: 11)
h.f = d
echo h.pre, " ", h.f.a, " ", h.post
var arr = [Base(a: 10), Base(a: 0), Base(a: 11)]
arr[i] = d
echo arr[0].a, " ", arr[1].a, " ", arr[2].a

var tv {.threadvar.}: Base
tv = d
echo tv.a

# bigger than the stack: must be copied from where it is
var huge: Huge
huge.a = 6
x = huge
echo x.a

# --- destinations inside a proc
proc viaPtr(p: ptr Base; v: Derived) = p[] = v
proc viaVar(p: var Base; v: Mid) = p = v

proc locals(k: int) =
  let v = derived(20)
  var lh = Holder(pre: 10, f: Base(a: 0), post: 11)
  lh.f = v
  echo lh.pre, " ", lh.f.a, " ", lh.post
  var la = [Base(a: 10), Base(a: 0), Base(a: 11)]
  la[k] = v
  echo la[0].a, " ", la[1].a, " ", la[2].a
  viaPtr(addr la[k], derived(21))
  viaVar(la[0], Mid(a: 22, m: 77))
  echo la[0].a, " ", la[1].a, " ", la[2].a
locals(1)

# --- a base with a field that is an aggregate itself
proc tagged(k: int): Tagged = Tagged(s: "s" & $k, n: k, t: "t" & $k)

proc strings() =
  var v = tagged(1)
  var n: Named = v
  v.s = "changed"
  echo n.s, " ", n.n, " ", v.s, " ", v.t
  n = tagged(2)
  echo n.s, " ", n.n
strings()

type
  Row = object of RootObj
    cells: array[2, int]
  LongRow = object of Row
    b: int
proc rows() =
  let v = LongRow(cells: [1, 2], b: 3)
  let r: Row = v
  echo r.cells[0], " ", r.cells[1]
rows()

var gs: Named = tagged(3)
echo gs.s, " ", gs.n

# --- an assigned `sink` parameter, which may live in registers
type
  One {.inheritable, pure.} = object
    a: int
  OneMore = object of One
    b: int
  Two {.inheritable, pure.} = object
    a, b: int
  TwoMore = object of Two
    c: int

proc oneMore(k: int): OneMore {.noinline.} = OneMore(a: k, b: 77)
proc twoMore(k: int): TwoMore {.noinline.} = TwoMore(a: k, b: k + 1, c: 77)

proc oneFromParam(x: sink One; g: int; v: OneMore): int {.noinline.} =
  x = v
  result = x.a * 100 + g
proc oneFromPtr(x: sink One; g: int; p: ptr OneMore): int {.noinline.} =
  x = p[]
  result = x.a * 100 + g
proc oneFromCall(x: sink One; g, k: int): int {.noinline.} =
  x = oneMore(k)
  result = x.a * 100 + g
proc twoFromParam(x: sink Two; g: int; v: TwoMore): int {.noinline.} =
  x = v
  result = x.a * 1000 + x.b * 100 + g
proc twoFromCall(x: sink Two; g, k: int): int {.noinline.} =
  x = twoMore(k)
  result = x.a * 1000 + x.b * 100 + g
proc twoFromConstr(x: sink Two; g: int): int {.noinline.} =
  x = TwoMore(a: x.b, b: x.a, c: 77)
  result = x.a * 1000 + x.b * 100 + g

var om = oneMore(4)
echo oneFromParam(One(a: 1), 9, oneMore(3)), " ",
     oneFromPtr(One(a: 1), 9, addr om), " ",
     oneFromCall(One(a: 1), 9, 5)
echo twoFromParam(Two(a: 1, b: 2), 9, twoMore(3)), " ",
     twoFromCall(Two(a: 1, b: 2), 9, 5), " ",
     twoFromConstr(Two(a: 1, b: 2), 9)
