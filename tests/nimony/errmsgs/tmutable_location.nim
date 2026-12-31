# Only a mutable location can be written. The stores that are refused here would
# go into a copy, change something read-only, or have an effect in a `func`.
import std/tables

type
  Obj = object
    n: int
    f: set[char]
    s: seq[int]
  Node = ref object
    n: int
    f: set[char]
  Handle = object
    p: ptr int
    k: int
  Text = object
    c: cstring
  Tree = object
    n: int
    kids: seq[Tree]
  Span {.view.} = object
    data: openArray[int]
    tag: int
  Box = object
    s: seq[int]
  Num = object
    case
    of A: x: int
    of B: y: string

proc bump(x: var int) = x += 5
proc value(): int = 3
proc get(o: Obj): Obj = o
proc first(s: seq[int]): var int = s[0]
proc entry(key: string): var int = cast[ptr int](key.len)[]
proc ch(t: Text): var char = t.c[0]
proc kk(h: Handle): var int = h.k
proc mk(x: var int): Handle = Handle(p: addr x, k: 1)
proc lentObj(s: seq[Obj]): lent Obj = s[0]
proc same(s: Span): Span = s
proc tagsOf(n: Node): seq[tuple[k: int, v: Node]] = @[(k: 1, v: n)]
iterator items(b: Box): var int =
  for i in 0 ..< b.s.len: yield b.s[i]
iterator kks(h: Handle): var int = yield h.k
iterator vitems(s: seq[int]): var int = yield s[0]

proc copies(c: bool; s, t: var seq[int]; u, v: var Obj; a, b: var Tree;
            p, q: Text; x, y: var Box; d, e: var Table[string, int]) =
  first(if c: s else: t) = 5
  bump((if c: s else: t)[0])
  (if c: a else: b).kids[0].n = 5
  for z in items(if c: x else: y): z = 5
  (if c: d else: e).getOrQuit("k") = 5
  (if c: u else: v).f.incl 'a'
  entry(if c: "a" else: "b") = 5
  ch(if c: p else: q) = 'z'

proc results(x: var int; n: Node) =
  kk(Handle(p: addr x, k: 1)) = 5
  bump(kk(mk(x)))
  tagsOf(n)[0].k = 5

proc tuples(x, y: var int; o: Obj) =
  (get(o), 0)[0].n = 5
  inc (x, 0)[0]
  bump (get(o), 0)[1]
  (x, 1) = (3, 4)
  (value(), y) = (3, 4)

proc borrows(os: var seq[Obj]; r: var seq[int]) =
  lentObj(os).n = 5
  bump(lentObj(os).n)
  for z in os: z.n = 5
  let s = @[1]
  for z in s: (z, r[0]) = (5, 6)

proc views(a: var array[3, int]) =
  var s = Span(data: toOpenArray(a), tag: 1)
  same(s).tag = 5
  inc same(s).tag
  let v = same(s)
  v.tag = 5

proc readonly(p: set[char]; o: Obj) =
  let s = {'a'}
  s.incl 'b'
  p.excl 'b'
  o.f.incl 'b'
  let ss = @[@[1]]
  for row in ss:
    for z in vitems(row): z = 5
  for h in (if ss.len == 1: @[Handle(k: 1)] else: @[Handle(k: 2)]):
    for z in kks(h): z = 5
  let u = A(x: 1)
  case u
  of A(x): x = 5
  of B(y): discard

proc casts(x: var int) =
  cast[int](x) = 5

func effects(n: Node) =
  n.f.incl 'a'
