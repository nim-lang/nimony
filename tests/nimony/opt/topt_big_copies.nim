## Copies of big objects are loops on the native back end, not a load and a store
## per word (nimony-bugs-llms#1479): assignments, results and constructor fields.
## The loop advances the registers that hold the two addresses, so those and all
## other values must survive it.

import std / syncio

type
  Big = object
    a: array[200, int]
  Odd = object            # not a multiple of the word size
    a: array[1027, uint8]
  AtLimit = object        # still straight-line code
    a: array[16, int]
  Above = object
    a: array[17, int]
  Base = object of RootObj
    a: array[40, int]
  Derived = object of Base
    b: array[40, int32]
  Outer = object
    before: int
    big: Big
    after: int
  Kind = enum kSmall, kBig
  Variant = object
    case k: Kind
    of kSmall: s: int8
    of kBig: b: array[50, int]
  Node = ref object
    big: Big

proc fill(b: var Big; start: int) =
  for i in 0 ..< 200: b.a[i] = start + i

proc check(b: Big; start: int): bool =
  result = true
  for i in 0 ..< 200:
    if b.a[i] != start + i: result = false

proc copyParam(dst: var Big; src: Big) {.noinline.} =
  dst = src

proc live(dst: var Big; src: Big; a, b, c, d, e, f: int; x, y: float): int {.noinline.} =
  ## Parameters and locals live across the copy, floats included.
  let p = a * b + c
  let q = x * y
  dst = src
  result = p + d * e + f + int(q) + a + b + int(x)

proc local(src: Big; i: int): int {.noinline.} =
  var x = src
  x.a[i] = 9
  result = x.a[i] + x.a[199] + src.a[i]

proc elements(arr: var array[3, Big]; i, j: int) {.noinline.} =
  arr[i] = arr[j]

proc inLoop(src: Big; n: int): int {.noinline.} =
  result = 0
  var x = default(Big)
  for i in 0 ..< n:
    x = src
    x.a[i] = x.a[i] + i
    result = result + x.a[i]

proc selfAssign(b: var Big) {.noinline.} =
  b = b

proc viaRef(n, m: Node) {.noinline.} =
  n.big = m.big

proc returned(src: Big): Big {.noinline.} =
  result = src

proc returnedParam(src: Big): Big {.noinline.} =
  return src

proc returnedField(o: Outer): Big {.noinline.} =
  return o.big

proc returnedEither(a, b: Big; first: bool): Big {.noinline.} =
  if first: return a
  result = b
  result.a[0] = result.a[0] + 1

proc construct(src: Big; x: int): Outer {.noinline.} =
  result = Outer(before: x, big: src, after: x + 1)

proc constructInto(o: var Outer; src: Big; x: int) {.noinline.} =
  o = Outer(before: x, big: src, after: src.a[1])

proc constructArr(a, b: Big): array[2, Big] {.noinline.} =
  result = [a, b]

proc twice(d1, d2: var Big; s1, s2: Big; a, b, c: int): int {.noinline.} =
  ## The address registers are used again after each copy.
  d1 = s1
  d2 = s2
  d1.a[a] = d2.a[b] + s1.a[c]
  d2 = d1
  result = d1.a[a] + d2.a[a] + s2.a[c]

proc rebuild(o: var Outer) {.noinline.} =
  ## Reads what it overwrites.
  o = Outer(before: o.after, big: o.big, after: o.before)

var g1, g2: Big
var tv {.threadvar.}: Big

proc main() =
  var a = default(Big)
  var b = default(Big)
  fill a, 100
  copyParam b, a
  echo check(b, 100)
  fill b, 5
  echo live(a, b, 1, 2, 3, 4, 5, 6, 1.5, 4.0), " ", check(a, 5)
  echo local(a, 7)

  var arr = default(array[3, Big])
  fill arr[2], 40
  elements arr, 0, 2
  echo check(arr[0], 40), " ", arr[1].a[0]
  echo inLoop(a, 10)
  selfAssign a
  echo check(a, 5)

  var o = Outer(before: 1, big: default(Big), after: 2)
  o.big = a
  echo o.before, " ", check(o.big, 5), " ", o.after
  var o2 = o
  o2.big.a[0] = 0
  echo o2.before, " ", o2.after, " ", check(o.big, 5), " ", check(o2.big, 5)

  let n = Node(big: default(Big))
  let m = Node(big: a)
  viaRef n, m
  echo check(n.big, 5)
  echo check(returned(a), 5)

  echo check(returnedParam(a), 5), " ", check(returnedField(o), 5)
  fill b, 300
  echo check(returnedEither(a, b, true), 5), " ", returnedEither(a, b, false).a[0]
  let c1 = construct(a, 21)
  echo c1.before, " ", check(c1.big, 5), " ", c1.after
  constructInto o2, b, 31
  echo o2.before, " ", check(o2.big, 300), " ", o2.after
  let c2 = constructArr(a, b)
  echo check(c2[0], 5), " ", check(c2[1], 300)
  var t1 = default(Big)
  var t2 = default(Big)
  echo twice(t1, t2, a, b, 3, 4, 5), " ", t1.a[199], " ", t2.a[2]
  rebuild o2
  echo o2.before, " ", check(o2.big, 300), " ", o2.after

  var odd = default(Odd)
  for i in 0 ..< 1027: odd.a[i] = uint8(i and 127)
  var odd2 = default(array[2, Odd])
  odd2[0] = odd
  echo odd2[0].a[1026], " ", odd2[0].a[1024], " ", odd2[1].a[0]

  var l = default(AtLimit)
  l.a[15] = 3
  let l2 = l
  var h = default(Above)
  h.a[16] = 4
  let h2 = h
  echo l2.a[15], " ", h2.a[16]

  var d = default(Derived)
  d.a[39] = 11
  d.b[39] = 12'i32
  let d2 = d
  echo d2.a[39], " ", d2.b[39]

  var v = Variant(k: kBig, b: default(array[50, int]))
  v.b[49] = 13
  let v2 = v
  echo v2.b[49]

proc globals() {.noinline.} =
  fill tv, 60
  var x = tv
  x.a[0] = 0
  echo check(tv, 60), " ", check(x, 60)

main()
fill g1, 70
g2 = g1
echo check(g2, 70)
tv = g2
echo check(tv, 70)
g1 = tv
echo check(g1, 70)
globals()
