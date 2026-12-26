# A call with no summary (through a proc value) can write what any pointer it
# is handed points to, even one only a local holds: CSE must not reuse `q[]`
# across `fp(q)`.

import std/syncio

proc wr(p: ptr int) = p[] = 0

proc mk(): ptr int {.noinline.} =
  result = cast[ptr int](alloc0(sizeof(int)))
  result[] = 5

proc h(fp: proc (p: ptr int) {.nimcall.}): int {.noinline.} =
  let q = mk()
  let a = q[]
  fp(q)
  result = a + q[]

echo h(wr)

# An intrinsic that writes ends the reuse of a load, too
# (planetis-m/nimony-bugs-llms#1461).
type V = object
  x, y: int

proc atomicWrite(p, q: ptr int): int {.noinline.} =
  let a = p[]
  atomicStoreN(q, 5, ATOMIC_RELAXED)
  result = a * 10 + p[]

proc zeroed(d: var V; q: V): int {.noinline.} =
  copyMemIns(d, q)
  let a = d.y
  zeroMemIns(d)
  result = a * 10 + d.y

var w = 8
var v = V(x: 7, y: 8)
echo atomicWrite(addr w, addr w), " ", zeroed(v, V(x: 4, y: 5))

# A pointer that a call returned, or wrote through an address, can name what a
# parameter names (planetis-m/nimony-bugs-llms#1400, planetis-m/nimony-bugs-llms#1270).
type
  O = object
    a, b: int
  Holder = object
    p: nil ptr O

var last {.threadvar.}: nil ptr O

proc mkO(): ptr O {.noinline.} =
  result = cast[ptr O](alloc0(sizeof(O)))
  result.a = 1
  result.b = 2

proc save(p: ptr O) {.noinline.} = last = p
proc current(): nil ptr O {.noinline.} = last
proc fetch(q: var (nil ptr O)) {.noinline.} = q = last
proc link(h: ptr Holder; q: ptr O) {.noinline.} = h.p = q

proc returned(p: ptr O): int {.noinline.} =
  let q = current()
  if q == nil: return 1
  let x = p.a * 3 + p.b
  q.a = 5
  result = p.a * 3 + p.b - x

proc fetched(): int {.noinline.} =
  let p = mkO()
  save p
  var q: nil ptr O = nil
  fetch q
  if q == nil: return 1
  let x = p.a * 3 + p.b
  q.a = 5
  result = p.a * 3 + p.b - x

proc linked(o: ptr O): int {.noinline.} =
  let p = mkO()
  var h = Holder(p: o)
  link(addr h, p)
  let q = h.p
  if q == nil: return 1
  let x = p.a * 3 + p.b
  q.a = 5
  result = p.a * 3 + p.b - x

proc aliases() =
  var o = O(a: 1, b: 2)
  last = addr o
  let r = returned(addr o)
  echo r, " ", fetched(), " ", linked(addr o)

aliases()
