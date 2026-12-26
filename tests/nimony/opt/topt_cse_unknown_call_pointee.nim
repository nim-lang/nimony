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
