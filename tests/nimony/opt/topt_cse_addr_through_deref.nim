# `addr p[].f` addresses the pointee, not `p`'s own storage. Each case below
# miscompiles if the marking of an address is dropped.

import std/syncio

type O = object
  f: int

proc wr(p: ptr O) = p.f = 0

proc mk(): ptr O {.noinline.} =
  result = cast[ptr O](alloc0(sizeof(O)))
  result.f = 5

# The address of the pointee reaches a call with no summary.
proc viaAddr(fp: proc (p: ptr O) {.nimcall.}): int {.noinline.} =
  let q = mk()
  let a = q.f
  fp(addr q[])
  result = a + q.f

# The dereferenced pointer points at a local: `o` is still address-taken.
proc viaLocal(): int {.noinline.} =
  var o = O(f: 5)
  let p = addr o
  let q = addr p.f
  let a = o.f
  q[] = 0
  result = a + o.f

# No deref on the path: `addr o.m[0]` names `o`'s own storage.
type A = object
  m: array[2, array[2, int]]

proc viaArray(): int {.noinline.} =
  var o = A(m: [[0, 5], [0, 0]])
  let q = addr o.m[0]
  let a = o.m[0][1]
  q[][1] = 0
  result = a + o.m[0][1]

echo viaAddr(wr)
echo viaLocal()
echo viaArray()
