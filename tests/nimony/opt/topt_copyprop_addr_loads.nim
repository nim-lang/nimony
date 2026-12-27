# The address `addr p.next[]` depends on the memory `p.next` holds, not only on
# `p`: it must not be computed again after `p.next` was assigned
# (planetis-m/nimony-bugs-llms#1389).

import std/syncio

type
  P = object
    next: ptr int
  N = ref object
    v: int
  H = ref object
    cur: N
  Q = object
    data: ptr UncheckedArray[ptr int]

proc stale(p: ptr P; other: ptr int): int {.noinline.} =
  let q = addr p.next[]
  p.next = other
  result = q[]

proc refField(h: H; other: N): int {.noinline.} =
  let q = addr h.cur.v
  h.cur = other
  result = q[]

proc relink(v: var int; p: ptr P; other: ptr int): int {.inline.} =
  p.next = other
  v = v + 10
  result = v

proc run(p: ptr P; other: ptr int): int {.noinline.} =
  result = relink(p.next[], p, other)

proc indexed(s: Q; other: ptr int): int {.noinline.} =
  let q = addr s.data[0][]
  s.data[0] = other
  result = q[]

var x = 2
var y = 3
var a = P(next: addr x)
echo stale(addr a, addr y)
let n = N(v: 2)
let h = H(cur: n)
echo refField(h, N(v: 3)), " ", n.v
a = P(next: addr x)
echo run(addr a, addr y), " ", x, " ", y
x = 2
var cells = [addr x]
echo indexed(Q(data: cast[ptr UncheckedArray[ptr int]](addr cells)), addr y)
