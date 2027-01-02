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

# The same when a called proc makes the store: a pointer that a callee wrote into
# a local, handed to the next callee, can name what a parameter names.
type
  Account = ref object
    id, balance: int

proc find(accts: seq[Account]; id: int; res: out Account) {.noinline.} =
  res = accts[0]
  for a in accts:
    if a.id == id: res = a

proc deposit(a: Account; n: int) {.noinline.} = a.balance += n

proc transfer(accts: seq[Account]; src: Account; toId, n: int): int {.noinline.} =
  var dst: Account
  find(accts, toId, dst)            # `dst` may be `src`
  let before = src.balance
  deposit(dst, n)
  result = src.balance - before

proc open(q: out ptr O) {.noinline.} = q = cast[ptr O](last)
proc advance(q: ptr O) {.noinline.} = q.a += 1

proc steps(p: ptr O): int {.noinline.} =
  var q: ptr O
  open q
  result = 0
  while p.a < p.b:                  # `p.a` is read again in every round
    advance q
    result += p.a
    if result > 50: break

proc calledStores() =
  let accts = @[Account(id: 1, balance: 10), Account(id: 2, balance: 20)]
  var o = O(a: 1, b: 5)
  last = addr o
  let n = steps(addr o)
  echo transfer(accts, accts[1], 2, 5), " ", n

calledStores()

# In a loop such an intrinsic keeps the load in the loop.
proc loopAtomic(p, q: ptr V; n: int): int {.noinline.} =
  result = 0
  for i in 0 ..< n:
    result += p.x
    atomicStoreN(addr q.x, i + 2, ATOMIC_RELAXED)

proc loopZeroed(p: ptr V; q: var V; n: int): int {.noinline.} =
  result = 0
  for i in 0 ..< n:
    result += p.x
    if i == 1: zeroMemIns(q)

proc loopWrites() =
  var a = V(x: 1, y: 2)
  let atomics = loopAtomic(addr a, addr a, 4)
  a.x = 5
  echo atomics, " ", loopZeroed(addr a, a, 4)

loopWrites()
