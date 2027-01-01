# Loop unswitching copies the loop with its locals renamed; a field named like
# one of those locals keeps its own name.

import std/syncio

type O = object
  b: int

func f(o: O; flag: bool; n: int): int =
  result = 0
  var i = 0
  while i < n:
    var b = o.b + i
    if flag:
      b = b + o.b
    result = result + b + O(b: b).b
    if flag:
      result = result + o.b
    i = i + 1

echo f(O(b: 3), true, 4)
echo f(O(b: 3), false, 4)

# The hoisted condition is canonicalized by replacing the loop's temps with
# their definitions; `o.b` must not be read as the temp `b`.
type P = object
  a, b: int

func g(o: P; n: int): int =
  result = 0
  var i = 0
  while true:
    let b = o.a * 3
    if o.b > 0:
      result = result + b
    else:
      result = result - 1
    i = i + 1
    if i >= n: return result

echo g(P(a: 2, b: 5), 4)
echo g(P(a: 2, b: -5), 4)

# A temp that a call in the loop writes is not defined by `b = x * 3` alone: the
# test keeps reading `b` (planetis-m/nimony-bugs-llms#1462).
var gb {.threadvar.}: int

proc setTo(p: ptr int; v: int) {.noinline.} = p[] = v
proc setG(v: int) {.noinline.} = gb = v

proc writtenLocal(n, x, y: int): int {.noinline.} =
  var b = 0
  var j = 0
  result = 0
  while j < n:
    b = x * 3
    setTo(addr b, y)
    if b < 50: result = result + 1
    j = j + 1

proc writtenGlobal(n, x, y: int): int {.noinline.} =
  var j = 0
  result = 0
  while j < n:
    gb = x * 3
    setG(y)
    if gb < 50: result = result + 1
    j = j + 1

echo writtenLocal(5, 7, 100), " ", writtenGlobal(5, 7, 100)

# So does a store through a pointer to the temp, and an atomic that writes it.
proc writtenByStore(n: int; p: ptr int): int {.noinline.} =
  result = 0
  for i in 0 ..< n:
    gb = n * 3
    p[] = i                         # `p` is `addr gb`
    if gb * 2 < 5: result += 1
    else: result += 100

proc writtenByAtomic(n: int): int {.noinline.} =
  var t = 0
  result = 0
  for i in 0 ..< n:
    t = n * 3
    atomicStoreN(addr t, i, ATOMIC_RELAXED)
    if t * 2 < 5: result += 1

echo writtenByStore(5, addr gb), " ", writtenByAtomic(5)
