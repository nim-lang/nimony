# Induction variables, by target (`--cpu`, `Target.scaledIndex`):
#
# * x86/ARM address `a[i]` in one operand, so a loop whose counter only indexes
#   and tests COUNTS TO ZERO: `j = i - n`, `a[i]` becomes `(pat q j)` with
#   `q = addr a[n]`, the test `(op j 0)`. Any other loop is left alone.
# * Everything else (RISC-V, ...) walks a pointer per array instead.
#
# Each loop below hits one side of the rule on x86/ARM:
#
# * the counter only indexes (`<`, `<=`, `!=` tests, two arrays, start ≠ 0);
# * the counter is read after the loop, or in the body as a value — untouched;
# * a zero-trip loop — the guard is false, nothing hoisted runs.

import std/syncio

func ltSum(k: int): int {.noinline.} =
  var arr = default(array[100, int])
  for i in 0..<100:
    arr[i] = i * k                   # counter read as a value: stays
  result = 0
  for i in 0..<100:
    result += arr[i]                 # only indexes: counter removed

func leSum(k: int): int {.noinline.} =
  var arr = default(array[50, int])
  for i in 0..49:
    arr[i] = k
  result = 0
  for i in 0..49:                    # `le` test
    result += arr[i]

func neqSum(k: int): int {.noinline.} =
  var arr = default(array[20, int])
  var i = 0
  while i != 20:
    arr[i] = k
    inc i
  result = 0
  var j = 5
  while j != 20:                     # `neq` test, start at 5
    result += arr[j]
    inc j

func twoArrays(k: int): int {.noinline.} =
  var a = default(array[30, int])
  var b = default(array[30, int])
  for i in 0..<30:
    a[i] = k + i
  for i in 0..<30:
    b[i] = a[i] * 2                  # both accesses through pointers
  result = 0
  for i in 0..<30:
    result += b[i]

func usedAfter(k: int): int {.noinline.} =
  var arr = default(array[10, int])
  var i = 0
  while i < 10:
    arr[i] = k
    inc i
  result = i + arr[9]                # the counter's final value is read

func zeroTrip(k: int): int {.noinline.} =
  var arr = default(array[10, int])
  result = k
  var i = 10
  while i < 10:
    result += arr[i]
    inc i

echo ltSum(3), " ", leSum(2), " ", neqSum(4), " ", twoArrays(1), " ",
  usedAfter(7), " ", zeroTrip(5)

# `j = i - bound` wraps when the bounds are far apart: the loops must still run
# until the break (`lt`: bound near high(int); `le`: start low(int)).
proc ltWrap(p: ptr UncheckedArray[int]; lo, hi: int) {.noinline.} =
  for i in lo ..< hi:
    if p[i] == 0: break
    p[i] = 7

proc leWrap(a: ptr UncheckedArray[int]; lo, hi: int): int {.noinline.} =
  result = 0
  for i in lo..hi:
    if a[i] == 42: break
    result = result + a[i]

proc wrapping =
  var a = [1, 1, 1, 1, 1, 1, 1, 1, 1, 0, 1, 1]
  ltWrap(cast[ptr UncheckedArray[int]](addr a[5]), -5, high(int) - 2)
  var s = ""
  for x in a: s.add $x & " "
  echo s
  var b = [1, 1, 1, 1, 1, 1, 1, 1, 1, 0, 1, 1]
  ltWrap(cast[ptr UncheckedArray[int]](addr b[5]), -5, 3)   # no wrap: the neighbour
  s = ""
  for x in b: s.add $x & " "
  echo s
  var buf = [1, 2, 4, 42, 8, 16, 32, 64]
  # `base[low(int)]` is `buf[0]`: the address arithmetic wraps on purpose
  let base = cast[ptr UncheckedArray[int]](cast[uint](addr buf[0]) - cast[uint](low(int)) * 8'u)
  echo leWrap(base, low(int), 5)

wrapping()

# The loop test reads `a[i]` after the increment, so after the pointer's step
# too: `result` is the index of the zero, not of the element before it.
proc findZero(a: ptr UncheckedArray[int32]): int {.noinline.} =
  result = 0
  while a[result] != 0'i32: inc result

proc marker =
  var a = [3'i32, 1, 2, 0, 9, 0]
  echo findZero(cast[ptr UncheckedArray[int32]](addr a[0]))

marker()

# A loop bound or a base that a store in the loop can change through a pointer is
# read again in every round (planetis-m/nimony-bugs-llms#943). So is a base
# behind a pointer to a variable that the loop assigns (planetis-m/nimony-bugs-llms#829).
type
  Arr = nil ptr UncheckedArray[int]
  Buf = object
    data: Arr

var bound {.threadvar.}: int
var g {.threadvar.}: Buf
var ip {.threadvar.}: nil ptr int
var gp {.threadvar.}: nil ptr Buf

proc globalBound(a: var array[8, int]) {.noinline.} =
  let p = cast[Arr](addr a)
  var i = 0
  while i < bound:
    p[i] = 7
    if ip != nil: ip[] = 4
    i = i + 1

proc globalBase(c: var array[8, int]) {.noinline.} =
  var k = 10
  for i in 0 ..< 6:
    g.data[i] = 7
    k = k - 1
    if k == 8 and gp != nil: gp.data = cast[Arr](addr c)

proc pointerBase(a, c: var array[8, int]) {.noinline.} =
  var b = Buf(data: cast[Arr](addr a))
  let p = addr b
  var k = 10
  for i in 0 ..< 6:
    p.data[i] = 7
    k = k - 1
    if k == 8: b.data = cast[Arr](addr c)

proc show(a: array[8, int]) =
  var r = ""
  for x in a: r.add $x
  echo r

proc takeAddresses() {.noinline.} =
  ip = addr bound
  gp = addr g

proc slots =
  takeAddresses()
  var a = default(array[8, int])
  bound = 8
  globalBound(a)
  show a
  a = default(array[8, int])
  var c = default(array[8, int])
  g.data = cast[Arr](addr a)
  globalBase(c)
  show a
  show c
  a = default(array[8, int])
  c = default(array[8, int])
  pointerBase(a, c)
  show a
  show c

slots()

# The same for a base in a local pointer whose address was taken, for an index
# offset in a global, and for a global that is the counter itself.
type
  Item = object
    a, b, c: int

var offset {.threadvar.}: int
var pos {.threadvar.}: int

proc localBase(p: ptr Arr; a: var array[8, int]; n: int): int {.noinline.} =
  var d = cast[Arr](addr a)
  let q = addr d
  var k = 10
  result = 0
  for i in 0 ..< n:
    result = result * 10 + d[i]
    k = k - 1
    if k == 8: q[] = p[]

proc globalOffset(d, w: Arr; n: int): int {.noinline.} =
  result = 0
  for i in 0 ..< n:
    result = result * 10 + d[i + offset]
    w[0] = 2                        # `w` is `addr offset`

proc globalCounter(d: ptr UncheckedArray[Item]; w: ptr int): int {.noinline.} =
  result = 0
  pos = 0
  while pos < 7:
    result = result * 10 + d[pos].b
    if result == 12: w[] = 3        # `w` is `addr pos`
    pos = pos + 1

proc rebound =
  var a: array[8, int] = [1, 2, 3, 4, 5, 6, 7, 8]
  var c: array[8, int] = [9, 8, 7, 6, 5, 4, 3, 2]
  var pc = cast[Arr](addr c)
  var items = default(array[8, Item])
  for i in 0 ..< 8: items[i] = Item(b: i + 1)
  offset = 0
  echo localBase(addr pc, a, 6), " ",
    globalOffset(cast[Arr](addr a), cast[Arr](addr offset), 5), " ",
    globalCounter(cast[ptr UncheckedArray[Item]](addr items), addr pos)

rebound()
