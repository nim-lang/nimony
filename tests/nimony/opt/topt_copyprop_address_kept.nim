# The address of a local goes into a call that does not write through it. The
# callee keeps it in its result, in another argument or in a global, and the
# caller writes the local through that: copy propagation must not reuse the
# local's initial value.
import std/syncio

type
  Box = object
    p: ptr int
    n: int
  Slot = object
    p: nil ptr int
  Big = object
    a, b, c, d, e: int

var last {.threadvar.}: Slot

proc same(p: ptr int): ptr int {.noinline.} = p
proc cell(x: var int): var int {.noinline.} = x
proc pick(a, b: ptr int; first: bool): ptr int {.noinline.} =
  if first: a else: b
proc nested(p: ptr int): ptr int {.noinline.} = same(p)
proc box(p: ptr int): Box {.noinline.} = Box(p: p, n: 1)
proc pair(p: ptr int): (ptr int, int) {.noinline.} = (p, 2)
proc raising(p: ptr int; k: int): ptr int {.noinline, raises.} =
  if k < 0: raise ValueError
  result = p
proc toInt(p: ptr int): uint {.noinline.} = cast[uint](p)
proc put(b: var Box; p: ptr int) {.noinline.} = b.p = p
proc putBox(b: var Box; p: ptr int) {.noinline.} = b = Box(p: p, n: 3)
proc save(p: ptr int) {.noinline.} = last.p = p
proc poke(p: ptr int) {.noinline.} = p[] = 7
proc next(p: ptr int): int {.noinline.} = p[] + 1
proc third(b: Big): lent int {.noinline.} = b.c

proc viaResult(k: int): int {.noinline.} =
  var n = k
  let p = same(addr n)
  p[] = 7
  result = n

proc viaVar(k: int): int {.noinline.} =
  var n = k
  cell(n) = 7
  result = n

proc viaPick(k: int): int {.noinline.} =
  var g = k
  var w = k
  let p = pick(addr g, addr w, k == 3)
  p[] = 7
  result = g * 10 + w

proc viaNested(k: int): int {.noinline.} =
  var n = k
  let p = nested(addr n)
  p[] = 7
  result = n

proc viaArgument(k: int): int {.noinline.} =
  var n = k
  poke(same(addr n))
  result = n

proc viaLocal(k: int): int {.noinline.} =
  var n = k
  let p = addr n
  let q = same(p)
  q[] = 7
  result = n

proc viaObject(k: int): int {.noinline.} =
  var n = k
  let b = box(addr n)
  b.p[] = 7
  result = n

proc viaTuple(k: int): int {.noinline.} =
  var n = k
  let t = pair(addr n)
  t[0][] = 7
  result = n

proc viaRaising(k: int): int {.noinline.} =
  var n = k
  try:
    let p = raising(addr n, k)
    p[] = 7
  except:
    echo "raised"
  result = n

proc viaInteger(k: int): int {.noinline.} =
  var n = k
  let u = toInt(addr n)
  cast[ptr int](u)[] = 7
  result = n

proc viaField(k: int): int {.noinline.} =
  var n = k
  var other = 0
  var b = Box(p: addr other, n: 1)
  put(b, addr n)
  b.p[] = 7
  result = n

proc viaWholeObject(k: int): int {.noinline.} =
  var n = k
  var other = 0
  var b = Box(p: addr other, n: 1)
  putBox(b, addr n)
  b.p[] = 7
  result = n

proc viaGlobal(k: int): int {.noinline.} =
  var n = k
  save(addr n)
  let q = last.p
  if q != nil: q[] = 7
  result = n

proc onlyRead(k: int): int {.noinline.} =
  var n = k
  result = next(addr n) + n

proc byValue(k: int): int {.noinline.} =
  var x = Big(a: k, b: k, c: k)
  let y = x
  x.c = 9
  result = third(y) + y.a

echo "result ", viaResult(3)
echo "var ", viaVar(3)
echo "pick ", viaPick(3)
echo "nested ", viaNested(3)
echo "argument ", viaArgument(3)
echo "local ", viaLocal(3)
echo "object ", viaObject(3)
echo "tuple ", viaTuple(3)
echo "raising ", viaRaising(3)
echo "integer ", viaInteger(3)
echo "field ", viaField(3)
echo "whole object ", viaWholeObject(3)
echo "global ", viaGlobal(3)
echo "only read ", onlyRead(3)
echo "by value ", byValue(3)
