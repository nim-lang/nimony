# A template parameter after a `varargs` slot gets the argument after the
# slot (llms#824).
import std/syncio

template untypedTail(xs: varargs[untyped]; last: int) =
  for x in unpack():
    echo "untyped ", x
  echo "last ", last

template typedTail(xs: varargs[typed]; last: int) =
  for x in unpack():
    echo "typed ", x
  echo "last ", last

template intTail(xs: varargs[int]; last: float) =
  for x in unpack():
    echo "int ", x
  echo "last ", last

untypedTail(1, 2, 3)
untypedTail(1, 2, last = 3)
typedTail("a", 'b', 4)
intTail(1, 2, 3.5)
intTail(last = 0.5)

# A `varargs[untyped]` parameter as a tuple element of a checked template (llms#400).
template pairWith(xs: varargs[untyped]): untyped = (xs, 1)
echo pairWith(5)[0]

# ... as a set and an array element (llms#904).
template setWith(xs: varargs[untyped]): untyped = {xs, 'c'}
echo 'a' in setWith('a')
template arrayWith(xs: varargs[untyped]): untyped = [xs, 1]
echo arrayWith(5)[0]

# A `varargs[untyped]` or `varargs[typed]` parameter in a list is all its
# arguments (llms#967).
echo pairWith(4, 6)[1]
echo arrayWith(2, 3).len
echo 'b' in setWith('a', 'b')
template typedArray(xs: varargs[typed]): untyped = [xs, 1]
echo typedArray(2, 3).len
template oneOf(x: int; vals: varargs[untyped]): bool {.untyped.} =
  case x
  of vals: true
  else: false
echo oneOf(5, 1, 5), " ", oneOf(6, 1, 5)
template lenWith(xs: varargs[untyped]; y: int): int {.untyped.} = [xs, y].len
echo lenWith(3), " ", lenWith(1, 2, 3)
type Grid = object
  cells: array[4, int]
proc `[]`(g: Grid; i, j: int): int = g.cells[i * 2 + j]
template at(g: Grid; ix: varargs[untyped]): int {.untyped.} = g[ix]
echo at(Grid(cells: [1, 2, 3, 4]), 1, 0)

# A `varargs[T]` parameter is an `openArray` of its arguments (llms#967).
proc count(xs: varargs[int]): int = xs.len
proc side(x: int): int =
  echo "side ", x
  x
template useAll(xs: varargs[int]; y: int) =
  for x in xs: echo "use ", x
  echo xs.len, " ", count(xs), " ", y
useAll(1, 2, 3)
useAll(y = 3)
template first(xs: varargs[int]): int = xs[0]
echo first(side(7), side(8))
template strs(xs: varargs[string, `$`]): string =
  var r = ""
  for i in 0 ..< xs.len: r.add xs[i]
  r
echo strs("a", 1, 'c')
template genericLen[T](xs: varargs[T]): int = xs.len
echo genericLen("a", "b"), genericLen(1, 2, 3)

# ... also when no argument fills the last slot (llms#1036).
template passOn(xs: varargs[int]) = echo count(xs)
passOn()
template loopOver(xs: varargs[int]) =
  for x in xs: echo x
loopOver()
echo "done"

# `unpack()` iterates an `openArray` that fills the slot: an argument, or the
# parameter of another template (llms#967, llms#989).
template total(xs: varargs[int]): int =
  var s = 0
  for x in unpack(): s += x
  s
proc viaProc(a: openArray[int]): int = total(a)
template viaTemplate(xs: varargs[int]): int = total(xs)
proc testTotal =
  echo viaProc([1, 2, 3]), " ", viaTemplate(1, 2, 3), " ", viaTemplate()
testTotal()
template addAll(s: untyped; xs: varargs[int]) =
  for x in unpack():
    if x == 9: break
    s.add x
template addTwice(s: untyped; xs: varargs[int]) =
  addAll(s, xs)
  addAll(s, xs)
proc testAdd =
  var s: seq[int] = @[]
  addTwice(s, 4)
  addTwice(s, 5, side(6), 9, 7)
  addTwice(s)
  for x in s: echo x
testAdd()

# An argument that is rewritten once the call matched, `@[]` or a default, comes
# before the slot (llms#968).
template afterSeq(s: seq[int]; xs: varargs[int]) =
  echo "len ", s.len
  for x in unpack(): echo x
afterSeq(@[], 11, 22)
afterSeq(@[])
template seqAndTail(s: seq[int]; xs: varargs[int]; a, b, c, d, e: int) =
  for x in unpack(): echo x
  echo a, " ", e
seqAndTail(@[], 11, 22, 1, 2, 3, 4, 5)

# A default after the slot, whatever the slot holds (llms#827).
template withStart(xs: varargs[int]; start = 100): int = start + count(xs)
echo withStart(), " ", withStart(start = 5), " ", withStart(7, 8, 9)
template viaWithStart(xs: varargs[int]): int = withStart(xs, start = 1)
echo viaWithStart(), " ", viaWithStart(4, 5)
