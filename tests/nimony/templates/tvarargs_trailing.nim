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
template withStart(xs: varargs[int]; start = 100): int =
  var s = start
  for x in unpack(): s += x
  s
echo withStart(), " ", withStart(start = 5), " ", withStart(7, 8, start = 9)

# In a list, a `varargs` parameter is replaced by all its arguments (llms#967),
# also when there is none.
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
template firstOf(xs: varargs[untyped]; y: int): int = [xs, y][0]
echo firstOf(3), " ", firstOf(1, 2, 3)
template lenWith(xs: varargs[untyped]; y: int): int {.untyped.} = [xs, y].len
echo lenWith(3), " ", lenWith(1, 2, 3)
type Grid = object
  cells: array[4, int]
proc `[]`(g: Grid; i, j: int): int = g.cells[i * 2 + j]
template at(g: Grid; ix: varargs[untyped]): int {.untyped.} = g[ix]
echo at(Grid(cells: [1, 2, 3, 4]), 1, 0)

# A call takes them for its own `varargs` slot (llms#967, llms#1036).
proc count(xs: varargs[int]): int = xs.len
template passOn(xs: varargs[int]) = echo count(xs)
passOn()
passOn(5)
passOn(5, 6, 7)
