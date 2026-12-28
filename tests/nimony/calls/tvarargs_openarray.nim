import std/assertions
import mvarargs

proc count[T](items: varargs[T]): int = items.len

proc last[T](items: varargs[T]): T = items[items.len - 1]

func countStrings(items: varargs[string, `$`]): int = items.len

proc withTail(items: varargs[int]; tail: int): int =
  result = tail
  for item in items:
    result += item

proc forward(items: openArray[int]) =
  assert count(items) == 3
  assert last(items) == 3
  assert echoSum(items) == 6
  assert sumWith(100, items) == 106
  assert withTail(items, 100) == 106

proc empty(items: openArray[int]) =
  assert count(items) == 0
  assert echoSum(items) == 0
  assert withTail(items, 100) == 100

proc forwardStrings(items: openArray[string]) =
  assert count(items) == 2
  assert last(items) == "b"
  assert countStrings(items) == 2

proc forwardVarargs(items: varargs[int]): int = withTail(items, echoSum(items))

proc forwardGeneric[T](items: varargs[T]): T = last(items)

proc lenSum(items: varargs[string, `$`]): int =
  result = 0
  for item in items: result += item.len

proc forwardConverted(items: varargs[string, `$`]): int = lenSum(items)

forward([1, 2, 3])
empty([])
forwardStrings(["a", "b"])
assert count(1, 2, 3) == 3
assert last(1.5, 2.5) == 2.5
assert countStrings("a", 42) == 2
assert forwardVarargs(1, 2, 3) == 12
assert forwardVarargs() == 0
assert forwardGeneric("a", "b") == "b"
assert forwardConverted(1, "ab", 3.5) == 6

proc total(items: varargs[int]): int =
  result = 0
  for item in items: result += item

# converters do not apply to a `varargs` slot: an array or seq fills the
# whole slot through an explicit `toOpenArray`
assert total(toOpenArray(@[1, 2, 3])) == 6
assert total(toOpenArray([1, 2, 3])) == 6

func lenOf(items: openArray[int]): int = items.len
func forwardToOpenArray(items: varargs[int]): int = lenOf(items)

# a `varargs` parameter passed on to a non-generic `openArray` (llms#486)
assert forwardToOpenArray(1, 2) == 2

func pick(x: openArray[int]): string = "oa"
func pick(x: varargs[int]): string = "va"
func pickView(xs: openArray[int]): string = pick(xs)
func pickSlice(xs: varargs[int]): string = pick(xs.toOpenArray(0, xs.len - 1))

# `errmsgs/tvarargs_forwarded.nim` has the parameter itself, which is ambiguous
assert pick(1, 2) == "va"
assert pickView([1, 2].toOpenArray(0, 1)) == "oa"
assert pickSlice(1, 2) == "oa"

type Named = object
  name: string
converter toNamed(s: string): Named = Named(name: s)
proc countNamed[T](n: Named; items: varargs[T]): int = items.len

# so does it for a generic slot; a converter still applies to the
# parameters outside the slot
assert count(toOpenArray(@[1, 2, 3])) == 3
assert count(toOpenArray([1, 2])) == 2
assert countNamed("n", toOpenArray(@[1, 2, 3])) == 3
# with more arguments for the slot, each one is an element
assert count(@[1, 2], @[3]) == 2

# the converter retry leaves the slot for the parameters after it
proc countTail[T](items: varargs[T]; tail: int): int = items.len * 10 + tail
proc countNamedTail(items: varargs[int]; n: Named): int = items.len * 100 + n.name.len
proc lenTail(items: varargs[string, `$`]; tail: int): int = items.len * 100 + tail

assert countTail(toOpenArray(@[1, 2, 3]), 4) == 34
assert countTail(@[1, 2], @[3], 4) == 24
assert countNamedTail(1, 2, "abc") == 203
assert lenTail(1, 2.5, 7) == 207

# a parameter after the slot is converted for its own argument, whatever the
# slot holds (llms#827, llms#1064)
proc lens(items: varargs[int]; s: openArray[int]): int = items.len * 10 + s.len
assert lens(1, 2, [3, 4, 5]) == 23
assert lens([3, 4, 5]) == 3
type Box[T] = object
  x: T
converter toBox[T](x: T): Box[T] = Box[T](x: x)
proc boxTail(names: varargs[string]; b: Box[int]): int = names.len * 10 + b.x
assert boxTail("a", "b", 3) == 23
assert boxTail(b = 3) == 3

# an empty seq is an element of a generic slot like any other
proc countSeqs[T](x: T; items: varargs[seq[T]]): int = items.len
assert countSeqs(1, @[2], @[]) == 2
