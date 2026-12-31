# Test: `establishesBorrow` must not reject legitimate openArray usage.
# The companion error cases live in `topenarray_borrow_errors.nim`.

import std/assertions

proc sum(a: openArray[int]): int =
  result = 0
  for x in a: result += x

func grow(s: var seq[int]; val: int) =
  s.add val

# A view that has died releases its borrow, so the source is mutable again:
proc testBorrowEndsWithView =
  var s = @[1, 2, 3]
  block:
    let view = toOpenArray(s)
    assert sum(view) == 6
  grow(s, 4)
  assert s.len == 4

testBorrowEndsWithView()

# A view built for the duration of one call borrows only for that call:
proc testCallScopedView =
  var s = @[1, 2, 3]
  assert sum(s) == 6
  grow(s, 4)
  assert sum(s) == 10

testCallScopedView()

# `x notin s` builds a temporary view for `contains`; it must not keep `s`
# borrowed for the rest of the enclosing proc.
proc testContainsThenMutate =
  var seen: seq[int] = @[]
  for candidate in [1, 2, 2, 3]:
    if candidate notin seen:
      seen.add candidate
  assert seen.len == 3

testContainsThenMutate()

# Slicing a view reborrows through it; the source stays readable.
proc testReborrow =
  var s = @[1, 2, 3, 4]
  let whole = toOpenArray(s)
  let part = toOpenArray(whole, 1, 2)
  assert sum(part) == 5
  assert s.len == 4

testReborrow()

# Disjoint containers are unaffected by each other's borrows:
proc testDisjoint =
  var a = @[1, 2]
  var b = @[3, 4]
  let view = toOpenArray(a)
  grow(b, 5)
  assert sum(view) == 3
  assert b.len == 3

testDisjoint()

# Strings and arrays go through their own converters:
func countChars(s: openArray[char]): int = s.len

proc testStringAndArray =
  var str = "hello"
  assert countChars(str) == 5
  str.add '!'
  assert countChars(str) == 6
  var arr = [1, 2, 3]
  assert sum(arr) == 6
  arr[0] = 10
  assert sum(arr) == 15

testStringAndArray()

# --- lifetimes: a borrow may leave the proc when its source does too ---

var globalSeq = @[7, 8, 9]
var globalView: openArray[int]

# Borrowing from a parameter and handing the view back is fine: the caller owns
# the source and outlives the call.
func fromParam(s: seq[int]): openArray[int] =
  result = toOpenArray(s)

proc testFromParam =
  var s = @[1, 2, 3]
  assert sum(fromParam(s)) == 6

testFromParam()

# A global source outlives everything, so the view may be stored in a global.
proc fromGlobal =
  globalView = toOpenArray(globalSeq)

proc testFromGlobal =
  fromGlobal()
  assert sum(globalView) == 24

testFromGlobal()

# Returning a plain value read through an iteration borrow copies it; only
# reference-like results can carry a borrow out of the proc.
proc firstOver(s: seq[int]): int =
  for x in s: return x
  return -1

proc testValueEscapesFreely =
  var s = @[5, 6]
  assert firstOver(s) == 5

testValueEscapesFreely()

# A view assigned in an inner scope is fine as long as its source lives in an
# enclosing one: the source is not among the symbols that scope kills.
proc testInnerScopeOuterSource =
  var s = @[1, 2, 3]
  var view: openArray[int]
  block:
    view = toOpenArray(s)
  assert sum(view) == 6

testInnerScopeOuterSource()

# Reassigning a view rebinds its borrow, so the previous source is free again.
proc testRebind =
  var a = @[1, 2]
  var b = @[3, 4]
  var view = toOpenArray(a)
  assert sum(view) == 3
  view = toOpenArray(b)
  grow(a, 9)            # 'a' is no longer borrowed
  assert sum(view) == 7
  assert a.len == 3

testRebind()

{.feature: "assumeSync".}  # test program: globals shared freely

# A call that returns a fresh value hands the loop a temporary it owns: the
# loop borrows nothing of the call's first argument, so that argument may be
# passed on as `var` in the body.
type
  Registry = object
    entries: seq[int]
    hits: int

func snapshot(r: Registry): seq[int] = r.entries

func record(r: var Registry; x: int) =
  r.hits += x
  r.entries.add x

proc testOwnedCallResult =
  var r = Registry(entries: @[1, 2, 3])
  for x in snapshot(r):
    record(r, x)
  assert r.hits == 6
  assert r.entries.len == 6

testOwnedCallResult()

# A view of a temporary is fine for as long as the temporary lives: until the
# end of the scope that evaluated it.
func freshSeq(base: int): seq[int] =
  result = @[]
  for i in 0 ..< 4: result.add base + i

func testViewOfTemp =
  var g = toOpenArray(freshSeq(1))
  g = toOpenArray(freshSeq(10))
  let p = toOpenArray(freshSeq(20))
  let other = freshSeq(90)
  assert g[0] == 10
  assert p[0] == 20
  assert other[0] == 90

testViewOfTemp()

# A view copied with `let` keeps the source borrowed only as long as the copy
# lives; a reslice assigned back keeps what the view borrowed.
proc testCopiedViewAndReslice =
  var s = @[1, 2, 3, 4]
  var r = @[5, 6]
  block:
    var b = toOpenArray(s)
    let a = b
    b = toOpenArray(r)
    assert sum(a) == 10
    assert sum(b) == 11
  grow(s, 5)
  var v = toOpenArray(s)
  v = toOpenArray(v, 1, 2)
  assert sum(v) == 5
  grow(r, 7)
  assert r.len == 3

testCopiedViewAndReslice()

# A view of a sibling field does not hold the location passed to a `sink`
# parameter.
func consume(s: sink seq[int]): int = s.len

type
  Two = object
    a, b: seq[int]

func testSinkSiblingOfView =
  var o = Two(a: @[7], b: @[8])
  let x = toOpenArray(o.a)
  assert consume(o.b) == 1
  assert x[0] == 7

testSinkSiblingOfView()

# An empty literal is an empty view in every position, not only as an argument.
type
  Reader = object
    data: openArray[int]

proc testEmptyLiteral =
  let a: openArray[int] = []
  let b: openArray[string] = @[]
  var c: openArray[int] = [1, 2]
  assert c.len == 2
  c = []
  assert a.len == 0
  assert b.len == 0
  assert c.len == 0
  assert Reader(data: []).data.len == 0
  assert Reader(data: @[]).data.len == 0

testEmptyLiteral()

# A tuple assignment may write what is next to a borrowed location, and the
# location itself once the borrow has ended. Its elements may share a root.
proc testTupleStore =
  var o = Two(a: @[1, 2], b: @[3])
  var n = 0
  for x in o.a:
    (o.b, n) = (@[x, n], n + x)
  assert o.b[0] == 2
  (o.a[0], o.a[1]) = (o.a[1], o.a[0])
  assert o.a[0] == 2
  (o.a, n) = (@[4], n + 1)
  assert o.a[0] == 4
  assert n == 4

testTupleStore()

# A view that gets another value in a tuple ends its old borrow.
proc viewAndLen(s: seq[int]): (openArray[int], int) =
  (toOpenArray(s), s.len)

proc testTupleRebind =
  var s = @[1, 2]
  var t = @[3]
  var n = 0
  var view = toOpenArray(s)
  (view, n) = (toOpenArray(t), 1)
  (s, n) = (@[4], n + 1)
  s.add 5
  assert view[0] == 3
  assert s.len == n
  (view, n) = viewAndLen(s)
  t.add 6
  assert view.len == n
  var head = toOpenArray(t)
  while view.len > 0: # both are made from the old view
    (head, view) = (toOpenArray(view, 0, 0), toOpenArray(view, 1, view.len-1))
    n += head[0]
  assert n == 11

testTupleRebind()
