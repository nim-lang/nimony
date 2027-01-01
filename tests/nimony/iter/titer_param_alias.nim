# An inline iterator's parameter names the caller's location: when the loop
# body replaces the argument, the iterator reads the new value instead of the
# freed old buffer (#3425). An element of plain data is copied instead (#3821).

import std/syncio

iterator each(s: seq[int]): int =
  for i in 0 ..< s.len:
    yield s[i]

iterator zipSum(a, b: seq[int]): int =
  for i in 0 ..< a.len:
    yield a[i] + b[i]

proc show(s: seq[int]) =
  var line = ""
  for x in s:
    if line.len > 0: line.add " "
    line.add $x
  echo line

type
  Holder = object
    s: seq[int]

proc replaceFirst =
  var s = @[1, 2, 3]
  var seen: seq[int] = @[]
  for x in each(s):
    seen.add x
    if seen.len == 1:
      s = @[10, 20, 30]
  show seen

proc replaceSecond =
  var a = @[1, 2, 3]
  var b = @[0, 0, 0]
  var seen: seq[int] = @[]
  for x in zipSum(a, b):
    seen.add x
    if seen.len == 1:
      b = @[100, 200, 300]
  show seen

proc replaceField =
  var h = Holder(s: @[1, 2, 3])
  var seen: seq[int] = @[]
  for x in each(h.s):
    seen.add x
    if seen.len == 1:
      h.s = @[7, 8, 9]
  show seen

proc replaceElement =
  # A variable index is not written out at every use: the location is taken
  # once, through its address.
  var hs = @[@[0], @[1, 2, 3]]
  var k = 1
  var seen: seq[int] = @[]
  for x in each(hs[k]):
    seen.add x
    if seen.len == 1:
      hs[k] = @[4, 5, 6]
      k = 0
  show seen

proc countingReadsBound =
  # Every location argument is the caller's location, an `int` too: the
  # bound is read on every iteration.
  var n = 3
  var count = 0
  for i in 0 ..< n:
    inc count
    n = 10
  echo count

type
  Limits = object
    first, last: int

iterator span(x: Limits): int =
  for i in x.first .. x.last:
    yield i

proc growBound(s: var seq[int]) =
  # The bound is an element: the body moves the seq's storage (#3821), so the
  # value is taken once, not the address.
  var rounds = 0
  for i in 0 ..< s[0]:
    inc rounds
    if rounds == 1:
      for k in 0 ..< 100: s.add 0
    if rounds > 50: break
  echo "rounds ", rounds, ", s[0] ", s[0]

proc growNested(s: var seq[int]) =
  # The same in a loop that is itself the body of one.
  var rounds = 0
  for a in 0 ..< 2:
    for i in 0 ..< s[a]:
      inc rounds
      if rounds == 1:
        for k in 0 ..< 1000: s.add 0
      if rounds > 50: break
  echo "nested ", rounds

proc growPlainObject =
  var s = @[Limits(first: 2, last: 5)]
  var k = 0
  var seen: seq[int] = @[]
  for x in span(s[k]):
    seen.add x
    if seen.len == 1:
      for j in 0 ..< 100: s.add Limits(first: 0, last: 0)
    if seen.len > 50: break
  show seen

replaceFirst()
replaceSecond()
replaceField()
replaceElement()
countingReadsBound()
var grown = @[6, 0, 0, 0]
growBound grown
var nested = @[3, 4]
growNested nested
growPlainObject()
