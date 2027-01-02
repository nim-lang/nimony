# `{.feature: "legacyBorrows".}` restores the `for` loops of Nimony 6.0.0: an
# argument of an inline iterator stands for the caller's location, and the loop
# body may replace it (#3425). Without the feature this is rejected, see
# `titer_param_borrow`.
{.feature: "legacyBorrows".}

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

replaceFirst()
replaceSecond()
replaceField()
replaceElement()
countingReadsBound()

iterator lens(s: seq[string]): int {.closure.} =
  yield s.len
  yield s[0].len

proc closureIter =
  # a closure iterator owns its parameters with or without the feature
  var a = @["hello long heap string", "world"]
  for x in lens(a):
    echo x
    a = @["zz"]

closureIter()
