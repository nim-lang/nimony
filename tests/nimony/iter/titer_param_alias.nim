# An inline iterator's parameter names the caller's location: when the loop
# body replaces the argument, the iterator reads the new value instead of the
# freed old buffer (#3425).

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

proc countingCopiesBound =
  # A trivially copied argument stays a copy: the bound is the value at the
  # loop's start.
  var n = 3
  var count = 0
  for i in 0 ..< n:
    inc count
    n = 10
  echo count

replaceFirst()
replaceSecond()
replaceField()
countingCopiesBound()
