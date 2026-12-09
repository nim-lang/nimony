# A loop borrows what it iterates even when the iterator yields by value:
# the iterator keeps reading its container between the yields (#3425).

iterator each(s: seq[int]): int =
  for i in 0 ..< s.len:
    yield s[i]

iterator eachVar(s: var seq[int]): int =
  for i in 0 ..< s.len:
    yield s[i]

proc byValue =
  var s = @[1, 2, 3]
  for x in each(s):
    s = @[7]

proc byVar =
  var s = @[1, 2, 3]
  for x in eachVar(s):
    s.add x

proc afterLoop =
  var s = @[1, 2, 3]
  var total = 0
  for x in each(s):
    total = total + x
  s = @[total]

proc counting =
  var n = 3
  for i in 0 ..< n:
    n = n + 1

byValue()
byVar()
afterLoop()
counting()
