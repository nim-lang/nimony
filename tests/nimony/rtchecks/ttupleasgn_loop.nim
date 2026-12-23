# Bug report llms#676: the loop's pre-scan sees the tuple assignment write
# `x`, so the guard's `x < 3` is not kept as a loop invariant.
import std/syncio
proc p(a: array[3, int]; b: int): int =
  result = 0
  var x = b
  var y = 1000000
  if x >= 0 and x < 3:
    for i in 0 ..< 2:
      result = a[x]
      (x, y) = (y, x)
echo p([1, 2, 3], 1)
