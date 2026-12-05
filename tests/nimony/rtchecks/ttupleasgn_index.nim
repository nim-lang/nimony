# Bug report llms#676: a tuple assignment writes each of its elements, so the
# fact `x < 3` the guard established is gone and the index keeps its run-time
# check, as after `x = y` (doc/language.md, "Aliasing").
import std/syncio
proc p(a: array[3, int]; b: int): int =
  result = 0
  var x = b
  var y = 1000000
  if x >= 0 and x < 3:
    (x, y) = (y, x)
    result = a[x]
echo p([1, 2, 3], 1)
