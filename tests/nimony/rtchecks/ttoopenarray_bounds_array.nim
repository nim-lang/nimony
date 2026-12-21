# `toOpenArray(a, first, last)` on an array that does not start at 0 fails at
# run time for a view past the array, and names the indices as written.

import std/syncio

proc sum(a: openArray[int]): int {.noinline.} =
  result = 0
  for i in 0 ..< a.len: result = result + a[i]

proc g(a: array[5..7, int]; first, last: int) {.noinline.} =
  echo sum(toOpenArray(a, first, last))
  flushFile(stdout)

var a: array[5..7, int] = [1, 2, 3]
g(a, 5, 7)
g(a, 8, 7)
g(a, 5, 8)
