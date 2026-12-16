# `toOpenArray(x, first, last)` checks its bounds: a view past the buffer fails
# at run time, as Nim 2's IndexDefect does.

import std/syncio

proc sum(a: openArray[int]): int {.noinline.} =
  result = 0
  for i in 0 ..< a.len: result = result + a[i]

proc g(s: openArray[int]; last: int) {.noinline.} =
  echo sum(toOpenArray(s, 0, last))
  flushFile(stdout)

var s = @[1, 2, 3]
g(s, 2)
g(s, -1)
g(s, 5)
