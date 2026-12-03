# An inlined proc whose `emit` names its by-value parameter: splicing it put
# the argument into the C text (`IL64(2) += 40;`). Such a proc stays a call.

import std/syncio

proc f(a: int): int {.inline.} =
  {.emit: [a, " += 40;"].}
  result = a

proc caller(k: int): int =
  result = f(2) + f(k)

echo caller(1)
