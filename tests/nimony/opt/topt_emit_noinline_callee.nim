# A callee whose `emit` writes through its pointer parameter: the caller's
# CSE read the callee's summary as "reads only" and kept the old value.

import std/syncio

proc setP(p: ptr int) {.noinline.} =
  {.emit: ["*", p, " = 50;"].}

proc reader(): int {.noinline.} =
  var x = 1
  let a = x
  setP(addr x)
  result = a + x

echo reader()
