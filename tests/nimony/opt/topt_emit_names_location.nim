# An `emit` may write, or take the address of, any location it names.
# copyprop substituted a local's known value into the emit (`IL64(0) = 3;`),
# and CSE kept loads cached across it, hoisted them out of a loop it writes
# in, and missed a pointer it sets.

import std/syncio

func copyProp(): int =
  var r = 0
  {.emit: [r, " = 3;"].}
  result = r

func cachedLoad(): int =
  var x: array[3, int] = [1, 2, 3]
  let u = x[1]
  {.emit: [x[1], " = 50;"].}
  result = u + x[1]

func loopHoist(n: int): int =
  var x: array[3, int] = [1, 2, 3]
  var s = 0
  for i in 0 ..< n:
    s = s + x[1]
    {.emit: [x[1], " = ", x[1], " * 2;"].}
  result = s

proc setIt(p: ptr array[3, int]) {.noinline.} =
  p[][1] = 7

proc emittedPointer(viaCall: bool): int =
  var x: array[3, int] = [1, 2, 3]
  var d: array[3, int] = [0, 0, 0]
  var p = addr d
  {.emit: [p, " = &", x, ";"].}
  let a = x[1]
  if viaCall: setIt(p)
  else: p[][1] = 7
  result = a + x[1]

echo copyProp()
echo cachedLoad()
echo loopHoist(3)
echo emittedPointer(false)
echo emittedPointer(true)
