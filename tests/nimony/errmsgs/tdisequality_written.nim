# A disequality fact dies when its location is written: after the guard, in a
# loop that moves it, and through a `var` parameter (llms#673).
{.feature: "staticContracts".}

proc needsNonZero(x: int) {.requires: x != 0.} =
  discard x

proc clear(x: var int) = x = 0

proc writtenAfterTheGuard(y: int) =
  var y = y
  if y != 0:
    y = y - 1
    needsNonZero(y)

proc movedInALoop(y: int) =
  var y = y
  if y != 0:
    while y > -5:
      needsNonZero(y)
      dec y

proc writtenThroughAVarParam(y: int) =
  var y = y
  if y != 0:
    clear(y)
    needsNonZero(y)

writtenAfterTheGuard(1)
movedInALoop(1)
writtenThroughAVarParam(1)
