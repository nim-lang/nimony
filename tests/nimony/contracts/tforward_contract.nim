# A forward declaration with a contract, called before its implementation.
import std/syncio

proc inc1(x: int): int {.requires: x >= 0 and x < 100.}
proc idem(x: int): int {.ensures: result == x.}

proc user(x: int): int =
  if x >= 0 and x < 100: result = inc1(x) + idem(x) else: result = 0

proc inc1(x: int): int {.requires: x >= 0 and x < 100.} =
  # calls back into a caller of the forward declaration
  if x < 3: result = user(x + 1) else: result = x + 1
proc idem(x: int): int {.ensures: result == x.} = x

proc outer(x: int): int =
  proc same(y: int): int {.ensures: result == y.}
  proc q(z: int): int =
    if z > 0: result = same(z) else: result = 0
  proc same(y: int): int {.ensures: result == y.} = y
  result = q(x)

echo user(1), " ", user(4), " ", outer(4)
