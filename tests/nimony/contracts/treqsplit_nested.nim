# Only top-level routines are split on their `.requires`: a proven call to a
# nested one keeps naming the routine itself.

import std/syncio

func outer(x: int): int =
  func dec1(y: int): int {.requires: y > 0.} = y - 1
  func q(z: int): int =
    if z > 0: result = dec1(z) else: result = 0
  result = q(x) + dec1(2)

echo outer(4)
