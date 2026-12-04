# Under `staticContracts` a divisor the prover cannot show non-zero is an
# error, so each one below is proven: a non-zero constant, a guard, a
# `sizeof`. A proven divisor gets no run-time check.

{.feature: "staticContracts".}

import std/syncio

proc byConst(a: int): int = a div 7 + a mod -3

proc guarded(a, b: int): int =
  result = 0
  if b > 0: result = a div b
  elif b < 0: result = a mod b

proc unsignedGuarded(a, b: uint): uint =
  result = 0'u
  if b > 0'u: result = a mod b

proc bySize(bytes: int): int = bytes div sizeof(int64)

echo byConst(10), " ", guarded(7, 2), " ", guarded(7, -4), " ",
  unsignedGuarded(9'u, 4'u), " ", bySize(64)
