# issue #3791: templates and macros are expanded before the prover runs, so they cannot have a contract

import std/macros

template half(n: int): int {.requires: n >= 0.} =
  n div 2

template twice(n: int): int {.inline, ensures: result >= 0.} =
  n * 2

template first[T](s: openArray[T]): T {.requires: s.len > 0.} =
  s[0]

proc outer() =
  template nested(n: int): int {.requires(n >= 0).} = n
  discard nested(-3)

macro same(n: int): untyped {.requires: n >= 0.} =
  result = n

macro never(n: int): untyped {.ensures: 1 > 2.} =
  result = n

# reported at the declaration, not again where the template or macro is used
discard half(-4)
discard twice(4)
outer()
discard same(-4)
discard never(4)
