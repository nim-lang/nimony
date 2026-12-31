# issue #3791: a template is expanded before the prover runs, so it cannot have a contract

template half(n: int): int {.requires: n >= 0.} =
  n div 2

template twice(n: int): int {.inline, ensures: result >= 0.} =
  n * 2

template first[T](s: openArray[T]): T {.requires: s.len > 0.} =
  s[0]

proc outer() =
  template nested(n: int): int {.requires(n >= 0).} = n
  discard nested(-3)

# reported at the declaration, not again where the template is used
discard half(-4)
discard twice(4)
outer()
