## The type whose module also declares the routines used by the
## type-bound operator regression tests.
type Thing* = object
  n*: int

proc getN*(t: Thing): int = t.n

proc `==`*(a, b: Thing): bool = a.n == b.n
