# A type parameter does not say which candidate of an ambiguous name is meant.
type
  E = enum fa, fb
  F = enum fc, fb

proc constrained[T: E | int](k: T = fb) = discard
proc unconstrained[T](k: T = fb) = discard

proc g(x: int): int = x
proc g(x: string): int = x.len
proc routine[T](f: T = g) = discard

proc body[T](x: T): T =
  result = fb
