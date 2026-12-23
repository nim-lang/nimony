type Bad = concept of int
  proc oops(x: Self)

# A concept with a refused parent used as a constraint reports only that
# (nimony-bugs-llms#636): beside a valid parent, and in a generic concept.
type
  A = concept
    proc a(x: Self): int
  Both = concept of A, int
  V = object
  N = object
  BadG[T] = concept of A, N
proc a(x: V): int = 1
proc use[X: Both](x: X): int = 1
discard use(V())
proc useG[X: BadG[int]](x: X) = discard
# a refused first parent and no body
type Bad2[T] = concept of N, A
proc useG2[X: Bad2[int]](x: X) = discard
