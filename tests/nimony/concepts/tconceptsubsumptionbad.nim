## Structural subsumption between generic concepts compares signatures after
## substitution: a requirement taking `T` is not provided by one taking `int`.
type
  A[T] = concept
    func get(x: Self, i: T): int
  B[T] = concept
    func get(x: Self, i: int): T
func f[T; M: A[T]](a: M): int = 0
func g[T; M: B[T]](a: M): int = f(a)
