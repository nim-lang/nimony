## Inside a generic body constrained by `B[T]`, a requirement `B` inherits via
## `concept of A[T]` returns the caller's `T`, not A's own unbound `T`: the
## parent's type parameters are bound through the parent slot, also across
## several levels and when the parent's parameter has another name.

import std/syncio

type
  A[T] = concept
    func `[]`(x: Self, row, column: int): T

  B[T] = concept of A[T]
    func elems(x: Self): int

  C[U] = concept of B[U]
    func rows(x: Self): int

func topLeftElem[T: SomeFloat; M: B[T]](a: M): T = a[0, 0]
func bottomRight[U: SomeFloat; M: C[U]](a: M): U = a[a.rows - 1, a.rows - 1]

type
  Mat = object
    d: array[4, float]

func `[]`(x: Mat, row, column: int): float = x.d[row*2+column]
func elems(x: Mat): int = 4
func rows(x: Mat): int = 2

let m = Mat(d: [1.5, 2.0, 3.0, 4.0])
echo topLeftElem(m)
echo bottomRight(m)
