## A generic constrained by a generic concept calls a generic constrained by
## another concept whose requirements the first one declares as well, without
## `concept of`: inside the body the typevar's constraint provides them
## structurally, and the callee's open `T` is inferred from the matching
## requirement's signature.

import std/syncio

type
  A[T] = concept
    func `[]`(x: Self, row, column: int): T

  B[T] = concept
    func `[]`(x: Self, row, column: int): T
    func `[]=`(x: var Self, row, column: int, value: T)

  Indexable[T] = concept
    func `[]`(x: Self, i: int): T
    func len(x: Self): int

  Mut[T] = concept
    func len(x: Self): int
    func `[]`(x: Self, i: int): T
    proc `[]=`(x: var Self, i: int, v: T)

  Sized = concept
    func len(x: Self): int

  Counted = concept
    func count(x: Self): int

func topLeftElem[T; M: A[T]](a: M): T = a[0, 0]
func topLeftTwice[T; M: B[T]](a: M): T = topLeftElem(a)

func last[T; C: Indexable[T]](c: C): T = c[c.len - 1]
func size[C: Sized](c: C): int = c.len
func both[T; C: Mut[T]](c: C): (T, int) = (last(c), size(c))

# `count` is not one of A's requirements but a routine in scope
func count[T; M: A[T]](a: M): int = 4
func countOf[M: Counted](a: M): int = a.count
func countVia[T; M: A[T]](a: M): int = countOf(a)

type
  Mat = object
    d: array[4, float]
  V = object
    d: array[3, int]

func `[]`(x: Mat, row, column: int): float = x.d[row*2+column]
func `[]=`(x: var Mat, row, column: int, value: float) = x.d[row*2+column] = value
func len(x: V): int = 3
func `[]`(x: V, i: int): int = x.d[i]
proc `[]=`(x: var V, i: int, v: int) = x.d[i] = v

var m = Mat()
m[0, 0] = 2.5
let tl: float = topLeftTwice(m)
echo tl
let (l, s) = both(V(d: [1, 2, 7]))
echo l, " ", s
echo countVia(m)
