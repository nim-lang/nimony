# "Better match" is only a partial order, so whether a call is ambiguous must
# not depend on the order in which the overloads are declared: the `Box`
# overload beats the first one, but is incomparable with the second one.

type Box[T] = object
  v: T

proc f[T, U](x: T; y: U; z: int) = discard
proc f[T, U](x: T; y: int; z: U) = discard
proc f[T, U](x: Box[T]; y: U; z: int) = discard

proc g[T, U](x: Box[T]; y: U; z: int) = discard
proc g[T, U](x: T; y: int; z: U) = discard
proc g[T, U](x: T; y: U; z: int) = discard

let b = Box[int](v: 1)
f(b, 1, 2)
g(b, 1, 2)

# The number of type variables does not break the tie either: `Tri` beats the
# first overload, the second one is incomparable with both.
type Tri[K, V, W] = object
  k: K
  v: V
  w: W

proc h[T, U](x: T; y: int; z: U) = discard
proc h[T, U, V](x: T; y: U; z: Box[V]) = discard
proc h[K, V, W, U](x: Tri[K, V, W]; y: int; z: U) = discard

h(Tri[int, int, int](k: 1, v: 1, w: 1), 1, b)
