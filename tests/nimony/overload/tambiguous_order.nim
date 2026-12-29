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

type Tri[K, V, W] = object
  k: K
  v: V
  w: W

# Every overload is more specific than the next one in one parameter, less in
# none, but the third parameter is incomparable. That must not be a cycle.
proc k[A, B, C, D, E](x: Tri[int, int, A]; y: Tri[B, C, int]; z: Tri[int, D, E]) = discard
proc k[A, B, C, D, E](x: Tri[int, A, B]; y: Tri[int, int, C]; z: Tri[D, E, int]) = discard
proc k[A, B, C, D, E](x: Tri[A, B, int]; y: Tri[int, C, D]; z: Tri[int, int, E]) = discard

let t = Tri[int, int, int](k: 1, v: 1, w: 1)
k(t, t, t)
