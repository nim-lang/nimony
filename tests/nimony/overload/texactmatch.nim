import std/syncio

# "Exact match" ranks before "Generic match", so the candidate with more exact
# arguments wins, even if another one has the more specific generic formals.

type Box[T] = object
  v: T

func f[T](x: T; y: int): string = "exact"
func f[T, U](x: Box[T]; y: U): string = "generic"

let b = Box[int](v: 1)
echo f(b, 1)
echo f(b, "a")

# a formal that repeats an already bound type variable is still generic
func g[T](x: T; y: T): string = "T, T"
func g[T](x: T; y: int): string = "T, int"
echo g(1, 2)

# The outcome depends neither on the order of the declarations nor on the
# number of type variables: this used to be a cycle.
type Tri[K, V, W] = object
  k: K
  v: V
  w: W

func h1[T, U](x: T; y: int; z: U): string = "T"
func h1[T, U, V](x: T; y: U; z: Box[V]): string = "Box"
func h1[K, V, W, U](x: Tri[K, V, W]; y: int; z: U): string = "Tri"

func h2[T, U, V](x: T; y: U; z: Box[V]): string = "Box"
func h2[K, V, W, U](x: Tri[K, V, W]; y: int; z: U): string = "Tri"
func h2[T, U](x: T; y: int; z: U): string = "T"

func h3[K, V, W, U](x: Tri[K, V, W]; y: int; z: U): string = "Tri"
func h3[T, U](x: T; y: int; z: U): string = "T"
func h3[T, U, V](x: T; y: U; z: Box[V]): string = "Box"

let t = Tri[int, int, int](k: 1, v: 1, w: 1)
echo h1(t, 1, b), " ", h2(t, 1, b), " ", h3(t, 1, b)

# so is a value parameter that is bound already
func v[N: static[int]](x: array[N, int]; y: array[N, int]): string = "N, N"
func v[N: static[int]](x: array[N, int]; y: array[2, int]): string = "N, 2"
echo v([1, 2], [3, 4])
