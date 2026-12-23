# Local `ref object` types in a generic proc: the object split off
# `type R = ref object` must be declared before the alias `R` that names it,
# so the copy made for each instance renames its use.
import std/syncio

proc plain[T]() =
  type R = ref object
    x: int

proc used[T](v: int) =
  type R = ref object
    x: int
  let r = R(x: v)
  echo r.x

proc inherits[T](v: int) =
  type
    B = ref object of RootObj
      x: int
    D = ref object of B
      y: int
  let d = D(x: 1, y: v)
  echo d.x, " ", d.y

template declRef(name, val) =
  type name = ref object
    x: int
  echo name(x: val).x

template declSame() =
  type Node = ref object
    x: int
  echo Node(x: 9).x

proc viaTemplate[T]() =
  declRef(R1, 1)
  declRef(R2, 2)
  declSame()
  declSame()

proc sumType[T](v: int) =
  type
    S = ref object
      case
      of Leaf:
        val: int
      of Pair:
        l, r: int
  let s: S = Pair(l: v, r: 2)
  case s
  of Leaf(val): echo val
  of Pair(l, r): echo l + r

plain[int]()
used[int](3)
used[float](4)
inherits[int](2)
inherits[float](5)
viaTemplate[int]()
viaTemplate[float]()
sumType[int](3)
sumType[float](4)
declRef(R3, 3)
declSame()
