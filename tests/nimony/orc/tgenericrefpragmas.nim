# object pragmas on a generic `ref object` / `ptr object` apply to its object
import std/[syncio, typetraits]

type
  Acyclic[T] {.acyclic, final.} = ref object
    v: T
    next: nil Acyclic[T]
  Cyclic[T] = ref object
    v: T
    next: nil Cyclic[T]

  Packed[T] {.packed.} = ref object
    a: int8
    v: T
  PackedPtr[T] {.packed.} = ptr object
    a: int8
    v: T

  Base[T] {.inheritable.} = ref object
    v: T
  Sub[T] = ref object of Base[T]
    w: T

echo canFormCycles(Acyclic[int]), " ", canFormCycles(Cyclic[int])
echo Acyclic[int](v: 3).v

var p = Packed[int32](v: 4)
echo p.v, " ", sizeof(p[]), " ", sizeof(default(PackedPtr[int32])[])

let b: Base[int] = Sub[int](v: 5, w: 6)
echo b.v, " ", b of Sub[int], " ", Sub[int](b).w

# declared in the instance of a generic proc
proc local[U](x: U) =
  type Node[T] {.packed.} = ref object
    a: int8
    v: T
  echo sizeof(Node[U](v: x)[])
local 7'i32
