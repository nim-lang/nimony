# A small `final` object is passed by pointer like any other object with a base:
# its methods and its destructor are called through the vtable of the base.
import std/syncio

type
  Res = object
    id: int
  Node {.inheritable.} = object
  Leaf16 {.final.} = object of Node # 16 bytes: `nimony n` failed too
    b: int
  Leaf24 {.final.} = object of Node
    b, c: int
  Owner {.final.} = object of Node
    r: Res
  Gen[T] {.final.} = object of Node
    g: T

proc `=destroy`(x: Res) =
  if x.id != 0: echo "destroy ", x.id
proc `=wasMoved`(x: var Res) = x.id = 0

method show(x: Node) {.base.} = echo "node"
method show(x: Leaf16) = echo "leaf16 ", x.b
method show(x: Leaf24) = echo "leaf24 ", x.b, " ", x.c
method show(x: Gen[int]) = echo "gen ", x.g

method calc(x: Node; k: int): int {.base, raises.} = k
method calc(x: Leaf16; k: int): int {.raises.} =
  if k > 1: raise RangeError
  result = x.b + k

proc make(i: int): ref Node {.noinline.} =
  case i
  of 0: result = (ref Leaf16)(b: 7)
  of 1: result = (ref Leaf24)(b: 8, c: 9)
  of 2: result = (ref Gen[int])(g: 10)
  else: result = (ref Owner)(r: Res(id: 11))

proc methods =
  for i in 0..2:
    let n = make(i)
    show(n[])
  let n = make(0)
  try:
    echo calc(n[], 1)
    echo calc(n[], 2)
  except:
    echo "raised"

proc destructor =
  let n = make(3)
  echo n != nil

proc direct =
  # no vtable involved: caller and callee agree on the pointer
  let x = Leaf16(b: 12)
  show(x)
  show(Leaf24(b: 13, c: 14))

methods()
destructor()
direct()
