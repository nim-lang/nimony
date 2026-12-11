import std/[syncio, assertions]

# A generic sum type whose branch field mentions the type itself, both as a
# value object and as a `ref object` (#3349).

type
  Node[T] = object
    case
    of Leaf: val: T
    of Inner: kids: seq[Node[T]]

  RNode[T] = ref object
    case
    of RLeaf: rval: T
    of RInner: rkids: seq[RNode[T]]

proc total(n: Node[int]): int =
  case n
  of Leaf(val):
    result = val
  of Inner(kids):
    result = 0
    for k in kids: result += total(k)

proc rtotal(n: RNode[int]): int =
  case n
  of RLeaf(rval):
    result = rval
  of RInner(rkids):
    result = 0
    for k in rkids: result += rtotal(k)

let a: Node[int] = Inner(kids: @[Leaf(val: 1), Inner(kids: @[Leaf(val: 2), Leaf(val: 3)])])
assert total(a) == 6

let b: RNode[int] = RInner(rkids: @[RLeaf(rval: 4), RInner(rkids: @[RLeaf(rval: 5)])])
assert rtotal(b) == 9

echo "tsumtype_generic_self: OK"
