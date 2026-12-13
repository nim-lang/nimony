# `==` on seq and openArray compares elements with the element type's `==`;
# objects and tuples still compare field by field.
import std/syncio

type
  D = distinct string
  Obj = object
    a: int
    s: string
  Holder = object
    items: seq[int]

func `==`(a, b: D): bool {.borrow.}

func eqOpen(a, b: openArray[int]): bool = a == b
proc eqGeneric[T: Equatable](a, b: seq[T]): bool = a == b

let xs = @[1, 2, 3]
var ys = @[1, 2]
ys.add 3
echo xs == ys          # equal contents in separate buffers
echo xs == @[1, 2, 4]
echo xs == @[1, 2]
echo @[D("x")] == @[D("x")]
echo @[D("x")] == @[D("y")]
echo @[Obj(a: 1, s: "p")] == @[Obj(a: 1, s: "p")]
echo @[Obj(a: 1, s: "p")] == @[Obj(a: 1, s: "q")]
echo @[(1, "a")] == @[(1, "a")]
echo @[@[1], @[2, 3]] == @[@[1], @[2, 3]]
echo eqOpen(xs, ys)
echo eqOpen(xs, [1, 2, 4])
echo Holder(items: @[1, 2]) == Holder(items: @[1, 2])
echo Holder(items: @[1, 2]) == Holder(items: @[2, 1])
echo Obj(a: 1, s: "p") == Obj(a: 1, s: "p")
echo Obj(a: 1, s: "p") == Obj(a: 2, s: "p")
echo (1, "a") == (1, "a")
echo (1, "a") == (1, "b")
echo eqGeneric(xs, ys)
echo eqGeneric(@[D("x")], @[D("y")])
# `@` of an array whose index does not start at 0
type Abc = enum ea, eb, ec
let fromFour: array[4..5, int] = [1, 2]
let fromB = [eb: 3, ec: 4]
echo @fromFour == @[1, 2], " ", @fromB == @[3, 4], " ", @[-2: 5, -1: 6] == @[5, 6]
# zero-size elements: seqs grown only by `add` keep a nil data pointer, so
# `==` and `=copy` must not take two of them for one seq when the lengths differ
type Empty = object
func `==`(a, b: Empty): bool = true
var n1: seq[Empty] = @[]
n1.add Empty()
var n2: seq[Empty] = @[]
n2.add Empty(); n2.add Empty()
echo n1 == n2
var n3: seq[Empty] = @[]
n3.add Empty(); n3.add Empty(); n3.add Empty()
`=copy`(n3, n1)
echo n3.len
