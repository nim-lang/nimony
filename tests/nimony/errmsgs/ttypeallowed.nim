# Which types may appear where (doc/language.md, "Type positions").

type
  C = concept
    proc foo(x: Self)
  Box[T] = object
    x: T
  O = object
    f: var int
    g: void
  Pair = (var int, int)
  P = proc (x: untyped)

var a: var int
var b: seq[var int]
var c: lent int
var d: sink int
var e: untyped
var f: typedesc[int]
var g: void
var h: SomeInteger
var i: int or float
var j: C
var k: ptr var int
var l: varargs[int]
var m: Box[var int]
var n: Box[void]

proc p1(x: seq[var int]) = discard
proc p2(): var var int = discard
proc p3(): out int = discard
proc p4(): untyped = discard
proc p5(x: var openArray[var int]) = discard
proc p6(x: sink int; y: out int; z: var int; w: typedesc[int]): lent int = discard

# fine:
template t1(x: untyped; y: varargs[typed]): untyped = x
template t2(): typedesc = int
iterator it1(s: var seq[int]): (int, var int) =
  yield (0, s[0])
var o: proc (x: var int): var int
template t3(x: C): C = x
var q: Box[C]
proc p7(): (C, int) = discard
proc p8(x: C) = discard

# a type class is not an explicit generic argument of a routine either:
proc gen[T](x: T): int = sizeof(T)
discard gen[SomeInteger](3'u8)
