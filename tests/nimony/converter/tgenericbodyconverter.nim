# A converter inserted to match a type inside a generic routine (a return
# value, a typed `let`) is instantiated with the routine, not with its type
# parameters (#3293).
import std/syncio

type
  Foo*[T] = object
    data: array[10, T]

func data[T](x: Foo[T]): openArray[T] {.inline, establishesBorrow.} =
  x.data

func view[T](x: Foo[T]): int =
  let v: openArray[T] = x.data
  result = v.len

type
  Box[T] = object
    val: T

converter toBox[T](x: T): Box[T] = Box[T](val: x)

proc boxed[T](x: T): Box[T] =
  x

var f = Foo[int]()
f.data[3] = 7
let s = data(f)
echo s[3], " ", s.len
echo view(f)
echo boxed(5).val
