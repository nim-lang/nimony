import std/syncio

template foo(x: varargs[string, `$`]) =
  for e in unpack():
    echo e

type A = enum a0, a1, a2
type B = enum b0, b1, b2

foo(a0, b2)

proc p(x: openArray[int]) = echo "openArray"
proc p(x: varargs[int]) = echo "varargs"
proc q(x: openArray[int]) = p(x) # exact match only for `openArray`
q([1, 2])
p(1, 2)

type MyInt = distinct int
converter toMy(x: int): MyInt = MyInt(x)
proc r(y: MyInt; x: openArray[int]) = echo "openArray"
proc r(y: MyInt; x: varargs[int]) = echo "varargs"
proc q2(x: openArray[int]) = r(3, x) # `3` takes the converter retry
q2([1, 2])
