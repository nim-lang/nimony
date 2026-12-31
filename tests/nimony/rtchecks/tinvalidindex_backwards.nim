# `^0` is one past the end of the array
import std/assertions

proc write(a: var array[3, int]; i: int) =
  a[^i] += 1

var a = [1, 2, 3]
write a, 1
assert a[2] == 4
write a, 0
