# An array of an empty object has size 0. It does not hide the size of the
# type that holds it: a large object is still passed by pointer.

import std/[assertions, syncio]

type
  Empty = object
  Big = object
    big: array[2_000_000, int]
    none: array[6, Empty]
  Small = object
    a: int
    none: array[2, array[3, Empty]]

var big = Big()
big.big[1_999_999] = 7
proc last(x: Big): int {.noinline.} = x.big[1_999_999]
echo last(big) # a copy of 16 MB does not fit on the stack

const
  EmptySize = sizeof(array[6, Empty])
  NestedSize = sizeof(array[5, array[0, int]])
  SmallSize = sizeof(Small)
var
  empty: array[6, Empty]
  nested: array[5, array[0, int]]
  small: Small
assert EmptySize == sizeof(empty)
assert NestedSize == sizeof(nested)
assert SmallSize == sizeof(small)
echo EmptySize, " ", NestedSize, " ", SmallSize == sizeof(int)
