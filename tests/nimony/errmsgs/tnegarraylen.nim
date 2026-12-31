# The length of an array type is never negative, however it is written.
const m = -3
var a: array[-3, int]
var b: array[m, int]
var c: array[low(int), int]

# a range below the empty one, `lo .. lo-1`:
type R = range[5..2]
var d: array[5..2, int]
var e: array[R, int]

# negative only in the instance:
type Box[N: static int] = object
  data: array[N - 3, int]
var f: Box[1]

proc fill[N: static int]() =
  var x {.noinit.}: array[N - 3, int]
fill[2]()

# too large for an `int` stays an error of its own:
var g: array[9223372036854775808'u64, int8]
