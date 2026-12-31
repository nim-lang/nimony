# An array may be empty and its index range may start below 0; only a negative
# length is refused (errmsgs/tnegarraylen).
import std/syncio

type
  Signed = enum sa = -2, sb, sc
  Below = range[-5 .. -3]
  Box[N: static int] = object
    data: array[N - 3, int]

const zero = 0

proc len3[N: static int](): int =
  var x {.noinit.}: array[N - 3, int]
  x.len

proc lenOf[I](): int =
  var x {.noinit.}: array[I, int]
  x.len

var
  a: array[0, int]
  b: array[zero, int]
  c: array[3 .. 2, int]
  d: array[Below, int]
  e: array[-3 .. 2, int]
  f: array[Signed, int]
  g: Box[3]
d[-4] = 7
e[-3] = 8
f[sa] = 9
echo a.len, " ", b.len, " ", c.len, " ", d.len, " ", e.len, " ", f.len, " ", g.data.len
echo d[-4], " ", e[-3], " ", f[sa]
echo len3[3](), " ", len3[5](), " ", lenOf[Below](), " ", lenOf[Signed]()
echo compiles(default(array[0, int])), " ", compiles(default(array[-1, int]))
