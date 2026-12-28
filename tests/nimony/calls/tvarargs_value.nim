import std/syncio

# The value of a `varargs[int]` parameter is an `openArray[int]`.

proc f(xs: varargs[int]) =
  let a: array[2, openArray[int]] = [xs, xs]
  echo a.len, " ", a[1].len
  let b: array[2, openArray[int]] = [xs, [7, 8, 9].toOpenArray(0, 1)]
  echo b.len, " ", b[1].len
  let c: openArray[int] = case xs.len
    of 0: xs
    of 1: [5, 6].toOpenArray(0, 1)
    else: xs
  echo c.len

f()
f(1)
f(1, 2, 3)

# A copy needs a declared type, see `errmsgs/tvarargs_forwarded.nim`.
proc pick(xs: openArray[int]): string = "openArray"
proc pick(xs: varargs[int]): string = "varargs"

proc declared(xs: varargs[int]; other: seq[int]; first: bool) =
  let a: openArray[int] = xs
  var b: openArray[int] = xs
  echo pick(a), " ", pick(b)
  b = toOpenArray(other, 0, 0)
  echo pick(b), " ", b.len
  let t: (openArray[int], int) = (xs, 1)
  echo pick(t[0]), " ", pick(if first: toOpenArray(other, 0, 0) else: xs)

declared(1, 2, @[3], true)

# Used in place, it needs no type.
template sum(x: untyped): int =
  var r = 0
  for y in x: r += y
  r
proc used(xs: varargs[int]) =
  for x in xs: echo x
  for i, x in xs: echo i, " ", x
  var copy = @xs
  copy.add 9
  echo copy.len, " ", xs[0], " ", (xs.len, xs[1])[1], " ", sum(xs)

used(4, 5)
