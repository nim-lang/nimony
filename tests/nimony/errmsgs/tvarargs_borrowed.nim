# The value of a `varargs` parameter is borrowed, as that of an `openArray`.
proc write(xs: varargs[int]) =
  var ys: openArray[int] = xs
  ys[0] = 5
write(1)
