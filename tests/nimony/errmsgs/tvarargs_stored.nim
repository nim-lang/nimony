# The value of a `varargs` parameter can be used and passed on. A variable,
# tuple or array holds it only with a declared type.
proc inLet(xs: varargs[int]): int =
  let ys = xs
  ys.len
proc inVar(xs: varargs[int]) =
  var ys = xs
  ys[0] = 5
proc inBranch(xs: varargs[int]; other: openArray[int]): int =
  let ys = if xs.len > 0: xs else: other
  ys.len
proc inTuple(xs: varargs[int]): int = (xs, 1)[0].len
proc inNamedTuple(xs: varargs[int]): int = (a: xs, b: 1).a.len
proc inArray(xs: varargs[int]): int = [xs, xs][1].len
proc inGeneric[T](xs: varargs[T]): int =
  let ys = xs
  ys.len
proc pointedTo(xs: varargs[int]): int =
  let p = addr xs
  p[].len
template keep(x: untyped): int =
  let q = x
  q.len
proc throughTemplate(xs: varargs[int]): int = keep(xs)
template ofTemplate(xs: varargs[int]): int = [xs, xs][1].len
