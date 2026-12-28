# where a `varargs` parameter is one value, a single element does not fit
proc f(xs: varargs[int]) =
  let b: openArray[int] = if xs.len > 0: xs else: 9
  discard (if xs.len > 0: xs else: 9).len
f(3, 4)
