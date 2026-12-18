# A template reaches its `varargs` arguments only through `unpack()`
# (llms#967): any other use of the parameter is an error.
template count(xs: varargs[int]): int = xs.len
template each(xs: varargs[int]) =
  for x in xs: discard x
template pair(xs: varargs[untyped]): untyped = (xs, 1)
template setOf(xs: varargs[untyped]): untyped = {xs, 'c'}
template arr(xs: varargs[untyped]): untyped = [xs, 1]
template sq(xs: varargs[typed]): untyped = @[xs, 1]
template fwd(xs: varargs[int]): int = count(xs)
template loose(xs: varargs[untyped]) {.untyped.} = discard (xs, 1)
template nested(xs: varargs[int]) =
  proc p(): int = xs.len
  discard p()
template empty(xs: varargs[int]; last: int): int = xs.len + last
template ok(xs: varargs[int]): int =
  var s = 0
  for x in unpack(): s += x
  s
discard count(1, 2)
each(1, 2)
discard pair(4, 6)
discard setOf('a', 'b')
discard arr(4, 6)
discard sq(4, 6)
discard fwd(1)
loose(1, 2)
nested(1, 2)
discard empty(last = 1)
discard ok(1, 2)
