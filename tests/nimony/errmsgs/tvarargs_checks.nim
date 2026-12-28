# A parameter after a `varargs[T]` slot is checked with its own argument.
{.feature: "staticContracts".}

type R = ref object
  x: int

proc read(xs: varargs[int]; r: R): int = r.x
proc write(xs: varargs[int]; r: var int) = r = 0
proc grow(xs: varargs[int]; s: var seq[int]) = s.add 3

proc maybeNil(r: nil R): int = read(1, 2, r)

proc iterated =
  var s = @[1, 2]
  for x in mitems(s):
    grow(x, s)

proc changedIndex(a: openArray[int]; i: int): int =
  var j = i
  result = 0
  if j >= 0 and j < a.len:
    write(1, 2, j)
    result = a[j]

discard maybeNil(R(x: 1))
iterated()
discard changedIndex([1, 2], 1)
