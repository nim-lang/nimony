# `varargs[T]` and `openArray[T]` are one type for a method, so an override that
# differs there would take the calls that went to the method it overrides.
type
  C = ref object of RootObj
  D = ref object of C
  G[T] = ref object of RootObj
  H = ref object of G[int]

method m(c: C; xs: varargs[int]) {.base.} = discard
method m(c: D; xs: openArray[int]) = discard
method n(c: C; xs: openArray[int]) {.base.} = discard
method n(c: D; xs: varargs[int]) = discard
method g[T](c: G[T]; xs: varargs[T]) {.base.} = discard
method g(c: H; xs: openArray[int]) = discard

method ok(c: C; xs: varargs[int]; ys: openArray[int]) {.base.} = discard
method ok(c: D; xs: varargs[int]; ys: openArray[int]) = discard
