proc count*(xs: varargs[int]): int = xs.len
template viaLocal*(): int =
  let f: proc (xs: varargs[int]): int {.nimcall.} = count
  f(1, 2)
template apply*(f: proc (xs: varargs[int]): int {.nimcall.}; body: untyped): int =
  body
  f(1, 2, 3)
