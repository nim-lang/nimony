# A `varargs[untyped]` parameter stands for all its arguments: where one
# expression is needed, it takes exactly one.
template bindTo(xs: varargs[untyped]) {.untyped.} =
  let a {.used.} = xs
bindTo(1)
bindTo()
template negate(xs: varargs[untyped]): bool {.untyped.} =
  not (xs)
discard negate(true, false)
