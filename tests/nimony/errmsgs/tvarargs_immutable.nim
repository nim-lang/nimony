# A `let` cannot be passed to a `var` parameter after a `varargs[T]` slot.
proc write(xs: varargs[int]; r: var int) = r = 5

proc immutable =
  let c = 1
  write(1, c)

immutable()
