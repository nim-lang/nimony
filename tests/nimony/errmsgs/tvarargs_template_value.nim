# A `varargs` parameter of a template stands for all its arguments. Where one
# expression is needed, there has to be exactly one.
template bindTo(xs: varargs[untyped]) {.untyped.} =
  let a {.used.} = xs
bindTo(1)
bindTo()

# an operand is one expression
template plusOne(xs: varargs[int]): int {.untyped.} = xs + 1
discard plusOne(1)
discard plusOne(1, 2)

# so is what an implicit conversion takes
proc join(x: openArray[int]): string = "joined"
template texts(xs: varargs[string, join]) =
  for x in unpack():
    let s {.used.}: string = x
template textsW(xs: varargs[int]) = texts(xs)
textsW(3, 4)
