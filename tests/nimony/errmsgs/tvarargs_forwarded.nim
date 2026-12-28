# A `varargs` parameter that is passed on fits the `varargs` and the `openArray`
# overload equally well.
func pick(x: openArray[int]): string = "oa"
func pick(x: varargs[int]): string = "va"

func direct(xs: varargs[int]): string = pick(xs)
func branch(xs: varargs[int]): string =
  pick(if xs.len > 0: xs else: xs)
func localTemplate(xs: varargs[int]): string =
  template t(): string = pick(xs)
  t()
template declares(): string =
  proc inner(xs: varargs[int]): string = pick(xs)
  inner(1)
discard declares()
template ofTemplate(xs: varargs[int]): string = pick(xs)
