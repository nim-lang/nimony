# A value passed to a `typed` parameter that is used as a statement, and the
# value of a `typed` template, are reported at the call, not in the template.

proc val(x: int): int = x + 1

template onlyIf(c: bool; body: typed) =
  if c: body

template same(x: typed): typed = x

onlyIf(true, val(1))
same(val(2))
