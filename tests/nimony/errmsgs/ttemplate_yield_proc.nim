# A template's `yield` is checked where it expands: outside an iterator it is an error.
template y(e: untyped) = yield e
proc p() =
  y 1
p()
