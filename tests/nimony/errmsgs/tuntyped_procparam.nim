# a proc parameter without type, default value or `using` entry, in an
# untyped template that is never expanded
template outer() {.untyped.} =
  proc inner(x) = discard
