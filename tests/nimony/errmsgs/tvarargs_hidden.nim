# the hidden varargs parameter cannot be named
proc top(f: cstring) {.varargs.} =
  discard vanon
top("a", 1)
