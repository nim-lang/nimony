# A bare `pragma` or `plugin` has no argument: an arity error at the pragma,
# not a read of the next pragma on the line or of the line's end.
proc main =
  var x = 1
  {.pragma, emit: "/*a*/".}
  {.pragma.}
  {.plugin.}
  x = 2

main()
