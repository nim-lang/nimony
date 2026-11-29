# A suffixed literal and a conversion to another type are values: a `var`
# parameter or `inc` would write into a temporary.
proc p(x: var int8) = inc x
proc main =
  var x = 1
  p(5'i8)
  inc int8(x)
main()
