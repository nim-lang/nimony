# A statement pragma with too few arguments, the bare form included, is an
# arity error at the pragma, not a read past the pragma line.
proc main =
  var x = @[1, 2]
  {.linearObligation.}
  {.linearObligation(x).}
  {.assume.}
  {.link.}
  x[0] = 3

main()
