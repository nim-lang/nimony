# `procCall` takes a call of a proc or method; any other operand is an error
# (llms#616).
proc m(x: int) = discard
template t(x: int) = m(x)

proc g(x: int) =
  procCall t(x)
  procCall m
