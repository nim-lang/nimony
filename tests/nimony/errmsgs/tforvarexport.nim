for i* in 0..2:
  discard

# A nested routine with an export marker is an error, not a crash when it is
# called (llms#651).
proc outer() =
  proc p*() = discard
  p()
  let f = p

outer()
