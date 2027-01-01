for i* in 0..2:
  discard

# A nested routine with an export marker is an error, not a crash when it is
# called (llms#651).
proc outer() =
  proc p*() = discard
  p()
  let f = p

outer()

# A nested local with an export marker is reported once, not at every use
# (llms#751).
proc locals() =
  var x* = 1
  discard x
  type O* = object
    a: int
  let o = O(a: x)
  discard o.a

locals()

template declarePublic() =
  proc generated*(): int = 42

proc localExpansion() =
  declarePublic()

localExpansion()
