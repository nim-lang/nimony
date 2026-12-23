# Pragmas attached to an expression are not a `{.pragmas.}: body` block.
type E = ref object of Exception
proc p() {.raises: E.} = discard
proc q() {.raises: E.} =
  try:
    p()
  except E {.used.}:
    discard
try:
  discard
except as e {.used.}:
  discard
let x = 1
discard (x {.used.})
