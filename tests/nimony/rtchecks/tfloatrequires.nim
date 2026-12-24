# `0 < d` does not prove `1 <= d` for a float, so the check stays.
proc atLeastOne(d: float) {.requires: d >= 1.} = discard

proc call(d: float) =
  if d > 0: atLeastOne d

call 0.5
