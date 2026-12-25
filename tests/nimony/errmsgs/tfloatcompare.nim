{.feature: "staticContracts".}
# A fact is `a <= b + c` over the integers: `0 < d` is not `1 <= d` for a float,
# and NaN is on neither side of a comparison.
proc strict(d: float) =
  if d > 0:
    {.assert: d >= 1.}

proc opposite(d: float) =
  if d < 0: return
  {.assert: d >= 0.}

proc equal(a: float) =
  let b = a
  {.assert: a == b.}

proc atLeastOne(d: float) {.requires: d >= 1.} = discard

proc call(d: float) =
  if d > 0: atLeastOne d
