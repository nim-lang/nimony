# Each claim below is false for some input that meets the precondition, or
# reads a sum that may wrap. The proven side of #3059 is
# `tests/nimony/contracts/tnegindexnormalize.nim`.

{.feature: "staticContracts".}

proc unbounded(rank, axis: int) {.requires: rank >= 0 and axis < 0.} =
  {.assert: rank + axis >= 0.}

proc mayWrap(rank, axis: int) {.requires: rank >= 0 and axis >= -rank.} =
  # nothing bounds `axis` above: `rank + axis` wraps for `axis == high(int)`
  {.assert: 0 <= rank + axis.}

proc mayUnderflow(rank, axis: int) {.requires: rank > 0 and axis < 0 and axis >= -rank.} =
  # `axis - rank` is below `low(int)` for `rank == high(int)`, `axis == -rank`
  {.assert: axis - rank < 0.}

proc tooTight(rank, axis: int) {.requires: rank > 0 and axis < 0 and axis >= -rank.} =
  {.assert: rank + axis < rank - 1.}

func atLeastOne(rank, axis: int): int
  {.requires: rank >= 0 and axis >= -rank and axis < rank,
   ensures: result >= 1.} =
  result = if axis < 0: axis + rank else: axis

proc wrapping(a, b: int) =
  {.assume: a + b >= 0.}
  {.assert: a + b >= 0.}

proc stepped(rank, axis: int) {.requires: rank >= 0 and axis >= -rank and axis < 0.} =
  var x = axis
  x = x + 1
  {.assert: x + rank >= 2.}

proc loopMoves(rank: int) {.requires: rank >= 0.} =
  var a = 0
  {.assert: a >= -rank.}
  var i = 0
  while i < 10:
    {.invariant: i >= 0.}
    a = a - 1
    inc i
  {.assert: a >= -rank.}

proc negBound(n: int) {.requires: n >= 0 and n < 100.} =
  {.assert: -n >= -98.}

unbounded(1, -1)
mayWrap(3, -1)
mayUnderflow(3, -1)
tooTight(3, -1)
discard atLeastOne(3, 1)
wrapping(1, 2)
stepped(3, -1)
loopMoves(3)
negBound(5)
