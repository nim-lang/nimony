# Normalizing a negative axis (#3059): `axis + rank` under `axis < 0` and
# `-rank <= axis`. Neither `-rank <= axis` nor `0 <= rank + axis` relates two
# locations by a difference, which is all `a <= b + c` states; the prover's
# twin locations (`-x` for `x`, `inferle`) make them differences. The false
# claims next to these are in `tests/nimony/errmsgs/tnegindexnormalize.nim`.

{.feature: "staticContracts".}

import std/syncio

func resolveAxis(rank, axis: int): int
  {.requires: rank >= 0 and axis >= -rank and axis < rank,
   ensures: result >= 0 and result < rank.} =
  result = if axis < 0: axis + rank else: axis

func resolveAxisRet(rank, axis: int): int
  {.requires: rank >= 0 and axis >= -rank and axis < rank,
   ensures: result >= 0 and result < rank.} =
  if axis < 0:
    return axis + rank
  return axis

func resolveAxisNeg(rank, axis: int): int
  {.requires: rank > 0 and axis < 0 and rank + axis >= 0 and rank + axis < rank,
   ensures: result >= 0 and result < rank.} =
  return rank + axis

func resolveAxisAssumed(rank, axis: int): int
  {.requires: rank >= 0 and axis >= -rank and axis < rank,
   ensures: result >= 0 and result < rank.} =
  if axis < 0:
    {.assume: axis + rank >= 0 and axis + rank < rank.}
    return axis + rank
  return axis

proc negLe(rank, axis: int): int {.requires: rank >= 0 and axis >= -rank.} =
  {.assert: axis >= -rank.}
  {.assert: -rank <= axis.}
  result = rank + axis

proc addBounds(rank, axis: int): int
    {.requires: rank > 0 and axis < 0 and axis >= -rank.} =
  {.assert: rank + axis >= 0.}
  {.assert: rank + axis < rank.}
  result = rank + axis

proc stepped(rank, axis: int): int
    {.requires: rank >= 0 and axis >= -rank and axis < 0.} =
  var x = axis
  x = x + 1
  {.assert: x + rank >= 1.}
  result = x + rank

proc negated(n: int): int {.requires: n >= 0 and n < 100.} =
  {.assert: -n <= 0.}
  {.assert: -n >= -99.}
  result = -n

var a: array[4, int] = [10, 20, 30, 40]
echo a[resolveAxis(4, -1)], " ", a[resolveAxis(4, 1)]
echo a[resolveAxisRet(4, -4)], " ", a[resolveAxisNeg(4, -2)], " ", a[resolveAxisAssumed(4, -3)]
echo negLe(3, -1), " ", addBounds(3, -1), " ", stepped(3, -2), " ", negated(7)
