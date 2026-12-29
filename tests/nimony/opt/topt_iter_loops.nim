# The runtime calls of a loop over a coroutine iterator survive inlining: the
# environment of an iterator without one is a `nil` that the inlined
# `newJoin` counts references through, so it needs its type.
import std/syncio

iterator upto(n: int): int {.closure.} =
  for i in 0 ..< n: yield i

iterator passiveUpto(n: int): int {.passive.} =
  for i in 0 ..< n: yield i

proc direct =
  for x in upto(3): echo "direct ", x

proc viaValue =
  let it = upto
  for x in it(3): echo "value ", x

proc passive =
  for x in passiveUpto(3): echo "passive ", x

proc passiveInPassive {.passive.} =
  for x in passiveUpto(3): echo "passive in passive ", x

direct()
viaValue()
passive()
passiveInPassive()
