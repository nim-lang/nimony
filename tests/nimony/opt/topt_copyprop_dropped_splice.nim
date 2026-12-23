# `b` is a copy of the temporary that holds `a + p`. The write to `a` left the
# temporary alive, so copyprop put the read of `b` in the branch back, after it
# had deleted `b`.
import std/syncio

proc constCond(p: int) =
  var a = p + p
  var b = (if true: a + p else: a - p)
  if ord(false) != 0:
    a = b
  echo b

proc runtimeCond(p1: float) =
  var a6 = p1 + p1
  var a7 = (if false: -1.0 else: (a6 + a6))
  var y = p1
  if p1 < 0.0:
    y = a7
    a6 = p1
  echo a6, " ", a7, " ", y

proc chain(p: int) =
  var a = p + p
  var b = (if true: a + p else: a - p)
  var c = b
  if p > 3:
    a = c
  echo a, " ", b, " ", c

constCond(5)
runtimeCond(-1.5)
chain(5)
chain(1)
