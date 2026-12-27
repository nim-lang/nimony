# The length contracts of the seq routines (#3593) hold for ordinary uses
# without a run-time check.

{.feature: "staticContracts".}

import std/syncio

type
  Obj = object
    data: seq[string]

proc clear(o: var Obj) = o.data.shrink(0)

proc dropLast[T](s: var seq[T]) =
  if s.len > 0: s.shrink(s.len - 1)

proc main =
  var s = newSeq[int](3)
  s.setLen(5)
  s.dropLast()
  echo s.len
  s.grow(s.len, 1)
  s.grow(s.len + 2, 1)
  echo s.len
  var t = newSeqOf[int](s.len, 7)
  echo t.len
  if t.len > 0: t.del(0)
  echo t.len
  t.setLen(0)
  echo t.len
  var o = Obj(data: @["a", "b"])
  o.clear()
  echo o.data.len

main()
