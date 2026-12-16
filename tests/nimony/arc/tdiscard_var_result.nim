# Discarding a `var T` result (explicitly or via `.discardable`) must not
# copy the referenced location.

import std/syncio

type
  Obj = object
    data: seq[int]
    dups: ptr int

proc `=dup`(x: Obj): Obj =
  inc x.dups[]
  result = Obj(data: x.data, dups: x.dups)

proc push(b: var Obj; x: int): var Obj {.discardable.} =
  b.data.add x
  b

proc pushTwice(b: var Obj; x: int): var Obj {.discardable.} =
  discard b.push(x)
  b.push(x)
  b

proc main =
  var dups = 0
  var o = Obj(data: @[], dups: addr dups)
  discard o.push(1)
  o.push(2)
  o.pushTwice(3)
  echo o.data.len, " ", dups

main()
