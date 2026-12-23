# issue #3483: writing through a `var T` accessor whose first parameter is a
# `ptr`/`ref`: the pointer's target is writable even when the pointer is a `let`
{.feature: "assumeSync".}
import std/syncio

type
  P = object
    items: seq[int]
  Id = object
    i: int

var store = P(items: @[1, 2, 3])

proc item(p: ptr P; i: int): var int = p.items[i]
proc item(p: ref P; i: int): var int = p.items[i]
proc poolFor(id: Id): ptr P = addr store

let p = addr store
item(p, 1) = 5
echo store.items[1]

item(addr store, 2) = 6
echo store.items[2]

let id = Id(i: 0)
item(poolFor(id), id.i) = 7
echo store.items[0]

let r = (ref P)(items: @[0, 0])
item(r, 1) = 8
echo r.items[1]
