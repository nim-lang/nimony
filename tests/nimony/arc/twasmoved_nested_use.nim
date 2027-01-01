# issue #3676: a `=wasMoved(s); =destroy(s)` pair must not be elided when a
# nested block uses `s` in between, whatever other blocks follow that use.
import std/syncio

iterator twice(s: seq[int]): int =
  let keep = s
  for i in 1 .. 2:
    yield keep[0]

proc viaIterator =
  var s = @[7, 8, 9]
  for x in twice(uncheckedBorrow(s)): # `twice` copies `s` before it yields
    s = @[1, 2, 3]
    if x != 7: quit "wrong"
  echo "ok"

type
  Res = object
    id: int

proc `=destroy`(x: Res) =
  if x.id != 0: echo "destroy ", x.id
proc `=wasMoved`(x: var Res) = x.id = 0
proc `=copy`(dest: var Res; src: Res) {.error.}
proc `=dup`(x: Res): Res {.error.}

proc inLoop(n: int) =
  var s = Res(id: 1)
  let keep = s # moves
  var i = 0
  while i < n:
    s = Res(id: 10 + i)
    if i == 5: echo "never"
    inc i
  echo "keep ", keep.id

proc inBranch(cond: bool) =
  var s = Res(id: 2)
  let keep = s # moves
  if cond:
    s = Res(id: 20)
    if keep.id == 5: echo "never"
  echo "keep ", keep.id

viaIterator()
inLoop(2)
inBranch(true)
inBranch(false)
