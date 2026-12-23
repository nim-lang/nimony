# A counted loop over a hook goes away together with the hook when the hook is
# trivial (#3545). `huge` would run for years otherwise.

import std / syncio

type
  Noisy = object
    id: int

proc `=destroy`(x: Noisy) =
  if x.id != 0: echo "destroy ", x.id

proc `=wasMoved`(x: var Noisy) =
  x.id = 0

const Huge = high(int) - 1

proc huge[T](p: ptr UncheckedArray[T]) =
  var i = 0
  while i < Huge:
    `=destroy`(p[i])
    inc i

proc hugeNodestroy[T](p: ptr UncheckedArray[T]) {.nodestroy.} =
  var i = Huge
  while i >= 0:
    `=destroy`(p[i])
    dec i

proc hugeNested[T](p: ptr UncheckedArray[T]) =
  var i = 0
  while i < Huge:
    var j = 0
    while j < Huge:
      `=destroy`(p[j])
      inc j
    inc i

proc counterIsRead[T](p: ptr UncheckedArray[T]; n: int): int =
  # the counter's final value is needed: the loop stays
  var i = 0
  while i < n:
    `=destroy`(p[i])
    inc i
  result = i

proc otherEffect[T](p: ptr UncheckedArray[T]; n: int): int =
  result = 0
  var i = 0
  while i < n:
    `=destroy`(p[i])
    result = result + 2
    inc i

proc destroyAll[T](p: ptr UncheckedArray[T]; n: int) {.nodestroy.} =
  var i = 0
  while i < n:
    `=destroy`(p[i])
    inc i

proc main() =
  var a = [1, 2, 3]
  let p = cast[ptr UncheckedArray[int]](addr a)
  huge p
  hugeNodestroy p
  hugeNested p
  echo counterIsRead(p, 3), " ", otherEffect(p, 3)

  var b = [Noisy(id: 1), Noisy(id: 2)]
  destroyAll(cast[ptr UncheckedArray[Noisy]](addr b), 2)
  b[0].id = 0
  b[1].id = 0

  var s = @[1, 2, 3, 4]
  s.shrink 2
  echo s.len, " ", s[1]
  var t = @["a", "b", "c"]
  t.shrink 1
  echo t.len, " ", t[0]

main()
