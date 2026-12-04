# A routine returning a `distinct openArray` must pass its first parameter by
# reference, like one returning a plain `openArray` does: otherwise the view
# points into the callee's copy of it (#3251). A nominal type that holds a
# view must be marked `.view`; a generic instance holding one becomes a view,
# and so is a tuple or an array that holds one.

import std/[assertions, syncio]

type
  View {.view.} = distinct openArray[int]
  AliasView = View
  GenView[T] {.view.} = distinct openArray[T]
  Box[T] = object
    x: T

func `[]`(x: View, i: int): int {.borrow.}

func view(a: array[2, int]): View =
  View(a.toOpenArray(0, 1))

func aliasView(a: array[2, int]): AliasView =
  View(a.toOpenArray(0, 1))

func genView(a: array[2, int]): GenView[int] =
  GenView[int](a.toOpenArray(0, 1))

func boxView(a: array[2, int]): Box[openArray[int]] =
  Box[openArray[int]](x: a.toOpenArray(0, 1))

func tupView(a: array[2, int]): (int, openArray[int]) =
  (1, a.toOpenArray(0, 1))

func arrView(a: array[2, int]): array[1, openArray[int]] =
  [a.toOpenArray(0, 1)]

func clobber(a: int): int {.noinline.} =
  var x = default(array[16, int])
  for i in 0..15: x[i] = a
  x[a]

func sum(v: View): int =
  discard clobber(7)
  v[0] + v[1]

proc sumGen(v: GenView[int]): int =
  discard clobber(7)
  let o = openArray[int](v)
  o[0] + o[1]

func sumBox(v: Box[openArray[int]]): int =
  discard clobber(7)
  v.x[0] + v.x[1]

func sumTup(v: (int, openArray[int])): int =
  discard clobber(7)
  v[1][0] + v[1][1]

func sumArr(v: array[1, openArray[int]]): int =
  discard clobber(7)
  v[0][0] + v[0][1]

for i in 0 ..< 2:
  assert sum(view([i, 1])) == i + 1
  assert sum(aliasView([i, 1])) == i + 1
  assert sumGen(genView([i, 1])) == i + 1
  assert sumBox(boxView([i, 1])) == i + 1
  assert sumTup(tupView([i, 1])) == i + 1
  assert sumArr(arrView([i, 1])) == i + 1
echo "ok"
