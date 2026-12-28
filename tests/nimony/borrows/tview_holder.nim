# A type that only holds a view is no `.view` type: a `var` of it is an
# ordinary pointer, so a write to its other fields reaches the caller. A `var`
# of a `.view` type such as `openArray` is the view itself instead.

import std/[assertions, syncio]

type
  Reader = object
    data: openArray[byte]
    pos: int
  Box[T] = object
    x: T
    n: int
  D = distinct openArray[int]

func `[]`(d: D; i: int): int {.borrow.}

func reader(data: openArray[byte]): Reader = Reader(data: data, pos: 0)

func readU8(x: var Reader; v: var uint8): bool =
  if x.pos >= x.data.len: return false
  v = x.data[x.pos]
  inc x.pos
  true

proc bump(b: var Box[MutOpenArray[int]]) =
  inc b.n
  b.x[0] = b.n

proc bumpTup(t: var (int, MutOpenArray[int])) =
  inc t[0]
  t[1][0] = t[0]

proc main =
  var s = @[1'u8, 2, 3]
  var rd = reader(s)
  var v = 0'u8
  discard rd.readU8(v)
  discard rd.readU8(v)
  assert v == 2
  assert rd.pos == 2

  block:
    var a = [0, 0]
    var b = Box[MutOpenArray[int]](x: a.toMutOpenArray(0, 1), n: 5)
    bump b
    assert b.n == 6
    assert b.x[0] == 6
    assert a[0] == 6

  var a = [0, 0]
  var t = (10, a.toMutOpenArray(0, 1))
  bumpTup t
  assert t[0] == 11
  assert a[0] == 11
  assert D(a.toOpenArray(0, 1))[0] == 11
  echo "ok"

main()
