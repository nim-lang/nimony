# A load of a pointer through a spilled index (planetis-m/nimony-bugs-llms#1472):
# with six other live locals the index is reloaded into the register of the result,
# which is a pointer by then. The `bool` and the `uint8` are read the same way.
import std/syncio

type
  Row = object
    id: int
    data: ptr UncheckedArray[int]
    ok: bool
    small: uint8
  Table = object
    i, j: int
    rows: ptr UncheckedArray[Row]
  Cell = object
    a, b: int
  GRow = object
    cells: ptr UncheckedArray[int]
    n: int
  Grid = object
    r, c: int
    rows: ptr UncheckedArray[GRow]

proc ptrv(t: ptr Table; n: int): int {.noinline.} =
  var a = n + 1
  var b = n + 2
  var c = n + 3
  var d = n + 4
  var e = n + 5
  var f = n + 6
  result = 0
  for r in 0 ..< 3:
    result = result + t.rows[t.j].data[t.i]
    a = a * 3 + b
    b = b * 4 + c
    c = c * 5 + d
    d = d * 6 + e
    e = e * 7 + f
    f = f * 8 + a
  result = result + a + b + c + d + e + f

proc boolv(t: ptr Table; n: int): int {.noinline.} =
  var a = n + 1
  var b = n + 2
  var c = n + 3
  var d = n + 4
  var e = n + 5
  var f = n + 6
  result = 0
  for r in 0 ..< 3:
    if t.rows[t.j].ok: result = result + 3
    a = a * 3 + b
    b = b * 4 + c
    c = c * 5 + d
    d = d * 6 + e
    e = e * 7 + f
    f = f * 8 + a
  result = result + a + b + c + d + e + f

proc bytev(t: ptr Table; n: int): int {.noinline.} =
  var a = n + 1
  var b = n + 2
  var c = n + 3
  var d = n + 4
  var e = n + 5
  var f = n + 6
  result = 0
  for r in 0 ..< 3:
    result = result + int(t.rows[t.j].small)
    a = a * 3 + b
    b = b * 4 + c
    c = c * 5 + d
    d = d * 6 + e
    e = e * 7 + f
    f = f * 8 + a
  result = result + a + b + c + d + e + f

proc intv(t: ptr Table; n: int): int {.noinline.} =
  var a = n + 1
  var b = n + 2
  var c = n + 3
  var d = n + 4
  var e = n + 5
  var f = n + 6
  result = 0
  for r in 0 ..< 3:
    result = result + t.rows[t.j].id
    a = a * 3 + b
    b = b * 4 + c
    c = c * 5 + d
    d = d * 6 + e
    e = e * 7 + f
    f = f * 8 + a
  result = result + a + b + c + d + e + f

proc store(g: ptr Grid; v0: int): int {.noinline.} =
  var a = v0 + 1
  var b = v0 + 2
  var c = v0 + 3
  var d = v0 + 4
  var e = v0 + 5
  var f = v0 + 6
  for k in 0 ..< 3:
    inc g.rows[g.r].cells[g.c], v0
    a = a * 3 + b
    b = b * 4 + c
    c = c * 5 + d
    d = d * 6 + e
    e = e * 7 + f
    f = f * 8 + a
  result = a + b + c + d + e + f

var data = [4, 5, 6]
var rows = [Row(id: 1, data: cast[ptr UncheckedArray[int]](addr data), ok: false, small: 9'u8),
            Row(id: 2, data: cast[ptr UncheckedArray[int]](addr data), ok: true, small: 200'u8)]
var t = Table(i: 2, j: 1, rows: cast[ptr UncheckedArray[Row]](addr rows))
echo ptrv(addr t, 1)
echo boolv(addr t, 1)
echo bytev(addr t, 1)
echo intv(addr t, 1)
var cells = [10, 20, 30]
var gr = [GRow(cells: nil, n: 0), GRow(cells: cast[ptr UncheckedArray[int]](addr cells), n: 3)]
var g = Grid(r: 1, c: 2, rows: cast[ptr UncheckedArray[GRow]](addr gr))
echo store(addr g, 7), " ", cells[0], " ", cells[1], " ", cells[2]
