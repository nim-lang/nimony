# Array constructors whose elements divide or shift, stored to a computed row by a
# proc with many parameters. On x86-64 `div`, `mod` and `shl` need fixed registers.
import std/syncio

type
  Cell = object
    z: array[2, int]
    a: int
  Rows = object
    v: array[8, array[2, uint16]]
  Deep = object
    v: array[8, array[3, array[2, uint16]]]

# The row's address is in a register that the division overwrites.
proc divided(i, w, x, u, e: int; d: ptr UncheckedArray[Rows]; h: int; m: ptr UncheckedArray[int]; n, t, c, y: int): int {.noinline.} =
  var k = 1
  for j in 0 ..< 4:
    d[j and 3].v[u and 7] = [uint16(j mod 2), uint16(m[k and 7] - m[k and 7] + 9)]
    k = (k * 5 + j) and 63
  result = k + c + i + w + h

# The row's address leaves no register for the shift.
proc shifted(d: ptr UncheckedArray[Rows]; i, j, x, u, n, s, t, w, y: int): int {.noinline.} =
  d[i and 3].v[j and 7] = [uint16(x shl (n and 7)), uint16(u)]
  result = i + j + x + n + u + s + t + w + y

# The row's address is only in a register that the division overwrites.
proc deep(d: ptr UncheckedArray[Deep]; x, n, i, j, s, t, u, w, y: int): int {.noinline.} =
  d[i and 3].v[j and 7][1] = [uint16(x div n), uint16(x)]
  result = x + n + i + j + s + t + u + w + y

# The elements hold arrays: each is built in place, through its address.
proc cells(s, t, u, x, n, i: int; d: ptr UncheckedArray[array[2, Cell]]; w, y: int): int {.noinline.} =
  d[i and 3] = [Cell(z: default(array[2, int]), a: x div n), Cell(z: default(array[2, int]), a: x mod n)]
  result = i + x + n + s + t + u + w + y

proc show(r: array[4, Rows]) =
  for i in 0 ..< 4:
    for j in 0 ..< 8:
      if r[i].v[j][0] != 0'u16 or r[i].v[j][1] != 0'u16:
        echo i, " ", j, " ", r[i].v[j][0], " ", r[i].v[j][1]

proc runDivided =
  var r = default(array[4, Rows])
  var m = [3, 14, 15, 9, 26, 5, 35, 8]
  echo divided(26, 2, 50, 3, 34, cast[ptr UncheckedArray[Rows]](addr r[0]), 34, cast[ptr UncheckedArray[int]](addr m[0]), 24, 46, 26, 2)
  show r

proc runShifted =
  var r = default(array[4, Rows])
  echo shifted(cast[ptr UncheckedArray[Rows]](addr r[0]), 2, 5, 3, 9, 4, 1, 1, 1, 1)
  show r

proc runDeep =
  var r = default(array[4, Deep])
  echo deep(cast[ptr UncheckedArray[Deep]](addr r[0]), 77, 5, 2, 3, 1, 1, 1, 1, 1)
  for i in 0 ..< 4:
    for j in 0 ..< 8:
      for k in 0 ..< 3:
        if r[i].v[j][k][0] != 0'u16 or r[i].v[j][k][1] != 0'u16:
          echo i, " ", j, " ", k, " ", r[i].v[j][k][0], " ", r[i].v[j][k][1]

proc runCells =
  var c = default(array[4, array[2, Cell]])
  echo cells(1, 1, 1, 77, 5, 2, cast[ptr UncheckedArray[array[2, Cell]]](addr c[0]), 1, 1)
  for i in 0 ..< 4:
    echo c[i][0].z[0], " ", c[i][0].z[1], " ", c[i][0].a, " ", c[i][1].z[0], " ", c[i][1].z[1], " ", c[i][1].a

runDivided()
runShifted()
runDeep()
runCells()
