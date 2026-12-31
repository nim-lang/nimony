# The address of a stored constructor is held in a register while its elements are
# evaluated, here in procs with more values than registers. On x86-64 `div`, `mod` and
# `shl` overwrite fixed ones.
import std/syncio

type
  Q = object
    z: array[2, int]
    a, b: int
  Nested = array[2, array[2, array[2, Q]]]
  Deep = object
    h: int
    q: Q
    t: int
    r: array[2, Q]
    s: Q
  Wide = object
    z: array[3, int]
    p, q: uint8
  Square = array[2, array[2, Wide]]
  DistinctSquare = distinct Square
  Squares = object
    v: array[8, Square]
  DistinctSquares = object
    v: array[8, DistinctSquare]

# The elements are built in place: the address of each is held as well.
proc nested(d: ptr UncheckedArray[Nested]; i, x, n: int) {.noinline.} =
  d[i and 3] = [[[Q(z: default(array[2, int]), a: x div n, b: x mod n), Q(z: default(array[2, int]), a: x div n, b: x mod n)],
                 [Q(z: default(array[2, int]), a: x div n, b: x mod n), Q(z: default(array[2, int]), a: x div n, b: x mod n)]],
                [[Q(z: default(array[2, int]), a: x div n, b: x mod n), Q(z: default(array[2, int]), a: x div n, b: x mod n)],
                 [Q(z: default(array[2, int]), a: x div n, b: x mod n), Q(z: default(array[2, int]), a: x div n, b: x mod n)]]]

# The index is scaled in the register of the address.
proc deep(i, x, y: int; d: ptr UncheckedArray[Deep]; u, n, s, w, t: int): int {.noinline.} =
  d[x and 3] = Deep(h: y div t, q: Q(z: default(array[2, int]), a: t shl (w and 7), b: x div t), t: i mod n,
                    r: [Q(z: default(array[2, int]), a: (i div x) + (n shr (x and 3)), b: x div y),
                        Q(z: default(array[2, int]), a: w shl (y and 7), b: (x div i) + (i shr (s and 3)))],
                    s: Q(z: default(array[2, int]), a: t, b: x div u))
  result = i + x + y + u + n + s + w + t

# No register is left for the elements unless the locals leave one.
proc full(dst: ptr UncheckedArray[Squares]; n, a, b, c, d, e, f, g, h, i: int): int {.noinline.} =
  var x = 20
  var k = 0
  for i in 0 ..< n:
    dst[k].v[i and 7] = [[Wide(z: default(array[3, int]), p: uint8(3), q: 1'u8), Wide(z: default(array[3, int]), p: uint8(x shl (n and 3)), q: 1'u8)],
                         [Wide(z: default(array[3, int]), p: uint8(x), q: 2'u8), Wide(z: default(array[3, int]), p: uint8(4), q: 1'u8)]]
    x = x + a
    k = k + a
  result = a + b + c + d + e + f + g + h + i

# The same under a `cast`.
proc converted(dst: ptr UncheckedArray[DistinctSquares]; n, a, b, c, d, e, f: int): int {.noinline.} =
  var x = 20
  var k = 0
  for i in 0 ..< n:
    dst[i].v[3] = cast[DistinctSquare]([[Wide(z: default(array[3, int]), p: uint8(3), q: 1'u8), Wide(z: default(array[3, int]), p: uint8(x shl (n and 3)), q: 1'u8)],
                                        [Wide(z: default(array[3, int]), p: uint8(x), q: 2'u8), Wide(z: default(array[3, int]), p: uint8(4), q: 1'u8)]])
    x = x + a
    k = k + a
  result = a + b + c + d + e + f

# The row of a global, without a division or shift.
var grid = default(array[4, array[4, array[3, int64]]])

proc globalRow(a, b, c, d, e, f, g, h: int): int {.noinline.} =
  var acc = 0
  var k = 0
  {.cast(assumeSync).}:
    grid[3][3] = [int64(g), int64(g), int64(f)]
    k = k
  result = acc

proc show(s: Square; i: int) =
  echo i, " ", s[0][0].p, " ", s[0][1].p, " ", s[1][0].p, " ", s[1][1].p, " ", s[1][0].q, " ", s[1][1].z[2]

proc runNested =
  var r = default(array[4, Nested])
  nested(cast[ptr UncheckedArray[Nested]](addr r[0]), 2, 77, 5)
  for i in 0 ..< 2:
    for j in 0 ..< 2:
      for k in 0 ..< 2:
        echo r[2][i][j][k].a, " ", r[2][i][j][k].b, " ", r[2][i][j][k].z[1], " ", r[1][i][j][k].a

proc runDeep =
  var g = default(array[4, Deep])
  echo deep(16, 57, 24, cast[ptr UncheckedArray[Deep]](addr g[0]), 36, 54, 7, 31, 33)
  echo g[1].h, " ", g[1].q.a, " ", g[1].q.b, " ", g[1].t, " ", g[1].s.a, " ", g[1].s.b
  echo g[1].r[0].a, " ", g[1].r[0].b, " ", g[1].r[1].a, " ", g[1].r[1].b

proc runFull =
  var s = default(array[8, Squares])
  echo full(cast[ptr UncheckedArray[Squares]](addr s[0]), 4, 1, 2, 3, 4, 5, 6, 7, 8, 9)
  for i in 0 ..< 5: show s[i].v[i], i

proc runConverted =
  var s = default(array[8, DistinctSquares])
  echo converted(cast[ptr UncheckedArray[DistinctSquares]](addr s[0]), 4, 1, 2, 3, 4, 5, 6)
  for i in 0 ..< 5: show Square(s[i].v[3]), i

runNested()
runDeep()
runFull()
runConverted()
echo globalRow(1, 2, 3, 4, 5, 6, 7, 8)
echo grid[3][3][0], " ", grid[3][3][1], " ", grid[3][3][2]
