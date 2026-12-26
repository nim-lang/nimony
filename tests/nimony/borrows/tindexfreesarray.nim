# An array that a call returned by address is read after the index is known,
# so the index must not free it.
import std/syncio
type
  A = array[4, int]
  Row = object
    cells: A
    tag: int
  Grid = object
    rows: seq[Row]
    cur: int

proc clear(s: var seq[A]): int =
  s = @[]
  result = 1

proc drop(g: var Grid): int =
  g.rows = @[]
  result = 2

proc advance(n: var int): int =
  inc n
  result = n

proc readFreed(): int =
  var s = @[[42, 43, 44, 45]]
  result = s[0][clear(s)]           # refused

proc writeFreed() =
  var s = @[[42, 43, 44, 45]]
  s[0][clear(s)] = 1                # refused

proc fieldFreed(): int =
  var g = Grid(rows: @[Row(cells: [1, 2, 3, 4], tag: 0)], cur: 0)
  result = g.rows[0].cells[drop(g)] # refused

proc fine(): int =
  var g = Grid(rows: @[Row(cells: [1, 2, 3, 4], tag: 0)], cur: 0)
  result = g.rows[0].cells[advance(g.cur)] # writes another field
  var a = [[1, 2], [3, 4]]
  var n = 0
  result = result + a[1][advance(n)]
  var s = @[[42, 43, 44, 45]]
  let i = clear(s)
  result = result + (if s.len > 0: s[0][i] else: 0)

echo readFreed(), fine(), fieldFreed()
writeFreed()
