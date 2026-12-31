# Loop unswitching expands a loop temp in a condition into its definition. The
# symbols of that definition have the values they had at the definition, not
# those a later assignment gives them before the test.

import std/syncio

proc single(n, x, y: int): int {.noinline.} =
  var a = x
  var b = 0
  var j = 0
  result = 0
  while j < n:
    b = a * 3
    a = y - x
    if b < 50: result = result + 1
    j = j + 1

proc chain(n, x, y: int): int {.noinline.} =
  var a = x
  var j = 0
  result = 0
  while j < n:
    let b = a * 3
    let c = b + 1
    a = y - x
    if c < 50: result = result + 1
    j = j + 1

proc staleAndFresh(n, x, y: int): int {.noinline.} =
  # The same expression before and after the assignment: two different tests.
  var a = x
  var j = 0
  result = 0
  while j < n:
    let b = a * 3 + 1
    a = y - x
    let c = a * 3 + 1
    if b < 50: result = result + 1
    if c < 50: result = result + 10
    j = j + 1

echo single(1, 7, 100), " ", single(5, 7, 100)
echo chain(5, 7, 100)
echo staleAndFresh(5, 7, 100), " ", staleAndFresh(5, 100, 107)
