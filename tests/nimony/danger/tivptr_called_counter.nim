# A loop over a global counter that a called proc advances too reads the element
# at the counter, not the one a pointer stepped once per round has reached.
# Without bounds checks: with them the loop is not rewritten.
import std/syncio

type
  Item = object
    a, b, c: int

var pos {.threadvar.}: int

proc skipThird() {.noinline.} =
  if pos == 2: pos = pos + 1

proc digits(items: array[8, Item]): int {.noinline.} =
  var d = items
  result = 0
  pos = 0
  while pos < 7:
    skipThird()
    result = result * 10 + d[pos].b
    pos = pos + 1

proc main() =
  var items = default(array[8, Item])
  for i in 0 ..< 8: items[i] = Item(b: i + 1)
  echo digits(items)

main()
