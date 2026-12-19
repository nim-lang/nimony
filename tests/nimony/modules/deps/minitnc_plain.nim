# No startup code: these globals have no value and a type without hooks, so
# they start out as zeroed static data (#3555).
import minitnc_code
when defined(nimony):
  {.feature: "assumeSync".}
type
  Place = object
    index, kind: int
  Pair[A, B] = object
    a: A
    b: B
var place: Place
var cells: array[4, int]
var pair: Pair[int, tuple[c: char, f: float]]
var perThread {.threadvar.}: Place
proc plain*(): int =
  var calls {.global.}: Place
  inc calls.index
  result = place.index + cells[3] + pair.a + perThread.kind + calls.index
