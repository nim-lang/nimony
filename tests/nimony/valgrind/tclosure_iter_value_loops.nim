# Several loops over one iterator value: they share its position, any of them may
# end the iterator while another still runs, and the value lives to the end of
# its scope, not of its last loop.
import std/syncio

type
  Tracked = object
    name: string
  Strings = iterator (): string {.closure.}
func `=wasMoved`(x: var Tracked) {.nodestroy, inline.} = zeroMem(addr x, sizeof(x))
func `=destroy`(t: Tracked) {.noSideEffect.} =
  if t.name.len > 0:
    {.cast(noSideEffect).}: echo "  destroy ", t.name

iterator count(n: int): int {.closure.} =
  for i in 0 ..< n: yield i

proc rest(v: iterator (n: int): int {.closure.}) =
  for x in v(3): echo "rest ", x

proc nested() =
  let v = count
  for a in v(3):
    echo "first ", a
    rest v

proc source(s: seq[string]): Strings =
  result = iterator (): string {.closure.} =
    for x in s.items: yield x

proc take(it: Strings; n: int): Strings =
  result = iterator (): string {.closure.} =
    var k = 0
    for x in it():
      yield x
      inc k
      if k >= n: break

proc combined() =
  let src = source(@["a long heap string, not inline 1", "a long heap string, not inline 2"])
  let t = take(take(src, 2), 1)
  for x in t(): echo "taken ", x
  for x in src(): echo "left ", x

proc captured() =
  let t = Tracked(name: "captured")
  iterator it(): int {.closure.} =
    yield t.name.len
  let v = it
  for x in v(): echo x
  echo "captured: loop done"

iterator guarded(n: int): int {.closure, sideEffect.} =
  try:
    yield n
    yield n + 1
  finally: echo "  finally ", n

proc replaced() =
  var v = guarded
  for x in v(1):
    echo x
    v = count

nested()
combined()
captured()
replaced()
