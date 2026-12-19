# A `.closure` iterator nobody resumes any more is closed: resumed at its
# `yield` and returned from there, so its body destroys what it holds, each
# local once, and only the locals already declared. A direct call is closed
# when its loop is left; an iterator value when the last copy of it goes.
import std/syncio
type Tracked = object
  name: string
func `=wasMoved`(x: var Tracked) {.nodestroy, inline.} = zeroMem(addr x, sizeof(x))
func `=destroy`(t: Tracked) {.noSideEffect.} =
  if t.name.len > 0:
    {.cast(noSideEffect).}: echo "  destroy ", t.name

iterator steps(tag: string): int {.closure.} =
  var a = Tracked(name: tag & ".a")
  yield 1
  var b = Tracked(name: tag & ".b")
  yield 2
  discard a.name.len + b.name.len

proc directAtFirst() =
  for x in steps("d1"):
    if x == 1: break
  echo "directAtFirst done"

proc directAtSecond() =
  for x in steps("d2"):
    if x == 2: break
  echo "directAtSecond done"

proc valueDropped() =
  let it = steps
  for x in it("v1"):
    if x == 1: break
  echo "valueDropped: loop left"

proc valueNeverStarted() =
  let it {.used.} = steps
  echo "valueNeverStarted done"

proc valueShared() =
  var it = steps
  for x in it("v2"):
    if x == 1: break
  block:
    let other = it
    for x in other("v2"):
      echo "  resumed at ", x
      break
    echo "valueShared: copy gone"
  for x in it("v2"):
    echo "  resumed again at ", x
  echo "valueShared done"

iterator guarded(): int {.closure, sideEffect.} =
  try:
    yield 1
    yield 2
  finally:
    echo "  finally"

proc closedWithFinally() =
  for x in guarded():
    if x == 1: break
  echo "closedWithFinally done"

proc capturing() =
  let tag = Tracked(name: "captured")
  iterator inner(): int {.closure.} =
    var c = Tracked(name: "inner.c")
    yield tag.name.len
    yield c.name.len
  let it = inner
  for x in it():
    echo "  inner yields ", x
    break
  echo "capturing done"

iterator mayRaise(fail: bool): int {.closure, raises.} =
  var r = Tracked(name: "raising.r")
  yield 1
  if fail: raise Failure
  yield 2
  discard r.name.len

proc closedRaising() =
  try:
    for x in mayRaise(false):
      if x == 1: break
  except:
    echo "  unexpected"
  try:
    for x in mayRaise(true): discard x
  except:
    echo "  raised"
  echo "closedRaising done"

iterator outer(): int {.closure.} =
  var o = Tracked(name: "outer.o")
  for x in steps("nested"):
    yield x * 10
  discard o.name.len

proc nestedClosed() =
  for x in outer():
    if x == 10: break
  echo "nestedClosed done"

directAtFirst()
directAtSecond()
valueDropped()
valueNeverStarted()
valueShared()
closedWithFinally()
capturing()
closedRaising()
nestedClosed()
