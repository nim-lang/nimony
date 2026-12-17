# A `.closure` or `.passive` iterator keeps its parameters in its frame while
# the caller runs on, so the frame owns them: it takes a copy of a parameter
# the caller lends (a `sink` one moves in), its body destroys that copy once,
# on whatever way it leaves, and an iterator value is handed the arguments of
# every call again, replacing the old ones.
import std/syncio

type Tracked = object
  name: string
func `=wasMoved`(x: var Tracked) {.nodestroy, inline.} = zeroMem(addr x, sizeof(x))
func `=destroy`(t: Tracked) {.noSideEffect.} =
  if t.name.len > 0:
    {.cast(noSideEffect).}: echo "  destroy ", t.name
    `=destroy`(t.name)
func `=dup`(t: Tracked): Tracked {.noSideEffect.} =
  result = Tracked(name: t.name & "'")

iterator lens(s: seq[string]): int {.closure.} =
  yield s.len
  yield s[0].len

iterator lensP(s: seq[string]): int {.passive.} =
  yield s.len
  yield s[0].len

proc callerReassigns() =
  # the loop body replaces (and frees) what the iterator was called with
  var a = @["hello long heap string", "world"]
  for x in lens(a):
    echo x
    a = @["zz"]
  var b = @["hello long heap string", "world"]
  for x in lensP(b):
    echo x
    b = @["zz"]

iterator holds(t: Tracked; s: string): int {.closure, sideEffect.} =
  yield 1
  echo "  resumed ", t.name, " ", s.len

proc copies() =
  echo "direct"
  var t = Tracked(name: "t1")
  for x in holds(t, "a long heap string, not inline " & $1):
    echo x
  echo "direct, left early"
  for x in holds(t, "a long heap string, not inline " & $2):
    break
  echo "value"
  let v = holds
  block:
    var t2 = Tracked(name: "t2")
    for x in v(t2, "first"):
      break
    echo "  block left"
  for x in v(Tracked(name: "t3"), "second"):
    echo x
  echo "finished value called again"
  for x in v(Tracked(name: "t4"), "third"):
    echo x
  echo "copies done"

iterator sinks(s: sink seq[string]): int {.closure, sideEffect.} =
  yield s.len
  echo "  resumed ", s[0]

proc sinkRedelivered() =
  let v = sinks
  for x in v(@["a long heap string, not inline 3"]):
    break
  for x in v(@["a long heap string, not inline 4"]):
    echo x
  # finished: the argument is not delivered, and destroyed
  for x in v(@["a long heap string, not inline 5"]):
    echo x
  echo "sinkRedelivered done"

callerReassigns()
copies()
sinkRedelivered()
