# Leaving a loop over a `.closure` iterator runs the iterator's way out without
# the scheduler: one that swaps the continuation for another, as in
# tclosure_iter_envcheck, can neither lose the locals nor make the loop wait.
import std/syncio

type Tracked = object
  name: string
func `=wasMoved`(x: var Tracked) {.nodestroy, inline.} = zeroMem(addr x, sizeof(x))
func `=destroy`(t: Tracked) {.noSideEffect.} =
  if t.name.len > 0:
    {.cast(noSideEffect).}: echo "destroy ", t.name

iterator gen(name: string): int {.closure.} =
  let t = Tracked(name: name)
  yield 1
  yield 2
  discard t.name.len

func lost(coro: ptr CoroutineBase): Continuation {.nimcall.} =
  result = Continuation(fn: nil, env: nil)

var closing = false
var elsewhere: CoroutineBase

proc tricky(c: Continuation): Continuation =
  if closing: result = Continuation(fn: lost, env: addr elsewhere)
  else: result = c.fn(c.env)

proc direct =
  for x in gen("direct"):
    echo x
    closing = true
    break
  closing = false

proc viaValue =
  let it = gen
  for x in it("value"):
    echo x
    break
  closing = true

setScheduler(tricky)
direct()
viaValue()
closing = false
echo "end"

{.feature: "assumeSync".}  # test program: globals shared freely
