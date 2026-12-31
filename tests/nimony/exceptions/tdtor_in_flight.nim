## A `ref` error in flight lives in the threadvar `exc`. A destructor that runs
## while the raise leaves its scope may raise and catch an error of its own:
## that must neither replace nor clear the error in flight, and an `ErrorCode`
## it catches must not be taken for a `ref` error.

{.feature: "canraise".}

import std/syncio

type
  A = ref object of Exception
  B = ref object of Exception
  Guard = object
    id: int

proc codeRaiser() {.raises.} = raise ValueError
proc refOrCode(x: int) {.raises: ref Exception.} =
  if x > 0: raise A(msg: "never")

proc cleanup(id: int) =
  try:
    codeRaiser()
    refOrCode(0)
  except ErrorCode as c: echo "dtor code ", c
  except: echo "dtor code taken for a ref"
  try: raise B(msg: "cleanup")
  except B: echo "dtor swallowed ", id

proc `=wasMoved`(g: var Guard) = g.id = 0
proc `=destroy`(g: Guard) =
  if g.id != 0: cleanup(g.id)

proc leavesRoutine() {.raises: ref Exception.} =
  let g {.used.} = Guard(id: 1)
  raise A(msg: "leaves routine")

proc toHandler() {.raises: ref Exception.} =
  try:
    let g {.used.} = Guard(id: 2)
    raise A(msg: "to handler")
  except A as e:
    echo "local ", e.msg

proc work() {.passive.} = discard
proc passiveRaiser() {.passive, raises: ref Exception.} =
  let g {.used.} = Guard(id: 5)
  work()
  raise A(msg: "passive")

iterator frameLocal(): int {.closure, raises: ref Exception.} =
  var g = Guard(id: 6)
  yield 1
  raise A(msg: "closure iterator " & $g.id)

# The code of a `raise` is read before the destructors run.
proc element() {.raises.} =
  var codes = @[ValueError, IndexError]
  raise codes[0]

iterator stateLocal(): int {.closure, raises: ref Exception.} =
  yield 1
  var g = Guard(id: 7) # not live across a yield: a local of one state proc
  raise A(msg: "state proc " & $g.id)

proc main() =
  try:
    element()
    echo "lost"
  except ErrorCode as e: echo "element ", e
  try: leavesRoutine()
  except A as e: echo "caught ", e.msg
  except: echo "lost"
  try: toHandler()
  except: echo "lost"
  try:
    for x in frameLocal(): discard x
  except A as e: echo "caught ", e.msg
  except: echo "lost"
  try:
    for x in stateLocal(): discard x
  except A as e: echo "caught ", e.msg
  except: echo "lost"

proc passiveMain() {.passive.} =
  try: passiveRaiser()
  except A as e: echo "caught ", e.msg
  except: echo "lost"

main()
passiveMain()
