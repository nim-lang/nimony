# The main thread takes over tasks of the pool while it waits: in `poolHelp`, and
# while a `.passive` call of its own is parked. Such a task may park on the ring.
# It has to be resumed although the main thread does not poll the ring any more,
# and although every worker always has ops of its own to submit.
import std / [atomics, ioring, os, syncio, threadpool]

var
  finished = 0
  onMain = 0
  stop = 0
  churning = 0

proc nap() {.passive.} =
  var res = 0
  let c = delay()
  discard submitTimeout(afterMs(5), c, addr res)
  suspend()

proc task() {.passive.} =
  if not isPoolWorker(): discard atomicFetchAdd(onMain, 1)
  nap()
  discard atomicFetchAdd(finished, 1)

proc leaf() {.passive.} = discard

proc hop() {.passive.} =
  # More ops per cycle of a worker than one poll takes from its lane.
  for i in 1..8: discard submitNop(never, delay leaf())
  var res = 0
  let c = delay()
  discard submitNop(never, c, addr res)
  suspend()

proc churn() {.passive.} =
  discard atomicFetchAdd(churning, 1)
  while atomicLoad(stop) == 0:
    hop()
  discard atomicFetchAdd(churning, -1)

proc helpUntil(tasksOnMain: int; submitted: var int) =
  while atomicLoad(onMain) < tasksOnMain:
    submit(delay task())
    inc submitted
    discard poolHelp()

proc report(what: string; submitted: int) =
  # Only sleeps: a `waitCompletions` here would resume the tasks itself.
  var ms = 0
  while atomicLoad(finished) < submitted and ms < 10_000:
    sleep 5
    inc ms, 5
  if atomicLoad(finished) < submitted:
    # What follows would wait for the stranded tasks.
    quit what & ": tasks stranded"
  echo what, ": all resumed"

proc main() =
  var submitted = 0
  helpUntil 50, submitted
  report "poolHelp", submitted

  for i in 1..200: submit(delay task())
  inc submitted, 200
  nap()
  report "passive call", submitted

  let churns = 256 * workerCount
  for i in 1..churns: submit(delay churn())
  while atomicLoad(churning) < churns: sleep 1
  helpUntil atomicLoad(onMain) + 50, submitted
  report "busy workers", submitted
  atomicStore(stop, 1)
  while atomicLoad(churning) > 0: sleep 1

main()
