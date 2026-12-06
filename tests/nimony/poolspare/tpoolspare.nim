## Test: `-d:poolSpareCpus=0` gives the pool `std/ioring` starts at import a
## worker on every CPU, and that pool runs tasks.

import std / [threadpool, ioring, cpuinfo, syncio, atomics]

var ran: int  # accessed atomically

proc tick() {.passive.} =
  discard atomicFetchAdd(ran, 1, moRelease)

proc main =
  echo "a worker per CPU: ", workerCount == max(1, countProcessors())
  let n = 4 * workerCount
  var i = 0
  while i < n:
    submit(delay(tick()))
    inc i
  var spins = 0
  while atomicLoad(ran, moAcquire) < n and spins < 2_000_000_000:
    inc spins
  echo "tasks ran: ", atomicLoad(ran, moAcquire) == n
  shutdown()

main()
