# `spawn f(args)` is `submit(delay f(args))`: the call runs as a task on a pool
# worker, without anything else having to start it.
import std/[atomics, threadpool, syncio]

type Job = object
  name: string

var total = 0      # accessed atomically
var onWorker = 0   # accessed atomically
var done = 0       # accessed atomically

proc finish(n: int) =
  atomicInc total, n
  if isPoolWorker(): atomicInc onWorker
  atomicInc done

proc work(j: Job; times: int) {.passive.} =
  finish j.name.len * times

proc count[T](xs: seq[T]) {.passive.} =
  finish xs.len

proc parent() {.passive.} =
  spawn count(@["a", "b"])
  finish 1000

proc main() =
  initPool()
  spawn work(Job(name: "Nim"), 100)
  spawn(count(@[7]))
  spawn Job(name: "method").work(10)
  spawn parent()
  while atomicLoad(done) < 5: cpuRelax()
  echo "total ", atomicLoad(total), ", on a worker ", atomicLoad(onWorker)

main()
