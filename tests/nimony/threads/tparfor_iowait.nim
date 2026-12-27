## The thread that joins a `||<` loop sleeps while all of its chunks wait on
## I/O; it used to spin on a core for as long as they did. The joiner's own CPU
## time tells the two apart, and a loaded machine can only lower that.
##
## Linux only (per-thread CPU clock); elsewhere the expected output is printed.
when not defined(linux):
  import std/syncio
  echo "IoBound: sum=6 slept=true"
  echo "MixedBound: sum=6 slept=true"
else:
  import std / [syncio, ioring, parfor]
  import std/posix/posix

  const ThreadCpuClock = ClockId(3)   # CLOCK_THREAD_CPUTIME_ID

  proc threadCpuNs(): int64 =
    var ts = default(Timespec)
    discard clock_gettime(ThreadCpuClock, ts)
    result = int64(ts.tv_sec) * 1_000_000_000'i64 + int64(ts.tv_nsec)

  proc pause(ms: int) {.passive.} =
    var res = 0
    let c = delay()
    discard submitTimeout(afterMs(ms), c, addr res)
    suspend()

  proc check(name: string; w: Workload) =
    var xs = newSeq[int](4)
    let wall = int64(monoNow())
    let cpu = threadCpuNs()
    for i in `||<`(0, 4, chunkSize = 1, workload = w):
      pause(1000)
      xs[i] = i
    let cpuUsed = threadCpuNs() - cpu
    let waited = int64(monoNow()) - wall
    echo name, ": sum=", xs[0] + xs[1] + xs[2] + xs[3],
      " slept=", cpuUsed < waited div 2

  check("IoBound", IoBound)
  check("MixedBound", MixedBound)
