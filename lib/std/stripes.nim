{.feature: "staticContracts".}

import std/[atomics, syncio]
import std/private/syslocks

# --- power-of-2 helpers ---

func nextPow2(x: int): int {.ensures: result > 0.} =
  if x <= 0: return 1
  result = x - 1
  result = result or (result shr 1)
  result = result or (result shr 2)
  result = result or (result shr 4)
  result = result or (result shr 8)
  result = result or (result shr 16)
  when sizeof(int) > 4:
    # A shift by the full width of `int` is undefined in C, so this step only
    # exists on 64-bit targets; on 32-bit the 16-shift above already saturates.
    result = result or (result shr 32)
  result = result + 1
  # `x` is a container size, so the power of two above it fits `int`
  {.assume: result > 0.}

# --- FifoStripe: lock-based FIFO queue ---

type
  FifoStripe*[T] = object
    ## A bounded FIFO guarded by a `SysLock`. A waiter parks in the kernel
    ## instead of spinning, so a preempted holder or waiter does not stall
    ## every thread queued behind it. `init` must run before first use, and an
    ## initialised stripe must not be moved.
    ##
    ## `count` is written only under `lock`, and every write (an `inc`/`dec`
    ## too) is a relaxed atomic store (`setCount`): `tryBulkDequeue` reads it
    ## without the lock, and the lock does not order that read against a locked
    ## write. Plain *reads* under the lock are fine: every writer holds it.
    lock*: SysLock
    head*, tail*, count*: int
    data*: seq[T]

template setCount[T](s: var FifoStripe[T]; n: int) =
  atomicStore(s.count, n, moRelaxed)

proc init*[T: HasDefault](s: var FifoStripe[T]; capacity: int) =
  let cap = nextPow2(capacity)
  initSysLock(s.lock)
  s.data = newSeq[T](cap)

proc tryEnqueue*[T: HasDefault](s: var FifoStripe[T]; item: T): bool =
  acquireSys(s.lock)
  result = s.count < s.data.len
  if result and s.data.len > 0:
    s.data[s.tail and (s.data.len - 1)] = item
    s.tail = (s.tail + 1) and (s.data.len - 1)
    setCount(s, s.count + 1)
  releaseSys(s.lock)

proc tryBulkEnqueue*[T: HasDefault](s: var FifoStripe[T]; items: openArray[T]): int =
  ## Enqueue as many leading items of `items` (in order) as fit under one lock
  ## acquisition; returns how many were taken.
  acquireSys(s.lock)
  result = min(items.len, s.data.len - s.count)
  if s.data.len > 0:
    for i in 0 ..< result:
      s.data[s.tail and (s.data.len - 1)] = items[i]
      s.tail = (s.tail + 1) and (s.data.len - 1)
  setCount(s, s.count + result)
  releaseSys(s.lock)

proc tryBulkDequeue*[T: HasDefault](s: var FifoStripe[T]; bulkSize: int; buf: var openArray[T]): int =
  # The empty case is the common one — a worker probes every stripe on every
  # cycle, and all but one are usually empty — so it is answered without the
  # lock. The read is racy on purpose: a stale zero only means the task waits
  # for the next cycle, and a stale non-zero takes the lock and finds nothing.
  # It is still a relaxed atomic load, not a plain one: a plain read that
  # overlaps a locked write is a data race in C (#3372).
  if atomicLoad(s.count, moRelaxed) == 0: return 0
  acquireSys(s.lock)
  result = min(s.count, min(bulkSize, buf.len))
  if s.data.len > 0:
    for i in 0 ..< result:
      # `buf` and `s` are both `var` parameters; the borrow checker keeps
      # them apart, which the prover does not know
      {.assume: s.data.len > 0.}
      buf[i] = s.data[s.head and (s.data.len - 1)]
      s.head = (s.head + 1) and (s.data.len - 1)
  setCount(s, s.count - result)
  releaseSys(s.lock)

proc growLocked[T: HasDefault](s: var FifoStripe[T]; newCapacity: int) =
  ## `grow` for a caller that holds the lock already.
  if newCapacity <= s.data.len: return
  let cap = nextPow2(newCapacity)
  var newData = newSeq[T](cap)
  var idx = s.head
  let mask = s.data.len - 1
  for i in 0 ..< s.count:
    newData[i] = s.data[idx]
    idx = (idx + 1) and mask
  s.data = newData
  s.head = 0
  s.tail = s.count

proc grow*[T: HasDefault](s: var FifoStripe[T]; newCapacity: int) =
  acquireSys(s.lock)
  growLocked(s, newCapacity)
  releaseSys(s.lock)

proc tryEnqueue*[T: HasDefault](s: var FifoStripe[T]; item: T; maxCapacity: int): bool =
  ## Like `tryEnqueue`, but a full stripe first doubles its capacity, up to
  ## `maxCapacity`, so that a stripe can start small and still absorb a burst.
  acquireSys(s.lock)
  if s.count >= s.data.len and s.data.len < maxCapacity:
    growLocked(s, min(max(2 * s.data.len, 1), maxCapacity))
  result = s.count < s.data.len
  if result:
    s.data[s.tail and (s.data.len - 1)] = item
    s.tail = (s.tail + 1) and (s.data.len - 1)
    setCount(s, s.count + 1)
  releaseSys(s.lock)

# --- LocalRing: a ring touched by one thread ---

type
  LocalRing*[T] = object
    ## A bounded FIFO that **exactly one thread** touches, so it needs neither
    ## a lock nor atomics: the same thread that pushes also pops.
    ##
    ## That is not a special case, it is the shape of a lane's own op queue: a
    ## worker fills its submission ring from the continuations it runs and
    ## drains it into the io_uring SQ in its own `poll`, both on its own thread
    ## (see `ioLane`). The ring it replaces took a `SysLock` on every push and
    ## every pop, and the submission path is one op per read and one per write.
    ##
    ## The single-thread rule is the whole contract: touching one instance from
    ## two threads is a data race, not a slow path.
    head: int
      ## Oldest element.
    count: int
    data: seq[T]
    mask: int

proc isEmpty*[T](s: var FifoStripe[T]): bool {.inline.} =
  ## Without the lock, so only a hint; see `tryBulkDequeue`.
  atomicLoad(s.count, moRelaxed) == 0

proc tryEnqueue*[T: HasDefault](r: var LocalRing[T]; item: T;
                               capacity: int): bool =
  ## Push `item`; `false` when the ring is full. Capacity is fixed at the first
  ## push (the ring starts empty, so no allocation is paid by a lane that never
  ## submits an op) and never changes: a full ring is backpressure for the
  ## caller, and reallocating would mean moving the elements of a ring that is
  ## being filled.
  if r.data.len == 0:
    var cap = 1
    while cap < capacity: cap = cap shl 1
    # `capacity` is a container size, so the power of two above it fits `int`
    {.assume: cap > 0.}
    r.data = newSeq[T](cap)
    r.mask = cap - 1
  if r.count == r.data.len: return false
  r.data[(r.head + r.count) and r.mask] = item
  inc r.count
  result = true

proc tryBulkDequeue*[T: HasDefault](r: var LocalRing[T]; bulkSize: int;
                                    buf: var openArray[T]): int =
  ## Take up to `bulkSize` items in FIFO order; 0 when the ring is empty.
  result = min(min(r.count, bulkSize), buf.len)
  for i in 0 ..< result:
    buf[i] = r.data[r.head]
    r.head = (r.head + 1) and r.mask
  dec r.count, result
