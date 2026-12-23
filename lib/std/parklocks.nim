#
#
#            Nimony's Runtime Library
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "copying.txt", included in this
#    distribution, for details about the copyright.
#

## A mutex for `.passive` code: a task that finds the lock taken *parks*
## instead of blocking its thread, and `release` wakes the oldest waiter on the
## thread pool (`std/threadpool`).
##
## .. code-block:: nim
##   var L: ParkLock
##   proc bump() {.passive.} =
##     withLock L:
##       inc counter     # may itself call `.passive` procs
##
## Ownership belongs to the task, not to a thread: a task that parks while
## holding the lock may resume on another worker and release it there. An
## uncontended `acquire`/`release` is one compare-and-swap each.
##
## Parking costs a round trip through the pool, so `acquire` first spins briefly
## with exponential backoff: a short critical section is over sooner than that.
## For the spin to have a chance, `release` frees the lock instead of handing it
## to the waiter it wakes, so a running task may take the lock ahead of the
## parked ones. Waiters are woken in arrival order, and one that wakes up and
## still does not get the lock is handed it by the next `release`: it is passed
## over for one wakeup at most and cannot starve.
##
## A regular proc may call `acquire` too; like any call of a `.passive` proc
## from regular code it waits until it has the lock, doing pool work meanwhile.
## Contended waiters are resumed via `threadpool.submit`, so the pool must be
## running (`initPool`) whenever the lock can be contended.
##
## The lock is not re-entrant: a task that acquires it twice waits for itself.

# `waiters` is guarded by `spin`, which the shared-global check cannot see.
{.feature: "assumeSync".}

import std / [atomics, ticketlocks, threadpool]

const
  # Bits of `ParkLock.state`. All but `Locked` are set under `spin` only.
  Locked = 1    ## somebody holds the lock
  Parked = 2    ## `waiters` is non-empty
  Woken = 4     ## a waiter was woken and competes for the lock, so `release`
                ## need not wake another one
  Handoff = 8   ## the woken waiter lost and parked again, in `loser`: the next
                ## `release` hands it the lock without freeing it

  MaxBackoff {.intdefine.} = 64
    ## Longest pause between two looks at `state`, in `cpuRelax` calls. Pauses
    ## double from 1, so a spin is 127 of them at most.

type
  ParkLock* = object
    state: int                  ## the bits above; accessed atomically
    spin: TicketLock            ## guards the fields below
    waiters: seq[Continuation]  ## parked acquirers, oldest at `head`
    head: int
    loser: Continuation         ## valid while `Handoff` is set

proc `=copy`(dest: var ParkLock; src: ParkLock) {.error.}
proc `=dup`(x: ParkLock): ParkLock {.error.}

proc tryTake(L: var ParkLock; drop: int): bool {.sync, inline.} =
  ## Takes the lock if it is free and clears the bits `drop` with it. Only looks
  ## while it is held: a failing CAS would take the cache line away from the
  ## holder that is about to release.
  result = false
  var s = atomicLoad(L.state, moRelaxed)
  while not result and (s and Locked) == 0:
    result = atomicCompareExchange(L.state, s, (s or Locked) and not drop,
                                   moAcquire, moRelaxed)

proc tryAcquire*(L: var ParkLock): bool {.sync, inline.} =
  ## Takes the lock if it is free; never parks.
  result = tryTake(L, 0)

proc spinTake(L: var ParkLock; drop: int): bool {.sync.} =
  ## `tryTake` for a bounded time, pausing twice as long after every failure.
  result = tryTake(L, drop)
  var pause = 1
  while not result and pause <= MaxBackoff:
    for i in 0 ..< pause: cpuRelax()
    result = tryTake(L, drop)
    pause = pause * 2

proc takeOrMark(L: var ParkLock; drop, mark: int): bool {.sync.} =
  ## Under `spin`: takes the lock like `tryTake`, or sets `mark` while it is
  ## held. The holder's `release` then sees `mark` and takes `spin` too, so it
  ## cannot miss the continuation the caller stores before it releases `spin`.
  result = false
  var s = atomicLoad(L.state, moRelaxed)
  while true:
    if (s and Locked) == 0:
      result = atomicCompareExchange(L.state, s, (s or Locked) and not drop,
                                     moAcquire, moRelaxed)
      if result: break
    elif atomicCompareExchange(L.state, s, s or mark, moRelaxed, moRelaxed):
      break

proc parkOrTake(L: var ParkLock) {.passive, sync.} =
  ## The slow path: queue up, compete once when woken, then wait for a handoff.
  # Nothing may touch this frame between a `release L.spin` and the `suspend()`
  # after it: once `spin` is released a `release` on another thread can resume
  # the continuation, finish this call and free the frame before this state
  # function has returned.
  acquire L.spin
  if takeOrMark(L, 0, Parked):
    release L.spin
  else:
    L.waiters.add delay()
    release L.spin
    suspend()
    # Woken by `release`, which set `Woken` for us but freed the lock.
    if not spinTake(L, Woken):
      acquire L.spin
      if takeOrMark(L, Woken, Handoff):
        release L.spin
      else:
        L.loser = delay()
        release L.spin
        suspend()
        # Resumed by `release`, which handed the lock over without freeing it.

proc acquire*(L: var ParkLock) {.passive, sync.} =
  ## Takes the lock, parking the task if a short spin does not get it.
  if not spinTake(L, 0): parkOrTake(L)

proc needsWake(s: int): bool {.inline.} =
  result = (s and Handoff) != 0 or (s and (Parked or Woken)) == Parked

proc releaseAndWake(L: var ParkLock) {.sync.} =
  var wake = Continuation(fn: nil, env: nil)
  acquire L.spin
  if (atomicLoad(L.state, moRelaxed) and Handoff) != 0:
    wake = L.loser   # stays locked: the lock is `wake`'s now
    discard atomicFetchAnd(L.state, not (Handoff or Woken), moRelaxed)
  else:
    let s = atomicFetchAnd(L.state, not Locked, moRelease)
    if needsWake(s):
      wake = L.waiters[L.head]
      inc L.head
      if L.head == L.waiters.len:
        L.waiters.setLen 0
        L.head = 0
        discard atomicFetchAnd(L.state, not Parked, moRelaxed)
      discard atomicFetchOr(L.state, Woken, moRelaxed)
  release L.spin
  # With the default hint a worker would stage `wake` on its private ring, where
  # no other worker can run it until this task parks or ends.
  if wake.fn != nil: submit(wake, threadIdx)

proc release*(L: var ParkLock) {.sync.} =
  ## Releases the lock and wakes the oldest waiter, if there is one.
  var s = atomicLoad(L.state, moRelaxed)
  while true:
    if needsWake(s):
      releaseAndWake(L)
      break
    if atomicCompareExchange(L.state, s, s and not Locked, moRelease, moRelaxed):
      break

template withLock*(L: ParkLock; body: untyped) =
  ## Acquires `L`, runs `body` and releases `L`, also when `body` raises.
  acquire(L)
  try:
    body
  finally:
    release(L)
