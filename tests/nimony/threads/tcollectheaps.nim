# Heap collections: blocks freed by a thread that did not allocate them wait
# on the owner's queues until a collection makes the owner's heap take them
# in. The owner's heap is collected at its own safepoint while it runs, by the
# waiter while it is offline, and by the waiter once it has exited. A thread that
# never passes a safepoint stalls the collection.
import std/[syncio, assertions, rawthreads, threadpool, locks, os]

when defined(windows):
  proc blockInC(ms: uint32) {.importc: "Sleep", stdcall, dynlib: "kernel32".}
else:
  proc usleep(us: uint32): int32 {.importc: "usleep".}
  proc blockInC(ms: uint32) = discard usleep(ms * 1000)

const
  Smalls = 1000
  SmallSize = 48
  Bigs = 8
  BigSize = 64 * 1024
  Freed = Smalls * SmallSize + Bigs * BigSize

var
  smalls: array[Smalls, nil pointer]
  bigs: array[Bigs, nil pointer]
  phase: int
  taken: Lock ## held by the main thread during a scenario
  lock: Lock
  cond: Cond

proc allocAll() =
  for i in 0 ..< Smalls: smalls[i] = alloc(SmallSize)
  for i in 0 ..< Bigs: bigs[i] = alloc(BigSize)

proc freeAll() =
  for i in 0 ..< Smalls: dealloc(smalls[i])
  for i in 0 ..< Bigs: dealloc(bigs[i])

proc runningOwner(arg: pointer) {.nimcall.} =
  allocAll()
  atomicStoreN(addr phase, 1, ATOMIC_RELEASE)
  while atomicLoadN(addr phase, ATOMIC_ACQUIRE) != 2: discard

proc continues(arg: pointer) {.nimcall.} =
  # `continue` gets to the safepoint as well.
  allocAll()
  atomicStoreN(addr phase, 1, ATOMIC_RELEASE)
  while true:
    if atomicLoadN(addr phase, ATOMIC_ACQUIRE) != 2: continue
    break

proc offlineOwner(arg: pointer) {.nimcall.} =
  allocAll()
  heapOffline()
  atomicStoreN(addr phase, 1, ATOMIC_RELEASE)
  while atomicLoadN(addr phase, ATOMIC_ACQUIRE) != 2: discard
  heapOnline()

proc lockWaiter(arg: pointer) {.nimcall.} =
  allocAll()
  atomicStoreN(addr phase, 1, ATOMIC_RELEASE)
  acquire taken
  release taken

proc condWaiter(arg: pointer) {.nimcall.} =
  allocAll()
  acquire lock
  atomicStoreN(addr phase, 1, ATOMIC_RELEASE)
  while atomicLoadN(addr phase, ATOMIC_ACQUIRE) != 2: wait cond, lock
  release lock

proc sleeper(arg: pointer) {.nimcall.} =
  allocAll()
  atomicStoreN(addr phase, 1, ATOMIC_RELEASE)
  while atomicLoadN(addr phase, ATOMIC_ACQUIRE) != 2: sleep 50

proc exitingOwner(arg: pointer) {.nimcall.} =
  allocAll()
  atomicStoreN(addr phase, 1, ATOMIC_RELEASE)

proc occupiedEverywhere(): int =
  assert collectHeaps()
  result = collectedOccupiedMem()

proc scenario(name: string; owner: proc (arg: pointer) {.nimcall.};
              exits = false) =
  atomicStoreN(addr phase, 0, ATOMIC_RELAXED)
  acquire taken
  var t {.noinit.}: RawThread
  try: create(t, owner, nil)
  except: quit "cannot create thread"
  while atomicLoadN(addr phase, ATOMIC_ACQUIRE) != 1: discard
  if exits: join t
  let before = occupiedEverywhere()
  freeAll() # into the owner's queues
  let after = occupiedEverywhere()
  if before - after >= Freed: echo name, " ok"
  else: echo name, ": only ", before - after, " of ", Freed, " bytes taken in"
  acquire lock
  atomicStoreN(addr phase, 2, ATOMIC_RELEASE)
  broadcast cond
  release lock
  release taken
  if not exits: join t

proc blocker(arg: pointer) {.nimcall.} =
  allocAll()
  atomicStoreN(addr phase, 1, ATOMIC_RELEASE)
  blockInC 300

proc stalled() =
  atomicStoreN(addr phase, 0, ATOMIC_RELAXED)
  var t {.noinit.}: RawThread
  try: create(t, blocker, nil)
  except: quit "cannot create thread"
  while atomicLoadN(addr phase, ATOMIC_ACQUIRE) != 1: discard
  freeAll() # into the blocker's queues, which only a collection empties
  # It is waited for until the time runs out.
  let done = collectHeaps(timeoutMs = 5)
  join t
  if not done: echo "stalled ok"
  else: echo "stalled: collectHeaps answered ", done
  assert collectHeaps() # it has exited: its heap is collectable now

proc freer(arg: pointer) {.nimcall.} =
  freeAll()

proc ownHeap() =
  # This thread's blocks, freed by another one: its own count takes them in.
  let base = getOccupiedMem()
  allocAll()
  assert getOccupiedMem() - base >= Freed
  var t {.noinit.}: RawThread
  try: create(t, freer, nil)
  except: quit "cannot create thread"
  join t
  if getOccupiedMem() - base < SmallSize: echo "own heap ok"
  else: echo "own heap retains ", getOccupiedMem() - base, " bytes"

initLock taken
initLock lock
initCond cond
ownHeap()
scenario "running", runningOwner
scenario "continues", continues
scenario "offline", offlineOwner
scenario "waits for a lock", lockWaiter
scenario "waits for a condition", condWaiter
scenario "sleeps", sleeper
scenario "exited", exitingOwner, exits = true
stalled()

{.feature: "assumeSync".}  # test program: globals shared freely
