# Heap collections: blocks freed by a thread that did not allocate them wait
# on the owner's queues until a collection makes the owner's heap take them
# in. The owner's heap is collected at its own safepoint while it runs (if it
# participates), by the waiter while it is offline, and by the waiter once it
# has exited. A running thread that does not participate is skipped; one that
# does and never passes a safepoint stalls the collection.
import std/[syncio, assertions, rawthreads, threadpool, locks, os]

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
  heapParticipate()
  allocAll()
  atomicStoreN(addr phase, 1, ATOMIC_RELEASE)
  while atomicLoadN(addr phase, ATOMIC_ACQUIRE) != 2:
    heapSafepoint()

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
  # Until it has exited it is a running thread that does not participate.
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

proc spinner(arg: pointer) {.nimcall.} =
  # Runs without a safepoint; participates when `arg` is 2.
  if cast[int](arg) == 2: heapParticipate()
  allocAll()
  atomicStoreN(addr phase, 1, ATOMIC_RELEASE)
  while atomicLoadN(addr phase, ATOMIC_ACQUIRE) != 2: discard

proc noSafepoints(name: string; participate: bool) =
  atomicStoreN(addr phase, 0, ATOMIC_RELAXED)
  var t {.noinit.}: RawThread
  try: create(t, spinner, cast[pointer](if participate: 2 else: 1))
  except: quit "cannot create thread"
  while atomicLoadN(addr phase, ATOMIC_ACQUIRE) != 1: discard
  freeAll() # into the spinner's queues, which only a collection empties
  let done = collectHeaps(timeoutMs = 50)
  atomicStoreN(addr phase, 2, ATOMIC_RELEASE)
  join t
  # A bystander is skipped; a participant that never gets to a safepoint is
  # waited for until the time runs out.
  if done != participate: echo name, " ok"
  else: echo name, ": collectHeaps answered ", done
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
scenario "offline", offlineOwner
scenario "waits for a lock", lockWaiter
scenario "waits for a condition", condWaiter
scenario "sleeps", sleeper
scenario "exited", exitingOwner, exits = true
noSafepoints "bystander", false
noSafepoints "stalled participant", true

{.feature: "assumeSync".}  # test program: globals shared freely
