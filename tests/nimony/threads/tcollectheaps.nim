# Heap collections: blocks freed by a thread that did not allocate them wait
# on the owner's queues until a collection makes the owner's heap take them
# in. The owner's heap is collected at its own safepoint while it runs, by the
# waiter while it is offline, and by the waiter once it has exited.
import std/[syncio, assertions, rawthreads, threadpool]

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

proc allocAll() =
  for i in 0 ..< Smalls: smalls[i] = alloc(SmallSize)
  for i in 0 ..< Bigs: bigs[i] = alloc(BigSize)

proc freeAll() =
  for i in 0 ..< Smalls: dealloc(smalls[i])
  for i in 0 ..< Bigs: dealloc(bigs[i])

proc runningOwner(arg: pointer) {.nimcall.} =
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

proc exitingOwner(arg: pointer) {.nimcall.} =
  allocAll()
  atomicStoreN(addr phase, 1, ATOMIC_RELEASE)

proc occupiedEverywhere(): int =
  assert collectHeaps()
  result = collectedOccupiedMem()

proc scenario(name: string; owner: proc (arg: pointer) {.nimcall.}) =
  atomicStoreN(addr phase, 0, ATOMIC_RELAXED)
  var t {.noinit.}: RawThread
  try: create(t, owner, nil)
  except: quit "cannot create thread"
  while atomicLoadN(addr phase, ATOMIC_ACQUIRE) != 1: discard
  let before = occupiedEverywhere()
  freeAll() # into the owner's queues
  let after = occupiedEverywhere()
  if before - after >= Freed: echo name, " ok"
  else: echo name, ": only ", before - after, " of ", Freed, " bytes taken in"
  atomicStoreN(addr phase, 2, ATOMIC_RELEASE)
  join t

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

ownHeap()
scenario "running", runningOwner
scenario "offline", offlineOwner
scenario "exited", exitingOwner

{.feature: "assumeSync".}  # test program: globals shared freely
