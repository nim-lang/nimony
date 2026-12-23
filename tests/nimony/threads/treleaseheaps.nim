# `collectHeaps(releasePages = true)` hands the free pages of every thread's
# heap back to the OS: at the owner's safepoint while it runs, by the waiter
# while it is offline, and by the waiter once it has exited. What was live
# keeps its contents, and a plain collection releases nothing.
import std/[syncio, assertions, rawthreads, threadpool]

const
  Blocks = 32
  BlockSize = 1024 * 1024
  # One block of each pair stays live; of the others at least the interior
  # goes, less a header page and the clipping to (up to 64 KiB) OS pages. The
  # libc-free native build has no call to release pages with.
  MinReleased = when defined(nimNoLibc): 0
                else: (Blocks div 2 - 2) * (BlockSize - 128 * 1024)

type Bytes = ptr UncheckedArray[byte]

var
  blocks: array[Blocks, nil pointer]
  phase: int

proc patternAt(b, i: int): byte = byte((i * 7 + b) and 255)

proc allocAll() =
  for b in 0 ..< Blocks:
    let p = alloc(BlockSize)
    let bytes = cast[Bytes](p)
    for i in 0 ..< BlockSize: bytes[i] = patternAt(b, i)
    blocks[b] = p

proc intact(b: int): bool =
  result = true
  let bytes = cast[Bytes](blocks[b])
  for i in 0 ..< BlockSize:
    if bytes[i] != patternAt(b, i): result = false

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

proc exitingOwner(arg: pointer) {.nimcall.} =
  allocAll()
  atomicStoreN(addr phase, 1, ATOMIC_RELEASE)

proc scenario(name: string; owner: proc (arg: pointer) {.nimcall.};
              exits = false) =
  atomicStoreN(addr phase, 0, ATOMIC_RELAXED)
  var t {.noinit.}: RawThread
  try: create(t, owner, nil)
  except: quit "cannot create thread"
  while atomicLoadN(addr phase, ATOMIC_ACQUIRE) != 1: discard
  if exits: join t
  # Whatever was free before does not count for the scenario.
  assert collectHeaps(releasePages = true)
  for b in countup(0, Blocks - 1, 2): dealloc(blocks[b]) # into the owner's queue

  let before = releasedMem()
  assert collectHeaps()
  assert releasedMem() == before
  assert collectHeaps(releasePages = true)
  let released = releasedMem() - before

  var bad = 0
  for b in countup(1, Blocks - 1, 2):
    if not intact(b): inc bad
  if released >= MinReleased and bad == 0: echo name, " ok"
  else: echo name, ": released ", released, " bytes, ", bad, " blocks damaged"
  for b in countup(1, Blocks - 1, 2): dealloc(blocks[b])
  atomicStoreN(addr phase, 2, ATOMIC_RELEASE)
  if not exits: join t

scenario "running", runningOwner
scenario "offline", offlineOwner
scenario "exited", exitingOwner, exits = true

{.feature: "assumeSync".}  # test program: globals shared freely
