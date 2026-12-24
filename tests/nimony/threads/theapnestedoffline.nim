# Nested `heapOffline`/`heapOnline` windows, spelled out or through `join`,
# which brackets its wait itself. While one thread is in them, another collects
# its heap: the owner must not get the heap back before that is done.
import std/[syncio, rawthreads, threadpool]

const
  Cells = 20000
  Rounds = 60

var
  cells: array[Cells, nil pointer]
  mine: array[Cells, nil pointer]
  phase: int   # 1: `freer` may free the owner's cells, 2: it has
  stop: int
  bad: int

proc freer(arg: pointer) {.nimcall.} =
  # Fills the owner's queues, so that a collection has work to do.
  while atomicLoadN(addr stop, ATOMIC_ACQUIRE) == 0:
    if atomicLoadN(addr phase, ATOMIC_ACQUIRE) == 1:
      for i in 0 ..< Cells: dealloc(cells[i])
      atomicStoreN(addr phase, 2, ATOMIC_RELEASE)

proc collector(arg: pointer) {.nimcall.} =
  while atomicLoadN(addr stop, ATOMIC_ACQUIRE) == 0:
    discard collectHeaps(timeoutMs = 10)

proc nothing(arg: pointer) {.nimcall.} = discard

proc start(t: var RawThread; fn: proc (arg: pointer) {.nimcall.}) =
  try: create(t, fn, nil)
  except: quit "cannot create thread"

proc owner(arg: pointer) {.nimcall.} =
  for r in 0 ..< Rounds:
    for i in 0 ..< Cells: cells[i] = alloc(32)
    var helper {.noinit.}: RawThread
    start helper, nothing
    heapOffline()
    atomicStoreN(addr phase, 1, ATOMIC_RELEASE)
    while atomicLoadN(addr phase, ATOMIC_ACQUIRE) != 2: discard
    if r mod 2 == 0:
      join helper
      heapOnline()
    else:
      heapOffline()
      heapOnline()
      heapOnline()
      join helper
    for i in 0 ..< Cells:
      mine[i] = alloc(32)
      cast[ptr int](mine[i])[] = i
    for i in 0 ..< Cells:
      if cast[ptr int](mine[i])[] != i: inc bad
      dealloc(mine[i])
    atomicStoreN(addr phase, 0, ATOMIC_RELEASE)
  atomicStoreN(addr stop, 1, ATOMIC_RELEASE)

proc main() =
  var f {.noinit.}: RawThread
  var c {.noinit.}: RawThread
  var o {.noinit.}: RawThread
  start f, freer
  start c, collector
  start o, owner
  join o
  join f
  join c
  echo "corrupted cells: ", bad

main()

{.feature: "assumeSync".}  # test program: globals shared freely
