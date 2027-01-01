# A thread that waits in `maybeHotCodeReload` does not hold up a heap collection.
include std/livereload
import std / [rawthreads, threadpool, syncio, assertions, os]

proc worker(p: pointer) {.nimcall.} =
  heapParticipate()
  maybeHotCodeReload()

# as nifexec does: ask, and keep the thread where it answers
atomicStoreN(addr nimReloadState, 1, ATOMIC_SEQ_CST)
var t {.noinit.}: RawThread
try: create t, worker, nil
except: quit "cannot create the thread"
while atomicLoadN(addr nimReloadState, ATOMIC_ACQUIRE) != 2: sleep 1
assert collectHeaps()
atomicStoreN(addr nimReloadState, 0, ATOMIC_SEQ_CST)
join t
assert collectHeaps()
echo "ok"
