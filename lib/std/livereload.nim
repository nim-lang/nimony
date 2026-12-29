## For a program whose code is replaced while it runs, see "doc/live_reload.md".

# Every thread and nifexec use the one global, by atomic operations only.
{.feature: "assumeSync".}

import std/os

var nimReloadState: int
  ## nifexec finds it by this name and writes to it: 1 while a new version waits for the
  ## program, 0 when it can go on. The program answers with 2.

proc hotCodeReloadPending*(): bool =
  ## Whether a new version waits for `maybeHotCodeReload`, to do something only then,
  ## such as closing what the new code is to open again.
  atomicLoadN(addr nimReloadState, ATOMIC_ACQUIRE) != 0

proc maybeHotCodeReload*() =
  ## Call this where a new version can take over, such as at the end of a frame of a game.
  ## If nifexec has one, it replaces the code before this proc returns. If not, or without
  ## nifexec, this does nothing.
  if atomicLoadN(addr nimReloadState, ATOMIC_ACQUIRE) != 0:
    var wanted = 1
    # If it fails another thread was faster, or nifexec does not wait any more.
    discard atomicCompareExchangeN(addr nimReloadState, addr wanted, 2, false,
                                   ATOMIC_SEQ_CST, ATOMIC_SEQ_CST)
    # The wait touches no heap: a collection need not wait for this thread.
    when declared(heapOffline):
      heapOffline()
    while atomicLoadN(addr nimReloadState, ATOMIC_ACQUIRE) == 2: sleep 1
    when declared(heapOnline):
      heapOnline()
