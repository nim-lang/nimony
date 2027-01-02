## Low-level memory primitives and the allocators for Nimony.
##
## The default allocator is the native one — a literal port of Nim 2's
## `lib/system/{alloc,osalloc}.nim` (page-chunk TLSF: segregated small cells,
## coalescing big chunks, huge mmap; owner-stamped lock-free deferred free for
## cross-thread deallocations). The driver defines `nimNativeAlloc` for every
## backend, because the libc-free stdlib is the default (`nimony.nim`); the
## mimalloc shim is the opt-out, reached with `-d:useMimalloc` or `-d:useLibc`,
## and the native backend always uses the native allocator regardless.
##
## The user-facing `alloc`/`dealloc`/`realloc`/`allocatedSize` wrappers are
## `func` (noSideEffect) so they remain usable inside the `func`s of pure data
## structures (see seqimpl.nim / stringimpl.nim). Mutating the per-thread heap
## is an implementation detail invisible to callers, so each wrapper launders
## the side-effecting MemRegion proc through `{.cast(noSideEffect).}`.
##
## `-d:nimMaxHeap=N` caps the heap at N megabytes and `-d:nimHardenOutOfMem`
## makes that cap recoverable; both live in the ported allocator, see below.

# --- block memory operations on locations -----------------------------------
# Unlike `copyMem`/`zeroMem`/`cmpMem` these take no pointers: the operand is the
# variable (or field, or element) itself, and the byte count defaults to the
# size of its type. Without an `addr` nothing forces a local into memory, so the
# native back end lowers `zeroMemIns(x)` on a register-sized local as `x = 0`,
# `copyMemIns(x, y)` as a move and `cmpMemIns(x, y)` as a compare, and an
# aggregate or an array span as straight-line memory operations. With an
# explicit `size` the operation covers that many bytes starting at the location
# (an array span); the regions of a copy must not overlap. Only a `size` that is
# not a literal runs a loop.

# The block operations are plain Nim loops over the locations' bytes:
# the definitions live here, once, and every backend lowers the loops
# (the C compiler folds them to memset/memcpy calls of its own; the
# native back end emits the stores). Word-at-a-time fast paths can grow
# in these bodies without any caller changing.
func zeroMemIns*[T](dest: var T) =
  ## Sets every byte of `dest` to zero. Runs no destructor: like `zeroMem`, it is
  ## for plain data.
  when T is SomeNumber or T is bool or T is enum or T is ptr or T is pointer:
    dest = cast[T](0)
  else:
    {.cast(noSideEffect).}:
      let p = cast[ptr UncheckedArray[byte]](addr dest)
      for i in 0 ..< sizeof(T):
        p[i] = 0
func zeroMemIns*[T](dest: var T; size: int) {.noinline.} =
  ## Sets `size` bytes starting at `dest` to zero. Outlined like
  ## `copyMemIns`: the inlined form unswitches into per-callsite loop
  ## copies, which is static bloat at every zeroing site.
  {.cast(noSideEffect).}:
    let p = cast[ptr UncheckedArray[byte]](addr dest)
    var i = 0
    if (cast[uint](p) and 7'u) == 0:
      let pw = cast[ptr UncheckedArray[uint64]](p)
      while i + 8 <= size:
        pw[i shr 3] = 0
        i += 8
    while i < size:
      p[i] = 0
      inc i
func copyMemIns*[T](dest: var T; src: T) =
  ## Copies the bytes of `src` to `dest`. Runs no hook: for plain data.
  var s = src
  copyMemIns(dest, s, sizeof(T))
func copyMemIns*[T](dest: var T; src: var T; size: int) =
  ## Copies `size` bytes starting at `src` to `dest`. The regions must not overlap.
  ## `src` is a location, not a value: with a byte `T` the caller passes the
  ## first source byte as an lvalue and this reads `size` bytes from there.
  {.cast(noSideEffect).}:
    let d = cast[ptr UncheckedArray[byte]](addr dest)
    let s = cast[ptr UncheckedArray[byte]](addr src)
    var i = 0
    if (cast[uint](d) and 7'u) == 0 and (cast[uint](s) and 7'u) == 0:
      let dw = cast[ptr UncheckedArray[uint64]](d)
      let sw = cast[ptr UncheckedArray[uint64]](s)
      while i + 8 <= size:
        dw[i shr 3] = sw[i shr 3]
        i += 8
    while i < size:
      d[i] = s[i]
      inc i
func cmpMemIns*[T](a, b: T): int32 =
  ## Compares the bytes of `a` and `b` in memory order; the sign of the result
  ## is that of `memcmp`'s (its magnitude is unspecified).
  var va = a
  var vb = b
  cmpMemIns(va, vb, sizeof(T))
func cmpMemIns*[T](a: var T; b: var T; size: int): int32 =
  ## Compares `size` bytes starting at `a` and `b` (both locations, as in
  ## `copyMemIns`).
  let pa = cast[ptr UncheckedArray[byte]](addr a)
  let pb = cast[ptr UncheckedArray[byte]](addr b)
  result = 0
  var i = 0
  if (cast[uint](pa) and 7'u) == 0 and (cast[uint](pb) and 7'u) == 0:
    let paw = cast[ptr UncheckedArray[uint64]](pa)
    let pbw = cast[ptr UncheckedArray[uint64]](pb)
    while i + 8 <= size:
      if paw[i shr 3] != pbw[i shr 3]:
        # First differing byte in memory order decides.
        for j in 0 ..< 8:
          if pa[i + j] != pb[i + j]:
            return (if pa[i + j] < pb[i + j]: -1'i32 else: 1'i32)
      i += 8
  while i < size:
    if pa[i] != pb[i]:
      return (if pa[i] < pb[i]: -1'i32 else: 1'i32)
    inc i

func copyMem*(dest, src: pointer; size: int) {.inline.} =
  ## Copies `size` bytes from `src` to `dest`. The regions must not overlap.
  {.cast(noSideEffect).}:
    copyMemIns(cast[ptr byte](dest)[], cast[ptr byte](src)[], size)

func moveMem*(dest, src: pointer; size: int) =
  ## Copies `size` bytes from `src` to `dest`, correctly handling the case
  ## where the two regions overlap (unlike `copyMem`).
  ##
  ## Implemented entirely on top of `copyMem`/`memcpy` so the backend only has
  ## to support one memory-copy intrinsic. Disjoint regions (the common case)
  ## go straight through a single `copyMem`. Overlapping regions are copied in
  ## chunks that bounce through a small stack buffer: `src -> tmp -> dest`. The
  ## temporary is disjoint from both regions, so each `copyMem` is well-defined;
  ## the chunks are still processed in the direction that does not clobber bytes
  ## that later chunks still have to read (front-to-back when `dest` is below
  ## `src`, back-to-front otherwise).
  {.cast(noSideEffect).}:
    if size <= 0 or dest == src: return
    let d = cast[uint](dest)
    let s = cast[uint](src)
    if d + uint(size) <= s or s + uint(size) <= d:
      # regions are disjoint: a single memcpy is safe and fast
      copyMemIns(cast[ptr byte](dest)[], cast[ptr byte](src)[], size)
    else:
      const ChunkSize = 256
      var tmp {.noinit.}: array[ChunkSize, byte]
      let dp = cast[ptr UncheckedArray[byte]](dest)
      let sp = cast[ptr UncheckedArray[byte]](src)
      if d < s:
        # dest below src: each chunk's dest write stays below the next chunk's
        # src read, so go front-to-back.
        var off = 0
        while off < size:
          let c = min(ChunkSize, size - off)
          copyMemIns(tmp[0], sp[off], c)
          copyMemIns(dp[off], tmp[0], c)
          inc off, c
      else:
        # dest above src: go back-to-front.
        var off = size
        while off > 0:
          let c = min(ChunkSize, off)
          off -= c
          copyMemIns(tmp[0], sp[off], c)
          copyMemIns(dp[off], tmp[0], c)

func cmpMem*(a, b: pointer; size: int): int {.inline.} =
  ## Lexicographically compares `size` bytes at `a` and `b`.
  {.cast(noSideEffect).}:
    result = cmpMemIns(cast[ptr byte](a)[], cast[ptr byte](b)[], size)

func zeroMem*(dest: pointer; size: int) {.inline.} =
  ## Sets `size` bytes at `dest` to zero.
  {.cast(noSideEffect).}:
    zeroMemIns(cast[ptr byte](dest)[], size)

# The `-d:nimMaxHeap=N` heap cap and its recoverable companion
# `-d:nimHardenOutOfMem` live in the ported allocator (`system/alloc.nim`), where
# the occupancy they check is already tracked. Keeping the accounting there
# rather than in the wrappers below is what keeps it free -- no second layer of
# bookkeeping on every allocation -- and it covers the default configuration,
# since `nimNativeAlloc` is the default. A `-d:useMimalloc` build ignores both.

const hasThreadSupport = true
  ## Every Nimony program may run threads, whichever allocator it uses: Nim's
  ## ported allocator and `--mm:yrc` read this.

when not defined(nimNativeAlloc):
  # Note: `-d:valgrind` does nothing here. It instruments the native allocator
  # (`system/valgrind.nim`), and this build uses mimalloc, whose heap valgrind
  # already understands through mimalloc's own `-DMI_TRACK_VALGRIND=1`.
  #
  # This ought to be a `{.error.}` — a flag that silently produces a build which
  # looks instrumented and tracks nothing is the worst of both. Nimony rejects a
  # standalone `{.error.}` pragma inside the `system` include chain
  # ("unsupported pragma"), so the check cannot live here yet. `hastur
  # nativevalgrind`, which is how the flag is meant to be reached, always
  # compiles through `nimony n` and so cannot land in this branch.
  include mimalloc
else:
  # ----------------------------------------------------------------------
  # Prelude: the handful of symbols the ported allocator expects from the
  # rest of Nim's `system`/`mmdisp`. (Constants come from Nim's bitmasks.nim.)
  # ----------------------------------------------------------------------
  const
    PageShift = 12
    PageSize = 1 shl PageShift
    PageMask = PageSize - 1
    MemAlignShift = 4
    MemAlign = 1 shl MemAlignShift # 16
    BitsPerPage = PageSize div MemAlign
    UnitsPerPage = BitsPerPage div (sizeof(int) * 8)
    TrunkShift = 9
    BitsPerTrunk = 1 shl TrunkShift
    TrunkMask = BitsPerTrunk - 1
    IntsPerTrunk = BitsPerTrunk div (sizeof(int) * 8)
  when sizeof(int) == 8:
    const IntShift = 6
  else:
    const IntShift = 5
  const IntMask = (1 shl IntShift) - 1

  const
    overwriteFree = false
    coalescRight = true
    coalescLeft = true
    logAlloc = false
    reallyOsDealloc = false    # keep pages mapped (matches Nim's macosx/arm default)
    UseDestructors = true      # Nimony is always destructor-based; selects the
                               # gcDestructors code paths in the ported alloc.nim
    usesRegionHandles = hasThreadSupport and UseDestructors
      # Chunks are owned by a permanent `RegionHandle`, not by the thread's
      # `MemRegion` (a threadvar that dies with its thread); see alloc.nim.

  template sysAssert(cond, msg: untyped) = discard

  proc raiseOutOfMem() {.noinline, noreturn.} =
    # Reached only when the OS itself refuses to map pages; nothing to recover.
    # `noreturn` because `cAbort` is, and saying so is what lets a caller whose
    # only other arm assigns `result` be proved to initialise it — which is how
    # the bare-metal `osAllocPages` typechecks at all.
    writeErr("out of memory\n")
    cAbort()

  template `+!`(p: pointer; x: int): pointer = cast[pointer](cast[int](p) + x)
  template `-!`(p: pointer; x: int): pointer = cast[pointer](cast[int](p) - x)

  func align(address, alignment: int): int {.inline.} =
    result = (address + (alignment - 1)) and not (alignment - 1)

  # The atomics the deferred-free path needs under `hasThreadSupport`
  # (`atomicLoadN`/`atomicStoreN`/`atomicExchangeN`/`atomicCompareExchangeN`
  # + `ATOMIC_*` orders) come from `system/atomintrin`, included earlier. The
  # explicit-`ptr T` builtin style also sidesteps Nimony's var-aliasing
  # rejection on `atomicCompareExchangeN(addr head, addr elem.next, ...)`.

  # alloc.nim's dirty templates and intrusive generics carry per-routine
  # `{.untyped.}` so their bodies are checked at instantiation. We deliberately
  # do not enable the `untyped` feature module-wide here — it would leak into
  # seqimpl/stringimpl and the mm strategy and miscompile their `{.cast(noSideEffect).}`.

  # --- the ported allocator (alloc.nim itself `include`s osalloc) ----------
  include "alloc"

  # --- user-facing API: `func` over a per-thread global MemRegion ----------
  var allocator {.threadvar.}: MemRegion

  when usesRegionHandles:
    proc nimAllocThreadInit*() =
      ## A thread starts (`std/rawthreads`): check a region out of the pool,
      ## or a fresh handle. Must precede the thread's first allocation, since
      ## chunks are stamped with the region's handle.
      acquireMemRegion(allocator)

    proc nimAllocThreadTeardown*() =
      ## A thread ends: its region returns to the pool, with the handle that
      ## still owns every chunk it allocated and receives their foreign frees.
      releaseMemRegion(allocator)

    nimAllocThreadInit() # the main thread

  func alloc*(size: int): pointer =
    ## Allocates `size` bytes of uninitialized memory.
    {.cast(noSideEffect).}:
      {.assume: size >= 0.}
      result = alloc(allocator, size)

  func alloc0*(size: int): pointer =
    ## Allocates `size` bytes of zero-initialized memory.
    {.cast(noSideEffect).}:
      {.assume: size >= 0.}
      result = alloc0(allocator, size)

  func realloc*(p: pointer; size: int): pointer =
    ## Grows or shrinks the allocation `p` to `size` bytes, preserving contents.
    {.cast(noSideEffect).}:
      {.assume: size >= 0.}
      result = realloc(allocator, p, size)

  func dealloc*(p: pointer) =
    ## Frees memory previously returned by `alloc`/`alloc0`/`realloc`.
    {.cast(noSideEffect).}:
      dealloc(allocator, p)

  func allocatedSize*(p: pointer): int =
    ## Usable bytes of the allocation `p` (what seq/string capacity relies on).
    {.cast(noSideEffect).}:
      result = ptrSize(p)

  func getOccupiedMem*(): int =
    ## Bytes owned by the current thread's heap that currently hold data.
    ## What other threads freed into it is taken in first, so a block this
    ## thread allocated and another one freed no longer counts. Blocks other
    ## threads allocated never count here, whoever holds them: for the whole
    ## process see `collectedOccupiedMem`.
    {.cast(noSideEffect).}:
      when usesRegionHandles:
        drainForeignFrees(allocator)
      result = getOccupiedMem(allocator)

  when usesRegionHandles:
    # --- collections across all threads' heaps ------------------------------
    # Each thread's heap takes in what other threads freed into it only when
    # its own thread gets to it. A collection makes every heap do that, and
    # reports when all have. `std/threadpool` drives it (`collectHeaps`); the
    # procs below are what a thread runtime needs to take part.

    proc requestHeapCollect*(releasePages = false): int =
      ## Asks every thread's heap to take in what other threads freed into it,
      ## and answers the ticket to pass to `heapCollectDone`. With
      ## `releasePages` every heap then also hands its free pages back to the
      ## OS, as `releaseFreePages` does for one.
      result = requestCollect(releasePages)

    proc heapCollectDone*(ticket: int): bool =
      ## Answers whether every heap has been collected for `ticket`, doing the
      ## part of the work the calling thread can do: its own heap, and the
      ## heaps of threads that are offline (`heapOffline`) or have exited.
      ## A running thread's heap is collected by that thread at its next
      ## `heapSafepoint` if it participates (`heapParticipate`), and skipped
      ## if it does not. Call it again until it answers true.
      result = collectStep(allocator, ticket)

    proc heapSafepoint*() {.inline.} =
      ## A point where the calling thread collects its heap if a collection
      ## was asked for. Costs one atomic load when none was. A participant
      ## (`heapParticipate`) that never passes one, and is never offline,
      ## stalls every collection.
      regionSafepoint(allocator)

    proc heapOffline*() {.inline.} =
      ## The calling thread is about to block and will neither allocate nor
      ## free until `heapOnline`: a collection may do the work on its heap
      ## meanwhile instead of waiting for it.
      regionOffline(allocator)

    proc heapOnline*() {.inline.} =
      ## Ends `heapOffline`, waiting if a collection is working on the heap
      ## right now. That can take milliseconds if it is giving a large heap's
      ## free pages back to the OS.
      regionOnline(allocator)

    proc heapParticipate*() =
      ## The calling thread promises to call `heapSafepoint`, or be offline,
      ## every so often for the rest of its life; collections wait for its heap
      ## from now on. Pool workers do (`std/threadpool`). A running thread that
      ## has not promised is skipped: its heap is collected only while it is
      ## offline or after it has exited, and `collectedOccupiedMem` has what
      ## its heap held then.
      regionParticipate(allocator)

    proc collectedOccupiedMem*(): int =
      ## The bytes in use in all threads' heaps, each as of its last
      ## collection: after `heapCollectDone` answered true, the process-wide
      ## counterpart of `getOccupiedMem`. Exact only for heaps collected by
      ## that collection: a running thread that does not participate
      ## contributes what its heap held at its last one.
      result = sumRegionOccupied()

  func getFreeMem*(): int =
    ## Bytes owned by the current thread's heap that are free for reuse.
    {.cast(noSideEffect).}:
      result = getFreeMem(allocator)

  func getTotalMem*(): int =
    ## Total bytes the current thread's heap has obtained from the OS.
    {.cast(noSideEffect).}:
      result = getTotalMem(allocator)

  proc releaseFreePages*(): int =
    ## Hands the free pages of the calling thread's heap back to the OS and
    ## answers how many bytes that was. The pages stay mapped and remain the
    ## heap's, so `getTotalMem` does not move and what falls is the process's
    ## resident memory. `getFreeMem` can rise: blocks other threads freed into
    ## this heap become its free memory here.
    ##
    ## Never called implicitly: the allocator keeps freed pages so that
    ## reusing them costs no page faults, and this trades that away. Call it
    ## where a thread has just dropped a working set it will not need again
    ## soon (the end of a request burst, an idle worker). It first adopts the
    ## blocks other threads freed into this heap; another thread's heap is
    ## out of its reach (see `std/threadpool`'s `collectHeaps`), and so are
    ## huge blocks (about 1008 MiB and up), which bypass the heap's free lists.
    ##
    ## On Linux the pages are dropped at once (`MADV_DONTNEED`); the BSDs and
    ## macOS reclaim them lazily (`MADV_FREE`), Windows resets them
    ## (`MEM_RESET`). Only whole OS pages are released, which matters where
    ## they are larger than the heap's 4 KiB. Elsewhere it answers 0.
    result = releaseFreePages(allocator)

  proc releasedMem*(): int =
    ## The bytes all threads' heaps have handed back to the OS so far, by
    ## `releaseFreePages` or a collection. A running total for statistics, not
    ## the memory currently released: pages released twice count twice, and it
    ## wraps around where `int` has 32 bits.
    result = atomicLoadN(addr gReleasedBytes, ATOMIC_RELAXED)

# --- fixed-size allocation (emitted by the compiler for `ref` objects) -----
func allocFixed*(size: int): pointer =
  ## Allocates `size` bytes of uninitialized memory (compiler `new`/ref hook).
  ## Not `inline`: the compiler emits cross-module references to this symbol
  ## from generated `=destroy` hooks, so it must have external linkage.
  result = alloc(size)

func deallocFixed*(p: pointer) =
  ## Frees memory allocated by `allocFixed`.
  dealloc(p)

# --- out-of-memory handling ------------------------------------------------
var missingBytes {.threadvar.}: int

proc continueAfterOutOfMem*(size: int) {.nimcall.} =
  ## Default out-of-memory handler: accumulates missing bytes so runtime code can react gracefully.
  if missingBytes < high(int) - size:
    missingBytes = missingBytes + size
  else:
    missingBytes = high(int)

func threadOutOfMem*(): bool =
  ## True if the current thread previously ran out of memory (recorded by the OOM handler).
  {.cast(noSideEffect).}:
    result = missingBytes > 0

var oomHandler: proc (size: int) {.nimcall.} = continueAfterOutOfMem

proc setOomHandler*(handler: proc (size: int) {.nimcall.}) {.inline.} =
  ## Installs the procedure invoked when allocation fails (`size` is the attempted allocation).
  # XXX needs atomic store here
  oomHandler = handler
