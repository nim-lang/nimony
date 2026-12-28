#
#
#            Nim's Runtime Library
#        (c) Copyright 2012 Andreas Rumpf
#
#    See the file "copying.txt", included in this
#    distribution, for details about the copyright.
#

# Low level allocator for Nim. Has been designed to support the GC.
{.push profiler:off.}

include osalloc
include valgrind

when defined(debugHeapLinks) or defined(nimAvlcorruption):
  proc cprintf(frmt: cstring) {.varargs, importc: "printf", header: "<stdio.h>", sideEffect.}

# We manage *chunks* of memory. Each chunk is a multiple of the page size.
# Each chunk starts at an address that is divisible by the page size.
# Small chunks may be divided into smaller cells of reusable pointers to reduce the number of page allocations.

# An allocation of a small pointer looks approximately like this
#[

  alloc -> rawAlloc -> No free chunk available > Request a new page from tslf -> result = chunk.data -------------+
              |                                                                                                   |
              v                                                                                                   |
    Free chunk available                                                                                          |
              |                                                                                                   |
              v                                                                                                   v
      Fetch shared cells -> No free cells available -> Advance acc -> result = chunk.data + chunk.acc -------> return
    (may not add new cells)                                                                                       ^
              |                                                                                                   |
              v                                                                                                   |
     Free cells available -> result = chunk.freeList -> Advance chunk.freeList -----------------------------------+
]#
# so it is split into 3 paths, where the last path is preferred to prevent unnecessary allocations.
#
#
# A deallocation of a small pointer then looks like this
#[
  dealloc -> rawDealloc -> chunk.owner == regionOwner(a) -------> This thread owns the chunk ------> The current chunk is active    -> Chunk is completely unused -----> Chunk references no foreign cells
                                      |                                       |                   (Add cell into the current chunk)                 |                  Return the current chunk back to tlsf
                                      |                                       |                                   |                                 |
                                      v                                       v                                   v                                 v
                      A different thread owns this chunk.     The current chunk is not active.          chunk.free was < size      Chunk references foreign cells, noop
                      Add the cell to a.sharedFreeLists      Add the cell into the active chunk          Activate the chunk                       (end)
                                    (end)                                    (end)                              (end)
]#
# So "true" deallocation is delayed for as long as possible in favor of reusing cells.

const
  nimMinHeapPages {.intdefine.} = 128 # 0.5 MB
  SmallChunkSize = PageSize
  MaxFli = when sizeof(int) > 2: 30 else: 14
  MaxLog2Sli = 5 # 32, this cannot be increased without changing 'uint32'
                 # everywhere!
  MaxSli = 1 shl MaxLog2Sli
  FliOffset = 6
  RealFli = MaxFli - FliOffset

  # size of chunks in last matrix bin
  MaxBigChunkSize = int(1'i32 shl MaxFli - 1'i32 shl (MaxFli-MaxLog2Sli-1))
  HugeChunkSize = MaxBigChunkSize + 1
  HeapLinksCap = 30

type
  FlIndex = range[0..RealFli-1]   ## a first-level TLSF class
  SlIndex = range[0..MaxSli-1]    ## a second-level TLSF class
  SizeClass = range[0..SmallChunkSize div MemAlign - 1]
    ## a small size, `size shr MemAlignShift`: the per-size lists are indexed
    ## by it

type
  PTrunk = ptr Trunk
  Trunk = object
    next: PTrunk         # all nodes are connected with this pointer
    key: int             # start address at bit 0
    bits: array[0..IntsPerTrunk-1, uint] # a bit vector

  TrunkBuckets = array[0..255, PTrunk]
  IntSet = object
    data: TrunkBuckets

# ------------- chunk table ---------------------------------------------------
# We use a PtrSet of chunk starts and a table[Page, chunksize] for chunk
# endings of big chunks. This is needed by the merging operation. The only
# remaining operation is best-fit for big chunks. Since there is a size-limit
# for big chunks (because greater than the limit means they are returned back
# to the OS), a fixed size array can be used.

type
  PLLChunk = ptr LLChunk
  LLChunk = object ## *low-level* chunk
    size: int                # remaining size
    acc: int                 # accumulator
    next: PLLChunk           # next low-level chunk; only needed for dealloc

  PAvlNode = ptr AvlNode
  AvlNode = object
    link: array[0..1, PAvlNode] # Left (0) and right (1) links
    key, upperBound: int
    level: int

type
  FreeCell {.final, pure.} = object
    # A free cell is a pointer that has been freed, meaning it became available for reuse.
    # It may become foreign if it is lent to a chunk that did not create it, doing so reduces the amount of needed pages.
    next: ptr FreeCell  # next free cell in chunk (overlaid with refcount)
    when not UseDestructors:
      zeroField: int       # 0 means cell is not used (overlaid with typ field)
                          # 1 means cell is manually managed pointer
                          # otherwise a PNimType is stored in there
      when sizeof(int) == 4:  # 32-bit only
        headerAlignPad: array[8, byte]  # so addr(data) ≡ 8 (mod 16)
    else:
      alignment: int

  PChunk = ptr BaseChunk
  PBigChunk = ptr BigChunk
  PSmallChunk = ptr SmallChunk
  SharedFreeLists = array[0..(SmallChunkSize div MemAlign-1), ptr FreeCell]
  BaseChunk {.pure, inheritable.} = object
    prevSize: int        # size of previous chunk; for coalescing
                         # 0th bit == 1 if 'used
    size: int            # if < PageSize it is a small chunk
    when usesRegionHandles:
      owner: ptr RegionHandle
    else:
      owner: ptr MemRegion

  SmallChunk = object of BaseChunk
    next, prev: PSmallChunk  # chunks of the same size
    freeList: ptr FreeCell   # Singly linked list of cells. They may be from foreign chunks or from the current chunk.
                             #  Should be `nil` when the chunk isn't active in `a.freeSmallChunks`.
    free: int32              # Bytes this chunk is able to provide using both the accumulator and free cells.
                             # When a cell is considered foreign, its source chunk's free field is not adjusted until it
                             #  reaches dealloc while the source chunk is active.
                             # Instead, the receiving chunk gains the capacity and thus reserves space in the foreign chunk.
    acc: uint32              # Offset from data, used when there are no free cells available but the chunk is considered free.
    foreignCells: int32      # When a free cell is given to a chunk that is not its origin,
                             #  both the cell and the source chunk are considered foreign.
                             # Receiving a foreign cell can happen both when deallocating from another thread or when
                             #  the active chunk in `a.freeSmallChunks` is not the current chunk.
                             # Freeing a chunk while `foreignCells > 0` leaks memory as all references to it become lost.
    chunkAlignOff: int32     # Byte offset from `data` where cells begin. Non-zero for alignment > MemAlign.
    data {.align: MemAlign.}: UncheckedArray[byte]      # start of usable memory

  BigChunk = object of BaseChunk # not necessarily > PageSize!
    next, prev: PBigChunk    # chunks of the same (or bigger) size
    data {.align: MemAlign.}: UncheckedArray[byte]      # start of usable memory

  HeapLinks = object
    count: range[0..HeapLinksCap]  # Not `len`: a `len`-named field would share the system module's
                # `len.N` symbol counter (makeFieldSym/makeGlobalSym both use
                # c.globals) and shift the string `len` overload the compiler
                # hardcodes as `len.5` in hexer/desugar.nim.
    chunks: array[HeapLinksCap, (PBigChunk, int)]
    next: ptr HeapLinks

  MemRegion = object
    when usesRegionHandles:
      # Keeping the handle here does change the layout, but until proven otherwise
      # this layout is more readable and shouldn't regress performance.
      regionHandle: ptr RegionHandle
    when not UseDestructors:
      minLargeObj, maxLargeObj: int
    freeSmallChunks: array[0..(SmallChunkSize div MemAlign-1), PSmallChunk]
      # List of available chunks per size class. Only one is expected to be active per class.
    when UseDestructors and not usesRegionHandles:
      sharedFreeLists: SharedFreeLists
        # Remote-free buckets live on the MemRegion when there is no
        # RegionHandle. Threaded memory managers with handles keep them on the handle instead.
    flBitmap: uint32
    slBitmap: array[RealFli, uint32]
    matrix: array[RealFli, array[MaxSli, PBigChunk]]
    llmem: PLLChunk
    currMem, maxMem, freeMem, occ: int # memory sizes (allocated from OS)
    lastSize: int # needed for the case that OS gives us pages linearly
    when UseDestructors:
      sharedFreeListBigChunks: PBigChunk # private pending list with threads; shared queue otherwise

    chunkStarts: IntSet
    when not UseDestructors:
      root, deleted, last, freeAvlNodes: PAvlNode
    lockActive, locked, blockChunkSizeIncrease: bool # if locked, we cannot free pages.
    nextChunkSize: int
    when not UseDestructors:
      bottomData: AvlNode
    heapLinks: HeapLinks
    when defined(nimTypeNames):
      allocCounter, deallocCounter: int

  RegionHandle = object
    # Permanent chunk-owner identity and home of the remote-free queues. A
    # thread's MemRegion is a threadvar and dies with the thread while its
    # chunks live on, so chunks are owned by this instead; it lives in OS
    # pages and is never freed.
    sharedFreeLists: SharedFreeLists
    sharedFreeListBigChunks: PBigChunk
    # Keep the movable allocator state with its permanent owner while the
    # owning thread is retired.
    region: MemRegion
    next: ptr RegionHandle
    # Collection epochs (`requestCollect`): who may work on the region right
    # now, the last epoch it was collected for, and what it held then.
    live: ptr MemRegion       # the thread's `allocator`, or `region` when pooled
    allNext: ptr RegionHandle # `allRegions`; handles are never freed
    state: int                # RegionOnline..RegionOnlineParticipant
    seenEpoch: int
    seenRelease: int          # the last `gReleaseEpoch` it gave its pages back for
    occSnapshot: int
    participant: bool
      # The owner's own record of its promise (`regionParticipate`), so that
      # `regionOnline` knows which online state to go back to. Only the owner
      # reads it: collectors learn of the promise from `state` alone.

template withFreeCell(f, body: untyped) {.untyped.} =
  ## Run `body` with the `FreeCell` header of `f` temporarily visible to valgrind.
  ##
  ## Every cell on a free list is a block this allocator has already declared dead
  ## (`vgFreeLike`), so valgrind holds it inaccessible — which is the whole point,
  ## since that is what catches a use-after-free. But the free list itself lives in
  ## those dead cells: the `next` link is written over the block's first bytes. So
  ## the allocator is the one program that must legitimately touch freed memory,
  ## and without this the very first `dealloc` would report an invalid write
  ## against the allocator rather than against any bug.
  ##
  ## The window is `sizeof(FreeCell)` wide and no wider, so a use-after-free
  ## anywhere past the link is still caught, and it closes again immediately.
  ## `mimalloc` solves the identical problem the identical way — see
  ## `mi_block_set_nextx` in `vendor/mimalloc/include/mimalloc/internal.h`.
  when vgTracking:
    vgMakeMemDefined(f, sizeof(FreeCell))
    body
    vgMakeMemNoAccess(f, sizeof(FreeCell))
  else:
    body

template smallChunkOverhead(): untyped = sizeof(SmallChunk)
template bigChunkOverhead(): untyped = sizeof(BigChunk)

template regionOwner(a: var MemRegion): untyped {.untyped.} =
  when usesRegionHandles:
    a.regionHandle
  else:
    addr a

when hasThreadSupport:
  template loada(x: untyped): untyped {.untyped.} = atomicLoadN(unsafeAddr x, ATOMIC_RELAXED)
  template storea(x, y: untyped) {.untyped.} = atomicStoreN(unsafeAddr x, y, ATOMIC_RELAXED)

  when false:
    # not yet required
    template atomicStatDec(x, diff: untyped) = discard atomicSubFetch(unsafeAddr x, diff, ATOMIC_RELAXED)
    template atomicStatInc(x, diff: untyped) = discard atomicAddFetch(unsafeAddr x, diff, ATOMIC_RELAXED)
else:
  template loada(x: untyped): untyped = x
  template storea(x, y: untyped) = x = y

template atomicStatDec(x, diff: untyped) {.untyped.} = dec x, diff
template atomicStatInc(x, diff: untyped) {.untyped.} = inc x, diff

when defined(allocStats):
  # Measurement only (-d:allocStats): live bytes and live blocks per size
  # class, process-wide (atomic, unlike the per-region `occ`). Answers "what is
  # a connection made of" without a profiler.
  const StatBuckets = 128
    ## 64-byte steps up to 8 KB, then everything above in the last bucket:
    ## exact enough to name the block a connection is made of.
  var gStatBytes*: array[StatBuckets, int]
  var gStatCount*: array[StatBuckets, int]

  func statBucket(n: int): int =
    if n >= 8 * 1024: return StatBuckets - 1
    result = n div 64


const
  fsLookupTable: array[byte, int8] = [
    -1'i8, 0, 1, 1, 2, 2, 2, 2, 3, 3, 3, 3, 3, 3, 3, 3,
    4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4,
    5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5,
    5, 5, 5, 5, 5, 5, 5, 5,
    6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6,
    6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6,
    6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6,
    7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7,
    7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7,
    7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7,
    7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7,
    7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7,
    7, 7, 7, 7, 7, 7, 7, 7
  ]

func msbit(x: uint32): int {.inline.} =
  let a = if x <= 0xff_ff'u32:
            (if x <= 0xff: 0 else: 8)
          else:
            (if x <= 0xff_ff_ff'u32: 16 else: 24)
  result = int(fsLookupTable[byte(x shr a)]) + a

func lsbit(x: uint32): int {.inline.} =
  msbit(x and ((not x) + 1))

func setBit(nr: int; dest: var uint32) {.inline.} =
  dest = dest or (1u32 shl (nr and 0x1f))

func clearBit(nr: int; dest: var uint32) {.inline.} =
  dest = dest and not (1u32 shl (nr and 0x1f))

func mappingSearch(r: var int; fl: var FlIndex; sl: var SlIndex) {.inline.} =
  #let t = (1 shl (msbit(uint32 r) - MaxLog2Sli)) - 1
  # This diverges from the standard TLSF algorithm because we need to ensure
  # PageSize alignment:
  let t = roundup((1 shl (msbit(uint32 r) - MaxLog2Sli)), PageSize) - 1
  r = r + t
  r = r and not t
  r = min(r, MaxBigChunkSize).int
  let f = msbit(uint32 r)
  let s = (r shr (f - MaxLog2Sli)) - MaxSli
  # `r` is a page-aligned big-chunk size no larger than `MaxBigChunkSize`, so
  # its top bit picks a first-level class and the `MaxLog2Sli` bits below it a
  # second-level one. Nothing the prover can follow: `msbit` is a table lookup.
  {.assume: FliOffset <= f and f < FliOffset + RealFli and 0 <= s and s < MaxSli.}
  fl = f - FliOffset
  sl = s
  sysAssert((r and PageMask) == 0, "mappingSearch: still not aligned")

# See http://www.gii.upv.es/tlsf/files/papers/tlsf_desc.pdf for details of
# this algorithm.

func mappingInsert(r: int): tuple[fl: FlIndex, sl: SlIndex] {.inline.} =
  sysAssert((r and PageMask) == 0, "mappingInsert: still not aligned")
  let f = msbit(uint32 r)
  let s = (r shr (f - MaxLog2Sli)) - MaxSli
  # `r` is the size of a big chunk in the matrix: see `mappingSearch`.
  {.assume: FliOffset <= f and f < FliOffset + RealFli and 0 <= s and s < MaxSli.}
  result = (FlIndex(f - FliOffset), SlIndex(s))

template mat(): untyped {.untyped.} = a.matrix[fl][sl]

func findSuitableBlock(a: MemRegion; fl: var FlIndex; sl: var SlIndex): PBigChunk {.inline.} =
  let tmp = a.slBitmap[fl] and (not 0u32 shl int(sl))
  result = nil
  if tmp != 0:
    let s = lsbit(tmp)
    # `tmp != 0`: a set bit of a second-level bitmap, which has `MaxSli` bits.
    {.assume: 0 <= s and s < MaxSli.}
    sl = s
    result = mat()
  else:
    let f = lsbit(a.flBitmap and (not 0u32 shl (int(fl) + 1)))
    if f > 0:
      # `flBitmap` has a bit set only for a first-level class that exists, and
      # that class's second-level bitmap is non-empty (`addChunkToMatrix`,
      # `clearBits`).
      {.assume: f < RealFli.}
      fl = f
      let s = lsbit(a.slBitmap[fl])
      {.assume: 0 <= s and s < MaxSli.}
      sl = s
      result = mat()

template clearBits(sl, fl) {.untyped.} =
  clearBit(sl, a.slBitmap[fl])
  if a.slBitmap[fl] == 0u32:
    # do not forget to cascade:
    clearBit(fl, a.flBitmap)

proc removeChunkFromMatrix(a: var MemRegion; b: PBigChunk) =
  let (fl, sl) = mappingInsert(b.size)
  if b.next != nil: b.next.prev = b.prev
  if b.prev != nil: b.prev.next = b.next
  if mat() == b:
    mat() = b.next
    if mat() == nil:
      clearBits(sl, fl)
  b.prev = nil
  b.next = nil

proc removeChunkFromMatrix2(a: var MemRegion; b: PBigChunk; fl: FlIndex; sl: SlIndex) =
  mat() = b.next
  if mat() != nil:
    mat().prev = nil
  else:
    clearBits(sl, fl)
  b.prev = nil
  b.next = nil

proc addChunkToMatrix(a: var MemRegion; b: PBigChunk) =
  let (fl, sl) = mappingInsert(b.size)
  b.prev = nil
  b.next = mat()
  if mat() != nil:
    mat().prev = b
  mat() = b
  setBit(sl, a.slBitmap[fl])
  setBit(fl, a.flBitmap)

func incCurrMem(a: var MemRegion, bytes: int) {.inline.} =
  atomicStatInc(a.currMem, bytes)

func decCurrMem(a: var MemRegion, bytes: int) {.inline.} =
  a.maxMem = max(a.maxMem, a.currMem)
  atomicStatDec(a.currMem, bytes)

func getMaxMem(a: var MemRegion): int =
  # Since we update maxPagesCount only when freeing pages,
  # maxPagesCount may not be up to date. Thus we use the
  # maximum of these both values here:
  result = max(a.currMem, a.maxMem)

const
  nimMaxHeap {.intdefine.} = 0
    ## Megabytes this region may occupy, `0` meaning no limit. Nim's knob, with
    ## Nim's unit, default and consequence: exceeding it is UNRECOVERABLE, and
    ## `raiseOutOfMem` aborts. Only this allocator implements it; a build on the
    ## default (mimalloc) heap ignores it.
  nimHardenOutOfMem {.booldefine.} = false
    ## Turns the `nimMaxHeap` cap from a hard stop into a refusal: allocation
    ## answers `nil` and the out-of-memory paths in seqs, strings, tables and
    ## `new` run for real. That is what it is for -- reaching those paths on
    ## purpose, in a test or a hardening run, instead of only under genuine
    ## memory pressure. Without `nimMaxHeap` it does nothing, since there is
    ## then no limit to refuse at.

proc allocPages(a: var MemRegion, size: int): pointer =
  when nimMaxHeap != 0 and not nimHardenOutOfMem:
    if a.occ + size > nimMaxHeap * 1024 * 1024:
      raiseOutOfMem()
  osAllocPages(size)

proc tryAllocPages(a: var MemRegion, size: int): pointer =
  when nimMaxHeap != 0 and not nimHardenOutOfMem:
    if a.occ + size > nimMaxHeap * 1024 * 1024:
      raiseOutOfMem()
  osTryAllocPages(size)

proc llAlloc(a: var MemRegion, size: int): pointer =
  # *low-level* alloc for the memory managers data structures. Deallocation
  # is done at the end of the allocator's life time.
  if a.llmem == nil or size > a.llmem.size:
    # the requested size is ``roundup(size+sizeof(LLChunk), PageSize)``, but
    # since we know ``size`` is a (small) constant, we know the requested size
    # is one page:
    sysAssert roundup(size+sizeof(LLChunk), PageSize) == PageSize, "roundup 6"
    var old = a.llmem # can be nil and is correct with nil
    a.llmem = cast[PLLChunk](allocPages(a, PageSize))
    incCurrMem(a, PageSize)
    a.llmem.size = PageSize - sizeof(LLChunk)
    a.llmem.acc = sizeof(LLChunk)
    a.llmem.next = old
  result = cast[pointer](cast[int](a.llmem) + a.llmem.acc)
  dec(a.llmem.size, size)
  inc(a.llmem.acc, size)
  zeroMem(result, size)

when not UseDestructors:
  proc getBottom(a: var MemRegion): PAvlNode =
    result = addr(a.bottomData)
    if result.link[0] == nil:
      result.link[0] = result
      result.link[1] = result

  proc allocAvlNode(a: var MemRegion, key, upperBound: int): PAvlNode =
    if a.freeAvlNodes != nil:
      result = a.freeAvlNodes
      a.freeAvlNodes = a.freeAvlNodes.link[0]
    else:
      result = cast[PAvlNode](llAlloc(a, sizeof(AvlNode)))
      when defined(nimAvlcorruption):
        cprintf("tracking location: %p\n", result)
    result.key = key
    result.upperBound = upperBound
    let bottom = getBottom(a)
    result.link[0] = bottom
    result.link[1] = bottom
    result.level = 1
    sysAssert(bottom == addr(a.bottomData), "bottom data")
    sysAssert(bottom.link[0] == bottom, "bottom link[0]")
    sysAssert(bottom.link[1] == bottom, "bottom link[1]")

  proc deallocAvlNode(a: var MemRegion, n: PAvlNode) {.inline.} =
    n.link[0] = a.freeAvlNodes
    a.freeAvlNodes = n

proc addHeapLink(a: var MemRegion; p: PBigChunk, size: int): ptr HeapLinks =
  var it = addr(a.heapLinks)
  while it != nil and it.count >= it.chunks.len: it = it.next
  if it == nil:
    var n = cast[ptr HeapLinks](llAlloc(a, sizeof(HeapLinks)))
    n.next = a.heapLinks.next
    a.heapLinks.next = n
    n.chunks[0] = (p, size)
    n.count = 1
    result = n
  else:
    let L = it.count
    # The search above stops at the first node that is not full.
    {.assume: L < HeapLinksCap.}
    it.chunks[L] = (p, size)
    it.count = L + 1 # not `inc it.count`: the write above forgets `it.count`
    result = it

when not UseDestructors:
  include "system/avltree"

proc llDeallocAll(a: var MemRegion) =
  var it = a.llmem
  while it != nil:
    # we know each block in the list has the size of 1 page:
    var next = it.next
    osDeallocPages(it, PageSize)
    it = next
  a.llmem = nil

func intSetGet(t: IntSet, key: int): PTrunk =
  var it = t.data[key and high(t.data)]
  while it != nil:
    if it.key == key: return it
    it = it.next
  result = nil

proc intSetPut(a: var MemRegion, key: int): PTrunk =
  # NOTE: operates on `a.chunkStarts` directly rather than taking it as a second
  # `var IntSet` param — Nimony's alias analysis rejects passing both `a` and its
  # own field `a.chunkStarts` as separate mutable arguments.
  result = intSetGet(a.chunkStarts, key)
  if result == nil:
    result = cast[PTrunk](llAlloc(a, sizeof(result[])))
    result.next = a.chunkStarts.data[key and high(a.chunkStarts.data)]
    a.chunkStarts.data[key and high(a.chunkStarts.data)] = result
    result.key = key

func contains(s: IntSet, key: int): bool =
  var t = intSetGet(s, key shr TrunkShift)
  if t != nil:
    var u = key and TrunkMask
    result = (t.bits[u shr IntShift] and (uint(1) shl (u and IntMask))) != 0
  else:
    result = false

proc incl(a: var MemRegion, key: int) =
  var t = intSetPut(a, key shr TrunkShift)
  var u = key and TrunkMask
  t.bits[u shr IntShift] = t.bits[u shr IntShift] or (uint(1) shl (u and IntMask))

proc excl(s: var IntSet, key: int) =
  var t = intSetGet(s, key shr TrunkShift)
  if t != nil:
    var u = key and TrunkMask
    t.bits[u shr IntShift] = t.bits[u shr IntShift] and not
        (uint(1) shl (u and IntMask))

iterator elements(t: IntSet): int {.inline.} =
  # while traversing it is forbidden to change the set!
  for h in 0..high(t.data):
    var r = t.data[h]
    while r != nil:
      var i = 0
      while i <= high(r.bits):
        var w = r.bits[i] # taking a copy of r.bits[i] here is correct, because
        # modifying operations are not allowed during traversation
        var j = 0
        while w != 0:         # test all remaining bits for zero
          if (w and 1) != 0:  # the bit is set!
            yield (r.key shl TrunkShift) or (i shl IntShift +% j)
          inc(j)
          w = w shr 1
        inc(i)
      r = r.next

func isSmallChunk(c: PChunk): bool {.inline.} =
  result = c.size <= SmallChunkSize-smallChunkOverhead()

func chunkUnused(c: PChunk): bool {.inline.} =
  result = (c.prevSize and 1) == 0

# allObjects / iterToProc removed: dead code (GC object traversal, unused here).

when not UseDestructors:
  func isCell(p: pointer): bool {.inline.} =
    result = cast[ptr FreeCell](p).zeroField >% 1

# ------------- chunk management ----------------------------------------------
func pageIndex(c: PChunk): int {.inline.} =
  result = cast[int](c) shr PageShift

func pageIndex(p: pointer): int {.inline.} =
  result = cast[int](p) shr PageShift

func pageAddr(p: pointer): PChunk {.inline.} =
  result = cast[PChunk](cast[int](p) and not PageMask)
  #sysAssert(Contains(allocator.chunkStarts, pageIndex(result)))

when defined(allocStats):
  proc statAdd(p: pointer) {.inline.} =
    let c = pageAddr(p)
    let b = statBucket(c.size) and (StatBuckets - 1)
    atomicStatInc(gStatBytes[b], c.size)
    atomicStatInc(gStatCount[b], 1)

  proc statDel(p: pointer) {.inline.} =
    let c = pageAddr(p)
    let b = statBucket(c.size) and (StatBuckets - 1)
    atomicStatDec(gStatBytes[b], c.size)
    atomicStatDec(gStatCount[b], 1)

when usesRegionHandles:
  var
    regionPool: ptr RegionHandle
    regionPoolLock: int
      # A spinlock where Nim has a `SysLock`: `system` cannot import one. It
      # is taken only when a thread starts or ends, for two pointer moves.

  proc lockRegionPool() {.inline.} =
    while atomicExchangeN(addr regionPoolLock, 1, ATOMIC_ACQUIRE) != 0:
      while atomicLoadN(addr regionPoolLock, ATOMIC_RELAXED) != 0: discard

  proc unlockRegionPool() {.inline.} =
    atomicStoreN(addr regionPoolLock, 0, ATOMIC_RELEASE)

  proc moveMemRegion(dest, source: ptr MemRegion) {.inline.} =
    # MemRegion owns only raw allocator state, so transfer it bitwise and
    # clear the source to leave exactly one owner. Deliberately a `proc`: the
    # transfer writes through raw pointers and must stay visibly effectful.

    copyMem(dest, source, sizeof(MemRegion))
    zeroMem(source, sizeof(MemRegion))

  # --- collection epochs ---------------------------------------------------
  # Only the owner of a region mutates it, so what other threads freed into it
  # waits on its handle's queues until the owner gets to them. A caller that
  # needs every region to have done that (an exact process-wide
  # `getOccupiedMem`, handing free pages back to the OS) bumps `gCollectEpoch`
  # and waits until every handle's `seenEpoch` has caught up.
  #
  # A region catches up in one of two ways. Its thread passes a safepoint
  # (`regionSafepoint`) and collects itself. Or its thread is offline, blocked
  # in a call that does not touch the heap, and then the waiter collects the
  # region on its behalf: it moves `state` from RegionOffline to
  # RegionCollecting, which the owner cannot leave offline through until the
  # waiter is done. A pooled region (its thread has exited) is offline for good.
  #
  # Whether a running thread promised safepoints is part of `state` too, not a
  # word of its own: a collector whose CAS failed decides from the `expected`
  # it got back, and nothing can change between that and a second load.
  # (With a separate flag, a participant could exit and its region be checked
  # out by a thread that made no promise in between, and the collector skipped
  # a region it had to wait for.)
  const
    RegionOnline = 0     # its thread may use it; only that thread collects it
    RegionOffline = 1    # nobody uses it; a waiter may take it to collect it
    RegionCollecting = 2 # a waiter is collecting it
    RegionOnlineParticipant = 3
      # RegionOnline, and its thread promised safepoints: collections wait

  var
    gCollectEpoch: int
    gReleaseEpoch: int
      # Counts the collections that also give free pages back to the OS. It is
      # bumped before `gCollectEpoch`, so a region that sees such a request's
      # epoch sees its release too. A counter and not a flag: requests merge
      # when a region catches up with several epochs at once, and a flag could
      # be cleared by one region before another has acted on it.
    allRegions: ptr RegionHandle
      # Every handle ever made; written under `regionPoolLock`, read without.

  proc acquireMemRegion(a: var MemRegion) =
    if a.regionHandle != nil:
      return

    lockRegionPool()
    let handle = regionPool
    if handle != nil:
      regionPool = handle.next
    unlockRegionPool()

    if handle == nil:
      # RegionHandle is larger than llAlloc's one-page metadata slabs and is
      # retained independently of any checked-out MemRegion.
      let handleSize = roundup(sizeof(RegionHandle), PageSize)
      let newHandle = cast[ptr RegionHandle](osAllocPages(handleSize))
      zeroMem(newHandle, sizeof(RegionHandle))
      a.regionHandle = newHandle
      # Nothing to collect yet: it starts out caught up.
      newHandle.seenEpoch = atomicLoadN(addr gCollectEpoch, ATOMIC_ACQUIRE)
      newHandle.seenRelease = atomicLoadN(addr gReleaseEpoch, ATOMIC_RELAXED)
      newHandle.live = addr a
      lockRegionPool()
      newHandle.allNext = allRegions
      atomicStoreN(addr allRegions, newHandle, ATOMIC_RELEASE)
      unlockRegionPool()
    else:
      # A waiter may be collecting the pooled region: wait for it to finish.
      var expected = RegionOffline
      while not atomicCompareExchangeN(addr handle.state, addr expected,
          RegionOnline, false, ATOMIC_ACQUIRE, ATOMIC_RELAXED):
        expected = RegionOffline
      moveMemRegion(addr a, addr handle.region)
      handle.live = addr a

  proc releaseMemRegion(a: var MemRegion) =
    # Zeroing `a` also clears `a.regionHandle`, which is what keeps a late
    # `dealloc` on this thread correct: the ownership test can no longer match,
    # so the cell is routed to its real owner's handle instead of to a region
    # that is about to be reused. A late *alloc* on the other hand would mint
    # chunks with a nil owner, so nothing may allocate after this point --
    # the thread's memory manager has already torn down by the time
    # `std/rawthreads` gets here.
    if a.regionHandle == nil:
      return
    let handle = a.regionHandle
    moveMemRegion(addr handle.region, addr a)
    handle.live = addr handle.region
    # The promise was the thread's; the next thread to check it out makes its
    # own. The Offline store below drops it from `state` as well.
    handle.participant = false
    # From here on a waiter may collect it, in the pool or out of it.
    atomicStoreN(addr handle.state, RegionOffline, ATOMIC_RELEASE)

    lockRegionPool()
    handle.next = regionPool
    regionPool = handle
    unlockRegionPool()

when false:
  proc writeFreeList(a: MemRegion) =
    var it = a.freeChunksList
    c_fprintf(stdout, "freeChunksList: %p\n", it)
    while it != nil:
      c_fprintf(stdout, "it: %p, next: %p, prev: %p, size: %ld\n",
                it, it.next, it.prev, it.size)
      it = it.next

proc requestOsChunks(a: var MemRegion, size: int): PBigChunk =
  when not defined(emscripten):
    if not a.blockChunkSizeIncrease:
      let usedMem = a.occ #a.currMem # - a.freeMem
      if usedMem < 64 * 1024:
        a.nextChunkSize = PageSize*4
      else:
        a.nextChunkSize = min(roundup(usedMem shr 2, PageSize), a.nextChunkSize * 2)
        a.nextChunkSize = min(a.nextChunkSize, MaxBigChunkSize).int

  var size = size
  if size > a.nextChunkSize:
    result = cast[PBigChunk](allocPages(a, size))
  else:
    result = cast[PBigChunk](tryAllocPages(a, a.nextChunkSize))
    if result == nil:
      result = cast[PBigChunk](allocPages(a, size))
      a.blockChunkSizeIncrease = true
    else:
      size = a.nextChunkSize

  incCurrMem(a, size)
  inc(a.freeMem, size)
  let heapLink {.used.} = a.addHeapLink(result, size)
  when defined(debugHeapLinks):
    cprintf("owner: %p; result: %p; next pointer %p; size: %ld\n", addr(a),
      result, heapLink, size)

  sysAssert((cast[int](result) and PageMask) == 0, "requestOsChunks 1")
  #zeroMem(result, size)
  result.next = nil
  result.prev = nil
  result.size = size
  # update next.prevSize:
  var nxt = cast[int](result) +% size
  sysAssert((nxt and PageMask) == 0, "requestOsChunks 2")
  var next = cast[PChunk](nxt)
  if pageIndex(next) in a.chunkStarts:
    #echo("Next already allocated!")
    next.prevSize = size or (next.prevSize and 1)
  # set result.prevSize:
  var lastSize = if a.lastSize != 0: a.lastSize else: PageSize
  var prv = cast[int](result) -% lastSize
  sysAssert((nxt and PageMask) == 0, "requestOsChunks 3")
  var prev = cast[PChunk](prv)
  if pageIndex(prev) in a.chunkStarts and prev.size == lastSize:
    #echo("Prev already allocated!")
    result.prevSize = lastSize or (result.prevSize and 1)
  else:
    result.prevSize = 0 or (result.prevSize and 1) # unknown
    # but do not overwrite 'used' field
  a.lastSize = size # for next request
  sysAssert((cast[int](result) and PageMask) == 0, "requestOschunks: unaligned chunk")

func isAccessible(a: MemRegion, p: pointer): bool {.inline.} =
  result = contains(a.chunkStarts, pageIndex(p))

func listContains[T](list, x: T): bool {.untyped.} =
  result = false
  var it = list
  while it != nil:
    if it == x: return true
    it = it.next

proc listAdd[T](head: var T, c: T) {.inline, untyped.} =
  sysAssert(not listContains(head, c), "listAdd 1")
  sysAssert c.prev == nil, "listAdd 2"
  sysAssert c.next == nil, "listAdd 3"
  c.next = head
  if head != nil:
    sysAssert head.prev == nil, "listAdd 4"
    head.prev = c
  head = c

proc listRemove[T](head: var T, c: T) {.inline, untyped.} =
  sysAssert(listContains(head, c), "listRemove")
  if c == head:
    head = c.next
    sysAssert c.prev == nil, "listRemove 2"
    if head != nil: head.prev = nil
  else:
    sysAssert c.prev != nil, "listRemove 3"
    c.prev.next = c.next
    if c.next != nil: c.next.prev = c.prev
  c.next = nil
  c.prev = nil

proc updatePrevSize(a: var MemRegion, c: PBigChunk,
                    prevSize: int) {.inline.} =
  var ri = cast[PChunk](cast[int](c) +% c.size)
  sysAssert((cast[int](ri) and PageMask) == 0, "updatePrevSize")
  if isAccessible(a, ri):
    ri.prevSize = prevSize or (ri.prevSize and 1)

proc splitChunk2(a: var MemRegion, c: PBigChunk, size: int): PBigChunk =
  result = cast[PBigChunk](cast[int](c) +% size)
  result.size = c.size - size
  when not defined(nimOptimizedSplitChunk):
    # still active because of weird codegen issue on some of our CIs:
    result.next = nil
    result.prev = nil
  # size and not used:
  result.prevSize = size
  result.owner = regionOwner(a)
  sysAssert((size and 1) == 0, "splitChunk 2")
  sysAssert((size and PageMask) == 0,
      "splitChunk: size is not a multiple of the PageSize")
  updatePrevSize(a, c, result.size)
  c.size = size
  incl(a, pageIndex(result))

proc splitChunk(a: var MemRegion, c: PBigChunk, size: int) =
  let rest = splitChunk2(a, c, size)
  addChunkToMatrix(a, rest)

proc freeBigChunk(a: var MemRegion, c: PBigChunk) =
  var c = c
  sysAssert(c.size >= PageSize, "freeBigChunk")
  inc(a.freeMem, c.size)
  c.prevSize = c.prevSize and not 1  # set 'used' to false
  when coalescLeft:
    let prevSize = c.prevSize
    if prevSize != 0:
      var le = cast[PChunk](cast[int](c) -% prevSize)
      sysAssert((cast[int](le) and PageMask) == 0, "freeBigChunk 4")
      if isAccessible(a, le) and chunkUnused(le):
        sysAssert(not isSmallChunk(le), "freeBigChunk 5")
        if not isSmallChunk(le) and le.size < MaxBigChunkSize:
          removeChunkFromMatrix(a, cast[PBigChunk](le))
          inc(le.size, c.size)
          excl(a.chunkStarts, pageIndex(c))
          c = cast[PBigChunk](le)
          if c.size > MaxBigChunkSize:
            let rest = splitChunk2(a, c, MaxBigChunkSize)
            when defined(nimOptimizedSplitChunk):
              rest.next = nil
              rest.prev = nil
            addChunkToMatrix(a, c)
            c = rest
  when coalescRight:
    var ri = cast[PChunk](cast[int](c) +% c.size)
    sysAssert((cast[int](ri) and PageMask) == 0, "freeBigChunk 2")
    if isAccessible(a, ri) and chunkUnused(ri):
      sysAssert(not isSmallChunk(ri), "freeBigChunk 3")
      if not isSmallChunk(ri) and c.size < MaxBigChunkSize:
        removeChunkFromMatrix(a, cast[PBigChunk](ri))
        inc(c.size, ri.size)
        excl(a.chunkStarts, pageIndex(ri))
        if c.size > MaxBigChunkSize:
          let rest = splitChunk2(a, c, MaxBigChunkSize)
          addChunkToMatrix(a, rest)
  addChunkToMatrix(a, c)

proc getBigChunk(a: var MemRegion, size: int): PBigChunk =
  sysAssert(size > 0, "getBigChunk 2")
  var size = size # roundup(size, PageSize)
  var fl: FlIndex = 0
  var sl: SlIndex = 0
  mappingSearch(size, fl, sl)
  sysAssert((size and PageMask) == 0, "getBigChunk: unaligned chunk")
  result = findSuitableBlock(a, fl, sl)

  if result == nil:
    if size < nimMinHeapPages * PageSize:
      result = requestOsChunks(a, nimMinHeapPages * PageSize)
      splitChunk(a, result, size)
    else:
      result = requestOsChunks(a, size)
      # if we over allocated split the chunk:
      if result.size > size:
        splitChunk(a, result, size)
    result.owner = regionOwner(a)
  else:
    removeChunkFromMatrix2(a, result, fl, sl)
    if result.size >= size + PageSize:
      splitChunk(a, result, size)
  # set 'used' to to true:
  result.prevSize = 1
  sysAssert result.owner == regionOwner(a), "getBigChunk: No owner set!"

  incl(a, pageIndex(result))
  dec(a.freeMem, size)

proc getHugeChunk(a: var MemRegion; size: int): PBigChunk =
  result = cast[PBigChunk](allocPages(a, size))
  incCurrMem(a, size)
  # XXX add this to the heap links. But also remove it from it later.
  when false: a.addHeapLink(result, size)
  sysAssert((cast[int](result) and PageMask) == 0, "getHugeChunk")
  result.next = nil
  result.prev = nil
  result.size = size
  # set 'used' to to true:
  result.prevSize = 1
  result.owner = regionOwner(a)
  incl(a, pageIndex(result))

proc freeHugeChunk(a: var MemRegion; c: PBigChunk) =
  let size = c.size
  sysAssert(size >= HugeChunkSize, "freeHugeChunk: invalid size")
  excl(a.chunkStarts, pageIndex(c))
  decCurrMem(a, size)
  osDeallocPages(c, size)

proc getSmallChunk(a: var MemRegion): PSmallChunk =
  var res = getBigChunk(a, PageSize)
  sysAssert res.prev == nil, "getSmallChunk 1"
  sysAssert res.next == nil, "getSmallChunk 2"
  result = cast[PSmallChunk](res)

# -----------------------------------------------------------------------------
when not UseDestructors:
  func isAllocatedPtr(a: MemRegion, p: pointer): bool {.gcsafe.}

when true:
  template allocInv(a: MemRegion): bool = true
else:
  proc allocInv(a: MemRegion): bool =
    ## checks some (not all yet) invariants of the allocator's data structures.
    for s in low(a.freeSmallChunks)..high(a.freeSmallChunks):
      var c = a.freeSmallChunks[s]
      while not (c == nil):
        if c.next == c:
          echo "[SYSASSERT] c.next == c"
          return false
        if not (c.size == s * MemAlign):
          echo "[SYSASSERT] c.size != s * MemAlign"
          return false
        var it = c.freeList
        while not (it == nil):
          if not (it.zeroField == 0):
            echo "[SYSASSERT] it.zeroField != 0"
            c_printf("%ld %p\n", it.zeroField, it)
            return false
          it = it.next
        c = c.next
    result = true

when false:
  var
    rsizes: array[50_000, int]
    rsizesLen: int

  proc trackSize(size: int) =
    rsizes[rsizesLen] = size
    inc rsizesLen

  proc untrackSize(size: int) =
    for i in 0 .. rsizesLen-1:
      if rsizes[i] == size:
        rsizes[i] = rsizes[rsizesLen-1]
        dec rsizesLen
        return
    c_fprintf(stdout, "%ld\n", size)
    sysAssert(false, "untracked size!")
else:
  template trackSize(x) = discard
  template untrackSize(x) = discard

proc deallocBigChunk(a: var MemRegion, c: PBigChunk) =
  dec a.occ, c.size
  untrackSize(c.size)
  sysAssert a.occ >= 0, "rawDealloc: negative occupied memory (case B)"
  when not UseDestructors:
    a.deleted = getBottom(a)
    # prev stores the aligned data pointer that was added to the AVL tree during allocation
    del(a, a.root, cast[int](c.prev))
  # Reset prev before freeing (required by listAdd assertions in freeBigChunk)
  c.prev = nil
  if c.size >= HugeChunkSize: freeHugeChunk(a, c)
  else: freeBigChunk(a, c)

when UseDestructors:
  template atomicPrepend(head, elem: untyped) {.untyped.} =
    # see also https://en.cppreference.com/w/cpp/atomic/atomic_compare_exchange
    when usesRegionHandles:
      while true:
        elem.next.storea head.loada
        if atomicCompareExchangeN(addr head, addr elem.next, elem, weak = true, ATOMIC_RELEASE, ATOMIC_RELAXED):
          break
    else:
      elem.next.storea head.loada
      head.storea elem

  when usesRegionHandles:
    proc addToSharedFreeListBigChunks(handle: ptr RegionHandle;
                                      c: PBigChunk) {.inline.} =
      sysAssert c.next == nil, "c.next pointer must be nil"
      atomicPrepend handle.sharedFreeListBigChunks, c
  else:
    proc addToSharedFreeListBigChunks(a: ptr MemRegion; c: PBigChunk) {.inline.} =
      # NOTE: takes `ptr MemRegion` not `var` — Nimony won't pass a pointer
      # dereference (c.owner[]) to a `var` parameter.
      sysAssert c.next == nil, "c.next pointer must be nil"
      atomicPrepend a.sharedFreeListBigChunks, c

  proc takeFromSharedFreeListBigChunks(a: var MemRegion): PBigChunk {.inline.} =
    when usesRegionHandles:
      if a.sharedFreeListBigChunks == nil:
        let sharedHead = addr a.regionHandle.sharedFreeListBigChunks
        # Detach a batch from the stable remote inbox. The embedded MemRegion
        # field is now a private pending list and moves with the region.
        if atomicLoadN(sharedHead, ATOMIC_RELAXED) != nil:
          a.sharedFreeListBigChunks = atomicExchangeN(sharedHead, nil,
                                                       ATOMIC_ACQUIRE)
    result = a.sharedFreeListBigChunks
    if result != nil:
      a.sharedFreeListBigChunks = result.next
      result.next = nil

  # `f` is a cell of a foreign thread's chunk, already declared free by the
  # `vgFreeLike` at the top of `rawDealloc`; `atomicPrepend` writes its `next`.
  # The window goes here and not inside `atomicPrepend`, which is shared with
  # the big-chunk lists — those links live in the chunk header, outside any
  # block valgrind knows about, and wrapping them would be describing memory
  # that was never handed out.
  when usesRegionHandles:
    proc addToSharedFreeList(handle: ptr RegionHandle; f: ptr FreeCell;
                             size: SizeClass) {.inline.} =
      withFreeCell(f):
        atomicPrepend handle.sharedFreeLists[size], f
  else:
    proc addToSharedFreeList(c: PSmallChunk; f: ptr FreeCell; size: SizeClass) {.inline.} =
      withFreeCell(f):
        atomicPrepend c.owner.sharedFreeLists[size], f

  const MaxSteps = 20

  proc compensateCounters(a: var MemRegion; c: PSmallChunk; size: int) =
    # rawDealloc did not do the usual:
    # `inc(c.free, size); dec(a.occ, size)` because it wasn't the owner of these
    # memory locations. We have to compensate here for these for the entire list.
    var it = c.freeList
    var total = 0
    while it != nil:
      inc total, size
      let chunk = cast[PSmallChunk](pageAddr(it))
      if c != chunk:
        # The cell is foreign, potentially even from a foreign thread.
        # It must block the current chunk from being freed, as doing so would leak memory.
        c.foreignCells = c.foreignCells + 1'i32
      # Walking a list threaded through freed cells: each `next` has to be made
      # visible for the read that follows it.
      withFreeCell(it):
        it = it.next
    # By not adjusting the foreign chunk we reserve space in it to prevent deallocation
    c.free = c.free + int32(total)
    dec(a.occ, total)

  proc freeDeferredObjects(a: var MemRegion) =
    # Bound the work per allocation. With threads, takeFromSharedFreeListBigChunks
    # detaches the shared stack into the region's private pending list first.
    for _ in 0..MaxSteps:
      let it = takeFromSharedFreeListBigChunks(a)
      if it == nil: break
      deallocBigChunk(a, it)

when defined(heaptrack):
  const heaptrackLib =
    when defined(heaptrack_inject):
      "libheaptrack_inject.so"
    else:
      "libheaptrack_preload.so"
  proc heaptrack_malloc(a: pointer, size: int) {.cdecl, importc, dynlib: heaptrackLib.}
  proc heaptrack_free(a: pointer) {.cdecl, importc, dynlib: heaptrackLib.}

func smallChunkAlignOffset(alignment: int): int {.inline.} =
  ## Compute the initial data offset so that data + result + sizeof(FreeCell)
  ## is alignment-aligned within a page-aligned small chunk.
  if alignment <= MemAlign:
    result = 0
  else:
    result = align(smallChunkOverhead() + sizeof(FreeCell), alignment) -
             smallChunkOverhead() - sizeof(FreeCell)

func bigChunkAlignOffset(alignment: int): int {.inline.} =
  ## Compute the alignment offset for big chunk data.
  if alignment == 0:
    result = 0
  else:
    result = align(sizeof(BigChunk) + sizeof(FreeCell), alignment) - sizeof(BigChunk) - sizeof(FreeCell)

template fetchSharedCells(a, tc, s, size: untyped) {.untyped.} =
  # Consume cells freed by potentially foreign threads.
  when UseDestructors:
    if tc.freeList == nil:
      when usesRegionHandles:
        let sharedHead = addr tc.owner.sharedFreeLists[s]
        # The owner is the only consumer, so once it observes a non-empty
        # stack no other thread can make it empty before the exchange.
        if atomicLoadN(sharedHead, ATOMIC_RELAXED) != nil:
          tc.freeList = atomicExchangeN(sharedHead, nil, ATOMIC_ACQUIRE)
      else:
        let localHead = addr a.sharedFreeLists[s]
        tc.freeList = localHead[]
        localHead[] = nil
      # Empty peeks are the common local case; skip the walk and the
      # `free += 0` / `occ -= 0` stores the C compiler would otherwise keep.
      if tc.freeList != nil:
        compensateCounters(a, tc, size)

template rawAllocAux(aligned: untyped) {.untyped.} =
  when nimMaxHeap != 0 and nimHardenOutOfMem:
    # The recoverable form of the `nimMaxHeap` cap. Checked here and not in
    # `allocPages`, because `nil` is already what every caller of `rawAlloc`
    # expects on failure, while `allocPages`' three callers dereference its
    # result immediately.
    if a.occ + requestedSize > nimMaxHeap * 1024 * 1024:
      return nil
  when defined(nimTypeNames):
    inc(a.allocCounter)
  sysAssert(allocInv(a), "rawAlloc: begin")
  sysAssert(roundup(65, 8) == 72, "rawAlloc: roundup broken")
  # Common `alloc` path (`aligned` false): no custom alignment. It is a
  # separate instantiation so the C compiler does not emit
  # `smallChunkAlignOffset(0)`. (One declaration per name, `when` picks the
  # value: a name declared in both branches breaks Nimony's template expansion.)
  var size = when aligned: roundup(requestedSize, max(MemAlign, alignment))
             else: (requestedSize + (MemAlign - 1)) and not (MemAlign - 1)
  let alignOff = when aligned: smallChunkAlignOffset(alignment) else: 0
  sysAssert(size >= sizeof(FreeCell), "rawAlloc: requested size too small")
  sysAssert(size >= requestedSize, "insufficient allocated size!")
  #c_fprintf(stdout, "alloc; size: %ld; %ld\n", requestedSize, size)

  if size + alignOff <= SmallChunkSize-smallChunkOverhead():
    # A rounded-up positive request, and the branch bounds it by the chunk.
    {.assume: 0 <= size and size < SmallChunkSize.}
    # allocate a small block: for small chunks, we use only its next pointer
    let s: SizeClass = size shr MemAlignShift
    var c = a.freeSmallChunks[s]
    if c != nil and c.chunkAlignOff != alignOff.int32:
      c = nil
    if c == nil:
      # There is no free chunk of the requested size available, we need a new one.
      c = getSmallChunk(a)
      # init all fields in case memory didn't get zeroed
      c.freeList = nil
      c.foreignCells = 0
      c.chunkAlignOff = alignOff.int32
      sysAssert c.size == PageSize, "rawAlloc 3"
      c.size = size
      c.acc = (alignOff + size).uint32
      c.free = int32(SmallChunkSize - smallChunkOverhead() - alignOff - size)
      sysAssert c.owner == regionOwner(a), "rawAlloc: No owner set!"
      c.next = nil
      c.prev = nil
      # Fetch deferred cells here for single-cell chunks; otherwise every
      # allocation of that size would tend to allocate a new chunk.
      fetchSharedCells(a, c, s, size)
      if c.free >= size:
        # Because removals from `a.freeSmallChunks[s]` only happen in the other alloc branch and during dealloc,
        #  we must not add it to the list if it cannot be used the next time a pointer of `size` bytes is needed.
        listAdd(a.freeSmallChunks[s], c)
      result = addr(c.data) +! alignOff
      sysAssert((cast[int](result) and (MemAlign-1)) == 0, "rawAlloc 4")
    else:
      # There is a free chunk of the requested size available, use it.
      sysAssert(allocInv(a), "rawAlloc: begin c != nil")
      sysAssert c.next != c, "rawAlloc 5"
      #if c.size != size:
      #  c_fprintf(stdout, "csize: %lld; size %lld\n", c.size, size)
      sysAssert c.size == size, "rawAlloc 6"
      if c.freeList == nil:
        sysAssert(c.acc.int + smallChunkOverhead() + size <= SmallChunkSize,
                  "rawAlloc 7")
        result = cast[pointer](cast[int](addr(c.data)) +% c.acc.int)
        c.acc = c.acc + uint32(size)
      else:
        # There are free cells available, prefer them over the accumulator
        result = c.freeList
        when not UseDestructors:
          withFreeCell(c.freeList):
            sysAssert(c.freeList.zeroField == 0, "rawAlloc 8")
        withFreeCell(c.freeList):
          c.freeList = c.freeList.next
        if cast[PSmallChunk](pageAddr(result)) != c:
          # This cell isn't a blocker for the current chunk's deallocation anymore
          c.foreignCells = c.foreignCells - 1'i32
        else:
          sysAssert(c == cast[PSmallChunk](pageAddr(result)), "rawAlloc: Bad cell")
      # Even if the cell we return is foreign, the local chunk's capacity decreases.
      # The capacity was previously reserved in the source chunk (when it first got allocated),
      #  then added into the current chunk during dealloc,
      #  so the source chunk will not be freed or leak memory because of this.
      c.free = c.free - int32(size)
      sysAssert((cast[int](result) and (MemAlign-1)) == 0, "rawAlloc 9")
      sysAssert(allocInv(a), "rawAlloc: end c != nil")
      # Fetch after advancing `freeList`/`acc` so `c.free` can be adjusted. If
      # cells arrived, keep this chunk active instead of allocating another.
      fetchSharedCells(a, c, s, size)
      sysAssert(allocInv(a), "rawAlloc: before c.free < size")
      if c.free < size:
        # Even after fetching shared cells the chunk has no usable memory left. It is no longer the active chunk
        sysAssert(allocInv(a), "rawAlloc: before listRemove test")
        listRemove(a.freeSmallChunks[s], c)
        sysAssert(allocInv(a), "rawAlloc: end listRemove test")
    sysAssert(((cast[int](result) and PageMask) - smallChunkOverhead() - c.chunkAlignOff) %%
               size == 0, "rawAlloc 21")
    sysAssert(allocInv(a), "rawAlloc: end small size")
    inc a.occ, size
    trackSize(c.size)
  else:
    when UseDestructors:
      freeDeferredObjects(a)

    # For big chunks with custom alignment, allocate extra space.
    # Since chunks are page-aligned, the needed padding is a compile-time
    # deterministic value rather than a worst-case estimate.
    let alignPad = when aligned: bigChunkAlignOffset(alignment) else: 0
    size = requestedSize + bigChunkOverhead() + alignPad
    # allocate a large block
    var c = if size >= HugeChunkSize: getHugeChunk(a, size)
            else: getBigChunk(a, size)
    sysAssert c.prev == nil, "rawAlloc 10"
    sysAssert c.next == nil, "rawAlloc 11"
    result = addr(c.data) +! alignPad
    # Store the aligned data pointer in prev for deallocation and GC traversal.
    # prev is unused while the chunk is allocated (next/prev are free-list links).
    c.prev = cast[PBigChunk](result)

    sysAssert((cast[int](c) and (MemAlign-1)) == 0, "rawAlloc 13")
    sysAssert((cast[int](c) and PageMask) == 0, "rawAlloc: Not aligned on a page boundary")
    when not UseDestructors:
      if a.root == nil: a.root = getBottom(a)
      add(a, a.root, cast[int](result), cast[int](result)+%size)
    inc a.occ, c.size
    trackSize(c.size)
  sysAssert(isAccessible(a, result), "rawAlloc 14")
  sysAssert(allocInv(a), "rawAlloc: end")
  when logAlloc: cprintf("var pointer_%p = alloc(%ld) # %p\n", result, requestedSize, addr a)
  when defined(heaptrack):
    heaptrack_malloc(result, requestedSize)
  when defined(allocStats):
    statAdd(result)
  # The usable size, not `requestedSize` — the same number `allocatedSize` will
  # report for this pointer.
  #
  # Reporting the request instead is the tighter bound and it is wrong here, which
  # a run of the arc suite says plainly: `seq` takes its capacity from
  # `allocatedSize` (`capInBytes` in `seqimpl.nim`), so a seq asked for 26 bytes
  # and given a 32-byte cell will use all 32 — legitimately, because the allocator
  # told it it could. Describing the block as 26 bytes turns every one of those
  # writes into "0 bytes after a block of size 26". That is four false reports in
  # the arc suite and, worse, four reports that look exactly like the buffer
  # overrun someone would be hunting.
  #
  # So the block valgrind knows about is the block the runtime is entitled to use.
  # mimalloc reports the same number for the same reason (`mi_usable_size`, see
  # `vendor/mimalloc/include/mimalloc/track.h`). The cost is that an overrun
  # inside the rounding slack is invisible — which is the same thing `rzB = 0`
  # already costs, and has the same fix: pad the cells in this build.
  when vgTracking:
    block:
      let vgChunk = pageAddr(result)
      var vgUsable = vgChunk.size
      if not isSmallChunk(vgChunk): vgUsable = vgUsable -% bigChunkOverhead()
      vgMallocLike(result, vgUsable, 0, false)

proc rawAlloc(a: var MemRegion, requestedSize: int): pointer =
  rawAllocAux(false)

proc rawAlloc(a: var MemRegion, requestedSize: int, alignment: int): pointer =
  rawAllocAux(true)

proc rawAlloc0(a: var MemRegion, requestedSize: int): pointer =
  result = rawAlloc(a, requestedSize)
  if result != nil: zeroMem(result, requestedSize)

proc deallocOwnedCell(a: var MemRegion; c: PSmallChunk; f: ptr FreeCell) {.inline.} =
  ## The owner's half of freeing a small cell: `c` is `f`'s chunk and `a`
  ## owns it. `rawDealloc` comes here for its own cells, and so does
  ## `drainForeignFrees` for the cells other threads queued for it.
  let s = c.size
  {.assume: 0 <= s and s < SmallChunkSize.}
  # We own the block, there is no foreign thread involved.
  dec a.occ, s
  untrackSize(s)
  sysAssert a.occ >= 0, "rawDealloc: negative occupied memory (case A)"
  sysAssert(((cast[int](f) and PageMask) - smallChunkOverhead() - c.chunkAlignOff) %%
            s == 0, "rawDealloc 3")
  when not UseDestructors:
    #echo("setting to nil: ", $cast[int](addr(f.zeroField)))
    withFreeCell(f):
      sysAssert(f.zeroField != 0, "rawDealloc 1")
      f.zeroField = 0
  when overwriteFree:
    # set to 0xff to check for usage after free bugs:
    nimSetMem(cast[pointer](cast[int](f) +% sizeof(FreeCell)), -1'i32,
            s -% sizeof(FreeCell))
  let activeChunk = a.freeSmallChunks[s shr MemAlignShift]
  if activeChunk != nil and c != activeChunk and
      activeChunk.chunkAlignOff == c.chunkAlignOff:
    # This pointer is not part of the active chunk, lend it out
    #  and do not adjust the current chunk (same logic as compensateCounters.)
    # Put the cell into the active chunk,
    #  may prevent a queue of available chunks from forming in a.freeSmallChunks[s shr MemAlignShift].
    #  This queue would otherwise waste memory in the form of free cells until we return to those chunks.
    withFreeCell(f):
      f.next = activeChunk.freeList
    activeChunk.freeList = f # lend the cell
    activeChunk.free = activeChunk.free + int32(s) # By not adjusting the current chunk's capacity it is prevented from being freed
    activeChunk.foreignCells = activeChunk.foreignCells + 1'i32 # The cell is now considered foreign from the perspective of the active chunk
  else:
    withFreeCell(f):
      f.next = c.freeList
    c.freeList = f
    if c.free < s:
      # The chunk could not have been active as it didn't have enough space to give
      listAdd(a.freeSmallChunks[s shr MemAlignShift], c)
      c.free = c.free + int32(s)
    else:
      c.free = c.free + int32(s)
      # FIX: Don't free small chunks to avoid race condition with sharedFreeLists.
      #
      # Race condition: Between checking foreignCells==0 and calling freeBigChunk,
      # another thread may read chunk.owner and decide to add a cell to our
      # sharedFreeLists. If we free the chunk, that cell becomes orphaned.
      #
      # SOLUTION: Never free small chunks. They remain in freeSmallChunks[s] and
      # are reused on next allocation. This maintains the invariant that chunks
      # in freeSmallChunks[s] have c.free >= s (completely free chunks satisfy this).
      # If a chunk becomes exhausted (c.free < s), it's removed by line 949.
      #
      # TRADEOFF: Memory not returned to OS. Bounded by peak concurrent allocation
      # per size class (~4KB per active size class per thread, typically <1MB total).
      #
      # VERIFIED: TLA+ formal proof shows no race - see VERIFICATION_RESULTS.md
      #
      # Original code (removed to fix race):
      sysAssert(c.free >= s, "Invariant violated: chunk in freeSmallChunks has insufficient space")
      when false:
        if c.free == SmallChunkSize-smallChunkOverhead() and c.foreignCells == 0:
          listRemove(a.freeSmallChunks[s shr MemAlignShift], c)
          c.size = SmallChunkSize
          freeBigChunk(a, cast[PBigChunk](c))

proc rawDealloc(a: var MemRegion, p: pointer) =
  when defined(allocStats):
    statDel(p)
  when defined(nimTypeNames):
    inc(a.deallocCounter)
  when defined(heaptrack):
    heaptrack_free(p)
  # Announced here, at the top, rather than once the bookkeeping below is done:
  # This is the stack that freed the block, and it is the stack a later
  # use-after-free report has to name. Everything below that touches the cell's
  # own bytes goes through `withFreeCell`.
  vgFreeLike(p, 0)
  #sysAssert(isAllocatedPtr(a, p), "rawDealloc: no allocated pointer")
  sysAssert(allocInv(a), "rawDealloc: begin")
  var c = pageAddr(p)
  sysAssert(c != nil, "rawDealloc: begin")
  if isSmallChunk(c):
    # `p` is within a small chunk:
    var c = cast[PSmallChunk](c)
    let s = c.size
    #       ^ We might access thread foreign storage here.
    # A small chunk's cells are smaller than the chunk itself (`rawAlloc`).
    {.assume: 0 <= s and s < SmallChunkSize.}
    # The other thread cannot possibly free this block as it's still alive.
    var f = cast[ptr FreeCell](p)
    let owner = c.owner
    if owner == regionOwner(a):
      deallocOwnedCell(a, c, f)
    else:
      when logAlloc: cprintf("dealloc(pointer_%p) # SMALL FROM %p CALLER %p\n", p, c.owner, addr(a))

      when UseDestructors:
        when usesRegionHandles:
          addToSharedFreeList(owner, f, s shr MemAlignShift)
        else:
          addToSharedFreeList(c, f, s shr MemAlignShift)
    sysAssert(((cast[int](p) and PageMask) - smallChunkOverhead() - c.chunkAlignOff) %%
               s == 0, "rawDealloc 2")
  else:
    # set to 0xff to check for usage after free bugs:
    when overwriteFree: nimSetMem(p, -1'i32, c.size -% bigChunkOverhead())
    when logAlloc: cprintf("dealloc(pointer_%p) # BIG %p\n", p, c.owner)
    # A big chunk goes back to the chunk allocator, which owns the whole range
    # again — and that layer writes wherever it likes in it. `splitChunk2` lays a
    # new header down at an interior page boundary; coalescing reads its
    # neighbours' headers. Those are page-aligned addresses anywhere inside what
    # was just a user block, so leaving the range inaccessible reports the
    # allocator's own bookkeeping as a use-after-free (it did: `splitChunk2`
    # writing 4064 bytes into a freed 8152-byte block, in `trepro_typecache_uaf`).
    #
    # Handing the range back is the honest description, and it costs exactly one
    # thing, stated plainly: a use-after-free on a big block is not caught. The
    # accounting is untouched — the `vgFreeLike` above already recorded the free —
    # so leaks and double-frees on big blocks are still found, and small cells,
    # which is where strings, seqs and refs almost always live, keep full
    # use-after-free detection through `withFreeCell`.
    #
    # Doing better means bracketing the chunk layer's header traffic the way
    # `withFreeCell` brackets the free lists. That is a bigger and much easier to
    # get subtly wrong change, and an incomplete one produces false reports that
    # look precisely like the bug someone would be hunting.
    #
    # Defined and not undefined: the chunk header in this range is real data the
    # allocator wrote and is about to read back (`c.size`, `c.owner`, the
    # `prevSize` links coalescing walks). Calling it undefined says "addressable
    # but meaningless", which turns the very next `rawDealloc` into "conditional
    # jump depends on uninitialised value". Nothing is lost by this: a block
    # carved out of the chunk later is marked undefined again by its own
    # `vgMallocLike`, so reads of genuinely uninitialised freshly-allocated memory
    # are still caught.
    vgMakeMemDefined(c, c.size)
    when UseDestructors:
      let owner = c.owner
      if owner == regionOwner(a):
        deallocBigChunk(a, cast[PBigChunk](c))
      else:
        addToSharedFreeListBigChunks(owner, cast[PBigChunk](c))
    else:
      deallocBigChunk(a, cast[PBigChunk](c))

  sysAssert(allocInv(a), "rawDealloc: end")
  #when logAlloc: cprintf("dealloc(pointer_%p)\n", p)

when not UseDestructors:
  func isAllocatedPtr(a: MemRegion, p: pointer): bool =
    if isAccessible(a, p):
      var c = pageAddr(p)
      if not chunkUnused(c):
        if isSmallChunk(c):
          var c = cast[PSmallChunk](c)
          var offset = (cast[int](p) and (PageSize-1)) -%
                      smallChunkOverhead()
          if c.acc.int >% offset:
            let ao = c.chunkAlignOff.int
            result = (offset >= ao) and
              ((offset -% ao) %% c.size == 0) and
              (cast[ptr FreeCell](p).zeroField >% 1)
        else:
          var c = cast[PBigChunk](c)
          # prev stores the aligned data pointer set during rawAlloc
          let cellPtr = cast[pointer](c.prev)
          result = p == cellPtr and cast[ptr FreeCell](p).zeroField >% 1

  proc prepareForInteriorPointerChecking(a: var MemRegion) {.inline.} =
    a.minLargeObj = lowGauge(a.root)
    a.maxLargeObj = highGauge(a.root)

  func interiorAllocatedPtr(a: MemRegion, p: pointer): pointer =
    if isAccessible(a, p):
      var c = pageAddr(p)
      if not chunkUnused(c):
        if isSmallChunk(c):
          var c = cast[PSmallChunk](c)
          var offset = (cast[int](p) and (PageSize-1)) -%
                      smallChunkOverhead()
          let ao = c.chunkAlignOff.int
          if c.acc.int >% offset and offset >= ao:
            sysAssert(cast[int](addr(c.data)) +% offset ==
                      cast[int](p), "offset is not what you think it is")
            var d = cast[ptr FreeCell](cast[int](addr(c.data)) +%
                      ao +% ((offset -% ao) -% ((offset -% ao) %% c.size)))
            if d.zeroField >% 1:
              result = d
              sysAssert isAllocatedPtr(a, result), " result wrong pointer!"
        else:
          var c = cast[PBigChunk](c)
          # prev stores the aligned data pointer set during rawAlloc
          var d = cast[pointer](c.prev)
          if p >= d and cast[ptr FreeCell](d).zeroField >% 1:
            result = d
            sysAssert isAllocatedPtr(a, result), " result wrong pointer!"
    else:
      var q = cast[int](p)
      if q >=% a.minLargeObj and q <=% a.maxLargeObj:
        # this check is highly effective! Test fails for 99,96% of all checks on
        # an x86-64.
        var avlNode = inRange(a.root, q)
        if avlNode != nil:
          var k = cast[pointer](avlNode.key)
          var c = cast[PBigChunk](pageAddr(k))
          # prev stores the aligned data pointer (the AVL tree key)
          sysAssert(cast[pointer](c.prev) == k, " k is not the aligned address!")
          if cast[ptr FreeCell](k).zeroField >% 1:
            result = k
            sysAssert isAllocatedPtr(a, result), " result wrong pointer!"

func ptrSize(p: pointer): int =
  when not UseDestructors:
    var x = cast[pointer](cast[int](p) -% sizeof(FreeCell))
    var c = pageAddr(p)
    sysAssert(not chunkUnused(c), "ptrSize")
    result = c.size -% sizeof(FreeCell)
    if not isSmallChunk(c):
      dec result, bigChunkOverhead()
  else:
    var c = pageAddr(p)
    sysAssert(not chunkUnused(c), "ptrSize")
    result = c.size
    if not isSmallChunk(c):
      dec result, bigChunkOverhead()

proc alloc(allocator: var MemRegion, size: Natural): pointer {.inline, gcsafe.} =
  when not UseDestructors:
    result = rawAlloc(allocator, size+sizeof(FreeCell))
    cast[ptr FreeCell](result).zeroField = 1 # mark it as used
    sysAssert(not isAllocatedPtr(allocator, result), "alloc")
    result = cast[pointer](cast[int](result) +% sizeof(FreeCell))
  else:
    result = rawAlloc(allocator, size)

proc alloc0(allocator: var MemRegion, size: Natural): pointer =
  result = alloc(allocator, size)
  if result != nil: zeroMem(result, size)

proc dealloc(allocator: var MemRegion, p: pointer) {.inline.} =
  when not UseDestructors:
    sysAssert(p != nil, "dealloc: p is nil")
    var x = cast[pointer](cast[int](p) -% sizeof(FreeCell))
    sysAssert(x != nil, "dealloc: x is nil")
    sysAssert(isAccessible(allocator, x), "is not accessible")
    sysAssert(cast[ptr FreeCell](x).zeroField == 1, "dealloc: object header corrupted")
    rawDealloc(allocator, x)
    sysAssert(not isAllocatedPtr(allocator, x), "dealloc: object still accessible")
  else:
    rawDealloc(allocator, p)

proc realloc(allocator: var MemRegion, p: pointer, newsize: Natural): pointer =
  result = nil
  if newsize > 0:
    result = alloc(allocator, newsize)
    # A `realloc` that cannot allocate must leave the original block alone and
    # say so with `nil`: that is C's contract, and callers such as
    # `seqimpl.resize` rely on the old block surviving so the sequence keeps its
    # elements. Freeing `p` here would leak nothing but lose everything.
    if result != nil and p != nil:
      copyMem(result, p, min(ptrSize(p), newsize))
      dealloc(allocator, p)
  elif p != nil:
    dealloc(allocator, p)

proc realloc0(allocator: var MemRegion, p: pointer, oldsize, newsize: Natural): pointer =
  result = realloc(allocator, p, newsize)
  if result != nil and newsize > oldsize:
    zeroMem(cast[pointer](cast[uint](result) + uint(oldsize)), newsize - oldsize)

proc deallocOsPages(a: var MemRegion) =
  # we free every 'ordinarily' allocated page by iterating over the page bits:
  var it = addr(a.heapLinks)
  while true:
    let next = it.next
    for i in 0..it.count-1:
      let (p, size) = it.chunks[i]
      when defined(debugHeapLinks):
        cprintf("owner %p; dealloc A: %p size: %ld; next: %p\n", addr(a),
          it, size, next)
      sysAssert size >= PageSize, "origSize too small"
      osDeallocPages(p, size)
    it = next
    if it == nil: break
  # And then we free the pages that are in use for the page bits:
  llDeallocAll(a)

func getFreeMem(a: MemRegion): int {.inline.} = result = a.freeMem
func getTotalMem(a: MemRegion): int {.inline.} = result = a.currMem
func getOccupiedMem(a: MemRegion): int {.inline.} =
  result = a.occ
  # a.currMem - a.freeMem

when usesRegionHandles:
  proc drainForeignFrees(a: var MemRegion) =
    ## Takes in everything other threads freed into `a` so far, all of it:
    ## the allocation paths take it in lazily (a size class's cells when its
    ## chunk runs dry, `MaxSteps` big chunks per big allocation), and until
    ## then those bytes still count as occupied. Every queued cell is a cell of
    ## one of `a`'s own chunks, so each takes the owner's path. A region
    ## already handed back (`releaseMemRegion`) has nothing to drain.
    let handle = a.regionHandle
    if handle != nil:
      for s in 0 .. high(SharedFreeLists):
        if atomicLoadN(addr handle.sharedFreeLists[s], ATOMIC_RELAXED) != nil:
          var it = atomicExchangeN(addr handle.sharedFreeLists[s], nil, ATOMIC_ACQUIRE)
          while it != nil:
            var next: ptr FreeCell = nil
            withFreeCell(it):
              next = it.next
            deallocOwnedCell(a, cast[PSmallChunk](pageAddr(it)), it)
            it = next
      while true:
        let c = takeFromSharedFreeListBigChunks(a)
        if c == nil: break
        deallocBigChunk(a, c)

var gReleasedBytes: int # by all threads so far

proc releaseFreePages(a: var MemRegion): int =
  ## Gives the interior pages of every free big chunk of `a` back to the OS,
  ## keeping them mapped (`osReleasePages`); answers the bytes handed back.
  ##
  ## Only whoever may mutate `a` calls it: its thread, or a waiter collecting
  ## it. Called explicitly, never from alloc/dealloc. What it relies on:
  ## - a free chunk in the matrix holds nothing past its header (`BigChunk`,
  ##   which fits in its first page): with `overwriteFree` off nothing is
  ##   written there, and a later split or `getSmallChunk` writes every header
  ##   field it reads back (`splitChunk2`, `rawAlloc`);
  ## - coalescing reads only the headers at chunk starts (`chunkStarts`), and
  ##   an interior page of a free chunk is never one: a merge `excl`s the
  ##   absorbed header, a split `incl`s the new one;
  ## - small chunks are never returned to the matrix (see `rawDealloc`), so
  ##   their cells cannot be touched.
  ## `osReleasePages` clips each range to whole OS pages, which may be larger
  ## than `PageSize`; a chunk smaller than an OS page releases nothing.
  ## Huge chunks (`HugeChunkSize`, ~1008 MiB and up) are never in the matrix.
  ## Already-released chunks are advised again: the matrix keeps no record of
  ## it, and a second advice on absent pages is a page-table walk.
  when usesRegionHandles:
    # Blocks other threads freed wait on the handle's queues; take them in, so
    # the big ones coalesce with their neighbours before the walk.
    drainForeignFrees(a)
  result = 0
  for fl in 0 ..< RealFli:
    if (a.flBitmap and (1'u32 shl fl)) != 0:
      for sl in 0 ..< MaxSli:
        var c = a.matrix[fl][sl]
        while c != nil:
          if c.size > PageSize:
            inc result, osReleasePages(cast[pointer](c) +! PageSize, c.size - PageSize)
          c = c.next
  if result != 0:
    discard atomicAddFetch(addr gReleasedBytes, result, ATOMIC_RELAXED)

when usesRegionHandles:
  proc collectRegion(a: var MemRegion; epoch: int) =
    ## Brings `a` up to `epoch`. Only whoever may mutate `a` calls it: its
    ## online thread, or a waiter that took it offline-to-collecting.
    let handle = a.regionHandle
    # `epoch` was read with acquire, so this load sees every release that was
    # requested along with it. `seenRelease` belongs to whoever may mutate `a`.
    let release = atomicLoadN(addr gReleaseEpoch, ATOMIC_RELAXED)
    if release != handle.seenRelease:
      handle.seenRelease = release
      discard releaseFreePages(a) # drains too
    else:
      drainForeignFrees(a)
    atomicStoreN(addr handle.occSnapshot, a.occ, ATOMIC_RELAXED)
    atomicStoreN(addr handle.seenEpoch, epoch, ATOMIC_RELEASE)

  proc regionSafepoint(a: var MemRegion) {.inline.} =
    ## The owner's check: one load when no collection was requested.
    let handle = a.regionHandle
    if handle != nil:
      let e = atomicLoadN(addr gCollectEpoch, ATOMIC_ACQUIRE)
      if e != atomicLoadN(addr handle.seenEpoch, ATOMIC_RELAXED):
        # In an offline window a waiter collects it, maybe right now.
        let state = atomicLoadN(addr handle.state, ATOMIC_RELAXED)
        if state == RegionOnline or state == RegionOnlineParticipant:
          collectRegion(a, e)

  proc regionOffline(a: var MemRegion) {.inline.} =
    ## The owner will not touch `a` until `regionOnline`: a waiter may collect
    ## it meanwhile. For blocking calls that never allocate or free.
    let handle = a.regionHandle
    if handle != nil:
      # Offline already (a nested window): a waiter may be collecting it, and
      # storing Offline would let `regionOnline` take it back meanwhile. Only
      # the owner leaves an online state, so nothing changes after the load.
      let state = atomicLoadN(addr handle.state, ATOMIC_RELAXED)
      if state == RegionOnline or state == RegionOnlineParticipant:
        atomicStoreN(addr handle.state, RegionOffline, ATOMIC_RELEASE)

  proc regionOnline(a: var MemRegion) =
    ## Takes `a` back, waiting out a waiter that is collecting it. Online
    ## already (a nested offline window has ended) is fine.
    let handle = a.regionHandle
    if handle != nil:
      let online = if handle.participant: RegionOnlineParticipant
                   else: RegionOnline
      var expected = RegionOffline
      while not atomicCompareExchangeN(addr handle.state, addr expected,
          online, false, ATOMIC_ACQUIRE, ATOMIC_RELAXED):
        if expected == RegionOnline or expected == RegionOnlineParticipant:
          break
        expected = RegionOffline

  proc regionParticipate(a: var MemRegion) =
    ## The owner's promise to pass a safepoint or be offline every so often:
    ## from now on collections wait for `a` while its thread runs. Without it
    ## a running thread's region is skipped, so a thread that never thinks of
    ## collections cannot stall them.
    let handle = a.regionHandle
    if handle != nil:
      handle.participant = true
      # Offline right now: `regionOnline` comes back as a participant.
      var expected = RegionOnline
      discard atomicCompareExchangeN(addr handle.state, addr expected,
          RegionOnlineParticipant, false, ATOMIC_RELEASE, ATOMIC_RELAXED)

  proc requestCollect(releasePages: bool): int =
    ## Starts a collection and answers its ticket for `collectStep`.
    if releasePages:
      discard atomicAddFetch(addr gReleaseEpoch, 1, ATOMIC_RELAXED)
    result = atomicAddFetch(addr gCollectEpoch, 1, ATOMIC_SEQ_CST)

  proc collectStep(self: var MemRegion; ticket: int): bool =
    ## One pass over all regions on behalf of the calling thread, whose region
    ## is `self`: collects its own and every offline one that has not caught up
    ## with `ticket`. Answers whether all of them have, the running regions of
    ## threads that do not participate aside: those are skipped, while those of
    ## participants catch up at their next safepoint.
    result = true
    var h = atomicLoadN(addr allRegions, ATOMIC_ACQUIRE)
    while h != nil:
      if atomicLoadN(addr h.seenEpoch, ATOMIC_ACQUIRE) < ticket:
        let e = atomicLoadN(addr gCollectEpoch, ATOMIC_ACQUIRE)
        if h == self.regionHandle:
          collectRegion(self, e)
        else:
          var expected = RegionOffline
          if atomicCompareExchangeN(addr h.state, addr expected,
              RegionCollecting, false, ATOMIC_ACQUIRE, ATOMIC_RELAXED):
            collectRegion(h.live[], e)
            atomicStoreN(addr h.state, RegionOffline, ATOMIC_RELEASE)
          elif expected == RegionCollecting or
              expected == RegionOnlineParticipant:
            # Another waiter is finishing it, or its thread will.
            result = false
      h = h.allNext

  proc sumRegionOccupied(): int =
    ## The sum of every region's occupied bytes as of its last collection.
    result = 0
    var h = atomicLoadN(addr allRegions, ATOMIC_ACQUIRE)
    while h != nil:
      inc result, atomicLoadN(addr h.occSnapshot, ATOMIC_RELAXED)
      h = h.allNext

when defined(nimTypeNames):
  func getMemCounters(a: MemRegion): (int, int) {.inline.} =
    (a.allocCounter, a.deallocCounter)

# ---------------------- thread memory region -------------------------------


{.pop.}