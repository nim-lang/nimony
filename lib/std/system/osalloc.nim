#
#
#            Nim's Runtime Library
#        (c) Copyright 2016 Andreas Rumpf
#
#    See the file "copying.txt", included in this
#    distribution, for details about the copyright.
#

{.push raises: [], gcsafe.}

func roundup(x, v: int): int {.inline.} =
  result = (x + (v-1)) and not (v-1)
  sysAssert(result >= x, "roundup: result < x")
  #return ((-x) and (v-1)) +% x

sysAssert(roundup(14, PageSize) == PageSize, "invalid PageSize")
sysAssert(roundup(15, 8) == 16, "roundup broken")
sysAssert(roundup(65, 8) == 72, "roundup broken 2")

# ------------ platform specific chunk allocation code -----------

# some platforms have really weird unmap behaviour:
# unmap(blockStart, PageSize)
# really frees the whole block. Happens for Linux/PowerPC for example. Amd64
# and x86 are safe though; Windows is special because MEM_RELEASE can only be
# used with a size of 0. We also allow unmapping to be turned off with
# -d:nimAllocNoUnmap:
const doNotUnmap = not (defined(amd64) or defined(i386)) or
                   defined(windows) or defined(nimAllocNoUnmap)


when defined(nimAllocPagesViaMalloc):
  when not defined(gcArc) and not defined(gcOrc) and not defined(gcAtomicArc) and not defined(gcYrc):
    {.error: "-d:nimAllocPagesViaMalloc is only supported with --mm:arc or --mm:atomicArc or --mm:orc or --mm:yrc".}

  # Declared here: nothing else in the native allocator's system needs libc's
  # heap, so nothing else declares it.
  proc c_malloc(size: csize_t): pointer {.importc: "malloc", header: "<stdlib.h>".}
  proc c_free(p: pointer) {.importc: "free", header: "<stdlib.h>".}

  proc osTryAllocPages(size: int): pointer {.inline.} =
    let base = c_malloc(csize_t size + PageSize - 1 + sizeof(uint32))
    if base == nil: raiseOutOfMem()
    # memory layout: padding + offset (4 bytes) + user_data
    # in order to deallocate: read offset at user_data - 4 bytes,
    # then deallocate user_data - offset
    let offset = PageSize - (cast[int](base) and (PageSize - 1))
    cast[ptr uint32](base +! (offset - sizeof(uint32)))[] = uint32(offset)
    result = base +! offset

  proc osAllocPages(size: int): pointer {.inline.} =
    result = osTryAllocPages(size)
    if result == nil: raiseOutOfMem()

  proc osDeallocPages(p: pointer, size: int) {.inline.} =
    # read offset at p - 4 bytes, then deallocate (p - offset) pointer
    let offset = cast[ptr uint32](p -! sizeof(uint32))[]
    c_free(p -! int(offset))

elif defined(emscripten) and not defined(StandaloneHeapSize):
  const
    PROT_READ  = 1             # page can be read
    PROT_WRITE = 2             # page can be written
    MAP_PRIVATE = 2'i32        # Changes are private

  var MAP_ANONYMOUS {.importc: "MAP_ANONYMOUS", header: "<sys/mman.h>".}: cint
  type
    PEmscriptenMMapBlock = ptr EmscriptenMMapBlock
    EmscriptenMMapBlock {.pure, inheritable.} = object
      realSize: int        # size of previous chunk; for coalescing
      realPointer: pointer     # if < PageSize it is a small chunk

  proc mmap(adr: pointer, len: int, prot, flags, fildes: cint,
            off: int): pointer {.header: "<sys/mman.h>".}

  proc munmap(adr: pointer, len: int) {.header: "<sys/mman.h>".}

  proc osAllocPages(block_size: int): pointer {.inline.} =
    let realSize = block_size + sizeof(EmscriptenMMapBlock) + PageSize + 1
    result = mmap(nil, realSize, PROT_READ or PROT_WRITE,
                             MAP_PRIVATE or MAP_ANONYMOUS, -1, 0)
    if result == nil or result == cast[pointer](-1):
      raiseOutOfMem()

    let realPointer = result
    let pos = cast[int](result)

    # Convert pointer to PageSize correct one.
    var new_pos = cast[int](pos) +% (PageSize - (pos %% PageSize))
    if (new_pos-pos) < sizeof(EmscriptenMMapBlock):
      new_pos = new_pos +% PageSize
    result = cast[pointer](new_pos)

    var mmapDescrPos = cast[int](result) -% sizeof(EmscriptenMMapBlock)

    var mmapDescr = cast[EmscriptenMMapBlock](mmapDescrPos)
    mmapDescr.realSize = realSize
    mmapDescr.realPointer = realPointer

    #c_fprintf(stdout, "[Alloc] size %d %d realSize:%d realPos:%d\n", block_size, cast[int](result), realSize, cast[int](realPointer))

  proc osTryAllocPages(size: int): pointer = osAllocPages(size)

  proc osDeallocPages(p: pointer, size: int) {.inline.} =
    var mmapDescrPos = cast[int](p) -% sizeof(EmscriptenMMapBlock)
    var mmapDescr = cast[EmscriptenMMapBlock](mmapDescrPos)
    munmap(mmapDescr.realPointer, mmapDescr.realSize)

elif defined(genode) and not defined(StandaloneHeapSize):
  include genode/alloc # osAllocPages, osTryAllocPages, osDeallocPages

elif defined(posix) and not defined(StandaloneHeapSize):
  const
    PROT_READ  = 1             # page can be read
    PROT_WRITE = 2             # page can be written

  when defined(netbsd) or defined(openbsd):
    # OpenBSD security for setjmp/longjmp coroutines
    var MAP_STACK {.importc: "MAP_STACK", header: "<sys/mman.h>".}: cint
  else:
    const MAP_STACK = 0             # avoid sideeffects

  when defined(macosx) or defined(freebsd):
    const MAP_ANONYMOUS = 0x1000
    const MAP_PRIVATE = 0x02        # Changes are private
  elif defined(sunos):
    const MAP_ANONYMOUS = 0x100
    const MAP_PRIVATE = 0x02        # Changes are private
  elif defined(linux):
    # asm-generic value, shared by amd64/arm64/i386 (all supported Linux
    # arches; mips/alpha/sparc diverge but std/posix rejects those upfront).
    const MAP_ANONYMOUS = 0x20
    const MAP_PRIVATE = 0x02        # Changes are private
  elif defined(haiku):
    const MAP_ANONYMOUS = 0x08
    const MAP_PRIVATE = 0x02
  else:  # posix including netbsd or openbsd
    var
      MAP_ANONYMOUS {.importc: "MAP_ANONYMOUS", header: "<sys/mman.h>".}: cint
      MAP_PRIVATE {.importc: "MAP_PRIVATE", header: "<sys/mman.h>".}: cint

  proc mmap(adr: pointer, len: csize_t, prot, flags, fildes: cint,
            off: int): pointer {.importc: "mmap".}

  proc munmap(adr: pointer, len: csize_t): cint {.importc: "munmap".}

  proc osAllocPages(size: int): pointer {.inline.} =
    result = mmap(nil, cast[csize_t](size), cint(PROT_READ or PROT_WRITE),
                             cint(MAP_ANONYMOUS or MAP_PRIVATE or MAP_STACK), cint(-1), 0)
    if result == nil or result == cast[pointer](-1):
      raiseOutOfMem()

  proc osTryAllocPages(size: int): pointer {.inline.} =
    result = mmap(nil, cast[csize_t](size), cint(PROT_READ or PROT_WRITE),
                             cint(MAP_ANONYMOUS or MAP_PRIVATE or MAP_STACK), cint(-1), 0)
    if result == cast[pointer](-1): result = nil

  proc osDeallocPages(p: pointer, size: int) {.inline.} =
    # Deliberately a `proc`: with `reallyOsDealloc` enabled this unmaps pages;
    # the current no-op configuration must not hide that contract.
    when reallyOsDealloc: discard munmap(p, cast[csize_t](size))

elif defined(windows) and not defined(StandaloneHeapSize):
  const
    # Typed `int32` to match `VirtualAlloc`/`VirtualFree`'s flag params (Nimony
    # does not implicitly narrow the default `int` literals to `int32`).
    MEM_RESERVE = 0x2000'i32
    MEM_COMMIT = 0x1000'i32
    MEM_TOP_DOWN = 0x100000'i32
    PAGE_READWRITE = 0x04'i32

    MEM_DECOMMIT = 0x4000'i32
    MEM_RELEASE = 0x8000'i32

  # `dynlib` = static import library on every backend (see `system/exits`).
  proc virtualAlloc(lpAddress: pointer, dwSize: int, flAllocationType,
                    flProtect: int32): pointer {.
                    stdcall, importc: "VirtualAlloc", dynlib: "kernel32".}

  proc virtualFree(lpAddress: pointer, dwSize: int,
                   dwFreeType: int32): cint {.stdcall,
                   importc: "VirtualFree", dynlib: "kernel32".}

  proc osAllocPages(size: int): pointer {.inline.} =
    result = virtualAlloc(nil, size, MEM_RESERVE or MEM_COMMIT,
                          PAGE_READWRITE)
    if result == nil: raiseOutOfMem()

  proc osTryAllocPages(size: int): pointer {.inline.} =
    result = virtualAlloc(nil, size, MEM_RESERVE or MEM_COMMIT,
                          PAGE_READWRITE)

  proc osDeallocPages(p: pointer, size: int) {.inline.} =
    # according to Microsoft, 0 is the only correct value for MEM_RELEASE:
    # This means that the OS has some different view over how big the block is
    # that we want to free! So, we cannot reliably release the memory back to
    # Windows :-(. We have to live with MEM_DECOMMIT instead.
    # Well that used to be the case but MEM_DECOMMIT fragments the address
    # space heavily, so we now treat Windows as a strange unmap target.
    when reallyOsDealloc:
      if virtualFree(p, 0, MEM_RELEASE) == 0:
        cprintf "virtualFree failing!"
        rawQuit 1
    #VirtualFree(p, size, MEM_DECOMMIT)

elif defined(wasm32) and defined(standalone):
  # Growing page provider over wasm linear memory (ward-bridge B0): the
  # allocator draws pages from the end of linear memory, growing it on
  # demand via memory.grow — no fixed reservation, so a small module
  # stays small and a viewer's caches can budget in the hundreds of MB.
  # An optional ceiling (set by the host at startup from device signals —
  # D8: budgets are device-derived) turns growth failures into ordinary
  # out-of-memory before the browser's own tab limit does it for us.
  const WasmPageSize = 65536
  var
    wasmBump: int = 0        # next free byte; 64 KiB-aligned start (> PageSize)
    heapCeiling: int = 0     # 0 = uncapped (the host's tab limit rules)

  func wasmMemorySize(): int32 {.importc: "__builtin_wasm_memory_size".}
  proc wasmMemoryGrow(delta: int32): int32 {.importc: "__builtin_wasm_memory_grow".}

  proc setWasmHeapCeiling*(bytes: int) =
    ## Host-set upper bound on total linear memory (bytes; 0 = uncapped).
    ## Public Nim API; apps that let the host set it export a main-module
    ## wrapper (jorogumo export roots are main-module exportc procs only).
    heapCeiling = bytes

  proc ensureCapacity(needEnd: int): bool =
    let haveEnd = int(wasmMemorySize()) * WasmPageSize
    if needEnd <= haveEnd: return true
    if heapCeiling > 0 and needEnd > heapCeiling: return false
    let deltaPages = (needEnd - haveEnd + WasmPageSize - 1) div WasmPageSize
    result = wasmMemoryGrow(int32(deltaPages)) >= 0

  proc osAllocPages(size: int): pointer {.inline.} =
    if wasmBump == 0:
      # first use: start at the current end of memory (above the module's
      # static data + shadow stack), 64 KiB-page aligned by construction
      wasmBump = int(wasmMemorySize()) * WasmPageSize
    if not ensureCapacity(wasmBump + size):
      raiseOutOfMem()
    result = cast[pointer](wasmBump)
    inc wasmBump, size

  proc osTryAllocPages(size: int): pointer {.inline.} =
    result = nil   # explicit: nimony's init prover rejects the implicit zero
    if wasmBump == 0:
      wasmBump = int(wasmMemorySize()) * WasmPageSize
    if not ensureCapacity(wasmBump + size): return nil
    result = cast[pointer](wasmBump)
    inc wasmBump, size

  proc osDeallocPages(p: pointer, size: int) {.inline.} =
    # bump arena: only the most recent block can be returned
    if wasmBump - size == cast[int](p):
      dec wasmBump, size

elif defined(embedded) or defined(StandaloneHeapSize):
  # `defined(embedded)` is `--os:embedded`: bare metal, where there is no OS to
  # ask for pages and the heap is whatever the image reserved for itself.
  #
  # This used to read `hostOS == "standalone"`. Nimony does not expose `hostOS`
  # (see `nifconfig`, which derives its own `hostCPU`/`hostOS` consts precisely
  # because the magics are missing), so that arm was not merely unreachable — the
  # identifier is undeclared, and naming it in the condition is an error even
  # when an earlier `or` operand already decided the branch.
  # The heap is the one the board layout reserved, not a `.bss` array standing in
  # for it. An array would be a second answer to "how much RAM may the allocator
  # have?" — the layout file already says, and it says it where the stacks and the
  # globals are sized too, so the three cannot silently add up to more than the
  # part has. `heapStart`/`heapSize` are link-time constants the image writer
  # patches in (`nifasm`'s `(heapstart)`/`(heapsize)`).
  when defined(amd64) or not defined(embedded):
    # Bare-metal x86-64 is a UEFI application (nifasm writes it as one): the
    # firmware loads the whole image and zero-fills its `.bss`, and there is no
    # board layout to be the second answer the comment above warns about — the
    # image IS the reservation. A hosted `-d:StandaloneHeapSize` build has no
    # board layout either. So the heap is a `.bss` region of it, sized by
    # `-d:efiHeapSize=N`, and it costs nothing on disk: nifasm writes only a
    # section's initialized prefix.
    const efiHeapSize {.intdefine.} = 16 * 1024 * 1024
    # The allocator needs page-aligned chunks, and a back end may place the
    # array at any alignment: reserve one page more and start on a page.
    var efiHeap {.noinit.}: array[efiHeapSize + PageSize, byte]

    proc heapStart(): pointer {.inline.} =
      cast[pointer]((cast[int](addr efiHeap[0]) + PageSize - 1) and not (PageSize - 1))
    func heapSize(): uint {.inline.} = uint(efiHeapSize)
  else:
    func heapStart(): pointer {.intrinsic: "HeapStart".}
    func heapSize(): uint {.intrinsic: "HeapSize".}

  var bumpPointer = 0

  proc heapLimit(): int {.inline.} =
    cast[int](heapStart()) + int(heapSize())

  proc bumpFrom(size: int): pointer {.inline.} =
    ## The shared arm. `nil` when the request does not fit, which is the whole
    ## difference between the two callers below.
    if bumpPointer == 0: bumpPointer = cast[int](heapStart())
    if size >= 0 and bumpPointer + size <= heapLimit():
      result = cast[pointer](bumpPointer)
      inc bumpPointer, size
    else:
      result = nil

  when defined(amd64):
    # A kernel outgrows the `.bss` arena once it manages memory itself: it then
    # installs a page source, and chunks the arena cannot serve come from it.
    # The arena stays what early boot allocates from.
    type
      PageSourceAlloc* = proc (size: int): nil pointer {.nimcall, raises: [], gcsafe.}
        ## `size` bytes, page-aligned and a multiple of `PageSize`; nil when out
        ## of memory.
      PageSourceFree* = proc (p: pointer; size: int) {.nimcall, raises: [], gcsafe.}
        ## Takes back exactly what one `PageSourceAlloc` call returned.

    var
      pageSourceAlloc: PageSourceAlloc = nil
      pageSourceFree: PageSourceFree = nil

    proc setPageSource*(alloc: PageSourceAlloc; free: PageSourceFree) =
      ## Bare-metal x86-64 only. Call once, before anything could have come
      ## from a previous source.
      pageSourceAlloc = alloc
      pageSourceFree = free

  proc pagesFrom(size: int): pointer {.inline.} =
    result = bumpFrom(size)
    when defined(amd64):
      if result == nil and pageSourceAlloc != nil:
        result = pageSourceAlloc(size)

  proc osAllocPages(size: int): pointer {.inline.} =
    result = pagesFrom(size)
    if result == nil: raiseOutOfMem()

  proc osTryAllocPages(size: int): pointer {.inline.} =
    # `nil` on failure is the whole difference between this and `osAllocPages`,
    # and the branch did not say it: with no `else`, `result` was whatever the
    # slot held. Nim zero-initialises it and hid the bug; nimony's
    # initialisation analysis refuses to prove it and found it.
    result = pagesFrom(size)

  proc osDeallocPages(p: pointer, size: int) {.inline.} =
    when defined(amd64):
      let a = cast[int](p)
      if pageSourceFree != nil and
          (a < cast[int](heapStart()) or a >= heapLimit()):
        pageSourceFree(p, size)
        return
    # A bump allocator can only give back the last thing it handed out; anything
    # else stays lost until reset. That is the trade a firmware image makes for a
    # page allocator with no bookkeeping of its own, and `alloc.nim` recycles
    # within its own chunks regardless.
    if bumpPointer-size == cast[int](p):
      dec bumpPointer, size

else:
  {.error: "Port memory manager to your platform".}

# ------------ handing the pages of a free range back to the OS -----------
# `osReleasePages` tells the OS that the contents of `[p, p+size)` are no longer
# needed while keeping the range mapped and usable: the allocator's bookkeeping
# does not change, and the next touch gets fresh pages (zero-filled on Linux,
# undefined elsewhere). Answers the bytes it advised, 0 on targets without such
# a call.
#
# `p` and `size` are multiples of `PageSize`, which is 4 KiB everywhere, but the
# OS page may be larger (16 KiB or 64 KiB on arm64 and ppc64 Linux, 16 KiB on
# Apple silicon), and `madvise` rounds the length up to it. So the range is
# clipped inward to whole OS pages first (`releasableRange`): what lies
# outside it may be the next live chunk.
#
# Only `releaseFreePages` calls it, never the alloc/dealloc paths.

include "releaserange"

when defined(nimAllocPagesViaMalloc) or defined(StandaloneHeapSize) or
     defined(emscripten) or defined(genode):
  # The pages belong to malloc, to a fixed heap, or to a target without advice.
  proc osReleasePages(p: pointer, size: int): int {.inline.} = 0

elif defined(posix) and (defined(linux) or defined(macosx) or defined(freebsd) or
     defined(netbsd) or defined(openbsd) or defined(dragonfly)):
  proc madvise(adr: pointer, len: csize_t, advice: cint): cint {.importc: "madvise".}
    ## Libc's, or on the libc-free Linux and FreeBSD builds the raw syscall
    ## (arkham's `LinuxSyscalls`/`FreeBsdSyscalls`). Both answer 0 on success.
  # Literal values where the native backend, which reads no C header, runs.
  when defined(linux):
    # Drops the pages now, so RSS falls at once; a later touch maps zero pages.
    const MADV_RELEASE = cint(4) # MADV_DONTNEED
  elif defined(macosx) or defined(freebsd):
    # The BSDs and macOS: the kernel reclaims the pages lazily, under pressure.
    const MADV_RELEASE = cint(5) # MADV_FREE
  else:
    var MADV_RELEASE {.importc: "MADV_FREE", header: "<sys/mman.h>".}: cint

  when defined(nimNoLibc) and not defined(macosx):
    # No libc, so no `sysconf`. amd64 has 4 KiB pages. Elsewhere the kernel may
    # use up to 64 KiB, and clipping to more than its page size is always safe.
    proc osPage(): int {.inline.} =
      when defined(amd64): 4096 else: 65536
  else:
    proc sysconf(name: cint): int {.importc: "sysconf".}
    when defined(macosx):
      const SC_PAGESIZE = cint(29)
    else:
      var SC_PAGESIZE {.importc: "_SC_PAGESIZE", header: "<unistd.h>".}: cint

    var osPageSize: int # 0 until the first release; relaxed atomics, racing threads store the same value

    proc osPage(): int =
      result = atomicLoadN(addr osPageSize, ATOMIC_RELAXED)
      if result == 0:
        result = sysconf(SC_PAGESIZE)
        atomicStoreN(addr osPageSize, result, ATOMIC_RELAXED)

  proc osReleasePages(p: pointer, size: int): int =
    let page = osPage()
    let (first, len) = releasableRange(cast[int](p), size, page)
    if len > 0 and madvise(cast[pointer](first), cast[csize_t](len), MADV_RELEASE) == 0:
      result = len
    else:
      result = 0

elif defined(windows):
  const MEM_RESET = 0x80000'i32
  type SystemInfo {.pure.} = object # SYSTEM_INFO
    oemId: uint32
    pageSize: uint32
    minimumApplicationAddress, maximumApplicationAddress: pointer
    activeProcessorMask: uint
    numberOfProcessors, processorType, allocationGranularity: uint32
    processorLevel, processorRevision: uint16
  proc getSystemInfo(info: ptr SystemInfo) {.stdcall, importc: "GetSystemInfo",
                                             dynlib: "kernel32".}
  type MemoryBasicInformation {.pure.} = object # MEMORY_BASIC_INFORMATION
    baseAddress, allocationBase: pointer
    allocationProtect: uint32
    when sizeof(int) == 8:
      partitionId: uint16
    regionSize: uint
    state, protect, typ: uint32
  proc virtualQuery(lpAddress: pointer, lpBuffer: ptr MemoryBasicInformation,
                    dwLength: int): int {.stdcall, importc: "VirtualQuery",
                                          dynlib: "kernel32".}

  var osPageSize: int # 0 until the first release; relaxed atomics, racing threads store the same value

  proc osReleasePages(p: pointer, size: int): int =
    var page = atomicLoadN(addr osPageSize, ATOMIC_RELAXED)
    if page == 0:
      var info = default(SystemInfo)
      getSystemInfo(addr info)
      page = int(info.pageSize)
      atomicStoreN(addr osPageSize, page, ATOMIC_RELAXED)
    let (first, len) = releasableRange(cast[int](p), size, page)
    # The range stays committed; Windows may discard its contents instead of
    # paging them out. `flProtect` is ignored for MEM_RESET but must be valid.
    result = 0
    if len <= 0:
      discard
    elif virtualAlloc(cast[pointer](first), len, MEM_RESET, PAGE_READWRITE) != nil:
      result = len
    else:
      # One call cannot cross from one `VirtualAlloc` allocation into the next
      # (ERROR_INVALID_ADDRESS), and a free chunk does when the allocator has
      # merged adjacent allocations. Reset it one allocation at a time: a
      # region `VirtualQuery` reports never crosses an allocation's end.
      var cur = first
      let last = first + len
      while cur < last:
        var info = default(MemoryBasicInformation)
        if virtualQuery(cast[pointer](cur), addr info, sizeof(MemoryBasicInformation)) == 0:
          break
        var n = cast[int](info.baseAddress) + cast[int](info.regionSize) - cur
        if n <= 0: break
        if n > last - cur: n = last - cur
        if info.state == MEM_COMMIT.uint32 and
            virtualAlloc(cast[pointer](cur), n, MEM_RESET, PAGE_READWRITE) != nil:
          inc result, n
        cur = cur + n

else:
  # Haiku, Solaris and the rest: no advice wired up.
  proc osReleasePages(p: pointer, size: int): int {.inline.} = 0

{.pop.}
