#       Nif library
# (c) Copyright 2026 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

## Virtual filesystem abstraction for nimony, hexer, nifc, and nifmake.
##
## Built on the **relay** pattern from
## https://nim-lang.org/blog/relays.rst — every file operation is a
## module-level proc variable initialized to a default that calls
## straight through to the OS. Drivers reassign at startup; adapters
## capture the previous relay and wrap it (logging, sandboxing, in-memory
## cache, build cache, …).
##
## Day-zero behavior is identical to direct syncio/memfiles/os calls.
## The point is the swappable seam, not yet the swapping.

when defined(nimony):
  {.feature: "lenientnils".}
  # The `*Relay` hooks are installed once at startup; the compiler is
  # single threaded.
  {.feature: "assumeSync".}

##
## Mmap'd reads return a `VfsBlob` rather than a raw `MemFile`. The blob
## carries an opaque cookie + cleanup proc supplied by the backend; its
## destructor calls cleanup so e.g. an LMDB-backed driver can close the
## read-transaction that owns its mmap'd pointer at exactly the right
## time. The default disk backend wraps a `MemFile`; an LMDB backend
## wraps a `MDB_txn`; a sandbox adapter would wrap whatever its source
## blob is and refuse to provide one for paths outside the allow-list.

import std / [memfiles, syncio, times]

# --- profiling --------------------------------------------------------
#
# Compile with `-d:vfsProfile` to record per-op counts and elapsed time.
# Each process emits a one-line summary at exit; the build driver
# invokes many short-lived processes, so `awk` over the lines aggregates
# totals across the whole build.

when defined(vfsProfile):
  type
    VfsCounter* = object
      count*: int
      ns*: int64
      bytes*: int64

  var
    statOpenMmap*: VfsCounter
    statRead*:     VfsCounter
    statWrite*:    VfsCounter
    statExists*:   VfsCounter
    statMtime*:    VfsCounter
    statRemove*:   VfsCounter

  import std/strutils

  proc dumpVfsProfile*(label: string) =
    template emit(name: string; c: VfsCounter) =
      stderr.writeLine "[vfs] " & label & " " & name &
        " count=" & $c.count &
        " ms=" & formatFloat(float(c.ns) / 1_000_000.0, ffDecimal, 3) &
        " bytes=" & $c.bytes
    emit "openMmap", statOpenMmap
    emit "read",     statRead
    emit "write",    statWrite
    emit "exists",   statExists
    emit "mtime",    statMtime
    emit "remove",   statRemove
else:
  template dumpVfsProfile*(label: string) = discard

const nanosPerSec: int64 = 1_000_000_000'i64

type
  FileWriteMode* = enum
    AlwaysWrite,
    OnlyIfChanged

# --- atomic replacement ---------------------------------------------------
#
# Never truncate a .nif or .bif that a reader may have mmap'd.

import std / atomics

when defined(windows):
  proc osProcessId(): int32 {.importc: "GetCurrentProcessId", stdcall,
                              dynlib: "kernel32".}
else:
  proc osProcessId(): int32 {.importc: "getpid".}

when defined(nimony):
  var atomicWriteCounter: int = 0
  proc nextTempSeq(): int = atomicFetchAdd(atomicWriteCounter, 1)
else:
  var atomicWriteCounter: Atomic[int]
  proc nextTempSeq(): int = atomicWriteCounter.fetchAdd(1)

proc atomicTempPath*(target: string): string =
  ## A sibling temp path for an atomic replacement of `target`
  result = target & ".tmp." & $int(osProcessId()) & "." & $nextTempSeq()

when defined(windows):
  proc vfsSleepMs*(ms: uint32) {.importc: "Sleep", stdcall, dynlib: "kernel32".}
elif defined(nimony):
  # `nanosleep`, not libc's `usleep`: the native backend links no libc and
  # knows `nanosleep` as the syscall it is.
  from std / posix / posix import Timespec, nanosleep
  proc vfsSleepMs*(ms: uint32) =
    var req = Timespec()
    req.tv_sec = typeof(req.tv_sec)(clong(ms div 1000'u32))
    req.tv_nsec = clong(ms mod 1000'u32) * 1_000_000
    var rem = Timespec()
    discard nanosleep(req, rem)
else:
  from std / os import sleep
  proc vfsSleepMs*(ms: uint32) = sleep(int(ms))

var vfsLastMoveError*: int32 = 0
  ## The OS error code of the last failed `vfsMoveInto` attempt (0 when the
  ## last move succeeded): the difference between "locked by a concurrent
  ## build" and a real path bug, so a caller that quits on a failed move
  ## quotes it.

proc isTransientMoveError(code: int32): bool =
  ## Windows refuses `MoveFileEx(REPLACE_EXISTING)` while either file is open
  ## without `FILE_SHARE_DELETE`: 5 (access denied, e.g. a running
  ## executable), 32 (sharing violation, e.g. a scanner holding the fresh
  ## temp), 33 (lock violation). All three can clear on their own. POSIX
  ## `rename` has no transient failure here (the temp is a sibling, so no
  ## `EXDEV` either), so nothing retries there.
  when defined(windows):
    # An array, not a set: a `set[int32]` is rejected when this file is
    # recompiled for a Windows target.
    result = code in [5'i32, 32, 33]
  else:
    result = false

type
  MoveAttempt = proc (src, dst: string): bool {.nimcall.}
    ## One move attempt: true when it landed, and on failure it sets
    ## `vfsLastMoveError`.

proc moveWithRetry(src, dst: string; attempt: MoveAttempt): bool =
  ## Retries `attempt` while its failure is transient, with a doubling
  ## backoff (~1.7s over 13 attempts), then gives up.
  var
    delayMs = 10'u32
    tries = 0
  result = false
  while true:
    if attempt(src, dst):
      result = true
      break
    inc tries
    if tries > 12 or not isTransientMoveError(vfsLastMoveError):
      result = false
      break
    vfsSleepMs(delayMs)
    delayMs = min(delayMs * 2, 200'u32)

when defined(nimony):
  import std / [os, dirs, paths]
  import std / private / oscommons
  from std / oserrors import OSErrorCode, osLastError
  # Nimony's stdlib procs are `.raises`. Wrap them so vfs.nim stays
  # non-raising (the rest of the compiler is wired that way).
  proc unixModTime(p: string): int64 =
    try: getLastModificationTime(p) except: 0'i64
  proc unixNow(): int64 =
    try:
      let t = getTime()
      toUnix(t) * nanosPerSec + int64(t.nanosecond)
    except: 0'i64
  proc rmPath(p: string) =
    try: removeFile(path(p)) except: discard
  proc tryMoveOnce(src, dst: string): bool =
    vfsLastMoveError = 0
    try:
      result = tryMoveFSObject(src, dst, false)
    except:
      result = false
    if not result:
      # `tryMoveFSObject` already read the code to raise with; the mapping
      # to an `ErrorCode` is pure Nim, so the last error is still the move's.
      vfsLastMoveError = int32(osLastError())
  proc moveIntoImpl(src, dst: string): bool =
    result = moveWithRetry(src, dst, tryMoveOnce)
  proc removeTreeImpl(d: string) =
    try:
      for it in walkDir(path(d)):
        if it.kind == pcDir: removeTreeImpl($it.path)
        else: discard tryRemoveFile(it.path)
      discard tryRemoveFinalDir(path(d))
    except: discard
  proc readBytes(p: string): string =
    try: readFile(p) except: ""
  proc createDirImpl(d: string): bool =
    try: tryCreateFinalDir(path(d)) == Success except: false
  proc removeDirImpl(d: string) =
    try: discard tryRemoveFinalDir(path(d)) except: discard

  proc writeBytes(p, c: string) =
    let tmp = atomicTempPath(p)
    vfsLastMoveError = 0
    var ok = false
    try:
      writeFile(tmp, c)
      ok = moveIntoImpl(tmp, p)
    except:
      ok = false
    if not ok:
      try: removeFile(path(tmp)) except: discard   # no `.tmp.NNN` litter
      quit "vfs: write failed: " & p & " (error " & $vfsLastMoveError & ")"

  proc fileMaybeExists(p: string): bool =
    try: fileExists(p) except: false
  proc openMmapImpl(p: string): MemFile =
    try: memfiles.open(p) except: quit "vfs: open failed: " & p
else:
  import std / [os]
  proc unixModTime(path: string): int64 =
    let t = getLastModificationTime(path)
    toUnix(t) * nanosPerSec + int64(t.nanosecond)
  proc unixNow(): int64 =
    let t = getTime()
    toUnix(t) * nanosPerSec + int64(t.nanosecond)
  proc rmPath(path: string) = removeFile(path)
  proc tryMoveOnce(src, dst: string): bool =
    vfsLastMoveError = 0
    try:
      moveFile(src, dst)
      result = true
    except OSError:
      vfsLastMoveError = int32(osLastError())
      result = false
    except CatchableError:
      result = false
  proc moveIntoImpl(src, dst: string): bool =
    result = moveWithRetry(src, dst, tryMoveOnce)
  proc removeTreeImpl(d: string) =
    try: removeDir(d) except CatchableError: discard
  proc readBytes(p: string): string = readFile(p)
  proc createDirImpl(d: string): bool =
    try: not existsOrCreateDir(d) except CatchableError: false
  proc removeDirImpl(d: string) =
    try: removeDir(d) except CatchableError: discard
  proc writeBytes(p, c: string) =
    let tmp = atomicTempPath(p)
    try:
      writeFile(tmp, c)
      if not moveIntoImpl(tmp, p):
        raise newException(IOError, "move failed: " & p &
                                     " (error " & $vfsLastMoveError & ")")
    except CatchableError:
      try: removeFile(tmp) except CatchableError: discard   # no `.tmp.NNN` litter
      raise
  proc fileMaybeExists(p: string): bool = fileExists(p)
  when defined(windows):
    import std / [winlean, widestrs]
    proc openMmapImpl(p: string): MemFile =
      # `memfiles.open` shares a read-only file for reading only, so it fails
      # with a sharing violation while another process moves a file into its
      # place (how every artifact is published, see `vfsMoveInto`). Same
      # mapping, with the sharing a reader of a replaceable file needs.
      let h = createFileW(newWideCString(p), GENERIC_READ,
                          FILE_SHARE_READ or FILE_SHARE_WRITE or FILE_SHARE_DELETE,
                          nil, OPEN_EXISTING,
                          FILE_ATTRIBUTE_READONLY or FILE_FLAG_RANDOM_ACCESS, 0)
      if h == INVALID_HANDLE_VALUE: raiseOSError(osLastError(), p)
      var hi: DWORD = 0
      let lo = getFileSize(h, addr hi)
      let m = createFileMappingW(h, nil, PAGE_READONLY, 0, 0, nil)
      if m == 0:
        let e = osLastError()
        discard closeHandle(h)
        raiseOSError(e, p)
      let mem = mapViewOfFileEx(m, FILE_MAP_READ, 0, 0, 0, nil)
      if mem == nil:
        let e = osLastError()
        discard closeHandle(m)
        discard closeHandle(h)
        raiseOSError(e, p)
      discard closeHandle(h)  # the mapping keeps the file open
      result = MemFile(mem: mem, size: int((int64(hi) shl 32) or int64(uint32(lo))),
                       fHandle: INVALID_HANDLE_VALUE, mapHandle: m, wasOpened: true)
  else:
    proc openMmapImpl(p: string): MemFile = memfiles.open(p)

proc vfsMoveInto*(src, dst: string): bool =
  ## Move `src` onto `dst` as a single filesystem operation, replacing whatever
  ## was there. The point is that `dst` is never opened for writing: a reader
  ## that mmap'd it, or a process currently executing it, keeps the old inode
  ## and is undisturbed, while everyone who opens the path afterwards sees the
  ## complete new file. There is no window in which `dst` is half-written.
  ##
  ## This is what makes a build artefact safe to publish from several processes
  ## at once. Writing one in place is not: a concurrent `execve` of a partially
  ## written executable fails with ETXTBSY ("Text file busy"), and so does
  ## writing one that somebody else is executing.
  ##
  ## A Windows sharing violation clears on its own (the fresh temp being
  ## scanned, say), so a transient failure is retried here with backoff;
  ## `vfsLastMoveError` holds the last code when it gives up. Whether an
  ## already-published `dst` may stand in for ours is the caller's policy.
  moveIntoImpl(src, dst)

proc vfsTryLock*(lock: string): bool =
  ## Take the cross-process lock `lock` (a path): true when this call took it,
  ## false when another process holds it. The lock is a directory because
  ## creating one either succeeds or finds it there, atomically, on every OS.
  createDirImpl(lock)

proc vfsUnlock*(lock: string) =
  removeDirImpl(lock)

proc vfsRemoveTree*(dir: string) =
  ## Remove `dir` and everything below it. Best effort: it exists to clean up
  ## a scratch directory this process created for itself, and failing to do
  ## so must never fail a build.
  removeTreeImpl(dir)

# --- relays ---------------------------------------------------------------
#
# Mtimes are exposed as `int64` nanoseconds since the Unix epoch. Whole-second
# resolution caused spurious rebuilds when an output landed in the same wall
# second as one of its inputs (input mtime tied with output mtime → `>=`
# triggered rebuild). nifmake's `<` / `>=` comparisons keep their meaning.

# --- VfsBlob: backend-owned, mmap-friendly read handle -------------------

type
  VfsBlob* = object
    ## Opaque mmap'd read handle. `data` points at `size` bytes of
    ## contiguous read-only content. The disk-backed default fills `mf`
    ## inline and uses `closeMemFileBlob` as cleanup; alternative
    ## backends (LMDB, in-memory cache, …) leave `mf` zero-initialised
    ## and use `cookie` for whatever they need to release. The caller
    ## drops the blob via `closeBlob`, which calls cleanup. Explicit
    ## close — same lifecycle shape as the `MemFile` it replaces.
    data*: pointer
    size*: int
    mf: MemFile
    cookie*: pointer
    cleanup: proc (b: var VfsBlob) {.nimcall.}

func initBlob*(data: pointer; size: int;
               cookie: pointer = nil;
               cleanup: proc (b: var VfsBlob) {.nimcall.} = nil): VfsBlob =
  ## Constructor for non-MemFile backends.
  VfsBlob(data: data, size: size, cookie: cookie, cleanup: cleanup)

proc closeBlob*(b: var VfsBlob) =
  ## Release the backend resource (mmap unmap, LMDB read txn close, …).
  ## Safe to call multiple times — the second call is a no-op.
  if b.cleanup != nil:
    b.cleanup(b)
  b.data = nil
  b.size = 0
  b.mf = default(MemFile)
  b.cookie = nil
  b.cleanup = nil

# Default disk backend: wrap a MemFile in a VfsBlob whose cleanup runs
# `memfiles.close`. MemFile is plain data (no destructor) so we just
# copy its fields into the blob — no heap alloc per open.

proc closeMemFileBlob(b: var VfsBlob) {.nimcall.} =
  try: memfiles.close(b.mf) except: discard

func fromMemFile*(mf: sink MemFile): VfsBlob =
  ## Wrap an already-opened MemFile in a blob whose cleanup closes it.
  result = VfsBlob(data: mf.mem, size: mf.size, mf: mf,
                   cookie: nil, cleanup: closeMemFileBlob)

var openMmapRelay*: proc (path: string): VfsBlob {.nimcall.} =
  proc (path: string): VfsBlob = fromMemFile(openMmapImpl(path))

var readBytesRelay*: proc (path: string): string {.nimcall.} =
  proc (path: string): string = readBytes(path)

var writeBytesRelay*: proc (path, content: string) {.nimcall.} =
  proc (path, content: string) = writeBytes(path, content)

var existsRelay*: proc (path: string): bool {.nimcall.} =
  proc (path: string): bool = fileMaybeExists(path)

var mtimeRelay*: proc (path: string): int64 {.nimcall.} =
  proc (path: string): int64 = unixModTime(path)

var nowRelay*: proc (): int64 {.nimcall.} =
  proc (): int64 = unixNow()

var removeRelay*: proc (path: string) {.nimcall.} =
  proc (path: string) = rmPath(path)

# --- portable wrappers ----------------------------------------------------

when defined(vfsProfile):
  proc vfsOpenMmap*(path: string): VfsBlob =
    let t0 = getMonoTime()
    result = openMmapRelay(path)
    inc statOpenMmap.count
    statOpenMmap.bytes += result.size
    statOpenMmap.ns += inNanoseconds(getMonoTime() - t0)

  proc vfsRead*(path: string): string =
    let t0 = getMonoTime()
    result = readBytesRelay(path)
    inc statRead.count
    statRead.bytes += result.len
    statRead.ns += inNanoseconds(getMonoTime() - t0)

  proc vfsWrite*(path, content: string) =
    let t0 = getMonoTime()
    writeBytesRelay(path, content)
    inc statWrite.count
    statWrite.bytes += content.len
    statWrite.ns += inNanoseconds(getMonoTime() - t0)

  proc vfsExists*(path: string): bool =
    let t0 = getMonoTime()
    result = existsRelay(path)
    inc statExists.count
    statExists.ns += inNanoseconds(getMonoTime() - t0)

  proc vfsMtime*(path: string): int64 =
    let t0 = getMonoTime()
    result = mtimeRelay(path)
    inc statMtime.count
    statMtime.ns += inNanoseconds(getMonoTime() - t0)

  proc vfsNow*(): int64 {.inline.} = nowRelay()

  proc vfsRemove*(path: string) =
    let t0 = getMonoTime()
    removeRelay(path)
    inc statRemove.count
    statRemove.ns += inNanoseconds(getMonoTime() - t0)
else:
  proc vfsOpenMmap*(path: string): VfsBlob {.inline.} = openMmapRelay(path)
  proc vfsRead*(path: string): string {.inline.} = readBytesRelay(path)
  proc vfsWrite*(path, content: string) {.inline.} = writeBytesRelay(path, content)
  proc vfsExists*(path: string): bool {.inline.} = existsRelay(path)
  proc vfsMtime*(path: string): int64 {.inline.} = mtimeRelay(path)
  proc vfsNow*(): int64 {.inline.} = nowRelay()
  proc vfsRemove*(path: string) {.inline.} = removeRelay(path)

proc vfsWriteIfChanged*(path, content: string) =
  ## Leaves `path` and its mtime alone when it already holds `content`, so a
  ## consumer of it does not run again for nothing. nifmake notices a node
  ## that rewrote none of its outputs and re-stamps them itself.
  if not (vfsExists(path) and vfsRead(path) == content):
    vfsWrite(path, content)
