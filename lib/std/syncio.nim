{.feature: "lenientnils".}
{.feature: "staticContracts".}

import std/formatfloat

import std/commonio
export commonio

# Freestanding IO: a `File` is a small heap object holding the raw OS file
# handle plus its own read/write buffers (`seq[char]`, so the allocator
# manages the memory for us).
#
# On POSIX all IO goes through the `read`/`write`/`open`/`close`/`lseek`
# syscalls, which arkham lowers to bare `syscall` instructions — so no libc
# `FILE*`/stdio is linked and the result is a self-contained static binary.
#
# On Windows there is no stable syscall ABI, so the same buffering sits on top
# of the kernel32 primitives (`ReadFile`/`WriteFile`/`CreateFileW`/
# `CloseHandle`/`SetFilePointer`) instead. `<windows.h>`/`kernel32` is the OS
# API, not the C runtime, so the build stays free of msvcrt's stdio — the
# direct counterpart of the Linux syscall path.
#
# Float formatting now goes through the native dtoa in `system` (`addFloat`),
# so it no longer needs libc either.
when defined(windows):
  import std/windows/winlean
  from std/widestrs import newWideCString, toWideCString
  type OsFileHandle = Handle  ## Win32 `HANDLE` (pointer-sized).
  const ClosedHandle = Handle(-1)  ## `INVALID_HANDLE_VALUE`
else:
  type OsFileHandle = cint    ## POSIX file descriptor.
  const ClosedHandle = OsFileHandle(-1)  ## no file (not 0: that is stdin)
type
  FileFlag = enum
    ffReadable, ffWritable, ffEof, ffError
    ffReadError  ## the last read ended in an error; `ffError` stays set, this does not
  FileObj = object
    fd: OsFileHandle = ClosedHandle
      ## `ClosedHandle` after `close`: the OS reuses descriptor numbers, so
      ## closing this one again could close another file
    flags: set[FileFlag]
    bufSize: Natural     ## configured buffer size; 0 for unbuffered
    wbuf: seq[char]      ## write buffer; sized to `bufSize` on write
    wpos: Natural        ## write cursor (pending bytes) in `wbuf`
    rbuf: seq[char]      ## read buffer; sized to `max(1, bufSize)` on refill
    rpos: Natural        ## read cursor (consumed bytes) in `rbuf`
  File* = ref FileObj    ## The type representing a file handle.

const NativeBufSize = 8192   ## default size of read/write buffers

func resolveBufSize(bufSize: int): Natural =
  if bufSize < 0: NativeBufSize else: bufSize

when defined(windows):
  # --- kernel32-backed raw primitives, normalized to the POSIX convention
  #     (bytes transferred; `0` read == EOF; negative == error) so the shared
  #     buffering below is identical on both platforms. ---------------------
  const ERROR_BROKEN_PIPE = 109'i32   ## writer end of a pipe was closed

  proc sysWrite(fd: OsFileHandle; buf: pointer; n: uint): int =
    var written: int32 = 0
    if isSuccess(writeFile(fd, buf, int32(n), addr written, nil)):
      result = int(written)
    else:
      result = -1

  proc sysRead(fd: OsFileHandle; buf: pointer; n: uint): int =
    var got: int32 = 0
    if isSuccess(readFile(fd, buf, int32(n), addr got, nil)):
      result = int(got)               # 0 => end of file
    elif getLastError() == ERROR_BROKEN_PIPE:
      result = 0                       # writer closed the pipe: treat as EOF
    else:
      result = -1

  template interrupted(k: int): bool = false
    ## kernel32 IO has no EINTR.

  proc sysClose(fd: OsFileHandle): cint =
    if isSuccess(closeHandle(fd)): 0'i32 else: -1'i32

  proc sysLseek(fd: OsFileHandle; offset: int64; whence: cint): int64 =
    # `whence` 0/1/2 already lines up with FILE_BEGIN/FILE_CURRENT/FILE_END.
    # SetFilePointer treats the hi:lo pair as one signed 64-bit distance, so
    # splitting the two's-complement bits is correct for negative offsets too.
    var hi = cast[LONG](uint32(uint64(offset) shr 32))
    let lo = setFilePointer(fd, cast[LONG](uint32(uint64(offset) and 0xFFFFFFFF'u64)),
                            addr hi, DWORD(whence))
    if lo == INVALID_SET_FILE_POINTER and getLastError() != NO_ERROR:
      result = -1'i64
    else:
      result = (int64(uint32(hi)) shl 32) or int64(uint32(lo))

  func newFile(fd: OsFileHandle; flags: set[FileFlag]; bufSize: int = -1): File =
    File(fd: fd, flags: flags, bufSize: resolveBufSize(bufSize))

  func getFileHandle*(f: File): Handle {.inline.} =
    ## The underlying Win32 handle (libc-free build). Used e.g. by
    ## `std/terminal`'s `isatty`, which has no `_fileno`/`FILE*` to go through.
    f.fd

  let
    stdin* = newFile(getStdHandle(STD_INPUT_HANDLE), {ffReadable})
      ## Standard input file handle.
    stdout* = newFile(getStdHandle(STD_OUTPUT_HANDLE), {ffWritable})
      ## Standard output file handle. Fully buffered; flushed on exit via the
      ## `system/exits` hook (and on `quit`/`abort`).
    stderr* = newFile(getStdHandle(STD_ERROR_HANDLE), {ffWritable}, bufSize = 0)
      ## Standard error file handle. Unbuffered.
elif defined(embedded):
  # --- bare metal: the console is the debug agent -------------------------
  # Every one of these is the honest answer for a target with no filesystem
  # and no OS, rather than a stub: semihosting has a single console, so `fd` names
  # nothing, and a program that opens a file on a part with no storage should
  # be told so at the call rather than handed a handle that does nothing.
  proc sysWrite(fd: OsFileHandle; buf: pointer; n: uint): int =
    semihostWrite(buf, int(n))
  proc sysRead(fd: OsFileHandle; buf: pointer; n: uint): int = -1
  proc sysOpen(path: cstring; flags: cint; mode: cint): cint = -1
  proc sysClose(fd: OsFileHandle): cint = 0
  proc sysLseek(fd: OsFileHandle; offset: int64; whence: cint): int64 = -1
  template interrupted(k: int): bool = false

  func newFile(fd: OsFileHandle; flags: set[FileFlag]; bufSize: int = -1): File =
    File(fd: fd, flags: flags, bufSize: resolveBufSize(bufSize))

  let
    stdin* = newFile(0, {ffReadable})
      ## Standard input. Nothing ever arrives on it (`sysRead` answers -1).
    stdout* = newFile(1, {ffWritable}, bufSize = 0)
      ## Standard output: the debug console. Unbuffered: the console costs the
      ## same per byte either way, and a bare-metal program's last words before
      ## a fault are the ones a buffer would lose.
    stderr* = newFile(2, {ffWritable}, bufSize = 0)
      ## Standard error: the same console, unbuffered.
else:
  # --- raw syscall wrappers (arkham lowers these to `syscall` instructions) -
  proc sysWrite(fd: OsFileHandle; buf: pointer; n: uint): int {.importc: "write".}
  proc sysRead(fd: OsFileHandle; buf: pointer; n: uint): int {.importc: "read".}
  when defined(linux) and defined(arm64) and defined(nimNoLibc):
    # AArch64's asm-generic syscall table has no `open` — only `openat` (see
    # `linuxA64Raw` in std/posix, whose `nimNoLibc` gate this mirrors). Same
    # shuffle glibc's own `open` does; kept local so syncio stays independent
    # of std/posix.
    proc sysOpenat(dirfd: cint; path: cstring; flags: cint; mode: cint): cint {.
      importc: "openat".}
    proc sysOpen(path: cstring; flags: cint; mode: cint = 0o666'i32): cint {.inline.} =
      const AT_FDCWD = cint(-100)
      sysOpenat(AT_FDCWD, path, flags, mode)
  else:
    proc sysOpen(path: cstring; flags: cint): cint {.varargs, importc: "open".}
  proc sysClose(fd: OsFileHandle): cint {.importc: "close".}
  when defined(linux) and (defined(i386) or defined(arm)):
    # 32-bit Linux: `lseek` takes a 32-bit off_t; the LFS symbol takes int64.
    proc sysLseek(fd: OsFileHandle; offset: int64; whence: cint): int64 {.importc: "lseek64".}
  else:
    proc sysLseek(fd: OsFileHandle; offset: int64; whence: cint): int64 {.importc: "lseek".}

  # `interrupted(k)`: the `read`/`write` that returned `k` was cut short by a
  # signal handler installed without `SA_RESTART` (EINTR). That is no error and
  # no end of file -- the call is simply retried (nim-lang/nimony#2912). A raw
  # syscall reports it as `-EINTR`; with libc linked, `read`/`write` return -1
  # and set libc's errno. Same split as `rawSyscalls` in std/posix.
  const EINTR = 4'i32  ## the same on Linux, Darwin, FreeBSD and illumos
  when defined(nimNoLibc) and (defined(linux) or defined(freebsd)):
    template interrupted(k: int): bool = k == -EINTR
  elif defined(linux) or defined(osx) or defined(freebsd) or defined(illumos):
    when defined(android):
      proc errnoLocation(): ptr cint {.importc: "__errno", sideEffect.}
    elif defined(linux):
      proc errnoLocation(): ptr cint {.importc: "__errno_location", sideEffect.}
    elif defined(illumos):
      proc errnoLocation(): ptr cint {.importc: "___errno", sideEffect.}
    else:
      proc errnoLocation(): ptr cint {.importc: "__error", sideEffect.}
    template interrupted(k: int): bool = k == -1 and errnoLocation()[] == EINTR
  else:
    template interrupted(k: int): bool = false

  func newFile(fd: OsFileHandle; flags: set[FileFlag]; bufSize: int = -1): File =
    File(fd: fd, flags: flags, bufSize: resolveBufSize(bufSize))

  func getFileHandle*(f: File): cint {.inline.} =
    ## The underlying OS file descriptor (libc-free posix build). Used e.g. by
    ## `std/terminal`'s `isatty`, which has no `fileno`/FILE* to go through.
    cint(f.fd)

  let
    stdin* = newFile(0, {ffReadable})
      ## Standard input file handle (fd 0).
    stdout* = newFile(1, {ffWritable})
      ## Standard output file handle (fd 1). Fully buffered; flushed on exit
      ## via the `system/exits` hook (and on `quit`/`abort`).
    stderr* = newFile(2, {ffWritable}, bufSize = 0)
      ## Standard error file handle (fd 2). Unbuffered.

proc rawWriteAll(fd: OsFileHandle; p: pointer; n: int): bool =
  ## Writes exactly `n` bytes, looping over short writes. Returns false on error.
  var off = 0
  while off < n:
    let k = sysWrite(fd, cast[pointer](cast[int](p) + off), uint(n - off))
    if k <= 0:
      if interrupted(k): continue
      return false
    off += k
  result = true

# The buffer work is done on the object behind the `ref`: a field reached
# through a `ref` can be written by any alias, so only a `var FileObj`
# parameter makes `wbuf`/`rbuf` locations whose length a check can bound.

proc flushImpl(fo: var FileObj): bool {.discardable.} =
  result = true
  if fo.wpos > 0:
    # Implied by: wpos > 0
    {.assume: 0 < fo.wbuf.len.}
    if not rawWriteAll(fo.fd, addr fo.wbuf[0], fo.wpos):
      fo.flags.incl ffError
      result = false
    fo.wpos = 0

proc flushImpl(f: File) {.inline.} = discard flushImpl(f[])

# A `File` owns its handle: when the last reference goes, the destructor
# writes out the buffer and closes the handle.

proc `=destroy`(fo: var FileObj) {.sideEffect.} =
  if fo.fd != ClosedHandle:
    flushImpl fo
    discard sysClose(fo.fd)
  `=destroy`(fo.wbuf)
  `=destroy`(fo.rbuf)

func `=wasMoved`(fo: var FileObj) {.nodestroy, inline.} =
  ## The handle went with the destination: this one must not close it.
  fo.fd = ClosedHandle
  fo.wpos = 0
  `=wasMoved`(fo.wbuf)
  `=wasMoved`(fo.rbuf)

proc `=copy`(dest: var FileObj; src: FileObj) {.error.}
  ## Two objects over one handle: whichever died first would close it.

proc `=dup`(src: FileObj): FileObj {.error.}

proc writeBytes(fo: var FileObj; p: pointer; n: int) =
  if n <= 0: return
  if n > MaxContainerLen:
    # no buffer holds that much, and the sum below must not wrap
    fo.flags.incl ffError
    return
  let bufSize = fo.bufSize
  if n >= bufSize:
    # Bypass buffer if `bufSize == 0` or writing at least a full buffer.
    if flushImpl(fo):
      if not rawWriteAll(fo.fd, p, n):
        fo.flags.incl ffError
    return
  if fo.wpos + n > fo.wbuf.len:
    # Flush to make room for n.
    if not flushImpl(fo): return
    if fo.wbuf.len != bufSize:
      # First use, or the buffer size was changed.
      fo.wbuf.setLenUnsafe bufSize
      if fo.wbuf.len < bufSize:
        # Out of memory: nothing is pending after the flush, so write without
        # the buffer. A program that survived a failed allocation must still be
        # able to report it.
        if not rawWriteAll(fo.fd, p, n):
          fo.flags.incl ffError
        return
  let wpos = fo.wpos
  # Implied by: `0 < n` and `wpos + n <= wbuf.len` (no wrap)
  {.assume: wpos < fo.wbuf.len.}
  copyMem(addr fo.wbuf[wpos], p, n)
  let newPos = wpos + n
  fo.wpos = newPos
  if newPos >= bufSize:
    flushImpl fo

proc writeBytes(f: File; p: pointer; n: int) {.inline.} = writeBytes(f[], p, n)

proc readRaw(fo: var FileObj; dest: pointer; size: int): int =
  ## One `read` of the handle. Returns the number of bytes, 0 at the end of the
  ## file or on an error, and records which.
  result = sysRead(fo.fd, dest, uint(size))
  while interrupted(result):
    result = sysRead(fo.fd, dest, uint(size))
  fo.flags.excl ffReadError
  if result == 0:
    fo.flags.incl ffEof
  elif result < 0:
    fo.flags.incl {ffError, ffReadError}
    result = 0

proc fillBuf(fo: var FileObj): bool =
  ## Refills `rbuf` from the fd. Returns false on EOF/error (and records which).
  let bufSize = max(1, fo.bufSize)
  fo.rbuf.setLenUnsafe bufSize
  fo.rpos = 0
  if fo.rbuf.len < bufSize:
    # out of memory: `setLenUnsafe` could not grow the buffer, so it is still short
    fo.flags.incl {ffError, ffReadError}
    return false
  # taken once: the read is a call that may write `fo` under another name
  let buf = addr fo.rbuf[0]
  let k = readRaw(fo, buf, bufSize)
  if k > 0:
    fo.rbuf.setLenUnsafe k
    result = true
  else:
    fo.rbuf.setLen 0
    result = false

proc fillBuf(f: File): bool {.inline.} = fillBuf(f[])

proc readByte(fo: var FileObj): int =
  ## Returns the next byte as 0..255, or -1 at EOF/error.
  result = -1
  while true:
    if fo.rpos < fo.rbuf.len:
      result = int(fo.rbuf[fo.rpos])
      inc fo.rpos
      break
    if not fillBuf(fo): break

proc readByte(f: File): int {.inline.} = readByte(f[])

proc readInto(fo: var FileObj; dest: ptr UncheckedArray[char]; size: int): int =
  var off: Natural = 0
  while off < size:
    if fo.rpos >= fo.rbuf.len:
      let rem = size - off
      if rem >= fo.bufSize:
        # Bypass buffer if `bufSize == 0` or requesting at least a full buffer.
        let k = readRaw(fo, addr dest[off], rem)
        if k > 0:
          let newOff = off + k
          {.assume: 0 <= newOff.}
          off = newOff
          continue
        break
      if not fillBuf(fo): break
      continue
    var take: Natural = fo.rbuf.len - fo.rpos
    if take > size - off: take = size - off
    copyMem(addr dest[off], addr fo.rbuf[fo.rpos], take)
    let newPos = fo.rpos + take
    let newOff = off + take
    # `take` is at most what is left of `rbuf` and of `dest`: neither sum
    # wraps
    {.assume: 0 <= newPos and 0 <= newOff.}
    fo.rpos = newPos
    off = newOff
  result = off

proc flushStdStreams() {.nimcall.} =
  ## Registered with `system/exits` so every process exit flushes the buffered
  ## standard streams (the C `main` epilogue and `quit`/`abort` all run it).
  flushImpl stdout
  flushImpl stderr

setExitFlush flushStdStreams

func open*(f: var File; fd: OsFileHandle; mode: FileMode = fmRead): bool =
  ## Wraps an already-open OS file handle in a buffered `File` — the native
  ## replacement for libc `fdopen`. Used by `osproc` to turn a pipe end into a
  ## stream. Returns false for an invalid handle. Like `fdopen`, the `File`
  ## takes the handle over: closing it, or dropping its last reference,
  ## closes the handle.
  when defined(windows):
    if fd == INVALID_HANDLE_VALUE or fd.isNil: return false
  else:
    if fd < 0'i32: return false
  var fileFlags: set[FileFlag]
  case mode
  of fmRead: fileFlags = {ffReadable}
  of fmWrite, fmAppend: fileFlags = {ffWritable}
  of fmReadWrite, fmReadWriteExisting: fileFlags = {ffReadable, ffWritable}
  f = newFile(fd, fileFlags)
  result = true

proc write*(f: File; s: string) =
  writeBytes(f, readRawData(s), s.len)

proc write*(f: File; b: bool) =
  if b: write f, "true"
  else: write f, "false"

proc write*(f: File; x: int64) =
  write f, $x

proc write*(f: File; x: int32) =
  write f, int64 x

proc write*(f: File; x: uint64) =
  write f, $x

proc write*(f: File; x: uint32) =
  write f, uint64 x

proc write*[T: enum](f: File; x: T) =
  write f, $x

proc write*(f: File; c: char) =
  var ch = c
  writeBytes(f, addr ch, 1)

proc write*(f: File; x: float) =
  ## Writes data to a file (overloaded for different types).
  # `addFloat` (the bundled Schubfach/Dragonbox dtoa in `system`) renders the
  # shortest round-tripping decimal, so float output no longer touches libc
  # `snprintf` and matches `$x`.
  var s = ""
  s.addFloat x
  write f, s

proc write*(f: File; x: float32) =
  ## Writes the shortest decimal that round-trips as a `float32`, like `$x`.
  var s = ""
  s.addFloat x
  write f, s

proc write*(f: File; s: cstring) =
  ## Writes nothing for `nil`.
  writeBytes(f, cast[pointer](s), s.len)

proc fclose(f: File): int32 =
  ## `close`, returning what the OS said.
  result = 0'i32
  if f != nil and f.fd != ClosedHandle:
    flushImpl f
    result = sysClose(f.fd)
    f.fd = ClosedHandle

proc close*(f: File) =
  ## Closes a file handle, writing out what is buffered first. A `File` also
  ## closes when the last reference to it goes; `close` can be used to close
  ## it explicitly. Calling it again does nothing.
  discard fclose(f)

proc writeBuffer*(f: File; buffer: pointer; size: int): int =
  ## Writes raw bytes to a file.
  writeBytes(f, buffer, size)
  result = size

proc readBuffer*(f: File; buffer: pointer; size: int): int =
  ## Reads raw bytes from a file.
  result = readInto(f[], cast[ptr UncheckedArray[char]](buffer), size)

func failed*(f: File): bool {.inline.} =
  ## Checks if a file operation has failed.
  ffError in f.flags

func readFailed*(f: File): bool {.inline.} =
  ## Returns true if the last read from `f` ended in an error. Use it after a
  ## read that returned less than asked for, to tell an error from the end of
  ## the file.
  ##
  ## Returns false after a read that succeeded, after one that reached the end of
  ## the file, and before the first read. Each read that asks for data sets the
  ## answer anew; writing and `setFilePos` do not change it. `failed`, in
  ## contrast, stays true after any earlier error, also one of a write.
  ffReadError in f.flags

func nativeFileFlags(mode: FileMode): set[FileFlag] =
  case mode
  of fmRead: {ffReadable}
  of fmWrite, fmAppend: {ffWritable}
  of fmReadWrite, fmReadWriteExisting: {ffReadable, ffWritable}

proc open*(f: out File; filename: string;
           mode: FileMode = fmRead;
           bufSize: int = -1): bool =
  ## Opens a file with specified mode and buffer size (`bufSize`; use `-1` for
  ## default buffering or 0 for unbuffered).
  ## Returns whether the open succeeded.
  when defined(windows):
    let (access, disposition) = win32OpenArgs(mode)
    let fileFlags = nativeFileFlags(mode)
    var tmpFilename = filename
    let h = createFileW(newWideCString(tmpFilename).toWideCString,
                        DWORD(access), FILE_SHARE_READ or FILE_SHARE_WRITE,
                        nil, DWORD(disposition),
                        FILE_ATTRIBUTE_NORMAL, Handle 0)
    if h == INVALID_HANDLE_VALUE:
      f = nil
      result = false
    else:
      f = newFile(h, fileFlags, bufSize)
      result = f != nil # nil: out of memory
      if not result: discard sysClose(h)
  else:
    let flags = cint(posixOpenFlags(mode))
    let fileFlags = nativeFileFlags(mode)
    var tmpFilename = filename.terminatingZero()
    let rawFilename = cast[cstring](readRawData(tmpFilename))
    let fd = sysOpen(rawFilename, flags, 0o666'i32)
    if fd >= 0'i32:
      f = newFile(fd, fileFlags, bufSize)
      result = f != nil # nil: out of memory
      if not result: discard sysClose(fd)
    else:
      f = nil
      result = false

proc open*(filename: string,
            mode: FileMode = fmRead, bufSize: int = -1): File =
  ## Opens a file named `filename` with given `mode`.
  ##
  ## Default mode is readonly. Raises an `IOError` if the file
  ## could not be opened.
  result = default(File)
  if not open(result, filename, mode, bufSize):
    # TODO: raise exception when it is supported.
    #raise newException(IOError, "cannot open: " & filename)
    quit "cannot open: " & filename

proc setBufSize*(f: File; bufSize: int) =
  ## Sets the buffer size for `f` to `bufSize`, flushing pending output first.
  ## Use `-1` for default buffering or 0 for unbuffered.
  flushImpl(f[])
  f.bufSize = resolveBufSize(bufSize)
  f.wbuf.setLen 0 # (re)sized on the next buffered write
  # Keep any unread bytes in `rbuf` until drained; only drop the buffer now
  # if it is already empty.
  if f.bufSize == 0 and f.rpos >= f.rbuf.len:
    f.rbuf.setLen 0
    f.rpos = 0

template echo*() {.varargs.} =
  ## Prints arguments to stdout followed by a newline.
  for x in unpack():
    write stdout, x
  write stdout, '\n'

template debugEcho*() {.varargs.} =
  ## Same as `echo`, but usable in a `func`: it pretends to be free of side
  ## effects, so that it can be used to debug routines marked `.noSideEffect`.
  ## Only the printing is exempt: each argument is evaluated outside the cast.
  for x in unpack():
    let arg = x
    {.cast(noSideEffect).}:
      write stdout, arg
  {.cast(noSideEffect).}:
    write stdout, '\n'

proc writeLine*(f: File; s: string) =
  ## Writes a string followed by `'\n'` to a file, on every platform:
  ## Windows gets no `\r\n` translation either.
  write f, s
  write f, '\n'

proc addReadLine*(f: File; s: var string): bool =
  ## Appends a line from a file to a string.
  result = false
  while true:
    let c = readByte(f)
    if c < 0: break
    result = true
    if char(c) == '\n': break
    s.add char(c)

proc readLine*(f: File; s: var string): bool =
  ## Reads a line from a file into a string.
  s.shrink 0
  addReadLine f, s

proc readLine*(f: File): string {.raises.} =
  ## Reads a line from a file, without the line ending (`\n` or `\r\n`).
  ## Raises `EndOfStreamError` at the end of the file and `IOError` if the
  ## read fails.
  result = ""
  if not addReadLine(f, result):
    if failed(f): raise IOError
    raise EndOfStreamError
  if result.len > 0 and result[result.len - 1] == '\r':
    result.shrink result.len - 1

iterator lines*(filename: string): string {.sideEffect.} =
  ## Iterates over every line in `filename`. Silently returns no lines if the
  ## file cannot be opened.
  var f: File
  if open(f, filename, fmRead):
    var line = ""
    while readLine(f, line):
      yield line

iterator lines*(f: File): string {.sideEffect.} =
  ## Iterates over every remaining line of an already opened file.
  var line = ""
  while readLine(f, line):
    yield line

proc quit*(value: int) {.noreturn.} =
  ## Terminates the program with the given exit code, running registered exit
  ## handlers and flushing the standard streams first (via `system/exits`).
  cExit(value)

const
  QuitSuccess* = 0
  QuitFailure* = 1

proc quit*(msg: string; errorcode: int) {.noreturn.} =
  ## Exits the program with a status code or message.
  ##
  ## Use `quit(int)` to exit with a code only, `quit(string)` to write a message to
  ## stderr and exit with failure, or this overload to write it and use a specific code.
  flushImpl stdout # the message comes after what the program already printed
  writeLine stderr, msg
  quit errorcode

proc quit*(msg: string) {.noreturn.} =
  quit msg, QuitFailure

const ReadBufSize = 4000

proc readAll*(f: File): string {.raises.} =
  result = ""
  var buffer = newString(ReadBufSize)
  while true:
    let p = beginStore(buffer, ReadBufSize)
    if p == nil: raise OutOfMemError
    let bytesRead = readBuffer(f, p, ReadBufSize)
    endStore(buffer)
    if bytesRead == ReadBufSize:
      result.add buffer
    else:
      buffer.setLen bytesRead
      result.add buffer
      break
  if readFailed(f): raise IOError

proc readFile*(filename: string): string {.raises.} =
  ## Opens a file named `filename`, reads its entire contents and closes the file.
  ## Raises `IOError` if the file cannot be opened.
  result = ""
  var f: File
  if open(f, filename):
    try:
      result = readAll(f)
    finally:
      close(f)
  else:
    raise IOError

proc writeFile*(filename, content: string) {.raises.} =
  ## Opens `filename` for writing, writes `content`, and closes the file.
  ## Raises `IOError` if the file cannot be opened.
  var f: File
  if open(f, filename, fmWrite):
    try:
      f.write content
    finally:
      close(f)
  else:
    raise IOError

proc writeFile*(filename: string; content: openArray[byte]) {.raises.} =
  ## Opens `filename` for writing, writes the bytes of `content`, and closes
  ## the file. Raises `IOError` if the file cannot be opened or fully written.
  var f: File
  if open(f, filename, fmWrite):
    var written = content.len
    if content.len > 0:
      written = writeBuffer(f, addr content[0], content.len)
    close(f)
    if written != content.len:
      raise IOError
  else:
    raise IOError

proc tryWriteFile*(file, content: string): bool =
  ## Attempts to write content to a file, returns whether the operation succeeded.
  var f: File
  if open(f, file, fmWrite):
    f.write content
    result = not failed(f)
    if fclose(f) != 0'i32:
      result = false
  else:
    result = false

proc flushFile*(f: File) =
  ## Flushes file buffers to the underlying device.
  flushImpl f

proc endOfFile*(f: File): bool =
  ## Returns true if `f` is at the end.
  if f.rpos < f.rbuf.len: return false
  result = not fillBuf(f)

proc getFilePos*(f: File): int64 {.raises.} =
  ## Retrieves the current position of the file pointer that is used to
  ## read from the file `f`. The file's first byte has the index zero.
  flushImpl f
  result = sysLseek(f.fd, 0'i64, 1'i32) - int64(f.rbuf.len - f.rpos)
  if result < 0: raise IOError

proc setFilePos*(f: File; pos: int64; relativeTo: FileSeekPos = fspSet) {.raises.} =
  ## Sets the position of the file pointer that is used for read/write
  ## operations. The file's first byte has the index zero.
  flushImpl f
  var p = pos
  if relativeTo == fspCur:
    # `lseek` sits at the post-read position; account for still-buffered bytes.
    p -= int64(f.rbuf.len - f.rpos)
  f.rbuf.setLen 0
  f.rpos = 0
  if sysLseek(f.fd, p, int32(relativeTo)) < 0'i64:
    raise IOError

proc slurp*(path: string): string {.semantics: "slurp".} =
  ## Reads a file into a string. For compatibility with Nim 2.
  try:
    result = readFile(path)
  except:
    result = ""
