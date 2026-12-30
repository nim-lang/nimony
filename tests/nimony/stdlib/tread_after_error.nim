# An error of an earlier operation on a `File` is not an error of a later read:
# `readAll` and the `FileStream` routines return what a read that worked
# delivered. `readFailed` is about the last read, `failed` about all operations.

when defined(posix):
  import std/[assertions, streams, syncio]
  import std/posix/posix

  proc emptyPipe(f: var File): cint =
    ## `f` reads from an empty non-blocking pipe, so a read of it fails.
    ## Returns the end to write to.
    var fds = [cint(-1), cint(-1)]
    assert pipe(addr fds[0]) == 0'i32
    assert fcntl(fds[0], F_SETFL, O_NONBLOCK) == 0'i32
    assert open(f, fds[0], fmRead)
    result = fds[1]

  proc send(fd: cint; s: string) =
    var s = s
    assert write(fd, readRawData(s), s.len) == s.len

  type Reader = proc (f: File): int {.nimcall, raises.}

  proc viaReadAll(f: File): int {.nimcall, raises.} = f.readAll().len

  proc viaReadData(f: File): int {.nimcall, raises.} =
    var buf {.noinit.}: array[20, char]
    result = newFileStream(f).readData(addr buf[0], buf.len)

  proc viaReadDataStr(f: File): int {.nimcall, raises.} =
    var s = newString(20)
    result = newFileStream(f).readDataStr(s, 0 .. 19)

  proc tryRead(read: Reader; f: File): int =
    ## The number of bytes, -1 if `read` raises.
    try:
      result = read(f)
    except:
      result = -1

  proc check(read: Reader) =
    var f: File = nil
    let fd = emptyPipe(f)
    assert tryRead(read, f) == -1   # this read fails, so it raises
    send fd, "payload"
    discard close(fd)
    assert tryRead(read, f) == 7    # this one works
    assert tryRead(read, f) == 0    # the end of the file is no error either
    assert failed(f)
    close f

  proc peekAfterFailedWrite() {.raises.} =
    const Path = "tread_after_error.tmp"
    writeFile(Path, "payload")
    var f: File = nil
    assert open(f, Path, fmRead)
    f.write "x"                     # not open for writing
    f.flushFile
    assert failed(f)
    var buf {.noinit.}: array[20, char]
    assert newFileStream(f).peekData(addr buf[0], buf.len) == 7
    assert f.readAll() == "payload"
    close f
    discard unlink(Path)

  proc answers() =
    var buf {.noinit.}: array[20, char]
    var f: File = nil
    let fd = emptyPipe(f)
    assert not readFailed(f)                          # nothing read yet
    assert f.readBuffer(addr buf[0], 20) == 0
    assert readFailed(f)
    send fd, "payload"
    assert f.readBuffer(addr buf[0], 3) == 3
    assert not readFailed(f)
    assert f.readBuffer(addr buf[0], 20) == 4         # then the pipe is empty
    assert readFailed(f)
    send fd, "ab"
    discard close(fd)
    assert f.readBuffer(addr buf[0], 20) == 2         # then the file ends
    assert not readFailed(f)
    assert f.readBuffer(addr buf[0], 20) == 0
    assert not readFailed(f)
    assert failed(f)
    close f

  proc main() {.raises.} =
    check viaReadAll
    check viaReadData
    check viaReadDataStr
    peekAfterFailedWrite()
    answers()

  try:
    main()
  except:
    assert false, "unexpected error"
