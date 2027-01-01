# A read that fails raises `IOError`. A read that works does not, also when an
# earlier operation on the same `File` failed.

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

  proc viaReadBuffer(f: File): int {.nimcall, raises.} =
    var buf {.noinit.}: array[20, char]
    result = f.readBuffer(addr buf[0], buf.len)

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
    assert tryRead(read, f) == -1   # nothing there yet
    send fd, "pay"
    assert tryRead(read, f) == -1   # some bytes, then nothing there yet
    send fd, "payload"
    discard close(fd)
    assert tryRead(read, f) == 7
    assert tryRead(read, f) == 0    # the end of the file is no error
    assert failed(f)                # the old errors are still known
    close f

  const Path = "tread_after_error.tmp"

  proc errorAfterEnd() {.raises.} =
    writeFile(Path, "payload")
    var f, pipeEnd: File = nil
    assert open(f, Path, fmRead)
    assert tryRead(viaReadBuffer, f) == 7
    assert tryRead(viaReadBuffer, f) == 0
    let fd = emptyPipe(pipeEnd)
    discard dup2(pipeEnd.getFileHandle, f.getFileHandle)
    assert tryRead(viaReadBuffer, f) == -1
    discard close(fd)
    close f

  proc peek() {.raises.} =
    writeFile(Path, "0123456789")
    var f, unreadable: File = nil
    assert open(f, Path, fmRead, 4)
    let s = newFileStream(f)
    f.write "x"                     # not open for writing
    f.flushFile
    assert failed(f)
    var buf {.noinit.}: array[20, char]
    assert s.peekData(addr buf[0], buf.len) == 10
    assert s.readData(addr buf[0], 1) == 1
    # From now on the handle can seek, but not read. Three bytes are buffered.
    assert open(unreadable, Path, fmAppend)
    unreadable.setFilePos 4
    discard dup2(unreadable.getFileHandle, f.getFileHandle)
    var raised = false
    try:
      discard s.peekData(addr buf[0], buf.len)
    except:
      raised = true
    assert raised
    assert s.getPosition == 1
    close f

  proc cutString() =
    # The part that was read is in the string, which must stay consistent.
    var f: File = nil
    let fd = emptyPipe(f)
    send fd, "payload"
    var s = "...................."
    var raised = false
    try:
      discard newFileStream(f).readDataStr(s, 0 .. 19)
    except:
      raised = true
    assert raised
    assert s == "payload............."
    discard close(fd)
    close f

  proc main() {.raises.} =
    check viaReadBuffer
    check viaReadAll
    check viaReadData
    check viaReadDataStr
    errorAfterEnd()
    peek()
    cutString()
    discard unlink(Path)

  try:
    main()
  except:
    assert false, "unexpected error"
