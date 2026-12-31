# A failed write loses its own data and makes `failed` true. It must not stop
# later writes: once the cause is gone, they arrive again.

when defined(posix):
  import std/[assertions, syncio]
  import std/posix/posix

  proc arrived(fd: cint): int =
    ## Empties the pipe and returns how many bytes were in it.
    result = 0
    var buf {.noinit.}: array[4096, char]
    while true:
      let k = read(fd, addr buf[0], buf.len)
      if k <= 0: break
      result += k

  proc afterError(bufSize, recordSize: int): int =
    ## The bytes that arrive from 10 records written after an error. The error
    ## is a full non-blocking pipe, which is emptied before the 10 records.
    result = 0
    var fds = [cint(-1), cint(-1)]
    assert pipe(addr fds[0]) == 0'i32
    assert fcntl(fds[0], F_SETFL, O_NONBLOCK) == 0'i32
    assert fcntl(fds[1], F_SETFL, O_NONBLOCK) == 0'i32
    var f: File = nil
    assert open(f, fds[1], fmWrite)
    f.setBufSize bufSize
    let record = newString(recordSize)
    while not failed(f):
      f.write record
    f.flushFile
    assert arrived(fds[0]) > 0
    for i in 1 .. 10:
      f.write record
    f.flushFile
    result = arrived(fds[0])
    assert failed(f)   # the error is still reported
    close f
    discard close(fds[0])

  proc main() =
    assert afterError(0, 21) == 210       # unbuffered, like `stderr`
    assert afterError(100, 150) == 1500   # records that bypass the buffer
    assert afterError(100, 21) == 210     # records that find the buffer full

  main()
