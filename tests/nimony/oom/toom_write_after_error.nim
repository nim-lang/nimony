# After a failed write, a program that has no memory left for the write buffer
# must still be able to report that: the write goes out without the buffer.
# The heap is filled up, hence the `.nojoin` sidecar.
{.feature: "lenientnils".}

when defined(posix):
  import std/[assertions, syncio]
  import std/posix/posix

  type Node = ref object
    data: array[64, int]

  proc arrived(fd: cint): int =
    ## Empties the pipe and returns how many bytes were in it.
    result = 0
    var buf {.noinit.}: array[4096, char]
    while true:
      let k = read(fd, addr buf[0], buf.len)
      if k <= 0: break
      result += k

  proc main() =
    var fds = [cint(-1), cint(-1)]
    assert pipe(addr fds[0]) == 0'i32
    assert fcntl(fds[0], F_SETFL, O_NONBLOCK) == 0'i32
    assert fcntl(fds[1], F_SETFL, O_NONBLOCK) == 0'i32
    var f: File = nil
    assert open(f, fds[1], fmWrite)
    let big = newString(8192)   # as large as the buffer, so it is not allocated
    while not failed(f):
      f.write big
    assert arrived(fds[0]) > 0

    var keep: seq[Node] = @[]
    while true:
      let n = Node()
      if n == nil: break
      keep.add n
    f.write "out of memory"
    f.flushFile
    assert arrived(fds[0]) == 13
    assert keep.len > 0

  main()
