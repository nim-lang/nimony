# The readiness backend (epoll here, forced with -d:nimIoringNoUring by this
# directory's nimony.args) wakes a reader when the last writer of a pipe
# closes. epoll reports that as EPOLLHUP alone, with no EPOLLIN: a poll for
# readability completes, and a read completes with 0.
#
# Linux only; elsewhere the expected output is printed.

when not defined(linux):
  import std/syncio
  echo "poll, writer closes: completions=1 readable=true"
  echo "read, writer closes: completions=1 res=0"
  echo "poll, data then close: completions=1 readable=true"
  echo "poll, deadline passes: completions=1 events=0"
else:
  import std / [ioring, syncio, assertions]
  import std/ioring/platform
  import std/posix/posix

  var comps = default(array[16, IoCompletion])

  proc settle(ms: int): seq[IoCompletion] =
    ## Everything that completes in the next `ms` milliseconds.
    result = @[]
    discard submitTimeout(afterMs(ms))
    var done = false
    while not done:
      let n = waitCompletions(comps)
      for i in 0 ..< n:
        if comps[i].op == opTimeout: done = true
        else: result.add comps[i]

  proc mkPipe(): (cint, cint) =
    var fds = default(array[2, cint])
    assert pipe(addr fds[0]) == 0
    setNonBlocking(fds[0])
    setNonBlocking(fds[1])
    result = (fds[0], fds[1])

  block pollHangup:
    let (r, w) = mkPipe()
    discard submitPollAdd(r, never, {evRead})
    discard settle(50)
    discard close(w)
    let got = settle(150)
    echo "poll, writer closes: completions=", got.len,
         " readable=", (got.len > 0 and got[0].result >= 0 and evRead in toIoEvents(got[0].result))
    closeFd(r)
    while pollCompletions(comps) > 0: discard

  block readHangup:
    let (r, w) = mkPipe()
    var inb = default(array[8, char])
    discard submitRead(r, addr inb[0], 8, never)
    discard settle(50)
    discard close(w)
    let got = settle(150)
    echo "read, writer closes: completions=", got.len,
         " res=", (if got.len > 0: got[0].result else: -99)
    closeFd(r)
    while pollCompletions(comps) > 0: discard

  block dataThenClose:
    let (r, w) = mkPipe()
    discard submitPollAdd(r, never, {evRead})
    discard settle(50)
    var hi = "hi"
    assert write(w, hi.toCString, 2) == 2
    discard close(w)
    let got = settle(150)
    echo "poll, data then close: completions=", got.len,
         " readable=", (got.len > 0 and got[0].result >= 0 and evRead in toIoEvents(got[0].result))
    closeFd(r)
    while pollCompletions(comps) > 0: discard

  block pollTimeout:
    # A poll whose deadline passes fires no direction (`result` is -ETIMEDOUT).
    let (r, w) = mkPipe()
    discard submitPollAdd(r, afterMs(50), {evRead})
    let got = settle(150)
    echo "poll, deadline passes: completions=", got.len,
         " events=", (if got.len > 0: card(got[0].readyEvents) else: -1)
    closeFd(r)
    discard close(w)

{.feature: "assumeSync".}  # test program: globals shared freely
