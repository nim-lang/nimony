# `submitSend`: a socket send that waits for writability on every backend.
#
# The second block is the reason the op exists. A TCP socket accepts bytes
# whenever its send buffer has room, but reports writable only once a third of
# the buffer is free. `submitWrite` on io_uring is issued at once and so takes
# the room; `submitSend` must wait for writability, as the readiness backends
# always do. The state in between is set up exactly and nothing drains it until
# the test reads from the peer, so no assertion depends on timing.
#
# Runs on the default backend here and on epoll in ioringepoll/tioringsendepoll.
# Linux only (raw socket constants and SO_MEMINFO); elsewhere the expected
# output is printed.

when not defined(linux):
  import std/syncio
  echo "send: res=5 peer got=hello"
  echo "send to a gone peer: res=-32"
  echo "queue above the writability threshold: writable=false room=true"
  echo "send while not writable: completed=false"
  echo "write while not writable: issued at once only on io_uring=true"
  echo "after the peer drains: send=true write=true"
else:
  import std / [ioring, syncio, assertions]
  import std/ioring/platform
  import std/posix/posix

  const
    AfInet = 2.cint
    AfUnix = 1.cint
    SockStream = 1.cint
    SolSocket = 1.cint
    SoSndbuf = 7.cint
    SoRcvbuf = 8.cint
    SoMeminfo = 55.cint
    MemSndbuf = 3       ## SK_MEMINFO_SNDBUF
    MemWmemQueued = 5   ## SK_MEMINFO_WMEM_QUEUED
    MsgDontWait = 0x40.cint
    MsgNoSignal = 0x4000.cint
    PollOut = 4.cshort

  type PollFd = object
    fd: cint
    events, revents: cshort

  proc socketpair(domain, typ, protocol: cint;
                  sv: ptr UncheckedArray[cint]): cint {.importc: "socketpair".}
  proc rawSocket(domain, typ, protocol: cint): cint {.importc: "socket".}
  proc rawConnect(s: cint; name: pointer; namelen: cint): cint {.importc: "connect".}
  proc rawSetsockopt(s, level, name: cint; val: pointer; len: cint): cint {.
    importc: "setsockopt".}
  proc rawGetsockopt(s, level, name: cint; val: pointer; len: ptr cint): cint {.
    importc: "getsockopt".}
  proc rawPoll(fds: ptr PollFd; n: culong; timeout: cint): cint {.importc: "poll".}
  # `sendto`/`recvfrom`, not `send`/`recv`: see tioringrw.nim.
  proc sendto(s: cint; buf: pointer; len: int; flags: cint;
              dest: nil pointer; destLen: cint): int {.importc: "sendto".}
  proc recvfrom(s: cint; buf: pointer; len: int; flags: cint;
                src: nil pointer; srcLen: nil pointer): int {.importc: "recvfrom".}

  proc c_signal(sig: cint; handler: nil pointer): nil pointer {.
    importc: "signal", header: "<signal.h>".}
  discard c_signal(13, nil)   # SIGPIPE, SIG_DFL: a send to a gone peer must not raise it

  {.feature: "assumeSync".}  # test program: globals shared freely

  var comps = default(array[16, IoCompletion])
  var early: seq[IoCompletion] = @[]
    ## Completions that arrived while waiting for another op.
  var chunk = default(array[65536, char])

  proc waitFor(id: SeqNum): int =
    ## The result of op `id`, keeping whatever else completes meanwhile.
    for i in 0 ..< early.len:
      if early[i].id == id:
        result = early[i].result
        early.del i
        return
    while true:
      let n = waitCompletions(comps)
      var found = false
      result = 0
      for i in 0 ..< n:
        if comps[i].id == id:
          found = true
          result = comps[i].result
        else:
          early.add comps[i]
      if found: return

  proc roundTrip() =
    ## Two nops through the ring. Everything submitted before them has been
    ## issued, and whatever completed at issue is in `early`.
    for k in 0 ..< 2:
      discard waitFor(submitNop(never))

  proc completedEarly(id: SeqNum): bool =
    result = false
    for c in early:
      if c.id == id: result = true

  proc setInt(fd, level, name: cint; v: int) =
    var x = cint(v)
    assert rawSetsockopt(fd, level, name, addr x, cint(sizeof(x))) == 0

  proc meminfo(fd: cint; field: int): int =
    var m = default(array[16, uint32])
    var len = cint(sizeof(m))
    assert rawGetsockopt(fd, SolSocket, SoMeminfo, addr m, addr len) == 0
    result = int(m[field])

  proc writable(fd: cint): bool =
    var p = PollFd(fd: fd, events: PollOut, revents: 0)
    assert rawPoll(addr p, 1, 0) >= 0
    result = (p.revents and PollOut) != 0

  proc tcpPair(rcvbuf: int): (cint, cint) =
    ## A loopback connection: the accepted end, non-blocking, and a client.
    ## `rcvbuf > 0` sets the client's receive buffer before it connects.
    let lfd = try: listenTcp(0) except ErrorCode: quit "listen failed"
    let accepted = submitAccept(lfd, never)
    let client = rawSocket(AfInet, SockStream, 0)
    if rcvbuf > 0: setInt(client, SolSocket, SoRcvbuf, rcvbuf)
    var sa = default(Sockaddr_storage)
    var saLen = SockLen(0)
    loopbackAddr(sa, saLen, boundPort(lfd))
    if rawConnect(client, addr sa, cint(saLen)) != 0: quit "connect failed"
    let server = waitFor(accepted)
    if server < 0: quit "accept failed"
    closeFd(lfd)
    setNonBlocking(cint(server))
    result = (cint(server), client)

  block basic:
    let (s, c) = tcpPair(0)
    var msg = "hello"
    let res = waitFor(submitSend(s, msg.toCString, msg.len, never))
    var got = default(array[8, char])
    let n = recvfrom(c, addr got[0], got.len, 0, nil, nil)
    var text = ""
    for i in 0 ..< max(n, 0): text.add got[i]
    echo "send: res=", res, " peer got=", text
    closeFd(s); closeFd(c)

  block gonePeer:
    var fds = default(array[2, cint])
    assert socketpair(AfUnix, SockStream, 0, cast[ptr UncheckedArray[cint]](addr fds)) == 0
    setNonBlocking(fds[0])
    closeFd(fds[1])
    var x = "x"
    echo "send to a gone peer: res=", waitFor(submitSend(fds[0], x.toCString, 1, never))
    closeFd(fds[0])

  block aboveThreshold:
    # The client never reads until the end, and its small receive buffer
    # closes the window after a few KB; from then on the server's queue stays
    # exactly where it is until the client reads.
    let (s, c) = tcpPair(4096)
    setInt(s, SolSocket, SoSndbuf, 16384)
    var rounds = 0
    while rounds < 100:
      inc rounds
      var sent = 0
      while true:
        let n = sendto(s, addr chunk[0], chunk.len, MsgDontWait or MsgNoSignal, nil, 0)
        if n <= 0: break
        sent += n
      if sent == 0: break
      roundTrip()
    # The queue is now at the send buffer's size. Raise the buffer so the queue
    # fills 4/5 of it: room left for more bytes, yet above the 2/3 past which
    # TCP does not report writable. (The kernel doubles the value given.)
    let queued = meminfo(s, MemWmemQueued)
    setInt(s, SolSocket, SoSndbuf, queued * 5 div 8)
    let sndbuf = meminfo(s, MemSndbuf)
    assert 3 * queued > 2 * sndbuf, "queue below the writability threshold"
    echo "queue above the writability threshold: writable=", writable(s),
         " room=", queued < sndbuf

    var a = default(array[4096, char])
    var b = default(array[4096, char])
    let sendId = submitSend(s, addr a[0], a.len, afterMs(10_000))
    roundTrip()
    echo "send while not writable: completed=", completedEarly(sendId)
    # io_uring issues the write at once and it takes the room that is left;
    # a readiness backend waits for writability for a write as for a send.
    let writeId = submitWrite(s, addr b[0], b.len, afterMs(10_000))
    roundTrip()
    echo "write while not writable: issued at once only on io_uring=",
         completedEarly(writeId) == hasIouring

    # Drain the peer until both complete. Each read opens the window, the
    # queue moves, and once it falls to 2/3 of the buffer the socket is
    # writable. The timer only paces the reads.
    var sendRes = 0
    var writeRes = 0
    var sendDone = false
    var writeDone = false
    var reads = 0
    while not (sendDone and writeDone) and reads < 1000:
      inc reads
      while recvfrom(c, addr chunk[0], chunk.len, MsgDontWait, nil, nil) > 0: discard
      discard waitFor(submitTimeout(afterMs(5)))
      var i = 0
      while i < early.len:
        if early[i].id == sendId:
          sendRes = early[i].result; sendDone = true; early.del i
        elif early[i].id == writeId:
          writeRes = early[i].result; writeDone = true; early.del i
        else:
          inc i
    echo "after the peer drains: send=", sendRes > 0, " write=", writeRes > 0
    closeFd(s); closeFd(c)
