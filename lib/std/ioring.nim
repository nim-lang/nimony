# (c) 2025 Andreas Rumpf
# Shared completion-based I/O ring on top of threadpool.
#
# Any thread can submit I/O requests; completions are delivered either
# by resuming a suspended `.passive` proc (via continuation) or by
# pushing to a shared completion queue for polling.
#
# Usage:
#   initIoRing()
#   let listenFd = listenTcp(8080)   # raises the OS error, e.g. port in use
#   discard submitAccept(listenFd)
#   var comps: array[16, IoCompletion]
#   let n = waitCompletions(comps)
#   echo "client fd=", comps[0].result
#   shutdown()

## ## Descriptors and `-EAGAIN`
##
## - **Readiness backends (epoll, kqueue):** the descriptors of reads, writes,
##   sends, accepts, `recvfrom` and `sendto` must be `O_NONBLOCK` (see
##   `submitSetNonBlocking`; accepted sockets do not inherit it everywhere).
##   The transfer is a plain `read`/`write`/`accept`/`recvfrom`/`sendto`, and a
##   blocking descriptor would block the polling thread. A wake that finds
##   nothing to transfer (`EAGAIN`, or `EINTR`) leaves the operation pending
##   and re-armed, so these operations never complete with `-EAGAIN`.
## - **io_uring:** the kernel honours the descriptor's own mode.
##   - On an `O_NONBLOCK` descriptor a read or write can complete with
##     `-EAGAIN` after a wake that carries no readiness, such as the peer's
##     half-close (`POLLRDHUP`); callers must handle it. A `submitPollAdd` for
##     `POLLOUT` also completes at once with only `POLLRDHUP` after a
##     half-close, so a poll-then-retry needs a back-off.
##   - On a blocking descriptor the operation parks until it can progress, but
##     it may occupy an io-wq kernel worker while it does, so a peer that never
##     reads can pin one worker per connection.
## - IOCP and WSAPoll sockets are unaffected: Winsock completes asynchronously
##   or reports `WSAEWOULDBLOCK`, which the WSAPoll backend already treats as
##   "still pending".

when defined(gcArc) or defined(gcOrc):
  # Pool threads share refs here: a parked `.passive` proc resumes on whichever
  # worker gets its completion, with its frame's refs, and channels, pipes and
  # the dns resolver are used by several pool tasks. `arc`/`orc` counts are not
  # atomic and `orc`'s cycle roots are per thread, so both corrupt memory
  # (nimony-bugs-llms#344).
  {.error: "std/ioring shares refs between pool threads, which --mm:arc and --mm:orc do not support; use --mm:atomicArc (the default) or --mm:yrc".}

import std / [atomics, threadpool, assertions, ticketlocks]
import ./ioring/core/[types, slots, backend]
import ./commonio   # FileMode, FilePermission — `submitOpen`'s arguments
import ./nativesocket
export nativesocket   # `submitSocket`'s argument types and their values
export types.IoCompletion, types.IoOp, types.SeqNum, types.OpContext
export types.IoEvent, types.IoEvents, types.evRead, types.evWrite
export types.readyEvents, types.toIoEvents, types.toEventMask, types.ECancelled
export types.Deadline, types.never, types.earlier, types.monoNow
export types.after, types.afterMs, types.millisUntil, types.expired, types.`<`, types.`<=`
export types.`==`
export backend.IoTimedOut
export backend.BackendRelays, backend.CqSize
import ./ioring/platform
import std/oserrors   # raiseOSError — `listenTcp`'s failures
when defined(windows):
  when not defined(nimIoringWsaPoll):
    import ./ioring/backends/iocp   # iocpOwnerLane / iocpWake — lane routing
  import ./ioring/backends/files    # isFileHandle — `closeFd` on a file
  from std/windows/winlean import Handle, closeHandle
when defined(posix):
  from std/posix/posix import F_GETFL, F_SETFL, O_NONBLOCK,
                              SOL_SOCKET, SO_REUSEADDR, INADDR_ANY
  export F_GETFL, F_SETFL, O_NONBLOCK, SOL_SOCKET, SO_REUSEADDR, INADDR_ANY
  from std/posix/posix import Sockaddr_storage, Sockaddr_in, SockLen, FileHandle,
                              SockAddr, InAddr, TSa_Family, pcall
  when defined(osx):
    from ./ioring/backends/poll import noSigPipe
  # `submitAccept`'s `peer` names these, so a caller has to be able to name
  # them too. The Windows arm exports the same three from its own declarations
  # further down; this keeps the ring's public surface identical on both.
  export Sockaddr_storage, SockLen, FileHandle, SockAddr

var ringState: int = 0

when defined(windows):
  proc wsaStartup(wVersionRequested: uint16; lpWSAData: pointer): cint {.
    stdcall, importc: "WSAStartup", dynlib: "ws2_32.dll".}

  proc initWinsock() =
    ## Winsock 2.2, once per process. WSADATA is 408 bytes on x64; the buffer
    ## is oversized so a header revision cannot overrun it.
    var data = default(array[512, byte])
    discard wsaStartup(0x0202'u16, addr data[0])

proc setupRing() =
  initPool()
  when defined(windows):
    initWinsock()
  initOpQueues()
  initSlots()
  initTimers()
  gCq = newSeq[IoCompletion](CqSize)
  initPlatformBackend()
  gReactor = backendRelays.poll
  gReactorWaits = backendRelays.waits
  # The release half of `threadpool.reactorReady`: the workers have been running
  # since `initPool` above, so everything the reactor reaches — the op queues,
  # the slot arenas, the timer heaps, the backend's own arenas — has to be
  # visible to them before the reactor itself is.
  atomicStore(gReactorState, 1, moRelease)

proc initIoRing*() =
  ## Bring the default ring up. **Idempotent**, and it has to be: this module
  ## already initialises the ring at import time, so a second call — the usage
  ## example above tells callers to make one — would otherwise re-run
  ## `initOpQueues`/`initSlots`/`gCq = newSeq` while worker threads are live
  ## inside `poll`, holding indices into the seqs being replaced. That is a
  ## use-after-free plus the loss of every op in flight.
  if atomicLoad(ringState, moAcquire) == 2: return
  var expected = 0
  if atomicCompareExchange(ringState, expected, 1):
    setupRing()
    atomicStore(ringState, 2, moRelease)
  else:
    while atomicLoad(ringState, moAcquire) != 2:
      discard

proc shutdown*() =
  ## Stop the pool *first*, then tear the backend down: `close` closes the
  ## epoll/kqueue/io_uring descriptors the workers poll, so closing them while
  ## a worker is still inside `poll` leaves it waiting on — or re-registering
  ## against — a descriptor number the OS is free to hand to something else.
  ##
  ## Call it from a non-worker thread: it joins the workers, and a worker that
  ## joins itself deadlocks. It also stops the pool for everyone (`std/parfor`
  ## included), and the ring cannot be brought back up afterwards.
  shutdownPool()
  backendRelays.close()

proc nextSeqNum(): SeqNum =
  SeqNum(atomicFetchAdd(gNextSeq, 1'u32, moRelaxed))

proc submitLane(op: OpContext): int {.inline.} =
  ## The lane to put `op` on: this thread's own, which it polls. A thread that is
  ## not a worker polls only as long as it waits for something itself, though, so
  ## a task it has taken over from the pool must not wait on its lane: nobody
  ## would wake it up any more. A worker's lane is always polled.
  if op.cont.fn != nil and runsPoolTask() and not isPoolWorker():
    result = int(op.seqnum) mod workerCount
  else:
    result = ioLane()

proc enqueueOp(op: OpContext) =
  ## Non-lossy backpressure mirroring the task queue's "caller-runs"
  ## (threadpool.nim:69-95). When this thread's stripe is full, help drain it
  ## like a worker would — poll also processes completions and frees queue
  ## slots — then retry. The op is guaranteed to be accepted, so a
  ## continuation can never park forever on a dropped submission.
  ##
  ## `tryEnqueue` copies `op` by value and only consumes it on success
  ## (stripes.nim), so retrying with the same op is safe, and polling from a
  ## non-worker thread is the same pattern `waitCompletions` already uses.
  when hasIocp:
    # A socket belongs to the lane whose completion port it is bound to
    # (backends/iocp.nim): its ops must be issued there. Stripes are
    # lock-protected, so a foreign lane can enqueue; it then wakes the owner
    # out of its completion wait. The first op for a socket claims it for the
    # submitting lane.
    var lane = submitLane(op)
    if op.fd >= 0 and not op.positioned:
      let owner = iocpOwnerLane(op.fd)
      if owner >= 0: lane = owner
    let foreign = lane != ioLane()
    while not gOpQueues[lane].tryEnqueue(op, MaxOpQueue):
      # Draining our own lane cannot make room in someone else's, so the wake goes
      # inside the retry and not only after a successful enqueue: only the owner
      # empties that stripe, and it is asleep in its completion wait. Without
      # this the producer spins until the owner surfaces on its own idle budget.
      if foreign: iocpWake(lane)
      discard backendRelays.poll(0)
    if foreign:
      iocpWake(lane)
  else:
    let lane = submitLane(op)
    while not gOpQueues[lane].tryEnqueue(op, MaxOpQueue):
      discard backendRelays.poll(0)

proc submitNop*(deadline: Deadline; cont = Continuation(fn: nil, env: nil);
                resPtr: nil ptr int = nil): SeqNum =
  result = nextSeqNum()
  var op = OpContext(kind: opNop, fd: -1, seqnum: result,
    cont: cont, res: cast[int](resPtr), deadline: deadline)
  enqueueOp(op)

proc submitTimeout*(deadline: Deadline;
                    cont = Continuation(fn: nil, env: nil);
                    resPtr: nil ptr int = nil): SeqNum =
  ## Complete once `deadline` passes, with no I/O at all. Unlike every other
  ## op, reaching the deadline is this one's *success*: it completes with `0`
  ## rather than `IoTimedOut`.
  ##
  ## This is how a loop gets a turn on a schedule — `next(e, deadline)` in the
  ## HTTP design is one of these plus whatever else is pending.
  result = nextSeqNum()
  var op = OpContext(kind: opTimeout, fd: -1, seqnum: result,
    cont: cont, res: cast[int](resPtr), deadline: deadline)
  enqueueOp(op)

proc sleepAsync*(dl: Deadline) {.passive.} =
  ## Park the calling `.passive` proc until `dl`. The argument is a deadline,
  ## not milliseconds: `sleepAsync(afterMs(200))` sleeps for 200 ms. The worker
  ## runs other tasks meanwhile, where `os.sleep` would block it.
  ##
  ## A deadline that has already passed returns on the next poll; `never` does
  ## not return. When there is no memory left for the timer's slot
  ## (`IoNoMemory`), the sleep ends early.
  var res = 0
  let c = delay()
  discard submitTimeout(dl, c, addr res)
  suspend()

proc submitRead*(fd: cint; buf: pointer; len: int; deadline: Deadline;
                 cont = Continuation(fn: nil, env: nil);
                 resPtr: nil ptr int = nil): SeqNum =
  ## Read up to `len` bytes into `buf`. Completes with the byte count (`0` is
  ## end of file) or a negated error. On the readiness backends `fd` must be
  ## `O_NONBLOCK` (`submitSetNonBlocking`); on io_uring an `O_NONBLOCK` `fd`
  ## can complete with `-EAGAIN` (see the module docs).
  result = nextSeqNum()
  var op = OpContext(kind: opRead, fd: fd, seqnum: result,
    read: OpBuf(buf: buf, len: len),
    cont: cont, res: cast[int](resPtr), deadline: deadline)
  enqueueOp(op)

proc submitWrite*(fd: cint; buf: pointer; len: int; deadline: Deadline;
                 cont = Continuation(fn: nil, env: nil);
                 resPtr: nil ptr int = nil): SeqNum =
  ## Write up to `len` bytes from `buf`. Completes with the byte count, which
  ## may be less than `len`, or a negated error. On the readiness backends
  ## `fd` must be `O_NONBLOCK` (`submitSetNonBlocking`); on io_uring an
  ## `O_NONBLOCK` `fd` can complete with `-EAGAIN` (see the module docs).
  result = nextSeqNum()
  var op = OpContext(kind: opWrite, fd: fd, seqnum: result,
    write: OpBuf(buf: buf, len: len),
    cont: cont, res: cast[int](resPtr), deadline: deadline)
  enqueueOp(op)

proc submitOpen*(path: cstring; mode: FileMode;
                 permissions: set[FilePermission]; deadline: Deadline;
                 cont = Continuation(fn: nil, env: nil);
                 resPtr: nil ptr int = nil): SeqNum =
  ## Open `path` and complete with the fd (or a negated errno). The work is
  ## made by the backend, on the polling thread: opening here would block the
  ## caller, and opening has no readiness for the ring to park on anywhere
  ## else. On Windows the same op performs the backend's `CreateFileW` (see
  ## backends/files.nim); each backend translates `mode` into its platform's
  ## arguments, and `permissions` only matters on POSIX.
  ##
  ## `path` must stay valid until the op completes — it is read by the backend,
  ## not copied. The ring copies `OpContext` by value, and a `string` inside it
  ## would be shared across threads for no reason; the caller's frame is parked
  ## for the duration, so a `cstring` out of it is safe (the same arrangement
  ## as `submitRead`'s buffer).
  result = nextSeqNum()
  var op = OpContext(kind: opOpen, fd: -1, seqnum: result,
    open: OpenArgs(path: path, mode: mode, permissions: permissions),
    cont: cont, res: cast[int](resPtr), deadline: deadline)
  enqueueOp(op)

proc submitSocket*(domain: Domain; typ: SockType; proto: Protocol;
                   deadline: Deadline;
                   cont = Continuation(fn: nil, env: nil);
                   resPtr: nil ptr int = nil): SeqNum =
  ## Create a socket and complete with its fd, or a negated error. The call is
  ## made by the backend: on the readiness backends the polling thread performs
  ## socket(2) exactly like `submitOpen`; on io_uring it is a `IORING_OP_SOCKET`
  ## SQE and the fd arrives in the CQE.
  result = nextSeqNum()
  var op = OpContext(kind: opSocket, fd: -1, seqnum: result,
    sockDomain: domain, sockType: typ, sockProtocol: proto,
    cont: cont, res: cast[int](resPtr), deadline: deadline)
  enqueueOp(op)

proc submitSetSockOpt*(fd: cint; level, optName: cint; optVal: pointer;
                       optLen: SockLen; deadline: Deadline;
                       cont = Continuation(fn: nil, env: nil);
                       resPtr: nil ptr int = nil): SeqNum =
  ## Set a socket option (setsockopt(2)/Winsock setsockopt) and complete with
  ## `0` or a negated error. Configuration, not I/O — and on io_uring a
  ## `IORING_OP_URING_CMD` + `SOCKET_URING_OP_SETSOCKOPT` SQE (kernel 6.7+)
  ## rather than a syscall. `optVal` is read while the op runs (during
  ## submission on the readiness backends, at issue by the ring on io_uring),
  ## so it must stay valid until the op completes — like a `submitRead` buffer;
  ## the suspended `.passive` caller's frame is parked exactly that long.
  result = nextSeqNum()
  var op = OpContext(kind: opSetSockOpt, fd: fd, seqnum: result,
    optLevel: level, optName: optName, optVal: optVal, optLen: optLen,
    cont: cont, res: cast[int](resPtr), deadline: deadline)
  enqueueOp(op)

const TcpNoDelay = cint(1)
  ## `TCP_NODELAY`. The same value on Linux, macOS, the BSDs, illumos and
  ## Winsock — the option's number is not one of the places they disagree.

proc setNoDelay*(fd: cint; on = true) {.passive.} =
  ## Nagle's algorithm off (or on) for a TCP socket: whether the kernel may
  ## hold a small write back until the previous one has been acknowledged.
  ##
  ## Off is what a server that answers in small messages wants. With it on, a
  ## reply of a few hundred bytes waits a whole round trip for the peer's ACK,
  ## and the cost is invisible in CPU: an echo server writing ~20 small frames
  ## per burst measured **676k messages/s with Nagle and 1.05M without it**,
  ## idle in both cases, because every reply was held one ACK. Node, nginx and
  ## Bun all turn it off on accept; a server moving bulk data does not care
  ## either way.
  ##
  ## One ring op (`IORING_OP_URING_CMD` + `SOCKET_URING_OP_SETSOCKOPT`, kernel
  ## 6.7+) or one `setsockopt` on the readiness backends. Best effort: an error
  ## — including a kernel with no ring form for it — leaves the socket's
  ## default in place rather than failing the accept.
  var val: cint = (if on: 1 else: 0)
  var res = 0
  var c = delay()
  discard submitSetSockOpt(fd, cint(IPPROTO_TCP), TcpNoDelay, addr val,
                           SockLen(sizeof(val)), never, c, addr res)
  suspend()

proc submitBind*(fd: cint; sa: Sockaddr_storage; saLen: SockLen;
                 deadline: Deadline;
                 cont = Continuation(fn: nil, env: nil);
                 resPtr: nil ptr int = nil): SeqNum =
  ## Bind `fd` to `sa` and complete with `0` or the negated errno. The address
  ## is copied into the op, so it does not need to outlive the call; the
  ## backend performs bind(2) on its polling thread — one instant syscall,
  ## nothing to wait on — making a fully passive socket creation possible.
  result = nextSeqNum()
  var op = OpContext(kind: opBind, fd: fd, seqnum: result,
    bindTo: IoAddr(sockAddr: sa, sockAddrLen: saLen),
    cont: cont, res: cast[int](resPtr), deadline: deadline)
  enqueueOp(op)

proc submitSetNonBlocking*(fd: cint; deadline: Deadline;
                           cont = Continuation(fn: nil, env: nil);
                           resPtr: nil ptr int = nil): SeqNum =
  ## Make `fd` non-blocking (fcntl(F_SETFL, ... | O_NONBLOCK) / ioctlsocket
  ## FIONBIO) and complete with `0` or a negated error. The non-blocking half
  ## of socket creation, as its own op: the readiness backends set the flags on
  ## the polling thread at issue time (a poller cannot watch for "not
  ## blocking"); the io_uring backend needs no syscall for it at all — its
  ## ring-created sockets are non-blocking from birth (`SOCK_NONBLOCK` in the
  ## `IORING_OP_SOCKET` type, accepted sockets inherit it), so the op completes
  ## `0` on arrival there.
  result = nextSeqNum()
  var op = OpContext(kind: opSetNonBlocking, fd: fd, seqnum: result,
    cont: cont, res: cast[int](resPtr), deadline: deadline)
  enqueueOp(op)

proc submitReadAt*(fd: cint; buf: pointer; len: int; offset: int64;
                   deadline: Deadline; cont = Continuation(fn: nil, env: nil);
                   resPtr: nil ptr int = nil): SeqNum =
  ## Read at an explicit byte offset without changing the file cursor.
  ## Keep the buffer live until completion. Short reads and EOF are legal;
  ## offsets and lengths must be nonnegative. Synchronous fallbacks occupy
  ## the polling lane and cannot be interrupted once the transfer starts.
  ## `fd` must be a regular file; on Windows that is a file from `submitOpen`.
  ## illumos runs these as POSIX AIO: a non-regular `fd` fails with ENOTSUP,
  ## and more than 64 MiB in flight per lane with EAGAIN.
  result = nextSeqNum()
  enqueueOp(OpContext(kind: opRead, fd: fd, seqnum: result,
    read: OpBuf(buf: buf, len: len), positioned: true, offset: offset,
    cont: cont, res: cast[int](resPtr), deadline: deadline))

proc submitWriteAt*(fd: cint; buf: pointer; len: int; offset: int64;
                    deadline: Deadline; cont = Continuation(fn: nil, env: nil);
                    resPtr: nil ptr int = nil): SeqNum =
  ## Positioned counterpart of submitWrite; does not move the file cursor.
  ## Same `fd` rules as submitReadAt. A write that times out or is cancelled
  ## after it started completes with what really happened, which can be
  ## success: the deadline stops the waiting, not a write already issued.
  result = nextSeqNum()
  enqueueOp(OpContext(kind: opWrite, fd: fd, seqnum: result,
    write: OpBuf(buf: buf, len: len), positioned: true, offset: offset,
    cont: cont, res: cast[int](resPtr), deadline: deadline))

proc submitAccept*(listenFd: cint; deadline: Deadline;
                   cont = Continuation(fn: nil, env: nil);
                   resPtr: nil ptr int = nil;
                   peer: nil ptr Sockaddr_storage = nil): SeqNum =
  ## Accept one connection. Completes with the accepted fd, or a negative
  ## result.
  ##
  ## On the readiness backends (epoll, kqueue) `listenFd` must be
  ## `O_NONBLOCK`; a wake that finds no connection leaves the accept pending.
  ##
  ## `peer`, when given, receives the address that connected — the kernel
  ## fills it as part of the accept, so asking costs no syscall. It is written
  ## only when the accept succeeds, and it must outlive the op: the completion
  ## writes through it from whichever lane ran the accept.
  ##
  ## Without it the address is dropped, which is what an access log, a rate
  ## limiter and every `X-Forwarded-For` trust decision need and cannot
  ## reconstruct afterwards.
  result = nextSeqNum()
  var op = OpContext(kind: opAccept, fd: listenFd, seqnum: result,
    accept: AcceptArgs(sockAddr: Sockaddr_storage(),
                       sockAddrLen: SockLen(sizeof(Sockaddr_storage)),
                       peer: peer),
    cont: cont, res: cast[int](resPtr), deadline: deadline)
  enqueueOp(op)

proc submitConnect*(fd: cint; sa: Sockaddr_storage; saLen: SockLen;
                    deadline: Deadline;
                    cont = Continuation(fn: nil, env: nil);
                    resPtr: nil ptr int = nil): SeqNum =
  ## Connect `fd` to `sa`. Completes with `0` on success, or the negated
  ## errno — a refused connection is `-ECONNREFUSED`, not a generic -1,
  ## because the caller usually wants to tell "nobody listening" from "the
  ## network ate it".
  ##
  ## `fd` must already be non-blocking (`setNonBlocking`). The attempt is
  ## started on the polling thread, not here, so that the fd is being watched
  ## from the moment it is connecting.
  ##
  ## A connect with no deadline is the classic way to hold a slot forever: a
  ## SYN into a black hole never answers. Hence the parameter, and hence no
  ## default for it.
  result = nextSeqNum()
  var op = OpContext(kind: opConnect, fd: fd, seqnum: result,
    connect: IoAddr(sockAddr: sa, sockAddrLen: saLen),
    cont: cont, res: cast[int](resPtr), deadline: deadline)
  enqueueOp(op)

proc submitRecvFrom*(fd: cint; buf: pointer; len: int; deadline: Deadline;
                     cont = Continuation(fn: nil, env: nil);
                     resPtr: nil ptr int = nil;
                     peer: nil ptr Sockaddr_storage = nil): SeqNum =
  ## Receive one datagram into `buf`. Completes with the number of bytes
  ## received, or a negative result. On the readiness backends `fd` must be
  ## `O_NONBLOCK`.
  ##
  ## `peer`, when given, receives the sender's address — the kernel fills it
  ## as part of the recvfrom, so asking costs no syscall beyond the one that
  ## receives the datagram. It is written only when the receive succeeds and
  ## it must outlive the op, like `submitAccept`'s `peer`.
  result = nextSeqNum()
  var op = OpContext(kind: opRecvFrom, fd: fd, seqnum: result,
    recvfrom: RecvFromArgs(buf: buf, len: len,
                           sockAddr: Sockaddr_storage(),
                           sockAddrLen: SockLen(sizeof(Sockaddr_storage)),
                           peer: peer),
    cont: cont, res: cast[int](resPtr), deadline: deadline)
  enqueueOp(op)

proc submitSendTo*(fd: cint; buf: pointer; len: int; sa: Sockaddr_storage;
                   saLen: SockLen; deadline: Deadline;
                   cont = Continuation(fn: nil, env: nil);
                   resPtr: nil ptr int = nil): SeqNum =
  ## Send `buf` as one datagram to `sa`. Completes with the number of bytes
  ## sent, or a negative result. On the readiness backends `fd` must be
  ## `O_NONBLOCK`. The address is copied into the op, so it does
  ## not need to outlive the call the way `submitConnect`'s does. A `saLen`
  ## of `0` sends to the connected peer, as `send` does. A send to a peer
  ## that has gone completes with `-EPIPE` and raises no SIGPIPE on Linux
  ## and FreeBSD.
  result = nextSeqNum()
  var op = OpContext(kind: opSendTo, fd: fd, seqnum: result,
    sendto: SendToArgs(buf: buf, len: len, sockAddr: sa, sockAddrLen: saLen),
    cont: cont, res: cast[int](resPtr), deadline: deadline)
  enqueueOp(op)

proc submitSend*(fd: cint; buf: pointer; len: int; deadline: Deadline;
                 cont = Continuation(fn: nil, env: nil);
                 resPtr: nil ptr int = nil): SeqNum =
  ## Send up to `len` bytes from `buf` on a connected stream socket once the
  ## socket reports writable. Completes with the byte count, which may be less
  ## than `len`, or a negated error. A send to a peer that has gone completes
  ## with `-EPIPE` and raises no SIGPIPE on Linux and FreeBSD. On the readiness
  ## backends `fd` must be `O_NONBLOCK`.
  ##
  ## Unlike `submitWrite`, this waits for writability on every backend. The
  ## readiness backends wait before any transfer, but io_uring issues a write
  ## at once, and a TCP socket takes bytes whenever its send buffer has any
  ## room, whereas it reports writable only once a third of it is free. A
  ## writer that paces itself by the send buffer (so that urgent data does not
  ## queue behind bulk data) therefore keeps the buffer fuller, and its latency
  ## worse, on io_uring than on epoll. Here io_uring issues `IORING_OP_SEND`
  ## with `IORING_RECVSEND_POLL_FIRST` (Linux 5.19+), which polls before it
  ## sends, in one SQE. IOCP has no readiness to wait for and sends as
  ## `submitWrite` does.
  result = nextSeqNum()
  var op = OpContext(kind: opSend, fd: fd, seqnum: result,
    send: OpBuf(buf: buf, len: len),
    cont: cont, res: cast[int](resPtr), deadline: deadline)
  enqueueOp(op)

proc submitPollAdd*(fd: cint; deadline: Deadline;
                    events: IoEvents = {evRead, evWrite};
                    cont = Continuation(fn: nil, env: nil);
                    resPtr: nil ptr int = nil): SeqNum =
  ## Register oneshot readiness interest in `fd` without issuing any I/O.
  ## When the fd becomes ready in one of the `events` directions a single
  ## completion fires whose `op` is `opPollAdd` and whose `readyEvents` are the
  ## directions that fired. Unlike `submitRead`/`submitWrite`, no transfer is
  ## performed — the caller decides what to do with the ready fd (e.g.
  ## libcurl's multi-socket engine). This is oneshot: `complete` frees the
  ## slot, so re-arm by calling `submitPollAdd` again after handling the event.
  ##
  ## **Pass the direction you actually want.** The default watches both, which
  ## is right for a probe with no preference — but a caller waiting to *read*
  ## a socket is woken by mere writability on every arm (a connected socket is
  ## writable nearly always), and because the op is oneshot its re-arm then
  ## spins as fast as the loop can poll. libcurl's multi-socket engine always
  ## states its direction (`CURL_POLL_IN`/`CURL_POLL_OUT`); pass it through.
  ##
  ## A `resPtr` receives the same directions as a bit mask instead of a set,
  ## being a `ptr int`; decode it with `toIoEvents`.
  result = nextSeqNum()
  var op = OpContext(kind: opPollAdd, fd: fd, seqnum: result,
    cont: cont, res: cast[int](resPtr), pollMask: events, deadline: deadline)
  enqueueOp(op)

proc pollCompletions*(comps: var openArray[IoCompletion]): int =
  ## Non-blocking: drive this lane's backend once — issue the ops queued on
  ## it and collect whatever the kernel has finished — then hand back up to
  ## `comps.len` completions from the shared queue. Returns 0 when nothing has
  ## completed. It used to only drain the queue, so a caller that submitted
  ## and then polled had not issued anything, and a `closeFd` in between
  ## found no slot to cancel.
  discard backendRelays.poll(0)
  result = 0
  gCqLock.acquire()
  while result < comps.len and gCqCount > 0:
    comps[result] = gCq[gCqHead]
    gCqHead = (gCqHead + 1) and (CqSize - 1)
    dec gCqCount
    inc result
  gCqLock.release()

proc waitCompletions*(comps: var openArray[IoCompletion]): int =
  ## `pollCompletions` until at least one completion has landed.
  result = 0
  while true:
    result = pollCompletions(comps)
    if result > 0: return

proc cancelPendingOps(fd: cint): int =
  ## The platform-neutral half of `closeFd`: cancel any ops still in flight on
  ## `fd` so their continuations are resumed (with a cancellation result)
  ## instead of leaking, and deregister the fd from the backend — all before
  ## the actual close. Previously `closeFd` only called close(2): the backend
  ## never found out (so epoll/kqueue kept a registration for a possibly-reused
  ## fd number) and any pending slot for this fd stayed in use forever — a
  ## permanent slot-arena leak for every fd closed with an op in flight.
  ##
  ## Order matters: deregister from the backend *before* the close, so a fresh
  ## fd that the OS immediately reuses for the same number cannot race with a
  ## stale registration/slot that still refers to it.
  ##
  ## **Scope: this thread's lane only** (see `ioLane`). Slot arenas are
  ## per-lane and unlocked, so a fd must be closed from the same thread that
  ## submitted its ops; ops another lane still holds for `fd` are not
  ## cancelled here and would leak the way described above. Cancelling those
  ## needs a cross-lane request the owning lane drains from its own `poll`,
  ## which this does not do yet. An op the kernel still owns (io_uring)
  ## completes once the kernel gives it back (`cancelOp`).
  ##
  ## Returns how many ops were cancelled, which is what lets `submitPollRemove`
  ## tell its caller whether anything was actually in flight.
  result = 0
  let lane = ioLane()
  if backendRelays.forgetFd != nil:
    backendRelays.forgetFd(fd)
  for s in gSlots[lane].slotsForFd(fd):
    # The shared completion path: writes `ECancelled`, resumes the continuation
    # or — for an op without one — pushes a completion-queue entry, then frees
    # the slot. This used to resume continuations only, so a cancelled op that
    # had none (a `waitCompletions` driver) vanished and its waiter hung.
    cancelOp(lane, s, ECancelled)
    inc result

proc submitPollRemove*(fd: cint): int {.discardable.} =
  ## **Cancel without closing.** Take back every op this lane still has in
  ## flight on `fd` — each completes with `ECancelled`, so its continuation is
  ## resumed and its slot released — and drop the backend's per-fd
  ## registration. `fd` itself is left open. Returns how many ops were
  ## cancelled; `0` means nothing was armed, which is the common case.
  ##
  ## `closeFd` was the only way to cancel, and it also closes the descriptor —
  ## no use to a library that owns its own sockets and merely wants to stop
  ## watching one (libcurl's `CURL_POLL_REMOVE`, whose slots leak for the life
  ## of the process without this; harness `doc/ioring-2390-port.md`).
  ##
  ## Named for `IORING_OP_POLL_REMOVE`, but it is not a `submit*` in behaviour:
  ## those enqueue an op and return a `SeqNum` to wait on. Cancelling is not
  ## something you wait for, so this acts on this lane and answers at once.
  ##
  ## ⚠ **This lane only**, exactly like `closeFd` — see `cancelPendingOps`.
  ##
  ## ⚠ **The drain is load-bearing; do not remove it.** `submitPollAdd` only
  ## ENQUEUES, and the op becomes a slot when the lane next polls. Without the
  ## drain an op submitted moments ago has no slot yet: this reports `0`, the op
  ## is armed immediately afterwards, and the slot leaks — the exact bug the
  ## proc exists to fix. `pollCompletions` drains for the same reason.
  ## (`closeFd` drains only on illumos; elsewhere it keeps that narrow gap.)
  when hasIocp:
    # No safe cancel-without-close here: the kernel owns each op's OVERLAPPED
    # until it acknowledges, and `closesocket` — what aborts them — is what this
    # proc must not do. Completing the slots locally would hand their buffers
    # back while the kernel may still write through them. Refuse, don't pretend.
    if backendRelays.forgetFd != nil:
      backendRelays.forgetFd(fd)
    result = 0
  else:
    discard backendRelays.poll(0)
    result = cancelPendingOps(fd)

func htons(x: uint16): uint16 {.inline.} =
  ## Header macro/libc shim; a byte swap on the little-endian targets.
  when defined(bigEndian):
    result = x
  else:
    result = (x shl 8) or (x shr 8)

when defined(posix):
  proc posixClose(fd: cint): cint {.importc: "close".}
  when defined(osx):
    proc variadicFcntl(fd: cint; cmd: cint): cint {.varargs, importc: "fcntl", sideEffect.}
    proc fcntl(fd: cint; cmd: cint; arg: cint = 0): cint {.inline.} =
      ## Apple arm64 passes a variadic argument on the stack, not in a
      ## register, so libc's variadic `fcntl` needs a variadic prototype; every
      ## call goes through here with all three arguments, so there is still
      ## only one arity.
      variadicFcntl(fd, cmd, arg)
  else:
    proc fcntl(fd: cint; cmd: cint; arg: cint = 0): cint {.importc: "fcntl", sideEffect.}
      ## Fixed arity with a defaulted third argument, not `varargs` — the same
      ## shape and the same reason as `posix.open`: sem monomorphizes a `varargs`
      ## importc into one variant per arity, all of them `importc "fcntl"`, and
      ## `nimony n` lowers an importc syscall to a single register-signature stub keyed
      ## by the C name. Two arities would collapse into that single stub and the
      ## two-argument call would leave a declared argument unbound.
      ##
      ## `F_GETFL` ignores the third argument, so passing `0` costs nothing.
  proc setNonBlocking*(fd: cint) =
    var flags = fcntl(fd, F_GETFL)
    discard fcntl(fd, F_SETFL, flags or O_NONBLOCK)
  proc closeFdRaw*(fd: cint) =
    discard posixClose(fd)

  proc closeFd*(fd: cint) =
    ## Close `fd`: cancel this lane's in-flight ops on it (see
    ## `cancelPendingOps`), deregister it from the backend, then close(2).
    when defined(illumos):
      # Materialize queued ops before closing a descriptor they still name.
      discard backendRelays.poll(0)
    discard cancelPendingOps(fd)
    discard posixClose(fd)

when defined(posix):
  when defined(illumos):
    proc socket(domain, typ, protocol: cint): cint {.importc: "__xnet_socket".}
  else:
    proc socket(domain, typ, protocol: cint): cint {.importc: "socket".}
  proc setsockopt(s: cint; level, optname: cint; val: pointer; vlen: SockLen): cint {.importc: "setsockopt".}
  when defined(illumos):
    proc bindAddr(s: cint; name: ptr SockAddr; namelen: SockLen): cint {.importc: "__xnet_bind".}
    proc listen(s: cint; backlog: cint): cint {.importc: "__xnet_listen".}
  else:
    proc bindAddr(s: cint; name: ptr SockAddr; namelen: SockLen): cint {.importc: "bind".}
    proc listen(s: cint; backlog: cint): cint {.importc: "listen".}
  proc socketNonBlocking*(): cint =
    ## A non-blocking TCP socket, which is what `submitConnect` requires: a
    ## blocking one would finish the connect inside the syscall and there
    ## would be nothing for the ring to wait on.
    result = socket(cint(AF_INET), cint(SOCK_STREAM), cint(IPPROTO_TCP))
    if result >= 0:
      setNonBlocking(result)
      when defined(osx): noSigPipe(result)

  func loopbackAddr*(sa: var Sockaddr_storage; saLen: var SockLen;
                     port: uint16) =
    ## Fill `sa` with `127.0.0.1:port`, ready for `submitConnect`.
    const Loopback =
      when defined(bigEndian): 0x7F000001'u32 else: 0x0100007F'u32
    var a4 = default(Sockaddr_in)
    a4.sin_family = TSa_Family(AF_INET)
    when defined(macosx) or defined(freebsd):
      a4.sin_len = uint8(sizeof(a4))  # the BSDs check it (FreeBSD: EINVAL)
    a4.sin_port = htons(port)
    a4.sin_addr.s_addr = Loopback
    sa = default(Sockaddr_storage)
    copyMem(addr sa, addr a4, sizeof(a4))
    saLen = SockLen(sizeof(a4))

  proc getsockname(s: cint; name: ptr SockAddr; namelen: ptr SockLen): cint {.importc: "getsockname".}

  proc boundPort*(fd: cint): uint16 =
    ## The port `fd` is actually bound to. With `listenTcp(0)` the kernel picks
    ## one, and asking for it afterwards is the only way a test can listen
    ## without inventing a fixed number that a parallel run — or a socket still
    ## in TIME_WAIT — will collide with.
    var sa = default(Sockaddr_storage)
    var slen = SockLen(sizeof(sa))
    if getsockname(fd, cast[ptr SockAddr](addr sa), addr slen) != 0: return 0'u16
    let raw = cast[ptr UncheckedArray[uint8]](addr sa)
    # Network byte order, read as bytes so no host-endianness assumption is
    # needed: sin_port sits at offset 2 in both sockaddr_in and sockaddr_in6.
    result = (uint16(raw[2]) shl 8) or uint16(raw[3])

  proc listenFailed(fd: cint; err: clong) {.noreturn, raises.} =
    if fd >= 0: closeFdRaw(fd)
    raiseOSError(OSErrorCode(int32(-err)))

  proc listenTcp*(port: uint16; backlog = 1024): cint {.raises.} =
    ## A non-blocking IPv4 wildcard listener on `port` (`0`: the kernel picks
    ## one, see `boundPort`). Raises the OS error when socket(), bind() or
    ## listen() fails, e.g. for a port already in use, as Nim 2's
    ## `bindAddr`/`listen` do.
    let fd = cint(pcall(socket(cint(AF_INET), cint(SOCK_STREAM), cint(IPPROTO_TCP))))
    if fd < 0: listenFailed(-1, fd)
    when defined(osx): noSigPipe(fd)   # accepted sockets inherit it
    var yes: cint = 1
    discard setsockopt(fd, SOL_SOCKET, SO_REUSEADDR, addr yes, SockLen(sizeof(yes)))
    var addr4 = default(Sockaddr_in)
    addr4.sin_family = TSa_Family(AF_INET)
    when defined(macosx) or defined(freebsd):
      addr4.sin_len = uint8(sizeof(addr4))  # the BSDs check it (FreeBSD: EINVAL)
    addr4.sin_port = htons(port)
    addr4.sin_addr.s_addr = INADDR_ANY
    let b = pcall(bindAddr(fd, cast[ptr SockAddr](addr addr4), SockLen(sizeof(addr4))))
    if b != 0: listenFailed(fd, b)
    let l = pcall(listen(fd, backlog.cint))
    if l != 0: listenFailed(fd, l)
    setNonBlocking(fd)
    result = fd

when defined(windows):
  # Winsock socket surface — the ring's fd is a SOCKET narrowed to `cint`.
  #
  # `dynlib` externs are static imports on every backend, so the import library
  # has to be on the link line; MinGW does not add ws2_32 by default.
  {.passL: "-lws2_32".}
  #
  # `SOCKET` is `UINT_PTR`, but the values are kernel handles: small, 4-aligned
  # integers well inside 31 bits in practice (undocumented, so `listenTcp` and
  # the accept path assert it). Keeping the public `cint` API means every
  # consumer (hashi, harness) stays platform-neutral; the IOCP backend can
  # revisit this with completion keys (hashi/doc/iocp-ioring-briefing.md, open
  # question 1).
  # The POSIX arm's consumers see these names through `std/posix/posix`; give
  # the Windows arm the same exported surface so a server written against the
  # ring (hashi) stays platform-neutral.
  export types.SockLen, types.Sockaddr_storage, types.FileHandle
  type
    SocketHandle = uint
    InAddr* = object            ## struct in_addr
      s_addr*: uint32
    Sockaddr_in* = object       ## struct sockaddr_in (16 bytes, natural alignment)
      sin_family*: cushort
      sin_port*: uint16
      sin_addr*: InAddr
      sin_zero*: array[8, char]
    SockAddr* = object          ## struct sockaddr (opaque, 16 bytes)
      sa_family*: cushort
      sa_data*: array[14, char]

  const
    InvalidSocket = not 0'u
    SOL_SOCKET* = 0xFFFF.cint
    SO_REUSEADDR* = 4.cint
    INADDR_ANY* = 0'u32
    FIONBIO = cast[clong](0x8004667E'u32)   ## _IOW('f', 126, u_long)

  proc wsSocket(af, typ, protocol: cint): SocketHandle {.
    stdcall, importc: "socket", dynlib: "ws2_32.dll".}
  proc wsBind(s: SocketHandle; name: pointer; namelen: cint): cint {.
    stdcall, importc: "bind", dynlib: "ws2_32.dll".}
  proc wsListen(s: SocketHandle; backlog: cint): cint {.
    stdcall, importc: "listen", dynlib: "ws2_32.dll".}
  proc wsIoctlsocket(s: SocketHandle; cmd: clong; argp: ptr culong): cint {.
    stdcall, importc: "ioctlsocket", dynlib: "ws2_32.dll".}
  proc wsClosesocket(s: SocketHandle): cint {.
    stdcall, importc: "closesocket", dynlib: "ws2_32.dll".}
  proc wsGetsockname(s: SocketHandle; name: pointer; namelen: ptr cint): cint {.
    stdcall, importc: "getsockname", dynlib: "ws2_32.dll".}
  proc wsaGetLastError(): cint {.stdcall, importc: "WSAGetLastError", dynlib: "ws2_32.dll".}

  proc listenFailed(s: SocketHandle) {.noreturn, raises.} =
    let err = wsaGetLastError()
    if s != InvalidSocket: discard wsClosesocket(s)
    raiseOSError(OSErrorCode(err))

  proc socketOf(fd: cint): SocketHandle {.inline.} =
    SocketHandle(cast[uint32](fd))

  proc setNonBlocking*(fd: cint) =
    var one: culong = 1
    discard wsIoctlsocket(socketOf(fd), FIONBIO, addr one)

  proc closeFdRaw*(fd: cint) =
    discard wsClosesocket(socketOf(fd))

  proc closeFd*(fd: cint) =
    ## Close `fd`. Readiness backend: cancel this lane's in-flight ops on it
    ## (see `cancelPendingOps`), then `closesocket`. IOCP: the socket's ops live
    ## on its owner lane, where `closesocket` aborts them — whichever lane
    ## issued them — and the drain reports each as `ECancelled`, freeing the
    ## slot; only the lane association is dropped here (backends/iocp.nim,
    ## "Cancellation").
    ##
    ## A file `fd` (a narrowed `CreateFileW` HANDLE from `submitOpen`) is
    ## closed with `CloseHandle`: `closesocket` fails on it and would leak the
    ## handle. Its ops complete in place on the polling thread (backends/files),
    ## so none are left in flight to cancel.
    if isFileHandle(fd):
      discard closeHandle(cast[Handle](uint(cast[uint32](fd))))
      return
    when hasIocp:
      if backendRelays.forgetFd != nil:
        backendRelays.forgetFd(fd)
    else:
      discard cancelPendingOps(fd)
    discard wsClosesocket(socketOf(fd))

  proc listenTcp*(port: uint16; backlog = 1024): cint {.raises.} =
    ## IPv4 wildcard listener. No SO_REUSEADDR: on Winsock that option allows a
    ## second bind to hijack a live listener, so the POSIX "restart without
    ## TIME_WAIT" semantics are not what it means here. Raises the OS error
    ## when socket(), bind() or listen() fails, as Nim 2's `bindAddr`/`listen` do.
    let s = wsSocket(cint(AF_INET), cint(SOCK_STREAM), cint(IPPROTO_TCP))
    if s == InvalidSocket: listenFailed(s)
    assert s <= SocketHandle(high(cint)), "SOCKET handle exceeds the ring's cint fd space"
    var addr4 = default(Sockaddr_in)
    addr4.sin_family = cushort(AF_INET)
    addr4.sin_port = htons(port)
    addr4.sin_addr.s_addr = INADDR_ANY
    if wsBind(s, addr addr4, cint(sizeof(addr4))) != 0: listenFailed(s)
    if wsListen(s, backlog.cint) != 0: listenFailed(s)
    result = cint(cast[uint32](s))
    setNonBlocking(result)

  # The POSIX arm's connect helpers, in their Winsock shapes. They exist here
  # for the same reason the socket types do: `submitConnect` is public on both
  # platforms, so what a caller needs to *use* it must be too.

  proc socketNonBlocking*(): cint =
    ## A non-blocking TCP socket, which is what `submitConnect` requires: a
    ## blocking one would finish the connect inside the syscall and there
    ## would be nothing for the ring to wait on.
    let s = wsSocket(cint(AF_INET), cint(SOCK_STREAM), cint(IPPROTO_TCP))
    if s == InvalidSocket or s > SocketHandle(high(cint)): return -1
    result = cint(cast[uint32](s))
    setNonBlocking(result)

  proc loopbackAddr*(sa: var Sockaddr_storage; saLen: var SockLen;
                     port: uint16) =
    ## Fill `sa` with `127.0.0.1:port`, ready for `submitConnect`.
    const Loopback =
      when defined(bigEndian): 0x7F000001'u32 else: 0x0100007F'u32
    var a4 = default(Sockaddr_in)
    a4.sin_family = cushort(AF_INET)
    a4.sin_port = htons(port)
    a4.sin_addr.s_addr = Loopback
    sa = default(Sockaddr_storage)
    copyMem(addr sa, addr a4, sizeof(a4))
    saLen = SockLen(sizeof(a4))

  proc boundPort*(fd: cint): uint16 =
    ## The port `fd` is actually bound to. With `listenTcp(0)` the kernel picks
    ## one, and asking for it afterwards is the only way a test can listen
    ## without inventing a fixed number that a parallel run — or a socket still
    ## in TIME_WAIT — will collide with.
    var sa = default(Sockaddr_storage)
    var slen = cint(sizeof(sa))
    if wsGetsockname(socketOf(fd), addr sa, addr slen) != 0: return 0'u16
    let raw = cast[ptr UncheckedArray[uint8]](addr sa)
    # Network byte order, read as bytes so no host-endianness assumption is
    # needed: sin_port sits at offset 2 in both sockaddr_in and sockaddr_in6.
    result = (uint16(raw[2]) shl 8) or uint16(raw[3])

initIoRing()
