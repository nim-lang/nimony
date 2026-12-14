# Shared poll-based backend helpers (epoll / kqueue).
# Provides submitForPoll() and processFd() for both epoll and kqueue backends.
# The global reArmEvent proc is set by each backend's init to dispatch to its
# own platform-specific implementation.

# `reArmEvent` is installed once by the backend's init; the ring state it
# touches is guarded by the core's locks (see core/backend).
{.feature: "assumeSync".}

import ../core/types
import ../core/slots
import ../core/backend
import ../../nativesocket   # Domain, SockType, Protocol
import ../../commonio       # FileMode, FilePermission
when defined(windows):
  import ./files   # completeFileOpen

func noopReArm(fd: cint; events: IoEvents, alreadyRegistered: bool): bool {.nimcall.} = true
var reArmEvent*: proc (fd: cint; events: IoEvents, alreadyRegistered: bool): bool {.nimcall.} = noopReArm
## Registers (or re-arms, for EPOLLONESHOT-style backends) readiness
## interest for `fd`. Takes only `fd` and the directions — never a
## specific slot: a fd can have several ops in flight (e.g. a
## pending read *and* a pending write) sharing one epoll/kqueue
## registration, so the registration is keyed by fd, not by any one op.

proc armEventsForFd*(fd: cint): IoEvents =
  ## The union of the directions every op currently pending on `fd` waits for.
  ##
  ## It has to be the union, never one op's own direction: the registration is
  ## keyed by fd, and epoll's `EPOLL_CTL_MOD` *replaces* the interest set. Arming
  ## with just the newest op's direction therefore silently disarms the others —
  ## `submitWrite(fd)` followed by `submitRead(fd)` would leave the fd watched
  ## for EPOLLIN only and the pending write would never be woken.
  result = {}
  let lane = ioLane()
  for s in gSlots[lane].slotsForFd(fd):
    when defined(illumos):
      if s.op.positioned: continue # AIO owns this op
    case s.op.kind
    of opRead, opAccept, opRecvFrom:
      result.incl evRead
    of opWrite, opSendTo, opSend:
      result.incl evWrite
    of opPollAdd:
      # Pure readiness probe: exactly the direction(s) the caller asked for.
      # Arming both regardless would wake a read-waiter on writability, and a
      # oneshot op re-armed on every spurious wake is a busy loop.
      result = result + s.op.pollMask
    of opConnect:
      # A non-blocking connect reports its outcome as writability.
      result.incl evWrite
    of opNop, opTimeout, opOpen, opSocket, opSetSockOpt, opBind, opSetNonBlocking:
      discard

const ArmFailed* = -1
  ## Completion result for an op on a fd that could not be armed — the same
  ## value a failed read or write reports.

proc failPendingForFd*(fd: cint) =
  ## Complete every op pending on `fd`. Nothing will make them ready once the
  ## fd cannot be armed, so otherwise they park forever.
  let lane = ioLane()
  for s in gSlots[lane].slotsForFd(fd):
    when defined(illumos):
      if s.op.positioned: continue
    complete(s, ArmFailed)

proc reArmOrTransfer(fd: cint; alreadyRegistered: bool) {.inline.} =
  ## The re-arm half of a submit or a delivered event: register `fd` for every
  ## direction still pending on it — or, when the backend will not deliver for
  ## it, satisfy those ops another way. A regular file is such a case: epoll
  ## refuses it outright (EPERM) and kqueue accepts the registration yet
  ## delivers at most a first event — a file must never be armed, because
  ## nothing after that first wake will ever come. Its read/write never blocks,
  ## so the transfer itself is the readiness and is performed here on the
  ## polling thread — exactly the role `processFd` plays for a descriptor that
  ## does deliver events. Anything else that cannot be armed never becomes
  ## ready, so its ops are failed.
  if transferIfRegularFile(fd): return
  if not reArmEvent(fd, armEventsForFd(fd), alreadyRegistered):
    failPendingForFd(fd)

proc submitForPoll*(fd: cint; alreadyRegistered: bool = false) {.nimcall.} =
  ## Arm `fd` for every op pending on it, including the one just allocated by
  ## the caller (`allocSlot` has already linked it into the fd's list).
  ##
  ## An op with no fd has nothing to arm, and arming anyway is not merely
  ## useless — the arena lists ops by fd, so every fd-less op shares the `-1`
  ## bucket. On epoll, `epoll_ctl` on `-1` fails with EBADF, which is read as
  ## "this fd will never deliver readiness" and fails *every* op in the
  ## bucket: one nop would complete every pending timer with an error. On
  ## kqueue the arm silently does nothing instead, so the same nop hangs
  ## forever. Neither is a bug the caller can do anything about, so fd-less
  ## ops do not come here at all.
  if fd < 0: return
  reArmOrTransfer(fd, alreadyRegistered)

when defined(posix):
  proc syncFileTransfers(fd: cint) {.inline.}

proc transferIfRegularFile(fd: cint): bool {.inline.} =
  ## True when `fd` names a regular file — nothing for the readiness backends
  ## to wait on — and its pending ops were satisfied by performing their
  ## transfers right here. On Windows the ring's non-socket descriptors are
  ## files served the same way, but by the dedicated backends/files.nim
  ## helpers (`isFileHandle` + `fileTransfers`), so nothing arrives here.
  when defined(posix):
    result = isRegularFileFd(fd)
    if result:
      syncFileTransfers(fd)
  else:
    result = false

when defined(posix):
  import std / assertions
  from std/posix/posix import SockLen, FileHandle, Off, EINVAL, EINPROGRESS, EINTR, EAGAIN, EWOULDBLOCK,
                              SOL_SOCKET, F_GETFL, F_SETFL, O_NONBLOCK,
                              pcall, Mode, Stat, fstat, S_ISREG, close

  # No errno anywhere below. Every call the ring makes goes through
  # `posix.pcall`, which answers the raw Linux convention — the result, or
  # `-errno` — so a failure is a value the completion carries rather than a
  # global read at the right moment. That is also why the completions report
  # the actual error now instead of a flat `-1`.

  proc posixRead(fd: cint; buf: nil pointer; count: int): int {.importc: "read".}
  proc posixWrite(fd: cint; buf: nil pointer; count: int): int {.importc: "write".}
  const
    PreadName = when defined(linux) and defined(i386): "pread64" else: "pread"
    PwriteName = when defined(linux) and defined(i386): "pwrite64" else: "pwrite"
  proc posixPread(fd: cint; buf: nil pointer; count: int; offset: Off): int {.importc: PreadName.}
  proc posixPwrite(fd: cint; buf: nil pointer; count: int; offset: Off): int {.importc: PwriteName.}

  proc submitPositioned*(s: Slot) =
    ## epoll cannot register regular files. Execute the positioned syscall
    ## directly when draining the queue, rather than waiting for readiness.
    ## This may block the polling lane; a deadline cannot interrupt the call.
    let op = addr s.op
    let transfer = if op.kind == opRead: op.read else: op.write
    if op.deadline != never and op.deadline <= monoNow():
      complete(s, IoTimedOut)
    elif transfer.len < 0 or op.offset < 0:
      complete(s, -int(EINVAL))
    else:
      let r = if op.kind == opRead:
        int pcall(posixPread(op.fd, transfer.buf, transfer.len, Off(op.offset)))
      else:
        int pcall(posixPwrite(op.fd, transfer.buf, transfer.len, Off(op.offset)))
      complete(s, r)
  proc posixAccept(s: cint; `addr`: pointer; addrlen: ptr SockLen): cint {.importc: "accept".}
  const
    GetSockOptName = when defined(illumos): "__xnet_getsockopt" else: "getsockopt"
    ConnectName = when defined(illumos): "__xnet_connect" else: "connect"
    SocketName = when defined(illumos): "__xnet_socket" else: "socket"
    BindName = when defined(illumos): "__xnet_bind" else: "bind"
    SendToName = when defined(illumos): "__xnet_sendto" else: "sendto"
  proc getsockopt(s: cint; level, optname: cint; val: pointer;
                  vlen: ptr SockLen): cint {.importc: GetSockOptName.}
  proc posixConnect(s: cint; name: pointer; namelen: SockLen): cint {.importc: ConnectName.}
  proc posixSocket(domain, typ, proto: cint): cint {.importc: SocketName.}
  proc posixSetsockopt(s: cint; level, optname: cint; val: nil pointer;
                       vlen: SockLen): cint {.importc: "setsockopt".}
  proc posixBind(s: cint; name: pointer; namelen: SockLen): cint {.importc: BindName.}
  when defined(osx):
    proc variadicFcntl(fd: cint; cmd: cint): cint {.varargs, importc: "fcntl", sideEffect.}
    proc posixFcntl(fd: cint; cmd: cint; arg: cint = 0): cint {.inline.} =
      ## Apple arm64 passes a variadic argument on the stack, so libc's
      ## `fcntl` needs a variadic prototype there; all three arguments are
      ## always passed, so there is still only one arity.
      variadicFcntl(fd, cmd, arg)
  else:
    proc posixFcntl(fd: cint; cmd: cint; arg: cint = 0): cint {.importc: "fcntl", sideEffect.}
      ## Fixed arity with a defaulted third argument, not `varargs`: the same
      ## shape and the same reason as iouring.nim's `fcntl` — nimony collapses
      ## same-named importc stubs, so a varargs fcntl would mono-morph into
      ## arities that fight over one register-signature stub. `F_GETFL` ignores
      ## the third argument, so passing `0` costs nothing.
  proc posixRecvfrom(s: cint; buf: nil pointer; count: int; flags: cint;
                     `addr`: pointer; addrlen: ptr SockLen): int {.importc: "recvfrom".}
  proc posixSendto(s: cint; buf: nil pointer; count: int; flags: cint;
                   `addr`: nil pointer; addrlen: SockLen): int {.importc: SendToName.}
  const MsgNoSignal = when defined(linux): 0x4000.cint
                      elif defined(freebsd): 0x20000.cint
                      elif defined(illumos): 0x200.cint
                      else: 0.cint
    ## A send to a peer that has gone fails with `EPIPE` instead of raising
    ## SIGPIPE, which would end the process. macOS has no such flag: there
    ## the socket itself carries SO_NOSIGPIPE (`noSigPipe`).
  when defined(osx):
    from std/posix/posix import SO_NOSIGPIPE
    proc noSigPipe*(fd: cint) =
      ## Set SO_NOSIGPIPE on a socket when it is made, as Nim 2's `newSocket`
      ## does.
      var yes: cint = 1
      discard posixSetsockopt(fd, SOL_SOCKET, SO_NOSIGPIPE, addr yes, SockLen(sizeof(yes)))
  proc posixOpen(path: cstring; flags: cint): cint {.varargs, importc: "open", sideEffect.}
    ## A named `open`: `posix.open` and `syncio.open` clash wherever both are
    ## imported, and importing only the one this file needs would be a line of
    ## housekeeping for no benefit. `varargs` keeps the C prototype variadic,
    ## matching libc's `open` (`mode` passes through the `...`); a fixed-arity
    ## declaration instead lets the C compiler skip the variadic save area that
    ## libc's `open` reads `mode` from on AAPCS64 targets.

  proc completeOpen*(s: Slot; path: cstring; mode: FileMode;
                     permissions: set[FilePermission]) =
    ## The backend half of `submitOpen`: an `open` for an opOpen is performed
    ## here, on the polling thread, like every other command a backend runs —
    ## never by the caller, who would block on a filesystem-backed open. The
    ## fd (or `-errno`) is completed to the parked caller.
    complete(s, int pcall(posixOpen(path, cint(posixOpenFlags(mode)),
                                      Mode(permissionBits(permissions)))))

  proc completeSocket*(s: Slot; domain: Domain; typ: SockType; proto: Protocol) =
    ## The backend half of `submitSocket`: socket(2) is one syscall with no
    ## readiness to wait on, so — exactly like `completeOpen` — the polling
    ## thread performs it and completes with the fd (or `-errno`). The flag
    ## just created has nothing to arm: its O_NONBLOCK comes from a ring op,
    ## not from waiting on it.
    let fd = pcall(posixSocket(cint(domain), cint(typ), cint(proto)))
    when defined(osx):
      if fd >= 0: noSigPipe(cint(fd))
    complete(s, int fd)

  proc completeSetSockOpt*(s: Slot; fd: FileHandle; level, optName: cint;
                           optVal: nil pointer; optLen: SockLen) =
    ## The backend half of `submitSetSockOpt`: setsockopt(2) answers
    ## immediately (it is configuration, not I/O), so the polling thread makes
    ## the call and completes with `0` or `-errno`. The option value is read
    ## during this very call, long before the caller's frame could go away.
    complete(s, int pcall(posixSetsockopt(fd, level, optName, optVal, optLen)))

  proc completeBind*(s: Slot; fd: FileHandle; sa: pointer; saLen: SockLen) =
    ## The backend half of `submitBind`: bind(2) is one syscall the kernel
    ## answers at once — nothing to wait on, so the polling thread performs it
    ## and completes with `0` or `-errno`. The kernel copies the address out
    ## of `sa` during the call; it is not kept.
    complete(s, int pcall(posixBind(fd, sa, saLen)))

  proc completeSetNonBlocking*(s: Slot; fd: FileHandle) =
    ## The backend half of `submitSetNonBlocking`: fcntl(F_SETFL, … or
    ## O_NONBLOCK), two instant syscalls made here on the polling thread — a
    ## poller cannot watch for "not blocking", so this is done at issue, not
    ## awaited. Completes with `0` or `-errno`.
    let flags = pcall(posixFcntl(fd, F_GETFL))
    if flags >= 0:
      # `pcall` answers in `clong`; the flags are a small bit-mask, so the
      # cint narrowing is exact.
      complete(s, int pcall(posixFcntl(fd, F_SETFL, cint(flags) or O_NONBLOCK)))
    else:
      complete(s, int(flags))

  proc isRegularFileFd(fd: cint): bool =
    ## True when `fd` names a regular file. Nothing below gets to refuse a
    ## transfer because it cannot watch the descriptor — a regular file is not
    ## a bug in the caller's choice of I/O, it is a different readiness model.
    var st = default(Stat)
    if int(pcall(fstat(fd, st))) < 0: return false
    result = S_ISREG(st.st_mode)

  proc syncFileTransfers(fd: cint) =
    ## Perform, on the polling thread, the I/O of every op pending on a regular
    ## file `fd`. A regular file has no readiness to wait for — its read and
    ## write answer at once (never EAGAIN: the fd is not O_NONBLOCK) — so the
    ## transfer is the event, and this is what `processFd` is for a descriptor
    ## that does deliver events. This runs instead of arming the fd: kqueue's
    ## registration of a file is accepted yet, after a first delivery, never
    ## fires again, so an armed file op would park forever on its second read.
    let lane = ioLane()
    for s in gSlots[lane].slotsForFd(fd):
      when defined(illumos):
        if s.op.positioned: continue
      case s.op.kind
      of opRead:
        complete(s, int pcall(posixRead(fd, s.op.read.buf, s.op.read.len)))
      of opWrite:
        complete(s, int pcall(posixWrite(fd, s.op.write.buf, s.op.write.len)))
      of opPollAdd:
        # Always ready: a regular file stays readable (down to EOF) and
        # writable — there is no condition for the poller to wait on.
        complete(s, toEventMask(s.op.pollMask))
      else:
        discard   # opAccept/opConnect on a file is not a transfer we can make
    if gSlots[lane].hasPendingForFd(fd):
      failPendingForFd(fd)

  const
    SO_ERROR = (when defined(macosx) or defined(freebsd) or defined(illumos): 0x1007.cint else: 4.cint)

  func transferDone(r: int): bool =
    ## False when a transfer answered "nothing right now": `EAGAIN` (a wake
    ## that found nothing, or the ready state was already taken by another op
    ## on the fd) or `EINTR`. The op then stays pending, and the re-arm at the
    ## end of `processFd` keeps waiting, so a read, write or accept completes
    ## only with progress, end of file, a real error, its deadline or a cancel.
    r != -int(EAGAIN) and r != -int(EWOULDBLOCK) and r != -int(EINTR)

  proc startConnect*(fd: cint; s: Slot): bool =
    ## Kick off a non-blocking connect on the op in `s`. True when the
    ## attempt is under way and the poller should watch for writability.
    ##
    ## False means it is already over — and then this completes the slot,
    ## because nothing else will: an op that is never armed gets no readiness
    ## event, so leaving it here would park the caller until its deadline no
    ## matter how the connect actually went.
    case s.op.kind
    of opConnect:
      let r = int pcall(posixConnect(fd, addr s.op.connect.sockAddr, s.op.connect.sockAddrLen))
      if r == 0:
        complete(s, 0)               # connected outright: loopback often does
        return false
      if r == -int(EINPROGRESS): return true
      complete(s, r)                 # refused, unreachable, bad address …
    else:
      discard   # `startConnect` is only ever called for the connect op the
                # caller just allocated
    result = false

  proc processFd*(fd: cint; firedEvents: IoEvents) {.nimcall.} =
    ## Dispatch every pending op on `fd` whose direction actually matches the
    ## readiness that just fired. `firedEvents` (as delivered by the poller)
    ## is authoritative: a write-readiness wakeup must not drive a
    ## still-pending *read* op (and vice versa) — the fd may be registered for
    ## both directions at once (e.g. a socket with an in-flight read and an
    ## in-flight write), and only the direction that actually fired has data
    ## ready / a free send buffer.
    ##
    ## The descriptors must be O_NONBLOCK (see `submitSetNonBlocking`): a
    ## transfer that would block answers `EAGAIN`, which leaves the op pending.
    # O(k) in the number of ops on this fd, via the intrusive per-fd list,
    # instead of a scan of every op in flight.
    let lane = ioLane()
    for s in gSlots[lane].slotsForFd(fd):
      when defined(illumos):
        if s.op.positioned: continue
      case s.op.kind
      of opRead:
        if evRead in firedEvents:
          let r = int pcall(posixRead(fd, s.op.read.buf, s.op.read.len))
          if transferDone(r): complete(s, r)
      of opWrite:
        if evWrite in firedEvents:
          let r = int pcall(posixWrite(fd, s.op.write.buf, s.op.write.len))
          if transferDone(r): complete(s, r)
      of opAccept:
        if evRead in firedEvents:
          var addrLen = s.op.accept.sockAddrLen
          var client = int pcall(posixAccept(fd, addr s.op.accept.sockAddr, addr addrLen))
          when defined(illumos):
            # Accepted sockets do not inherit O_NONBLOCK on illumos.
            if client >= 0:
              let flags = pcall(posixFcntl(cint(client), F_GETFL))
              let changed = if flags < 0: flags else:
                pcall(posixFcntl(cint(client), F_SETFL, cint(flags) or O_NONBLOCK))
              if changed < 0:
                discard close(cint(client))
                client = int(changed)
          # Write the length back. The kernel narrows it to what it actually
          # wrote, and `complete` hands the storage to the caller — a stale
          # `sizeof(sockaddr_storage)` here would describe a v4 address as
          # 128 bytes of one.
          s.op.accept.sockAddrLen = addrLen
          if transferDone(client): complete(s, client)
      of opRecvFrom:
        if evRead in firedEvents:
          var addrLen = s.op.recvfrom.sockAddrLen
          let n = int pcall(posixRecvfrom(fd, s.op.recvfrom.buf, s.op.recvfrom.len, 0,
                                          addr s.op.recvfrom.sockAddr, addr addrLen))
          # Same narrowing as accept: `complete` hands the storage to `peer`,
          # so the length that describes it has to be what the kernel wrote.
          if n >= 0: s.op.recvfrom.sockAddrLen = addrLen
          if transferDone(n): complete(s, n)
      of opSendTo:
        if evWrite in firedEvents:
          var to: nil pointer = addr s.op.sendto.sockAddr
          if s.op.sendto.sockAddrLen == 0: to = nil   # a connected socket's send
          let r = int pcall(posixSendto(fd, s.op.sendto.buf, s.op.sendto.len, MsgNoSignal,
                                       to, s.op.sendto.sockAddrLen))
          if transferDone(r): complete(s, r)
      of opSend:
        if evWrite in firedEvents:
          let r = int pcall(posixSendto(fd, s.op.send.buf, s.op.send.len, MsgNoSignal,
                                       nil, SockLen(0)))
          if transferDone(r): complete(s, r)
      of opPollAdd:
        # Pure readiness notification: no I/O, just report which direction(s)
        # fired so the caller (e.g. libcurl's multi-socket engine) can decide
        # what to do next. The slot is freed by `complete`, so the caller
        # re-submits to re-arm (oneshot).
        #
        # Only the directions this op asked for count. A wake for a direction
        # it did not request leaves the slot pending, and the re-arm below
        # keeps watching for the one it did.
        let hit = firedEvents * s.op.pollMask
        if hit != {}:
          complete(s, toEventMask(hit))
      of opConnect:
        if evWrite in firedEvents:
          # Writability only says the attempt finished. `SO_ERROR` says how:
          # a refused connection is just as writable as an accepted one.
          var err: cint = 0
          var elen = SockLen(sizeof(err))
          let g = int pcall(getsockopt(fd, SOL_SOCKET, SO_ERROR, addr err, addr elen))
          if g < 0:
            complete(s, g)
          elif err != 0:
            complete(s, -int(err))
          else:
            complete(s, 0)
      of opNop, opTimeout, opOpen, opSocket, opSetSockOpt, opBind, opSetNonBlocking:
        discard
    # Re-arm for whatever directions still have an op pending on this fd
    # (completions above may have freed some slots already).
    if gSlots[lane].hasPendingForFd(fd):
      reArmOrTransfer(fd, true)
    # else: nothing left for this fd; the backend already consumed the
    # one-shot registration, and submit/registerEvent will re-add it the
    # next time an op targets this fd.
else:
  # Windows (the WSAPoll backend): the transfer calls are Winsock's, bound by
  # `dynlib` in the winlean house style so no `<winsock2.h>` has to be ordered
  # against `<Windows.h>` in the generated C.
  #
  # One deliberate difference from the POSIX arm: a `WSAEWOULDBLOCK` on a
  # readiness wake is not a failure. The ready state was consumed by another
  # op on the fd (or by another lane polling the same socket), so the op stays
  # pending and is re-armed below instead of completing with -1.
  type
    SocketHandle = uint   ## Winsock SOCKET (UINT_PTR)

  const
    SocketError = -1.cint
    InvalidSocket = not 0'u
    WSAEWOULDBLOCK = 10035.cint
    WSAEINPROGRESS = 10036.cint
    WSAEALREADY = 10037.cint
    WSAEISCONN = 10056.cint
    SOL_SOCKET = 0xFFFF.cint
    SO_ERROR = 0x1007.cint

  # `buf` is `nil pointer` to match the transfer payloads' `buf` (the POSIX
  # arm declares its read/write the same way): the op storage is nilable and
  # the transfer takes it as-is.
  proc wsRecv(s: SocketHandle; buf: nil pointer; len, flags: cint): cint {.
    stdcall, importc: "recv", dynlib: "ws2_32.dll".}
  proc wsSend(s: SocketHandle; buf: nil pointer; len, flags: cint): cint {.
    stdcall, importc: "send", dynlib: "ws2_32.dll".}
  proc wsRecvFrom(s: SocketHandle; buf: nil pointer; len, flags: cint;
                  name: pointer; namelen: ptr cint): cint {.
    stdcall, importc: "recvfrom", dynlib: "ws2_32.dll".}
  proc wsSendTo(s: SocketHandle; buf: nil pointer; len, flags: cint;
                name: pointer; namelen: cint): cint {.
    stdcall, importc: "sendto", dynlib: "ws2_32.dll".}
  proc wsAccept(s: SocketHandle; name: pointer; namelen: ptr cint): SocketHandle {.
    stdcall, importc: "accept", dynlib: "ws2_32.dll".}
  proc wsConnect(s: SocketHandle; name: pointer; namelen: cint): cint {.
    stdcall, importc: "connect", dynlib: "ws2_32.dll".}
  proc wsGetsockopt(s: SocketHandle; level, optname: cint; optval: pointer;
                    optlen: ptr cint): cint {.
    stdcall, importc: "getsockopt", dynlib: "ws2_32.dll".}
  proc wsaGetLastError(): cint {.
    stdcall, importc: "WSAGetLastError", dynlib: "ws2_32.dll".}
  proc wsSocket(af, typ, protocol: cint): SocketHandle {.
    stdcall, importc: "socket", dynlib: "ws2_32.dll".}
  proc wsSetsockopt(s: SocketHandle; level, optname: cint; optval: pointer;
                    optlen: cint): cint {.
    stdcall, importc: "setsockopt", dynlib: "ws2_32.dll".}
  proc wsBindS(s: SocketHandle; name: pointer; namelen: cint): cint {.
    stdcall, importc: "bind", dynlib: "ws2_32.dll".}
  proc wsClosesocket(s: SocketHandle): cint {.
    stdcall, importc: "closesocket", dynlib: "ws2_32.dll".}
  proc wsIoctlsocket(s: SocketHandle; cmd: clong; argp: ptr culong): cint {.
    stdcall, importc: "ioctlsocket", dynlib: "ws2_32.dll".}
  const FIONBIO = cast[clong](0x8004667E'u32)   ## _IOW('f', 126, u_long)

  proc socketOf(fd: cint): SocketHandle {.inline.} =
    ## The ring narrows a SOCKET to `cint` (ioring.nim, Windows arm); widen it
    ## back without sign extension.
    SocketHandle(cast[uint32](fd))

  proc wsDone(s: Slot; r: cint) =
    ## Complete a Winsock call that answers `0` or `SOCKET_ERROR`.
    complete(s, if r == SocketError: -int(wsaGetLastError()) else: 0)

  # The Windows twins of the POSIX instant commands: one Winsock call each on
  # the polling thread, completing with the fd or `0`, or the negated code.
  proc completeSocket*(sl: Slot; domain: Domain; typ: SockType; proto: Protocol) =
    let s = wsSocket(cint(domain), cint(typ), cint(proto))
    if s == InvalidSocket:
      complete(sl, -int(wsaGetLastError()))
    elif s > SocketHandle(high(cint)):
      discard wsClosesocket(s)      # the ring cannot hold the handle's cint
      complete(sl, -1)
    else:
      complete(sl, int(cast[uint32](s)))

  proc completeSetSockOpt*(s: Slot; fd: FileHandle; level, optName: cint;
                           optVal: nil pointer; optLen: SockLen) =
    wsDone(s, wsSetsockopt(socketOf(fd), level, optName,
                             cast[pointer](optVal), cint(optLen)))

  proc completeBind*(s: Slot; fd: FileHandle; sa: pointer; saLen: SockLen) =
    wsDone(s, wsBindS(socketOf(fd), sa, cint(saLen)))

  proc completeSetNonBlocking*(s: Slot; fd: FileHandle) =
    var one: culong = 1
    wsDone(s, wsIoctlsocket(socketOf(fd), FIONBIO, addr one))

  proc clampLen(n: int): cint {.inline.} =
    if n > int(high(cint)): high(cint) else: cint(n)

  proc wouldBlock(): bool {.inline.} =
    wsaGetLastError() == WSAEWOULDBLOCK

  proc startConnect*(fd: cint; s: Slot): bool =
    ## Windows twin of the POSIX `startConnect`: kick off a non-blocking
    ## connect on the op in `s`, true when the poller should now watch
    ## for writability. False means it is already over, and then this has
    ## completed the slot — an op that is never armed gets no readiness event,
    ## so leaving it would park the caller until its deadline however the
    ## connect actually went.
    ##
    ## The errors are negated Winsock codes (10035 …), not errnos: they do not
    ## share a numbering with the POSIX arm's, and the ring has no translation
    ## layer. A caller that must tell "refused" from "unreachable" apart on
    ## both platforms has to ask per-platform.
    case s.op.kind
    of opConnect:
      let r = wsConnect(socketOf(fd), addr s.op.connect.sockAddr, cint(s.op.connect.sockAddrLen))
      if r != SocketError:
        complete(s, 0)               # connected outright: loopback often does
        return false
      let e = wsaGetLastError()
      if e == WSAEWOULDBLOCK or e == WSAEINPROGRESS or e == WSAEALREADY:
        return true
      if e == WSAEISCONN:
        complete(s, 0)
        return false
      complete(s, -int(e))           # refused, unreachable, bad address ...
    else:
      discard   # `startConnect` is only ever called for the connect op the
                # caller just allocated
    result = false

  proc processFd*(fd: cint; firedEvents: IoEvents) {.nimcall.} =
    ## Windows twin of the POSIX `processFd` above: same per-direction
    ## dispatch over the fd's in-flight ops, Winsock transfers.
    let lane = ioLane()
    let s = socketOf(fd)
    for sl in gSlots[lane].slotsForFd(fd):
      case sl.op.kind
      of opRead:
        if evRead in firedEvents:
          let r = wsRecv(s, sl.op.read.buf, clampLen(sl.op.read.len), 0.cint)
          if r == SocketError:
            if not wouldBlock(): complete(sl, -1)
          else:
            complete(sl, int(r))
      of opWrite:
        if evWrite in firedEvents:
          let r = wsSend(s, sl.op.write.buf, clampLen(sl.op.write.len), 0.cint)
          if r == SocketError:
            if not wouldBlock(): complete(sl, -1)
          else:
            complete(sl, int(r))
      of opAccept:
        if evRead in firedEvents:
          var addrLen = cint(sl.op.accept.sockAddrLen)
          let client = wsAccept(s, addr sl.op.accept.sockAddr, addr addrLen)
          if client == InvalidSocket:
            if not wouldBlock(): complete(sl, -1)
          else:
            sl.op.accept.sockAddrLen = SockLen(addrLen)
            # The accepted SOCKET must survive the cint narrowing the ring's
            # API imposes; kernel handle values are small in practice (see
            # ioring.nim's Windows `listenTcp`).
            complete(sl, int(cast[uint32](client)))
      of opRecvFrom:
        if evRead in firedEvents:
          var addrLen = cint(sl.op.recvfrom.sockAddrLen)
          let r = wsRecvFrom(s, sl.op.recvfrom.buf, clampLen(sl.op.recvfrom.len), 0.cint,
                             addr sl.op.recvfrom.sockAddr, addr addrLen)
          if r == SocketError:
            if not wouldBlock():
              complete(sl, -1)
          else:
            sl.op.recvfrom.sockAddrLen = SockLen(addrLen)
            complete(sl, int(r))
      of opSendTo:
        if evWrite in firedEvents:
          let r = wsSendTo(s, sl.op.sendto.buf, clampLen(sl.op.sendto.len), 0.cint,
                           addr sl.op.sendto.sockAddr, cint(sl.op.sendto.sockAddrLen))
          if r == SocketError:
            if not wouldBlock(): complete(sl, -1)
          else:
            complete(sl, int(r))
      of opSend:
        if evWrite in firedEvents:
          let r = wsSend(s, sl.op.send.buf, clampLen(sl.op.send.len), 0.cint)
          if r == SocketError:
            if not wouldBlock(): complete(sl, -1)
          else:
            complete(sl, int(r))
      of opPollAdd:
        let hit = firedEvents * sl.op.pollMask
        if hit != {}:
          complete(sl, toEventMask(hit))
      of opConnect:
        if evWrite in firedEvents:
          # Writability only says the attempt finished. `SO_ERROR` says how:
          # a refused connection is just as writable as an accepted one.
          #
          # Winsock signals a *failed* connect in the exception set, which
          # WSAPoll reports as POLLERR — and does not, before Windows 10 2004
          # (the caveat in the backend header). On such a host the failure is
          # noticed when the deadline blows rather than at once, which is why
          # `submitConnect` insists on one.
          var err: cint = 0
          var elen = cint(sizeof(err))
          if wsGetsockopt(s, SOL_SOCKET, SO_ERROR, addr err, addr elen) != 0:
            complete(sl, -int(wsaGetLastError()))
          elif err != 0:
            complete(sl, -int(err))
          else:
            complete(sl, 0)
      of opNop, opTimeout, opOpen, opSocket, opSetSockOpt, opBind, opSetNonBlocking:
        discard
    if gSlots[lane].hasPendingForFd(fd):
      if not reArmEvent(fd, armEventsForFd(fd), true):
        failPendingForFd(fd)

proc completeCommand*(s: Slot; op: var OpContext): bool =
  ## The ops that are one instant call with no readiness to wait on — open,
  ## socket, setsockopt, bind, non-blocking — performed right here on the
  ## polling thread. `false` for every other kind, which the caller arms.
  result = true
  case op.kind
  of opOpen:
    when defined(windows):
      completeFileOpen(s, op.open.path, op.open.mode)
    else:
      completeOpen(s, op.open.path, op.open.mode, op.open.permissions)
  of opSocket:
    completeSocket(s, op.sockDomain, op.sockType, op.sockProtocol)
  of opSetSockOpt:
    completeSetSockOpt(s, op.fd, op.optLevel, op.optName, op.optVal, op.optLen)
  of opBind:
    completeBind(s, op.fd, addr op.bindTo.sockAddr, op.bindTo.sockAddrLen)
  of opSetNonBlocking:
    completeSetNonBlocking(s, op.fd)
  else:
    result = false
