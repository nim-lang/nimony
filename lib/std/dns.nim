# (c) 2026
#
# A DNS client and a minimal authoritative server on the same ring as the
# sockets they sit on. `getaddrinfo` blocks and io_uring has no resolver, and
# libc's resolver cannot be given a `Deadline` or be cancelled — a pool thread
# parked inside it stays parked. This is the version that carries a `Deadline`:
# one datagram out, one back, bounded by the caller's budget (`doc/internals/
# http.md` item 6).
#
# Client (`Resolver`): reads `/etc/hosts` and `/etc/resolv.conf` at
# construction, then `resolve` answers from `/etc/hosts` when it can and
# otherwise asks the first nameserver over UDP. Only IPv4 is answered today;
# the wire format understands CNAME chains and NXDOMAIN, so a name that needs
# chasing or does not exist is reported, not mistranslated.  The one-liner
# form `resolve("hostname")` uses a lazily-initialised, process-wide resolver
# so no wiring is needed for the common case.
#
# Server (`DnsServer`): the same driver shape as `httpserver` — the server
# owns a bound unconnected socket (`recvFrom`/`sendTo`, the socket procs
# `std/socket` exists for), `next` delivers each query as a `DnsRequest`, the
# handler answers the questions it wants with `answer`, and `respond` sends
# the accumulated reply back to the address the query came from. Not a
# forwarder and not a cache; a test bed and the "here is what this box is
# called" table for a machine private enough not to need one.

import std/socket
import std/asyncio
import std/strtabs
when defined(windows):
  import std/envvars   # %SystemRoot%, for the hosts file's path
import std/locks
import std/atomics
import std/assertions
import std/crypto/sysrand
import std/tables
import std/threadpool
import channels {.cyclic.}

from std/ioring import Sockaddr_storage, earlier, never, afterMs, submitTimeout, monoNow

func takeSock(s: var UdpSocket): UdpSocket {.nodestroy, inline.} =
  ## Moves the socket out and leaves `s` in its `=wasMoved` state. Not
  ## `move`: a socket has no `default` for `move` to reset `s` to.
  result = s
  `=wasMoved`(s)

const
  MaxPtrLabels = 64
    ## A poisoned compression chain must stop; the bound is generous because a
    ## real response is around a dozen pointers.
  # DNS record types worth naming. Decoding handles A and the name-valued
  # kinds; everything else is still skipped by length, so a response that does
  # not concern us is not read past its rdata.
  RTypeA* = 1'u16
  RTypeNs* = 2'u16
  RTypeCname* = 5'u16
  RTypePtr* = 12'u16

# ------------------------------------------------------------ wire format ---
#
# RFC 1035, the part this module needs: a 12-byte header, length-prefixed
# QNAMEs, and name *compression* — a component whose top two bits are `11` is
# a 14-bit offset back into the message, which is how a response names the
# owner of an answer for (almost) free. Every multi-byte integer on the wire
# is big-endian; the helpers below read and write it as raw bytes so no
# host-endianness switch exists to get wrong.

func uw16(a, b: char): uint16 {.inline.} =
  (uint16(ord(a)) shl 8) or uint16(ord(b))

func uw32(a, b, c, d: char): uint32 {.inline.} =
  (uint32(ord(a)) shl 24) or (uint32(ord(b)) shl 16) or
  (uint32(ord(c)) shl 8) or uint32(ord(d))

func put16(s: var seq[char]; v: uint16) =
  s.add char((v shr 8) and 0xFF)
  s.add char(v and 0xFF)

func put32(s: var seq[char]; v: uint32) =
  s.add char((v shr 24) and 0xFF)
  s.add char((v shr 16) and 0xFF)
  s.add char((v shr 8) and 0xFF)
  s.add char(v and 0xFF)

func canon(name: string): string =
  ## Lowercase and drop any trailing dots: the wire treats DNS names as
  ## case-insensitive and a root-relative spelling as equal to an absolute one,
  ## so the table and the queries must agree on one spelling.
  var endPos = name.len
  while endPos > 0 and name[endPos - 1] == '.':
    dec endPos
  result = ""
  for i in 0 ..< endPos:
    let c = name[i]
    result.add(if c in {'A'..'Z'}: char(ord(c) + 32) else: c)

type
  Question* = object
    name*: string          ## dotted, canonical-cased
    rtype*: uint16
    rclass*: uint16

  Answer* = object
    name*: string          ## owner name, dotted and canonical-cased
    rtype*: uint16
    ttl*: uint32
    ip4*: string           ## rtype == RTypeA: the address as dotted quad
    cname*: string         ## rtype == CNAME/PTR: the target, dotted
    raw*: string           ## any other rtype: rdata bytes, verbatim

  Message* = object
    id*: uint16
    flags*: uint16
    questions*: seq[Question]
    answers*: seq[Answer]

func encodeName(s: var seq[char]; name: string) =
  ## One dotted name as a run of length-prefixed labels, ending in a zero
  ## byte (the root). Queries never compress, so the encode side has nothing
  ## to index: each label carries its own length.
  var start = 0
  while start < name.len:
    var endPos = start
    while endPos < name.len and name[endPos] != '.':
      inc endPos
    let labelLen = endPos - start
    assert labelLen <= 63, "dns: label longer than 63 bytes"
    s.add char(labelLen)
    for i in start ..< endPos:
      s.add name[i]
    start = endPos + 1
  s.add '\0'

proc encodeMessage*(m: Message; s: var seq[char]) =
  ## Encode `m` for the wire, ready for a datagram. A response echoes its
  ## question verbatim and appends answers; the caller decides which of the
  ## two that is entirely by what lives in `questions`/`answers`.
  s = @[]
  s.put16 m.id
  s.put16 m.flags
  s.put16 uint16(m.questions.len)
  s.put16 uint16(m.answers.len)
  s.put16 0   # NSCOUNT
  s.put16 0   # ARCOUNT
  for q in m.questions:
    encodeName(s, q.name)
    s.put16 q.rtype
    s.put16 q.rclass
  for a in m.answers:
    encodeName(s, a.name)
    s.put16 a.rtype
    s.put16 1          # class IN
    s.put32 a.ttl
    case a.rtype
    of RTypeA:
      # four raw octets built from the caller's dotted quad
      s.put16 4
      var octet = 0
      var dot = 0
      while dot < a.ip4.len:
        let c = a.ip4[dot]
        if c == '.':
          s.add char(octet)
          octet = 0
        elif c in {'0'..'9'}:
          octet = octet * 10 + (ord(c) - ord('0'))
        dot += 1
      s.add char(octet)
    of RTypeCname, RTypePtr:
      var tmp: seq[char] = @[]
      tmp.encodeName(a.cname)
      s.put16 uint16(tmp.len)
      for c in tmp: s.add c
    else:
      s.put16 uint16(a.raw.len)
      for c in a.raw: s.add c

func decodeName(buf: openArray[char]; pos: var int; name: var string): bool =
  ## One (possibly compressed) name from `buf`, lowercased into `name`.
  ## `pos` ends past the name in the *original* position — two bytes for a
  ## pointer, the full run for a literal run — so the caller can continue past
  ## what it asked for even though the decode itself jumped around the message.
  var p = pos
  var jumped = false
  var hops = 0
  result = true
  while true:
    if p >= buf.len: return false
    let l = ord(buf[p])
    if l == 0:
      if not jumped: pos = p + 1
      return true
    if (l and 0xC0) == 0xC0:
      if p >= buf.len - 1: return false
      let off = ((l and 0x3F) shl 8) or ord(buf[p + 1])
      if not jumped: pos = p + 2
      jumped = true
      if off >= buf.len or off == p: return false
      inc hops
      if hops > MaxPtrLabels: return false
      p = off
    elif (l and 0xC0) != 0:
      return false      # label type 10/01 does not exist
    else:
      if l > 63 or p + l > buf.len - 1: return false
      if name.len > 0: name.add '.'
      for i in 1 .. l:
        let c = buf[p + i]
        name.add(if c in {'A'..'Z'}: char(ord(c) + 32) else: c)
      p += l + 1

func decodeMessage*(buf: openArray[char]; m: var Message): bool =
  ## Parse `buf` into `m`, following compression in every name. `false` for
  ## anything a resolver cannot trust. The authority and additional sections
  ## are ignored.
  if buf.len < 12: return false
  m.id = uw16(buf[0], buf[1])
  m.flags = uw16(buf[2], buf[3])
  let qd = int(uw16(buf[4], buf[5]))
  let an = int(uw16(buf[6], buf[7]))
  var pos = 12
  m.questions = @[]
  for i in 0 ..< qd:
    var q = Question(name: "")
    if not decodeName(buf, pos, q.name): return false
    if pos > buf.len - 4: return false
    q.rtype = uw16(buf[pos], buf[pos + 1])
    q.rclass = uw16(buf[pos + 2], buf[pos + 3])
    pos += 4
    m.questions.add q
  m.answers = @[]
  for i in 0 ..< an:
    var a = Answer(name: "")
    if not decodeName(buf, pos, a.name): return false
    if pos > buf.len - 10: return false
    a.rtype = uw16(buf[pos], buf[pos + 1])
    discard uw16(buf[pos + 2], buf[pos + 3])   # class
    a.ttl = uw32(buf[pos + 4], buf[pos + 5], buf[pos + 6], buf[pos + 7])
    let rdlen = int(uw16(buf[pos + 8], buf[pos + 9]))
    pos += 10
    if pos + rdlen > buf.len: return false
    case a.rtype
    of RTypeA:
      if rdlen == 4:
        a.ip4 = ""
        a.ip4.addInt ord(buf[pos])
        for k in 1 .. 3:
          a.ip4.add '.'
          a.ip4.addInt ord(buf[pos + k])
    of RTypeCname, RTypePtr:
      var target = ""
      var q = pos
      if decodeName(buf, q, target) and q <= pos + rdlen:
        a.cname = target
    else:
      a.raw = ""
      for k in 0 ..< rdlen:
        a.raw.add buf[pos + k]
    pos += rdlen
    m.answers.add a
  # Authority/additional are not parsed: nothing after the answers is read.
  result = true

func isDots4(s: string): bool =
  ## True for a well-formed dotted quad of decimal octets — the one shape
  ## `/etc/hosts`, `/etc/resolv.conf` and this module's own answers may hold.
  if s.len == 0: return false
  var seg = 0       # digits seen in the current octet
  var dots = 0
  var val = 0
  for i in 0 ..< s.len:
    let c = s[i]
    if c in {'0'..'9'}:
      val = val * 10 + (ord(c) - ord('0'))
      if val > 255: return false
      inc seg
      if seg > 3: return false
    elif c == '.':
      if seg == 0: return false
      inc dots
      if dots > 3: return false
      seg = 0
      val = 0
    else:
      return false
  result = dots == 3 and seg > 0

# ------------------------------------------------------------------ client ---

type
  PendingQuery = object
    tx: Sender[Message]

  Resolver* = ref object
    hosts: StringTableRef           ## canonical name -> dotted quad. Never `nil`:
                                    ## every constructor makes the table, so no
                                    ## reader has to prove it is there.
    servers*: seq[string]           ## nameserver addresses, dotted quads
    sock: UdpSocket                 ## one socket shared by every query
    sockOpen: bool
    sockLock: Lock
    pendingLock: Lock
    pending: Table[uint16, PendingQuery]

func nextToken(s: string; i: var int): string =
  ## The next whitespace-delimited run of `s`, and the index past it. A line
  ## parser's only tokenizer; `#` starts a comment and is the caller's call.
  result = ""
  while i < s.len and (s[i] == ' ' or s[i] == '\t'):
    inc i
  let start = i
  while i < s.len and s[i] notin {' ', '\t', '\n', '\r'}:
    inc i
  for j in start ..< i:
    result.add s[j]

# ------------------------------------------------- the machine's own config ---
#
# Two questions every resolver asks its host before it asks anyone else: what
# names does this machine already know, and who does it ask about the rest.
# POSIX answers both with a file; Windows answers the first with a file at a
# different path and the second with an API, because it has no `resolv.conf`
# to read.

proc hostsFile(): string =
  ## Where the machine keeps its static name table. The format is the same
  ## everywhere — that is what the file is for — so only the path is split.
  when defined(windows):
    var root = getEnv("SystemRoot")
    if root.len == 0: root = "C:\\Windows"
    result = root & "\\System32\\drivers\\etc\\hosts"
  else:
    result = "/etc/hosts"

when defined(windows):
  # `GetNetworkParams` lives in iphlpapi, which MinGW does not put on the link
  # line by default — the same arrangement `ioring` makes for ws2_32.
  {.passL: "-liphlpapi".}

  type
    IpAddrString {.pure.} = object
      ## `IP_ADDR_STRING` (iptypes.h): a linked-list node whose payload is the
      ## address already formatted as a dotted quad, which is exactly the shape
      ## `Resolver.servers` holds — so there is nothing to parse.
      next: nil ptr IpAddrString
      ipAddress: array[16, char]
      ipMask: array[16, char]
      context: uint32

    FixedInfo {.pure.} = object
      ## `FIXED_INFO` (iptypes.h). Spelled out in full rather than reached into
      ## by a hard-coded offset: the buffers are MAX_HOSTNAME_LEN+4,
      ## MAX_DOMAIN_NAME_LEN+4 and MAX_SCOPE_ID_LEN+4, and letting the compiler
      ## lay the struct out is the only spelling that cannot drift.
      hostName: array[132, char]
      domainName: array[132, char]
      currentDnsServer: nil ptr IpAddrString
      dnsServerList: IpAddrString
      nodeType: uint32
      scopeId: array[260, char]
      enableRouting: uint32
      enableProxy: uint32
      enableDns: uint32

  const ErrorBufferOverflow = 111'u32

  proc getNetworkParams(fixedInfo: nil pointer; outBufLen: ptr uint32): uint32 {.
    stdcall, importc: "GetNetworkParams", dynlib: "iphlpapi.dll".}

  proc cstrField(a: array[16, char]): string =
    ## The NUL-terminated dotted quad out of a fixed-size C buffer.
    result = ""
    var i = 0
    while i < a.len and a[i] != '\0':
      result.add a[i]
      inc i

  proc readNameServers(r: var Resolver) =
    ## Windows' answer to `/etc/resolv.conf`: there is no such file, so the
    ## list comes from `GetNetworkParams`, which reports the resolvers the
    ## stack is actually configured with — DHCP-assigned ones included, which
    ## is most of them. A machine whose configuration cannot be read resolves
    ## nothing rather than resolving wrongly, the same answer the POSIX arm
    ## gives for a missing file.
    ##
    ## Not a ring read and not `.passive`: this asks the local TCP/IP stack
    ## for its own settings, which is a memory lookup and not I/O. Only the
    ## hosts file goes through the ring.
    r.servers = @[]
    var size = 0'u32
    if getNetworkParams(nil, addr size) != ErrorBufferOverflow: return
    if size == 0'u32: return
    var buf = newSeq[uint8](int(size))
    if getNetworkParams(addr buf[0], addr size) != 0'u32: return
    let fi = cast[ptr FixedInfo](addr buf[0])
    var node: nil ptr IpAddrString = addr fi.dnsServerList
    while node != nil:
      let cur = node
      let s = cstrField(cur.ipAddress)
      if isDots4(s): r.servers.add s
      node = cur.next

proc readHosts(t: StringTableRef; dl: Deadline) {.passive, raises.} =
  try:
    let f = readFile(hostsFile(), dl)
    var i = 0
    while i < f.len:
      var j = i
      while j < f.len and f[j] != '\n':
        inc j
      var k = i
      var ip = nextToken(f, k)
      if ip.len > 0 and ip[0] != '#' and isDots4(ip):
        var rest = k
        while rest < j:
          var name = nextToken(f, rest)
          if name.len == 0 or name[0] == '#': break
          t[canon(name)] = ip
      i = j + 1
  except ErrorCode:
    discard                       # a machine without the file resolves upstream

when not defined(windows):
  proc readNameServers(r: var Resolver; dl: Deadline) {.passive, raises.} =
    ## The `nameserver` lines of `/etc/resolv.conf`, in order.
    r.servers = @[]
    try:
      let f = readFile("/etc/resolv.conf", dl)
      var i = 0
      while i < f.len:
        var j = i
        while j < f.len and f[j] != '\n':
          inc j
        var k = i
        var kw = nextToken(f, k)
        if kw == "nameserver":
          var nsAddr = nextToken(f, k)
          if isDots4(nsAddr) and nsAddr[0] != '#':
            r.servers.add nsAddr
        i = j + 1
    except ErrorCode:
      discard

proc initResolver*(dl = never): Resolver {.passive, raises.} =
  ## `std/dns`'s client: the machine's own hosts table wins over the network,
  ## which is asked at the nameservers the machine is configured with — the
  ## `nameserver` lines of `/etc/resolv.conf` on POSIX, `GetNetworkParams` on
  ## Windows, which has no such file. Configuration that parses partially is
  ## used partially: a broken hosts file does not take the resolver down with
  ## it. The hosts file is read through the ring (`asyncio`), so construction
  ## is `{.passive.}` and bounded by `dl` like everything else here.
  result = Resolver(hosts: newStringTable(modeCaseInsensitive), servers: @[],
                    sock: UdpSocket(deadline: never,
                                    peer: PeerAddr(raw: Sockaddr_storage())),
                    sockOpen: false,
                    pending: initTable[uint16, PendingQuery]())
  initLock(result.sockLock)
  initLock(result.pendingLock)
  readHosts(result.hosts, dl)
  when defined(windows):
    readNameServers(result)
  else:
    readNameServers(result, dl)

proc getTx(r: Resolver; id: uint16; tx: var Sender[Message]): bool =
  ## The sender registered for `id`, if any. The table outlives a query: only
  ## the query itself removes its entry, so a late reply still finds the waiter
  ## it was meant for.
  withLock(r.pendingLock):
    result = r.pending.hasKey(id)
    if result:
      tx = r.pending.getOrDefault(id).tx

const
  IdCandidates = 16
    ## Random ids a query draws before it takes `pendingLock`. One is almost
    ## always free; the rest keep a busy table from forcing a CSPRNG call per
    ## retry while the lock is held.

proc claimId(r: Resolver; candidates: openArray[byte]; tx: Sender[Message];
             id: var uint16): bool =
  ## Registers `tx` under an id no query in flight holds, so a reply is
  ## routed to exactly one waiter and no query's `del` removes another's
  ## entry (#3131). The first free random candidate wins; only when every
  ## candidate is taken does it probe linearly from the first one. `false`
  ## when all 65536 ids are in flight.
  result = false
  withLock(r.pendingLock):
    if r.pending.len < 65536:
      var i = 0
      while i + 1 < candidates.len and not result:
        id = uint16(candidates[i]) shl 8 or uint16(candidates[i + 1])
        result = not r.pending.hasKey(id)
        i += 2
      if not result:
        id = uint16(candidates[0]) shl 8 or uint16(candidates[1])
        while r.pending.hasKey(id):
          id = id + 1'u16   # wraps: uint16 arithmetic is modular
        result = true
      r.pending[id] = PendingQuery(tx: tx)

proc receiverLoop(r: Resolver) {.passive.} =
  ## The long-lived half of a resolver: one socket, every waiter, routed by
  ## the DNS id the query drew. A datagram nobody waits for is dropped, which
  ## is what the old one-socket-per-query loop did with a mismatched id too.
  var peer = PeerAddr(raw: Sockaddr_storage())
  var buf = newSeq[char](512)
  while true:
    var n = 0
    try:
      n = recvFrom(r.sock, toMutOpenArray(buf, 0, buf.len - 1), peer, never)
    except ErrorCode:
      break
    var m = Message(id: 0'u16, flags: 0'u16)
    if not decodeMessage(toOpenArray(buf, 0, n - 1), m):
      continue
    var tx = Sender[Message]()
    if getTx(r, m.id, tx):
      try:
        discard tx.send(m)
      except ErrorCode:
        discard                  # the waiter is gone; drop the datagram

proc recvBounded(rx: Receiver[Message]; dest: var Message;
                 dl: Deadline): bool {.passive, raises.} =
  ## `channels.recv` parks without a deadline. Poll the query's one-record ring
  ## on the ring's own timer instead: a DNS answer is one round trip, and the
  ## one-millisecond tick is the same shape of wait `awaitFlagPassive` uses.
  ## `false` when `dl` passed with nothing in the inbox.
  result = false
  while true:
    if rx.tryRecv(dest): return true
    if dl != never and dl <= monoNow(): return false
    var res = 0
    let c = delay()
    discard submitTimeout(earlier(afterMs(1), dl), c, addr res)
    suspend()

proc query*(r: var Resolver; host: string; serverIdx: int; port: uint16;
            dl: Deadline): Message {.passive, raises.} =
  ## One question to `r.servers[serverIdx]`, `port`, and one datagram back,
  ## bounded by `dl`. `resolve` speaks port 53; the port parameter exists so a
  ## caller can aim a question at an in-process server on an ephemeral port.
  ## Parsed but uninterpreted — the caller applies `resolve`'s rules.
  ## Raises `TimeoutError` when `dl` arrives before a reply to this question,
  ## `NameNotFound` for NXDOMAIN, `IOError` when no random id can be drawn,
  ## `BusyError` when all 65536 ids are held by queries still in flight.
  ##
  ## The id is drawn from the OS CSPRNG, and a reply counts only if it echoes
  ## the id *and* the question: with a clock-derived id and nothing else
  ## checked, an off-path attacker can guess well enough to have a forged
  ## answer accepted. A datagram that fails either check is dropped and the
  ## wait for the real one goes on, so a forgery cannot even make the query
  ## fail early.
  ##
  ## The socket is the resolver's, opened on the first query and shared by
  ## every query that follows; a background task reads it and routes each
  ## reply to the waiter that drew its id. Two queries in flight never share
  ## an id: a drawn id that is taken is replaced by a free one.
  var ids = default(array[2 * IdCandidates, byte])
  if not urandom(ids): raise IOError
  let question = Question(name: canon(host), rtype: RTypeA, rclass: 1'u16)
  var wire: seq[char] = @[]
  var q = Message(id: 0'u16, flags: 0x0100'u16)   # RD
  q.questions.add question
  # `openUdp` suspends on ring ops, so it must not run under `sockLock`: a
  # second task on another worker would block that worker's thread on the
  # mutex while the holder is parked, and the pool can run out of threads to
  # resume it (#2868). Open outside the lock, publish under it; a task that
  # loses the race closes its socket again. Only the winner starts the
  # receiver, so the resolver still ends up with exactly one socket.
  var needOpen = false
  withLock(r.sockLock):
    needOpen = not r.sockOpen
  if needOpen:
    var s = openUdp(0, never)
    var won = false
    withLock(r.sockLock):
      if not r.sockOpen:
        r.sock = takeSock(s)
        r.sockOpen = true
        won = true
    if won:
      submit(delay(receiverLoop(r)))
    else:
      close(s)
  let (rx, tx) = channel[Message](1)
  if not claimId(r, ids, tx, q.id): raise BusyError
  encodeMessage(q, wire)
  try:
    sendTo(r.sock, wire, r.servers[serverIdx], port, dl)
  except ErrorCode:
    withLock(r.pendingLock):
      r.pending.del(q.id)
    raise
  var m = Message(id: 0'u16, flags: 0'u16)
  try:
    while true:
      var reply = Message(id: 0'u16, flags: 0'u16)
      if not recvBounded(rx, reply, dl):
        raise TimeoutError      # the budget ran out
      m = reply
      if m.id == q.id and (m.flags and 0x8000'u16) != 0 and
          m.questions.len == 1 and
          m.questions[0].rtype == question.rtype and
          m.questions[0].rclass == question.rclass and
          canon(m.questions[0].name) == question.name:
        break
    let rcode = m.flags and 0x000F'u16
    if rcode != 0:
      raise NameNotFound        # NXDOMAIN and every other refusal
    result = m
  finally:
    withLock(r.pendingLock):
      r.pending.del(q.id)

proc resolveOne(r: var Resolver; hostIn: string; serverIdx: int;
                dl: Deadline): string {.passive, raises.} =
  ## `resolve`'s per-server half: ask one nameserver, walk the one response —
  ## CNAME owners rewrite the name being looked for until a name is chased
  ## that has no further CNAME — and return the first A that owns it.
  result = ""
  let host = canon(hostIn)
  let m = query(r, host, serverIdx, 53, dl)
  var wanted = host
  for hop in 0 ..< m.answers.len:
    var chased = false
    for a in m.answers:
      if a.rtype == RTypeCname and canon(a.name) == wanted:
        wanted = canon(a.cname)
        chased = true
        break
    if not chased: break
  for a in m.answers:
    if a.rtype == RTypeA and canon(a.name) == wanted and a.ip4.len > 0:
      return a.ip4
  raise NameNotFound

func isLocalhost(host: string): bool =
  ## `localhost` and anything under it, the names RFC 6761 reserves: they
  ## resolve to loopback and are never put on the wire. A rule and not a table
  ## entry because it has to hold on a machine whose hosts file does not say
  ## so — which is every stock Windows install, where the two `localhost`
  ## lines ship commented out and the stack answers the name itself.
  if host == "localhost": return true
  const Suffix = ".localhost"
  result = host.len > Suffix.len and
           host[host.len - Suffix.len .. host.len - 1] == Suffix

proc resolve*(r: var Resolver; hostIn: string; dl = never): string {.passive, raises.} =
  ## The IPv4 dotted quad for `hostIn`: from the machine's hosts table when it
  ## is listed there, from the loopback rule when it is a `localhost` name,
  ## else from the first nameserver that answers. Follows CNAME chains inside
  ## the one response; raises `ValueError` for a name the resolver cannot look
  ## up at all, `TimeoutError` when the budget runs out, `NameNotFound` when
  ## the name is not known to the resolver or the zone it asked.
  let host = canon(hostIn)
  if host.len == 0:
    raise ValueError
  if r.hosts.hasKey(host):
    return r.hosts[host]
  if isLocalhost(host):
    # After the table, so an explicit mapping still wins, but before the wire:
    # RFC 6761 says these names never leave the machine.
    return "127.0.0.1"
  if r.servers.len == 0:
    raise ValueError            # no nameserver: this machine resolves nothing
  for serverIdx in 0 ..< r.servers.len:
    try:
      return resolveOne(r, host, serverIdx, dl)
    except ErrorCode as e:
      if e == NameNotFound:
        discard                  # ask the next nameserver the same question
      else:
        raise e
  raise NameNotFound

# ------------------------------------------------- default resolver (client) ---
#
# A lazily-initialised, process-wide `Resolver` so a caller that does not need
# a custom one can write `resolve("hostname")` and get an answer without
# wiring one up.  The first call reads `/etc/hosts` and `/etc/resolv.conf`
# and publishes the result under a lock; subsequent calls skip the lock entirely (double-checked
# locking with `atomicLoad`/`atomicStore` on the flag).

var
  gDefaultResolver = Resolver(hosts: newStringTable(modeCaseInsensitive),
                              servers: @[],
                              sock: UdpSocket(deadline: never,
                                              peer: PeerAddr(raw: Sockaddr_storage())),
                              sockOpen: false,
                              pending: initTable[uint16, PendingQuery]())
    ## An empty resolver until the first `defaultResolver` replaces it: the
    ## table is not-nil, so the global is born with one rather than with a
    ## hole every reader would have to prove away.
  gDefaultResolverLock: Lock
  gDefaultResolverInited: int     ## 0 = not yet, 1 = ready

initLock(gDefaultResolverLock)
initLock(gDefaultResolver.sockLock)
initLock(gDefaultResolver.pendingLock)

proc defaultResolver(dl: Deadline): Resolver {.passive, raises.} =
  ## The process-wide resolver, initialised on first use and published under
  ## a lock (the double-check keeps the lock off the common path). Returns a snapshot
  ## copy — a ref and a seq head — so the caller neither borrows the global
  ## nor holds the lock for the lookup that follows. `dl` bounds the initial
  ## `/etc/hosts`/`/etc/resolv.conf` read, which goes through the ring like
  ## the rest of this module.
  if atomicLoad(gDefaultResolverInited, moAcquire) == 0:
    # Build outside the lock: `initResolver` suspends on ring reads, and a
    # worker blocked on an OS mutex whose holder is parked can starve the pool
    # of the thread that would resume it (#2868). Concurrent first callers may
    # each read the configuration; the first to publish wins and the others
    # drop their copy, which has opened no socket yet.
    var fresh = initResolver(dl)
    withLock(gDefaultResolverLock):
      if atomicLoad(gDefaultResolverInited, moAcquire) == 0:
        {.cast(assumeSync).}: # written under `gDefaultResolverLock`
          gDefaultResolver = ensureMove(fresh)
        atomicStore(gDefaultResolverInited, 1, moRelease)
  {.cast(assumeSync).}: # published by the release-store above, never written again
    result = gDefaultResolver

proc resolve*(name: string; dl = never): string {.passive, raises.} =
  ## Resolve `name` using the process-wide default resolver. The first call
  ## reads `/etc/hosts` and `/etc/resolv.conf`; every subsequent call reuses
  ## the same table. Raises the same errors as the explicit `resolve` form.
  var snap = defaultResolver(dl)
  resolve(snap, name, dl)

# ------------------------------------------------------------------ server ---
#
# A request/response driver in the same shape as `httpserver`: the server owns
# the bound, unconnected socket; `next` hands each query to the caller as a
# `DnsRequest`; the handler reads `r.questions`, answers the ones it wants
# with `answer`, and `respond` sends the accumulated reply back to the address
# the query came from:
#
#   var s = newDnsServer(53)
#   var r = DnsRequest()
#   while s.next(r):
#     for q in r.questions:
#       q.answer(name = q.name, rtype = RTypeA, ttl = 30, data = "127.0.0.1")
#     r.respond()
#
# Like `accept`, `next` has no deadline *of its own*: a socket with nobody
# talking to it is idle, not stuck. It takes one — `dl`, default `never` — so
# a serve loop that must end (a test, a bounded listener, a drain) can say
# so; `false` is then "no query before `dl`", and `close` from the serve
# loop's own thread is the other way a parked `next` ends. A datagram that is
# not a query is dropped, not answered: answering noise is how DNS reflection
# attacks start.
#
# `DnsRequest` is declared once at loop scope and reused. `next` resets it;
# `respond` does not. It owns no descriptor — `respond` reaches the server's
# socket through a pointer, so the request must not outlive the server it was
# filled from.

type
  DnsQuestion* = object
    ## One question in a `DnsRequest`, and the handle by which answering works:
    ## `req` points back at the request being built, so `answer` accumulates
    ## into it no matter which question of the loop says the words.
    req: ptr DnsRequest
    name*: string            ## dotted, canonical-cased
    rtype*: uint16
    rclass*: uint16

  DnsRequest* = object
    sock: nil ptr UdpSocket  ## the server's socket, for `respond`; `nil` in a
                             ## `DnsRequest()` a serve loop has not filled yet
    id: uint16               ## the query's id; echoed in the reply
    flags: uint16            ## the query's header flags; RD is echoed
    rcode*: uint16           ## response code; 0 unless the handler refuses
    peer*: PeerAddr          ## who asked; `respond` answers there
    questions*: seq[DnsQuestion]
    answers: seq[Answer]     ## the reply being built by `answer` calls
    buf: array[512, char]    ## the datagram under construction

  DnsServer* = object
    sock: UdpSocket

proc newDnsServer*(port: uint16; deadline = never): DnsServer {.passive, raises.} =
  ## A bound, unconnected UDP socket able to answer questions. `port` of 0
  ## asks the kernel to pick one (`boundPort` unless the caller passes one).
  ## Passive, like `openUdp` it builds on: the socket, its flag and its bind
  ## go through the ring, so call this from a task, not a thread's top level.
  result = default(DnsServer)
  result.sock = openUdp(port, deadline)

proc boundPort*(s: var DnsServer): uint16 {.inline.} = boundPort(s.sock)

proc close*(s: var DnsServer) {.inline.} = close(s.sock)

proc next*(s: var DnsServer; r: var DnsRequest; dl = never): bool {.passive.} =
  ## The next query to arrive, decoded into `r` and ready to be answered.
  ## `false` once there will not be a next one, which is how a serve loop is
  ## told to stop:
  ##
  ##   while s.next(r):
  ##     ...
  ##     r.respond()
  ##
  ## Returns `false` when `dl` arrives with no query, or when the receive
  ## fails — the same answer `accept` gives a listener that stops serving.
  ## Never raises. A datagram that decodes to no question is dropped and the
  ## wait goes on.
  result = true
  while result:
    var peer = PeerAddr(raw: Sockaddr_storage())
    var n = 0
    try:
      n = recvFrom(s.sock, r.buf, peer, dl)
    except ErrorCode:
      return false
    r.sock = addr s.sock
    r.peer = peer
    r.questions = @[]
    r.answers = @[]
    r.rcode = 0
    var q = Message(id: 0'u16, flags: 0'u16)
    if not decodeMessage(toOpenArray(r.buf, 0, n - 1), q):
      continue                 # garbage is dropped, not answered
    if q.questions.len == 0:
      continue
    r.id = q.id
    r.flags = q.flags
    for theQ in q.questions:
      r.questions.add DnsQuestion(req: addr r, name: theQ.name,
                                  rtype: theQ.rtype, rclass: theQ.rclass)
    return true

proc answer*(q: DnsQuestion; name: string; rtype: uint16; ttl: uint32;
             data: string) =
  ## Append one answer record to the request `q` is part of. `data` is
  ## interpreted by `rtype`: a dotted quad for `RTypeA`, a dotted name for
  ## CNAME/PTR, rdata bytes verbatim for anything else — the three shapes a
  ## resolver reads back are the three this accepts.
  let req = q.req
  case rtype
  of RTypeA:
    assert isDots4(data), "dns: A rdata must be a dotted quad"
    req[].answers.add Answer(name: name, rtype: rtype, ttl: ttl, ip4: data)
  of RTypeCname, RTypePtr:
    req[].answers.add Answer(name: name, rtype: rtype, ttl: ttl, cname: data)
  else:
    req[].answers.add Answer(name: name, rtype: rtype, ttl: ttl, raw: data)

proc respond*(r: var DnsRequest; dl = never) {.passive, raises.} =
  ## Send the reply for `r` to whoever asked: every question echoed, every
  ## answer `answer` collected, the query's RD bit returned, `rcode` where a
  ## handler set it. Answers accumulate across the questions of one request,
  ## so the multi-A round-robin a resolver expects is `q.answer` twice in a
  ## row, not two procs for one shape.
  var resp = Message(id: r.id, flags: 0x8000'u16 or 0x0400'u16 or 0x0080'u16 or
                              (r.flags and 0x0100'u16) or
                              (r.rcode and 0x000F'u16))   # QR|AA|RA|RD|RCODE
  for q in r.questions:
    resp.questions.add Question(name: q.name, rtype: q.rtype, rclass: q.rclass)
  for a in r.answers:
    resp.answers.add a
  var outWire: seq[char] = @[]
  encodeMessage(resp, outWire)
  # Through a local: the prover follows a `let` across the branch, where a
  # field of a `var` parameter it will not.
  let sk = r.sock
  if sk != nil:
    sendTo(sk[], outWire, r.peer, budget(sk[], dl))
