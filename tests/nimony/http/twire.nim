# lib/std/http/httpwire — an HttpMsg back to wire bytes.

import std / [http/httpmsg, http/httpparse, http/httpwire, assertions, syncio]

let tags = newHttpTags()   # this test's own tag space
let hApiKey = registerHeader(tags, "x-api-key")   # the header this test indexes on

var wbuf = newString(4096)

proc render(m: var HttpMsg): string =
  ## Serialize and materialize — for the test only; the writer itself never
  ## builds a string.
  let need = headLen(m)
  let n = writeHead(wbuf, 0, m)
  assert n == need, "headLen said " & $need & " but writeHead wrote " & $n
  result = ""
  for k in 0..<n: result.add wbuf[k]

proc testResponse =
  var m = initHttpMsg(tags)
  m.startResponse(404)
  m.addHeader(hContentLength, 0)
  m.addHeader(hConnection, vClose)
  m.finish()
  assert render(m) ==
    "HTTP/1.1 404 Not Found\r\ncontent-length: 0\r\nconnection: close\r\n\r\n",
    render(m)

proc testRequest =
  var m = initHttpMsg(tags)
  m.startRequest(tag(mPost), "/submit", tag(tV10))
  m.addHeader(hHost, "example.com")
  m.addHeader(hContentLength, 1234)
  m.addHeader(hApiKey, "abc")
  m.addOtherHeader("X-Weird", "1")
  m.finish()
  assert render(m) ==
    "POST /submit HTTP/1.0\r\n" &
    "host: example.com\r\n" &
    "content-length: 1234\r\n" &
    "x-api-key: abc\r\n" &
    "X-Weird: 1\r\n\r\n", render(m)

proc testMultiValue =
  var m = initHttpMsg(tags)
  m.startResponse(200)
  m.addHeader(hAccept, ["text/html", "application/xhtml+xml", "*/*"])
  m.finish()
  assert render(m) ==
    "HTTP/1.1 200 OK\r\naccept: text/html, application/xhtml+xml, */*\r\n\r\n",
    render(m)

func testReasonPhrases =
  assert reasonPhrase(200) == "OK"
  assert reasonPhrase(404) == "Not Found"
  assert reasonPhrase(503) == "Service Unavailable"
  assert reasonPhrase(299) == "Successful", "unlisted codes get their class"
  assert reasonPhrase(499) == "Client Error"
  assert reasonPhrase(599) == "Server Error"

var ibuf = newString(32)

proc rendered(x: int): string =
  let n = writeInt(ibuf, 0, x)
  assert n > 0
  result = ""
  for k in 0..<n: result.add ibuf[k]

proc testInt =
  var b = newString(32)
  assert rendered(0) == "0"
  assert rendered(7) == "7"
  assert rendered(10) == "10"
  assert rendered(1234) == "1234"
  assert rendered(high(int)) == $high(int)
  assert digitCount(0) == 1
  assert digitCount(9) == 1
  assert digitCount(10) == 2
  assert digitCount(999) == 3
  assert writeInt(b, 0, -1) == WriteFull, "nothing in a head is signed"

proc testTooSmall =
  # Every buffer shorter than the head must be refused, and refused cleanly:
  # the answer is WriteFull, never a partial index the caller would trust.
  var m = initHttpMsg(tags)
  m.startResponse(200)
  m.addHeader(hContentLength, 5)
  m.finish()
  let need = headLen(m)
  for n in 0..<need:
    var small = newString(n)
    assert writeHead(small, 0, m) == WriteFull,
           "fits in " & $n & " but needs " & $need
  var exact = newString(need)
  assert writeHead(exact, 0, m) == need

proc testOffset =
  # Writing at a non-zero offset must not disturb what is already there.
  var m = initHttpMsg(tags)
  m.startResponse(204)
  m.finish()
  var b = newString(256)
  b[0] = 'X'
  b[1] = 'Y'
  let n = writeHead(b, 2, m)
  assert n == 2 + headLen(m)
  assert b[0] == 'X' and b[1] == 'Y'
  assert b[2] == 'H'

proc testRoundTrip =
  # Parse, serialize, parse again: the second parse must see exactly what the
  # first one did, and the second serialization must be byte-identical to the
  # first. That is the property that says the tree lost nothing.
  let wire = "POST /a/b?c=d HTTP/1.1\r\n" &
             "Host: example.com\r\n" &
             "Content-Length: 42\r\n" &
             "Connection: keep-alive\r\n" &
             "Content-Encoding: gzip\r\n" &
             "X-API-Key: t-1\r\n" &
             "X-Unregistered: raw\r\n\r\n"
  var m1 = initHttpMsg(tags)
  assert parseRequestHead(toOpenArray(wire, 0, wire.len - 1), m1) == wire.len
  let once = render(m1)

  var m2 = initHttpMsg(tags)
  let n = parseRequestHead(toOpenArray(once, 0, once.len - 1), m2)
  assert n == once.len, "re-parsing our own output: " & $n & " of " & $once.len
  let twice = render(m2)
  assert once == twice, "not idempotent:\n" & once & "---\n" & twice

  # …and the second message says the same things as the first.
  assert m2.methodOf == m1.methodOf
  assert m2.target == "/a/b?c=d"
  assert m2.contentLength == 42
  assert m2.getTag(hConnection) == tag(vKeepAlive)
  assert m2.getTag(hContentEncoding) == tag(vGzip)
  assert m2.getStr(hApiKey) == "t-1"
  var others = ""
  for k, v in m2.otherHeaders: others.add k & "=" & v & ";"
  assert others == "X-Unregistered=raw;", others

proc testRecycle =
  var m = initHttpMsg(tags)
  for i in 0..<50:
    m.reset()
    m.startResponse(200 + (i mod 3))
    m.addHeader(hContentLength, i)
    m.finish()
    let s = render(m)
    assert s.len == headLen(m)

proc testInjection =
  # A CR/LF/CTL in a value (or a bad `xhdr` name, or a request target with
  # whitespace) would let whoever chose it write headers of their own; such a
  # head has no length (`headLen == -1`) and direct `writeHead*` calls must
  # reject it with `WriteBad` — never `WriteFull` (which would trap a
  # grow-on-WriteFull retry loop).
  var tiny = newString(4)
  var empty = newString(0)
  for (name, value) in [("X-Ok", "a\r\nSet-Cookie: x=1"), ("X-Ok", "a\nb"),
                        ("X-Ok", "a\0b"), ("X-Ok", "a\x0bb"), ("X-Ok", "a\x0cb"),
                        ("X-Ok", "a\x7fb"), ("X-Bad\r\nX-Evil", "1"),
                        ("X Bad", "1"), ("", "1")]:
    var m = initHttpMsg(tags)
    m.startResponse(200)
    m.addOtherHeader(name, value)
    m.finish()
    assert headLen(m) == -1, name & ": " & value
    assert writeHead(wbuf, 0, m) == WriteBad, name & ": " & value
    assert writeResponseHead(wbuf, 0, m) == WriteBad, name & ": " & value
    assert writeHead(tiny, 0, m) == WriteBad, "tiny buffer must report WriteBad"
    assert writeHead(empty, 0, m) == WriteBad, "empty buffer must report WriteBad"
  block:
    var m = initHttpMsg(tags)
    m.startResponse(302)
    m.addHeader(hLocation, "/next\r\n\r\n<html>")
    m.finish()
    assert headLen(m) == -1
    assert writeHead(wbuf, 0, m) == WriteBad
    assert writeResponseHead(wbuf, 0, m) == WriteBad
    assert writeHead(tiny, 0, m) == WriteBad
  block:
    # Negative integer header values must fail both `headLen` and `writeHead`.
    var m = initHttpMsg(tags)
    m.startResponse(200)
    m.addHeader(hContentLength, -1)
    m.finish()
    assert headLen(m) == -1
    assert writeHead(wbuf, 0, m) == WriteBad
    assert writeHead(tiny, 0, m) == WriteBad
  for target in ["/a b", "/a\r\nHost: evil", "/\t", "/\x7f", ""]:
    var m = initHttpMsg(tags)
    m.startRequest(tag(mGet), target)
    m.finish()
    assert headLen(m) == -1, target
    assert writeHead(wbuf, 0, m) == WriteBad, target
    assert writeRequestHead(wbuf, 0, m) == WriteBad, target
    assert writeHead(tiny, 0, m) == WriteBad, target
  block:
    # Empty/unbuilt message and mismatched head writers return WriteBad.
    var unbuilt = initHttpMsg(tags)
    assert writeHead(wbuf, 0, unbuilt) == WriteBad
    var req = initHttpMsg(tags)
    req.startRequest(tag(mGet), "/")
    req.finish()
    assert writeResponseHead(wbuf, 0, req) == WriteBad
    var res = initHttpMsg(tags)
    res.startResponse(200)
    res.finish()
    assert writeRequestHead(wbuf, 0, res) == WriteBad
  block:
    # Negative cursor pass-through: primitives must preserve `WriteBad` instead
    # of turning it into `WriteFull`.
    assert writeByte(wbuf, WriteBad, 'x') == WriteBad
    assert writeBytes(wbuf, WriteBad, "abc") == WriteBad
    assert writeCrLf(wbuf, WriteBad) == WriteBad
    assert writeInt(wbuf, WriteBad, 42) == WriteBad
    assert writeInt(wbuf, WriteBad, -1) == WriteBad
    assert writeChunkHeader(wbuf, WriteBad, 5) == WriteBad
    assert writeChunkHeader(wbuf, WriteBad, -1) == WriteBad
    var ok = initHttpMsg(tags)
    ok.startResponse(200)
    ok.finish()
    assert writeHead(wbuf, WriteBad, ok) == WriteBad
  block:
    # Grow-on-WriteFull loop terminates cleanly on a malformed head.
    var m = initHttpMsg(tags)
    m.startResponse(200)
    m.addHeader(hLocation, "/ok\r\nSet-Cookie: pwn=1")
    m.finish()
    var buf = newString(8)
    var steps = 0
    var n = 0
    while true:
      inc steps
      n = writeHead(buf, 0, m)
      if n != WriteFull: break
      buf.setLen(buf.len * 2)
      assert steps < 8, "grow loop must not spin on malformed head"
    assert n == WriteBad and steps == 1
  block:
    # Multi-header: first valid header overflows a small buffer, later header
    # is malformed — must still return WriteBad rather than WriteFull.
    var m = initHttpMsg(tags)
    m.startResponse(200)
    m.addHeader(hServer, "long-enough-to-overflow-small-buffer")
    m.addHeader(hLocation, "/ok\r\nX-Evil: 1")
    m.finish()
    var small = newString(24)
    assert headLen(m) == -1
    assert writeHead(small, 0, m) == WriteBad
  block:
    # Multi-value header where a later value contains CR/LF.
    var m = initHttpMsg(tags)
    m.startResponse(200)
    m.addHeader(hAccept, ["text/html", "bad\r\nX-Evil: 1"])
    m.finish()
    assert headLen(m) == -1
    assert writeHead(wbuf, 0, m) == WriteBad
    assert writeHead(tiny, 0, m) == WriteBad
  block:
    # Empty `(xhdr)` node (0 children) must return -1 / WriteBad safely.
    var m = initHttpMsg(tags)
    m.startResponse(200)
    var emptyVals: seq[string] = @[]
    m.addHeader(tag(tXhdr), emptyVals)
    m.finish()
    assert headLen(m) == -1
    assert writeHead(wbuf, 0, m) == WriteBad
  block:
    # Out-of-range TagId (header name or tag value) must not read OOB.
    let bogus = TagId(uint32(tags.pool.tags.len + 10))
    var m1 = initHttpMsg(tags)
    m1.startResponse(200)
    m1.addHeader(bogus, "v")
    m1.finish()
    assert headLen(m1) == -1
    assert writeHead(wbuf, 0, m1) == WriteBad
    var m2 = initHttpMsg(tags)
    m2.startResponse(200)
    m2.addHeader(tag(hConnection), bogus)
    m2.finish()
    assert headLen(m2) == -1
    assert writeHead(wbuf, 0, m2) == WriteBad
  block:
    var m = initHttpMsg(tags)
    m.startResponse(200)
    m.addOtherHeader("X-Fine", "tab\tand: colon")
    m.finish()
    assert headLen(m) > 0
    assert writeHead(wbuf, 0, m) == headLen(m)

proc testWriteBytesAndChunk =
  # Inline destination (SSO prefix cache + short string).
  var shortBuf = "________"
  assert writeBytes(shortBuf, 0, "abc") == 3
  assert shortBuf == "abc_____"
  assert writeBytes(shortBuf, 3, "defgh") == 8
  assert shortBuf == "abcdefgh"
  assert writeBytes(shortBuf, 8, "") == 8
  assert writeBytes(shortBuf, 8, "x") == WriteFull
  assert writeBytes(shortBuf, -1, "a") == WriteFull
  assert writeBytes(shortBuf, 9, "") == WriteFull

  # Heap destination: writes touching prefix cache (i < 7) and past it (i >= 7).
  var heapBuf = newString(64)
  for k in 0 ..< heapBuf.len: heapBuf[k] = '.'
  assert writeBytes(heapBuf, 2, "HEAD") == 6
  assert heapBuf.substr(0, 7) == "..HEAD.."
  assert writeBytes(heapBuf, 10, "payload-data") == 22
  assert heapBuf.substr(9, 22) == ".payload-data."
  assert writeBytes(heapBuf, 60, "12345") == WriteFull
  assert heapBuf.substr(60, 63) == "...."

  # writeChunk with empty, short, and multi-KiB payloads.
  var cbuf = newString(32)
  assert writeChunk(cbuf, 0, "") == 5
  assert cbuf.substr(0, 4) == "0\r\n\r\n"
  let msg = "hello world"
  let cn = writeChunk(cbuf, 0, toOpenArray(msg, 0, msg.len - 1))
  assert cn == msg.len + chunkOverhead(msg.len)
  assert cbuf.substr(0, cn - 1) == "b\r\nhello world\r\n"

  var big = newString(5000)
  for k in 0 ..< big.len: big[k] = char(ord('a') + (k mod 26))
  let need = big.len + chunkOverhead(big.len)
  var tooSmall = newString(need - 1)
  assert writeChunk(tooSmall, 0, toOpenArray(big, 0, big.len - 1)) == WriteFull
  var exact = newString(need)
  let bn = writeChunk(exact, 0, toOpenArray(big, 0, big.len - 1))
  assert bn == need
  assert exact.substr(0, 5) == "1388\r\n"
  assert exact.substr(6, 6 + big.len - 1) == big
  assert exact.substr(bn - 2, bn - 1) == "\r\n"

testResponse()
testRequest()
testMultiValue()
testReasonPhrases()
testInt()
testTooSmall()
testOffset()
testRoundTrip()
testRecycle()
testInjection()
testWriteBytesAndChunk()

func ctfeWireCheck(): (string, string, int) =
  var ssoBuf = "____________"
  let p1 = writeBytes(ssoBuf, 2, "hello")
  var longBuf = newString(64)
  for k in 0 ..< longBuf.len: longBuf[k] = '.'
  let payload = "payload_longer_than_sso_threshold_1234567890"
  let p2 = writeChunk(longBuf, 0, toOpenArray(payload, 0, payload.len - 1))
  let overflow = writeBytes(ssoBuf, 10, "too_long")
  result = (ssoBuf.substr(0, p1 - 1), longBuf.substr(0, p2 - 1), overflow)

const CtfeWireRes = ctfeWireCheck()

when CtfeWireRes[0] == "__hello" and
     CtfeWireRes[1] == "2c\r\npayload_longer_than_sso_threshold_1234567890\r\n" and
     CtfeWireRes[2] == WriteFull:
  const CtfeWireOk = true
else:
  const CtfeWireOk = false

assert CtfeWireOk
echo "httpwire: ok"

{.feature: "assumeSync".}  # test program: globals shared freely
