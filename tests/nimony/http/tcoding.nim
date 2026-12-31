# httpcoding's negotiation, without a socket: which coding an
# `Accept-Encoding` asks for, which media types are worth compressing, and
# what a message's `Content-Encoding` says it is in.

import std / [http/httpcoding, http/httpmsg, http/httpparse, compress/gzip,
              assertions, syncio]

proc show(ae: string) =
  echo "'", ae, "' -> ", chooseCoding(toOpenArray(ae, 0, ae.len - 1))

show "gzip, deflate, br"
show "deflate"
show "br, deflate;q=0.5, gzip;q=0.4"
show "gzip;q=0, *"
show "gzip;q=0, deflate;q=0"
show "*;q=0"
show "*"
show "identity"
show ""
show " GZIP ; Q=1.0 "
show "x-gzip"
show "gzip;q=0.000, deflate;q=0.001"

for ct in ["text/html", "text/html; charset=utf-8", "TEXT/CSS",
           "application/json", "application/ld+json", "image/svg+xml",
           "text/event-stream", "image/png", "application/octet-stream",
           "application/gzip", ""]:
  echo ct, " compressible=", isCompressible(toOpenArray(ct, 0, ct.len - 1))

let tags = newHttpTags()
for ce in ["gzip", "deflate", "identity", "x-gzip", "br", "gzip, br"]:
  var m = initHttpMsg(tags)
  let head = "HTTP/1.1 200 OK\r\nContent-Encoding: " & ce & "\r\n\r\n"
  assert parseResponseHead(toOpenArray(head, 0, head.len - 1), m) > 0
  echo "content-encoding ", ce, " -> ", codingOf(m)

proc testContentDecoder() {.raises.} =
  # Identity decoding uses default(Decoder) and bulk copy; verify empty, multi-piece,
  # bulk payload, and finish() without touching the gzip Decoder.
  block:
    var cd = initContentDecoder(ceIdentity, 16384)
    var dest = ""
    cd.add([], dest)
    let p1 = "hello "
    cd.add(toOpenArray(p1, 0, p1.len - 1), dest)
    var p2 = newString(5000)
    for i in 0 ..< p2.len: p2[i] = char(ord('a') + (i mod 26))
    cd.add(toOpenArray(p2, 0, p2.len - 1), dest)
    cd.finish()
    assert dest.len == p1.len + p2.len
    assert dest.substr(0, p1.len - 1) == p1
    assert dest[p1.len] == 'a' and dest[^1] == p2[^1]

  # Identity limit guards (negative limit, exact limit, over limit).
  block:
    var cd = initContentDecoder(ceIdentity, 5)
    var dest = ""
    let ok = "12345"
    cd.add(toOpenArray(ok, 0, ok.len - 1), dest)
    cd.finish()
    assert dest == "12345"

    var err = Success
    try:
      let extra = "6"
      cd.add(toOpenArray(extra, 0, extra.len - 1), dest)
    except ErrorCode as e:
      err = e
    assert err == ContentTooLong

    var neg = initContentDecoder(ceIdentity, -1)
    var empty = ""
    err = Success
    try:
      neg.add([], empty)
    except ErrorCode as e:
      err = e
    assert err == ContentTooLong

  # Gzip and Deflate (zlib + raw) round-trip and truncated-stream detection.
  let sample = "The quick brown fox jumps over the lazy dog! " &
               "The quick brown fox jumps over the lazy dog!"
  for (coding, fmt) in [(ceGzip, fmtGzip), (ceDeflate, fmtZlib), (ceDeflate, fmtRaw)]:
    let packed = compress(toOpenArray(sample, 0, sample.len - 1), fmt)
    var cd = initContentDecoder(coding, 1024)
    var dest = ""
    let mid = packed.len div 2
    cd.add(toOpenArray(packed, 0, mid - 1), dest)
    cd.add(toOpenArray(packed, mid, packed.len - 1), dest)
    cd.finish()
    assert dest == sample

    # Truncated stream must fail in finish().
    var trunc = initContentDecoder(coding, 1024)
    var part = ""
    trunc.add(toOpenArray(packed, 0, packed.len - 4), part)
    var err = Success
    try:
      trunc.finish()
    except ErrorCode as e:
      err = e
    assert err == SyntaxError

    # Output limit enforcement.
    var tight = initContentDecoder(coding, 10)
    var small = ""
    err = Success
    try:
      tight.add(toOpenArray(packed, 0, packed.len - 1), small)
    except ErrorCode as e:
      err = e
    assert err == ContentTooLong

try:
  testContentDecoder()
except ErrorCode:
  quit "tcoding: unexpected ErrorCode"
