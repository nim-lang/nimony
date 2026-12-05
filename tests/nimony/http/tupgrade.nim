# `HttpConnection.fd` before an upgrade, and `-1` after `takeStreams`.
#
# The fd is what an upgraded protocol needs to duplicate the descriptor for a
# second stream half or to shut the connection down from another lane. The
# test upgrades a real connection, answers with a raw HTTP response from the
# taken streams, and checks that the descriptor was valid before the hand-off.

import std / [httpserver, ioring, threadpool, atomics, assertions, streamio,
              syncio, strutils]

let tags = newHttpTags()

var gPort: int = 0
var listening: int = 0
var serverDone: int = 0
var clientDone: int = 0
var handlerDone: int = 0

proc awaitFlag(flag: var int; name: string) =
  const BudgetMs = 10_000
  let start = monoNow()
  while atomicLoad(flag, moAcquire) == 0:
    if millisUntil(monoNow(), start) > BudgetMs: break
  assert atomicLoad(flag, moAcquire) == 1, name & " never finished"
  atomicStore(flag, 0, moRelease)

proc handle(c: sink HttpConnection) {.passive.} =
  if not c.next(): return
  let before = c.fd
  assert before >= 0, "fd must be valid before takeStreams"
  var (r, w) = c.takeStreams()
  assert c.fd == -1, "fd must be -1 after takeStreams"
  try:
    w.write("HTTP/1.1 200 OK\r\nContent-Length: 2\r\nConnection: close\r\n\r\nok")
    w.flush()
    w.close()
    r.close()
  except ErrorCode:
    w.abort()
  atomicStore(handlerDone, 1, moRelease)

proc serverChain() {.passive.} =
  var s = try: listenHttp(0'u16, tags) except ErrorCode: quit "listen failed"
  gPort = int(boundPort(s.fd))
  atomicStore(listening, 1, moRelease)
  let c = s.accept()
  if not c.isClosed:
    submit(delay(handle(c)), -1)
  s.close()
  atomicStore(serverDone, 1, moRelease)

proc clientChain() {.passive.} =
  try:
    var (r, w) = connect("127.0.0.1:" & $gPort, nil, afterMs(5000))
    w.write("GET / HTTP/1.1\r\nHost: localhost\r\nConnection: upgrade\r\nUpgrade: websocket\r\n\r\n")
    w.flush()
    let resp = r.readAll()
    assert resp.contains("200 OK"), "unexpected response: " & resp
    assert resp.contains("ok"), "unexpected response: " & resp
    w.close()
    r.close()
  except ErrorCode as e:
    assert false, "client failed: " & $e
  atomicStore(clientDone, 1, moRelease)

proc main() =
  initIoRing()
  submit(delay(serverChain()), 0)
  let start = monoNow()
  while atomicLoad(listening, moAcquire) == 0:
    if millisUntil(monoNow(), start) > 5000: break
  assert atomicLoad(listening, moAcquire) == 1, "the listener never came up"
  submit(delay(clientChain()), 1)
  awaitFlag(clientDone, "client")
  awaitFlag(handlerDone, "handler")
  awaitFlag(serverDone, "server")

main()

{.feature: "assumeSync".}  # test program: globals shared freely
