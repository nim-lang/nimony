{.feature: "lenientnils".}
import std/[assertions, files, hashes, os, paths, streams, syncio]

type
  StringBox = ref object
    val: string

  ProbeStreamObj = object of StreamObj
    calls: int
    baseMem: int
    grewHeap: bool
    expectedPtr: nil pointer
    ptrMatched: bool
    captured: string
    mutateTarget: nil StringBox
    readReturn: int
    raiseOnRead: bool
  ProbeStream = ref ProbeStreamObj

proc probeWriteData(s: Stream; buffer: pointer; bufLen: int)
    {.nimcall, raises, tags: [WriteIOEffect].} =
  var ps = ProbeStream(s)
  inc ps.calls
  if getOccupiedMem() > ps.baseMem:
    ps.grewHeap = true
  if ps.expectedPtr != nil and buffer == ps.expectedPtr:
    ps.ptrMatched = true
  let mt = ps.mutateTarget
  if mt != nil:
    # Mutate and drop the external owner before reading `buffer` to verify
    # `Stream.write(string)` keeps its own snapshot alive for the whole call.
    mt.val = "overwritten"
  if bufLen > 0:
    let oldLen = ps.captured.len
    let dest = beginStore(ps.captured, oldLen + bufLen, oldLen)
    if dest == nil: raise OutOfMemError
    copyMem(dest, buffer, bufLen)
    endStore(ps.captured, oldLen)

func makePattern(n: int; withNuls = false): string =
  result = newString(n)
  for i in 0 ..< n:
    if withNuls and (i mod 7 == 3):
      result[i] = '\0'
    else:
      result[i] = char(ord('a') + (i mod 26))

proc testTiersAndEmbeddedNuls() {.raises.} =
  # Empty string must not invoke writeDataImpl at all.
  var ps = ProbeStream(writeDataImpl: probeWriteData, captured: "")
  ps.write("")
  assert ps.calls == 0
  assert ps.captured.len == 0

  # Cover all SSO / long tiers: 1, 7 (short max on 64-bit), 8, 13,
  # 14 (medium PayloadSize boundary), 15 (first long), 64, 4096.
  let sizes = [1, 6, 7, 8, 13, 14, 15, 64, 4096]
  let ss = newStringStream()
  var expected = ""
  for sz in sizes:
    let plain = makePattern(sz, withNuls = false)
    let nulled = makePattern(sz, withNuls = true)
    ss.write(plain)
    ss.write(nulled)
    expected.add plain
    expected.add nulled
  let staticWithNul = "static\0literal\0with\0embedded\0nuls!"
  ss.write(staticWithNul)
  expected.add staticWithNul
  assert ss.data.len == expected.len
  assert ss.data == expected

proc testBorrowAndZeroAlloc() {.raises.} =
  # Static long literal (>= 15 bytes): borrowed directly from static storage,
  # zero heap growth.
  let lit = "0123456789abcdef0123456789abcdef"
  var psLit = ProbeStream(
    writeDataImpl: probeWriteData,
    expectedPtr: cast[pointer](readRawData(lit)),
    captured: ""
  )
  psLit.baseMem = getOccupiedMem()
  psLit.write(lit)
  assert psLit.calls == 1
  assert psLit.ptrMatched
  assert not psLit.grewHeap
  assert psLit.captured == lit

  # 14-byte medium SSO boundary string: inline copy on stack, zero heap growth.
  let med14 = makePattern(14)
  var psMed = ProbeStream(writeDataImpl: probeWriteData, captured: "")
  psMed.baseMem = getOccupiedMem()
  psMed.write(med14)
  assert psMed.calls == 1
  assert not psMed.grewHeap
  assert psMed.captured == med14

  # Heap string (unique and COW-shared): borrowed in-place without cloning.
  let heapUnique = makePattern(4096)
  var psUnique = ProbeStream(
    writeDataImpl: probeWriteData,
    expectedPtr: cast[pointer](readRawData(heapUnique)),
    captured: ""
  )
  psUnique.baseMem = getOccupiedMem()
  psUnique.write(heapUnique)
  assert psUnique.calls == 1
  assert psUnique.ptrMatched
  assert not psUnique.grewHeap
  assert psUnique.captured == heapUnique

  let heapShared = heapUnique
  var psShared = ProbeStream(
    writeDataImpl: probeWriteData,
    expectedPtr: cast[pointer](readRawData(heapShared)),
    captured: ""
  )
  psShared.baseMem = getOccupiedMem()
  psShared.write(heapShared)
  assert psShared.calls == 1
  assert psShared.ptrMatched
  assert not psShared.grewHeap
  assert psShared.captured == heapUnique

proc testSelfWriteAndMutationSafety() {.raises.} =
  # Issue #3638 example: short -> medium self-append.
  let s1 = newStringStream()
  s1.write("Hello")
  s1.write(s1.data)
  assert s1.data == "HelloHello"

  # Medium (14B) -> heap (28B) -> heap realloc (56B) self-append.
  let s2 = newStringStream()
  s2.write("0123456789abcd")
  s2.write(s2.data)
  assert s2.data == "0123456789abcd0123456789abcd"
  s2.write(s2.data)
  assert s2.data.len == 56
  assert s2.data == "0123456789abcd0123456789abcd0123456789abcd0123456789abcd"

  # Overlapping in-place offset self-write on inline SSO string.
  let s3 = newStringStream()
  s3.write("Hello")
  s3.setPosition(2)
  s3.write(s3.data)
  assert s3.data == "HeHello"

  # Overlapping in-place offset self-write on unique heap string with spare
  # capacity: without the local snapshot `var y = x`, `beginStore` would keep
  # the same buffer and `copyMem` would overlap `[0..<20]` with `[5..<25]`.
  var prealloc = newStringOfCap(128)
  prealloc.add("0123456789abcdefghij")
  let s4 = newStringStream(move prealloc)
  s4.setPosition(5)
  s4.write(s4.data)
  assert s4.data == "012340123456789abcdefghij"

  # Custom stream callback mutating the external string variable mid-write.
  let holder = StringBox(val: makePattern(128))
  let expected = holder.val
  var psMut = ProbeStream(
    writeDataImpl: probeWriteData,
    mutateTarget: holder,
    captured: ""
  )
  psMut.write(holder.val)
  assert holder.val == "overwritten"
  assert psMut.captured == expected

proc probeReadData(s: Stream; buffer: pointer; bufLen: int): int
    {.nimcall, raises, tags: [ReadIOEffect].} =
  var ps = ProbeStream(s)
  inc ps.calls
  if ps.raiseOnRead:
    if bufLen > 0:
      cast[ptr UncheckedArray[char]](buffer)[0] = 'X'
    raise IOError
  let n = if ps.readReturn < 0: 0
          elif ps.readReturn > bufLen: bufLen
          else: ps.readReturn
  if n > 0:
    let p = cast[ptr UncheckedArray[char]](buffer)
    for i in 0 ..< n:
      p[i] = char(ord('a') + (i mod 26))
  result = ps.readReturn

proc checkStrEq(got, expected: string) =
  assert got.len == expected.len
  assert got == expected
  assert cmp(got, expected) == 0
  assert hash(got) == hash(expected)

proc testReadAndPeekStr() {.raises.} =
  # Cover all SSO / long tiers, both plain and with embedded NULs.
  let sizes = [0, 1, 6, 7, 8, 13, 14, 15, 20, 64, 4096]
  for withNuls in [false, true]:
    for sz in sizes:
      let expected = makePattern(sz, withNuls = withNuls)
      let ss = newStringStream(expected)
      let peeked = ss.peekStr(sz)
      checkStrEq(peeked, expected)
      assert ss.getPosition() == 0
      let got = ss.readStr(sz)
      checkStrEq(got, expected)
      assert ss.getPosition() == sz

      # Also test var-string overloads starting from empty string.
      ss.setPosition(0)
      var pbuf = ""
      ss.peekStr(sz, pbuf)
      checkStrEq(pbuf, expected)
      var rbuf = ""
      ss.readStr(sz, rbuf)
      checkStrEq(rbuf, expected)

  # Reusing an existing long var string with a different 7-byte prefix (same
  # length, full read — previously left the inline prefix stale).
  var reused = "AAAAAAA_old_long_string_payload"
  let expectedNew = "BBBBBBB_new_long_string_payload"
  let ss2 = newStringStream(expectedNew)
  ss2.peekStr(reused.len, reused)
  checkStrEq(reused, expectedNew)
  reused = "CCCCCCC_old_long_string_payload"
  ss2.readStr(reused.len, reused)
  checkStrEq(reused, expectedNew)

  # COW detachment: reusing a static or shared heap string must not mutate
  # the original owner.
  let sharedOrig = makePattern(32)
  var sharedDst = sharedOrig
  let replacement = makePattern(32, withNuls = true)
  let ssCow = newStringStream(replacement)
  ssCow.readStr(32, sharedDst)
  checkStrEq(sharedDst, replacement)
  checkStrEq(sharedOrig, makePattern(32))

  # Reusing one buffer across shrinking/growing tiers and preallocated cap.
  var buf = newStringOfCap(64)
  for sz in [3, 7, 10, 14, 15, 32, 5, 0, 20]:
    let exp = makePattern(sz)
    let st = newStringStream(exp)
    st.peekStr(sz, buf)
    checkStrEq(buf, exp)
    st.readStr(sz, buf)
    checkStrEq(buf, exp)

  # Short reads near EOF across inline and heap tiers (verifies SWAR pad &
  # prefix sync without over-reading).
  for avail in [0, 3, 7, 10, 15]:
    let exp = makePattern(avail)
    let st = newStringStream(exp)
    checkStrEq(st.peekStr(32), exp)
    checkStrEq(st.readStr(32), exp)
    st.setPosition(0)
    var shortBuf = "ZZZZZZZ_stale_prefix_data"
    st.readStr(32, shortBuf)
    checkStrEq(shortBuf, exp)
    if avail <= 10:
      st.setPosition(0)
      var inlineBuf = "0123456789"
      st.readStr(10, inlineBuf)
      checkStrEq(inlineBuf, exp)

  # length <= 0 must clear `str` and skip readDataImpl / peekDataImpl.
  var psZero = ProbeStream(readDataImpl: probeReadData, peekDataImpl: probeReadData)
  assert psZero.readStr(0) == ""
  assert psZero.readStr(-5) == ""
  assert psZero.peekStr(0) == ""
  assert psZero.peekStr(-5) == ""
  var nonEmpty = "0123456789abcdefghij"
  psZero.readStr(0, nonEmpty)
  checkStrEq(nonEmpty, "")
  nonEmpty = "0123456789abcdefghij"
  psZero.peekStr(-3, nonEmpty)
  checkStrEq(nonEmpty, "")
  assert psZero.calls == 0

  # Out-of-range return values from custom readDataImpl / peekDataImpl are clamped.
  var psNeg = ProbeStream(readDataImpl: probeReadData, peekDataImpl: probeReadData,
                          readReturn: -10)
  var clamped = "initial_long_string_value"
  psNeg.readStr(20, clamped)
  checkStrEq(clamped, "")
  clamped = "initial_long_string_value"
  psNeg.peekStr(20, clamped)
  checkStrEq(clamped, "")
  var psOver = ProbeStream(readDataImpl: probeReadData, peekDataImpl: probeReadData,
                           readReturn: 50)
  psOver.readStr(20, clamped)
  checkStrEq(clamped, makePattern(20))
  clamped = "initial_long_string_value"
  psOver.peekStr(20, clamped)
  checkStrEq(clamped, makePattern(20))

  # Exception inside readDataImpl / peekDataImpl leaves `var str` empty and valid.
  var psErr = ProbeStream(readDataImpl: probeReadData, peekDataImpl: probeReadData,
                          raiseOnRead: true)
  var errBuf = "AAAAAAA_before_io_error"
  var caught = false
  try:
    psErr.readStr(32, errBuf)
  except ErrorCode as e:
    caught = (e == IOError)
  assert caught
  checkStrEq(errBuf, "")

  errBuf = "BBBBBBB_before_peek_error"
  caught = false
  try:
    psErr.peekStr(32, errBuf)
  except ErrorCode as e:
    caught = (e == IOError)
  assert caught
  checkStrEq(errBuf, "")

proc testFileStreamRoundTrip() {.raises.} =
  let tmpPath = getTempDir() / "nimony_tstreams_roundtrip.bin"
  let fsOut = openFileStream(tmpPath, fmWrite)
  let part1 = "header-14bytes"
  let part2 = "bin\0payload\0with\0zeros"
  let part3 = makePattern(1024, withNuls = true)
  fsOut.write("")
  fsOut.write(part1)
  fsOut.writeLine(part2)
  fsOut.write(part3)
  fsOut.flush()
  fsOut.close()

  let fsIn = openFileStream(tmpPath, fmRead)
  let got = fsIn.readAll()
  fsIn.close()

  let expected = part1 & part2 & "\n" & part3
  checkStrEq(got, expected)

  let fsIn2 = openFileStream(tmpPath, fmRead)
  checkStrEq(fsIn2.peekStr(part1.len), part1)
  checkStrEq(fsIn2.readStr(part1.len), part1)
  let rest = part2 & "\n" & part3
  checkStrEq(fsIn2.peekStr(rest.len), rest)
  checkStrEq(fsIn2.readStr(rest.len + 64), rest)
  fsIn2.close()
  discard tryRemoveFile(path(tmpPath))

proc main() {.raises.} =
  testTiersAndEmbeddedNuls()
  testBorrowAndZeroAlloc()
  testSelfWriteAndMutationSafety()
  testReadAndPeekStr()
  testFileStreamRoundTrip()
  echo "streams: OK"

try:
  main()
except ErrorCode as e:
  echo "streams FAILED: ", e
