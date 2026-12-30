{.feature: "lenientnils".}
import std/[assertions, files, os, paths, streams, syncio]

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
  discard tryRemoveFile(path(tmpPath))

  let expected = part1 & part2 & "\n" & part3
  assert got.len == expected.len
  assert got == expected

proc main() {.raises.} =
  testTiersAndEmbeddedNuls()
  testBorrowAndZeroAlloc()
  testSelfWriteAndMutationSafety()
  testFileStreamRoundTrip()
  echo "streams: OK"

try:
  main()
except ErrorCode as e:
  echo "streams FAILED: ", e
