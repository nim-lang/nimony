# Under `-d:nimMaxHeap=1 -d:nimHardenOutOfMem` (see `nimony.args`):
# 1. `readStr(s, length)` and `peekStr(s, length)` allocate exact capacity via
#    `newStringOfCap(length)` (no 1.5x growth overshoot), so a 700 KB read/peek
#    fits within the 1 MiB heap cap.
# 2. `readStr(s, 0, buf)` and `peekStr(s, 0, buf)` on a shared 700 KB string
#    clear `buf` to `""` rather than leaving the 7-byte OOM cookie.
# 3. When allocation is refused, `readStr` and `peekStr` raise `OutOfMemError`
#    without invoking `readDataImpl` / `peekDataImpl` (never handing the inline
#    OOM cookie's stack address as a writable destination buffer).
{.feature: "lenientnils".}
import std/[assertions, streams, syncio]

type
  ProbeStreamObj = object of StreamObj
    readCalls: int
    peekCalls: int
  ProbeStream = ref ProbeStreamObj

proc probeRead(s: Stream; buffer: pointer; bufLen: int): int
    {.nimcall, raises, tags: [ReadIOEffect].} =
  var ps = ProbeStream(s)
  inc ps.readCalls
  let p = cast[ptr UncheckedArray[char]](buffer)
  for i in 0 ..< bufLen:
    p[i] = char(ord('a') + (i mod 26))
  result = bufLen

proc probePeek(s: Stream; buffer: pointer; bufLen: int): int
    {.nimcall, raises, tags: [ReadIOEffect].} =
  var ps = ProbeStream(s)
  inc ps.peekCalls
  let p = cast[ptr UncheckedArray[char]](buffer)
  for i in 0 ..< bufLen:
    p[i] = char(ord('A') + (i mod 26))
  result = bufLen

proc main() {.raises.} =
  var ps = ProbeStream(readDataImpl: probeRead, peekDataImpl: probePeek)

  # 700 KB fits in the 1 MiB cap only with exact allocation (1.5x would be 1.05 MB).
  block:
    let big = ps.readStr(700_000)
    assert big.len == 700_000
    assert big[0] == 'a' and big[699_999] == char(ord('a') + (699_999 mod 26))
    assert not isOom(big)
  block:
    let bigPeek = ps.peekStr(700_000)
    assert bigPeek.len == 700_000
    assert bigPeek[0] == 'A' and bigPeek[699_999] == char(ord('A') + (699_999 mod 26))
    assert not isOom(bigPeek)
  echo "exact fit ok=true readCalls=", ps.readCalls, " peekCalls=", ps.peekCalls

  # Zero-length read/peek on a shared 700 KB string must leave `""`, never the OOM cookie.
  block:
    let big = newString(700_000)
    assert not isOom(big)
    var sharedRead = big
    ps.readStr(0, sharedRead)
    assert sharedRead.len == 0 and sharedRead == "" and not isOom(sharedRead)
    var sharedPeek = big
    ps.peekStr(0, sharedPeek)
    assert sharedPeek.len == 0 and sharedPeek == "" and not isOom(sharedPeek)
  echo "zero shared ok=true"

  ps.readCalls = 0
  ps.peekCalls = 0

  var r1, r2, r3, r4 = false
  try:
    discard ps.readStr(2_000_000)
  except ErrorCode as e:
    r1 = (e == OutOfMemError)

  try:
    discard ps.peekStr(2_000_000)
  except ErrorCode as e:
    r2 = (e == OutOfMemError)

  var buf1 = "seed"
  try:
    ps.readStr(2_000_000, buf1)
  except ErrorCode as e:
    r3 = (e == OutOfMemError)

  var buf2 = "seed"
  try:
    ps.peekStr(2_000_000, buf2)
  except ErrorCode as e:
    r4 = (e == OutOfMemError)

  echo "oom raised=", r1 and r2 and r3 and r4,
       " calls=", ps.readCalls + ps.peekCalls,
       " markers=", isOom(buf1) and isOom(buf2)

try:
  main()
except ErrorCode as e:
  echo "unexpected: ", e
