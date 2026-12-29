# Under `-d:nimMaxHeap=1 -d:nimHardenOutOfMem` (see `nimony.args`), a 360 KB
# source string and a preallocated 360 KB `StringStream` fit within the 1 MiB
# heap budget because `Stream.write(string)` borrows `readRawData` directly
# instead of allocating a temporary NUL-terminated copy via `toCString`.
# Exceeding the remaining budget on a subsequent growth cleanly raises
# `OutOfMemError`.
import std/[assertions, streams, syncio]

const N = 360_000

proc main() {.raises.} =
  var src = newString(N)
  assert not isOom(src)
  for i in 0 ..< N:
    src[i] = char(ord('a') + (i mod 26))

  let ss = newStringStream()
  ss.data = newStringOfCap(N)
  assert not isOom(ss.data)
  ss.write(src)
  echo "fit ok=", ss.data.len == N and ss.data == src

  var raisedOom = false
  try:
    # Growing `ss.data` to 720 KB while `src` (360 KB) and old `ss.data`
    # (360 KB) are still live exceeds the 1 MiB cap.
    ss.write(src)
  except ErrorCode as e:
    raisedOom = (e == OutOfMemError)
  echo "oom raised=", raisedOom

try:
  main()
except ErrorCode as e:
  echo "unexpected: ", e
