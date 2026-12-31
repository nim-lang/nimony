# Copy loops that shoggoth's `memidioms` pass turns into a `Memcpy` intrinsic
# (#2350).
# Two local arrays cannot overlap, so their loop is replaced. Two pointers
# can, and then the forward element loop is NOT a memcpy: copying a range one
# element up repeats the first element. Those choose between the copy and the
# loop with a runtime disjointness test; both directions of overlap are
# exercised here.

import std / syncio

proc show(a: openArray[int32]): string =
  result = ""
  for x in a: result.add $int(x) & " "

proc localArrays(): string =
  var src = default(array[12, int32])
  for i in 0 ..< src.len: src[i] = int32(i * 3)
  var dst = default(array[12, int32])
  for i in 2 ..< 9: dst[i] = src[i]
  result = show(dst)

proc ptrCopy(d, s: ptr UncheckedArray[int32]; lo, hi: int) =
  var i = lo
  while i < hi:
    d[i] = s[i]
    inc i

func seqCopy(dst: var seq[int32]; src: seq[int32]) =
  for i in 0 ..< src.len: dst[i] = src[i]

echo localArrays()

var a = default(array[10, int32])
for i in 0 ..< a.len: a[i] = int32(i + 1)
var b = default(array[10, int32])
ptrCopy(cast[ptr UncheckedArray[int32]](addr b[0]),
        cast[ptr UncheckedArray[int32]](addr a[0]), 1, 9)
echo "disjoint: ", show(b)

# overlap, destination ABOVE the source: the loop smears a[0]
ptrCopy(cast[ptr UncheckedArray[int32]](addr a[1]),
        cast[ptr UncheckedArray[int32]](addr a[0]), 0, 6)
echo "up: ", show(a)

for i in 0 ..< a.len: a[i] = int32(i + 1)
# overlap, destination BELOW the source: an ordinary shift down
ptrCopy(cast[ptr UncheckedArray[int32]](addr a[0]),
        cast[ptr UncheckedArray[int32]](addr a[2]), 0, 6)
echo "down: ", show(a)

# exact aliasing: copying a range onto itself
ptrCopy(cast[ptr UncheckedArray[int32]](addr a[0]),
        cast[ptr UncheckedArray[int32]](addr a[0]), 0, 10)
echo "self: ", show(a)

# empty range
ptrCopy(cast[ptr UncheckedArray[int32]](addr b[0]),
        cast[ptr UncheckedArray[int32]](addr a[0]), 5, 5)
echo "empty: ", show(b)

var s1 = @[1'i32, 2, 3, 4, 5]
var s2 = newSeq[int32](5)
seqCopy(s2, s1)
echo "seq: ", show(s2)

# floats, and the counter read after either arm: what the loop leaves in it
proc floatCopy(d, s: ptr UncheckedArray[float32]; lo, hi: int): int =
  result = lo
  while result < hi:
    d[result] = s[result]
    inc result

proc floats(name: string; d, s, lo, hi: int) =
  var f = default(array[24, float32])
  for i in 0 ..< f.len: f[i] = float32(i + 1)
  let last = floatCopy(cast[ptr UncheckedArray[float32]](addr f[d]),
                       cast[ptr UncheckedArray[float32]](addr f[s]), lo, hi)
  var line = "float " & name & ": " & $last & ":"
  for x in f: line.add " " & $int(x)
  echo line

floats("disjoint", 12, 0, 1, 11)
floats("up", 1, 0, 0, 10)
floats("down", 0, 2, 0, 10)
floats("empty", 12, 0, 9, 3)
