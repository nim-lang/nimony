# `releaseFreePages` must touch only free chunks: live blocks interleaved with
# freed ones keep every byte, before and after the heap is reused.
{.feature: "lenientnils".}
import std/[assertions, syncio]

const
  N = 512

type Bytes = ptr UncheckedArray[byte]

proc sizeOf(i: int): int =
  # 1..8 pages of payload, so chunks of many sizes sit next to each other
  result = 5000 + (i mod 8) * 4096

proc fill(p: pointer; n, seed: int) =
  let b = cast[Bytes](p)
  for j in 0..<n: b[j] = byte((j * 7 + seed) and 255)

proc intact(p: pointer; n, seed: int): bool =
  let b = cast[Bytes](p)
  result = true
  for j in 0..<n:
    if b[j] != byte((j * 7 + seed) and 255): return false

proc main =
  var p = newSeq[pointer](N)
  var q = newSeq[pointer](N)
  for i in 0..<N:
    p[i] = alloc(sizeOf(i))
    fill(p[i], sizeOf(i), i)
  for i in countup(0, N-1, 2): dealloc(p[i])
  discard releaseFreePages()
  var bad = 0
  for i in countup(1, N-1, 2):
    if not intact(p[i], sizeOf(i), i): inc bad
  assert bad == 0
  echo "live blocks intact"
  # reuse the released chunks, then check old and new blocks
  for i in countup(0, N-1, 2):
    q[i] = alloc(sizeOf(i))
    fill(q[i], sizeOf(i), i + 1000)
  discard releaseFreePages()
  for i in 0..<N:
    if i mod 2 == 1: assert intact(p[i], sizeOf(i), i)
    else: assert intact(q[i], sizeOf(i), i + 1000)
  for i in 0..<N:
    if i mod 2 == 1: dealloc(p[i]) else: dealloc(q[i])
  # how much comes back depends on the OS page size; that it is nonzero does not,
  # except that the libc-free native build has no call to release pages with
  assert releaseFreePages() > 0 or defined(nimNoLibc)
  echo "reused blocks intact"

main()
