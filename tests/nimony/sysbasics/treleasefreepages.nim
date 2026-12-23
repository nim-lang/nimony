# `releaseFreePages` hands the free pages of the calling thread's heap back to
# the OS without unmapping them: the heap's bookkeeping does not change, what
# was released can be allocated again, repeated calls are harmless, and on
# Linux the resident set falls at once.
{.feature: "lenientnils".}
import std/[assertions, syncio]

const
  BlockSize = 256 * 1024
  Blocks = 256               # 64 MB of big chunks
  MB = 1024 * 1024
  # The libc-free native build has no call to release pages with: it answers 0.
  MinReleased = when defined(nimNoLibc): 0 else: 48 * MB

type Bytes = ptr UncheckedArray[byte]

proc fillAll(blocks: var seq[pointer]; seed: int) =
  for b in 0..<Blocks:
    blocks[b] = alloc(BlockSize)
    let p = cast[Bytes](blocks[b])
    for i in 0..<BlockSize: p[i] = byte((i + b + seed) mod 251)

proc checkAll(blocks: seq[pointer]; seed: int): bool =
  result = true
  for b in 0..<Blocks:
    let p = cast[Bytes](blocks[b])
    for i in 0..<BlockSize:
      if p[i] != byte((i + b + seed) mod 251): return false

proc freeAll(blocks: seq[pointer]) =
  for b in 0..<Blocks: dealloc(blocks[b])

when defined(linux):
  proc getpagesize(): cint {.importc: "getpagesize", header: "<unistd.h>".}

  proc residentBytes(): int =
    ## The second field of /proc/self/statm: resident pages, in the kernel's
    ## page size (16 or 64 KiB on some arm64 and ppc64 kernels).
    var s = ""
    try: s = readFile("/proc/self/statm")
    except: quit "cannot read /proc/self/statm"
    var i = 0
    while i < s.len and s[i] != ' ': inc i
    inc i
    result = 0
    while i < s.len and s[i] in {'0'..'9'}:
      result = result * 10 + (ord(s[i]) - ord('0'))
      inc i
    result = result * int(getpagesize())

proc main =
  var blocks = newSeq[pointer](Blocks)
  fillAll(blocks, 0)
  assert checkAll(blocks, 0)
  freeAll(blocks)
  when defined(linux):
    let before = residentBytes()
  let total = getTotalMem()
  let free = getFreeMem()
  let released = releaseFreePages()
  # The pages stay the heap's: nothing it accounts for moves.
  assert getTotalMem() == total
  assert getFreeMem() == free
  when defined(linux):
    let after = residentBytes()
  # Nearly all of the 64 MB is free big chunks, less one header page each.
  assert released >= MinReleased
  echo "released ok"
  when defined(linux):
    assert before - after >= MinReleased
  echo "rss ok"

  # The released pages come back as ordinary memory.
  fillAll(blocks, 7)
  assert checkAll(blocks, 7)
  freeAll(blocks)
  echo "reuse ok"

  # Again and again, with nothing new freed in between: still safe, and the
  # heap still works.
  discard releaseFreePages()
  discard releaseFreePages()
  fillAll(blocks, 13)
  assert checkAll(blocks, 13)
  freeAll(blocks)
  assert releaseFreePages() >= MinReleased
  var small: seq[string] = @[]
  for i in 0..<10_000: small.add "s" & $i
  assert small[9_999] == "s9999"
  echo "repeat ok"

main()
