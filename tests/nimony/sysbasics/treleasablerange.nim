# `releasableRange` clips a run of 4 KiB allocator pages inward to whole OS
# pages. On a 16 KiB or 64 KiB kernel `madvise` rounds its length up, so any
# byte the clipped range does not exclude would be zeroed in the next chunk.
import std/[assertions, syncio]
include "../../../lib/std/system/releaserange"

const K = 1024

proc check(start, len, osPage, wantStart, wantLen: int) =
  let (s, n) = releasableRange(start, len, osPage)
  assert n == wantLen
  if n > 0: assert s == wantStart
  # never outside the input, always whole OS pages
  assert n == 0 or (s >= start and s + n <= start + len)
  assert s mod osPage == 0 or n == 0
  assert n mod osPage == 0

proc main =
  let base = 1 shl 30   # 64 KiB-aligned
  # 4 KiB OS pages: the range is already aligned and passes unchanged.
  check(base + 4*K, 4*K, 4*K, base + 4*K, 4*K)
  check(base + 12*K, 100*K, 4*K, base + 12*K, 100*K)
  # The verifier's case: an 8 KiB chunk at c = 12K mod 16K; its interior
  # [c+4K, c+8K) = [16K, 20K) holds no whole 16 KiB page.
  check(base + 16*K, 4*K, 16*K, 0, 0)
  # 16 KiB pages: a chunk at 4K mod 16K of 64 KiB; interior [8K, 68K) -> [16K, 64K).
  check(base + 8*K, 60*K, 16*K, base + 16*K, 48*K)
  # interior shorter than one OS page after alignment
  check(base + 4*K, 24*K, 16*K, base + 16*K, 0)
  check(base + 4*K, 28*K, 16*K, base + 16*K, 16*K)
  # 64 KiB pages
  check(base + 4*K, 60*K, 64*K, 0, 0)
  check(base + 4*K, 124*K, 64*K, base + 64*K, 64*K)
  check(base + 68*K, 200*K, 64*K, base + 128*K, 128*K)
  check(base, 64*K, 64*K, base, 64*K)
  # exhaustive: every 4K-aligned start and length up to 256 KiB
  for osPage in [4*K, 16*K, 64*K]:
    for st in 0 ..< 64:
      for ln in 0 ..< 64:
        let (s, n) = releasableRange(base + st*4*K, ln*4*K, osPage)
        assert n >= 0 and n mod osPage == 0
        if n > 0:
          assert s mod osPage == 0
          assert s >= base + st*4*K and s + n <= base + st*4*K + ln*4*K
          # maximal: one more OS page on either side would leave the input
          assert s - osPage < base + st*4*K
          assert s + n + osPage > base + st*4*K + ln*4*K
  echo "releasable range ok"

main()
