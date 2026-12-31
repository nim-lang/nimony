# `inc s[i], n` goes through a temp that stands for `s[i]`. It writes `s` as
# `s[i] = s[i] + n` does: what `total(s)` was is stale, the index check stays.
import std/syncio
func total(s: seq[int]): int {.noinline.} =
  result = 0
  for x in s: result = result + x
proc record(counts: var seq[int]; names: array[4, int]) =
  if counts.len > 0 and total(counts) >= 0 and total(counts) < 4:
    inc counts[0], 100000000
    echo names[total(counts)]
var counts = @[1, 1]
record(counts, [1, 2, 3, 4])
