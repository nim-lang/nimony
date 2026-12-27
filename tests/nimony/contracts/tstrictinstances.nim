# Generic code in a module compiled with `staticContracts` is only judged where
# it is instantiated. This module instantiates it under the same feature, so
# a generic body that is not provable fails here rather than in whichever user
# module happens to be strict.

{.feature: "staticContracts".}

import std/[assertions, tables, stripes, intsets, base64, random, sequtils]

func tablesRoundTrip(): int {.raises.} =
  var t = initTable[string, int]()
  for i in 0 ..< 20:
    t[$i] = i
  t.del("3")
  result = t.getOrDefault("7") + t.getOrDefault("3", 100) + t.len
  if t.hasKey("5"):
    result = result + t["5"]
  result = result + t.mgetOrPut("x", 1)

proc stripesRoundTrip(): int =
  var s = default(FifoStripe[int])
  s.init(4)
  discard s.tryEnqueue(5)
  discard s.tryBulkEnqueue([6, 7])
  var buf = default(array[3, int])
  result = s.tryBulkDequeue(3, buf) + buf[0] + buf[2]

func intsetsRoundTrip(): int =
  var s = initIntSet()
  for i in 0 ..< 300:
    s.incl i * 7
  s.excl 14
  result = 0
  if s.contains(21): result = result + 1
  if not s.contains(14): result = result + 1
  if s.containsOrIncl(700): result = result + 1

proc randomRoundTrip(): int =
  const kinds = [10, 20, 30, 40]
  var r = initRand(5)
  var one = [7]
  shuffle(one)
  # `rand(max)` states its bounds, so an index computed from it proves
  result = sample(one) + r.sample(one) + kinds[rand(3)] div 50 + kinds[r.rand(3)] div 50

func seqRoundTrip(a, b: int): int =
  var s = @[1, 2, 3]
  s.insert(@[4, 5], 1)
  result = s[a .. b].len + s[a .. ^1].len + s.len

proc countTableRoundTrip(): int =
  var c = initCountTable[string]()
  c.inc "a"
  result = c.len

try:
  assert tablesRoundTrip() == 7 + 100 + 19 + 5 + 1
except:
  assert false
assert stripesRoundTrip() == 3 + 5 + 7
assert intsetsRoundTrip() == 3
assert randomRoundTrip() == 14
assert seqRoundTrip(1, 2) == 2 + 4 + 5
assert countTableRoundTrip() == 1
assert encode("foob") == "Zm9vYg=="
assert encode([byte 0xFB, 0xFF], safe = true) == "-_8="
