# The 1 MiB heap refuses growth. Existing keys and counts must survive.
import std/[assertions, hashes, sets]

var oomCount = 0
proc onOom(sz: int) {.nimcall.} =
  {.cast(assumeSync).}:
    inc oomCount

setOomHandler(onOom)

var dest = initHashSet[int]()
dest.incl -1
var s = initHashSet[int]()
var n = 0
while n < 200_000:
  s.incl n
  if n notin s: break
  inc n

assert n > 0 and n < 200_000 and s.len == n
assert n notin s and -1 notin s
for i in 0 ..< n: assert s.containsOrIncl(i)

# Self-assignment must not allocate or trigger oomHandler.
let oomBeforeSelf = oomCount
`=copy`(s, s)
assert oomCount == oomBeforeSelf
assert s.len == n and 0 in s

# A refused copy must not report live keys without backing storage.
var copy = s
assert copy.len == 0 or copy.len == n
assert (0 in copy) == (copy.len != 0)
# Assignment may lower to destroy + dup. Exercise the copy hook directly.
`=copy`(dest, s)
assert dest.len == 1 and -1 in dest and 0 notin dest
assert s.len == n and 0 in s

# Succeeding copy into a non-empty destination replaces its contents.
var small = initHashSet[int]()
small.incl 10
small.incl 20
`=copy`(dest, small)
assert dest.len == 2 and -1 notin dest and 10 in dest and 20 in dest

for i in 0 ..< n:
  assert not s.missingOrExcl(i)
  assert i notin s
assert s.len == 0
s.incl 42
assert s.len == 1 and 42 in s

# Release `s` and test draining a colliding table where every occupied group
# is 8/8 full, leaving `count == 0` with `used == n * (GroupSize - 1)` and
# backing storage larger than half the heap. Inserting into an empty group
# must reclaim in place instead of calling `rebuild`.
s = initHashSet[int]()
dest = initHashSet[int]()
small = initHashSet[int]()
copy = initHashSet[int]()

type Bucket = object
  g: int
  id: int
  pad1: int
  pad2: int

func hash(x: Bucket): Hash = Hash(x.g)
func `==`(a, b: Bucket): bool = a.g == b.g and a.id == b.id

var b = initHashSet[Bucket]()
var m = 0
while m < 200_000:
  b.incl Bucket(g: 0, id: m)
  if Bucket(g: 0, id: m) notin b: break
  inc m
assert m > 0 and m < 200_000 and b.len == m
for i in 0 ..< m:
  assert not b.missingOrExcl(Bucket(g: 0, id: i))
assert b.len == 0
let oomBeforeDrainInsert = oomCount
for g in 1 ..< 200:
  let k = Bucket(g: g, id: 0)
  b.incl k
  assert k in b
assert b.len == 199 and oomCount == oomBeforeDrainInsert
