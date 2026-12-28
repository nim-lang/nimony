import std/[assertions, hashes, sets]

block:
  var s = initHashSet[int]()
  assert not s.contains(1)
  assert not s.contains(2)
  s.incl 2
  assert not s.contains(1)
  assert s.contains(2)
  s.incl 3
  assert not s.contains(1)
  assert s.contains(2)
  assert s.contains(3)
  assert s.containsOrIncl(2)
  assert not s.containsOrIncl(5)
  assert s.containsOrIncl(5)
  s.excl 5
  assert not s.contains(5)
  assert not s.containsOrIncl(5)
  assert s.contains(5)

  var p = 1
  for i in items(s):
    p = p * i
  assert p == 30

var eqCalls = 0

type
  CountedKey = object
    id: int

func hash(k: CountedKey): Hash = Hash(k.id)

func `==`(a, b: CountedKey): bool =
  {.cast(noSideEffect).}:
    {.cast(assumeSync).}:
      inc eqCalls
  a.id == b.id

block: # HashSet excl physically deletes entries and ignores absent keys
  var cs = initHashSet[CountedKey]()
  for i in 0 ..< 20:
    cs.excl CountedKey(id: i + 100)
  assert cs.len == 0
  eqCalls = 0
  assert CountedKey(id: 100) notin cs
  assert eqCalls == 0

  cs.incl CountedKey(id: 1)
  cs.incl CountedKey(id: 2)
  assert cs.len == 2
  assert not cs.missingOrExcl(CountedKey(id: 1))
  assert cs.missingOrExcl(CountedKey(id: 1))
  assert cs.missingOrExcl(CountedKey(id: 999))
  cs.excl CountedKey(id: 2)
  assert cs.len == 0
  eqCalls = 0
  assert CountedKey(id: 1) notin cs
  assert eqCalls == 0

block: # HashSet[string] bounded memory under absent excl and incl/excl churn
  var s = initHashSet[string]()
  for i in 0 ..< 8:
    let k = "warmup_" & $i & "_0123456789abcdef0123456789abcdef"
    s.incl k
    s.excl k
  assert s.len == 0

  let baseline = getOccupiedMem()
  for i in 0 ..< 5000:
    s.excl("absent_" & $i & "_0123456789abcdef0123456789abcdef")
  assert s.len == 0
  assert getOccupiedMem() - baseline <= 256

  for i in 0 ..< 5000:
    let k = "cycle_" & $i & "_0123456789abcdef0123456789abcdef"
    s.incl k
    assert k in s
    assert s.len == 1
    s.excl k
    assert k notin s
    assert s.len == 0
  assert getOccupiedMem() - baseline <= 1024

block: # HashSet equality, set difference, and self-exclusion s.excl(s)
  var a = initHashSet[int]()
  var b = initHashSet[int]()
  for i in 0 ..< 50:
    a.incl i
    b.incl i
  for i in 25 ..< 50:
    a.excl i
  for i in 25 ..< 100:
    b.excl i
  assert a.len == 25 and b.len == 25
  assert a == b

  # Self-exclusion (via aliased pointers and value copy) on tiny HashSet[string]
  var smallSelf = initHashSet[string]()
  for i in 0 ..< 3:
    smallSelf.incl("small_self_" & $i & "_payload")
  assert smallSelf.len == 3
  let pSmallMut = addr smallSelf
  let pSmallImm = addr smallSelf
  pSmallMut[].excl(pSmallImm[])
  assert smallSelf.len == 0
  for _ in items(smallSelf):
    assert false
  for i in 0 ..< 3:
    assert ("small_self_" & $i & "_payload") notin smallSelf
  smallSelf.incl("after_self_excl")
  assert smallSelf.len == 1 and "after_self_excl" in smallSelf

  # Self-exclusion and set-difference on indexed HashSet[string]
  var largeSelf = initHashSet[string]()
  for i in 0 ..< 40:
    largeSelf.incl("large_self_" & $i & "_0123456789abcdef")
  assert largeSelf.len == 40
  let largeCopy = largeSelf
  largeSelf.excl(largeCopy)
  assert largeSelf.len == 0
  assert largeCopy.len == 40
  largeSelf = largeCopy
  let pLargeMut = addr largeSelf
  let pLargeImm = addr largeSelf
  pLargeMut[].excl(pLargeImm[])
  assert largeSelf.len == 0
  for _ in items(largeSelf):
    assert false
  for i in 0 ..< 40:
    assert ("large_self_" & $i & "_0123456789abcdef") notin largeSelf
  largeSelf.incl("reused_after_clear")
  assert largeSelf.len == 1 and "reused_after_clear" in largeSelf

block: # OrderedSet
  var s = toOrderedSet(["c", "a", "b", "a"])
  assert s.len == 3
  assert $s == "{c, a, b}"
  assert "a" in s
  assert "x" notin s
  assert s.containsOrIncl("c")
  assert not s.containsOrIncl("d")
  assert s.missingOrExcl("x")
  assert not s.missingOrExcl("a")
  s.incl "a" # goes to the end after its removal
  assert $s == "{c, b, d, a}"
  for i, x in pairs(s):
    if i == 1: assert x == "b"
  assert s == toOrderedSet(["c", "b", "d", "a"])
  assert s != toOrderedSet(["a", "b", "c", "d"])
  s.excl "zz"
  s.incl toOrderedSet(["b", "e"])
  assert $s == "{c, b, d, a, e}"
  s.clear
  assert s.len == 0
  assert $s == "{}"

block: # OrderedSet past the linear scan, with removals
  var s = initOrderedSet[int]()
  for i in 0 ..< 100: s.incl 99 - i
  for i in 0 ..< 100:
    if i mod 3 != 0: s.excl i
  assert s.len == 34
  var last = 100
  for x in items(s):
    assert x mod 3 == 0 and x < last
    last = x
