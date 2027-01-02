import std/[assertions, deques, hashes, sets]

type Collision = object
  id: int

func hash(x: Collision): Hash = 0
func `==`(a, b: Collision): bool = a.id == b.id

block:
  # Fill several groups on the same probe path. Removing the first group
  # must not hide a later duplicate or let it take a deleted slot.
  var s = HashSet[Collision]()
  for i in 0 ..< 28: s.incl Collision(id: i)
  for i in 0 ..< 8: assert not s.missingOrExcl(Collision(id: i))
  assert s.missingOrExcl(Collision(id: 0))
  # The first group now contains only tombstones.
  var cleared = s
  cleared.clear()
  cleared.clear()
  assert not cleared.containsOrIncl(Collision(id: 27))
  assert cleared.len == 1
  assert s.containsOrIncl(Collision(id: 27))
  assert s.len == 20
  for i in 8 ..< 28: assert Collision(id: i) in s
  for i in 0 ..< 8: assert not s.containsOrIncl(Collision(id: i))
  assert s.len == 28
  for i in 0 ..< 500:
    s.excl Collision(id: i)
    s.incl Collision(id: i + 28)
  var seen: set[uint8] = {}
  for x in s:
    assert x.id >= 500 and x.id < 528
    seen.incl uint8(x.id - 500)
  assert card(seen) == 28 and s.len == 28
  s.clear()
  assert s.len == 0 and Collision(id: 501) notin s
  assert not s.containsOrIncl(Collision(id: 501))

block:
  # A single group can fill all eight slots. Delete, reuse and then grow.
  var s = initHashSet[int]()
  for i in 0 ..< 8: s.incl i
  s.excl 3
  assert 3 notin s and 7 in s
  for i in 8 ..< 40: s.incl i
  for i in 0 ..< 40: assert (i in s) == (i != 3)

  s.incl 3
  # Rotate through new keys, leaving deleted slots on different probe paths.
  for i in 0 ..< 1024:
    assert not s.missingOrExcl(i)
    assert not s.containsOrIncl(i + 40)
  assert s.len == 40
  for i in 1024 ..< 1064: assert i in s

block:
  # Copy hooks must accept a moved-from set as source or destination,
  # including dead slots initialized via `=wasMoved` in uninitialized storage.
  var s = initHashSet[int]()
  for i in 0 ..< 3: s.incl i
  `=destroy`(s)
  `=wasMoved`(s)
  var dup = `=dup`(s)
  var dest = initHashSet[int]()
  dest.incl 2
  `=copy`(dest, s)
  assert dup.len == 0 and dest.len == 0
  dup.incl 42
  assert dup.len == 1 and 42 in dup
  `=copy`(s, dup)
  assert s.len == 1 and 42 in s

  var d = initDeque[HashSet[int]]()
  d.addLast dup
  var dCopy = d
  assert dCopy.len == 1 and dCopy[0].len == 1 and 42 in dCopy[0]

type Key = ref object
  id: int

func hash(k: Key): Hash =
  if k.id mod 2 == 0: 0'u else: high(uint)

block:
  # Keys without a default value must be owned only by live slots.
  let key = Key(id: 0)
  var s = initHashSet[Key]()
  s.excl key
  assertRc(key, 0, "missing")
  assert not s.containsOrIncl(key)
  assert s.containsOrIncl(key)
  for i in 1 .. 100: s.incl Key(id: i)
  assertRc(key, 1, "growth")
  var copy = s
  assertRc(key, 2, "copy")
  s.excl key
  assertRc(key, 1, "excluded")
  assert s.len == 100 and key notin s
  assert copy.len == 101 and key in copy
  `=copy`(copy, copy)
  assertRc(key, 1, "self-copy")
  assert copy.len == 101 and key in copy
  let other = Key(id: 200)
  var dest = initHashSet[Key]()
  dest.incl other
  assertRc(other, 1, "dest before copy")
  `=copy`(dest, copy)
  assertRc(other, 0, "dest old key released")
  assertRc(key, 2, "dest copied key")
  assert dest.len == 101 and key in dest and other notin dest
  `=copy`(dest, initHashSet[Key]())
  assertRc(key, 1, "dest cleared by empty copy")
  assert dest.len == 0
  copy.clear()
  assertRc(key, 0, "cleared")

type
  RefCase = object
    case hasText: bool
    of false: item: Key
    of true: text: string

func hash(x: RefCase): Hash =
  case x.hasText
  of false: hash(x.item)
  of true: hash(x.text)

func `==`(a, b: RefCase): bool =
  if a.hasText != b.hasText: return false
  case a.hasText
  of false: a.item == b.item
  of true: a.text == b.text

block:
  # Case objects without HasDefault (ref in the first branch, string in the second).
  let k1 = Key(id: 1)
  let k2 = Key(id: 2)
  var s = initHashSet[RefCase]()
  s.incl RefCase(hasText: false, item: k1)
  for i in 0 ..< 40:
    s.incl RefCase(hasText: true, text: "item-" & $i)
  assertRc(k1, 1, "case key inserted and grown")
  var copy = s
  assertRc(k1, 2, "case key dup")
  var dest = initHashSet[RefCase]()
  dest.incl RefCase(hasText: false, item: k2)
  assertRc(k2, 1, "case dest before copy")
  `=copy`(dest, s)
  assertRc(k2, 0, "case dest old key released")
  assertRc(k1, 3, "case dest copied key")
  block:
    assert RefCase(hasText: false, item: k1) in dest
    assert RefCase(hasText: false, item: k2) notin dest
    s.excl RefCase(hasText: false, item: k1)
  assertRc(k1, 2, "case key excluded")
  copy.clear()
  dest.clear()
  assertRc(k1, 0, "case key cleared")

type
  MoveOnly = object
    id: int

func `=copy`(dest: var MoveOnly; src: MoveOnly) {.error.}
func `=dup`(src: MoveOnly): MoveOnly {.error.}
func hash(x: MoveOnly): Hash = hash(x.id)
func `==`(a, b: MoveOnly): bool = a.id == b.id

proc testMoveOnly() =
  var s = initHashSet[MoveOnly]()
  for i in 0 ..< 25:
    s.incl MoveOnly(id: i)
  assert s.len == 25
  assert MoveOnly(id: 7) in s
  s.excl MoveOnly(id: 7)
  assert MoveOnly(id: 7) notin s and s.len == 24
  var s2 = ensureMove s
  assert s2.len == 24 and MoveOnly(id: 24) in s2
  s2.clear()
  assert s2.len == 0

testMoveOnly()

type
  CycleNode = ref object
    id: int
    owner: nil ref RootObj

func hash(n: CycleNode): Hash = hash(n.id)
func `==`(a, b: CycleNode): bool = a.id == b.id

type
  CycleHolder = ref object of RootObj
    nodes: HashSet[CycleNode]

proc makeCycle(i: int) =
  let h = CycleHolder(nodes: initHashSet[CycleNode]())
  for j in 0 ..< 10:
    h.nodes.incl CycleNode(id: i * 10 + j, owner: h)
  when not defined(gcOrc):
    h.nodes.clear()

block:
  # Cyclic ref graph exercises synthesized `=trace` through HashSet/Group under --mm:orc.
  when defined(gcOrc):
    GC_fullCollect()
    let before = getOccupiedMem()
    for i in 0 ..< 200:
      makeCycle(i)
    GC_fullCollect()
    assert getOccupiedMem() == before
  else:
    makeCycle(0)
