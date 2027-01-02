{.feature: "staticContracts".}

import tables, hashes, assertions

# A Swiss table probes groups of eight slots. A control byte is empty (0),
# deleted (1), or occupied (high bit set, low seven bits from the hash).
# A probe stops at a group with an empty slot. Larger sets keep at least
# one slot empty per group on average, counting tombstones as used.
# Dead slots stay in the `=wasMoved` state so keys need no `HasDefault`
# and destroying the group seq releases only live keys.
const
  GroupSize = 8
  HighBits = 0x8080808080808080'u64
  LowBits = 0x7f7f7f7f7f7f7f7f'u64
  Ones = 0x0101010101010101'u64

type
  Group[T] = object
    ctrl: uint64
    keys: array[GroupSize, T]

  HashSet*[T: Keyable] = object ## Unordered set of distinct keys.
    groups: seq[Group[T]]
    count: int
    used: int # Live keys plus deleted slots.

func initHashSet*[T: Keyable](): HashSet[T] =
  ## Constructs an empty set. The first insertion allocates one group.
  HashSet[T]()

func len*[T: Keyable](s: HashSet[T]): int {.inline.} =
  ## Number of elements in the set.
  s.count

func initGroup[T](g: var Group[T]) {.inline.} =
  g.ctrl = 0
  for j in 0 ..< GroupSize:
    `=wasMoved`(g.keys[j])

func newGroups[T](size: int): seq[Group[T]] {.requires: size >= 0.} =
  result = newSeqUninit[Group[T]](size)
  for i in 0 ..< result.len:
    initGroup(result[i])

func takeKey[T](x: var T): T {.nodestroy, inline.} =
  # Move `x` out without `HasDefault`, leaving it in the `=wasMoved` state.
  result = x
  `=wasMoved`(x)

func clearKey[T](x: var T) {.inline.} =
  # Release a live slot without `HasDefault`, leaving it in `=wasMoved` state.
  `=destroy`(x)
  `=wasMoved`(x)

func mixedHash(h: Hash): Hash {.inline.} =
  # Integer hashes are the identity. Mix high bits into both the group
  # and the fingerprint, even for IDs that differ only in the top byte.
  var x = h
  when sizeof(Hash) == 8:
    # SplitMix64 finalizer.
    x = (x xor (x shr 30)) * 0xbf58476d1ce4e5b9'u
    x = (x xor (x shr 27)) * 0x94d049bb133111eb'u
    result = x xor (x shr 31)
  else:
    # Same 32-bit mixer as tables.probeStart.
    x = (x xor (x shr 16)) * 0x45d9f3b'u
    x = (x xor (x shr 16)) * 0x45d9f3b'u
    result = x xor (x shr 16)

func fingerprint(h: Hash): uint64 {.inline.} =
  uint64(h and 127'u) or 128'u64

func zeroBytes(x: uint64): uint64 {.inline.} =
  # Set the high bit of each zero byte. Clearing the high bits before the
  # addition prevents carries between neighbouring bytes.
  not (((x and LowBits) + LowBits) or x or LowBits)

func firstSlot(mask: uint64): int {.inline, ensures: 0 <= result and result < GroupSize.} =
  # Move the first matching bit to the low end of its byte. Multiplying
  # shifts the corresponding index into the top byte.
  # This is trailingZeroBits(mask) div 8 without a per-bit loop.
  let bit = (mask and (0'u64 - mask)) shr 7
  result = int(((bit * 0x0001020304050607'u64) shr 56) and 7'u64)

func copyGroup[T: Keyable](dest: var Group[T]; src: Group[T]) {.inline.} =
  let ctrl = src.ctrl
  if ctrl != 0:
    dest.ctrl = ctrl
    var occupied = ctrl and HighBits
    while occupied != 0:
      let j = firstSlot(occupied)
      dest.keys[j] = src.keys[j]
      occupied = occupied and (occupied - 1)

func `=wasMoved`[T: Keyable](s: var HashSet[T]) {.inline.} =
  `=wasMoved`(s.groups)
  s.count = 0
  s.used = 0

func `=dup`[T: Keyable](src: HashSet[T]): HashSet[T] =
  # A refused allocation leaves a seq empty. Copy only occupied slots so
  # dead slots in `=wasMoved` state (uninitialized for trivial types) are never read.
  result = HashSet[T]()
  if src.count > 0:
    result.groups = newGroups[T](src.groups.len)
    if result.groups.len == src.groups.len:
      for i in 0 ..< src.groups.len:
        copyGroup(result.groups[i], src.groups[i])
      result.count = src.count
      result.used = src.used

func `=copy`[T: Keyable](dest: var HashSet[T]; src: HashSet[T]) =
  if dest.groups.rawData != nil and dest.groups.rawData == src.groups.rawData:
    return
  var tmp = `=dup`(src)
  if tmp.count == src.count:
    dest = ensureMove tmp

func setControl(ctrl: var uint64; j: int; tag: uint64) {.inline.} =
  let shift = j * 8
  ctrl = (ctrl and not (255'u64 shl shift)) or (tag shl shift)

func setKey[T](g: var Group[T]; j: int; tag: uint64; key: sink T) {.
    inline, requires: 0 <= j and j < GroupSize.} =
  setControl(g.ctrl, j, tag)
  g.keys[j] = key

func removeKey[T](g: var Group[T]; j: int; tag: uint64) {.
    inline, requires: 0 <= j and j < GroupSize.} =
  setControl(g.ctrl, j, tag)
  clearKey(g.keys[j])

func clearGroup[T](g: var Group[T]) {.inline.} =
  let ctrl = g.ctrl
  if ctrl != 0:
    var occupied = ctrl and HighBits
    while occupied != 0:
      clearKey(g.keys[firstSlot(occupied)])
      occupied = occupied and (occupied - 1)
    g.ctrl = 0

iterator probes(h: Hash; n: int): int =
  # Triangular offsets visit every group once for a power-of-two size.
  var i = int((h shr 7) and uint(n - 1))
  for step in 0 ..< n:
    yield i
    i = (i + step + 1) and (n - 1)

func match[T: Keyable](g: Group[T]; x: T; pattern: uint64): int {.inline.} =
  var candidates = zeroBytes(g.ctrl xor pattern)
  while candidates != 0:
    let j = firstSlot(candidates)
    if g.keys[j] == x: return j
    candidates = candidates and (candidates - 1)
  result = -1

func lookup[T: Keyable](s: HashSet[T]; x: T; h: Hash): int {.inline.} =
  # Non-negative result is the matching slot `group * GroupSize + slot`.
  # Negative result encodes the first vacant group on the probe path as `-1 - group`.
  let pattern = fingerprint(h) * Ones
  if s.groups.len == 1: return match(s.groups[0], x, pattern)
  var firstVacant = -1
  for i in probes(h, s.groups.len):
    {.assume: 0 <= i and i < s.groups.len.}
    let j = match(s.groups[i], x, pattern)
    if j >= 0: return i * GroupSize + j
    let ctrl = s.groups[i].ctrl
    if zeroBytes(ctrl) != 0:
      return -1 - (if firstVacant >= 0: firstVacant else: i)
    if firstVacant < 0 and (ctrl and HighBits) != HighBits:
      firstVacant = i
  if firstVacant >= 0:
    return -1 - firstVacant
  # The load limit guarantees a free slot even if all keys collide.
  raiseAssert "HashSet has no free slot"

func vacantGroup[T](groups: seq[Group[T]]; h: Hash): int {.
    inline, ensures: 0 <= result and result < groups.len.} =
  for i in probes(h, groups.len):
    {.assume: 0 <= i and i < groups.len.}
    if (groups[i].ctrl and HighBits) != HighBits: return i
  # The load limit guarantees a free slot even if all keys collide.
  raiseAssert "HashSet has no free slot"

func place[T: Keyable](s: var HashSet[T]; i: int; h: Hash; key: sink T) {.
    inline, requires: 0 <= i and i < s.groups.len.} =
  let ctrl = s.groups[i].ctrl
  # Deletion never mixes empty slots and tombstones in one group.
  if zeroBytes(ctrl) != 0: inc s.used
  let j = firstSlot(not ctrl and HighBits)
  setKey(s.groups[i], j, fingerprint(h), key)
  inc s.count

func clear*[T: Keyable](s: var HashSet[T]) =
  ## Removes every element and keeps the allocated groups for reuse.
  if s.used == 0: return
  for i in 0 ..< s.groups.len:
    clearGroup(s.groups[i])
  s.count = 0
  s.used = 0

func rebuild[T: Keyable](s: var HashSet[T]; size: int): bool {.requires: size >= 0.} =
  var fresh = HashSet[T](groups: newGroups[T](size))
  if fresh.groups.len == 0: return false
  for i in 0 ..< s.groups.len:
    var occupied = s.groups[i].ctrl and HighBits
    while occupied != 0:
      let j = firstSlot(occupied)
      let h = mixedHash(hash(s.groups[i].keys[j]))
      let dest = vacantGroup(fresh.groups, h)
      place(fresh, dest, h, takeKey(s.groups[i].keys[j]))
      occupied = occupied and (occupied - 1)
  s = ensureMove fresh
  result = true

func insertNew[T: Keyable](s: var HashSet[T]; x: sink T; h: Hash; group: int) {.inline.} =
  if s.groups.len == 0:
    s.groups = newGroups[T](1)
    if s.groups.len == 0: return
  var i = group
  if s.groups.len == 1:
    # A single group has no probe chain to terminate or tombstones to skip.
    if s.count < GroupSize:
      place(s, 0, h, x)
      return
    if not rebuild(s, 2): return
    i = -1
  elif s.count == 0 and s.used > 0:
    # Reclaim tombstone-only storage in place without allocating a second buffer.
    clear(s)
    i = -1
  let n = s.groups.len
  if i < 0:
    i = vacantGroup(s.groups, h)
  else:
    {.assume: 0 <= i and i < s.groups.len.}
  if s.used >= n * (GroupSize - 1) and zeroBytes(s.groups[i].ctrl) != 0:
    # Reusing a deleted slot consumes no extra space. When at least one
    # slot per group can be recovered, discard the tombstones without growing.
    let size = if s.count <= n * (GroupSize - 2): n else: n * 2
    if not rebuild(s, size): return
    i = vacantGroup(s.groups, h)
  place(s, i, h, x)

func incl*[T: Keyable](s: var HashSet[T]; x: sink T) =
  ## Inserts `x` into `s`.
  let h = mixedHash(hash(x))
  var group = -1
  if s.count > 0:
    let pos = lookup(s, x, h)
    if pos >= 0: return
    group = -1 - pos
  insertNew(s, x, h, group)

func containsOrIncl*[T: Keyable](s: var HashSet[T]; x: T): bool =
  ## Returns whether `x` was present and inserts it if absent.
  # Borrow x so a hit never duplicates a key the caller still needs.
  let h = mixedHash(hash(x))
  var group = -1
  if s.count > 0:
    let pos = lookup(s, x, h)
    if pos >= 0: return true
    group = -1 - pos
  insertNew(s, x, h, group)
  result = false

func contains*[T: Keyable](s: HashSet[T]; x: T): bool =
  ## True if `x` is in `s`.
  s.count > 0 and lookup(s, x, mixedHash(hash(x))) >= 0

func missingOrExcl*[T: Keyable](s: var HashSet[T]; x: T): bool =
  ## Returns whether `x` was absent and removes it if present.
  if s.count == 0: return true
  let pos = lookup(s, x, mixedHash(hash(x)))
  if pos < 0: return true
  let i = pos div GroupSize
  let j = pos and (GroupSize - 1)
  {.assume: 0 <= i and i < s.groups.len.}
  # A probe can only have passed this group if it had no empty slots.
  let tombstone = s.groups.len > 1 and zeroBytes(s.groups[i].ctrl) == 0
  if not tombstone: dec s.used
  removeKey(s.groups[i], j, uint64(tombstone))
  dec s.count
  result = false

func excl*[T: Keyable](s: var HashSet[T]; x: T) =
  ## Removes `x` if present, releasing the set's copy of the key.
  discard s.missingOrExcl(x)

iterator items*[T: Keyable](s: HashSet[T]): lent T =
  ## Yields the elements in unspecified order.
  if s.count > 0:
    for i in 0 ..< s.groups.len:
      var occupied = s.groups[i].ctrl and HighBits
      while occupied != 0:
        yield s.groups[i].keys[firstSlot(occupied)]
        occupied = occupied and (occupied - 1)

func `==`*[T: Keyable](a, b: HashSet[T]): bool =
  ## True if `a` and `b` have the same elements, however each was built.
  if a.len != b.len:
    return false
  for x in items(a):
    if x notin b:
      return false
  result = true

func intersection*[T: Keyable](a, b: HashSet[T]): HashSet[T] =
  ## Elements present in both `a` and `b`.
  result = initHashSet[T]()
  for x in items(a):
    if x in b:
      result.incl x

func incl*[T: Keyable](s: var HashSet[T]; other: HashSet[T]) =
  ## Union `other` into `s`.
  for x in items(other):
    s.incl x

func excl*[T: Keyable](s: var HashSet[T]; other: HashSet[T]) =
  ## Remove every element of `other` from `s`.
  for x in items(other):
    s.excl x

# ---------------------------- OrderedSet ---------------------------------

type
  OrderedSet*[T: Keyable] = object ## Hash-backed set that remembers insertion order (implemented as `OrderedTable[T, bool]`).
    t: OrderedTable[T, bool]

func initOrderedSet*[T: Keyable](): OrderedSet[T] =
  ## Constructs an empty `OrderedSet`.
  OrderedSet[T](t: initOrderedTable[T, bool]())

func incl*[T: Keyable](s: var OrderedSet[T]; x: sink T) =
  ## Inserts `x` at the end of `s`. An element that is already present keeps
  ## its position.
  s.t[x] = true

func toOrderedSet*[T: Keyable](keys: openArray[T]): OrderedSet[T] =
  ## Creates an ordered set of the elements of `keys`, in the order of their
  ## first occurrence.
  result = initOrderedSet[T]()
  for x in items(keys):
    result.incl x

func excl*[T: Keyable](s: var OrderedSet[T]; x: T) =
  ## Removes `x` from `s` if present. Keeps the order, so it takes linear time.
  s.t.del x

func clear*[T: Keyable](s: var OrderedSet[T]) =
  ## Removes every element from `s`.
  s.t.clear()

func contains*[T: Keyable](s: OrderedSet[T]; x: T): bool =
  ## True if `x` is in `s`.
  s.t.contains(x)

func containsOrIncl*[T: Keyable](s: var OrderedSet[T]; x: T): bool =
  ## True if `x` was already present; otherwise inserts it and returns false.
  result = contains(s, x)
  if not result:
    incl s, x

func missingOrExcl*[T: Keyable](s: var OrderedSet[T]; x: T): bool =
  ## Returns true if `x` was *not* in `s` (the element was missing).
  ## Otherwise removes `x` from `s` and returns false.
  result = not contains(s, x)
  if not result:
    excl s, x

func len*[T: Keyable](s: OrderedSet[T]): int {.inline.} =
  ## Number of elements in the set.
  s.t.len

iterator items*[T: Keyable](s: OrderedSet[T]): lent T =
  ## Yields the elements of `s` in insertion order.
  for k in keys(s.t):
    yield k

iterator pairs*[T: Keyable](s: OrderedSet[T]): (int, lent T) =
  ## Yields the elements of `s` in insertion order, with their positions.
  var i = 0
  for k in keys(s.t):
    yield (i, k)
    inc i

func incl*[T: Keyable](s: var OrderedSet[T]; other: OrderedSet[T]) =
  ## Inserts the elements of `other` into `s`, in the order of `other`.
  for x in items(other):
    s.incl x

func `==`*[T: Keyable](a, b: OrderedSet[T]): bool =
  ## Ordered equality: both the elements and their order must match.
  a.t == b.t

func `$`*[T: Keyable and Stringable](s: OrderedSet[T]): string =
  ## Renders `s` as `{a, b, c}`.
  result = "{"
  for x in items(s):
    if result.len > 1: result.add ", "
    result.add $x
  result.add "}"
