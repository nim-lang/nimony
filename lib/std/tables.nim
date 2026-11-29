{.feature: "staticContracts".}

import algorithm, hashes, assertions

type
  Keyable* = concept of Hashable ## Types usable as table keys: `Hashable` plus `==`.
    func `==`(a, b: Self): bool

  HashEntry = object
    fullhash: Hash
    position: int # index into `data`; 1 based so that 0 means "unfilled"
  Table*[K, V] = object ## Generic hash map storing key/value pairs (linear scan when tiny, open addressing otherwise).
    data: seq[(K, V)]
    hashes: seq[HashEntry]

func mustRehash(length, counter: int): bool {.inline.} =
  result = (length < counter div 2 + counter) or (length - counter < 4)

func isIndexed(a: HashEntry): bool {.inline.} = a.position > 0

func probeStart(h: Hash): Hash {.inline.} =
  ## Where `h`'s linear probe sequence starts. The integer `hash`es are the
  ## identity, so dense keys (pool ids, positions) would otherwise occupy one
  ## run of adjacent slots, and every probe that lands in the run -- a miss, or
  ## a key displaced by an earlier one -- walks to its end. Scrambling the start
  ## spreads them; `fullhash` stays the plain hash.
  var x = h
  when sizeof(Hash) == 8:
    x = x xor (x shr 32)
  x = (x xor (x shr 16)) * 0x45d9f3b'u
  x = (x xor (x shr 16)) * 0x45d9f3b'u
  result = x xor (x shr 16)

func emptySlot(s: seq[HashEntry]; h: Hash): int {.requires: s.len > 0,
    ensures: 0 <= result and result < s.len, inline.} =
  ## The first unfilled slot on `h`'s linear probe sequence.
  var i = probeStart(h)
  while isIndexed(s[i and high(s).uint]): inc i
  result = int(i and high(s).uint)

func resize(t: var seq[HashEntry]) =
  # does not have to be generic.
  let newLen = if t.len == 0: 4 else: t.len * 2
  var s = newSeq[HashEntry](newLen)
  # the allocation failed: keep probing the old index, full as it is
  if s.len == 0: return
  for i in 0 ..< t.len:
    if isIndexed(t[i]):
      s[emptySlot(s, t[i].fullhash)] = t[i]
  t = ensureMove s

const
  HashThreshold = 4
  defaultInitialSize* = 32
  growthFactor = 2

func readHash[K: Keyable, V](t: Table[K, V]; k: K): Hash {.inline.} =
  ## The hash a lookup needs. Tiny tables are scanned linearly.
  if t.hashes.len > 0: hash(k) else: 0

func writeHash[K: Keyable, V](t: Table[K, V]; k: K): Hash {.inline.} =
  ## The hash an insert needs. An insert can build the index, so this also
  ## hashes when `data` is about to cross `HashThreshold`.
  if t.hashes.len > 0 or t.data.len >= HashThreshold: hash(k) else: 0

func rebuildHashPart[K: Keyable, V](t: var Table[K, V]) =
  ## Rebuilds the index after `data` was reordered. Drops the index when the
  ## dense part is small enough to scan.
  if t.data.len > HashThreshold:
    var size = HashThreshold * 2
    while size < t.data.len * 2:
      size = size * 2
    t.hashes = newSeq[HashEntry](size)
    if t.hashes.len == 0: return
    for i in 0 ..< t.data.len:
      let fullhash = hash(t.data[i][0])
      t.hashes[emptySlot(t.hashes, fullhash)] = HashEntry(fullhash: fullhash, position: i+1)
  else:
    t.hashes.shrink(0)

func fillHashPart[K: Keyable, V](t: var Table[K, V]) =
  ## Builds a COMPLETE index for `data`, or leaves `hashes` empty.
  ##
  ## Sized for what `data` already holds rather than a fixed minimum: this runs
  ## again after an earlier attempt could not allocate, by which time `data` may
  ## be far past `HashThreshold`, and an index too small for it would leave
  ## `emptySlot` with no free slot to find.
  var cap = HashThreshold*2
  while mustRehash(cap, t.data.len): cap = cap * 2
  t.hashes = newSeq[HashEntry](cap)
  if t.hashes.len == 0: return
  for i in 0 ..< t.data.len:
    let fullhash = hash(t.data[i][0])
    t.hashes[emptySlot(t.hashes, fullhash)] = HashEntry(fullhash: fullhash, position: i+1)

func rawGet[K: Keyable, V](t: Table[K, V]; k: K; kh: Hash): int {.
    ensures: result < t.data.len.} =
  if t.data.len <= HashThreshold or t.hashes.len == 0:
    # No index: either the table is still tiny, or the index could not be
    # allocated. A linear scan is slow but correct, and correctness is what
    # matters here -- answering "absent" would make `[]=` store a second copy
    # of a key that is already present.
    for i in 0 ..< t.data.len:
      if t.data[i][0] == k: return i
  else:
    var h = probeStart(kh)
    while isIndexed(t.hashes[h and high(t.hashes).uint]):
      let d = t.hashes[h and high(t.hashes).uint]
      # `position` points into `data` for every filled entry; an entry that
      # does not is no match rather than a read past its end
      if d.fullhash == kh and d.position >= 1 and d.position <= t.data.len and
          t.data[d.position-1][0] == k:
        return d.position-1
      inc h
  result = -1

func contains*[K: Keyable, V](t: Table[K, V]; k: K): bool {.inline.} =
  ## True if `k` is stored in `t`.
  let hc = readHash(t, k)
  rawGet(t, k, hc) >= 0

func hasKey*[K: Keyable, V](t: Table[K, V]; k: K): bool {.inline.} =
  ## Alias for `contains`.
  contains(t, k)

func hasKeyOrPut*[K: Keyable, V](t: var Table[K, V]; key: K; val: V): bool =
  ## True when `key` is present; otherwise inserts it with `val` and returns
  ## false.
  let hc = writeHash(t, key)
  let index = rawGet(t, key, hc)
  if index >= 0:
    result = true
  else:
    rawPut(t, key, val, hc)
    result = false

func getOrDefault*[K: Keyable, V: HasDefault](t: Table[K, V]; k: K): V =
  let hc = readHash(t, k)
  let idx = rawGet(t, k, hc)
  if idx >= 0:
    t.data[idx][1]
  else:
    default(V)

func getOrDefault*[K: Keyable, V](t: Table[K, V]; k: K; fallback: V): V =
  ## Return `t[k]` if the key is present, otherwise `fallback`.
  let hc = readHash(t, k)
  let idx = rawGet(t, k, hc)
  if idx >= 0:
    t.data[idx][1]
  else:
    fallback

func getOrQuit*[K: Keyable, V](t: Table[K, V]; k: K): var V =
  ## Like `[]`, but terminates the program if `k` is missing (after `assert`).
  let hc = readHash(t, k)
  let idx = rawGet(t, k, hc)
  if idx < 0:
    raiseAssert "key not found"
  t.data[idx][1]

when defined(nimony):
  func `[]`*[K: Keyable, V](t: Table[K, V]; k: K): var V {.raises.} =
    ## Retrieves `k`'s value or raises `KeyError` when absent.
    let hc = readHash(t, k)
    let idx = rawGet(t, k, hc)
    if idx < 0:
      raise KeyError
    t.data[idx][1]

else:
  func `[]`*[K, V](t: var Table[K, V]; k: K): var V {.raises.} =
    let hc = readHash(t, k)
    let idx = rawGet(t, k, hc)
    if idx < 0:
      raise KeyError
    t.data[idx][1]

  func `[]`*[K, V](t: Table[K, V]; k: K): V {.raises.} =
    let hc = readHash(t, k)
    let idx = rawGet(t, k, hc)
    if idx < 0:
      raise KeyError
    t.data[idx][1]

func rawPut[K: Keyable, V](t: var Table[K, V]; k: sink K; v: sink V; h: Hash) =
  if t.hashes.len == 0:
    # `fillHashPart` is the only thing that builds an index from `data`;
    # `resize` merely grows an existing one, so using it here would leave an
    # index that is non-empty and yet missing every key already stored, and
    # `rawGet` would trust it.
    if t.data.len >= HashThreshold:
      fillHashPart t
  elif mustRehash(t.hashes.len, t.data.len):
    resize t.hashes
    if mustRehash(t.hashes.len, t.data.len):
      # The index could not grow. Storing the pair anyway would eventually fill
      # every slot, and both probe loops in this module assume a free slot
      # exists -- a lookup for an absent key would then never terminate. Refuse
      # the insert instead: it is an allocation failure like any other, and the
      # table stays consistent and usable.
      return
  let oldLen = t.data.len
  t.data.add (k, v)
  # Two ways this can have no new entry to index: an index that could not be
  # allocated (`hashes` empty), or an `add` that could not allocate -- which
  # leaves `data` untouched, so `data.len` is the test. Indexing anyway would
  # write a slot whose `position` names an old pair: `rawGet` compares keys and
  # so never matches it, but it stays filled forever, and enough of them make
  # `emptySlot` spin on a probe sequence with no free slot left.
  if t.data.len > oldLen and t.hashes.len > 0:
    t.hashes[emptySlot(t.hashes, h)] = HashEntry(fullhash: h, position: t.data.len)

func `[]=`*[K: Keyable, V](t: var Table[K, V]; k: sink K; v: sink V) =
  ## Inserts or updates `k` with `v`.
  let hc = writeHash(t, k)
  let idx = rawGet(t, k, hc)
  if idx >= 0:
    t.data[idx][1] = v
  else:
    rawPut(t, k, v, hc)

func mgetOrPut*[K: Keyable, V](t: var Table[K, V]; k: sink K; v: sink V): var V =
  ## Returns `t[k]`, inserting `v` when `k` was missing; result is mutable.
  let hc = writeHash(t, k)
  var idx = rawGet(t, k, hc)
  if idx < 0:
    let oldLen = t.data.len
    rawPut(t, k, v, hc)
    idx = t.data.len-1
    # When the insert was refused, `data.len-1` names the pair before the one
    # asked for, so a reference to someone else's value would escape. Both tests
    # matter: `idx < 0` for a table that is still empty, and `len <= oldLen` for
    # a refusal that left a non-empty one. Keeping `idx < 0` explicit is also
    # what tells the contract prover that the index below is in range.
    if idx < 0 or t.data.len <= oldLen:
      raiseAssert "out of memory"
  result = t.data[idx][1]

func mgetOrPut*[K: Keyable, V: HasDefault](t: var Table[K, V];
    k: sink K): var V =
  mgetOrPut(t, k, default(V))

func len*[K, V](t: Table[K, V]): int {.inline.} =
  ## Number of key/value pairs stored in `t`.
  t.data.len

iterator pairs*[K, V](t: Table[K, V]): (lent K, lent V) =
  ## Yields every `(key, value)` stored in `t`.
  for i in 0 ..< t.data.len:
    yield (t.data[i][0], t.data[i][1])

iterator mpairs*[K, V](t: Table[K, V]): (lent K, var V) =
  ## Mutable variant of `pairs` (values can be updated in place).
  for i in 0 ..< t.data.len:
    yield (t.data[i][0], t.data[i][1])

iterator keys*[K, V](t: Table[K, V]): lent K =
  for i in 0 ..< t.data.len:
    yield t.data[i][0]

iterator values*[K, V](t: Table[K, V]): lent V =
  for i in 0 ..< t.data.len:
    yield t.data[i][1]

iterator mvalues*[K, V](t: var Table[K, V]): var V =
  for i in 0 ..< t.data.len:
    yield t.data[i][1]

func slotOf(s: seq[HashEntry]; h: Hash; position: int): int {.
    ensures: result < s.len.} =
  ## The index slot that holds `position`, found along `h`'s probe sequence,
  ## or -1 when no slot does.
  result = -1
  if s.len == 0: return
  var i = probeStart(h)
  while isIndexed(s[i and high(s).uint]):
    if s[i and high(s).uint].position == position:
      return int(i and high(s).uint)
    inc i

func removeSlot(s: var seq[HashEntry]; slot: int) {.
    requires: 0 <= slot and slot < s.len.} =
  ## Backward-shift deletion: empties `slot` and moves later entries of the
  ## probe run back into the gap, so no tombstone is needed. An entry may
  ## move to the gap only if its home slot is not cyclically within
  ## (gap, entry], or a lookup starting at its home would stop at the gap.
  let mask = s.len - 1
  var gap = slot
  var j = slot
  while true:
    j = (j + 1) and mask
    {.assume: 0 <= j and j < s.len.}
    if not isIndexed(s[j]): break
    let home = int(probeStart(s[j].fullhash) and uint(mask))
    let reachable = if gap <= j: gap < home and home <= j
                    else: gap < home or home <= j
    if not reachable:
      {.assume: 0 <= gap and gap < s.len.}
      s[gap] = s[j]
      gap = j
  {.assume: 0 <= gap and gap < s.len.}
  s[gap] = HashEntry()

func delAt[K: Keyable, V](t: var Table[K, V]; idx: int; hc: Hash) {.
    requires: 0 <= idx and idx < t.data.len.} =
  ## Swap-remove: the last pair moves into `idx`; one or two index slots change.
  let last = t.data.len - 1
  if t.hashes.len > 0:
    # hashed before the index is written: the move needs the slot of `last`
    let lastHash = if idx < last: hash(t.data[last][0]) else: hc
    let s = slotOf(t.hashes, hc, idx+1)
    if s >= 0: removeSlot(t.hashes, s)
    if idx < last:
      let m = slotOf(t.hashes, lastHash, last+1)
      if m >= 0: t.hashes[m].position = idx+1
  # writing `hashes` leaves `data` alone
  {.assume: last == t.data.len - 1.}
  if idx < last:
    swap t.data[idx], t.data[last]
  t.data.shrink(last)

func shiftDelAt[K: Keyable, V](t: var Table[K, V]; idx: int; hc: Hash) {.
    requires: 0 <= idx and idx < t.data.len.} =
  ## Order-preserving removal: later pairs shift down by one. O(n), but the
  ## index is repaired in place rather than rebuilt, so no key is re-hashed.
  let last = t.data.len - 1
  if t.hashes.len > 0:
    let s = slotOf(t.hashes, hc, idx+1)
    if s >= 0: removeSlot(t.hashes, s)
    for i in 0 ..< t.hashes.len:
      if t.hashes[i].position > idx+1: dec t.hashes[i].position
  # writing `hashes` leaves `data` alone
  {.assume: last == t.data.len - 1.}
  for j in idx ..< last:
    swap t.data[j], t.data[j+1]
  t.data.shrink(last)

func del*[K: Keyable, V](t: var Table[K, V]; k: K) =
  ## Removes `k` from `t`; does nothing when it is absent. Like `seq.del` this
  ## is O(1) and does not preserve the order: the last pair takes the place of
  ## the removed one. `OrderedTable.del` keeps the order.
  let hc = readHash(t, k)
  let idx = rawGet(t, k, hc)
  if idx < 0: return
  delAt(t, idx, hc)

func pop*[K: Keyable, V: HasDefault](t: var Table[K, V]; key: K; val: var V): bool =
  ## Removes `key` and stores its value in `val`. Like `del`, this moves the
  ## last pair into the removed one's place.
  let hc = readHash(t, key)
  let index = rawGet(t, key, hc)
  if index < 0:
    result = false
  else:
    val = move(t.data[index][1])
    # moving a value out leaves the length alone
    {.assume: index < t.data.len.}
    delAt(t, index, hc)
    result = true

func take*[K: Keyable, V: HasDefault](t: var Table[K, V]; key: K; val: var V): bool {.inline.} =
  pop(t, key, val)

func shiftDel[K: Keyable, V](t: var Table[K, V]; k: K) =
  let hc = readHash(t, k)
  let idx = rawGet(t, k, hc)
  if idx < 0: return
  shiftDelAt(t, idx, hc)

func shiftPop[K: Keyable, V: HasDefault](t: var Table[K, V]; key: K; val: var V): bool =
  let hc = readHash(t, key)
  let index = rawGet(t, key, hc)
  if index < 0:
    result = false
  else:
    val = move(t.data[index][1])
    # moving a value out leaves the length alone
    {.assume: index < t.data.len.}
    shiftDelAt(t, index, hc)
    result = true

func initTable*[K, V](initialSize = defaultInitialSize): Table[K, V] =
  ## Creates an empty table, reserving room for `initialSize` entries.
  ##
  ## The dense pair sequence can reserve capacity without exposing empty
  ## entries; the hash index is built lazily once the table outgrows the
  ## linear-scan threshold.
  Table[K, V](data: newSeqOfCap[(K, V)](initialSize), hashes: @[])

func toTable*[K: Keyable, V](pairs: openArray[(K, V)]): Table[K, V] =
  ## Creates a table containing `pairs`.
  result = initTable[K, V](pairs.len)
  for (key, val) in pairs:
    result[key] = val

func clear*[K, V](t: var Table[K, V]) =
  ## Remove all entries from `t`.
  t.data.shrink(0)
  t.hashes = @[]

func `$`*[K: Stringable, V: Stringable](t: Table[K, V]): string =
  if t.data.len == 0:
    return "{:}"
  result = "{"
  var first = true
  for i in 0 ..< t.data.len:
    if not first:
      result.add ", "
    first = false
    result.addQuoted t.data[i][0]
    result.add ": "
    result.addQuoted t.data[i][1]
  result.add "}"

func `==`*[K: Keyable, V: Equatable](s, t: Table[K, V]): bool =
  ## Content equality: insertion order and internal index layout do not matter.
  if s.data.len != t.data.len:
    return false
  for i in 0 ..< s.data.len:
    let hc = readHash(t, s.data[i][0])
    let idx = rawGet(t, s.data[i][0], hc)
    if idx < 0 or t.data[idx][1] != s.data[i][1]:
      return false
  true

# --------------------------- OrderedTable --------------------------------

func nextPowerOfTwo(x: int): int {.inline.} =
  result = 1
  while result < x:
    result = result shl 1

func slotsNeeded(count: int): int {.inline.} =
  ## Capacity for `count` entries, keeping at least four free slots. This is
  ## the same sizing rule as `mustRehash`.
  let wanted = if count < 0: 4 else: count div 2 + count + 4
  nextPowerOfTwo(wanted)

func initialProbe(hc: Hash; mask: int): int {.inline,
    requires: mask >= 0, ensures: 0 <= result and result <= mask.} =
  ## Home slot for `hc`; `mask` is one less than a power-of-two table size.
  result = int(hc and uint(mask))
  {.assume: 0 <= result and result <= mask.}

func nextProbe(h, mask: int): int {.inline, requires: mask >= 0,
    ensures: 0 <= result and result <= mask.} =
  result = (h + 1) and mask

func genHash[K: Hashable](key: K): Hash {.inline.} =
  result = hash(key)
  # A zero hash marks an empty slot, so real keys never carry one.
  if result == 0:
    result = 314159265'u

type
  OrderedTable*[K, V] = object ## Hash table that remembers insertion order.
    inner: Table[K, V]

func initOrderedTable*[K, V](
    initialSize = defaultInitialSize): OrderedTable[K, V] =
  ## Creates a new empty ordered table.
  result = OrderedTable[K, V](inner: initTable[K, V](initialSize))

func toOrderedTable*[K: Keyable, V](
    pairs: openArray[(K, V)]): OrderedTable[K, V] =
  ## Creates an ordered table containing `pairs`. A repeated key keeps its
  ## first position and its last value.
  result = OrderedTable[K, V](inner: toTable(pairs))

func `[]=`*[K: Keyable, V](t: var OrderedTable[K, V]; key: sink K;
                          val: sink V) =
  t.inner[key] = val

when defined(nimony):
  func `[]`*[K: Keyable, V](t: OrderedTable[K, V]; key: K): var V {.raises.} =
    ## Retrieves `key`'s value or raises `KeyError` when absent.
    t.inner[key]
else:
  func `[]`*[K, V](t: var OrderedTable[K, V]; key: K): var V {.raises.} =
    t.inner[key]

  func `[]`*[K, V](t: OrderedTable[K, V]; key: K): V {.raises.} =
    t.inner[key]

func hasKey*[K: Keyable, V](t: OrderedTable[K, V]; key: K): bool =
  t.inner.hasKey(key)

func contains*[K: Keyable, V](t: OrderedTable[K, V]; key: K): bool {.inline.} =
  t.inner.contains(key)

func hasKeyOrPut*[K: Keyable, V](t: var OrderedTable[K, V]; key: K;
                                val: V): bool =
  t.inner.hasKeyOrPut(key, val)

func getOrDefault*[K: Keyable, V: HasDefault](
    t: OrderedTable[K, V]; key: K): V =
  t.inner.getOrDefault(key)

func getOrDefault*[K: Keyable, V](t: OrderedTable[K, V]; key: K;
                                  fallback: V): V =
  t.inner.getOrDefault(key, fallback)

func getOrQuit*[K: Keyable, V](t: OrderedTable[K, V]; key: K): var V =
  t.inner.getOrQuit(key)

func mgetOrPut*[K: Keyable, V](t: var OrderedTable[K, V]; key: sink K;
                              val: sink V): var V =
  t.inner.mgetOrPut(key, val)

func mgetOrPut*[K: Keyable, V: HasDefault](t: var OrderedTable[K, V];
    key: sink K): var V =
  mgetOrPut(t, key, default(V))

func len*[K, V](t: OrderedTable[K, V]): int {.inline.} =
  t.inner.len

func del*[K: Keyable, V](t: var OrderedTable[K, V]; key: K) =
  ## Removes `key`; does nothing when it is absent. Keeps the order of the
  ## remaining pairs, which makes it O(n); `Table.del` is O(1).
  shiftDel(t.inner, key)

func pop*[K: Keyable, V: HasDefault](t: var OrderedTable[K, V]; key: K;
                         val: var V): bool =
  ## Removes `key` and stores its value in `val`, keeping the order.
  shiftPop(t.inner, key, val)

func take*[K: Keyable, V: HasDefault](t: var OrderedTable[K, V]; key: K;
                          val: var V): bool {.inline.} =
  pop(t, key, val)

func clear*[K, V](t: var OrderedTable[K, V]) =
  t.inner.clear()

proc sort*[K: Keyable, V](t: var OrderedTable[K, V];
    cmp: proc (x, y: (K, V)): int; order = SortOrder.Ascending) =
  ## Sorts the dense insertion-order sequence. Lookups still work afterwards.
  algorithm.sort(t.inner.data, cmp, order)
  rebuildHashPart(t.inner)

iterator pairs*[K, V](t: OrderedTable[K, V]): (lent K, lent V) =
  for i in 0 ..< t.inner.data.len:
    yield (t.inner.data[i][0], t.inner.data[i][1])

iterator mpairs*[K, V](t: var OrderedTable[K, V]): (lent K, var V) =
  for i in 0 ..< t.inner.data.len:
    yield (t.inner.data[i][0], t.inner.data[i][1])

iterator keys*[K, V](t: OrderedTable[K, V]): lent K =
  for i in 0 ..< t.inner.data.len:
    yield t.inner.data[i][0]

iterator values*[K, V](t: OrderedTable[K, V]): lent V =
  for i in 0 ..< t.inner.data.len:
    yield t.inner.data[i][1]

iterator mvalues*[K, V](t: var OrderedTable[K, V]): var V =
  for i in 0 ..< t.inner.data.len:
    yield t.inner.data[i][1]

func `$`*[K: Stringable, V: Stringable](t: OrderedTable[K, V]): string =
  result = $t.inner

func `==`*[K: Keyable, V: Equatable](s, t: OrderedTable[K, V]): bool =
  ## Ordered equality: both the contents and the order must match.
  if s.inner.data.len != t.inner.data.len:
    return false
  for i in 0 ..< s.inner.data.len:
    if s.inner.data[i][0] != t.inner.data[i][0] or
        s.inner.data[i][1] != t.inner.data[i][1]:
      return false
  true

# ----------------------------- CountTable --------------------------------

type
  CountEntry[K] = tuple[key: K, val: int]
  CountEntrySeq[K] = seq[CountEntry[K]]
  CountTable*[K] = object ## Hash table that counts the occurrences of keys.
    data: CountEntrySeq[K]
    counter: int
    isSorted: bool

func ctRawGet[K: Keyable](t: CountTable[K]; key: K): int =
  result = -1
  if t.data.len > 0:
    let mask = t.data.len - 1
    var h = initialProbe(genHash(key), mask)
    var searching = true
    while searching and 0 <= h and h < t.data.len and
        t.data[h].val != 0:
      if t.data[h].key == key:
        result = h
        searching = false
      else:
        h = nextProbe(h, mask)
    if searching:
      result = -1 - h

func ctRawInsert[K](data: var CountEntrySeq[K]; key: sink K; val: int;
                    h: int) {.requires: 0 <= h and h < data.len.} =
  data[h] = (key: key, val: val)

func ctInitImpl[K](t: var CountTable[K]; initialSize: int): bool =
  let correctSize = slotsNeeded(initialSize)
  var s = newSeq[CountEntry[K]](correctSize)
  if s.len < correctSize:
    return false
  t.data = s
  t.counter = 0
  t.isSorted = false
  true

func ctCheckIfInitialized[K](t: var CountTable[K]): bool =
  if t.data.len > 0:
    return true
  ctInitImpl(t, defaultInitialSize)

func ctEnlarge[K: Keyable and HasDefault](t: var CountTable[K]): bool =
  let oldLen = t.data.len
  if oldLen == 0:
    return false
  var n = newSeq[CountEntry[K]](oldLen * growthFactor)
  if n.len < oldLen * growthFactor:
    return false
  swap(t.data, n)
  let dataLen = t.data.len
  if dataLen == 0:
    return false
  let mask = dataLen - 1
  for i in 0 ..< n.len:
    if n[i].val != 0:
      var j = initialProbe(genHash(n[i].key), mask)
      while 0 <= j and j < t.data.len and
          t.data[j].val != 0:
        j = (j + 1) and mask
      let v = n[i].val
      {.assume: 0 <= j and j < t.data.len.}
      ctRawInsert(t.data, move(n[i].key), v, j)
  true

func putCount[K: Keyable and HasDefault](t: var CountTable[K]; key: K; val: int;
                          index: int): bool =
  ## Inserts a missing key with a positive count.
  var idx = index
  {.assume: t.data.len > t.counter.}
  if mustRehash(t.data.len, t.counter):
    if not ctEnlarge(t):
      return false
    idx = ctRawGet(t, key)
  idx = -1 - idx
  {.assume: 0 <= idx and idx < t.data.len.}
  ctRawInsert(t.data, key, val, idx)
  inc t.counter
  true

func clearEntry[K](e: var CountEntry[K]) {.inline.} =
  ## Empties a slot without needing `default(K)`: `val == 0` marks a slot as
  ## unused and its key is not read then, so the key only has to give up
  ## what it owns: `=destroy` then `=wasMoved`, not `move`, which would
  ## need `default(K)`.
  `=destroy`(e.key)
  `=wasMoved`(e.key)
  e.val = 0

func countDelIdx[K: Keyable and HasDefault](t: var CountTable[K]; i: int) =
  if i < 0 or i >= t.data.len:
    return
  let dataLen = t.data.len
  if dataLen == 0:
    return
  let mask = dataLen - 1
  var i = i
  dec t.counter
  block outer:
    while true:
      var j = i
      {.assume: 0 <= i and i < t.data.len.}
      clearEntry(t.data[i])
      while true:
        i = nextProbe(i, mask)
        {.assume: 0 <= i and i < t.data.len.}
        if t.data[i].val == 0:
          break outer
        let r = initialProbe(genHash(t.data[i].key), mask)
        if not ((i >= r and r > j) or (r > j and j > i) or (j > i and i >= r)):
          break
      {.assume: 0 <= j and j < t.data.len.}
      t.data[j] = move(t.data[i])

func initCountTable*[K](initialSize = defaultInitialSize): CountTable[K] =
  ## Creates a new empty count table.
  result = CountTable[K](
      data: default(CountEntrySeq[K]), counter: 0, isSorted: false)
  discard ctInitImpl(result, initialSize)

func toCountTable*[K: Keyable and HasDefault](keys: openArray[K]): CountTable[K] =
  ## Counts how often each element of `keys` occurs.
  result = initCountTable[K](keys.len)
  for key in keys:
    result.inc(key)

func `[]`*[K: Keyable](t: CountTable[K]; key: K): int =
  ## Returns the count of `key`, or zero when absent.
  assert(not t.isSorted, "CountTable must not be used after sorting")
  let index = ctRawGet(t, key)
  if index >= 0:
    {.assume: 0 <= index and index < t.data.len.}
    t.data[index].val
  else:
    0

func `[]=`*[K: Keyable and HasDefault](t: var CountTable[K]; key: K; val: int) =
  assert(not t.isSorted, "CountTable must not be used after sorting")
  assert(val >= 0, "CountTable values must be non-negative")
  if val == 0:
    t.del(key)
    return
  if not ctCheckIfInitialized(t):
    return
  let index = ctRawGet(t, key)
  if index >= 0:
    {.assume: 0 <= index and index < t.data.len.}
    t.data[index].val = val
  else:
    discard putCount(t, key, val, index)

func inc*[K: Keyable and HasDefault](t: var CountTable[K]; key: K; val = 1) =
  ## Increments `t[key]` by `val`.
  assert(not t.isSorted, "CountTable must not be used after sorting")
  if not ctCheckIfInitialized(t):
    return
  let index = ctRawGet(t, key)
  if index >= 0:
    {.assume: 0 <= index and index < t.data.len.}
    let next = t.data[index].val + val
    if next == 0:
      countDelIdx(t, index)
    else:
      t.data[index].val = next
  elif val != 0:
    discard putCount(t, key, val, index)

func len*[K](t: CountTable[K]): int {.inline.} =
  t.counter

func smallest*[K](t: CountTable[K]): CountEntry[K] =
  assert(t.len > 0, "counttable is empty")
  var minIdx = -1
  for h in 0 ..< t.data.len:
    if t.data[h].val > 0:
      if minIdx < 0:
        minIdx = h
      else:
        {.assume: 0 <= minIdx and minIdx < t.data.len.}
        if t.data[minIdx].val > t.data[h].val:
          minIdx = h
  {.assume: 0 <= minIdx and minIdx < t.data.len.}
  result = (t.data[minIdx].key, t.data[minIdx].val)

func largest*[K](t: CountTable[K]): CountEntry[K] =
  assert(t.len > 0, "counttable is empty")
  {.assume: t.data.len > 0.}
  var maxIdx = 0
  {.assume: maxIdx < t.data.len.}
  for h in 1 ..< t.data.len:
    {.assume: 0 <= maxIdx and maxIdx < t.data.len.}
    if t.data[maxIdx].val < t.data[h].val:
      maxIdx = h
  {.assume: 0 <= maxIdx and maxIdx < t.data.len.}
  result = (t.data[maxIdx].key, t.data[maxIdx].val)

func hasKey*[K: Keyable](t: CountTable[K]; key: K): bool =
  assert(not t.isSorted, "CountTable must not be used after sorting")
  ctRawGet(t, key) >= 0

func contains*[K: Keyable](t: CountTable[K]; key: K): bool {.inline.} =
  hasKey(t, key)

func getOrDefault*[K: Keyable](t: CountTable[K]; key: K; def = 0): int =
  let index = ctRawGet(t, key)
  if index >= 0:
    {.assume: 0 <= index and index < t.data.len.}
    t.data[index].val
  else:
    def

func del*[K: Keyable and HasDefault](t: var CountTable[K]; key: K) =
  ## Removes `key`; does nothing when it is absent.
  if t.data.len == 0:
    return
  let mask = t.data.len - 1
  var h = initialProbe(genHash(key), mask)
  {.assume: 0 <= h and h < t.data.len.}
  while 0 <= h and h < t.data.len and t.data[h].val != 0:
    if t.data[h].key == key:
      countDelIdx(t, h)
      return
    h = nextProbe(h, mask)
    {.assume: 0 <= h and h < t.data.len.}

func pop*[K: Keyable and HasDefault](t: var CountTable[K]; key: K; val: var int): bool =
  let index = ctRawGet(t, key)
  if index < 0:
    return false
  {.assume: 0 <= index and index < t.data.len.}
  val = t.data[index].val
  countDelIdx(t, index)
  true

func clear*[K](t: var CountTable[K]) =
  for i in 0 ..< t.data.len:
    clearEntry(t.data[i])
  t.counter = 0
  t.isSorted = false

func ctCmp[K](a, b: CountEntry[K]): int =
  if a.val < b.val: -1
  elif a.val > b.val: 1
  else: 0

proc sort*[K](t: var CountTable[K]; order = SortOrder.Descending) =
  ## Sorts by count. Once sorted, the table must not be modified.
  algorithm.sort(t.data, proc (x, y: CountEntry[K]): int = ctCmp(x, y), order)
  t.isSorted = true

proc merge*[K: Keyable and HasDefault](s: var CountTable[K]; t: CountTable[K]) =
  assert(not s.isSorted, "CountTable must not be used after sorting")
  for h in 0 ..< t.data.len:
    if t.data[h].val != 0:
      s.inc(t.data[h].key, t.data[h].val)

iterator pairs*[K](t: CountTable[K]): (lent K, int) =
  for h in 0 ..< t.data.len:
    if t.data[h].val != 0:
      yield (t.data[h].key, t.data[h].val)

iterator mpairs*[K](t: var CountTable[K]): (lent K, var int) =
  for h in 0 ..< t.data.len:
    if t.data[h].val != 0:
      yield (t.data[h].key, t.data[h].val)

iterator keys*[K](t: CountTable[K]): lent K =
  for h in 0 ..< t.data.len:
    if t.data[h].val != 0:
      yield t.data[h].key

iterator values*[K](t: CountTable[K]): int =
  for h in 0 ..< t.data.len:
    if t.data[h].val != 0:
      yield t.data[h].val

iterator mvalues*[K](t: var CountTable[K]): var int =
  for h in 0 ..< t.data.len:
    if t.data[h].val != 0:
      yield t.data[h].val

func `$`*[K: Stringable](t: CountTable[K]): string =
  if t.counter == 0:
    return "{:}"
  result = "{"
  var first = true
  for h in 0 ..< t.data.len:
    if t.data[h].val != 0:
      if not first:
        result.add ", "
      first = false
      result.addQuoted t.data[h].key
      result.add ": "
      result.addQuoted t.data[h].val
  result.add "}"

func `==`*[K: Keyable](s, t: CountTable[K]): bool =
  if s.counter != t.counter:
    return false
  if s.counter == 0:
    return true
  if t.data.len == 0:
    return false
  let mask = t.data.len - 1
  for h in 0 ..< s.data.len:
    if s.data[h].val != 0:
      let hc = genHash(s.data[h].key)
      var i = initialProbe(hc, mask)
      var found = false
      while 0 <= i and i < t.data.len and t.data[i].val != 0:
        if t.data[i].key == s.data[h].key:
          if t.data[i].val != s.data[h].val:
            return false
          found = true
          break
        i = nextProbe(i, mask)
      if not found:
        return false
  true

when isMainModule:
  import std/syncio

  var tab: Table[string, int] = initTable[string, int]()
  for i in 0..<1000:
    tab[$i] = i
    assert hasKey(tab, $i)
    assert not hasKey(tab, $(i+1))
    assert tab[$i] == i
  #echo tab.data
  #echo tab.hashes
  assert tab.hasKey("100")
  echo tab.getOrDefault("500")
  echo tab["600"]
  tab.mgetOrPut("abc", -12) = -24
  echo tab["abc"]
