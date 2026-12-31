# seq implementation.

{.feature: "lenientnils".}

type
  seq*[T] = object ## Built-in growable sequence type.
    len: int
    data: ptr UncheckedArray[T]

func capInBytes[T](s: seq[T]): int {.inline.} =
  result = if s.data != nil: allocatedSize(s.data) else: 0

# A collector that traces concurrently with the mutators (`system/yrc`) must
# not read a buffer that is being reallocated or freed, nor a `len` that runs
# ahead of the initialized slots. Such a runtime declares `nimSeqFenceEnter`/
# `nimSeqFenceExit` (reentrant; a collection waits for open fences, a fence
# waits for a running collection) and every operation below that frees,
# moves or grows the buffer takes it -- only for element types the collector
# traces at all. Any other runtime compiles this to nothing.

func seqFenceEnter[T](): bool {.inline.} =
  when declared(nimSeqFenceEnter):
    result = nimCanFormCycles(T)
    if result:
      {.cast(noSideEffect).}:
        nimSeqFenceEnter()
  else:
    result = false

func seqFenceExit(fenced: bool) {.inline.} =
  when declared(nimSeqFenceExit):
    if fenced:
      {.cast(noSideEffect).}:
        nimSeqFenceExit()

func `=destroy`*[T](s: seq[T]) =
  if s.data != nil:
    var i = 0
    while i < s.len:
      `=destroy`(s.data[i])
      inc i
    let fenced = seqFenceEnter[T]()
    dealloc s.data
    seqFenceExit fenced

func `=trace`*[T](s: var seq[T]; env: pointer) =
  ## The buffer is owned, so its elements are edges the cycle collector
  ## follows. The compiler calls this only when `T` holds such an edge (a ref
  ## that can form a cycle), so `seq[int]` costs nothing. `data` and `len`
  ## are read once: see the fence above.
  let d = s.data
  if d != nil:
    let L = s.len
    var i = 0
    while i < L:
      `=trace`(d[i], env)
      inc i

func `=wasMoved`*[T](s: var seq[T]) {.inline.} =
  s.len = 0
  s.data = nil

func memSizeInBytes[T](size: int): int {.inline.} =
  {.keepOverflowFlag.}:
    result = size * sizeof(T)
    if overflowFlag() or size > MaxContainerLen:
      # When required memory size is overflowed, cause out of memory. So does a
      # count past `MaxContainerLen`, which is what bounds every `len`.
      result = high(int)

func newSeq*[T](): seq[T] {.nodestroy, inline.} =
  ## Creates an empty sequence. No element is made, so `T` needs no default
  ## value: a `seq` of a not-nil ref starts empty and grows by `add`.
  result = seq[T](len: 0, data: nil)

func newSeq*[T: HasDefault](size: int): seq[T] {.requires: (size >= 0), nodestroy.} =
  ## Creates a new sequence of length `size` with default-initialized elements.
  if size == 0:
    result = seq[T](len: size, data: nil)
  else:
    let memSize = memSizeInBytes[T](size)
    result = seq[T](len: size, data: cast[ptr UncheckedArray[T]](alloc(memSize)))
    if result.data != nil:
      var i = 0
      while i < size:
        {.cast(noSideEffect).}:
          (result.data[i]) = default(T)
        inc i
    else:
      result.len = 0
      {.cast(noSideEffect).}:
        oomHandler memSize

func newSeqOf*[T](size: int; initValue: T): seq[T] {.requires: (size >= 0), nodestroy.} =
  ## Creates a new sequence of length `size` where every slot is `initValue`.
  if size == 0:
    result = seq[T](len: size, data: nil)
  else:
    let memSize = memSizeInBytes[T](size)
    result = seq[T](len: size, data: cast[ptr UncheckedArray[T]](alloc(memSize)))
    if result.data != nil:
      var i = 0
      while i < size:
        {.cast(noSideEffect).}:
          (result.data[i]) = `=dup`(initValue)
        inc i
    else:
      result.len = 0
      {.cast(noSideEffect).}:
        oomHandler memSize

func newSeqUninit*[T](size: int): seq[T] {.requires: (size >= 0), nodestroy, inline,
    semantics: "newSeqUninit".} =
  ## Creates a new sequence of length `size` without initializing elements (unsafe unless you fill them).
  if size == 0:
    result = seq[T](len: size, data: nil)
  else:
    let memSize = memSizeInBytes[T](size)
    result = seq[T](len: size, data: cast[ptr UncheckedArray[T]](alloc(memSize)))
    if result.data != nil:
      discard "leave uninitialized"
    else:
      result.len = 0
      {.cast(noSideEffect).}:
        oomHandler memSize

func newSeqOfCap*[T](cap: int): seq[T] {.nodestroy, inline.} =
  if cap <= 0:
    result = seq[T](len: 0, data: nil)
  else:
    let memSize = memSizeInBytes[T](cap)
    result = seq[T](len: 0, data: cast[ptr UncheckedArray[T]](alloc(memSize)))
    if result.data == nil:
      {.cast(noSideEffect).}:
        oomHandler memSize

template default*[T](x: typedesc[seq[T]]): seq[T] = newSeqUninit[T](0)

func `=dup`*[T](a: seq[T]): seq[T] {.nodestroy.} =
  # `len(a)`, not the field: its `.ensures` proves `newSeqUninit`'s contract
  result = newSeqUninit[T](len(a))
  # Bounded by the result's length: a refused allocation leaves `result` empty
  # with no buffer (and `oomHandler` called), and then nothing is copied.
  var i = 0
  while i < result.len:
    {.cast(noSideEffect).}:
      (result.data[i]) = `=dup`(a.data[i])
    inc i

func recalcCap(oldCap, addedElements: int): int {.inline.} =
  {.keepOverflowFlag.}:
    let requiredLen = oldCap + addedElements
    if overflowFlag():
      result = high(int)
    else:
      result = oldCap + (oldCap shr 1)
      if overflowFlag():
        result = requiredLen
      else:
        result = max(result, requiredLen)
      # growing by half must not be what pushes a valid length over the limit
      if result > MaxContainerLen and requiredLen <= MaxContainerLen:
        result = MaxContainerLen

func resize[T](dest: var seq[T]; addedElements: int): bool {.nodestroy.} =
  let oldCap = dest.capInBytes div sizeof(T)
  let newCap = recalcCap(oldCap, addedElements)
  let memSize = memSizeInBytes[T](newCap)
  let p = cast[ptr UncheckedArray[T]](realloc(dest.data, memSize))
  if p == nil:
    # A failed `realloc` leaves the original block allocated and untouched, so
    # keep it: the growth simply did not happen and `dest` is still exactly the
    # seq it was. Overwriting `dest.data` with `nil` would leak that block and
    # lose every element with it -- truncating the caller's data to nothing is
    # the worst possible answer to being out of memory, and both callers
    # (`add`, `growUnsafe`) already bail on `false`.
    {.cast(noSideEffect).}:
      oomHandler memSize
    result = false
  else:
    dest.data = p
    result = true

func copyImpl[T](dest: var seq[T]; src: seq[T]) {.nodestroy.} =
  if dest.data == src.data and dest.len == src.len: return
  if src.len < dest.len:
    var i = src.len
    while i < dest.len:
      `=destroy`(dest.data[i])
      inc i
  elif dest.capInBytes < src.len * sizeof(T):
    let oldCap = dest.capInBytes div sizeof(T)
    let newCap = recalcCap(oldCap, src.len - oldCap)
    let memSize = memSizeInBytes[T](newCap)
    let p = cast[ptr UncheckedArray[T]](realloc(dest.data, memSize))
    if p == nil:
      # As in `resize`: the old block survives a failed `realloc`, so `dest`
      # keeps it and stays a valid seq holding its previous contents. The copy
      # did not happen; dropping the pointer would leak and truncate.
      {.cast(noSideEffect).}:
        oomHandler memSize
      return
    dest.data = p
  let oldLen = dest.len
  dest.len = src.len
  var i = 0
  while i < min(oldLen, dest.len):
    {.cast(noSideEffect).}: `=copy`(dest.data[i], src.data[i])
    inc i
  while i < dest.len:
    {.cast(noSideEffect).}: dest.data[i] = `=dup`(src.data[i])
    inc i

func `=copy`*[T](dest: var seq[T]; src: seq[T]) {.nodestroy.} =
  let fenced = seqFenceEnter[T]()
  copyImpl(dest, src)
  seqFenceExit fenced

func add*[T](s: var seq[T]; elem: sink T) {.inline, nodestroy.} =
  ## Appends `elem` to the end of `s`, growing storage if necessary.
  let fenced = seqFenceEnter[T]()
  let L = s.len
  if s.capInBytes < (L * sizeof(T)) + sizeof(T) and not resize(s, 1):
    seqFenceExit fenced
    # It is our responsibility to destroy the `sink` element if
    # it could not be added:
    `=destroy`(elem)
  else:
    {.cast(noSideEffect).}: (s.data[L]) = elem
    inc s.len
    seqFenceExit fenced

func len*[T](s: seq[T]): int {.inline, ensures: (0 <= result and result <= MaxContainerLen).} =
  ## Number of elements in `s`.
  result = s.len
  # every write to the `len` field stores a non-negative count within the
  # capacity, and no buffer holds more than `MaxContainerLen` elements
  # (`memSizeInBytes`): the bound is what keeps `i + n` from wrapping (#2840)
  {.assume: 0 <= result and result <= MaxContainerLen.}

func rawData*[T](s: seq[T]): ptr UncheckedArray[T] {.inline.} =
  ## Unchecked pointer to `s`'s element storage (valid for `0 ..< s.len`).
  result = s.data

func `[]`*[T](s: seq[T]; i: int): var T {.requires: (i < s.len and i >= 0), inline, linear.} =
  {.cast(noSideEffect).}: result = s.data[i]

func `[]=`*[T](s: var seq[T]; i: int; elem: sink T) {.requires: (i < s.len and i >= 0),
    ensures: s.len == old(s.len), inline, linear.} =
  {.cast(noSideEffect).}: (s.data[i]) = elem
  # the element storage never overlaps the seq's own `len`, which a write
  # through the `data` pointer may reach as far as the prover can tell
  {.assume: s.len == old(s.len).}

func `[]`*[T](s: seq[T]; i: uint): var T {.requires: (i < s.len.uint), inline, linear.} =
  {.cast(noSideEffect).}: result = s.data[int i]

func `[]=`*[T](s: var seq[T]; i: uint; elem: sink T) {.requires: (i < s.len.uint),
    ensures: s.len == old(s.len), inline, linear.} =
  {.cast(noSideEffect).}: (s.data[int i]) = elem
  {.assume: s.len == old(s.len).}

func `@`*[I, T](a: sink array[I, T]): seq[T] {.nodestroy, semantics: "arrayToSeq".} =
  ## Moves an array into a new sequence (`@[1,2]` builds `seq` literals via
  ## array constructors); the copies, if any, happen at the call site.
  result = newSeqUninit[T](a.len)
  if result.data != nil:
    # The bound is the array's length, not the seq's: `a.len` is a compile-time
    # constant and bounds the index into `a`, where `result.len` says nothing about the
    # array's index range. The two are equal on this path — `data != nil` means
    # the allocation of `a.len` elements succeeded — so this is the same loop,
    # stated so that the index is provable.
    var i = 0
    while i < a.len:
      {.cast(noSideEffect).}:
        (result.data[i]) = a[i + low(a).int]
      inc i
  else:
    # out of memory: what was not moved must still be destroyed
    `=destroy`(a)

# special cased in compiler as "@.1.<system suffix>" for empty seq type inference:
template `@`*[T](a: array[0, T]): seq[T] =
  ## Empty-array overload used with typed empty literals such as `@[]`.
  newSeqUninit[T](0)

func del*[T](s: var seq[T]; idx: int) {.requires: (idx >= 0 and idx < len(s)), nodestroy.} =
  ## Deletes index `idx` in amortized O(1) by swapping in the last element (may reorder tail).
  let L = s.len
  `=destroy`(s.data[idx])
  if idx != L-1:
    {.cast(noSideEffect).}: (s.data[idx]) = s.data[L-1]
  dec s.len

func addUnique*[T: Equatable](s: var seq[T]; x: sink T) =
  ## Append `x` to `s` only if no existing element equals it.
  for i in 0 ..< s.len:
    if s[i] == x: return
  s.add x

func shrink*[T](s: var seq[T]; newLen: int) {.requires: (newLen <= len(s) and newLen >= 0).} =
  ## Drops trailing elements so length becomes `newLen`, destroying removed slots.
  ## `newLen` must not exceed the current length; use `grow` or `setLen` to extend.
  let fenced = seqFenceEnter[T]()
  var i = s.len-1
  while i >= newLen:
    `=destroy`(s.data[i])
    dec i
  s.len = newLen
  seqFenceExit fenced

func growUnsafeImpl[T](s: var seq[T]; newLen: int) =
  {.keepOverflowFlag.}:
    let newSize = newLen * sizeof(T)
    if overflowFlag() or newLen > MaxContainerLen:
      {.cast(noSideEffect).}:
        oomHandler high(int)
      return
  if s.capInBytes < newSize:
    if not resize(s, newLen - s.len): return
  s.len = newLen

func growUnsafe*[T](s: var seq[T]; newLen: int) {.requires: (newLen >= len(s)).} =
  ## Grows length to `newLen` without constructing new slots (unsafe unless initialized afterward).
  let fenced = seqFenceEnter[T]()
  growUnsafeImpl(s, newLen)
  seqFenceExit fenced

func grow*[T](s: var seq[T]; newLen: int; val: T) {.requires: (newLen >= len(s)), nodestroy.} =
  ## Extends `s` to length `newLen`, filling new slots with copies of `val`.
  ## `newLen` must not be below the current length; use `shrink` to drop elements.
  let fenced = seqFenceEnter[T]()
  var i = s.len
  growUnsafeImpl(s, newLen)
  # `growUnsafe` leaves the length alone when it could not allocate, and the
  # seq keeps its old (smaller) buffer -- so the refusal must be read off the
  # length. Testing `s.data == nil` instead would see a perfectly good buffer
  # and fill `newLen` slots into storage that never grew.
  if s.len >= newLen:
    while i < newLen:
      {.cast(noSideEffect).}: (s.data[i]) = `=dup`(val)
      inc i
  seqFenceExit fenced

func setLenUnsafe*[T](s: var seq[T]; newLen: int) {.requires: (newLen >= 0), nodestroy.} =
  ## Sets length to `newLen`, shrinking or growing as needed without constructing new slots
  ## (unsafe unless initialized afterward).
  if newLen < s.len:
    shrink(s, newLen)
  else:
    let fenced = seqFenceEnter[T]()
    growUnsafeImpl(s, newLen)
    seqFenceExit fenced

func setLen*[T: HasDefault](s: var seq[T]; newLen: int) {.requires: (newLen >= 0), nodestroy.} =
  ## Sets length to `newLen`, shrinking or default-growing as needed (`grow`/`shrink` are often clearer).
  if newLen < s.len:
    shrink(s, newLen)
  else:
    let fenced = seqFenceEnter[T]()
    var i = s.len
    growUnsafeImpl(s, newLen)
    if s.len >= newLen: # else out of memory; see `grow`
      while i < newLen:
        {.cast(noSideEffect).}: (s.data[i]) = default(T)
        inc i
    seqFenceExit fenced

func newSeq*[T: HasDefault](s: out seq[T]; newLen: int) {.requires: (newLen >= 0), nodestroy, inline.} =
  s = newSeq[T](newLen)

func high*[T](s: seq[T]): int {.inline.} =
  ## Highest valid index (`len-1`), or `-1` when empty.
  # `len(s)`, not the field: its `.ensures` is what keeps the `- 1` from
  # wrapping for the prover
  len(s) - 1
func low*[T](s: seq[T]): int {.inline.} =
  ## Lowest valid index (`0` for sequences).
  0

func pop*[T](s: var seq[T]): T {.requires: (s.len > 0), ensures: s.len == old(s.len) - 1,
    inline, nodestroy.} =
  ## Removes and returns the last element.
  let L = s.len-1
  result = s[L]
  s.len = L

func delete*[T](s: var seq[T]; idx: int) {.requires: (idx >= 0 and idx < s.len), nodestroy.} =
  ## Deletes index `idx`, shifting subsequent elements down by one so order is
  ## preserved (O(n)). Unlike `del`, which reorders the tail in O(1).
  let L = s.len
  `=destroy`(s.data[idx])
  var i = idx
  while i < L-1:
    {.cast(noSideEffect).}: (s.data[i]) = s.data[i+1]
    inc i
  dec s.len

func moveAllInto[T](dest: var seq[T]; src: var seq[T]) {.nodestroy.} =
  ## Appends `src`'s elements to `dest` bitwise and leaves `src` empty. `src`
  ## keeps its buffer, which its `=destroy` frees. No `move`, so no
  ## `HasDefault`: a slot that was taken out of is past `src.len` and dead.
  ## The fence covers the window in which both seqs show the same elements.
  let fenced = seqFenceEnter[T]()
  let L = src.len
  var i = 0
  while i < L:
    dest.add src.data[i]
    inc i
  src.len = 0
  seqFenceExit fenced

func `&`*[T](x, y: sink seq[T]): seq[T] =
  ## Concatenates two sequences.
  result = newSeqOfCap[T](x.len + y.len)
  moveAllInto result, x
  moveAllInto result, y

func `&`*[T](x: sink seq[T]; y: sink T): seq[T] =
  ## Appends element `y` to the end of the sequence.
  result = newSeqOfCap[T](x.len + 1)
  moveAllInto result, x
  result.add y

func `&`*[T](x: sink T; y: sink seq[T]): seq[T] =
  ## Prepends the element `x` to the beginning of the sequence.
  result = newSeqOfCap[T](y.len + 1)
  result.add x
  moveAllInto result, y
