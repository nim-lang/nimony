## Openarray implementation.

{.feature: "lenientnils".}

type
  openArray*[T] {.view.} = object
    a: ptr UncheckedArray[T]
    len: int

  MutOpenArray*[T] {.view.} = object
    ## An `openArray` whose elements can be written. `var openArray[T]` is
    ## another spelling of `MutOpenArray[T]`. It converts to an `openArray`,
    ## never the other way round.
    a: ptr UncheckedArray[T]
    len: int

func `[]`*[T](x: openArray[T]; idx: int): lent T {.inline, requires: idx >= 0 and idx < x.len.} =
  result = x.a[idx]

func `[]`*[T](x: MutOpenArray[T]; idx: int): var T {.inline, linear, requires: idx >= 0 and idx < x.len.} =
  {.cast(noSideEffect).}: result = x.a[idx]

func `[]=`*[T](x: MutOpenArray[T]; i: int; elem: sink T) {.inline, linear, requires: i >= 0 and i < x.len.} =
  (x[i]) = elem

func high*[T](a: openArray[T]): int {.inline.} = len(a) - 1
func low*[T](a: openArray[T]): int {.inline.} = 0
func len*[T](a: openArray[T]): int {.inline, ensures: (0 <= result and result <= MaxContainerLen).} =
  result = a.len
  # a view is made from a container's length, or by `viewLen`: either way
  # within `0 .. MaxContainerLen`
  {.assume: 0 <= result and result <= MaxContainerLen.}

func len*[T](a: MutOpenArray[T]): int {.inline, ensures: (0 <= result and result <= MaxContainerLen).} =
  result = a.len
  {.assume: 0 <= result and result <= MaxContainerLen.}

# special cased in compiler as "toOpenArray.0.<system suffix>" for empty array type inference:
converter toOpenArray*[I, T](x {.byref.}: array[I, T]): openArray[T] {.inline, establishesBorrow,
    ensures: len(result) == len(x).} =
  if len(x) == 0:
    result = openArray[T](a: nil, len: 0)
  else:
    result = openArray[T](a: cast[ptr UncheckedArray[T]](addr(x)), len: len(x))
  # the view covers the whole array; the prover does not read constructor fields
  {.assume: len(result) == len(x).}

# special cased in compiler as "toOpenArray.1.<system suffix>" for empty seq type inference:
converter toOpenArray*[T](s: seq[T]): openArray[T] {.inline, establishesBorrow,
    ensures: len(result) == len(s).} =
  result = openArray[T](a: rawData(s), len: s.len)
  {.assume: len(result) == len(s).}

# A string's buffer is copy-on-write, so it may be shared with other strings or
# be a literal's static storage (#2924): there is no `toMutOpenArray` for it.
converter toOpenArray*(s {.byref.}: string): openArray[char] {.inline, establishesBorrow,
    ensures: len(result) == len(s).} =
  result = openArray[char](a: readRawData(s), len: s.len)
  {.assume: len(result) == len(s).}

converter toOpenArray*[T](x: MutOpenArray[T]): openArray[T] {.inline, establishesBorrow,
    ensures: len(result) == len(x).} =
  result = openArray[T](a: x.a, len: x.len)
  {.assume: len(result) == len(x).}

converter toMutOpenArray*[I, T](x: var array[I, T]): MutOpenArray[T] {.inline, establishesBorrow,
    ensures: len(result) == len(x).} =
  if len(x) == 0:
    result = MutOpenArray[T](a: nil, len: 0)
  else:
    result = MutOpenArray[T](a: cast[ptr UncheckedArray[T]](addr(x)), len: len(x))
  {.assume: len(result) == len(x).}

converter toMutOpenArray*[T](s: var seq[T]): MutOpenArray[T] {.inline, establishesBorrow,
    ensures: len(result) == len(s) and len(s) == old(len(s)).} =
  result = MutOpenArray[T](a: rawData(s), len: s.len)
  {.assume: len(result) == len(s).}

type
  Equatable* = concept
    func `==`(a, b: Self): bool

func find*[T: Equatable](a: openArray[T]; elem: T): int =
  var i = 0
  while i < len(a):
    if a[i] == elem: return i
    inc i
  return -1

func contains*[T: Equatable](a: openArray[T]; elem: T): bool {.inline.} =
  find(a, elem) >= 0

iterator items*[T](a: openArray[T]): lent T =
  var i = 0
  while i < len(a):
    yield a[i]
    inc i

iterator mitems*[T](a: MutOpenArray[T]): var T =
  var i = 0
  while i < len(a):
    yield a[i]
    inc i

iterator pairs*[T](a: openArray[T]): (int, lent T) =
  var i = 0
  while i < len(a):
    yield (i, a[i])
    inc i

iterator mpairs*[T](a: MutOpenArray[T]): (int, var T) =
  var i = 0
  while i < len(a):
    yield (i, a[i])
    inc i

func `==`*[T: Equatable](a, b: openArray[T]): bool =
  if a.len == b.len:
    for i in 0..<a.len:
      if a[i] != b[i]: return false
    return true
  return false

func viewLen(first, last: int): int =
  ## The length of the view `first .. last`: empty for `last < first`, and a
  ## view no memory can hold — longer than `MaxContainerLen`, or a span whose
  ## length wraps — is reported like an exhausted heap and is empty too. So
  ## every openArray's `len` lies in `0 .. MaxContainerLen`, as for the
  ## containers.
  if last < first: return 0
  # `last >= first`, so the distance is exact as a `uint`
  let d = uint(last) - uint(first)
  if d >= uint(MaxContainerLen):
    {.cast(noSideEffect).}:
      oomHandler high(int)
    result = 0
  else:
    result = int(d) + 1

# no `establishesBorrow` here: the view is built from a raw pointer, so there is
# no owner to borrow from and the caller is on its own for the lifetime.
func toOpenArray*[T](x: ptr UncheckedArray[T]; first, last: int): openArray[T] =
  openArray[T](a: cast[ptr UncheckedArray[T]](cast[uint](x) + uint(first * sizeof(T))), len: viewLen(first, last))

func viewOf[T](x: openArray[T]; first, last, lo: int): openArray[T] {.establishesBorrow.} =
  ## The view of the positions `first .. last` of `x`. `lo` is the index of the
  ## first element, which only the error message needs.
  # Nim 2's check: any view but the empty `first == last + 1` must lie within `x`
  # (the difference is taken as `uint`, where `last - first` could overflow).
  when not defined(danger):
    if uint(last) - uint(first) != high(uint) and
        (first < 0 or first >= x.len or last < 0 or last >= x.len):
      {.cast(noSideEffect).}:
        raiseViewIndexError(first + lo, last + lo, lo, x.len - 1 + lo)
  openArray[T](a: cast[ptr UncheckedArray[T]](cast[uint](x.a) + uint(first * sizeof(T))), len: viewLen(first, last))

func toOpenArray*[T](x: openArray[T]; first, last: int): openArray[T] {.inline, establishesBorrow.} =
  viewOf(x, first, last, 0)

# `first` and `last` are indices of `I`, as in `x[i]`, not positions from 0.
func toOpenArray*[I, T](x {.byref.}: array[I, T]; first, last: int): openArray[T] {.inline,
    establishesBorrow.} =
  let lo = int(low(x))
  viewOf(toOpenArray(x), first - lo, last - lo, lo)

func toOpenArray*[I: enum|char|bool, T](x {.byref.}: array[I, T]; first, last: I): openArray[T] {.inline,
    establishesBorrow.} =
  let lo = ord(low(x))
  viewOf(toOpenArray(x), ord(first) - lo, ord(last) - lo, lo)

func toMutOpenArray*[T](x: ptr UncheckedArray[T]; first, last: int): MutOpenArray[T] =
  let v = toOpenArray(x, first, last)
  MutOpenArray[T](a: v.a, len: v.len)

func toMutOpenArray*[T](x: MutOpenArray[T]; first, last: int): MutOpenArray[T] {.inline, establishesBorrow.} =
  let v = viewOf(toOpenArray(x), first, last, 0)
  MutOpenArray[T](a: v.a, len: v.len)

func toMutOpenArray*[T](x: var seq[T]; first, last: int): MutOpenArray[T] {.inline, establishesBorrow.} =
  let v = viewOf(toOpenArray(x), first, last, 0)
  MutOpenArray[T](a: v.a, len: v.len)

func toMutOpenArray*[I, T](x: var array[I, T]; first, last: int): MutOpenArray[T] {.inline,
    establishesBorrow.} =
  let lo = int(low(x))
  let v = viewOf(toOpenArray(x), first - lo, last - lo, lo)
  MutOpenArray[T](a: v.a, len: v.len)

func `@`*[T](a: openArray[T]): seq[T] {.nodestroy.} =
  ## Turns an *openArray* into a sequence.
  ##
  ## This is not as efficient as turning a fixed length array into a sequence
  ## as it always copies every element of `a`.
  result = newSeqUninit[T](a.len)
  if result.data != nil:
    for i in 0 .. a.high:
      {.cast(noSideEffect).}:
        (result.data[i]) = `=dup`(a[i])

when not defined(nimonyPlugin): # the plugin itself is compiled without it
  template contains*[I; T: Equatable](a: array[I, T]; elem: T): bool {.plugin: "../deps/inarray".}
    ## `x in [a, b, c]` becomes `x == a or x == b or x == c`.
