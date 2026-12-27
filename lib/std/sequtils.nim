#
#
#            Nim's Runtime Library
#        (c) Copyright 2024 Nim contributors
#
#    See the file "copying.txt", included in this
#    distribution, for details about the copyright.
#

## Operations on sequences (and `openArray`s), in the spirit of functional
## programming: `map`, `filter`, `zip`, folds and friends.
##
## This is the Nimony port. It currently covers the callback- and
## value-oriented core.

import std/[assertions]

func repeat*[T](x: T; n: Natural): seq[T] =
  ## Returns a sequence with `x` repeated `n` times.
  runnableExamples:
    assert repeat(5, 3) == @[5, 5, 5]
    assert repeat("a", 2) == @["a", "a"]
  result = @[]
  for i in 0 ..< n:
    result.add x

func concat*[T](a, b: openArray[T]): seq[T] =
  ## Concatenates `a` and `b` into a fresh sequence.
  runnableExamples:
    assert concat(@[1, 2], @[3, 4]) == @[1, 2, 3, 4]
  result = @[]
  for i in 0 ..< a.len: result.add a[i]
  for i in 0 ..< b.len: result.add b[i]

func count*[T: Equatable](s: openArray[T]; x: T): int =
  ## Returns the number of occurrences of `x` in `s`.
  runnableExamples:
    assert count(@[1, 2, 2, 3, 2], 2) == 3
  result = 0
  for i in 0 ..< s.len:
    if s[i] == x: inc result

# `find` and `contains` for `openArray[T: Equatable]` already live in
# `system` (openarrays); they are intentionally not redefined here.

func deduplicate*[T: Equatable](s: openArray[T]; isSorted = false): seq[T] =
  ## Returns `s` with consecutive and non-consecutive duplicates removed,
  ## preserving first-seen order. With `isSorted` the caller promises equal
  ## elements are adjacent, which makes this O(n) instead of O(n²).
  runnableExamples:
    assert deduplicate(@[1, 2, 2, 3, 1]) == @[1, 2, 3]
    assert deduplicate(@[1, 1, 2, 3, 3], isSorted = true) == @[1, 2, 3]
  result = @[]
  if isSorted:
    for i in 0 ..< s.len:
      if i == 0 or not (s[i] == s[i-1]): result.add s[i]
  else:
    for i in 0 ..< s.len:
      var seen = false
      for j in 0 ..< result.len:
        if result[j] == s[i]: seen = true
      if not seen: result.add s[i]

func minIndex*[T: Comparable](s: openArray[T]): int =
  ## Returns the index of the minimum element of `s` (0 for an empty `s`).
  runnableExamples:
    assert minIndex(@[3, 1, 2]) == 1
  result = 0
  for i in 1 ..< s.len:
    if s[i] < s[result]: result = i

func maxIndex*[T: Comparable](s: openArray[T]): int =
  ## Returns the index of the maximum element of `s` (0 for an empty `s`).
  runnableExamples:
    assert maxIndex(@[3, 1, 2]) == 0
  result = 0
  for i in 1 ..< s.len:
    if s[result] < s[i]: result = i

proc map*[T, S](s: openArray[T]; op: proc (x: T): S): seq[S] =
  ## Returns a new sequence with `op` applied to every element of `s`.
  runnableExamples:
    proc dbl(x: int): int = x * 2
    assert map(@[1, 2, 3], dbl) == @[2, 4, 6]
  result = @[]
  for i in 0 ..< s.len:
    result.add op(s[i])

proc filter*[T](s: openArray[T]; pred: proc (x: T): bool): seq[T] =
  ## Returns the elements of `s` for which `pred` returns true.
  runnableExamples:
    proc isEven(x: int): bool = x mod 2 == 0
    assert filter(@[1, 2, 3, 4], isEven) == @[2, 4]
  result = @[]
  for i in 0 ..< s.len:
    if pred(s[i]): result.add s[i]

proc keepIf*[T](s: var seq[T]; pred: proc (x: T): bool) =
  ## In-place variant of `filter`: keeps only the elements for which `pred`
  ## returns true.
  runnableExamples:
    proc isEven(x: int): bool = x mod 2 == 0
    var data = @[1, 2, 3, 4, 5]
    keepIf(data, isEven)
    assert data == @[2, 4]
  var kept: seq[T] = @[]
  for i in 0 ..< s.len:
    if pred(s[i]): kept.add s[i]
  s = kept

proc all*[T](s: openArray[T]; pred: proc (x: T): bool): bool =
  ## Whether `pred` is true for every element (true for an empty `s`).
  runnableExamples:
    proc isEven(x: int): bool = x mod 2 == 0
    assert all(@[2, 4, 6], isEven)
    assert not all(@[2, 3, 6], isEven)
  for i in 0 ..< s.len:
    if not pred(s[i]): return false
  return true

proc any*[T](s: openArray[T]; pred: proc (x: T): bool): bool =
  ## Whether `pred` is true for at least one element (false for an empty `s`).
  runnableExamples:
    proc isEven(x: int): bool = x mod 2 == 0
    assert any(@[1, 3, 4], isEven)
    assert not any(@[1, 3, 5], isEven)
  for i in 0 ..< s.len:
    if pred(s[i]): return true
  return false

proc apply*[T](s: var seq[T]; op: proc (x: T): T) =
  ## Applies `op` to every element of `s` in place.
  runnableExamples:
    proc inc1(x: int): int = x + 1
    var data = @[1, 2, 3]
    apply(data, inc1)
    assert data == @[2, 3, 4]
  for i in 0 ..< s.len:
    let v = op(s[i])
    s[i] = v

func cycle*[T](s: openArray[T]; n: Natural): seq[T] =
  ## Returns a sequence with the elements of `s` repeated `n` times.
  runnableExamples:
    assert cycle(@[1, 2], 3) == @[1, 2, 1, 2, 1, 2]
  result = @[]
  for _ in 0 ..< n:
    for i in 0 ..< s.len:
      result.add s[i]

func zip*[S, T](a: openArray[S]; b: openArray[T]): seq[(S, T)] =
  ## Pairs up the elements of `a` and `b`, truncating to the shorter length.
  runnableExamples:
    assert zip(@[1, 2, 3], @["a", "b"]) == @[(1, "a"), (2, "b")]
  result = @[]
  var n = a.len
  if b.len < n: n = b.len
  for i in 0 ..< n:
    result.add (a[i], b[i])

func unzip*[S, T](s: openArray[(S, T)]): (seq[S], seq[T]) =
  ## Splits a sequence of pairs into a pair of sequences.
  runnableExamples:
    let (a, b) = unzip(@[(1, "a"), (2, "b")])
    assert a == @[1, 2]
    assert b == @["a", "b"]
  var first: seq[S] = @[]
  var second: seq[T] = @[]
  for i in 0 ..< s.len:
    first.add s[i][0]
    second.add s[i][1]
  result = (first, second)

func minmax*[T: Comparable](x: openArray[T]): (T, T) =
  ## Returns the `(minimum, maximum)` of `x` in a single pass. Requires a
  ## non-empty `x`.
  runnableExamples:
    assert minmax(@[3, 1, 2, 5, 4]) == (1, 5)
  var lo = x[0]
  var hi = x[0]
  for i in 1 ..< x.len:
    if x[i] < lo: lo = x[i]
    if hi < x[i]: hi = x[i]
  result = (lo, hi)

# `addUnique` is intentionally not defined here — `system` (seqimpl) already
# provides `addUnique[T](s: var seq[T]; x: sink T)`.

func delete*[T](s: var seq[T]; first, last: Natural) =
  ## Deletes the elements `s[first..last]` (inclusive) in place, without building
  ## a fresh sequence: the survivors after `last` are swapped down over the gap,
  ## which leaves the dropped elements in the tail, and `shrink` then destroys
  ## exactly those dropped elements.
  runnableExamples:
    var a = @[10, 11, 12, 13, 14]
    a.delete(1, 2)
    assert a == @[10, 13, 14]
  let L = s.len
  let lo = first.int
  if lo >= L or first > last: return
  let hi = min(last.int, L - 1)
  var w = lo             # next survivor slot to fill
  var i = hi + 1
  while i < L:
    swap(s[w], s[i])
    inc w
    inc i
  shrink(s, w)           # destroys the dropped elements now sitting in `[w ..< L]`

func insert*[T](dest: var seq[T]; src: openArray[T]; pos: Natural = 0) {.nodestroy.} =
  ## Inserts the elements of `src` into `dest` at position `pos`, in place: the
  ## storage is grown once and the tail shifted up, rather than materialising a
  ## whole new sequence.
  runnableExamples:
    var dest = @[1, 1, 1]
    dest.insert(@[2, 2], 1)
    assert dest == @[1, 2, 2, 1, 1]
  let n = src.len
  if n == 0: return
  let oldLen = dest.len
  let at = min(pos.int, oldLen)
  let newLen = oldLen + n
  # two lengths, each at most `MaxContainerLen`: the sum does not wrap
  {.assume: newLen >= dest.len.}
  growUnsafe(dest, newLen)
  # A refused growth keeps the old buffer and length (see `grow`), so the
  # refusal shows in the length, not in a nil buffer.
  if dest.len != newLen: return
  let p = rawData(dest)
  # Shift the tail `[at ..< oldLen]` up by `n`, back to front to avoid clobber.
  # `p` points into `dest`'s own buffer:
  {.cast(noSideEffect).}:
    var i = oldLen
    while i > at:
      dec i
      (p[i + n]) = p[i]
    # Fill the gap `[at ..< at+n]` with owned copies of `src`.
    var j = 0
    while j < n:
      (p[at + j]) = `=dup`(src[j])
      inc j

# ── `it` / fold templates ────────────────────────────────────────────────────
#
# These mirror the classic `*It` family. They are `{.untyped.}` templates and
# inject their loop bindings with `{.inject.}` (`it` for the element; `a`/`b`
# for the fold accumulator and current element).
#
# `mapIt`/`filterIt`/`keepItIf` infer their result element type via `typeof`
# inside the template (see below); `toSeq` (at the end) does the same for the
# yielded element type of an arbitrary iterable.

template toSeq*(iter: untyped): untyped {.untyped.} =
  ## Materializes any iterable (a collection, a range, an iterator call, …) into
  ## a `seq`.
  ## Example: `toSeq(1 .. 3) == @[1, 2, 3]`; `toSeq("ab") == @['a', 'b']`.
  # A collection iterates via an implicit `items`, so its element type is
  # `typeof(items(iter))`. A range / direct iterator call has no `items` and is
  # already an iterator in `typeof`'s (default `typeOfIter`) interpretation, so
  # its element type is `typeof(iter)`. `compiles(for _ in items(iter): …)`
  # distinguishes the two reliably.
  when compiles((for _ in items(iter): discard)):
    block:
      var res: seq[typeof(items(iter))] = @[]
      for x in iter: res.add(x)
      res
  else:
    block:
      var res: seq[typeof(iter)] = @[]
      for x in iter: res.add(x)
      res

template evalOnceAs(name, exp: untyped) {.untyped.} =
  ## Binds `exp` to `name` so the templates below evaluate their collection
  ## argument exactly once, and before they inject `it`/`a`/`b` — a caller's
  ## own `a` must not be captured by the fold's accumulator (#2741). An
  ## addressable `exp` is aliased through a pointer, so no seq is copied; an
  ## rvalue is bound by `let`, which moves it.
  when compiles(addr(exp)):
    let p = addr(exp)
    template name: untyped = p[]
  else:
    let name = exp

template foldl*(s, operation: untyped): untyped {.untyped.} =
  ## Left-associative fold. `a` is the accumulator (seeded with the first
  ## element), `b` the current element.
  runnableExamples:
    assert foldl(@[1, 2, 3, 4], a + b) == 10
  block:
    evalOnceAs(sq, s)
    var acc = sq[0]
    for i in 1 ..< sq.len:
      let a {.inject.} = acc
      let b {.inject.} = sq[i]
      acc = operation
    acc

template foldr*(s, operation: untyped): untyped {.untyped.} =
  ## Right-associative fold. `a` is the current element, `b` the accumulator
  ## (seeded with the last element).
  runnableExamples:
    assert foldr(@[1, 2, 3, 4], a + b) == 10
  block:
    evalOnceAs(sq, s)
    var acc = sq[sq.len - 1]
    for k in 0 ..< sq.len - 1:
      let a {.inject.} = sq[sq.len - 2 - k]
      let b {.inject.} = acc
      acc = operation
    acc

template anyIt*(s, pred: untyped): bool {.untyped.} =
  ## Whether `pred` (referencing the injected `it`) holds for any element.
  runnableExamples:
    assert anyIt(@[1, 3, 4], it mod 2 == 0)
  block:
    evalOnceAs(sq, s)
    var res = false
    for i in 0 ..< sq.len:
      let it {.inject.} = sq[i]
      if pred:
        res = true
        break
    res

template allIt*(s, pred: untyped): bool {.untyped.} =
  ## Whether `pred` (referencing the injected `it`) holds for every element.
  runnableExamples:
    assert allIt(@[2, 4, 6], it mod 2 == 0)
  block:
    evalOnceAs(sq, s)
    var res = true
    for i in 0 ..< sq.len:
      let it {.inject.} = sq[i]
      if not (pred):
        res = false
        break
    res

template countIt*(s, pred: untyped): int {.untyped.} =
  ## Number of elements for which `pred` (referencing the injected `it`) holds.
  runnableExamples:
    assert countIt(@[1, 2, 3, 4], it mod 2 == 0) == 2
  block:
    evalOnceAs(sq, s)
    var res = 0
    for i in 0 ..< sq.len:
      let it {.inject.} = sq[i]
      if pred: inc res
    res

template mapIt*(s, op: untyped): untyped {.untyped.} =
  ## Returns a new sequence with `op` (referencing the injected `it`) applied to
  ## every element. The result element type is `typeof(op)`.
  ## Example: `mapIt(@[1, 2, 3], it * 10) == @[10, 20, 30]`.
  block:
    evalOnceAs(sq, s)
    var res: seq[typeof((block:
      let it {.inject.} = sq[0]
      op))] = @[]
    for i in 0 ..< sq.len:
      let it {.inject.} = sq[i]
      res.add(op)
    res

template filterIt*(s, pred: untyped): untyped {.untyped.} =
  ## Returns the elements for which `pred` (referencing the injected `it`) holds.
  ## Example: `filterIt(@[1, 2, 3, 4], it mod 2 == 0) == @[2, 4]`.
  block:
    evalOnceAs(sq, s)
    var res: seq[typeof(sq[0])] = @[]
    for i in 0 ..< sq.len:
      let it {.inject.} = sq[i]
      if pred: res.add(it)
    res

template keepItIf*(s, pred: untyped) {.untyped.} =
  ## In-place `filterIt`: keeps only the elements of the seq `s` for which
  ## `pred` (referencing the injected `it`) holds.
  ## Example: `keepItIf(data, it mod 2 == 1)`.
  let sq = addr(s)
  var res: seq[typeof(sq[][0])] = @[]
  for i in 0 ..< sq[].len:
    let it {.inject.} = sq[][i]
    if pred: res.add(it)
  sq[] = res

template applyIt*(varSeq, op: untyped) {.untyped.} =
  ## In-place `mapIt`: replaces each element of the seq `varSeq` with `op`
  ## (referencing the injected `it`). `op` must yield the element type.
  ## Example: `applyIt(nums, it * 3)`.
  let sq = addr(varSeq)
  for i in 0 ..< sq[].len:
    let it {.inject.} = sq[][i]
    sq[][i] = op

template newSeqWith*(len: int; init: untyped): untyped {.untyped.} =
  ## Creates a `seq` of length `len`, evaluating `init` for each element — handy
  ## for 2D seqs (`newSeqWith(5, newSeq[int](3))`) or per-element initialization.
  var res: seq[typeof((block: init))] = @[]
  for i in 0 ..< len:
    res.add(init)
  res
