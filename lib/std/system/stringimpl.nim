## SSO string implementation.
##
## Three tiers:
##   short  (slen <= AlwaysAvail=7):  all data inline in `bytes`
##   medium (8 <= slen <= PayloadSize=14): all data inline in `bytes` + `more` (reinterpreted)
##   long   (slen == HeapSlen=255):   data on heap via `more: ptr LongString`
##   static (slen == StaticSlen=254): data in a static `LongString` (never freed)
##   borrowed (slen == BorrowSlen=253): `borrowCStringUnsafe`'s view of a buffer it
##     does not own. `more.data` is the buffer, the length is the rest of `bytes`
##     (no prefix cache). Never freed and must never be written.
##
## `bytes` layout (LE): byte0=slen, bytes1..AlwaysAvail=inline chars, bytes for more ptr reused

const
  HeapSlen   = 255  ## slen sentinel: heap-allocated long string
  StaticSlen = 254  ## slen sentinel: static/literal long string (capImpl=0, never freed)
  BorrowSlen = 253  ## slen sentinel: borrowed view, length in `bytes` (never freed)
  AlwaysAvail = sizeof(uint) - 1          ## inline chars that fit alongside slen in `bytes`
  PayloadSize = AlwaysAvail + sizeof(pointer) - 1  ## total inline capacity (short+medium)

const LongStringDataOffset = 3 * sizeof(int)  ## byte offset of LongString.data from start

# OOM cookie: a short string, "\nD^OOM\0" (slen=7; "\nD\0", slen=3, on 32-bit) in `bytes`, `more` nil. See `isOom`.
when defined(bigEndian):
  const OomBytes*: uint = when sizeof(uint) == 8: 0x070A445E4F4F4D00'u else: 0x030A4400'u
else:
  const OomBytes*: uint = when sizeof(uint) == 8: 0x004D4F4F5E440A07'u else: 0x00440A03'u

template strOom(s: var string; failedLen: int) =
  {.cast(noSideEffect).}: oomHandler failedLen
  s.bytes = OomBytes
  s.more = nil

# ---- low-level byte accessors ----

func ssLenOf(bytes: uint): int {.inline.} =
  ## Extracts slen from an already-loaded `bytes` word. Pure register op (no memory access).
  ## LE: slen is the low byte. BE: slen is the high byte (first byte in memory).
  when defined(bigEndian):
    int(bytes shr ((sizeof(uint) - 1) * 8))
  else:
    int(bytes and 0xFF'u)

template ssLen(s: string): int =
  ## Slen from the `bytes` word. A field load (not `addr s.bytes`) so SROA can
  ## explode an inlined by-value copy `var tmp = s` into a `bytes` scalar;
  ## `ssLenOf` is then a register mask.
  ssLenOf(s.bytes)

func borrowLenOf(bytes: uint): int {.inline.} =
  ## The length of a borrowed string: `bytes` without its slen byte.
  when defined(bigEndian): int(bytes and (not 0'u shr 8))
  else: int(bytes shr 8)

template setSSLen(s: var string; v: int) =
  ## Writes slen to byte 0 of `bytes`.
  {.cast(noSideEffect).}: # writes into `s` itself, through its address
    cast[ptr byte](addr s.bytes)[] = cast[byte](v)

template inlinePtr(s: string): ptr UncheckedArray[char] =
  ## Read-only pointer to the inline char storage (offset +1 from `bytes`).
  cast[ptr UncheckedArray[char]](cast[uint](addr s.bytes) + 1'u)

template inlinePtrV(s: var string): ptr UncheckedArray[char] =
  ## Mutable pointer to the inline char storage (offset +1 from `bytes`).
  cast[ptr UncheckedArray[char]](cast[uint](addr s.bytes) + 1'u)

template setInline(s: var string; i: int; c: char) =
  ## Writes the inline char at `i`.
  {.cast(noSideEffect).}: # writes into `s` itself, through its address
    inlinePtrV(s)[i] = c

template inlinePtrAt(s: var string; offset: int): pointer =
  ## Mutable pointer to inline char at `offset` (avoids addr-of-template-index issues).
  cast[pointer](cast[uint](addr s.bytes) + 1'u + uint(offset))

# ---- raw data pointer ----

func rawData(s {.byref.}: string): ptr UncheckedArray[char] {.inline.} =
  ## Returns a pointer into s's char data.
  if ssLen(s) > PayloadSize:
    result = cast[ptr UncheckedArray[char]](addr s.more.data[0])
  else:
    result = inlinePtr(s)

# ---- length ----

func len*(s: string): int {.alwaysInline, semantics: "string.len",
    ensures: (0 <= result and result <= MaxContainerLen).} =
  result = ssLen(s)
  if result > PayloadSize:
    result = if result == BorrowSlen: borrowLenOf(s.bytes) else: s.more.fullLen
  # A length is never negative: `ssLen` is one byte of the header, and `fullLen`
  # is only ever set from a non-negative length within the capacity. Nor is it
  # past `MaxContainerLen`: `allocLong` refuses such a capacity.
  {.assume: 0 <= result and result <= MaxContainerLen.}

func high*(s: string): int {.alwaysInline.} = len(s) - 1
func low*(s: string): int {.inline.} = 0

func capacity*(s: string): int =
  let sl = ssLen(s)
  if sl == HeapSlen: s.more.capImpl
  elif sl == StaticSlen: s.more.fullLen
  else: PayloadSize

func isOom*(s: string): bool {.inline.} =
  ## True if `s` is the OOM marker (set by string ops on allocation failure).
  s.bytes == OomBytes

# ---- hashing ----
#
# `std/hashes` cannot see this representation and `system` cannot import
# `std/hashes`, so the mixing steps are restated here. They must stay in lock-step
# with `hashes.!&` and `hashes.!$` — `hash(string)` is just an inline shim for
# `hashStr`, and two different mixes would silently split every table.

template hashMix(h: uint; val: uint): uint =
  ## The `!&` step of `std/hashes`.
  var r = h + val
  r = r + (r shl 10)
  r = r xor (r shr 6)
  r

template hashFinish(h: uint): uint =
  ## The `!$` step of `std/hashes`.
  var r = h + h shl 3
  r = r xor (r shr 11)
  r = r + r shl 15
  r

template dropSlen(w: uint): uint =
  ## Shift `slen` out of the `bytes` word, leaving char 0 where `charAt(..., 0)`
  ## reads it. Byte 0 of `bytes` is `slen`, so the chars sit at memory offsets
  ## 1.. — ascending bits little-endian, descending big-endian.
  when defined(bigEndian): w shl 8
  else: w shr 8

template charAt(w: uint; shift: uint): uint =
  ## Byte at bit `shift` of a dropSlen'd prefix word (or of a medium `more`
  ## word). `shift` must be a literal (`0`, `8`, `16`, …) so arkham emits
  ## `shr imm`. `i * 8` becomes `shr cl` — the `nextChar` problem in another
  ## shape. Independent extracts; GCC peels a `nextChar` chain into this form
  ## and we don't.
  (w shr shift) and 0xFF'u

template mixN(h: untyped; w: uint; n: int) =
  ## Mix `n` chars (`0 .. AlwaysAvail`) out of word `w`. Unrolled: each `charAt`
  ## is a constant shift. A counted loop would be `shr cl`.
  let ww = w
  let nn = n
  when defined(bigEndian):
    when sizeof(uint) == 8:
      if nn >= 1: h = hashMix(h, charAt(ww, 56'u))
      if nn >= 2: h = hashMix(h, charAt(ww, 48'u))
      if nn >= 3: h = hashMix(h, charAt(ww, 40'u))
      if nn >= 4: h = hashMix(h, charAt(ww, 32'u))
      if nn >= 5: h = hashMix(h, charAt(ww, 24'u))
      if nn >= 6: h = hashMix(h, charAt(ww, 16'u))
      if nn >= 7: h = hashMix(h, charAt(ww, 8'u))
    else:
      if nn >= 1: h = hashMix(h, charAt(ww, 24'u))
      if nn >= 2: h = hashMix(h, charAt(ww, 16'u))
      if nn >= 3: h = hashMix(h, charAt(ww, 8'u))
  else:
    if nn >= 1: h = hashMix(h, ww and 0xFF'u)
    if nn >= 2: h = hashMix(h, charAt(ww, 8'u))
    if nn >= 3: h = hashMix(h, charAt(ww, 16'u))
    when sizeof(uint) == 8:
      if nn >= 4: h = hashMix(h, charAt(ww, 24'u))
      if nn >= 5: h = hashMix(h, charAt(ww, 32'u))
      if nn >= 6: h = hashMix(h, charAt(ww, 40'u))
      if nn >= 7: h = hashMix(h, charAt(ww, 48'u))

template mixAlwaysAvail(h: untyped; w: uint) =
  ## All `AlwaysAvail` prefix chars. No length tests — every non-short string
  ## has them. Independent `charAt`s from the same word.
  let ww = w
  when defined(bigEndian):
    when sizeof(uint) == 8:
      h = hashMix(h, charAt(ww, 56'u))
      h = hashMix(h, charAt(ww, 48'u))
      h = hashMix(h, charAt(ww, 40'u))
      h = hashMix(h, charAt(ww, 32'u))
      h = hashMix(h, charAt(ww, 24'u))
      h = hashMix(h, charAt(ww, 16'u))
      h = hashMix(h, charAt(ww, 8'u))
    else:
      h = hashMix(h, charAt(ww, 24'u))
      h = hashMix(h, charAt(ww, 16'u))
      h = hashMix(h, charAt(ww, 8'u))
  else:
    h = hashMix(h, ww and 0xFF'u)
    h = hashMix(h, charAt(ww, 8'u))
    h = hashMix(h, charAt(ww, 16'u))
    when sizeof(uint) == 8:
      h = hashMix(h, charAt(ww, 24'u))
      h = hashMix(h, charAt(ww, 32'u))
      h = hashMix(h, charAt(ww, 40'u))
      h = hashMix(h, charAt(ww, 48'u))

func hashStrLong(v: uint; sl: int; more: ptr LongString): uint {.noinline.} =
  ## Medium tail (`more` is a char word, not a pointer) and heap/static tail.
  ## `{.noinline.}` so splicing this into every intern site does not bloat
  ## `getOrIncl`. The short path never calls it.
  result = 0'u
  if sl <= PayloadSize:
    mixAlwaysAvail(result, v)
    mixN(result, cast[uint](more), sl - AlwaysAvail)
  elif sl == BorrowSlen:
    # No prefix cache: `v` is the length.
    let n = when defined(bigEndian): int(v shr 8) else: int(v)
    let p = cast[ptr UncheckedArray[char]](cast[uint](more) + uint(LongStringDataOffset))
    for i in 0 ..< n: result = hashMix(result, uint(p[i]))
  else:
    # Prefix cache is valid only up to `fullLen` — `shrink` leaves stale bytes
    # in `bytes` past the logical length.
    let n = more.fullLen
    if n <= AlwaysAvail:
      mixN(result, v, n)
    else:
      mixAlwaysAvail(result, v)
      let p = cast[ptr UncheckedArray[char]](
        cast[uint](more) + uint(LongStringDataOffset))
      var i = AlwaysAvail
      while i < n:
        result = hashMix(result, uint(p[i]))
        inc i

func hashStr*(s: string): uint {.alwaysInline, noSideEffect, raises: [], tags: [].} =
  ## Hash of `s`'s bytes. The value is mixing the chars one at a time (`!&`/`!$`);
  ## the fetch is the prefix word the ABI already has. Short strings stay in this
  ## wrapper (`charAt` of `bytes`). Longer ones call `hashStrLong` for the tail.
  ## By-value and `{.alwaysInline.}` so intern does not call out or take an
  ## address of the 16-byte string.
  let w = s.bytes
  let sl = ssLenOf(w)
  result = 0'u
  if sl <= AlwaysAvail:
    mixN(result, dropSlen(w), sl)
  else:
    result = hashStrLong(dropSlen(w), sl, s.more)
  result = hashFinish(result)

# ---- read-only raw data API (public, safe for external callers) ----

func readRawData*(s {.byref.}: string; start = 0): ptr UncheckedArray[char]
    {.alwaysInline, noSideEffect, raises: [], tags: [].} =
  ## Returns a read-only pointer to s[start].
  ## For inline strings, the pointer is into s's inline storage;
  ## s must remain alive while the pointer is used.
  if ssLen(s) > PayloadSize:
    result = cast[ptr UncheckedArray[char]](cast[uint](addr s.more.data[0]) + uint(start))
  else:
    result = cast[ptr UncheckedArray[char]](cast[uint](inlinePtr(s)) + uint(start))

# ---- iteration ----

iterator items*(s: string): char {.inline.} =
  ## Walks `s`'s bytes.
  ##
  ## Without this overload `for c in s` binds to `openArray.items` through an
  ## implicit `string`→`openArray` conversion, and then pays a bounds-checked
  ## `a[i]` per byte — a call the native backend does not inline, ~34
  ## instructions each, millions of them per emitted module. Resolving the
  ## payload pointer once and indexing it raw is the whole win; the bound is
  ## `0 ..< len(s)` either way, so no check is being skipped, only hoisted.
  ##
  ## As with `readRawData`, the pointer is captured up front: growing `s` from
  ## inside the loop body can reallocate it and invalidate the walk. That was
  ## already true of the `openArray` view this replaces.
  let n = len(s)
  if n > 0:
    let p = readRawData(s)
    var i = 0
    while i < n:
      yield p[i]
      inc i

iterator pairs*(s: string): (int, char) {.inline.} =
  ## `items` with the index, on the same single payload pointer.
  let n = len(s)
  if n > 0:
    let p = readRawData(s)
    var i = 0
    while i < n:
      yield (i, p[i])
      inc i

iterator mitems*(s: var string): var char {.inline.} =
  ## Walks `s`'s bytes, writable in place.
  ##
  ## A string cannot be a `var openArray` (#2924): its buffer is copy-on-write
  ## and a long string caches its first `AlwaysAvail` chars inline. So this
  ## makes the buffer unique before the walk and syncs the cache when it ends,
  ## also when the body leaves the loop early.
  let n = len(s)
  if n > 0 and makeUnique(s):
    let p = rawData(s)
    try:
      var i = 0
      while i < n:
        yield p[i]
        inc i
    finally:
      endStore(s)

# ---- lifecycle hooks ----

func `=wasMoved`*(s: var string) {.exportc: "nimStrWasMoved", inline.} =
  s.bytes = 0

func destroyHeapStr(more: ptr LongString) {.noinline.} =
  ## The cold half of `=destroy`. Only a heap string reaches here, and on the
  ## compiler's own workload that is 0.17% of destroys — so this is the same
  ## split, for the same reason, as `hashStr`/`hashStrLong` above.
  ##
  ## The size is the whole point. `arcDec` is `{.inline.}`, so by the time the
  ## inliner scores `=destroy` its body has already absorbed the atomic
  ## acquire-load plus the LL/SC decrement loop — well past `InlineTinyBound`
  ## (100 tokens), which is why `=destroy` stayed an out-of-line call at every
  ## site despite carrying `{.inline.}` (a pragma `computeInlineInfo`
  ## deliberately does not consult; only `.alwaysInline` is). Splitting the
  ## check from the tail is what makes the half that is worth splicing small
  ## enough to splice.
  ##
  ## `ptr LongString` rather than `string`: a `string` parameter would drag the
  ## lifecycle hooks back into the cold half, which is the thing being escaped.
  {.cast(noSideEffect).}:
    if arcDec(more.rc):
      dealloc(more)

func `=destroy`*(s: string) {.exportc: "nimStrDestroy", alwaysInline.} =
  ## The check, and nothing else. Out of line this costs a `bl` and — on
  ## AArch64, where `bl` clobbers the link register — a frame in the callee for
  ## the sole benefit of a branch that is not taken: measured on `nifbench`,
  ## 788,157 calls of which 3 reached `dealloc`, and 1,576,308 of the 1,576,314
  ## instructions spent saving and restoring `lr` were on paths that never
  ## called anything.
  if ssLen(s) == HeapSlen:
    destroyHeapStr(s.more)

# A `func` may write the own storage of its `var` parameter, not what the
# parameter points to. The heap block of a long string is part of the string's
# value, which is what the `{.cast(noSideEffect).}` in the routines below state.
func isUniqueHeap(s: string): bool {.inline.} =
  ## Is the heap block of the long string `s` unshared?
  {.cast(noSideEffect).}:
    result = arcIsUnique(s.more.rc)

func `=copy`*(dest: var string; src: string) {.exportc: "nimStrCopy", nodestroy.} =
  let ssrc = ssLen(src)
  if ssrc <= PayloadSize:
    # short/medium: destroy dest heap block if any, then bitcopy
    let sdest = ssLen(dest)
    if sdest == HeapSlen:
      {.cast(noSideEffect).}:
        if arcDec(dest.more.rc):
          dealloc(dest.more)
    copyMem(addr dest.bytes, addr src.bytes, sizeof(string))
  else:
    # long or static: COW share
    if addr(dest) == addr(src): return
    let sdest = ssLen(dest)
    if sdest == HeapSlen:
      {.cast(noSideEffect).}:
        if arcDec(dest.more.rc):
          dealloc(dest.more)
    if ssrc == HeapSlen:
      {.cast(noSideEffect).}:
        arcInc(src.more.rc)
    copyMem(addr dest.bytes, addr src.bytes, sizeof(string))

func `=dup`*(s: string): string {.exportc: "nimStrDup", inline, nodestroy.} =
  if ssLenOf(s.bytes) == HeapSlen:
    {.cast(noSideEffect).}:
      arcInc(s.more.rc)
  result = string(bytes: s.bytes, more: s.more)

# ---- cstring length ----

func strlen(a: cstring): csize_t =
  ## Freestanding (`nimony n`, libc-free): scan for the NUL terminator directly.
  var i = 0
  while a[i] != '\0': inc i
  result = csize_t(i)

func len*(a: cstring): int {.inline, ensures: (0 <= result and result <= MaxContainerLen).} =
  if a == nil: result = 0
  else:
    result = a.strlen.int
    # `strlen` counts bytes of one block in the address space, which holds
    # less than `MaxContainerLen` of them.
    {.assume: 0 <= result and result <= MaxContainerLen.}

func allocLong(cap: int): ptr LongString {.inline.} =
  ## A block for a long string of capacity `cap`, nil on failure. A capacity past
  ## `MaxContainerLen` fails like an exhausted heap: that is what bounds `len`
  ## (and keeps the header offset from wrapping).
  if cap > MaxContainerLen: result = nil
  else: result = cast[ptr LongString](alloc(LongStringDataOffset + cap))

func growCap(newLen, grown: int): int {.inline.} =
  ## `grown` (a growth policy's answer, at least `newLen`) without letting the
  ## policy alone push a valid length past `MaxContainerLen`.
  result = grown
  if result > MaxContainerLen and newLen <= MaxContainerLen: result = MaxContainerLen

func initLongString(p: ptr LongString; len, cap: int) {.inline.} =
  ## Sets up the header of a freshly allocated, not yet shared block.
  {.cast(noSideEffect).}:
    p.rc = 0
    p.fullLen = len
    p.capImpl = cap

# ---- internal growth helpers ----

func ssResize(old: int): int {.inline.} =
  if old <= 0: 4
  elif old <= 32767: old * 2
  else: old div 2 + old

func ensureUniqueLong(s: var string; oldLen, newLen: int) =
  ## Ensures s.more is a unique writable heap block with capacity >= newLen.
  let sl = ssLen(s)
  let isHeap = sl == HeapSlen
  let cap = if isHeap: s.more.capImpl else: 0
  if isHeap and isUniqueHeap(s) and newLen <= cap:
    {.cast(noSideEffect).}: s.more.fullLen = newLen
    # Prefix already matches the heap once the string is long; recopying it on
    # every append (via `copyMem` of a runtime 0..7) dominated bif.
    if oldLen < AlwaysAvail:
      copyMem(inlinePtrV(s), addr s.more.data[0], oldLen)
  else:
    let newCap = if newLen > cap: growCap(newLen, max(newLen, ssResize(cap))) else: cap
    let p = allocLong(newCap)
    if p != nil:
      initLongString(p, newLen, newCap)
      if isHeap:
        let old = s.more
        copyMem(addr p.data[0], addr old.data[0], min(oldLen, newCap))
        {.cast(noSideEffect).}:
          if arcDec(old.rc):
            dealloc(old)
      else:
        # Static long string: full data lives in s.more.data; the inline
        # cache only holds the first AlwaysAvail bytes, so reading from it
        # would copy 7 valid chars and then run off into s.more's pointer
        # bytes (the bug that corrupted index files on Windows bootstrap).
        copyMem(addr p.data[0], addr s.more.data[0], min(oldLen, newCap))
      s.more = p
      setSSLen(s, HeapSlen)
      # Sync inline cache after creating new block (use oldLen since new data may not exist yet)
      copyMem(inlinePtrV(s), addr p.data[0], min(oldLen, AlwaysAvail))
    else:
      # `s` becomes the OOM cookie, so release what it is holding first: only
      # the heap case owns anything (a static long string is never freed, a
      # short/medium one keeps its chars inline), and `arcDec` covers both the
      # unique owner and a shared one exactly as the success path above does.
      # Dropping the pointer instead would leak a block at the one moment
      # memory is known to be scarce.
      if isHeap:
        let old = s.more
        {.cast(noSideEffect).}:
          if arcDec(old.rc): dealloc(old)
      strOom s, LongStringDataOffset + newCap

func transitionToLong(s: var string; sl: int; newLen: int) =
  let newCap = growCap(newLen, max(newLen, ssResize(newLen)))
  let p = allocLong(newCap)
  if p != nil:
    initLongString(p, newLen, newCap)
    copyMem(addr p.data[0], inlinePtrV(s), sl)
    s.more = p
    setSSLen(s, HeapSlen)
    # Sync inline cache after creating new block
    copyMem(inlinePtrV(s), addr p.data[0], min(sl, AlwaysAvail))
  else:
    strOom s, LongStringDataOffset + newCap

func readRawDataStable*(s: var string; start = 0): ptr UncheckedArray[char] =
  ## Like `readRawData`, but the returned pointer stays valid across moves and
  ## copies of `s` (as long as `s` stays alive and is not reassigned). A
  ## short/medium string keeps its chars *inline* in the string object, so a
  ## plain `readRawData` pointer dangles the moment the object is moved; this
  ## promotes `s` to its heap (long) representation first, whose payload address
  ## is independent of where the string object itself lives. Use this whenever an
  ## interior pointer must outlive the current scope of the owning string (e.g.
  ## a cursor cached alongside the buffer it points into).
  let sl = ssLen(s)
  if sl > 0 and sl <= PayloadSize:
    transitionToLong(s, sl, sl)
  result = cast[ptr UncheckedArray[char]](cast[uint](rawData(s)) + uint(start))

# ---- mutation helpers ----

func makeUnique(s: var string): bool =
  ## `prepareMutation`, telling whether `s` may now be written in place:
  ## `false` when the private copy was refused and `s` is the OOM marker.
  result = true
  let sl = ssLen(s)
  if sl == StaticSlen or (sl == HeapSlen and not isUniqueHeap(s)):
    if sl == HeapSlen:
      # Reached only when `not arcIsUnique`, i.e. the count is non-zero and
      # another owner remains to free the block. That guard is what makes
      # discarding the result safe: `arcDec` may answer "you are the last one"
      # without writing the decrement back, and here nobody would act on it.
      {.cast(noSideEffect).}: discard arcDec(s.more.rc)
    let old = s.more
    let oldLen = old.fullLen
    let p = allocLong(oldLen)
    if p != nil:
      initLongString(p, oldLen, oldLen)
      copyMem(addr p.data[0], addr old.data[0], oldLen)
      s.more = p
      setSSLen(s, HeapSlen)
    else:
      strOom s, LongStringDataOffset + oldLen
      result = false

func prepareMutation*(s: var string) =
  ## Ensures s's data is uniquely owned (not shared with another string or static).
  ## On allocation failure `s` becomes the OOM marker (see `isOom`).
  discard makeUnique(s)

# ---- beginStore / endStore for bulk writes ----

func beginStoreLong(s: var string; sl, newLen, start: int): ptr UncheckedArray[char]
    {.noinline, noSideEffect, raises: [], tags: [].} =
  ## `beginStore` for a string that is long or has to become long. Everything
  ## that can allocate lives here, so that `beginStore` itself calls nothing on
  ## its way through the inline case.
  if sl <= PayloadSize:
    # Inline/medium → long.
    transitionToLong(s, sl, newLen)
  else:
    # Already long: resize within heap (no transition back to inline).
    ensureUniqueLong(s, s.more.fullLen, newLen)
  # Both leave `s` long with a block, or -- refused -- the inline OOM marker
  # with `more` set to nil, and an address computed from that would point at
  # nothing.
  let m = s.more
  if m != nil:
    result = cast[ptr UncheckedArray[char]](addr m.data[start])
  else:
    result = nil

func beginStore*(s: var string; newLen: int; start = 0): ptr UncheckedArray[char]
    {.inline, noSideEffect, raises: [], tags: [].} =
  ## Sets s.len to `newLen` (new bytes are uninitialized), ensures unique
  ## ownership, and returns a pointer to s[start] for bulk writing.
  ## Call endStore(s) after writing to sync the inline cache.
  ## To keep the current length, pass `s.len`.
  ##
  ## Returns `nil` when the storage could not be allocated: `s` is then the
  ## OOM marker (see `isOom`) and nothing may be written.
  let sl = ssLen(s)
  if newLen <= PayloadSize and sl <= PayloadSize:
    # Stay inline/medium: the common case, and the one that calls nothing.
    if newLen != sl:
      setSSLen(s, newLen)
    result = cast[ptr UncheckedArray[char]](cast[uint](inlinePtrV(s)) + uint(start))
  else:
    result = beginStoreLong(s, sl, newLen, start)

func endStore*(s: var string) {.inline, noSideEffect, raises: [], tags: [].} =
  ## Syncs the hot prefix cache after a bulk write via beginStore.
  ## No-op for short/medium strings.
  if ssLen(s) > PayloadSize:
    copyMem(inlinePtrV(s), addr s.more.data[0], AlwaysAvail)

# ---- add char / string ----

func add*(s: var string; c: char) =
  let sl = ssLen(s)
  if sl < PayloadSize:
    let newLen = sl + 1
    setInline(s, sl, c)
    setSSLen(s, newLen)
  elif sl > PayloadSize:
    let l = s.more.fullLen
    if sl == HeapSlen and isUniqueHeap(s) and l < s.more.capImpl:
      {.cast(noSideEffect).}: s.more.data[l] = c
      {.cast(noSideEffect).}: s.more.fullLen = l + 1
      if l < AlwaysAvail:
        setInline(s, l, c)
    else:
      let oldLen = s.more.fullLen
      ensureUniqueLong(s, oldLen, oldLen + 1)
      if ssLen(s) == HeapSlen:
        {.cast(noSideEffect).}: s.more.data[oldLen] = c
        if oldLen < AlwaysAvail:
          setInline(s, oldLen, c)
  else:
    # sl == PayloadSize → transition to long
    transitionToLong(s, sl, sl + 1)
    if ssLen(s) == HeapSlen:
      {.cast(noSideEffect).}: s.more.data[sl] = c

func add*(s: var string; part: string) =
  let partLen = part.len
  if partLen == 0: return
  let partData = rawData(part)  # fetch before any mutation (safe: part is local copy)
  let sl = ssLen(s)
  if sl <= PayloadSize:
    let sLen = sl
    let newLen = sLen + partLen
    if newLen <= PayloadSize:
      copyMem(inlinePtrAt(s, sLen), partData, partLen)
      setSSLen(s, newLen)
    else:
      transitionToLong(s, sLen, newLen)
      if ssLen(s) == HeapSlen:
        copyMem(cast[pointer](cast[uint](addr s.more.data[0]) + uint(sLen)), partData, partLen)
        copyMem(inlinePtrV(s), addr s.more.data[0], AlwaysAvail)
  else:
    let sLen = s.more.fullLen
    let newLen = sLen + partLen
    ensureUniqueLong(s, sLen, newLen)
    if ssLen(s) == HeapSlen:
      copyMem(cast[pointer](cast[uint](addr s.more.data[0]) + uint(sLen)), partData, partLen)
      if sLen < AlwaysAvail:
        copyMem(inlinePtrV(s), addr s.more.data[0], AlwaysAvail)

# ---- zero-padding helper for inline shrink ----

func zeroSwarPadImplBE(bytes: uint; newLen: int): uint {.inline.} =
  let charKeepMask =
    if newLen == 0: 0'u
    else: (not 0'u shr 8) and (not 0'u shl uint((AlwaysAvail - newLen) * 8))
  (bytes and charKeepMask) or (uint(newLen) shl uint((sizeof(uint) - 1) * 8))

func zeroSwarPadImplLE(bytes: uint; newLen: int): uint {.inline.} =
  let keepBits = uint((newLen + 1) * 8)
  let mask = if keepBits >= uint(sizeof(uint) * 8): not 0'u
             else: (uint(1) shl keepBits) - 1'u
  (bytes and (mask and not 0xFF'u)) or uint(newLen)

func zeroSwarPadImpl(bytes: uint; newLen: int): uint {.inline.} =
  ## Returns updated `bytes` with stale chars above newLen zeroed and slen set to newLen.
  ## LE: slen at LSB, chars in bytes above it. BE: slen at MSB, chars in bytes below it.
  when defined(bigEndian): zeroSwarPadImplBE(bytes, newLen)
  else: zeroSwarPadImplLE(bytes, newLen)

template zeroSwarPad(s: var string; newLen: int) =
  s.bytes = zeroSwarPadImpl(s.bytes, newLen)

# ---- setLen / shrink ----

func shrink*(s: var string; newLen: int) =
  if newLen <= s.len:
    let sl = ssLen(s)
    if sl <= PayloadSize:
      # Already inline; just update the slen byte.
      if newLen <= AlwaysAvail:
        zeroSwarPad(s, newLen)  # clear stale bytes for SWAR; sets slen
      else:
        setSSLen(s, newLen)
    else:
      # Heap or static: keep the buffer allocated, just update fullLen.
      # Avoids alloc/dealloc flip-flops when callers shrink and then grow.
      # `makeUnique` promotes a static literal into a heap copy if we are
      # about to mutate, so `s.more.fullLen = newLen` is safe afterwards. On
      # refusal `s` is already the (shorter) OOM marker, with no `more`.
      if makeUnique(s):
        {.cast(noSideEffect).}: s.more.fullLen = newLen
        copyMem(inlinePtrV(s), addr s.more.data[0], min(newLen, AlwaysAvail))

func setLen*(s: var string; newLen: int) =
  if newLen <= s.len:
    shrink(s, newLen)
    return
  let sl = ssLen(s)
  if sl <= PayloadSize:
    let curLen = s.len
    if newLen <= PayloadSize:
      if newLen > curLen:
        zeroMem(inlinePtrAt(s, curLen), newLen - curLen)
        setSSLen(s, newLen)
      else:
        if newLen <= AlwaysAvail:
          zeroSwarPad(s, newLen)  # clears stale chars for SWAR; also sets slen
        else:
          setSSLen(s, newLen)
    else:
      transitionToLong(s, curLen, newLen)
      if ssLen(s) == HeapSlen:
        zeroMem(cast[pointer](cast[uint](addr s.more.data[0]) + uint(curLen)), newLen - curLen)
  else:
    # Currently long (slen > PayloadSize). Stay long — avoid transitioning back
    # to inline which would free the heap buffer and cause alloc/dealloc
    # ping-pong if the caller grows again.
    let curLen = s.len
    ensureUniqueLong(s, curLen, newLen)
    if ssLen(s) == HeapSlen:
      if newLen > curLen:
        zeroMem(cast[pointer](cast[uint](addr s.more.data[0]) + uint(curLen)), newLen - curLen)
      copyMem(inlinePtrV(s), addr s.more.data[0], AlwaysAvail)

# ---- indexing ----

func `[]`*(s: string; i: int): char {.requires: (i < len(s) and i >= 0), alwaysInline.} =
  if ssLen(s) > PayloadSize: s.more.data[i]
  else: inlinePtr(s)[i]

func `[]=`*(s: var string; i: int; c: char) {.requires: (i < len(s) and i >= 0),
    ensures: len(s) == old(len(s)), inline.} =
  # A refused copy leaves the 7-char OOM marker, which `i` may lie past.
  if makeUnique(s):
    if ssLen(s) > PayloadSize:
      {.cast(noSideEffect).}: s.more.data[i] = c
      if i < AlwaysAvail: setInline(s, i, c)
    else:
      setInline(s, i, c)
  # A character is written into the payload; the length lives in the header
  # byte and in `fullLen`, which neither write reaches, and `makeUnique`
  # copies a shared payload without changing its length.
  {.assume: len(s) == old(len(s)).}

# ---- substr / slicing ----

func substr*(s: string; first, last: int): string =
  ## Returns the substring for the inclusive index range `first .. last`.
  ##
  ## `first` is clamped up to `0`, `last` down to `high(s)`. If that range is empty,
  ## the result is `""`. The slice is always a **new** string (copying the selected
  ## characters from `s`).
  result = string(bytes: 0'u, more: nil)
  let sLen = s.len
  let f = max(first, 0)
  let l = min(last, sLen - 1) + 1
  if l <= f: return
  let newLen = l - f
  let src = rawData(s)
  if newLen <= PayloadSize:
    setSSLen(result, newLen)
    copyMem(inlinePtrV(result), cast[pointer](cast[uint](src) + uint(f)), newLen)
  else:
    let p = allocLong(newLen)
    if p != nil:
      initLongString(p, newLen, newLen)
      copyMem(addr p.data[0], cast[pointer](cast[uint](src) + uint(f)), newLen)
      result.more = p
      setSSLen(result, HeapSlen)
      copyMem(inlinePtrV(result), addr p.data[0], AlwaysAvail)
    else:
      strOom result, LongStringDataOffset + newLen

func substr*(s: string; first = 0): string =
  ## Same as ``substr(s, first, s.high)``: characters from index `first` through the end.
  result = substr(s, first, high(s))

# ---- SWAR / comparison helpers ----

func bswap64(x: uint64): uint64 {.intrinsic: "Bswap", noSideEffect.}
func ctz64(x: uint64): int32    {.intrinsic: "Ctz", noSideEffect.}
func clz64(x: uint64): int32    {.intrinsic: "Clz", noSideEffect.}

func bswap(x: uint): uint {.inline.} = uint(bswap64(uint64(x)))
func ctzImpl(x: uint): int {.inline.} = int(ctz64(uint64(x)))
func clzImpl(x: uint): int {.inline.} = int(clz64(uint64(x)))

## swarKey: value whose integer ordering equals lexicographic char order.
## LE: shift out slen (LSB), bswap → char[0] at MSB.
## BE: shift out slen (MSB) left → chars already in MSB-first order.
func swarKey(x: uint): uint {.inline.} =
  when defined(bigEndian): x shl 8
  else: bswap(x shr 8)

## swarCharMask: mask covering the first n char-bytes inside the `bytes` word.
## LE: chars at bits 8..63 (above slen LSB).  BE: chars at bits 0..55 (below slen MSB).
func swarCharMask(n: int): uint {.inline.} =
  when defined(bigEndian):
    if n == 0: 0'u
    else: (not 0'u shr 8) and (not 0'u shl uint((AlwaysAvail - n) * 8))
  else:
    ((1'u shl uint(n * 8)) - 1'u) shl 8

template inlinePtrOf(p: ptr string): ptr UncheckedArray[char] =
  ## Inline char pointer from a ptr string — avoids unsafeAddr dance.
  cast[ptr UncheckedArray[char]](cast[uint](p) + 1'u)

template tailPtrOf(p: ptr string): ptr UncheckedArray[char] =
  ## Pointer to the medium-string tail bytes (chars AlwaysAvail..PayloadSize-1)
  ## which live in the `more` field, at offset AlwaysAvail+1 from struct start.
  cast[ptr UncheckedArray[char]](cast[uint](p) + 1'u + uint(AlwaysAvail))

func cmpInlineBytes(a, b: ptr UncheckedArray[char]; n: int): int {.inline.} =
  result = 0
  for i in 0..<n:
    let ac = a[i]; let bc = b[i]
    if ac < bc: return -1
    if ac > bc: return 1

func cmpShortInlineBE(abytes, bbytes: uint; aslen, bslen: int): int {.inline.} =
  ## BE: shl 8 removes slen (MSB); CLZ finds first differing byte.
  let minLen = min(aslen, bslen)
  if minLen > 0:
    let shifted = (abytes xor bbytes) shl 8
    let keepMask = not 0'u shl uint((sizeof(uint) - minLen) * 8)
    let diff = shifted and keepMask
    if diff != 0:
      let byteFromMSB = clzImpl(diff) shr 3
      let charShift = uint((sizeof(uint) - 2 - byteFromMSB) * 8)
      let ac = (abytes shr charShift) and 0xFF'u
      let bc = (bbytes shr charShift) and 0xFF'u
      if ac < bc: return -1
      return 1
  aslen - bslen

func cmpShortInlineLE(abytes, bbytes: uint; aslen, bslen: int): int {.inline.} =
  ## LE: shr 8 removes slen (LSB); CTZ finds first differing byte.
  let minLen = min(aslen, bslen)
  if minLen > 0:
    let diffMask = (1'u shl (minLen * 8)) - 1'u
    let diff = ((abytes xor bbytes) shr 8) and diffMask
    if diff != 0:
      let byteShift = (ctzImpl(diff) shr 3) * 8 + 8
      let ac = (abytes shr byteShift) and 0xFF'u
      let bc = (bbytes shr byteShift) and 0xFF'u
      if ac < bc: return -1
      return 1
  aslen - bslen

func cmpShortInline(abytes, bbytes: uint; aslen, bslen: int): int {.inline.} =
  when defined(bigEndian): cmpShortInlineBE(abytes, bbytes, aslen, bslen)
  else: cmpShortInlineLE(abytes, bbytes, aslen, bslen)

func cmpStringPtrs(a, b: ptr string): int =
  ## Compare via pointers to avoid struct copies in the hot path.
  let abytes = a.bytes
  let bbytes = b.bytes
  let aslen = ssLenOf(abytes)
  let bslen = ssLenOf(bbytes)
  if aslen <= AlwaysAvail and bslen <= AlwaysAvail:
    return cmpShortInline(abytes, bbytes, aslen, bslen)
  if aslen <= PayloadSize and bslen <= PayloadSize:
    # Both medium: all data is inline, no heap access needed.
    let minLen = min(aslen, bslen)
    let pfxLen = min(minLen, AlwaysAvail)
    result = cmpInlineBytes(inlinePtrOf(a), inlinePtrOf(b), pfxLen)
    if result != 0: return
    if minLen > AlwaysAvail:
      result = cmpInlineBytes(tailPtrOf(a), tailPtrOf(b), minLen - AlwaysAvail)
    if result == 0: result = aslen - bslen
    return
  if aslen == BorrowSlen or bslen == BorrowSlen:
    let la = a[].len
    let lb = b[].len
    result = cmpMem(rawData(a[]), rawData(b[]), min(la, lb))
    if result == 0: result = la - lb
    return
  # At least one long. Hot prefix (bytes 1..AlwaysAvail) mirrors heap data,
  # but only for the first fullLen bytes — `shrink` leaves stale bytes in the
  # cache past fullLen. Cap pfxLen at the logical length so we don't compare
  # garbage when a heap string was shrunk below AlwaysAvail.
  let la = if aslen > PayloadSize: a.more.fullLen else: aslen
  let lb = if bslen > PayloadSize: b.more.fullLen else: bslen
  let minLen = min(la, lb)
  let pfxLen = min(minLen, AlwaysAvail)
  result = cmpInlineBytes(inlinePtrOf(a), inlinePtrOf(b), pfxLen)
  if result != 0: return
  if minLen <= AlwaysAvail:
    result = la - lb
    return
  # Skip the AlwaysAvail prefix (already compared via inline cache above).
  let ap = if aslen > PayloadSize: cast[ptr UncheckedArray[char]](cast[uint](addr a.more.data[0]) + uint(AlwaysAvail))
           else: tailPtrOf(a)
  let bp = if bslen > PayloadSize: cast[ptr UncheckedArray[char]](cast[uint](addr b.more.data[0]) + uint(AlwaysAvail))
           else: tailPtrOf(b)
  result = cmpMem(ap, bp, minLen - AlwaysAvail)
  if result == 0: result = la - lb

# ---- comparison ----

func prefixMaskImplLE(n: int): uint {.inline.} =
  if n <= 0: 0'u
  elif n >= AlwaysAvail: (not 0'u) shr 8              # every char byte, slen dropped
  else: (1'u shl uint(n * 8)) - 1'u

func prefixMaskImplBE(n: int): uint {.inline.} =
  if n <= 0: 0'u
  elif n >= AlwaysAvail: (not 0'u) shl 8
  else: not ((1'u shl uint(sizeof(uint) * 8 - n * 8)) - 1'u)

func prefixMask(n: int): uint {.inline.} =
  ## Selects the first `n` chars of a `dropSlen`'d word. LE keeps the low bytes,
  ## BE the high ones — the same split `zeroSwarPadImpl` makes.
  when defined(bigEndian): prefixMaskImplBE(n)
  else: prefixMaskImplLE(n)

func equalStringsLong(a, b: string): bool {.noinline.} =
  ## Length, then prefix, then tail. The prefix compare is masked to the logical
  ## length, and that is load-bearing: the prefix cache in `bytes` is only valid
  ## up to `fullLen` (`hashStrLong` says so in as many words — a shrink or an
  ## in-place reuse leaves the older content's bytes above the length). Comparing
  ## the whole word instead made a heap "hello" carrying a stale `ed` in bytes 5-6
  ## compare UNEQUAL to the literal "hello", whose pad is zero — `toString` round
  ## trips and `strutils` both failed on it.
  ##
  ## Native (no libc `memcmp`): a qword mismatch is `false` immediately.
  ## Arkham's `memcmp` then byte-rescans those eight bytes to produce a signed
  ## order `==` never uses. The C backend keeps `cmpMem` (glibc SIMD).
  let aslen = ssLenOf(a.bytes)
  let bslen = ssLenOf(b.bytes)
  if aslen == BorrowSlen or bslen == BorrowSlen:
    let n = a.len
    return n == b.len and cmpMem(rawData(a), rawData(b), n) == 0
  let la = if aslen > PayloadSize: a.more.fullLen else: aslen
  let lb = if bslen > PayloadSize: b.more.fullLen else: bslen
  if la != lb: return false
  let m = prefixMask(min(la, AlwaysAvail))
  if (dropSlen(a.bytes) and m) != (dropSlen(b.bytes) and m): return false
  if la <= AlwaysAvail: return true
  if aslen <= PayloadSize and bslen <= PayloadSize:
    let nbits = uint(la - AlwaysAvail) * 8'u
    let mask = (1'u shl nbits) - 1'u
    return (cast[uint](a.more) and mask) == (cast[uint](b.more) and mask)
  let ap0 = if aslen > PayloadSize:
              cast[pointer](cast[uint](addr a.more.data[0]) + uint(AlwaysAvail))
            else:
              tailPtrOf(unsafeAddr a)
  let bp0 = if bslen > PayloadSize:
              cast[pointer](cast[uint](addr b.more.data[0]) + uint(AlwaysAvail))
            else:
              tailPtrOf(unsafeAddr b)
  when defined(nimNoLibc):
    var ap = cast[uint](ap0)
    var bp = cast[uint](bp0)
    var left = la - AlwaysAvail
    while left >= sizeof(uint):
      if cast[ptr uint](ap)[] != cast[ptr uint](bp)[]: return false
      ap = ap + uint(sizeof(uint))
      bp = bp + uint(sizeof(uint))
      left = left - sizeof(uint)
    while left > 0:
      if cast[ptr char](ap)[] != cast[ptr char](bp)[]: return false
      ap = ap + 1'u
      bp = bp + 1'u
      dec left
    true
  else:
    cmpMem(ap0, bp0, la - AlwaysAvail) == 0

func equalStrings(a, b: string): bool {.alwaysInline.} =
  ## `{.alwaysInline.}` so intern / string-case see the short compare, not a call.
  ## Heap / medium / mixed go to `equalStringsLong`.
  ##
  ## The reject cannot lead with the bare `dropSlen` word: that is only the
  ## logical value for a short string, where `zeroSwarPad` keeps the pad
  ## canonical. Once a string is medium or heap, `bytes` is a *cache* that may
  ## hold bytes above the length — see `equalStringsLong`.
  let abytes = a.bytes
  let bbytes = b.bytes
  let aslen = ssLenOf(abytes)
  let bslen = ssLenOf(bbytes)
  if aslen <= AlwaysAvail and bslen <= AlwaysAvail:
    return abytes == bbytes            # SWAR: one word covers slen + all chars
  equalStringsLong(a, b)

func `==`*(a, b: string): bool {.alwaysInline, semantics: "string.==".} =
  ## Same body as `equalStrings` (not a call to it) so one alwaysInline splice
  ## puts the short compare into intern.
  let abytes = a.bytes
  let bbytes = b.bytes
  let aslen = ssLenOf(abytes)
  let bslen = ssLenOf(bbytes)
  if aslen <= AlwaysAvail and bslen <= AlwaysAvail:
    return abytes == bbytes            # SWAR: one word covers slen + all chars
  equalStringsLong(a, b)

func nimStrAtLe(s: string; idx: Natural; ch: char): bool {.inline.} =
  result = idx < s.len and s[idx] <= ch

func cmp*(a, b: string): int =
  ## Specialized comparison for strings.
  let abytes = a.bytes
  let bbytes = b.bytes
  let aslen = ssLenOf(abytes)
  let bslen = ssLenOf(bbytes)
  if aslen <= AlwaysAvail and bslen <= AlwaysAvail:
    return cmpShortInline(abytes, bbytes, aslen, bslen)
  cmpStringPtrs(unsafeAddr a, unsafeAddr b)

func `<=`*(a, b: string): bool {.inline.} = cmp(a, b) <= 0
func `<`*(a, b: string): bool {.inline.} = cmp(a, b) < 0

# ---- startsWith ----

func startsWithImpl*(s, prefix: string): bool =
  ## Returns true if `s` begins with `prefix`.
  ##
  ## Opens with a masked comparison of the first min(prefix.len, AlwaysAvail)
  ## chars inside the `bytes` words. The mask must use the prefix's logical
  ## length, not its slen byte: for a heap or static string slen is a tier
  ## marker (255/254), and its `bytes` cache is valid only up to `fullLen` —
  ## a shrink or an in-place reuse leaves stale chars above it (see
  ## `equalStringsLong`). Masking to 7 chars made a heap "name" carrying a
  ## stale "exa" fail to prefix "name.0".
  let pbytes = prefix.bytes
  let pslen = ssLenOf(pbytes)
  let sbytes = s.bytes
  let sslen = ssLenOf(sbytes)
  if pslen == BorrowSlen or sslen == BorrowSlen:
    let n = prefix.len
    return s.len >= n and cmpMem(rawData(s), rawData(prefix), n) == 0

  # Resolve actual lengths (register for short/medium; one load for heap/static).
  let pLen = if pslen > PayloadSize: prefix.more.fullLen else: pslen
  let charMask = swarCharMask(min(pLen, AlwaysAvail))
  if (sbytes and charMask) != (pbytes and charMask): return false

  let sLen = if sslen > PayloadSize: s.more.fullLen else: sslen
  if sLen < pLen: return false
  if pLen <= AlwaysAvail: return true  # short prefix fully covered above

  # Compare tail bytes (chars AlwaysAvail..pLen-1).
  let sTail =
    if sslen > PayloadSize:
      cast[ptr UncheckedArray[char]](cast[uint](addr s.more.data[0]) + uint(AlwaysAvail))
    else:
      tailPtrOf(unsafeAddr s)
  let pTail =
    if pslen > PayloadSize:
      cast[ptr UncheckedArray[char]](cast[uint](addr prefix.more.data[0]) + uint(AlwaysAvail))
    else:
      tailPtrOf(unsafeAddr prefix)
  cmpMem(sTail, pTail, pLen - AlwaysAvail) == 0

# ---- newString / newStringOfCap ----

func newString*(len: int): string =
  result = string(bytes: 0'u, more: nil)
  if len <= 0: return
  if len <= PayloadSize:
    setSSLen(result, len)
    zeroMem(inlinePtrV(result), len)
  else:
    let p = allocLong(len)
    if p != nil:
      zeroMem(p, LongStringDataOffset + len)
      initLongString(p, len, len)
      result.more = p
      setSSLen(result, HeapSlen)
    else:
      strOom result, LongStringDataOffset + len

func newStringOfCap*(len: int): string =
  ## Returns a new empty string with capacity reserved for `len` chars.
  ## Spare payload is uninitialized — length is 0, so nothing reads it.
  ## (`newString` zeros because its length is `len` and callers see those bytes.)
  result = string(bytes: 0'u, more: nil)
  if len <= PayloadSize: return  # inline capacity always available
  let p = allocLong(len)
  if p != nil:
    initLongString(p, 0, len)
    result.more = p
    setSSLen(result, HeapSlen)
  else:
    strOom result, LongStringDataOffset + len

# ---- & ----

func `&`*(a, b: string): string {.semantics: "string.&".} =
  result = string(bytes: 0'u, more: nil)
  let rlen = a.len + b.len
  if rlen == 0: return
  if rlen <= PayloadSize:
    let al = a.len
    setSSLen(result, rlen)
    if al > 0: copyMem(inlinePtrV(result), rawData(a), al)
    if b.len > 0: copyMem(inlinePtrAt(result, al), rawData(b), b.len)
  else:
    let p = allocLong(rlen)
    if p != nil:
      initLongString(p, rlen, rlen)
      let al = a.len
      if al > 0: copyMem(addr p.data[0], rawData(a), al)
      if b.len > 0:
        copyMem(cast[pointer](cast[uint](addr p.data[0]) + uint(al)), rawData(b), b.len)
      result.more = p
      setSSLen(result, HeapSlen)
      copyMem(inlinePtrV(result), addr p.data[0], AlwaysAvail)
    else:
      strOom result, LongStringDataOffset + rlen

func charToString(c: char): string =
  result = string(bytes: 0'u, more: nil)
  setSSLen(result, 1)
  setInline(result, 0, c)

func `&`*(x: string; y: char): string {.inline.} = result = x & charToString(y)
func `&`*(x: char; y: string): string {.inline.} = result = charToString(x) & y

func add*(s: var string; chars: openArray[char]) {.inline.} =
  ## Concatenates `s` and `chars` in place. `chars` must not overlap with `s`.
  if chars.len > 0:
    let start = s.len
    let p = beginStore(s, start + chars.len, start)
    # nil: out of memory, and `s` is the OOM marker
    if p != nil:
      copyMem(p, addr chars[0], chars.len)
      # `endStore` refreshes the cached first `AlwaysAvail` chars; past them
      # there is nothing to refresh.
      if start < AlwaysAvail:
        endStore(s)

func `&=`*(x: var string; y: string) {.inline.} = x.add y
func `&=`*(x: var string; y: char) {.inline.} = x.add y

func terminatingZero*(s: string): string {.inline.} =
  result = s & "\0"
  result.shrink s.len

# ---- cstring conversions ----

func borrowCStringUnsafe*(s: cstring; l: int): string =
  ## A view of the `l` chars at `s`, which need not be NUL-terminated. Nothing
  ## is copied or allocated.
  ##
  ## **Unsafe**: the result and its copies are valid only while the buffer at
  ## `s` is alive and unchanged, and they are read-only: writing to one
  ## (`[]=`, `add`, `setLen`, `shrink`, `toCString`, `prepareMutation`, ...) is
  ## undefined behaviour. Use `fromCString` for a string of your own.
  ## On 32-bit `l` must be below 16 MiB.
  let w = when defined(bigEndian):
            (uint(BorrowSlen) shl uint((sizeof(uint) - 1) * 8)) or uint(l)
          else:
            (uint(l) shl 8) or uint(BorrowSlen)
  result = string(bytes: w,
    more: cast[ptr LongString](cast[uint](s) - uint(LongStringDataOffset)))

func borrowCStringUnsafe*(s: cstring): string {.exportc: "nimBorrowCStringUnsafe".} =
  ## `borrowCStringUnsafe(s, len(s))`, with the same rules.
  borrowCStringUnsafe(s, len(s))

func ensureTerminatingZero*(s: var string) =
  ## Appends '\0' at position s.len then shrinks back, so the null sits just
  ## past the data without changing the logical length — same as terminatingZero
  ## but in-place.
  let oldLen = s.len
  s.add '\0'
  s.shrink oldLen

func toCString*(s: var string): cstring not nil =
  ## Returns a null-terminated cstring pointer.
  ensureTerminatingZero(s)
  result = cast[cstring not nil](rawData(s))

func fromCString*(s: cstring): string =
  ## Creates a Nim string from a `cstring` by copying the underlying storage.
  result = string(bytes: 0'u, more: nil)
  let l = len(s)
  if l == 0: return
  if l <= PayloadSize:
    setSSLen(result, l)
    copyMem(inlinePtrV(result), s, l)
  else:
    let p = allocLong(l)
    if p != nil:
      initLongString(p, l, l)
      copyMem(addr p.data[0], s, l)
      result.more = p
      setSSLen(result, HeapSlen)
      copyMem(inlinePtrV(result), addr p.data[0], AlwaysAvail)
    else:
      strOom result, LongStringDataOffset + l

iterator items*(a: cstring): char {.inline.} =
  ## Walks `a`'s chars up to its NUL terminator; a `nil` `a` has none.
  if a != nil:
    var i = 0
    while a[i] != '\0':
      yield a[i]
      inc i

template `$`*(x: string): string = x

when defined(wasm32) and defined(standalone):
  # The JS back end's `importjs` string bridge reaches strings only through these (none overloaded).
  func nimStrBeginStore(s: var string; newLen: int): ptr UncheckedArray[char]
      {.exportc: "nimStrBeginStore", noSideEffect, raises: [], tags: [].} =
    ## JS bridge entry point: makes the uninitialized slot `s` (never read) a
    ## string of `newLen` bytes and returns where to write them; call
    ## `nimStrEndStore` afterwards. `nil` if the allocation failed, and `s` is
    ## then the OOM marker.
    `=wasMoved`(s)
    result = beginStore(s, newLen)
    if isOom(s): result = nil

  func nimStrEndStore(s: var string)
      {.exportc: "nimStrEndStore", noSideEffect, raises: [], tags: [].} =
    ## JS bridge entry point: ends a `nimStrBeginStore` write.
    endStore(s)

  func nimStrBridgeDestroy(s: var string)
      {.exportc: "nimStrBridgeDestroy", noSideEffect, raises: [], tags: [].} =
    ## JS bridge entry point: runs `=destroy` on `s`.
    `=destroy`(s)

  func nimStrBridgeCstr(s: var string): cstring
      {.exportc: "nimStrBridgeCstr", noSideEffect, raises: [], tags: [].} =
    ## JS bridge entry point: `s`'s bytes followed by a NUL, valid while `s`
    ## lives and is not modified (see `toCString`).
    result = toCString(s)

  func nimStrBridgeData(s {.byref.}: string): pointer
      {.exportc: "nimStrBridgeData", noSideEffect, raises: [], tags: [].} =
    ## JS bridge entry point: the address of `s`'s first byte; read
    ## `nimStrBridgeLen(s)` bytes from it.
    result = rawData(s)

  func nimStrBridgeLen(s: string): int
      {.exportc: "nimStrBridgeLen", noSideEffect, raises: [], tags: [].} =
    ## JS bridge entry point: the number of bytes in `s`.
    result = len(s)
