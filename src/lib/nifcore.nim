## nifcore — in-memory NIF representation, builder, and cursor.
##
## Design summary
## ==============
##
## A NIF token is a `distinct uint32` (4 bytes) with the kind in the low
## 4 bits and a 28-bit kind-specific payload above.
##
## There is **no separate ParLe / ParRi** kind — a node is just a `TagLit`
## that carries (tag, jump), where `jump` counts the body tokens that
## follow. The matching close is implicit; iterators stop after consuming
## `jump` body tokens.
##
## ```
##   TagLit payload (28 bits):
##     [3..0]   kind = TagLit
##     [12..4]  tag  (9 bits, 0..511)
##     [31..13] jump (19 bits, 0..524287 body tokens)
## ```
##
## Atom kinds (`StrLit`, `IntLit`, `FloatLit`, …) put a 28-bit pool id (or
## a small inline value, e.g. `CharLit`) in the payload.
##
## **ExtendedSuffix** is the universal extension knob — one kind handles
## both literal overflow and jump overflow uniformly:
##
##   Atoms with wide payload:
##     [P]   StrLit(low28)
##     [P+1] ExtendedSuffix(high28)            ⇒ 56-bit combined id
##
##   TagLits with overflowing jump:
##     [P]   TagLit(tag, jump_low19)
##     [P+1] ExtendedSuffix(jump_high28)       ⇒ 47-bit combined jump
##     [P+2 .. P+1+combined_jump] body
##
## Putting the extension *after* the kinded token means a cursor always
## lands on the kinded token; `kind(c)` is one load + one mask (no
## branch). The suffix is only consulted by the helpers that actually
## need extended bits (`combinedPayload`, `cursorJump`, `tokenWidth`).
##
## Pool ownership is per-`TokenBuf` by default; pass `sharedPool` to
## `createTokenBuf` to thread the same intern tables through many trees.

when defined(nimony):
  # Generic bodies (e.g. `createTags[E: enum]`) and `untyped`-pool templates
  # are sem-checked at instantiation, Nim-2 style — matches how this file
  # compiles under host Nim. Unknown pragma on host Nim, hence the guard.
  {.feature: "untyped".}
  # `ref` fields/returns are nilable here (e.g. `pool`/`tags` return nil for
  # an ownerless cursor); opt out of Nimony's strict not-nil analysis.
  {.feature: "lenientnils".}
  # The `fallbackPool`/`fallbackTags` globals are shared by every ownerless
  # `TokenBuf`; the compiler is single threaded.
  {.feature: "assumeSync".}
else:
  # Dual-compiled: nimony builds this for the compiler, host Nim for `nifler`.
  # `alwaysInline` is a nimony pragma; give host Nim the nearest thing it has.
  {.pragma: alwaysInline, inline.}
  # `assertionsEnabled` comes from nimony's `std/assertions`; host Nim spells the
  # same question `compileOption`. (`raiseAssert` it already has, in `system`.)
  const assertionsEnabled = compileOption("assertions")

import codeblock
import std / [assertions, hashes]
import bitabs, lineinfos, nifroles
export codeblock
export nifroles  # a `{.nifWrap.}` in a template body is resolved where it expands
export bitabs  # adapters touching pool.strings / tags need getOrIncl etc.
export lineinfos.FileId, lineinfos.NoFile, lineinfos.isValid,
       lineinfos.`==`, lineinfos.hash

type
  NifKind* = enum
    DotToken
    CharLit
    StrLit
    IntLit
    UIntLit
    FloatLit
    Symbol
    SymbolDef
    Ident
    TagLit            # opening tag with body-token-count "jump"
    ExtendedSuffix    # supplies 28 extra high bits to the preceding token
    LineInfoLit       # trailing line-info suffix on a head token (file/line/col)
    # ── reader-level lexical kinds ────────────────────────────────────────
    # Produced only by the textual NIF reader (nifreader.ExpandedToken.tk);
    # they never occur in a binary token stream, where parens are implicit
    # (TagLit + jump) and EOF is `not hasMore`. Sharing one enum keeps every
    # token-kind consumer (including external ones like Nim's ast2nif.nim)
    # on a single type. The 16 members exactly fill the 4-bit kind field.
    UnknownToken      # lexical error / unclassified byte sequence
    EofToken          # end of input
    ParLe             # textual '('
    ParRi             # textual ')'

  NifToken* = distinct uint32

  TagId* = distinct uint32
  StrId* = distinct uint32
  SymId* = distinct uint32

func `==`*(a, b: NifToken): bool {.borrow.}
func `==`*(a, b: TagId): bool {.borrow.}
func `==`*(a, b: StrId): bool {.borrow.}
func `==`*(a, b: SymId): bool {.borrow.}

func hash*(x: TagId): Hash {.borrow.}
func hash*(x: StrId): Hash {.borrow.}
func hash*(x: SymId): Hash {.borrow.}

func `$`*(x: TagId): string {.borrow.}
func `$`*(x: StrId): string {.borrow.}
func `$`*(x: SymId): string {.borrow.}

# ── bit-packing constants ────────────────────────────────────────────────

const
  KindBits*    = 4'u32
  KindMask*    = (1'u32 shl KindBits) - 1'u32       # 0x0F
  PayloadBits* = 32'u32 - KindBits                  # 28
  PayloadMask* = (1'u32 shl PayloadBits) - 1'u32    # 0x0FFFFFFF
  IdPayloadMax* = PayloadMask shr 1'u32

  TagBits*     = 9'u32
  TagShift*    = KindBits                           # 4
  TagMask*     = (1'u32 shl TagBits) - 1'u32        # 0x1FF
  JumpShift*   = KindBits + TagBits                 # 13
  JumpBits*    = 32'u32 - JumpShift                 # 19
  InlineJumpCap* = (1'u32 shl JumpBits) - 1'u32     # 524287

func kind*(n: NifToken): NifKind {.inline.} = NifKind(uint32(n) and KindMask)
  ## A `func` (not a `template`) so downstream `export … except kind` can drop
  ## it — nimony's `except` cannot filter a name that has a template overload.
template uoperand*(n: NifToken): uint32 = uint32(n) shr KindBits
template soperand*(n: NifToken): int32 =
  ## Sign-extended 28-bit payload (for inline signed values).
  cast[int32](uint32(n)) shr KindBits.int32

template toX(k: NifKind; operand: uint32): uint32 =
  uint32(k) or (operand shl KindBits)

# ── atom constructors ────────────────────────────────────────────────────

func dotToken*(): NifToken {.inline.} = NifToken(uint32(DotToken))

# ── assertion failure helpers ────────────────────────────────────────────
#
# An `assert` whose message is computed (`"… " & $n.kind`) puts the string
# building in the proc's body. The build is cold — `assert` only runs it on
# failure — but its mere presence makes the proc a non-leaf, and arkham then
# homes locals in callee-saved registers and pushes them on every call. Measured:
# `tagLitToken`, a shift and an or, made two calls and pushed all six
# callee-saved registers for 35 instructions per call.
#
# Hoisting the message into a `{.noinline, noreturn.}` func fixes it without
# losing a single diagnostic: arkham does not treat a `noreturn` callee as a call
# point (see `analyser.noReturnCallees`), so the caller stays a leaf. The `when
# assertionsEnabled` keeps `-d:danger` / `-d:noAssertions` behaviour identical to
# the `assert` it replaces.

func failKind(what: string; k: NifKind) {.noinline, noreturn.} =
  failedAssertImpl(what & $k)

func failVal(what: string; v: uint32; tail: string) {.noinline, noreturn.} =
  failedAssertImpl(what & $v & tail)

template checkKind(cond: bool; what: string; k: NifKind) =
  when assertionsEnabled:
    if not cond: failKind(what, k)

template checkVal(cond: bool; what: string; v: uint32; tail: string) =
  when assertionsEnabled:
    if not cond: failVal(what, v, tail)

func tagLitToken*(t: TagId; jump: uint32 = 0): NifToken {.inline.} =
  let tagBits = uint32(t) and TagMask
  checkVal uint32(t) == tagBits, "tag id ", uint32(t), " exceeds 9 bits"
  assert jump <= InlineJumpCap, "use ExtendedSuffix for jump > InlineJumpCap"
  NifToken(uint32(TagLit) or (tagBits shl TagShift) or (jump shl JumpShift))

func charToken*(ch: char): NifToken {.inline.} =
  NifToken(toX(CharLit, uint32(ch)))

# Raw pool-ref constructors. They do not apply the writer's inline rule (see
# "String/sym layout" below), so a name of at most `StrInlineMaxLen` bytes gets
# an encoding the builders would never produce. Reach for `internedSymToken` /
# the `add*` builders unless you own both ends of the encoding. The `IdPayloadMax`
# bound is `PayloadMask shr 1` because one bit goes to the inline/pool-ref flag,
# so a larger id would overflow the payload instead of widening into an
# `ExtendedSuffix` (which a single token cannot express).
func strLitToken*(id: StrId): NifToken {.inline.} =
  assert uint32(id) <= IdPayloadMax
  NifToken(toX(StrLit, uint32(id) shl 1))    # bit 0 = 0 ⇒ pool ref
func symToken*(id: SymId): NifToken {.inline.} =
  assert uint32(id) <= IdPayloadMax
  NifToken(toX(Symbol, uint32(id) shl 1))
func symdefToken*(id: SymId): NifToken {.inline.} =
  assert uint32(id) <= IdPayloadMax
  NifToken(toX(SymbolDef, uint32(id) shl 1))
func identToken*(id: StrId): NifToken {.inline.} =
  assert uint32(id) <= IdPayloadMax
  NifToken(toX(Ident, uint32(id) shl 1))

func extendedSuffixToken*(high28: uint32): NifToken {.inline.} =
  assert high28 <= PayloadMask
  NifToken(toX(ExtendedSuffix, high28))

# ── Line info (LineInfoLit) ──────────────────────────────────────────────
# Line info is sparse: a `LineInfoLit` rides as a trailing suffix on a head
# token (after any value/jump `ExtendedSuffix`), emitted only where the
# position changes. The file is a `FileId` interned in `pool.filenames`;
# line/col are inline. Two fixed layouts of the (possibly suffix-extended)
# payload, chosen by whether the `LineInfoLit` carries its own trailing
# `ExtendedSuffix` (detected structurally — no flag bit):
#
#   Common (no suffix, 28 bits):  col 7 | file 7  | line 14
#   Overflow (one suffix, 56 bits): col 10 | file 14 | line 32
#
# Common matches nimony's `lineinfos` field sizes (line 14, col 7); file is
# trimmed 10→7. Any field past its common width bumps the whole value to the
# overflow layout.
#
# An optional `#comment#` decoration (a `StrId` into `pool.strings`) rides as
# one further `ExtendedSuffix` after the position word. To keep the layout
# selectable structurally (still no flag bit), a comment always forces the
# overflow position layout, so the count `k` of `ExtendedSuffix` words trailing
# the `LineInfoLit` decodes unambiguously:
#   k == 0  →  common position, no comment
#   k == 1  →  overflow position, no comment   (the two pre-comment cases)
#   k >= 2  →  overflow position (word 0) + comment id in words 1.. (28-bit
#             chunks, low first; a 2nd word only for ids past 2^28)
# The head-skip walk (`tokenWidth`, `kind >= ExtendedSuffix`) already absorbs
# these extra words, so navigation needs no change.

const
  LiColBitsC*  = 7'u32
  LiFileBitsC* = 7'u32
  LiLineBitsC* = 14'u32
  LiColMaxC*   = (1'u32 shl LiColBitsC) - 1'u32      # 127
  LiFileMaxC*  = (1'u32 shl LiFileBitsC) - 1'u32     # 127
  LiLineMaxC*  = (1'u32 shl LiLineBitsC) - 1'u32     # 16383

  LiColBitsX  = 10'u64
  LiFileBitsX = 14'u64
  LiColMaskX  = (1'u64 shl LiColBitsX) - 1'u64
  LiFileMaskX = (1'u64 shl LiFileBitsX) - 1'u64
  LiLineMaskX = (1'u64 shl 32'u64) - 1'u64

type
  NifLineInfo* = object
    file*: FileId
    line*, col*: int32
    comment*: StrId
      ## Optional NIF `#…#` decoration on the head, interned in `pool.strings`
      ## (`StrId(0)` = none). Carried in the `LineInfoLit` suffix; see below.

const
  NoNifLineInfo* = NifLineInfo(file: NoFile, line: 0'i32, col: 0'i32,
                               comment: StrId(0))

func isValid*(x: NifLineInfo): bool {.inline.} = x.file.isValid

func `==`*(a, b: NifLineInfo): bool {.inline.} =
  ## Explicit because Nimony does not synthesize structural `==`/`hash` for
  ## objects (frontend code keeps infos in HashSets, e.g. error dedup).
  a.file == b.file and a.line == b.line and a.col == b.col and
    a.comment == b.comment

func hash*(x: NifLineInfo): Hash {.inline.} =
  hash((uint64(uint32(x.file)) shl 32) xor (uint64(cast[uint32](x.line)) shl 16) xor
       (uint64(cast[uint32](x.col)) shl 8) xor uint64(uint32(x.comment)))

func fitsCommonLineInfo(file: FileId; line, col: int32): bool {.inline.} =
  uint32(file) <= LiFileMaxC and uint32(col) <= LiColMaxC and
    uint32(line) <= LiLineMaxC

func encodeLineInfoCommon(file: FileId; line, col: int32): uint32 {.inline.} =
  (uint32(col) and LiColMaxC) or
  ((uint32(file) and LiFileMaxC) shl LiColBitsC) or
  ((uint32(line) and LiLineMaxC) shl (LiColBitsC + LiFileBitsC))

func encodeLineInfoWide(file: FileId; line, col: int32): uint64 {.inline.} =
  (uint64(col) and LiColMaskX) or
  ((uint64(file) and LiFileMaskX) shl LiColBitsX) or
  ((uint64(line) and LiLineMaskX) shl (LiColBitsX + LiFileBitsX))

# ── TagLit field accessors (raw — don't consult the suffix) ──────────────

func rawJump(n: NifToken): uint32 {.inline.} =
  checkKind n.kind == TagLit, "rawJump on ", n.kind
  uint32(n) shr JumpShift

func rawTag(n: NifToken): TagId {.inline.} =
  checkKind n.kind == TagLit, "rawTag on ", n.kind
  TagId((uint32(n) shr TagShift) and TagMask)

func setJump*(n: var NifToken; j: uint32) {.inline.} =
  checkKind n.kind == TagLit, "setJump on ", n.kind
  checkVal j <= InlineJumpCap, "jump ", j, " exceeds 19 bits"
  let preserved = uint32(n) and ((1'u32 shl JumpShift) - 1'u32)  # kind+tag
  n = NifToken(preserved or (j shl JumpShift))

func setTag*(n: var NifToken; t: TagId) {.inline.} =
  checkKind n.kind == TagLit, "setTag on ", n.kind
  let tagBits = uint32(t) and TagMask
  checkVal uint32(t) == tagBits, "tag id ", uint32(t), " exceeds 9 bits"
  n = NifToken((uint32(n) and not (KindMask or (TagMask shl TagShift))) or
               uint32(TagLit) or (tagBits shl TagShift))

# ── Pool (literals) and TagPool (tags) ───────────────────────────────────
# Two refs, deliberately split:
#
# * `Pool` (literals) is sharable across adapters — a string is a string,
#   whether it came from JSON or HTML, and cross-format dedup is the
#   whole point.
# * `TagPool` is language-specific. Each adapter creates its own and
#   registers its tag enum in ordinal order at startup, so the resulting
#   TagId equals the enum ordinal and `cast[MyTag](c.cursorTagId.uint32)`
#   is a register-to-register move with no memory access. Sharing a tag
#   pool across adapters destroys that property and gives no benefit
#   (tag namespaces don't overlap meaningfully).

# ── Symbols are objects, not strings (#2457) ─────────────────────────────
#
# A NIF symbol is `<name>.<disamb>`, `<name>.<disamb>.<module>` or
# `<name>.<disamb>.<dedup>.<module>`, and the rest of the compiler used to take
# that apart again at every question it asked. The pool stores the taken-apart
# form, so every question below is a field read and nothing re-derives anything.

type
  NifSymbol* = object
    ## A NIF symbol, taken apart. The three names are ids into `Pool.strings`:
    ## a module suffix is repeated by every symbol that comes from that module
    ## (54 modules for 8044 symbols in a typical nimsem module), so asking
    ## "same module?" must not mean building two strings and comparing them.
    name*: StrId
    disamb*: int32
      ## `NoDisamb` when the spelling has none that is a number -- then `name`
      ## holds everything up to the module suffix, and the symbol round-trips
      ## unchanged. That covers an atom that is not a symbol at all (`[]=`) and
      ## the reserved disambiguators older artifacts still carry
      ## (`_exit.sys.mod`, `p.0h107`).
    dedup*: StrId   ## `StrId(0)` unless the symbol is a generic instantiation
    module*: StrId  ## `StrId(0)` for a local symbol

const
  NoDisamb* = -1'i32

func `==`*(a, b: NifSymbol): bool {.inline.} =
  a.name == b.name and a.disamb == b.disamb and
  a.dedup == b.dedup and a.module == b.module

func hash*(s: NifSymbol): Hash =
  ## Four ids mixed, not a string walked: this is what the pool hashes on every
  ## intern, and the reason interning a symbol stopped costing a string hash.
  var h = uint64(uint32(s.name)) * 0x9E3779B97F4A7C15'u64
  h = (h xor uint64(uint32(s.disamb))) * 0x9E3779B97F4A7C15'u64
  h = (h xor uint64(uint32(s.dedup))) * 0x9E3779B97F4A7C15'u64
  h = (h xor uint64(uint32(s.module))) * 0x9E3779B97F4A7C15'u64
  result = cast[Hash](h)

type
  Pool* = ref object
    ## Pool pool — only categories where dedup genuinely pays:
    ## strings and symbols. Integers / unsigned integers / floats are
    ## stored entirely inside the token stream (using a chain of
    ## `ExtendedSuffix` tokens to widen the carrier), so there's no
    ## pool for them — no hash lookups, no auto-tune machinery.
    strings*:   BiTable[StrId, string]
    symbols*:   BiTable[SymId, NifSymbol]
    filenames*: BiTable[FileId, string]
      ## Source filenames referenced by `LineInfoLit` tokens. Line/col are
      ## encoded inline in the token; only the filename is interned here.

  TagPool* = ref object
    tags*: BiTable[TagId, string]
      ## Tag spelling ⇔ id, not bounded by the 9-bit tag field: ids past
      ## `TagMask` are perfectly legal, they just cost a second token to spell
      ## (see `escapeTag`).
    escapeTag*: TagId
      ## The **escape tag** of this adapter, or `0` if it has none.
      ##
      ## A tag id is 9 bits in the token (`TagBits`), so the first 511 tags cost
      ## one token. That is ample for a language vocabulary and hopeless for an
      ## instruction set: nativenif alone spells 282 machine mnemonics, and each
      ## further target (Cortex-M, RISC-V) wants a few hundred more.
      ##
      ## Rather than cap the pool there, an adapter may nominate one tag as the
      ## escape: an id that does not fit is then stored as `(<escapeTag> <id> …)`,
      ## the id carried by an ordinary inline `IntLit` first child. `openTag`
      ## does that itself and the serializers undo it, so the NIF *text* is
      ## unchanged, the binary token format is unchanged, and the pool is
      ## effectively unbounded. Only the ids past `TagMask` pay the extra token.
      ##
      ## What an adapter has to know is that an escaped node's id is not
      ## `cursorTagId` (ask `resolvedTagId`) and that its operands start one
      ## token later.

func newPool*(): Pool =
  Pool(strings:   initBiTable[StrId, string](),
       symbols:   initBiTable[SymId, NifSymbol](),
       filenames: initBiTable[FileId, string]())

func newTagPool*(): TagPool =
  ## All BiTable ids start at 1 (id 0 is the "not used" sentinel).
  ## Adapters whose enum has ordinal 0 as the first real value bridge
  ## the gap with a `+/- 1` shim in their `tagId` / `myKind` helpers
  ## (see jsonnif/htmlnif).
  TagPool(tags: initBiTable[TagId, string](), escapeTag: TagId(0))

proc registerTag*(tp: TagPool; tag: string): TagId =
  ## Intern a tag string. Adapters call this in enum-ordinal order at
  ## startup so the returned TagId equals the enum ordinal (1-based).
  tp.tags.getOrIncl(tag)

const
  FirstEscapeId* = TagMask + 1'u32
    ## The first tag id that no longer fits the 9-bit tag field, hence the first
    ## one an adapter must spell through its `escapeTag`. Registering tags is
    ## otherwise unaffected: `registerTag` keeps counting.

template hasEscapes*(tp: TagPool): bool = tp.escapeTag != TagId(0)

proc createTags*[E: enum](): TagPool =
  ## One-shot tag-pool builder for an adapter's enum. Registers every
  ## value of `E` in ordinal order using its string form (`$e`), so the
  ## resulting TagIds are `1, 2, …` matching the `tagId` / `myKind`
  ## `+/- 1` shim. Replaces hand-rolled `createJsonTagPool` /
  ## `createHtmlTagPool` boilerplate.
  ##
  ## The assertion guards against an enum with holes or out-of-order
  ## ordinals — those would silently break the `cast[E](tagId-1)` path.
  result = newTagPool()
  for e in E.low..E.high:
    let id = result.registerTag($e)
    assert id.uint32 == e.uint32 + 1'u32,
      "createTags: enum/TagId misalignment for " & $e & " (got id " & $id & ")"

template tagName*(tp: TagPool; t: TagId): lent string = tp.tags[t]
# Direct pool lookups (only meaningful for pool-mode payloads — inline
# strings/syms don't have ids). Prefer the cursor-side `strVal(c)` /
# `symName(c)` accessors which handle both modes transparently.
template poolStr*(p: Pool; s: StrId): lent string = p.strings[s]

# ── Asking a symbol what it is ───────────────────────────────────────────

func sym*(p: Pool; id: SymId): NifSymbol {.inline.} =
  ## The symbol `id`, taken apart. A field read.
  p.symbols[id]

func strOrEmpty(p: Pool; s: StrId): string {.inline.} =
  if s == StrId(0): "" else: p.strings[s]

func symBasename*(p: Pool; id: SymId): string =
  ## The identifier of `id`, without disambiguator, key or module suffix:
  ## `abc.12.Ikey.mod` gives `abc`. A name may contain dots itself
  ## (`Pool.Obj.0` gives `Pool.Obj`), and an atom that is not a symbol at all
  ## gives `""` -- it has no identifier to name.
  let s = p.symbols[id]
  if s.disamb == NoDisamb: "" else: p.strings[s.name]

func symNameId*(p: Pool; id: SymId): StrId {.inline.} =
  ## `symBasename` as an id -- the one to compare identifiers by.
  p.symbols[id].name

func symVersionedBasename*(p: Pool; id: SymId): string =
  ## The identifier with its disambiguator, without key or module suffix:
  ## `abc.12.Ikey.mod` gives `abc.12`. That is a name for the routine, not for
  ## one instantiation of it -- `symWithoutModule` is the one that keeps the
  ## key. An atom that is not a symbol gives `""`.
  let s = p.symbols[id]
  if s.disamb == NoDisamb:
    result = ""
  else:
    result = p.strings[s.name]
    result.add '.'
    result.addInt s.disamb

func symIsInstantiation*(p: Pool; id: SymId): bool =
  ## Whether `id` carries a deduplication key -- the `Ikey` of
  ## `abc.12.Ikey.mod`, which every module needing that instantiation derives
  ## the same way. That is what makes `symWithoutModule` a cross-module
  ## identity for it and only for it.
  ##
  ## A single key, spelled the way nimony spells one: a name with two of them
  ## (`foo.0.Ia.Ib.mod`) is not an instantiation of anything this toolchain
  ## minted, and nifasm merges symbols by this answer -- it once hand-rolled
  ## its own and merged such a name wrongly.
  let d = p.symbols[id].dedup
  if d == StrId(0): return false
  let key = p.strings[d]
  if key.len == 0 or key[0] != 'I': return false
  for c in key:
    if c == '.': return false
  result = true

func symWithoutModule*(p: Pool; id: SymId): string =
  ## `id` minus its module suffix: `abc.12.Ikey.mod` gives `abc.12.Ikey`, and a
  ## local symbol gives itself. For an instantiation this is the name every
  ## module that needs it arrives at independently, so it is the key to merge
  ## the copies by -- DCE, the type-key builder and overload resolution all use
  ## it for exactly that.
  let s = p.symbols[id]
  result = p.strings[s.name]
  if s.disamb != NoDisamb:
    result.add '.'
    result.addInt s.disamb
  if s.dedup != StrId(0):
    result.add '.'
    result.add p.strings[s.dedup]

func symSameEntity*(p: Pool; a, b: SymId): bool =
  ## Whether two distinct symbols name the same entity seen from two modules:
  ## both are instantiations and everything but the module suffix matches.
  if a == b: return true
  let sa = p.symbols[a]
  let sb = p.symbols[b]
  result = sa.dedup != StrId(0) and sa.dedup == sb.dedup and
           sa.name == sb.name and sa.disamb == sb.disamb

func symModule*(p: Pool; id: SymId): string {.inline.} =
  ## The module suffix of `id`, `""` when it is local. For the places that need
  ## the suffix as a string -- a table key, a file name, a `(strlit)` -- while
  ## `sym(p, id).module` is what a comparison should use.
  strOrEmpty(p, p.symbols[id].module)

func symIsLocal*(p: Pool; id: SymId): bool {.inline.} =
  ## Whether `id` has no module suffix. A question about the module, never
  ## about how many dots the spelling has: real names contain dots
  ## (`Pool.Obj`, `dollar`.CaseMode`, `..<`).
  p.symbols[id].module == StrId(0)

func symModuleIs*(p: Pool; id: SymId; suffix: string): bool =
  ## Whether `id` comes from the module `suffix`. Builds nothing.
  let m = p.symbols[id].module
  result = m != StrId(0) and p.strings[m] == suffix

func digitCount(x: int32): int {.inline.} =
  result = 1
  var v = x div 10
  while v > 0:
    inc result
    v = v div 10

func symSpellingLen*(p: Pool; id: SymId): int =
  ## How long `symString` would be, without building it. The token writers ask
  ## only to decide whether the name fits inside the token itself.
  let s = p.symbols[id]
  result = p.strings[s.name].len
  if s.disamb != NoDisamb: result += 1 + digitCount(s.disamb)
  if s.dedup != StrId(0): result += 1 + p.strings[s.dedup].len
  if s.module != StrId(0): result += 1 + p.strings[s.module].len

func symString*(p: Pool; s: NifSymbol): string =
  ## The spelling `s` would be interned under.
  result = p.strings[s.name]
  if s.disamb != NoDisamb:
    result.add '.'
    result.addInt s.disamb
  if s.dedup != StrId(0):
    result.add '.'
    result.add p.strings[s.dedup]
  if s.module != StrId(0):
    result.add '.'
    result.add p.strings[s.module]

func symString*(p: Pool; id: SymId): string {.inline.} =
  ## The whole spelling of `id`. Builds a string, so it is for the places that
  ## genuinely need one -- the C mangler, error messages, serialization -- and
  ## never for asking a question the accessors above answer.
  symString(p, p.symbols[id])

const
  DisambMax* = int(high(int32))
    ## Largest disambiguator `NifSymbol.disamb` can hold.

func parseDisamb*(s: string; start, len: int): int =
  ## The value of the disambiguator spelled by `s[start ..< start+len]`, or -1
  ## when that is not how NIF spells a number:
  ##
  ## * digits only -- `p.0h107` names no `p` with a disambiguator;
  ## * no leading zero -- `d.00` is a name, and deliberately so: no user symbol
  ##   can collide with a field the compiler injects (`typenav.DataField`);
  ## * small enough to fit the field.
  ##
  ## A spelling that fails any of these keeps its tail inside the name, which is
  ## what lets every symbol round-trip through the pool unchanged. The reader's
  ## split-symbol path asks this too, so the two agree about the same bytes.
  if len == 0: return -1
  if len > 1 and s[start] == '0': return -1
  result = 0
  for i in start ..< start+len:
    if s[i] notin {'0'..'9'}: return -1
    result = result * 10 + (ord(s[i]) - ord('0'))
    if result > DisambMax: return -1

type
  Spelling = object
    ## Where each part of `<name>.<disamb>[.<dedup>].<module>` sits inside the
    ## string that spells it. Private: it exists to build a `NifSymbol` and to
    ## look one up, and both are here.
    nameLen: int
    disamb: int32          ## `NoDisamb` when there is none that is a number
    dedupStart, dedupLen: int
    moduleStart, moduleLen: int

func splitSpelling(s: string): Spelling =
  ## The module is the last dot-separated component -- unless it starts with a
  ## digit, which makes it the disambiguator and the symbol local. `p.0h107` is
  ## a local whose disambiguator an inliner minted, not a symbol from a module
  ## called `0h107`.
  ##
  ## The name/disambiguator boundary needs the digit anchor, because a name may
  ## contain dots itself (`Pool.Obj.0`, `a.b.c.23`, `..<.3`) and only the digit
  ## tells the two apart. Everything not accounted for stays in the name.
  result = Spelling(nameLen: s.len, disamb: NoDisamb,
                    dedupStart: 0, dedupLen: 0, moduleStart: 0, moduleLen: 0)
  var lastDot = -1
  for k in 0 ..< s.len:
    if s[k] == '.': lastDot = k
  var head = s.len
  if lastDot >= 0:
    if lastDot+1 < s.len and s[lastDot+1] notin {'0'..'9'}:
      result.moduleStart = lastDot+1
      result.moduleLen = s.len - (lastDot+1)
      head = lastDot
    elif lastDot == s.len-1:
      head = lastDot
  result.nameLen = head

  var i = head - 2
  while i > 0:
    if s[i] == '.' and s[i+1] in {'0'..'9'}: break
    dec i
  if i <= 0: return  # no numeric disambiguator: the head is all name

  var d = i+1
  while d < head and s[d] in {'0'..'9'}: inc d
  var disambLen = head - (i+1)
  if d < head and s[d] == '.':
    disambLen = d - (i+1)
  let v = parseDisamb(s, i+1, disambLen)
  if v < 0: return   # `p.0h107`, `d.00`: it belongs to the name
  result.nameLen = i
  result.disamb = int32(v)
  if d < head and s[d] == '.':
    result.dedupStart = d+1
    result.dedupLen = head - (d+1)

proc symRecord*(p: Pool; s: string): NifSymbol =
  ## Take a spelling apart into the record the pool stores, interning each
  ## component. Every spelling round-trips: one whose disambiguator is not a
  ## number keeps it inside the name (`NoDisamb`), so the reserved forms older
  ## artifacts carry (`_exit.sys.mod`, `p.0h107`) come back out unchanged.
  assert s.len == 0 or s[s.len-1] != '.',
    "a symbol reaches the pool with its module suffix expanded, never as `" & s & "`"
  let sl = splitSpelling(s)
  result = NifSymbol(name: p.strings.getOrIncl(substr(s, 0, sl.nameLen-1)),
                     disamb: sl.disamb, dedup: StrId(0), module: StrId(0))
  if sl.dedupLen > 0:
    result.dedup = p.strings.getOrIncl(substr(s, sl.dedupStart,
                                              sl.dedupStart+sl.dedupLen-1))
  if sl.moduleLen > 0:
    result.module = p.strings.getOrIncl(substr(s, sl.moduleStart,
                                               sl.moduleStart+sl.moduleLen-1))

proc symId*(p: Pool; s: string): SymId {.inline.} =
  ## Intern a symbol given its whole spelling. This is what the reader and the
  ## deserializers have; code that mints a symbol should say what its parts are
  ## instead (the overload below).
  p.symbols.getOrIncl(symRecord(p, s))

proc symId*(p: Pool; name: string; disamb: int; module = ""; dedup = ""): SymId =
  ## Intern a symbol from its parts. `module` empty means a local symbol.
  var r = NifSymbol(name: p.strings.getOrIncl(name), disamb: int32(disamb),
                    dedup: StrId(0), module: StrId(0))
  if dedup.len > 0: r.dedup = p.strings.getOrIncl(dedup)
  if module.len > 0: r.module = p.strings.getOrIncl(module)
  result = p.symbols.getOrIncl(r)

proc symId*(p: Pool; s: NifSymbol): SymId {.inline.} =
  p.symbols.getOrIncl(s)

func isLocal*(s: NifSymbol): bool {.inline.} = s.module == StrId(0)

# ── The classic string-shaped view of the symbol pool ────────────────────
#
# The Nim compiler's IC modules speak to the symbol pool as a
# `BiTable[SymId, string]`, and ask it exactly four things:
# `pool.syms.getOrIncl(name)`, `pool.syms[id]`, `pool.syms.getKeyId(name)` and
# `poolSym(pool, id)`. That is the surface `lib/nifstreams.nim` exists to keep
# working, and it must keep working across the flip (#2457): the pool stores
# `NifSymbol` records now, so `syms` is a view answering those questions with
# `symId` / `symString`.
#
# Twelve files in `nim/compiler` import this library, and CI is the only place
# they are compiled against it: its setup symlinks `nim/dist/nimony` to the
# nimony checkout, while a local Nim has a copy of its own. So a change to the
# names below builds green here and red there -- keep them, or fix Nim first.
#
# Nimony's own code does not use it: it asks the accessors above, which do not
# build a string to ask a question.

type
  SymPool* = object
    # Not named `p`: the constructor below is written inside a template whose
    # parameter would then substitute the field name too, and the expansion
    # stops parsing.
    pool: Pool

template syms*(p: Pool): SymPool = SymPool(pool: p)

template poolSym*(p: Pool; s: SymId): string = symString(p, s)
  ## The classic name for `symString`, and the fourth thing the Nim compiler's
  ## IC modules ask (`ast2nif.indexFromBif`). It used to yield `lent string`
  ## straight out of the pool; the pool has no string to lend now, so this
  ## builds one -- the callers all wanted a copy anyway (a table key, a name to
  ## re-emit).

proc getOrIncl*(s: SymPool; name: string): SymId {.inline.} =
  symId(s.pool, name)

func `[]`*(s: SymPool; id: SymId): string {.inline.} =
  symString(s.pool, id)

func len*(s: SymPool): int {.inline.} =
  s.pool.symbols.len

proc getKeyId*(s: SymPool; name: string): SymId =
  ## The id `name` already has, or `SymId(0)` when the pool does not hold it.
  ## Looks up without interning anything: a component this pool never saw is
  ## proof the symbol is not in it, which is the answer the caller wanted.
  ensureIndexed s.pool.strings
  ensureIndexed s.pool.symbols
  let sl = splitSpelling(name)
  var r = NifSymbol(name: s.pool.strings.getKeyId(substr(name, 0, sl.nameLen-1)),
                    disamb: sl.disamb, dedup: StrId(0), module: StrId(0))
  if sl.dedupLen > 0:
    r.dedup = s.pool.strings.getKeyId(substr(name, sl.dedupStart,
                                             sl.dedupStart+sl.dedupLen-1))
    if r.dedup == StrId(0): return SymId(0)
  if sl.moduleLen > 0:
    r.module = s.pool.strings.getKeyId(substr(name, sl.moduleStart,
                                              sl.moduleStart+sl.moduleLen-1))
    if r.module == StrId(0): return SymId(0)
  if r.name == StrId(0): return SymId(0)
  result = s.pool.symbols.getKeyId(r)

# ── Storage / CursorOwner / Cursor ───────────────────────────────────────

type
  Storage = ptr UncheckedArray[NifToken]
  CursorOwner = ptr CursorOwnerObj
  CursorOwnerObj = object
    rc: int
    data: Storage
    pool: Pool      ## literals (sharable across adapters)
    tags: TagPool   ## tag space (per-adapter)
    ## Both ref-tracked manually via GC_ref/GC_unref since this object
    ## lives in raw `alloc`'d memory and ARC won't trace ref fields here.

  Cursor* = object
    owner: CursorOwner
    p: ptr NifToken
    rem: int

  CursorScope* = object ## Saved outer bounds for bounded cursor traversal.
    savedP: ptr NifToken
    savedRem: int
    bodyLen: int

proc decRcAndFree(owner: CursorOwner) =
  ## A proc, not a template, and deliberately not `.inline`: this is the cold
  ## free path behind every `=destroy`/`=dup` hook. As a template it was
  ## expanded into the hooks' bodies, so the (correctly) `.inline` hooks
  ## dragged the whole ORC free machinery into every splice site — the single
  ## largest source of backend IR blowup. As an out-of-line proc the hooks
  ## splice as the few tokens they read as: a nil test and a call.
  dec owner.rc
  if owner.rc == 0:
    if owner.data != nil: dealloc(owner.data)
    if owner.pool != nil:
      GC_unref(owner.pool)
      owner.pool = nil
    if owner.tags != nil:
      GC_unref(owner.tags)
      owner.tags = nil
    dealloc(owner)

when defined(nimonyPlugin):
  # ── The plugin build's process-wide pools ──────────────────────────────
  #
  # A nimony plugin is an executable that transforms one tree in one tag
  # namespace, and `plugins.NifBuilder` is a plain alias for `TokenBuf`, so a
  # plugin author can hand the API a builder `createTree` never minted: an
  # object field, a `default(...)`, a `seq` slot. That API is public and stays
  # total, so the plugin build keeps a process-wide default to bind such a
  # buffer to — `src/nimony/lib/plugins.nim` installs it at module init.
  #
  # `-d:nimonyPlugin` is set by `semos.pluginCompileCmd` for every plugin
  # sub-compile and by nothing else, so the compiler's own nifcore — the
  # subject of nim-lang/nimony#2456 — contains no mutable module-level state
  # whatsoever, and every buffer in it carries pools threaded in at
  # construction.
  var
    fallbackPool*: Pool = nil
      ## Plugin-process default literals pool; nil in every other build.
    fallbackTags*: TagPool = nil
      ## Plugin-process default tag pool, same contract as `fallbackPool`.

  template defaultPool(): Pool = fallbackPool
  template defaultTags(): TagPool = fallbackTags
else:
  template defaultPool(): Pool = nil
  template defaultTags(): TagPool = nil

# Deliberately procs: under `-d:nimonyPlugin` these consult the plugin's
# fallback pools, which are module-level state. Keep them explicit until the
# plugin-state design replaces the fallback globals.
proc pool*(c: Cursor): Pool {.inline.} =
  ## Literals pool the cursor's underlying buffer was built against, or the
  ## plugin build's default (`nil` everywhere else) when it carries none.
  if c.owner != nil and c.owner.pool != nil: c.owner.pool else: defaultPool()

proc tags*(c: Cursor): TagPool {.inline.} =
  ## Tag pool the cursor's underlying buffer was built against, or the plugin
  ## build's default (`nil` everywhere else) when it carries none. Adapter code
  ## is expected to know which TagPool layout to expect, so callers typically
  ## reach for `cast[MyTag](c.cursorTagId.uint32)` instead of consulting
  ## `c.tags`.
  if c.owner != nil and c.owner.tags != nil: c.owner.tags else: defaultTags()

proc escapeTagOf*(c: Cursor): TagId {.inline.} =
  ## The adapter's escape tag, or `TagId(0)` when it declares none — which is
  ## also what a cursor with no tag pool at all answers, since "no escape space"
  ## is exactly what `TagId(0)` means.
  ##
  ## Exists to be read without `tags`. `tags` returns the pool by value, and a
  ## `ref` returned by value is an owned temporary: ARC pairs every call with an
  ## incRef and a decRef, and the decRef has to carry the pool's whole destructor
  ## behind it — a `BiTable` of strings — so the one-line accessor lowers to
  ## several thousand tokens of Leng and stops being inlinable at all. On nifbench
  ## `tags` plus that destructor cost more than `skip` and `symId` together, for a
  ## pool that outlives the program. Reading the field through the raw owner
  ## pointer takes no reference and reaches no hook.
  if c.owner != nil and c.owner.tags != nil:
    result = c.owner.tags.escapeTag
  else:
    result = TagId(0)
    when defined(nimonyPlugin):
      if fallbackTags != nil: result = fallbackTags.escapeTag

func toUniqueId*(c: Cursor): int {.inline.} =
  ## A stable identity for the cursor's *position*: two cursors over the same
  ## buffer at the same token share it, distinct positions differ. Suitable as a
  ## `HashSet[int]`/`IntSet` key (e.g. type-traversal dedup). Not stable across
  ## buffers or runs — it is the underlying token pointer reinterpreted.
  cast[int](c.p)

when defined(nimAllowNonVarDestructor) and defined(gcDestructors):
  proc `=destroy`*(c: Cursor) {.inline.} =
    if c.owner != nil: decRcAndFree(c.owner)
else:
  proc `=destroy`*(c: var Cursor) {.inline.} =
    if c.owner != nil: decRcAndFree(c.owner)

func `=wasMoved`*(c: var Cursor) {.inline.} =
  c.owner = nil
  c.p = nil
  c.rem = 0

proc `=copy`*(dest: var Cursor; src: Cursor) {.inline.} =
  if dest.owner != src.owner or dest.p != src.p:
    `=destroy`(dest)
    if src.owner != nil: inc src.owner.rc
    dest.owner = src.owner
    dest.p = src.p
  dest.rem = src.rem

proc `=dup`*(src: Cursor): Cursor {.nodestroy, inline.} =
  result = Cursor(owner: src.owner, p: src.p, rem: src.rem)
  if result.owner != nil: inc result.owner.rc

# ── Cursor primitives ────────────────────────────────────────────────────

const nifcoreChecks* = defined(nifcoreChecks)
  ## Internal cursor invariants (`load`, `kind`) are checked only when this is
  ## explicitly requested, not under plain `-d:release`.
  ##
  ## `load` is the single most executed routine in the whole toolchain — every
  ## `kind`, `tokenWidth`, `combinedPayload` and literal decode bottoms out in
  ## it. Its two-condition assert was more than the check: it made `load`'s NIFC
  ## body 131 tokens, over the inliner's 100-token bound, so `load` and its
  ## callers stayed real calls — 28 instructions for `kind`, whose body is two.
  ## The invariant it guards (a cursor is non-nil and has tokens left) is an
  ## internal one: a violation is a nifcore bug, and every walk re-establishes it
  ## structurally. Build with `-d:nifcoreChecks` to get it back.

func load*(c: Cursor): NifToken {.inline.} =
  when nifcoreChecks:
    assert c.p != nil and c.rem > 0
  c.p[]

template peekAhead(c: Cursor; offset: int): NifToken =
  cast[ptr NifToken](cast[uint](c.p) +
                     uint(offset) * sizeof(NifToken).uint)[]

template advanceBy(c: var Cursor; n: int) =
  # Capture `n` once — callers pass `tokenWidth(c)`, which reads c.p, and
  # re-evaluating after we move c.p would read the wrong token.
  let advance = n
  c.p = cast[ptr NifToken](cast[uint](c.p) +
                           uint(advance) * sizeof(NifToken).uint)
  if c.rem > 0:
    c.rem = if c.rem >= advance: c.rem - advance else: 0

func cursorIsNil*(c: Cursor): bool {.inline.} = c.p == nil

func kind*(c: Cursor): NifKind {.inline.} =
  ## Effective kind of the value at the cursor. Always one load + one
  ## mask — the cursor lands on the kinded token; any `ExtendedSuffix`
  ## sits *after* it and is only consulted when extended bits are needed.
  c.load.kind

func tokenWidth*(c: Cursor): int {.alwaysInline.} =
  ## Tokens occupied by the head of the current value — the kinded
  ## token plus any consecutive `ExtendedSuffix` tokens chained behind
  ## it. A TagLit's body is not included.
  ##
  ## Chains are unbounded in principle; in practice the writers in
  ## nifcore emit at most 2 suffixes (enough to cover int64/float64 /
  ## 47-bit jumps / 55-bit pool ids). The hot path — no suffix at all
  ## — is one peek + one branch.
  ##
  ## Written as nested `if`s ending in `break`s rather than a `while` over a
  ## conjunction, and deliberately without a `noinline` slow-path helper.
  ##
  ## Do not give this one the hot/cold treatment `combinedPayload` gets, even
  ## though the two look alike. Measured on nifbench: splitting `combinedPayload`
  ## is −0.68 % instructions, splitting this is **+6.5 M (a loss)**, and doing
  ## both is only −0.46 % — the loss here eats a third of the win there. The hot
  ## path returns a *constant*, so the call it saves is already the cheapest kind
  ## while the wrapper still costs a branch at all 10 M call sites. Reasons:
  ##  * a conjunction whose second operand contains a call cannot be handed to
  ##    the backend as branches, so it materialises a bool in an if/else
  ##    diamond — 9 x86 instructions and ~90 NIFC tokens for two compares;
  ##  * factoring the chain walk into a helper made this routine a non-leaf,
  ##    and arkham then homes its locals in callee-saved registers and pushes
  ##    them in the prologue on every call, including the overwhelmingly common
  ##    no-suffix path. That cost more than the loop it removed (`parse` +8%).
  ##
  ## `{.alwaysInline.}` is load-bearing for the native backend. Hexer's
  ## inliner ignores `.inline` (it only auto-splices bodies ≤ 100 tokens, and
  ## this one is larger once `peekAhead` expands) while GCC `-O3` inlines the
  ## `static inline` C anyway. Without the force-splice, `skip`/`inc` call
  ## this and copy the 24-byte Cursor onto the stack for the by-value
  ## argument — the dominant arkham-vs-GCC gap on nifbench's walk/parse.
  ##
  ## Measured, not assumed: at 262 asm-NIF tokens this sits
  ## above `InlineTinyBound`, so the size heuristic never took it, and it is the
  ## one shape that pays — scalar in, scalar out, few live values, so the callee's
  ## push/pop and call/ret vanish and the caller adds no spill traffic. Measured
  ## on nimsem (128-invocation `check`, `-d:danger`): 55.320 G → 55.035 G Ir,
  ## **−0.51 %**, for +4 KB of image.
  ##
  ## The two neighbours that looked like the same shape on nifbench do not
  ## survive this measurement — do not annotate them: `inc` on top of this one is
  ## −0.36 % (i.e. it gives back a third of the win, while nifbench said it added
  ## to it), and `rawLineInfo` is **+0.22 %, a loss** — it returns an aggregate
  ## and holds ~20 live values, so the push/pop it removes comes straight back as
  ## frame traffic in every caller.
  result = 1
  if c.rem > 1:
    if peekAhead(c, 1).kind >= ExtendedSuffix:
      result = 2
      while c.rem > result:
        if peekAhead(c, result).kind < ExtendedSuffix: break
        inc result

func combinedPayloadSlow(c: Cursor): uint64 {.noinline.} =
  ## The suffix chain walk — see `tokenWidthSlow` for why it is `.noinline`.
  result = uint64(c.load.uoperand)
  var i = 1
  var shift = PayloadBits
  while true:
    result = result or (uint64(peekAhead(c, i).uoperand) shl shift)
    inc i
    shift += PayloadBits
    if shift >= 64'u32: break
    if c.rem <= i: break
    if peekAhead(c, i).kind != ExtendedSuffix: break
  assert not (c.rem > i and peekAhead(c, i).kind == ExtendedSuffix),
         "too many ExtendedSuffix tokens!"

func combinedPayload*(c: Cursor): uint64 {.alwaysInline.} =
  ## Combine the kinded token's 28-bit payload with any chained
  ## ExtendedSuffix tokens. Each suffix supplies the next 28 high bits.
  ##
  ## Hot path inline, cold path out of line. 7.3 M calls per nifbench run at 29
  ## instructions each, for a common case that is one load and one branch — 12
  ## of those 29 were callee-saved pushes and pops for registers only the chain
  ## walk uses. `{.alwaysInline.}` because the wrapper is 269 NIFC tokens once
  ## hexer has flattened it, far past `InlineTinyBound`; `combinedPayloadSlow`
  ## is `{.noinline.}` because otherwise it gets spliced back in here and the
  ## wrapper stops being worth inlining. **Both pragmas are load-bearing.**
  ## nifbench −0.68 % instructions, self-hosted compiler unchanged.
  ##
  ## `tokenWidth` looks like the same shape but must not get the same treatment
  ## — see the measurement in its doc comment.
  if c.rem > 1 and peekAhead(c, 1).kind == ExtendedSuffix:
    result = combinedPayloadSlow(c)
  else:
    result = uint64(c.load.uoperand)

# String/sym layout (StrLit, Ident, Symbol, SymbolDef):
#   bit 0      mode (1 = inline-short, 0 = pool ref)
#   inline:
#     bits 1..2   length (0..3)
#     bits 3..10  char 0 (if length ≥ 1)
#     bits 11..18 char 1 (if length ≥ 2)
#     bits 19..26 char 2 (if length ≥ 3)
#     bit 27      unused
#   pool ref:
#     bits 1..27  pool id (27 bits, or up to 55 with one ExtendedSuffix)
#
# Writer rule: `s.len <= 3` always goes inline, longer goes pool. That
# preserves the same-string ⇒ same-payload invariant (no string is
# encodable both ways in the same tree), so a token-payload equality
# test remains a valid same-pool string-equality fast path.

const
  StrInlineFlag* = 1'u32                 ## bit 0 = inline mode
  StrLengthShift* = 1'u32
  StrLengthMask* = 3'u32                 ## bits 1..2
  StrDataShift* = 3'u32                  ## bits 3..26 hold up to 3 bytes
  StrInlineMaxLen* = 3                   ## bytes that fit inline

func isInlineLit*(c: Cursor): bool {.inline.} =
  ## True if a StrLit/Ident/Symbol/SymbolDef stores its bytes inline.
  (c.load.uoperand and StrInlineFlag) != 0'u32

func inlineStrLen(payload: uint32): int {.inline.} =
  int((payload shr StrLengthShift) and StrLengthMask)

func readInlineStr(payload: uint32): string =
  let length = inlineStrLen(payload)
  result = newString(length)
  let chars = payload shr StrDataShift
  for i in 0 ..< length:
    result[i] = char((chars shr (uint32(i) * 8)) and 0xFF)

func strVal*(c: Cursor; pool: Pool): string =
  ## Decode a StrLit/Ident at the cursor into a `string`. Handles the
  ## inline-short path (no pool touch) and the pool-ref path (with or
  ## without an ExtendedSuffix extending the pool id).
  checkKind c.kind in {StrLit, Ident}, "strVal on ", c.kind
  let payload = c.load.uoperand
  if (payload and StrInlineFlag) != 0'u32:
    readInlineStr(payload)
  else:
    pool.strings[StrId(combinedPayload(c) shr 1)]

func encodeInlineStrView(s: openArray[char]): uint32 {.inline.} =
  result = StrInlineFlag or (uint32(s.len) shl StrLengthShift)
  for i in 0 ..< s.len:
    result = result or (uint32(byte(s[i])) shl (StrDataShift + uint32(i) * 8))

func sameChars(a, b: openArray[char]): bool =
  if a.len != b.len: return false
  for i in 0 ..< a.len:
    if a[i] != b[i]: return false
  result = true

func strEquals*(c: Cursor; pool: Pool; s: openArray[char]): bool {.inline.} =
  ## The StrLit/Ident at `c` equals `s`. Compared in place: an inline literal
  ## as its packed payload, a pooled one against the borrowed pool entry, so
  ## no `string` is built.
  checkKind c.kind in {StrLit, Ident}, "strEquals on ", c.kind
  let payload = c.load.uoperand
  if (payload and StrInlineFlag) != 0'u32:
    result = inlineStrLen(payload) == s.len and payload == encodeInlineStrView(s)
  else:
    result = sameChars(pool.strings[StrId(combinedPayload(c) shr 1)], s)

# The one-argument accessors below spell the pool lookup out rather than calling
# `pool(c)`. `pool` returns the pool by value, and a `ref` returned by value is an
# owned temporary — ARC pairs the call with an incRef and a decRef, and the decRef
# carries the `Pool`'s whole destructor (three `BiTable`s) behind it, for a pool
# that outlives the program. Passed as an argument the same field is borrowed and
# costs nothing, so the branch is written here where the value is consumed
# immediately. Same reasoning as `escapeTagOf`; measured together on nifbench.
# Deliberately procs: under `-d:nimonyPlugin` they fall back to the module-level
# pool globals, which the effect model cannot see.
proc strVal*(c: Cursor): string {.inline.} =
  when defined(nimonyPlugin):
    if c.owner != nil and c.owner.pool != nil: strVal(c, c.owner.pool)
    else: strVal(c, fallbackPool)
  else:
    assert c.owner != nil and c.owner.pool != nil,
      "strVal on a cursor with no literals pool"
    strVal(c, c.owner.pool)

proc strEquals*(c: Cursor; s: openArray[char]): bool {.inline.} =
  when defined(nimonyPlugin):
    if c.owner != nil and c.owner.pool != nil: strEquals(c, c.owner.pool, s)
    else: strEquals(c, fallbackPool, s)
  else:
    assert c.owner != nil and c.owner.pool != nil,
      "strEquals on a cursor with no literals pool"
    strEquals(c, c.owner.pool, s)

proc strId*(c: Cursor; pool: Pool): StrId =
  ## Stable pool id of the StrLit/Ident at `c` — the inverse of `strVal`.
  ## A pool-ref token already carries its id, so use it directly; only an inline
  ## short string (stored in the token itself) has to be interned. Mirrors
  ## `symId` and avoids the decode-then-reintern round trip of `strings[strVal]`.
  checkKind c.kind in {StrLit, Ident}, "strId on ", c.kind
  let payload = c.load.uoperand
  if (payload and StrInlineFlag) != 0'u32:
    pool.strings.getOrIncl(readInlineStr(payload))
  else:
    StrId(combinedPayload(c) shr 1)

proc strId*(c: Cursor): StrId {.inline.} =
  when defined(nimonyPlugin):
    if c.owner != nil and c.owner.pool != nil: strId(c, c.owner.pool)
    else: strId(c, fallbackPool)
  else:
    assert c.owner != nil and c.owner.pool != nil,
      "strId on a cursor with no literals pool"
    strId(c, c.owner.pool)

func symName*(c: Cursor; pool: Pool): string =
  checkKind c.kind in {Symbol, SymbolDef}, "symName on ", c.kind
  let payload = c.load.uoperand
  if (payload and StrInlineFlag) != 0'u32:
    readInlineStr(payload)
  else:
    symString(pool, SymId(combinedPayload(c) shr 1))

proc symName*(c: Cursor): string {.inline.} =
  when defined(nimonyPlugin):
    if c.owner != nil and c.owner.pool != nil: symName(c, c.owner.pool)
    else: symName(c, fallbackPool)
  else:
    assert c.owner != nil and c.owner.pool != nil,
      "symName on a cursor with no literals pool"
    symName(c, c.owner.pool)

proc symId*(c: Cursor; pool: Pool): SymId =
  ## Stable pool id of the Symbol/SymbolDef at `c` — the inverse of `symName`.
  ## A pool-ref token already carries its id, so use it directly; only an inline
  ## short name (stored in the token itself) has to be interned.
  checkKind c.kind in {Symbol, SymbolDef}, "symId on ", c.kind
  let payload = c.load.uoperand
  if (payload and StrInlineFlag) != 0'u32:
    symId(pool, readInlineStr(payload))
  else:
    SymId(combinedPayload(c) shr 1)

proc symId*(c: Cursor): SymId {.inline.} =
  when defined(nimonyPlugin):
    if c.owner != nil and c.owner.pool != nil: symId(c, c.owner.pool)
    else: symId(c, fallbackPool)
  else:
    assert c.owner != nil and c.owner.pool != nil,
      "symId on a cursor with no literals pool"
    symId(c, c.owner.pool)

# Int/UInt/Float: pure-inline via chainable ExtendedSuffix.
#
#   IntLit  payload: 28-bit signed (one token); 56-bit signed with one
#                    suffix; 84-bit (covers int64) with two suffixes.
#   UIntLit payload: 28-bit unsigned; widens the same way.
#   FloatLit payload: cast[uint64](float64); 0 / 1 / 2 suffixes depending
#                     on which 28-bit chunk is the highest set bit.
#
# No flag bit, no pool — Pool.integers / Pool.uintegers / Pool.floats
# are gone. The reader's per-call cost is the same as before in the
# common case (no suffix → one peek + one branch).

func valueWidth*(c: Cursor): int {.inline.} =
  ## Tokens carrying value bits — the kinded token plus consecutive
  ## `ExtendedSuffix` tokens. Excludes trailing LineInfoLit (which
  ## `tokenWidth` does include for advance-past purposes). This is the
  ## width sign-extension wants for IntLit; it lines up exactly with
  ## what `combinedPayload` chooses to `or` together.
  result = 1
  while c.rem > result and peekAhead(c, result).kind == ExtendedSuffix:
    inc result

func sameAtom*(a, b: Cursor): bool {.inline.} =
  ## Whether two atoms of the same pool are equal. A literal beyond 28 bits
  ## spans several tokens, so comparing `load` alone is not enough: 268435457
  ## and 1 start with the same token.
  a.load == b.load and valueWidth(a) == valueWidth(b) and
    combinedPayload(a) == combinedPayload(b)

func intVal*(c: Cursor): int64 {.inline.} =
  assert c.kind == IntLit
  let width = uint32(valueWidth(c)) * PayloadBits      # 28, 56, or 84
  let combined = combinedPayload(c)
  if width >= 64'u32:
    cast[int64](combined)                              # int64 fully used
  else:
    let shift = uint64(64'u32 - width)
    cast[int64](combined shl shift) shr shift          # sign-extend

func uintVal*(c: Cursor): uint64 {.inline.} =
  assert c.kind == UIntLit
  combinedPayload(c)                                   # no sign extension

func floatVal*(c: Cursor): float64 {.inline.} =
  assert c.kind == FloatLit
  cast[float64](combinedPayload(c))

func charLit*(c: Cursor): char {.inline.} =
  ## Returns the character stored in the `CharLit` at `c`.
  assert c.kind == CharLit
  char(c.load.uoperand)

# TagLit accessors — the tag is always in the kinded token; the jump
# extends via the suffix when present.
func cursorTagId*(c: Cursor): TagId {.inline.} =
  assert c.kind == TagLit
  c.load.rawTag

func cursorJump*(c: Cursor): uint64 {.alwaysInline.} =
  ## Body tokens following this TagLit. 19 bits if unsuffixed; with one
  ## ExtendedSuffix the field widens to 47 bits (further chaining would
  ## extend it further, but no plausible jump needs that). The unified
  ## `combinedPayload` handles the suffix walk for us; we just discard
  ## the low 9 tag bits to expose the jump.
  assert c.kind == TagLit
  combinedPayload(c) shr TagBits

# ── Line info reader ─────────────────────────────────────────────────────

func rawLineInfo*(c: Cursor): NifLineInfo =
  ## Decode the `LineInfoLit` trailing the value at `c`, if present, returning
  ## a `FileId` (resolve against `pool.filenames`) plus line/col, and an
  ## optional `comment` `StrId` (a NIF `#…#` decoration; `StrId(0)` = none).
  ## Returns `NoNifLineInfo` when the head carries no line info. The
  ## `LineInfoLit` sits after the value's `ExtendedSuffix` chain (`valueWidth`);
  ## file and comment are interned, so cross-pool readers must map them via the
  ## right pool. Layout is selected structurally by the count `k` of
  ## `ExtendedSuffix` words trailing the `LineInfoLit` (see the section header):
  ## `k==0` common/no-comment, `k==1` wide/no-comment, `k>=2` wide + comment.
  # Walk past the value carrier's own ExtendedSuffix chain.
  var off = 1
  while c.rem > off and peekAhead(c, off).kind == ExtendedSuffix: inc off
  if c.rem <= off or peekAhead(c, off).kind != LineInfoLit:
    return NoNifLineInfo
  let lit = peekAhead(c, off)
  # Count the ExtendedSuffix words trailing the LineInfoLit (position + comment).
  var ext = off + 1
  while c.rem > ext and peekAhead(c, ext).kind == ExtendedSuffix: inc ext
  let extCount = ext - (off + 1)
  if extCount == 0:
    # common layout: col 7 | file 7 | line 14 in 28 bits
    let p = lit.uoperand
    result = NifLineInfo(
      col:  int32(p and LiColMaxC),
      file: FileId((p shr LiColBitsC) and LiFileMaxC),
      line: int32((p shr (LiColBitsC + LiFileBitsC)) and LiLineMaxC))
  else:
    # overflow layout: col 10 | file 14 | line 32 across 56 bits (lit + word 0)
    let combined = uint64(lit.uoperand) or
                   (uint64(peekAhead(c, off + 1).uoperand) shl PayloadBits)
    result = NifLineInfo(
      col:  int32(combined and LiColMaskX),
      file: FileId((combined shr LiColBitsX) and LiFileMaskX),
      line: int32((combined shr (LiColBitsX + LiFileBitsX)) and LiLineMaskX))
    # Words 1.. hold the comment StrId as 28-bit chunks, low first.
    if extCount >= 2:
      var cid = 0'u64
      var shift = 0'u64
      for i in 1 ..< extCount:
        cid = cid or (uint64(peekAhead(c, off + 1 + i).uoperand) shl shift)
        shift += uint64(PayloadBits)
      result.comment = StrId(cid)

proc lineInfoFile*(c: Cursor): string =
  ## The filename for the value's line info, resolved against `c.pool.filenames`.
  ## Empty string when there is no line info.
  let li = rawLineInfo(c)
  if li.file.isValid and c.pool != nil: c.pool.filenames[li.file] else: ""

# ── inc / skip / into ────────────────────────────────────────────────────

func inc*(c: var Cursor) {.inline, nifAdvance.} =
  ## Advance past the *head* of the current value (kinded token plus its
  ## suffix, if any). For a TagLit this lands at the first body token;
  ## use `skip` to jump past the whole subtree.
  assert c.rem != 0, "advancing past end of scope"
  advanceBy(c, tokenWidth(c))

func skip*(c: var Cursor) {.nifAdvance.} =
  ## Advance past the current value, including all descendants of a TagLit.
  if c.kind == TagLit:
    let span = int(tokenWidth(c).uint64 + c.cursorJump)
    advanceBy(c, span)
  else:
    advanceBy(c, tokenWidth(c))

template hasMore*(c: Cursor): bool =
  ## True while there are more tokens in the current bounded scope. No
  ## sentinel: `rem` does all the work.
  c.rem > 0

func enterScope*(c: var Cursor): CursorScope =
  ## Enters the current `TagLit` body and returns its saved outer bounds.
  ## Pair with `leaveScope` after consuming every child.
  assert c.load.kind == TagLit, "into requires cursor at TagLit"
  result = CursorScope(savedP: c.p, savedRem: c.rem,
                       bodyLen: int(c.cursorJump))
  let headWidth = tokenWidth(c)
  c.p = cast[ptr NifToken](cast[uint](c.p) +
                           uint(headWidth) * sizeof(NifToken).uint)
  c.rem = result.bodyLen

func leaveScope*(c: var Cursor; scope: CursorScope) =
  ## Leaves a scope opened by `enterScope`.
  ## The cursor must have consumed the complete bounded body.
  assert c.rem == 0, "into: body did not consume all " & $scope.bodyLen &
                     " children (left " & $c.rem & ")"
  let consumed = int((cast[uint](c.p) - cast[uint](scope.savedP)) div
                     sizeof(NifToken).uint)
  c.rem = if scope.savedRem >= consumed:
            scope.savedRem - consumed
          else:
            0

func sub*(c: Cursor): Cursor =
  ## Read-only descent: returns a bounded cursor over the children of the
  ## `TagLit` at `c`, leaving `c` itself untouched. Use it for a throwaway
  ## walk of a node's body (`while result.hasMore: …`) where there is no dest
  ## to preserve into and hence no scope to `leaveScope`. Replaces the old
  ## `var t = c; discard enterScope(t)` idiom.
  assert c.load.kind == TagLit, "sub requires cursor at TagLit"
  result = c
  discard enterScope(result)

func isEscapedBody(c: Cursor): bool {.noinline.} =
  ## The last conjunct of `isEscapedTag`, out of line. Reached only once the tag
  ## at `c` is the adapter's escape tag, which on nifbench is never: an adapter
  ## that declares no escape space answers `TagId(0)` and the first conjunct is
  ## already false. Keeping the `sub` here is what lets the caller be spliced —
  ## `sub` enters a scope, so inlining this half would drag `enterScope` (and the
  ## temp cursor's destructor) into every site, and on AArch64 the call alone
  ## forces a frame: `bl` delivers the return address in x30, so a routine
  ## holding one anywhere must spill lr on every entry to reach a branch not taken.
  ##
  ## `c.load.kind == TagLit` is the caller's second conjunct and therefore a
  ## precondition here — it is what `sub`'s own assert wants.
  let body = sub(c)
  result = body.hasMore and body.load.kind == IntLit

proc isEscapedTag*(c: Cursor): bool {.alwaysInline.} =
  ## Is the node at `c` spelled through its adapter's escape tag — i.e. does its
  ## real id sit in a leading `IntLit` child, one token in front of the operands?
  ##
  ## `{.alwaysInline.}` rather than `{.inline.}`, which `computeInlineInfo` does
  ## not consult: what is left here is `escapeTagOf` plus two comparisons, and it
  ## has five call sites. See `isEscapedBody` for what was taken out to make that
  ## true.
  let esc = escapeTagOf(c)
  result = esc != TagId(0) and c.load.kind == TagLit and
           c.cursorTagId == esc and isEscapedBody(c)

proc resolvedTagId*(c: Cursor): TagId =
  ## The tag id of the node at `c`, undoing the escape. Equal to `cursorTagId`
  ## for everything that fits the 9-bit field, which is every tag of an adapter
  ## that declares no escape space — so this is the accessor to reach for, and
  ## `cursorTagId` the one for when you truly mean the token.
  if isEscapedTag(c):
    let body = sub(c)
    result = TagId(uint32(intVal(body)))
  else:
    result = c.cursorTagId

template into*(c: var Cursor; body: CodeBlock) =
  {.nifWrap.}
  ## Enters the current `TagLit`, runs `body`, then restores the outer bounds.
  ## `body` must consume every child.
  let cursorScope = enterScope(c)
  body
  leaveScope(c, cursorScope)

template loopInto*(c: var Cursor; body: CodeBlock) =
  {.nifWrap.}
  into c:
    while c.hasMore: body

func leaveScopePartial*(c: var Cursor; scope: CursorScope) =
  ## Leaves a scope opened by `enterScope` **without** requiring the body to
  ## have been fully consumed: rewinds to the scope head and skips the whole
  ## subtree. The early-out counterpart to `leaveScope`.
  c.p = scope.savedP
  c.rem = scope.savedRem
  skip c

template peekInto*(c: var Cursor; body: CodeBlock) =
  {.nifWrap.}
  ## Like `into`, but `body` need not consume every child — any unconsumed
  ## remainder is skipped. Use for early-out searches over a node's children
  ## (e.g. `break` out on the first match). The finish is a single `skip`
  ## from the rewound scope head, so it does not depend on where `body`
  ## stopped; `body` still sees a bounded scope so `hasMore` terminates.
  let cursorScope = enterScope(c)
  body
  leaveScopePartial(c, cursorScope)

proc rootOf*(c: Cursor): SymId =
  ## The access root of an lvalue: the first `Symbol` in the subtree at `c`
  ## — `x` in `x.f[i]` — or `SymId(0)` if there is none.
  if not c.hasMore: return SymId(0)
  case c.kind
  of Symbol:
    result = symId(c)
  of TagLit:
    result = SymId(0)
    var n = c
    n.loopInto:
      if result == SymId(0):
        let inner = rootOf(n)
        if inner != SymId(0): result = inner
      skip n
  else:
    result = SymId(0)

# ── TokenBuf ─────────────────────────────────────────────────────────────

type
  TokenBuf* = object
    data: Storage
    len, cap: int
    owner: CursorOwner
    openTags: seq[int]            # build-time stack of unsealed TagLit positions
    pool*: Pool                   # literals (typically shared by an app)
    tags*: TagPool                # tags (typically per-adapter)

proc `=copy`(dest: var TokenBuf; src: TokenBuf) {.error.}
func `=wasMoved`(dest: var TokenBuf) {.nodestroy, inline.} =
  # `nodestroy`: this hook establishes the moved-from state and may run on
  # uninitialized storage (Nimony does not zero-init `result`), so the field
  # writes below must be raw stores — never destroy the prior (garbage) value.
  dest.data = nil
  dest.len = 0
  dest.cap = 0
  dest.owner = nil
  dest.pool = nil
  dest.tags = nil
  dest.openTags = @[]

when defined(nimAllowNonVarDestructor) and defined(gcDestructors):
  proc `=destroy`(dest: TokenBuf) {.inline.} =
    if dest.owner != nil: decRcAndFree(dest.owner)
    elif dest.data != nil: dealloc(dest.data)
    # A custom `=destroy` replaces the field-wise one, so the owned fields
    # must be released here. The cursor owner holds references of its own on
    # both pools (`ensureOwner`), so cursors still outlive the buffer.
    `=destroy`(dest.openTags)
    `=destroy`(dest.pool)
    `=destroy`(dest.tags)
else:
  proc `=destroy`(dest: var TokenBuf) {.inline.} =
    if dest.owner != nil: decRcAndFree(dest.owner)
    elif dest.data != nil: dealloc(dest.data)
    # A custom `=destroy` replaces the field-wise one, so the owned fields
    # must be released here. The cursor owner holds references of its own on
    # both pools (`ensureOwner`), so cursors still outlive the buffer.
    `=destroy`(dest.openTags)
    `=destroy`(dest.pool)
    `=destroy`(dest.tags)

template requirePools*(b: var TokenBuf) =
  ## A buffer the interning builders and the cross-pool copy are about to write
  ## through must carry both of its pools. They are threaded in at construction
  ## (`createTokenBuf` / `initTokenBuf`) and never invented here: a literals
  ## pool decides what a token's payload id means and a tag pool is the
  ## buffer's whole kind space, so substituting a fresh one for either silently
  ## reinterprets everything already in the buffer. `default(TokenBuf)` is not
  ## a usable buffer; `initTokenBuf` is the zero-allocation way to spell one.
  ##
  ## The plugin build is the exception, and only there: it binds its
  ## process-wide pools rather than reject the buffer, because
  ## `plugins.NifBuilder` is a public alias whose `default` shape must keep
  ## working. See the `nimonyPlugin` block above.
  when defined(nimonyPlugin):
    if b.pool == nil: b.pool = fallbackPool
    if b.tags == nil: b.tags = fallbackTags
  assert b.pool != nil, "TokenBuf has no literals pool"
  assert b.tags != nil, "TokenBuf has no tag pool"

# Deliberately a proc: the host allocator is a side effect even though
# Nimony's allocation effect is allowed in a `func`.
proc createTokenBuf*(cap = 16; sharedPool: Pool = nil;
                     sharedTags: TagPool = nil): TokenBuf =
  ## Mint a new buffer. Pass `sharedPool` to thread a single literals
  ## pool through multiple buffers (cross-format dedup). Pass
  ## `sharedTags` only if you want multiple buffers to use the same
  ## tag namespace — adapters typically create their own fresh
  ## `TagPool` per buffer so `cast[Enum](c.cursorTagId.uint32)` lines
  ## up with the adapter's enum ordinals.
  # `cap == 0` must not reach `alloc(0)`: Nim's allocator maps a zero-sized
  # request to size class 0, which hands the same address to every caller and
  # (on Nim <= 2.2.x) releases the whole page on the first `dealloc` — every
  # other live zero-cap buffer is then a dangling pointer into a recycled page.
  let cap = max(cap, 1)
  result = TokenBuf(
    data: cast[Storage](alloc(sizeof(NifToken) * cap)),
    len: 0, cap: cap,
    pool: (if sharedPool != nil: sharedPool else: newPool()),
    tags: (if sharedTags != nil: sharedTags else: newTagPool())
  )

func initTokenBuf*(sharedPool: Pool; sharedTags: TagPool): TokenBuf {.inline.} =
  ## A buffer bound to `sharedPool`/`sharedTags` that owns no storage yet — the
  ## first `add` allocates it. This is what an object field, a `seq` slot or any
  ## other buffer that used to be spelled `default(TokenBuf)` must be
  ## initialized with: the tag pool is a buffer's whole kind space, so it is
  ## threaded in at construction and never fallen back to.
  TokenBuf(data: nil, len: 0, cap: 0, pool: sharedPool, tags: sharedTags)

proc adoptForeignTokens*(data: pointer; count: int;
                         sharedPool: Pool = nil; sharedTags: TagPool = nil): TokenBuf =
  ## Build a buffer whose `count` tokens are borrowed from `data` (e.g. an mmap'd
  ## `.bif` region) rather than copied into a heap allocation — a zero-copy load.
  ## The buffer reads like any other. It never frees `data`: the block is handed to
  ## an eagerly-created cursor owner seeded with an extra, permanent reference
  ## (`rc = 2` = the buffer's own ref plus one keep-alive), so `decRcAndFree` never
  ## reaches 0 and never `dealloc`s the borrowed storage. A *mutation* still works
  ## unchanged: because the owner is shared (`rc > 1`), `prepareMutation` forks a
  ## private heap copy and abandons the borrowed block — no special-casing anywhere
  ## else. The buffer does not own the mapping's lifetime: `data` must stay valid
  ## (and aligned for `NifToken`, 4 bytes) for as long as the buffer or any cursor
  ## over it lives. The caller keeps the backing store resident — typically for the
  ## whole process; an mmap left mapped costs only address space, reclaimed at exit.
  assert (cast[uint](data) and (sizeof(NifToken).uint - 1)) == 0,
    "adoptForeignTokens: misaligned token block"
  result = TokenBuf(
    data: cast[Storage](data),
    len: count, cap: count,
    pool: (if sharedPool != nil: sharedPool else: newPool()),
    tags: (if sharedTags != nil: sharedTags else: newTagPool())
  )
  # Pin the borrowed block for the buffer's whole life via an owner seeded with a
  # permanent extra ref — same shape `ensureOwner` builds, but `rc = 2` so it is
  # never collected. (Mirrors `ensureOwner`, inlined because that proc is declared
  # further down and this one needs the non-default seed.)
  result.owner = cast[CursorOwner](alloc0(sizeof(CursorOwnerObj)))
  result.owner.data = cast[Storage](data)
  result.owner.pool = result.pool
  result.owner.tags = result.tags
  GC_ref(result.owner.pool)
  GC_ref(result.owner.tags)
  result.owner.rc = 2

func len*(b: TokenBuf): int {.inline.} = b.len

func `[]`*(b: TokenBuf; i: int): NifToken {.inline.} =
  assert i >= 0 and i < b.len
  b.data[i]

proc `[]=`*(b: var TokenBuf; i: int; v: NifToken) {.inline.} =
  assert i >= 0 and i < b.len
  b.data[i] = v

proc prepareMutation*(b: var TokenBuf) {.inline.} =
  if b.owner != nil:
    if b.owner.rc == 1:
      # Reclaim the owner header; b.data keeps its allocation. Detach
      # data first so decRcAndFree's data-dealloc path doesn't free
      # what the TokenBuf is about to keep using.
      b.owner.data = nil
      decRcAndFree(b.owner)
      b.owner = nil
    else:
      # `max(.., 1)`: never `alloc(0)` — see `createTokenBuf`. A borrowed
      # zero-token block (`adoptForeignTokens(_, 0)`) reaches this with cap 0.
      let newData = cast[Storage](alloc(sizeof(NifToken) * max(b.cap, 1)))
      copyMem(newData, b.data, sizeof(NifToken) * b.len)
      decRcAndFree(b.owner)
      b.owner = nil
      b.data = newData

func expectUnique*(b: var TokenBuf) {.inline.} =
  when defined(debug):
    assert b.owner == nil or b.owner.rc == 1,
      "TokenBuf has live cursors; missing endRead before mutation"

template ensureCap(b: var TokenBuf) =
  if b.len >= b.cap:
    b.cap = max(b.cap div 2 + b.cap, 8)
    b.data = cast[Storage](realloc(b.data, sizeof(NifToken) * b.cap))

proc add*(b: var TokenBuf; t: NifToken) {.inline.} =
  ## Plain append. Use `openTag` / `closeTag` for nested TagLits.
  if b.owner != nil: prepareMutation(b)
  ensureCap(b)
  b.data[b.len] = t
  inc b.len

# ── Raw bulk token access (for binary serialization, see bif.nim) ────────
# These expose the contiguous token storage for direct block I/O. They bypass
# all structural bookkeeping (jumps, openTags, suffix chains) — the caller must
# hand over / consume a stream that is already well-formed. The pools are
# serialized separately; because token payloads only reference *pool ids*
# (assigned 1,2,… in intern order), a loader that re-interns the pool values in
# the same order reproduces identical ids, so the raw token words stay valid.

proc shrink*(b: var TokenBuf; newLen: int) =
  ## Truncate to `newLen` tokens. Any still-open tags at or past the cut are
  ## discarded from the build-time stack so later `closeTag` calls keep
  ## sealing the right opens (rollback-past-an-open-tag pattern).
  assert newLen >= 0 and newLen <= b.len
  if b.owner != nil: prepareMutation(b)
  while b.openTags.len > 0 and b.openTags[^1] >= newLen:
    b.openTags.setLen b.openTags.len - 1
  b.len = newLen

func rawTokenPtr*(b: TokenBuf): pointer {.inline.} =
  ## Pointer to the first token word; `len(b) * sizeof(NifToken)` bytes follow.
  b.data

proc growRawUninit*(b: var TokenBuf; count: int): pointer =
  ## Grow storage to hold exactly `count` tokens, set `len = count`, and return
  ## the storage pointer so the caller can fill it directly (e.g. `readBuffer`).
  ## The contents are left uninitialized. Binary loaders only.
  if b.owner != nil: prepareMutation(b)
  if count > b.cap:
    b.cap = count
    b.data = cast[Storage](realloc(b.data, sizeof(NifToken) * b.cap))
  b.len = count
  b.data

func subtreeWidth*(c: Cursor): int =
  ## Total tokens occupied by the value at `c` (head + body).
  if c.kind == TagLit:
    int(tokenWidth(c).uint64 + c.cursorJump)
  else:
    tokenWidth(c)

proc replace*(dest: var TokenBuf; by: Cursor; pos: int) =
  ## Replace the sealed subtree at `pos` with the sealed subtree `by`.
  if dest.owner != nil: prepareMutation(dest)
  var at = Cursor(p: cast[ptr NifToken](cast[uint](dest.data) +
                    uint(pos) * sizeof(NifToken).uint), rem: dest.len - pos)
  let actualLen = min(subtreeWidth(at), dest.len - pos)
  let byLen = subtreeWidth(by)
  let oldLen = dest.len
  let delta = byLen - actualLen
  if delta != 0:
    for k in 0 ..< dest.openTags.len:
      if dest.openTags[k] >= pos + actualLen: dest.openTags[k] += delta
  if delta > 0:
    discard growRawUninit(dest, oldLen + delta)
    for i in countdown(oldLen - 1, pos + actualLen):
      dest.data[i + delta] = dest.data[i]
  elif delta < 0:
    for i in pos + actualLen ..< oldLen:
      dest.data[i + delta] = dest.data[i]
    dest.len = oldLen + delta
  for i in 0 ..< byLen:
    dest.data[pos + i] = cast[ptr NifToken](cast[uint](by.p) +
                           uint(i) * sizeof(NifToken).uint)[]

proc insert*(dest: var TokenBuf; src: TokenBuf; pos: int) =
  ## Splice `src`'s tokens into `dest` at index `pos` (raw). Enclosing sealed
  ## scopes' jumps are not adjusted — the caller must `widenSealed` them.
  assert pos >= 0 and pos <= dest.len
  let n = src.len
  if n == 0: return
  let oldLen = dest.len
  if dest.owner != nil: prepareMutation(dest)
  discard growRawUninit(dest, oldLen + n)
  for i in countdown(oldLen - 1, pos):
    dest.data[i + n] = dest.data[i]
  for i in 0 ..< n:
    dest.data[pos + i] = src.data[i]

# ── Builder API (interns, emits suffix on overflow) ──────────────────────

proc appendLineInfo*(b: var TokenBuf; file: FileId; line, col: int32;
                     comment = StrId(0)) =
  ## Append a `LineInfoLit` suffix (plus one `ExtendedSuffix` on overflow) to
  ## the head token / `openTag` just emitted — call it *immediately* after, so
  ## it lands as that head's trailing suffix. Implements no policy: the caller
  ## decides when the position actually changed (emit-on-change). No-op when
  ## `file` is invalid. The filename must already be interned in `b.pool.filenames`.
  ## Optionally attach `comment` (a `StrId` into `b.pool.strings`, `StrId(0)` =
  ## none) — a NIF `#…#` decoration on this head. A non-zero comment forces the
  ## overflow position layout and rides as one further `ExtendedSuffix` (a second
  ## only for ids past 2^28), so `rawLineInfo` recovers it unambiguously.
  requirePools(b)
  if not file.isValid: return
  var line = line
  var col = col
  if line < 0'i32: line = 0'i32
  if col < 0'i32: col = 0'i32
  let cid = uint32(comment)
  if cid == 0'u32 and fitsCommonLineInfo(file, line, col):
    b.add NifToken(toX(LineInfoLit, encodeLineInfoCommon(file, line, col)))
  else:
    assert uint64(uint32(file)) <= LiFileMaskX, "too many files for LineInfoLit"
    let combined = encodeLineInfoWide(file, line, col)
    b.add NifToken(toX(LineInfoLit, uint32(combined and uint64(PayloadMask))))
    b.add extendedSuffixToken(uint32((combined shr PayloadBits) and uint64(PayloadMask)))
    if cid != 0'u32:
      b.add extendedSuffixToken(cid and PayloadMask)
      if uint64(cid) > uint64(PayloadMask):
        b.add extendedSuffixToken(cid shr PayloadBits)

proc appendLineInfo*(b: var TokenBuf; info: NifLineInfo) {.inline.} =
  appendLineInfo(b, info.file, info.line, info.col, info.comment)

template addSuffixIfNeeded(b: var TokenBuf; payload: uint64) =
  ## Emit an ExtendedSuffix token carrying `payload`'s high 28 bits if
  ## the value doesn't fit in 28 bits. `payload` is uint64 because the
  ## shifted-by-1 pool ids used by IntLit/UIntLit can overflow uint32.
  if payload > uint64(PayloadMask):
    b.add extendedSuffixToken(uint32(payload shr PayloadBits))

template lowBits(x: uint32): uint32 = x and PayloadMask
template lowBits(x: uint64): uint32 = uint32(x and uint64(PayloadMask))

proc addDotToken*(b: var TokenBuf) {.inline, nifEmits: "Dot".} =
  ## Appends an empty dot placeholder.
  b.add dotToken()

proc addCharLit*(b: var TokenBuf; c: char) {.inline, nifEmits: "LIT".} =
  ## Appends a character literal.
  b.add charToken(c)

func encodeInlineStr(s: string): uint32 {.inline.} =
  ## Pack up to 3 bytes of `s` into the inline-string layout.
  result = StrInlineFlag or (uint32(s.len) shl StrLengthShift)
  for i in 0 ..< s.len:
    result = result or (uint32(byte(s[i])) shl (StrDataShift + uint32(i) * 8))

template addStringLike(b: var TokenBuf; kind: NifKind; s: string; pool: untyped) =
  ## Shared body for StrLit/Ident/Symbol/SymbolDef. Inlines bytes for
  ## `s.len <= 3`; otherwise interns in the given `pool` BiTable.
  requirePools(b)
  if s.len <= StrInlineMaxLen:
    b.add NifToken(toX(kind, encodeInlineStr(s)))
  else:
    let id = uint32 pool.getOrIncl(s)
    let payload = uint64(id) shl 1               # bit 0 = 0 ⇒ pool ref
    b.add NifToken(toX(kind, lowBits(payload)))
    addSuffixIfNeeded(b, payload)

proc addStrLit*(b: var TokenBuf; s: string) {.nifEmits: "LIT".} =
  ## Appends a string literal, using inline storage when possible.
  addStringLike(b, StrLit, s, b.pool.strings)

proc addStrLit*(b: var TokenBuf; s: openArray[char]) {.nifEmits: "LIT".} =
  ## Appends a string literal taken straight from a byte view. For a parser
  ## reading someone else's buffer this saves cutting a slice out of it first:
  ## a short value costs nothing at all, and a long one costs the single copy
  ## the pool was going to make anyway.
  requirePools(b)
  if s.len <= StrInlineMaxLen:
    b.add NifToken(toX(StrLit, encodeInlineStrView(s)))
  else:
    var tmp = newString(s.len)
    for i in 0 ..< s.len: tmp[i] = s[i]
    let id = uint32 b.pool.strings.getOrIncl(tmp)
    let payload = uint64(id) shl 1               # bit 0 = 0 => pool ref
    b.add NifToken(toX(StrLit, lowBits(payload)))
    addSuffixIfNeeded(b, payload)

proc addIdent*(b: var TokenBuf; s: string) {.nifEmits: "Y".} =
  ## Appends an identifier, using inline storage when possible.
  addStringLike(b, Ident,  s, b.pool.strings)

template addSymLike(b: var TokenBuf; kind: NifKind; s: string) =
  ## `addStringLike` for the symbol pool, which does not take a spelling: the
  ## pool stores the taken-apart form, so interning goes through `symId`.
  requirePools(b)
  if s.len <= StrInlineMaxLen:
    b.add NifToken(toX(kind, encodeInlineStr(s)))
  else:
    let payload = uint64(uint32(symId(b.pool, s))) shl 1  # bit 0 = 0 => pool ref
    b.add NifToken(toX(kind, lowBits(payload)))
    addSuffixIfNeeded(b, payload)

proc addSymUse*(b: var TokenBuf; s: string) {.nifEmits: "Y".} =
  ## Appends a symbol use, interning `s` when it does not fit inline.
  addSymLike(b, Symbol, s)

proc addSymDef*(b: var TokenBuf; s: string) {.nifEmits: "D".} =
  ## Appends a symbol definition, interning `s` when it does not fit inline.
  addSymLike(b, SymbolDef, s)

proc addInternedSymbol(b: var TokenBuf; kind: NifKind; id: SymId) =
  requirePools(b)
  # `symSpellingLen` rather than `symString`: this runs on every emitted
  # symbol, and only the rare name short enough to live inside the token is
  # worth building.
  if symSpellingLen(b.pool, id) <= StrInlineMaxLen:
    b.add NifToken(toX(kind, encodeInlineStr(symString(b.pool, id))))
  else:
    let payload = uint64(uint32(id)) shl 1
    b.add NifToken(toX(kind, lowBits(payload)))
    addSuffixIfNeeded(b, payload)

func internedSymToken*(p: Pool; kind: NifKind; id: SymId): NifToken =
  ## The single token `addSymUse` / `addSymDef` would emit for `id`: inline when
  ## the name fits in `StrInlineMaxLen` bytes, a pool ref otherwise. Patching a
  ## Symbol/SymbolDef token in place must go through this — a raw `symToken` for
  ## a short name gives one symbol two different payloads within a tree, which
  ## breaks the same-string ⇒ same-payload invariant the writer rule
  ## establishes (and hence every payload-level equality test).
  assert kind == Symbol or kind == SymbolDef, "not a symbol kind: " & $kind
  if symSpellingLen(p, id) <= StrInlineMaxLen:
    NifToken(toX(kind, encodeInlineStr(symString(p, id))))
  else:
    assert uint32(id) <= IdPayloadMax,
      "symbol id " & $id & " needs an ExtendedSuffix chain: no single token fits"
    NifToken(toX(kind, uint32(id) shl 1))

proc addSymDef*(b: var TokenBuf; id: SymId) {.nifEmits: "D".} =
  ## Emits a symbol definition already interned in `b.pool`.
  addInternedSymbol(b, SymbolDef, id)

proc addSymUse*(b: var TokenBuf; id: SymId) {.nifEmits: "Y".} =
  ## Emit a symbol already interned in `b.pool`. Short symbols remain inline;
  ## longer symbols reuse `id` without a second hash-table lookup.
  addInternedSymbol(b, Symbol, id)

template emitChained(b: var TokenBuf; kind: NifKind; bits: uint64) =
  ## Emit a value carrier (kinded token plus 0/1/2 ExtendedSuffix
  ## tokens) holding `bits`. Picks the minimum chain length whose
  ## carrier width covers all the set bits.
  b.add NifToken(toX(kind, uint32(bits and uint64(PayloadMask))))
  if bits > uint64(PayloadMask):
    b.add extendedSuffixToken(uint32((bits shr PayloadBits) and
                                      uint64(PayloadMask)))
    if bits shr (PayloadBits * 2) != 0'u64:
      b.add extendedSuffixToken(uint32(bits shr (PayloadBits * 2)))

proc addIntLit*(b: var TokenBuf; v: int64) {.nifEmits: "LIT".} =
  ## Pure inline. Writer picks the shortest carrier whose signed width holds `v`:
  ##   28-bit (one token)    for v in [-2^27, 2^27),
  ##   56-bit (two tokens)   for v in [-2^55, 2^55),
  ##   84-bit (three tokens) otherwise.
  ## The token count must follow the chosen *signed* width, not `v`'s unsigned
  ## magnitude: a positive `v` whose top carrier bit is set (e.g. 2^27 ≤ v < 2^28)
  ## still needs the wider carrier, or the reader's sign-extend-from-width would
  ## read it back negative. (Hence this does not go through `emitChained`, which
  ## trims by magnitude — correct for unsigned/float, wrong for signed.)
  let bits = cast[uint64](v)
  b.add NifToken(toX(IntLit, uint32(bits and uint64(PayloadMask))))
  if v >= -(1'i64 shl 27) and v < (1'i64 shl 27):
    discard                                   # 28-bit: one token suffices
  elif v >= -(1'i64 shl 55) and v < (1'i64 shl 55):
    b.add extendedSuffixToken(uint32((bits shr PayloadBits) and uint64(PayloadMask)))
  else:
    b.add extendedSuffixToken(uint32((bits shr PayloadBits) and uint64(PayloadMask)))
    b.add extendedSuffixToken(uint32(bits shr (PayloadBits * 2)))

proc addUIntLit*(b: var TokenBuf; v: uint64) {.nifEmits: "LIT".} =
  ## Appends an unsigned integer literal using the shortest token chain.
  emitChained(b, UIntLit, v)

proc addFloatLit*(b: var TokenBuf; v: float64) {.nifEmits: "LIT".} =
  ## Appends a floating-point literal using its exact bit representation.
  emitChained(b, FloatLit, cast[uint64](v))

# ── Open / close tags (the only mutations that touch `openTags`) ─────────

proc openTagEscaped(b: var TokenBuf; t: TagId) =
  ## Slow path of `openTag`: a tag id past the 9-bit field, spelled
  ## `(<escapeTag> <id> …)` — see `TagPool.escapeTag`. The id is an ordinary
  ## child, so `closeTag`'s jump counts it and every cursor walk works
  ## unchanged; what an adapter must know is that operands start one token
  ## later.
  assert b.tags != nil and b.tags.escapeTag != TagId(0),
    "tag id " & $uint32(t) & " exceeds the 9-bit tag field and this tag pool " &
    "declares no escape tag"
  ensureCap(b)
  b.openTags.add b.len
  b.data[b.len] = tagLitToken(b.tags.escapeTag, 0)
  inc b.len
  b.addIntLit int64(uint32(t))

proc openTag*(b: var TokenBuf; t: TagId) {.inline, nifOpens.} =
  ## Begin a new tagged subtree. The matching `closeTag` patches the
  ## emitted TagLit's jump in place (or splices in an `ExtendedSuffix`
  ## right after the TagLit if the body overflows the 19-bit jump field).
  ##
  ## An id past `TagMask` does not fit the token and goes through the adapter's
  ## escape tag instead; callers never have to sort the two apart.
  if b.owner != nil: prepareMutation(b)
  if uint32(t) >= FirstEscapeId:
    openTagEscaped(b, t)
    return
  ensureCap(b)
  b.openTags.add b.len
  b.data[b.len] = tagLitToken(t, 0)
  inc b.len

proc reopenLastTree*(b: var TokenBuf; pos: int) =
  ## Reopen the finished tree headed by the TagLit at `pos` so more children can
  ## be appended; close it again with `closeTag` (which recomputes the jump over
  ## the old + new children). The tree's subtree must be the last content of `b`.
  if b.owner != nil: prepareMutation(b)
  assert b.data[pos].kind == TagLit, "reopenLastTree: no TagLit at pos"
  b.openTags.add pos

proc spliceJumpSuffix(b: var TokenBuf; p: int; count: uint64) =
  ## The TagLit at `p` has no jump suffix yet but its body `count` is too big
  ## for the 19-bit jump field. Splice a jump `ExtendedSuffix` immediately
  ## after the TagLit (before any line-info suffix), shifting the rest right by
  ## one. The TagLit keeps the low 19 bits of `count`; the suffix carries the
  ## high bits. `tokenWidth` already counts that spliced suffix as head, so the
  ## jump still encodes just the body `count` (no +1). Every position past `p`
  ## moves by one: the head's own line info, and anything a caller recorded
  ## inside the subtree before this point.
  let highBits = uint32(count shr JumpBits)
  let lowBits  = uint32(count and uint64(InlineJumpCap))
  assert highBits <= PayloadMask,
         "subtree exceeds 47-bit jump (size " & $count & ")"
  ensureCap(b)
  # Shift [p+1 .. b.len-1] right by one to make a hole at p+1.
  for i in countdown(b.len, p + 2):
    b.data[i] = b.data[i - 1]
  inc b.len
  b.data[p].setJump lowBits
  b.data[p + 1] = extendedSuffixToken(highBits)
  # Tags still open past `p` moved with the shift. (`closeTag` has none: the
  # tag it seals is the innermost open one, its ancestors all sit before `p`.)
  for k in 0 ..< b.openTags.len:
    if b.openTags[k] > p: inc b.openTags[k]

func sealedJumpAt*(b: TokenBuf; pos: int): uint64 =
  ## Body tokens of the sealed TagLit at `pos`, read straight from the buffer
  ## (no cursor, so a following `setSealedJump` does not copy-on-write).
  assert b.data[pos].kind == TagLit, "sealedJumpAt: no TagLit at pos"
  result = uint64(uint32(b.data[pos]) shr JumpShift)
  if pos + 1 < b.len and b.data[pos + 1].kind == ExtendedSuffix:
    result = result or (uint64(b.data[pos + 1].uoperand) shl JumpBits)

proc setSealedJump*(b: var TokenBuf; pos: int; jump: uint64): int =
  ## Rewrite the jump of the sealed TagLit at `pos` to `jump` body tokens,
  ## whatever its current encoding: inline, or widened by a jump
  ## `ExtendedSuffix`. Returns the number of tokens spliced into the head
  ## (0 or 1) — a 1 means every position past `pos` moved, and every sealed
  ## scope enclosing `pos` grew by one more token.
  if b.owner != nil: prepareMutation(b)
  assert b.data[pos].kind == TagLit, "setSealedJump: no TagLit at pos"
  result = 0
  if pos + 1 < b.len and b.data[pos + 1].kind == ExtendedSuffix:
    let highBits = uint32(jump shr JumpBits)
    assert highBits <= PayloadMask,
           "subtree exceeds 47-bit jump (size " & $jump & ")"
    # Keep the suffix even if the high bits drop to zero: removing it would
    # move positions the other way, and a zero suffix decodes the same.
    b.data[pos].setJump uint32(jump and uint64(InlineJumpCap))
    b.data[pos + 1] = extendedSuffixToken(highBits)
  elif jump <= uint64(InlineJumpCap):
    b.data[pos].setJump uint32(jump)
  else:
    spliceJumpSuffix(b, pos, jump)
    result = 1

proc closeTag*(b: var TokenBuf) {.nifCloses.} =
  ## Seal the most recently opened tag.
  if b.owner != nil: prepareMutation(b)
  assert b.openTags.len > 0, "closeTag with no matching openTag"
  let p = b.openTags.pop()
  # The TagLit at `p` may already carry trailing suffix tokens (a
  # `LineInfoLit`, and its own `ExtendedSuffix` on overflow, appended by
  # `openTag`). Those belong to the head — `tokenWidth` counts them — not to
  # the body, so the jump must exclude them. Find where the body starts.
  var headWidth = 1
  while p + headWidth < b.len and b.data[p + headWidth].kind >= ExtendedSuffix:
    inc headWidth
  let count = uint64(b.len - p - headWidth)
  if count <= uint64(InlineJumpCap):
    b.data[p].setJump uint32(count)
  else:
    spliceJumpSuffix(b, p, count)

template buildTree*(b: var TokenBuf; tag: TagId; body: CodeBlock) =
  b.openTag tag
  body
  b.closeTag()

# ── Cursor construction ──────────────────────────────────────────────────

proc ensureOwner(b: var TokenBuf) {.inline.} =
  ## Lazily allocate the CursorOwner header, taking tracked references on
  ## both pool and tag pool so they stay alive for cursors even if the
  ## TokenBuf is freed first. Idempotent.
  if b.owner == nil:
    b.owner = cast[CursorOwner](alloc0(sizeof(CursorOwnerObj)))
    b.owner.data = b.data
    b.owner.pool = b.pool
    b.owner.tags = b.tags
    GC_ref(b.owner.pool)
    GC_ref(b.owner.tags)
    b.owner.rc = 1

func unclosedTagPositions*(b: TokenBuf): seq[int] =
  ## Debug helper: build-time stack of still-open TagLit positions.
  b.openTags

proc beginRead*(b: var TokenBuf): Cursor =
  assert b.openTags.len == 0, "beginRead with unclosed tags"
  ensureOwner(b)
  inc b.owner.rc
  result = Cursor(owner: b.owner,
                  p: addr(b.data[0]),
                  rem: b.len)

func childCursor*(c: Cursor): Cursor =
  ## Returns a bounded cursor over the children of the `TagLit` at `c`.
  ## The input cursor is not advanced.
  assert c.kind == TagLit, "childCursor requires cursor at TagLit"
  result = c
  let headWidth = tokenWidth(result)
  result.p = cast[ptr NifToken](cast[uint](result.p) +
                                uint(headWidth) * sizeof(NifToken).uint)
  result.rem = int c.cursorJump

proc endRead*(c: var Cursor) {.inline.} =
  if c.owner != nil: decRcAndFree(c.owner)
  `=wasMoved`(c)

proc cursorAt*(b: var TokenBuf; i: int): Cursor =
  assert i >= 0 and i < b.len
  ensureOwner(b)
  inc b.owner.rc
  result = Cursor(owner: b.owner,
                  p: addr b.data[i],
                  rem: b.len - i)

proc cursorTailAt*(b: var TokenBuf; i: int): Cursor =
  ## Like `cursorAt` but accepts `i == b.len` (a sealed tree's implicit close
  ## can leave the next position at end-of-buffer). Then `rem == 0` and the
  ## cursor reports a virtual close — only `kind`-style probes are valid.
  assert i >= 0 and i <= b.len
  ensureOwner(b)
  inc b.owner.rc
  result = Cursor(owner: b.owner,
                  p: cast[ptr NifToken](cast[uint](b.data) +
                       uint(i) * sizeof(NifToken).uint),
                  rem: b.len - i)

func cursorToPosition*(b: TokenBuf; c: Cursor): int {.inline.} =
  ## Token index of `c` within `b` (inverse of `cursorAt`). Stable key for
  ## per-expression tables (e.g. a register allocator's location map).
  (cast[int](c.p) - cast[int](b.data)) div sizeof(NifToken)

proc readonlyCursorAt*(b: TokenBuf; i: int): Cursor =
  ## Like `cursorAt` but does not require `var b`.
  ##
  ## The `CursorOwner` header is minted on demand — through a cast, since `b`
  ## is only borrowed here. It has to be: the owner is where a cursor's pools
  ## live, so an ownerless cursor answers `nil` for both `pool` and `tags` and
  ## every pool-backed payload read and every `addSubtree` off it would have to
  ## guess which pool world it came from. That guess is what the compiler's
  ## former `fallbackPool`/`fallbackTags` globals used to make. Minting the
  ## header also
  ## makes the cursor keep the tokens alive like any other cursor instead of
  ## dangling the moment `b` dies.
  ##
  ## The header costs one small allocation, and only for a buffer that has none
  ## yet; a following mutation reclaims it on the cheap `rc == 1` path.
  assert i >= 0 and i < b.len
  let mb = cast[ptr TokenBuf](unsafeAddr b)
  ensureOwner(mb[])
  inc mb.owner.rc
  result = Cursor(owner: mb.owner,
                  p: cast[ptr NifToken](unsafeAddr b.data[i]),
                  rem: b.len - i)

proc `+!`*(c: Cursor; diff: int): Cursor {.inline.} =
  ## Advance `c` by `diff` tokens, keeping the bounded `rem` correct (used by CF
  ## goto navigation). `diff` must not exceed `rem`.
  result = Cursor(p: cast[ptr NifToken](cast[uint](c.p) +
                    diff.uint * sizeof(NifToken).uint),
                  rem: c.rem - diff)
  if c.owner != nil:
    inc c.owner.rc
    result.owner = c.owner

func hasCurrentToken*(c: Cursor): bool {.inline.} =
  ## True if `c` points at a readable token (pointer + bound check). Prefer
  ## `hasMore` in regular traversal; this survives malformed input.
  c.p != nil and c.rem > 0

func unsafeDec*(c: var Cursor) {.inline.} =
  ## Move one token backwards (no bounds check). Only valid on a cursor known
  ## to sit past a real token; used by backward scans over a raw buffer.
  c.p = cast[ptr NifToken](cast[uint](c.p) - sizeof(NifToken).uint)
  inc c.rem

# Deliberately a proc: under `-d:nimonyPlugin` it compares against the
# module-level fallback pools when the cursor carries none.
proc sharesPools*(c: Cursor; p: Pool; t: TagPool): bool {.inline.} =
  ## `p == c.pool and t == c.tags`, without materializing either of the cursor's
  ## pools. `pool`/`tags` return a `ref` by value, which is an owned temporary —
  ## an incRef, a decRef, and the pool's whole destructor behind the decRef — so
  ## the fast-path test in `addSubtree`, whose entire job is to compare two
  ## pointers, was paying for two of those per copied subtree. Read through the
  ## raw owner pointer instead: as `==` operands both sides are borrowed paths.
  ## The `nil` fallbacks are what `pool`/`tags` answer, spelled out.
  (if c.owner != nil and c.owner.pool != nil: p == c.owner.pool
   else: p == defaultPool()) and
  (if c.owner != nil and c.owner.tags != nil: t == c.owner.tags
   else: t == defaultTags())

# ── Subtree copy ─────────────────────────────────────────────────────────

proc reinternLineInfo(dest: var TokenBuf; c: Cursor;
                      srcPool: Pool): NifLineInfo =
  ## Map the source head's trailing line info into `dest`'s pools — the filename
  ## and, if present, the `#comment#` string. Returns `NoNifLineInfo` when none.
  ##
  ## Takes the source pool rather than asking `c` for it: as a parameter the ref
  ## is borrowed, while `c.pool` would return an owned temporary and pay an
  ## incRef/decRef — twice, here — per token copied. See `sharesPools`.
  requirePools(dest)
  let li = rawLineInfo(c)
  if not li.isValid: return NoNifLineInfo
  let fname = if srcPool != nil: srcPool.filenames[li.file] else: ""
  var comment = StrId(0)
  if uint32(li.comment) != 0'u32 and srcPool != nil:
    comment = dest.pool.strings.getOrIncl(srcPool.strings[li.comment])
  result = NifLineInfo(file: dest.pool.filenames.getOrIncl(fname),
                       line: li.line, col: li.col, comment: comment)

proc addAcrossPools(dest: var TokenBuf; c: var Cursor;
                    srcPool: Pool; srcTags: TagPool) =
  ## Internal: copy one value (atom or whole TagLit subtree) from `c`
  ## into `dest`, re-interning literals (via the literals pool), tag names
  ## (via the tag pool) and line-info filenames. Recurses through children.
  ## The trailing `LineInfoLit` is part of the head's width (skipped by
  ## `c.inc`), so it is re-emitted explicitly via `appendLineInfo`.
  ##
  ## The source pools are threaded, not re-read: they are the same for every node
  ## of one subtree, and `let srcPool = c.pool` at each level cost an owned `ref`
  ## — an incRef, a decRef, and the pool's destructor behind the decRef — per
  ## token. The public wrapper below reads them once.
  let destLi = reinternLineInfo(dest, c, srcPool)
  case c.kind
  of TagLit:
    let tagStr = srcTags.tags[c.cursorTagId]
    let newTag = dest.tags.tags.getOrIncl(tagStr)
    dest.openTag TagId(newTag)
    dest.appendLineInfo destLi          # right after the tag head
    c.into:
      while c.hasMore:
        addAcrossPools(dest, c, srcPool, srcTags)
    dest.closeTag()
  of StrLit:    dest.addStrLit  strVal(c, srcPool);  dest.appendLineInfo destLi; c.inc
  of IntLit:    dest.addIntLit  intVal(c);           dest.appendLineInfo destLi; c.inc
  of UIntLit:   dest.addUIntLit uintVal(c);          dest.appendLineInfo destLi; c.inc
  of FloatLit:  dest.addFloatLit floatVal(c);        dest.appendLineInfo destLi; c.inc
  of Symbol:    dest.addSymUse  symName(c, srcPool); dest.appendLineInfo destLi; c.inc
  of SymbolDef: dest.addSymDef  symName(c, srcPool); dest.appendLineInfo destLi; c.inc
  of Ident:     dest.addIdent   strVal(c, srcPool);  dest.appendLineInfo destLi; c.inc
  of CharLit:   dest.addCharLit charLit(c);          dest.appendLineInfo destLi; c.inc
  of DotToken:  dest.addDotToken();                  dest.appendLineInfo destLi; c.inc
  of LineInfoLit:
    dest.add c.load; c.inc              # defensive: not a valid head token
  of ExtendedSuffix:
    assert false, "ExtendedSuffix cannot be a head token"
  of UnknownToken, EofToken, ParLe, ParRi:
    assert false, "reader-level lexical kind cannot appear in a token buffer"

proc addSubtree*(dest: var TokenBuf; c: Cursor) {.nifEmits: "Any".} =
  ## Copy the subtree rooted at `c` into `dest`. When both pools and
  ## both tag pools match, this is a single bulk `copyMem`; otherwise
  ## the source's literals and tag names are re-interned into `dest`'s
  ## pools token-by-token. Callers don't need to know which case applies.
  if sharesPools(c, dest.pool, dest.tags):
    let n = subtreeWidth(c)
    if dest.owner != nil: prepareMutation(dest)
    if dest.len + n > dest.cap:
      dest.cap = max(dest.cap div 2 + dest.cap, dest.len + n)
      dest.data = cast[Storage](realloc(dest.data, sizeof(NifToken) * dest.cap))
    copyMem(addr dest.data[dest.len], c.p, n * sizeof(NifToken))
    dest.len += n
  else:
    assert c.pool != nil and c.tags != nil
    # Read the source pools once for the whole subtree and hand them down; see
    # `addAcrossPools`. These two are still owned locals — a mutable `c` may not
    # be passed alongside anything read out of it — but that is now one
    # incRef/decRef pair per subtree where it used to be one per token.
    let srcPool = c.pool
    let srcTags = c.tags
    var cc = c
    addAcrossPools(dest, cc, srcPool, srcTags)

proc addBufferSamePool*(dest: var TokenBuf; src: TokenBuf) {.nifEmits: "Any".} =
  ## Append a closed buffer that shares `dest`'s literal and tag pools.
  ##
  ## The source is borrowed and remains usable. Matching pools make the
  ## append one bulk copy without constructing a read cursor.
  assert src.openTags.len == 0, "addBufferSamePool with unclosed source tags"
  if src.len == 0:
    # an empty buffer may never have been written to, leaving its pool
    # refs nil — nothing to copy, nothing to check
    return
  assert dest.data != src.data, "cannot append a TokenBuf to itself"
  # Both buffers carry their pools from construction (a plugin build's may be
  # the process defaults), so this is a plain identity test — a bulk copy is
  # only valid when the two interned id spaces are literally the same objects.
  requirePools(dest)
  let spool = (if src.pool != nil: src.pool else: defaultPool())
  let stags = (if src.tags != nil: src.tags else: defaultTags())
  assert dest.pool == spool and dest.tags == stags,
         "addBufferSamePool requires matching pools"
  if dest.owner != nil:
    prepareMutation(dest)
  if dest.len + src.len > dest.cap:
    dest.cap = max(dest.cap div 2 + dest.cap, dest.len + src.len)
    dest.data = cast[Storage](
      realloc(dest.data, sizeof(NifToken) * dest.cap))
  copyMem(addr dest.data[dest.len], src.data,
          src.len * sizeof(NifToken))
  dest.len += src.len

proc addBuffer*(dest: var TokenBuf; src: var TokenBuf) {.nifEmits: "Any".} =
  ## Append all complete top-level values from `src` to `dest`.
  ##
  ## Matching pools permit one bulk copy. Otherwise values are re-interned
  ## through `addSubtree`. `dest` and `src` must be distinct buffers.
  assert src.openTags.len == 0, "addBuffer with unclosed source tags"
  assert dest.data != src.data, "cannot append a TokenBuf to itself"
  if src.len == 0:
    return
  if dest.pool == src.pool and dest.tags == src.tags:
    dest.addBufferSamePool(src)
  else:
    var c = src.beginRead()
    while c.hasMore:
      dest.addSubtree(c)
      c.skip()

proc addWithSparseLineInfo(dest: var TokenBuf; c: var Cursor;
                           last: var NifLineInfo) =
  let info = rawLineInfo(c)
  if c.kind == TagLit:
    dest.openTag c.cursorTagId
    if info.isValid and info != last:
      dest.appendLineInfo info
      last = info
    c.into:
      while c.hasMore: addWithSparseLineInfo(dest, c, last)
    dest.closeTag()
  else:
    for i in 0 ..< valueWidth(c): dest.add peekAhead(c, i)
    if info.isValid and info != last:
      dest.appendLineInfo info
      last = info
    inc c

proc withSparseLineInfo*(src: var TokenBuf): TokenBuf =
  ## A copy of `src`, in the same pools, that keeps a `LineInfoLit` only where
  ## the location changes in stream order — exactly what a `parse` without
  ## `denseLineInfo` stores. The inverse of a densifying load.
  ##
  ## Passes that measure code in raw tokens (shoggoth's unswitch bound) see
  ## line-info suffixes too, so the same program is "bigger" when its info is
  ## dense; this lets a consumer that was calibrated on sparse input keep
  ## seeing sparse input without a render-and-reparse round trip.
  result = createTokenBuf(src.len, src.pool, src.tags)
  var c = beginRead(src)
  var last = NoNifLineInfo
  while c.hasMore:
    addWithSparseLineInfo(result, c, last)
  endRead c

# ── Self-test ────────────────────────────────────────────────────────────

when isMainModule:
  import std / formatfloat  # nimPreviewSlimSystem: `$`/echo of float64
  template test(a, b) =
    let xx = a
    if xx != b:
      echo "test failed ", astToStr(a), ": got ", xx, " expected ", b
      quit 1

  block bit_layout:
    let tp = newTagPool()
    let tFoo = tp.registerTag("foo")
    var n = tagLitToken(tFoo, 0)
    test n.kind, TagLit
    test n.rawTag, tFoo
    test n.rawJump, 0'u32
    n.setJump 42
    test n.rawTag, tFoo
    test n.rawJump, 42'u32

  block round_trip_sealed:
    # (foo (bar "hi" 42) 3.14) — pure TagLits, no closers in the buffer.
    var b = createTokenBuf(8)
    let tFoo = b.tags.registerTag("foo")
    let tBar = b.tags.registerTag("bar")
    b.buildTree tFoo:
      b.buildTree tBar:
        b.addStrLit "hi"
        b.addIntLit 42
      b.addFloatLit 3.14
    # 1 foo + (1 bar + 1 "hi" + 1 (small int 42)) + 3 (3.14 needs 3 tokens
    # for the full float64 bit pattern) = 7 tokens.
    test b.len, 7

    var c = b.beginRead()
    test c.kind, TagLit
    test c.cursorTagId, tFoo
    test c.cursorJump, 6'u64
    c.into:
      test c.kind, TagLit
      test c.cursorTagId, tBar
      test c.cursorJump, 2'u64
      c.into:
        test c.kind, StrLit
        test strVal(c), "hi"; c.inc
        test c.kind, IntLit
        test intVal(c), 42; c.inc
      test c.kind, FloatLit
      test floatVal(c), 3.14; c.inc

  block add_subtree_cross_pool:
    var src = createTokenBuf(4)
    let tFoo = src.tags.registerTag("foo")
    src.buildTree tFoo:
      src.addStrLit "hello"
      src.addIntLit 7
    var dest = createTokenBuf(4)
    test (src.pool == dest.pool), false
    test (src.tags == dest.tags), false
    var c = src.beginRead()
    dest.addSubtree c                       # re-interns via cross-pool path
    var d = dest.beginRead()
    test d.kind, TagLit
    test dest.tags.tagName(d.cursorTagId), "foo"
    d.into:
      test strVal(d), "hello"; d.inc
      test intVal(d), 7; d.inc

  block add_subtree_same_pools:
    # Both pools shared → bulk copyMem.
    let p = newPool()
    let tp = newTagPool()
    var src = createTokenBuf(4, p, tp)
    let tBar = tp.registerTag("bar")
    src.buildTree tBar:
      src.addStrLit "longish"   # > 3 bytes → pool path, exercises sharing
      src.addIntLit 9
    var dest = createTokenBuf(4, p, tp)
    test (src.pool == dest.pool), true
    test (src.tags == dest.tags), true
    let srcStrId = uint32 p.strings.getOrIncl("longish")
    var c = src.beginRead()
    dest.addSubtree c
    var d = dest.beginRead()
    test d.kind, TagLit
    d.into:
      # Same pool → bulk-copied; the token payload's pool id is preserved.
      test (d.load.uoperand shr 1), srcStrId
      d.inc
      d.inc

  block add_subtree_shared_literals_different_tags:
    # Real-world cross-format use: jsonnif and htmlnif share a literals
    # pool but keep separate tag pools.
    let p = newPool()
    var src = createTokenBuf(4, p)            # gets its own fresh tag pool
    let tJ = src.tags.registerTag("oconstr")
    src.buildTree tJ: src.addStrLit "sharedlonger"
    var dest = createTokenBuf(4, p)           # different tag pool
    var c = src.beginRead()
    dest.addSubtree c                          # must re-intern the tag…
    var d = dest.beginRead()
    test dest.tags.tagName(d.cursorTagId), "oconstr"
    # …but the literal "sharedlonger" stays at the same StrId in p.
    d.into:
      test (d.load.uoperand shr 1), uint32 p.strings.getOrIncl("sharedlonger")
      d.inc

  block inline_short_str:
    # Strings ≤ 3 bytes inline directly into the token. No pool touch.
    var b = createTokenBuf(8)
    b.addStrLit ""
    b.addStrLit "x"
    b.addStrLit "ab"
    b.addStrLit "abc"
    b.addStrLit "abcd"   # length 4 → pool
    test b.pool.strings.len, 1     # only "abcd" interned
    var c = b.beginRead()
    test isInlineLit(c), true;  test strVal(c, b.pool), "";    c.inc
    test isInlineLit(c), true;  test strVal(c, b.pool), "x";   c.inc
    test isInlineLit(c), true;  test strVal(c, b.pool), "ab";  c.inc
    test isInlineLit(c), true;  test strVal(c, b.pool), "abc"; c.inc
    test isInlineLit(c), false; test strVal(c, b.pool), "abcd"; c.inc

  block inline_int_chain:
    # 28-bit signed → 1 token; 56-bit → 2 tokens; > 56-bit → 3 tokens.
    # Pool.integers is gone — verify by tokens-per-value via len bookkeeping.
    var b = createTokenBuf(16)
    let beforeShort = b.len
    b.addIntLit 0;                  test b.len - beforeShort, 1
    let beforeSmall = b.len
    b.addIntLit 1_000_000;          test b.len - beforeSmall, 1
    let beforeWide = b.len
    b.addIntLit 1'i64 shl 40;       test b.len - beforeWide, 2
    let beforeVeryWide = b.len
    b.addIntLit high(int64);        test b.len - beforeVeryWide, 3
    let beforeNeg = b.len
    b.addIntLit low(int64);         test b.len - beforeNeg, 3

    var c = b.beginRead()
    test intVal(c), 0'i64;            c.inc
    test intVal(c), 1_000_000'i64;    c.inc
    test intVal(c), 1'i64 shl 40;     c.inc
    test intVal(c), high(int64);      c.inc
    test intVal(c), low(int64);       c.inc

  block inline_uint_chain:
    var b = createTokenBuf(8)
    b.addUIntLit 0'u64
    b.addUIntLit 1'u64 shl 27         # 2 tokens (just past 28-bit unsigned cap)
    b.addUIntLit 1'u64 shl 50         # 2 tokens
    b.addUIntLit high(uint64)         # 3 tokens
    var c = b.beginRead()
    test uintVal(c), 0'u64;            c.inc
    test uintVal(c), 1'u64 shl 27;     c.inc
    test uintVal(c), 1'u64 shl 50;     c.inc
    test uintVal(c), high(uint64);     c.inc

  block inline_float_chain:
    var b = createTokenBuf(6)
    b.addFloatLit 0.0     # all-zero bit pattern → 1 token
    b.addFloatLit 3.14    # all 64 bits used → 3 tokens
    b.addFloatLit -0.5    # 3 tokens
    var c = b.beginRead()
    test floatVal(c), 0.0;  c.inc
    test floatVal(c), 3.14; c.inc
    test floatVal(c), -0.5; c.inc

  block extended_suffix_jump:
    # Build a subtree larger than InlineJumpCap so `closeTag` splices an
    # ExtendedSuffix right after the TagLit.
    let big = int(InlineJumpCap) + 1   # 524288 body tokens
    var b = createTokenBuf(big + 4)
    let tT = b.tags.registerTag("t")
    b.buildTree tT:
      for _ in 0 ..< big: b.addDotToken()
    # After splice: 1 (TagLit) + 1 (suffix) + big body = big + 2
    test b.len, big + 2
    test b[0].kind, TagLit
    test b[0].rawTag, tT
    test b[1].kind, ExtendedSuffix

    var c = b.beginRead()
    test c.kind, TagLit                          # one load, no branch
    test c.cursorTagId, tT
    test c.cursorJump, uint64(big)               # body count (suffix is head)
    c.skip
    test c.rem, 0

  block line_info_common_and_overflow:
    var b = createTokenBuf(16)
    let fA = b.pool.filenames.getOrIncl("a.nim")
    let fB = b.pool.filenames.getOrIncl("b.nim")
    # common layout (fits 7/7/14)
    b.addStrLit "x";  b.appendLineInfo fA, 100'i32, 12'i32
    # a value with its own ExtendedSuffix chain, plus line info after it
    b.addIntLit 1'i64 shl 40;  b.appendLineInfo fA, 101'i32, 1'i32
    # overflow layout (line beyond 14 bits → wide)
    b.addStrLit "y";  b.appendLineInfo fB, 200000'i32, 5'i32
    # a head with no line info
    b.addCharLit 'z'

    var c = b.beginRead()
    block:
      test c.kind, StrLit; test strVal(c), "x"
      let li = rawLineInfo(c)
      test li.file.uint32, fA.uint32; test li.line, 100'i32; test li.col, 12'i32
      test lineInfoFile(c), "a.nim"
      c.inc
    block:
      test c.kind, IntLit; test intVal(c), 1'i64 shl 40
      let li = rawLineInfo(c)            # info read past the value's suffix
      test li.file.uint32, fA.uint32; test li.line, 101'i32; test li.col, 1'i32
      c.inc
    block:
      test c.kind, StrLit; test strVal(c), "y"
      let li = rawLineInfo(c)            # overflow (wide) layout
      test li.file.uint32, fB.uint32; test li.line, 200000'i32; test li.col, 5'i32
      test lineInfoFile(c), "b.nim"
      c.inc
    block:
      test c.kind, CharLit; test charLit(c), 'z'
      test rawLineInfo(c).isValid, false    # no line info present
      c.inc

  block line_info_with_comment:
    var b = createTokenBuf(16)
    let f = b.pool.filenames.getOrIncl("c.nim")
    let doc = b.pool.strings.getOrIncl("## a doc comment")
    # comment on a head whose position would fit the common layout → forced wide
    b.addStrLit "x";          b.appendLineInfo f, 10'i32, 4'i32, doc
    # comment alongside a value that has its own ExtendedSuffix chain
    b.addIntLit 1'i64 shl 40; b.appendLineInfo f, 11'i32, 2'i32, doc
    # line info without a comment still reports comment 0
    b.addStrLit "y";          b.appendLineInfo f, 12'i32, 1'i32

    var c = b.beginRead()
    block:
      test c.kind, StrLit; test strVal(c), "x"
      let li = rawLineInfo(c)
      test li.file.uint32, f.uint32; test li.line, 10'i32; test li.col, 4'i32
      test li.comment.uint32, doc.uint32
      test b.pool.strings[li.comment], "## a doc comment"
      c.inc
    block:
      test c.kind, IntLit; test intVal(c), 1'i64 shl 40
      let li = rawLineInfo(c)            # comment read past the value's suffix
      test li.line, 11'i32; test li.col, 2'i32; test li.comment.uint32, doc.uint32
      c.inc
    block:
      test c.kind, StrLit; test strVal(c), "y"
      let li = rawLineInfo(c)
      test li.line, 12'i32; test li.comment.uint32, 0'u32   # no comment
      c.inc

    # cross-pool copy of the first value must re-intern the comment string
    var dest = createTokenBuf(16)
    var cc = b.beginRead()
    dest.addSubtree cc                    # different pools → addAcrossPools
    var d = dest.beginRead()
    test d.kind, StrLit; test strVal(d), "x"
    let dli = rawLineInfo(d)
    test (dli.comment.uint32 != 0'u32), true
    test dest.pool.strings[dli.comment], "## a doc comment"
    test dli.line, 10'i32; test dli.col, 4'i32

  block line_info_on_tags_and_cross_pool:
    var src = createTokenBuf(8)
    let t = src.tags.registerTag("stmt")
    let f = src.pool.filenames.getOrIncl("m.nim")
    src.openTag t
    src.appendLineInfo f, 7'i32, 3'i32       # line info on the tag head
    src.addIntLit 42
    src.closeTag()
    # tag jump must count only the body (the IntLit), not the LineInfoLit head
    block:
      var c = src.beginRead()
      test c.kind, TagLit; test c.cursorJump, 1'u64
      let li = rawLineInfo(c)
      test li.line, 7'i32; test li.col, 3'i32; test lineInfoFile(c), "m.nim"
      c.into:
        test intVal(c), 42'i64; c.inc       # into must land past the tag head
    # cross-pool copy must re-intern the filename and preserve line/col
    var dest = createTokenBuf(8)
    block:
      var c = src.beginRead()
      dest.addSubtree c                       # different pools → addAcrossPools
    var d = dest.beginRead()
    test d.kind, TagLit
    test dest.tags.tagName(d.cursorTagId), "stmt"
    let dli = rawLineInfo(d)
    test dli.line, 7'i32; test dli.col, 3'i32
    test lineInfoFile(d), "m.nim"
    d.into:
      test intVal(d), 42'i64; d.inc

  echo "nifcore self-tests passed"
