## nifpools — nifcore plus the process-global literal/tag pools and the
## NifLineInfo bridge that nimsem/hexer are architected around. This is the
## module the frontend imports (usually via nifprelude); lengc-style code that
## manages its own pools imports nifcore/nifcoreparse directly. The Nim
## compiler's IC modules use the classic surface in nifstreams.nim instead.
##
## Two model bridges do the real work:
##
##  1. Global pool.  The frontend is architected around a single global `pool`
##     (every intern table) + `globalTags` + `lineMan`; nifcore scopes pools
##     per-TokenBuf. We bridge by threading the globals through every
##     `createTokenBuf`, so ids are comparable across buffers. nifcore's
##     `Pool.strings/syms/filenames` are plain `BiTable[_,string]`s, so
##     `pool.strings[id]` is direct field access; symbols go through the
##     `sym*` accessors in nifcore (#2457).
##
##  2. Line info.  The frontend speaks nifcore's `NifLineInfo` struct
##     directly: `.info` reads decode the token's `LineInfoLit` suffix, the
##     info-carrying builders re-attach it via `appendLineInfo`. The classic
##     `PackedLineInfo`/`lineMan` bridge is gone from the frontend; it
##     survives only in nifstreams.nim for the frozen Nim-compiler side.
##     `NoLineInfo` is kept as the frontend's name for `NoNifLineInfo`.
##
## Inline literals need no bridge: nifcore stores int/uint/float inline and
## code reads `intVal`/`uintVal`/`floatVal` directly.
##
## The rest of the module is real API on top of nifcore: info-carrying
## builders (`addParLe`/`buildTree`/`copyInto`/`add*Lit`), safe node
## predicates (`isTagLit` & friends), raw-token accessors for the CF listing
## (`int28Token`/`getInt28`, `symId`/`strId`/`tagId` on `NifToken`), skip
## intents for the pass validator, and parse/render entry points.

when defined(nimony):
  {.feature: "assumeSync".}  # compiler-internal globals; single threaded

import codeblock
import std / assertions
import nifcore
import comesfrom
import nifroles
export codeblock
export nifroles
# Template-expansion provenance rides in the line-info filename, so every
# consumer of a filename may need to strip it (`realFile`). Plain string
# handling with no NIF dependency of its own; re-exported here so it travels
# with the pool API rather than being imported separately everywhere.
export comesfrom
# Re-export nifcore verbatim except the two helpers whose shim versions below
# thread the global pool. `kind`/`NifKind`/its members are re-exported as-is:
# the sem port uses nifcore's own kind model directly (`TagLit`, `StrLit`,
# `hasMore` for end-of-scope) — there is no classic `NifKind` shim, because
# nimony's type-bound lookup makes `nifcore.kind(Cursor)` impossible to shadow.
export nifcore except createTokenBuf, pool, addIdent
# nifcore re-exports bitabs and lineinfos.{FileId,NoFile,isValid} — all the
# lineinfos surface the frontend still needs. PackedLineInfo/LineInfoManager/
# pack/unpack stay out of scope here (nifstreams keeps them for the Nim side).
import ".." / models / tags   # TagEnum + TagData (the master tag namespace)

# ── Global pool / tags / line-info manager ───────────────────────────────

proc createMasterTagPool(): TagPool =
  ## Seeded so each tag's `TagId` equals its master `TagEnum` ordinal
  ## (same pattern as nifcdecl.createLengTagPool).
  result = newTagPool()
  for e in low(TagEnum)..high(TagEnum):
    if e != InvalidTagId:
      let id = result.registerTag(TagData[e][0])
      assert uint32(id) == uint32(e),
        "tag pool misalignment for " & TagData[e][0]

var globalTags*: TagPool = createMasterTagPool()

const NoLineInfo* = NoNifLineInfo
  ## The frontend's classic name for "no line info". A plain `NifLineInfo`
  ## with `NoFile`; test with `isValid`, don't compare against it.

# The old global `pool` (a nifstreams `Literals`) is a nifcore `Pool` here, so
# `pool.strings` / `pool.syms` / `pool.filenames` resolve to real BiTable fields
# — `pool.strings.getOrIncl`, `.len`, `[id]` all work unchanged. Tags live in a
# separate `TagPool`, and int/float have no pool, so `pool.tags` / `.files` /
# `.integers` / `.man` are accessors (below, after the proxy types).
var pool*: Pool = newPool()

# ── Type aliases ─────────────────────────────────────────────────────────

# ── Buffer construction: thread the global pool + tags ───────────────────

proc createTokenBuf*(cap = 16): TokenBuf =
  ## Every shim buffer shares the one global literals + tag namespace, so ids
  ## are comparable across buffers (the nifstreams global-`pool` invariant).
  nifcore.createTokenBuf(cap, sharedPool = pool, sharedTags = globalTags)

proc initTokenBuf*(): TokenBuf {.inline.} =
  ## `createTokenBuf` without the eager storage allocation: the buffer is bound
  ## to the global pools, the first `add` allocates. Use it wherever a buffer
  ## used to be left as `default(TokenBuf)` — an object field, a `seq` slot —
  ## and would otherwise reach the builders with no tag pool at all.
  nifcore.initTokenBuf(pool, globalTags)

proc registerTag*(tag: string): TagId = registerTag(globalTags, tag)

const ErrT* = TagId(ord(ErrTagId))  ## the `(err …)` tag id (classic nifstreams.ErrT)

func typebits*(n: NifToken): int {.inline.} =
  ## Bit width stored in an int-literal type token (classic nifstreams had this).
  ## nifcore keeps small ints inline, so the value is the signed operand.
  if n.kind == IntLit: int(n.soperand) else: 0

# ── Line info: nifcore's NifLineInfo, read and written directly ──────────

func info*(c: Cursor): NifLineInfo {.inline.} = rawLineInfo(c)
func endInfo*(c: Cursor): NifLineInfo {.inline.} = rawLineInfo(c)

proc emitInfo(dest: var TokenBuf; info: NifLineInfo) {.nifEmits: "None".} =
  if info.isValid:
    appendLineInfo(dest, info)

proc addStrLit*(dest: var TokenBuf; s: StrId; info: NifLineInfo) {.nifEmits: "LIT".} =
  nifcore.addStrLit(dest, pool.strings[s]); emitInfo(dest, info)
proc addStrLit*(dest: var TokenBuf; s: string; info: NifLineInfo) {.nifEmits: "LIT".} =
  nifcore.addStrLit(dest, s); emitInfo(dest, info)

# ── End-of-scope / node predicates ───────────────────────────────────────
#
# nifcore has no ParLe/ParRi kind: a node is a `TagLit`, and a scope's end is
# `rem == 0` (`hasMore` false). `nifcore.kind` ASSERTS at rem == 0, so the sem
# port replaces the classic sentinels with these safe predicates:
#   `n.kind == ParLe`  → `n.isTagLit`      (also false at scope end / on atoms)
#   `n.kind != ParLe`  → `not n.isTagLit`
#   `n.kind == ParRi`  → `not n.hasMore`
#   `n.kind != ParRi`  → `n.hasMore`
# Inside a scope, `n.kind` (nifcore's) is safe and callers compare to `TagLit`,
# `StrLit`, `DotToken`, … directly.

func isTagLit*(c: Cursor): bool {.inline.} =
  ## True when the cursor is inside its scope and sits on a tag (compound) node
  ## — the nifcore-safe replacement for the classic `n.kind == ParLe`.
  hasMore(c) and load(c).kind == TagLit
func isDotToken*(c: Cursor): bool {.inline.} = hasMore(c) and load(c).kind == DotToken
func isIdent*(c: Cursor): bool {.inline.} = hasMore(c) and load(c).kind == Ident
func isSymbol*(c: Cursor): bool {.inline.} = hasMore(c) and load(c).kind == Symbol
func isSymbolDef*(c: Cursor): bool {.inline.} = hasMore(c) and load(c).kind == SymbolDef
func isStringLit*(c: Cursor): bool {.inline.} = hasMore(c) and load(c).kind == StrLit
func isIntLit*(c: Cursor): bool {.inline.} = hasMore(c) and load(c).kind == IntLit
func isUIntLit*(c: Cursor): bool {.inline.} = hasMore(c) and load(c).kind == UIntLit
func isFloatLit*(c: Cursor): bool {.inline.} = hasMore(c) and load(c).kind == FloatLit
func isCharLit*(c: Cursor): bool {.inline.} = hasMore(c) and load(c).kind == CharLit
  ## Build-agnostic token predicates (also defined in nifcursors_classic): the
  ## sem port uses these instead of `n.kind == ParLe/DotToken/…` so one source
  ## compiles under both the classic and the `-d:useNifcore` (nifcore) builds.

# (OpenTagKind/StrLitKind aliases are gone: call sites say TagLit/StrLit.)

# ── Raw-token (NifToken) accessors for the CF-listing / raw index walks ───
# Best-effort for pool-ref tokens (nifcore may inline short strings/syms; the
# control-flow buffer uses pool refs). `InlineInt`/`int28Token`/`getInt28`
# re-encode the CF's 28-bit goto operand onto nifcore's `ExtendedSuffix` kind
# (the classic CF repurposed `UnknownToken`; nifcore has no such spare atom).
const InlineInt* = ExtendedSuffix

func int28Token*(operand: int32; info: NifLineInfo): NifToken {.inline.} =
  ## CF goto/jump carrier: a DotToken with a 28-bit signed inline payload.
  ## It must not be an `ExtendedSuffix`: cursor `tokenWidth` greedily counts
  ## consecutive suffix tokens, so an ExtendedSuffix goto would be glued to
  ## whatever token precedes it (or to the previous goto) and every cursor
  ## walk over the CF stream would misalign. A DotToken is always its own
  ## one-token value; a real DotToken has payload 0, so CF walkers treat a
  ## zero `getInt28` as the plain no-op dot.
  ## `soperand` sign-extends the payload's top bit on read.
  NifToken(((cast[uint32](operand) and PayloadMask) shl KindBits) or
           uint32(DotToken))
func getInt28*(n: NifToken): int32 {.inline.} = n.soperand
func getInt28*(c: Cursor): int32 {.inline.} = load(c).soperand

# No token-level `symId` / `strId`. A bare `NifToken` cannot be decoded to a
# pool id: a name of at most `StrInlineMaxLen` bytes is stored inside the token,
# and turning those packed bytes into an id requires a pool to intern them in.
# The old `SymId(uoperand(n) shr 1)` pair silently returned garbage for exactly
# that case while sitting in the same overload set as the correct `Cursor`
# versions, so `buf[i].strId` compiled and read plausibly. Use a Cursor
# (`readonlyCursorAt(buf, i).strId`), which handles both encodings.
func charLit*(n: NifToken): char {.inline.} = char(nifcore.uoperand(n) and 0xFF)
  ## Safe on a raw token: `CharLit` has no inline/pool duality.
func tagId*(n: NifToken): TagId {.inline.} = TagId((uint32(n) shr TagShift) and TagMask)

func skipUntilEnd*(c: var Cursor) =
  ## Skip a bounded cursor's remaining children (stops at the virtual close).
  while hasMore(c): skip c

func isLastSon*(n: Cursor): bool =
  ## True if `n` is the last child in its bounded scope.
  var c = n
  skip c
  result = not hasMore(c)

func patchInt28Token*(n: var NifToken; operand: int32) {.inline.} =
  n = int28Token(operand, NoLineInfo)


proc setSymId*(dest: var NifToken; sym: SymId) {.inline.} =
  ## Rewrite a Symbol/SymbolDef token's id in place (kind preserved). Goes
  ## through `internedSymToken` so a short name lands in the inline encoding the
  ## builders would have produced, rather than a pool ref only this path emits.
  dest = internedSymToken(pool, (if dest.kind == SymbolDef: SymbolDef else: Symbol), sym)

# `buildTree` with an explicit info argument (classic signature). nifcore's own
# `buildTree` takes no info; these thread it through `addParLe`.
template buildTree*(dest: var TokenBuf; tag: TagId; info: NifLineInfo; body: CodeBlock) =
  addParLe(dest, tag, info)
  body
  addParRi(dest)
template buildTree*[T: enum](dest: var TokenBuf; tag: T; info: NifLineInfo; body: CodeBlock) =
  addParLe(dest, cast[TagId](uint32(ord(tag))), info)
  body
  addParRi(dest)

func info*(n: NifToken): NifLineInfo {.inline.} = NoLineInfo
  ## Classic tokens carried their line info inline; a bare 4-byte nifcore token
  ## cannot. Reading it back yields `NoLineInfo` — matching the constructors
  ## above, which drop the passed info for the same reason. Callers that need
  ## real positions must use the buffer-level `add*` builders or cursors.

proc widenSealed*(dest: var TokenBuf; enclosing: int; growth: int) =
  ## After an insert/replace grew a *sealed* scope's contents, widen its jump.
  ## Crossing the 19-bit inline jump splices a jump suffix into the head (see
  ## `setSealedJump`), moving everything past `enclosing` by one token; that is
  ## only safe when the scopes around `enclosing` are still open. Use
  ## `widenEnclosingSealed` when they are sealed too.
  if growth <= 0: return
  discard setSealedJump(dest, enclosing, sealedJumpAt(dest, enclosing) + uint64(growth))

proc widenEnclosingSealed*(dest: var TokenBuf; pos, growth: int) =
  ## Widen the jump of every sealed scope enclosing `pos` after inserting
  ## `growth` tokens there (classic-name mirror; see nifcursors_classic).
  if growth <= 0: return
  var enclosing: seq[int] = @[]
  var i = 0
  while i < pos:
    let c = readonlyCursorAt(dest, i)
    if c.kind == TagLit:
      let total = subtreeWidth(c)  # head + suffix + body
      if i + total > pos:          # this scope encloses the insertion point
        enclosing.add i
        i += tokenWidth(c)         # descend into the body
      else:
        i += total                 # sealed subtree entirely before `pos`
    else:
      inc i
  # Innermost first: a jump suffix spliced into a head grows every scope
  # around it by one more token, and the outer heads sit before it, so their
  # positions stay valid.
  var g = growth
  for k in countdown(enclosing.len - 1, 0):
    let at = enclosing[k]
    g += setSealedJump(dest, at, sealedJumpAt(dest, at) + uint64(g))

func cursorToPosition*(base: Cursor; c: Cursor): int {.inline.} =
  ## Token distance of `c` from `base` (classic took two cursors; nifcore's
  ## same-named proc takes a TokenBuf, hence this overload).
  (toUniqueId(c) - toUniqueId(base)) div sizeof(NifToken)

func isTagLit*(n: NifToken): bool {.inline.} = n.kind == TagLit
func isDotToken*(n: NifToken): bool {.inline.} = n.kind == DotToken
func isIdent*(n: NifToken): bool {.inline.} = n.kind == Ident
func isSymbol*(n: NifToken): bool {.inline.} = n.kind == Symbol
func isSymbolDef*(n: NifToken): bool {.inline.} = n.kind == SymbolDef
func isStringLit*(n: NifToken): bool {.inline.} = n.kind == StrLit
func isIntLit*(n: NifToken): bool {.inline.} = n.kind == IntLit
func isUIntLit*(n: NifToken): bool {.inline.} = n.kind == UIntLit
func isFloatLit*(n: NifToken): bool {.inline.} = n.kind == FloatLit
func isCharLit*(n: NifToken): bool {.inline.} = n.kind == CharLit

# ── Structural navigation ────────────────────────────────────────────────

# ── TokenBuf building: openTag/closeTag bridge with line info ─────────────

proc addParLe*(dest: var TokenBuf; tag: TagId; info = NoLineInfo) {.nifOpens.} =
  openTag(dest, tag)
  emitInfo(dest, info)

proc addParRi*(dest: var TokenBuf) {.nifCloses.} = closeTag(dest)
proc addParRi*(dest: var TokenBuf; info: NifLineInfo) {.nifCloses.} = closeTag(dest)

func isUnknownToken*(c: Cursor): bool {.inline.} = hasMore(c) and load(c).kind == UnknownToken
func isUnknownToken*(n: NifToken): bool {.inline.} = n.kind == UnknownToken

proc addUnstructured*(dest: var TokenBuf; c: Cursor) {.nifEmits: "Any".} =
  ## Copy the remaining forest under `c` verbatim, preserving each subtree's
  ## suffixes (line info). Handles a sequence of top-level trees/atoms.
  var c = c
  while hasMore(c):
    dest.addSubtree c
    skip c

proc insert*(dest: var TokenBuf; src: Cursor; pos: int) =
  ## Insert the single subtree at `src` into `dest` at token position `pos`.
  var tmp = createTokenBuf(subtreeWidth(src) + 2)
  tmp.addSubtree src
  dest.insert tmp, pos
  ## nifcore has no close-token info; the arg is accepted for compatibility.

# ── Atom builders carrying line info (classic `dest.add xToken(v, info)`) ──
# nifcore builds an atom then attaches its line info as a trailing suffix, so
# these are add-then-`emitInfo`, not a single info-bearing token.

proc addSymUse*(dest: var TokenBuf; s: SymId; info: NifLineInfo) {.nifEmits: "Y".} =
  nifcore.addSymUse(dest, s); emitInfo(dest, info)
proc addSymDef*(dest: var TokenBuf; s: SymId; info: NifLineInfo) {.nifEmits: "D".} =
  nifcore.addSymDef(dest, s); emitInfo(dest, info)
proc addDotToken*(dest: var TokenBuf; info: NifLineInfo) {.nifEmits: "Dot".} =
  nifcore.addDotToken(dest); emitInfo(dest, info)
proc addIdent*(dest: var TokenBuf; s: StrId; info: NifLineInfo) {.nifEmits: "Y".} =
  nifcore.addIdent(dest, pool.strings[s]); emitInfo(dest, info)
proc addIdent*(dest: var TokenBuf; s: string; info = NoLineInfo) {.nifEmits: "Y".} =
  nifcore.addIdent(dest, s); emitInfo(dest, info)
proc addIntLit*(dest: var TokenBuf; v: int64; info: NifLineInfo) {.nifEmits: "LIT".} =
  nifcore.addIntLit(dest, v); emitInfo(dest, info)
proc addUIntLit*(dest: var TokenBuf; v: uint64; info: NifLineInfo) {.nifEmits: "LIT".} =
  nifcore.addUIntLit(dest, v); emitInfo(dest, info)
proc addFloatLit*(dest: var TokenBuf; v: float64; info: NifLineInfo) {.nifEmits: "LIT".} =
  nifcore.addFloatLit(dest, v); emitInfo(dest, info)
proc addCharLit*(dest: var TokenBuf; v: char; info: NifLineInfo) {.nifEmits: "LIT".} =
  nifcore.addCharLit(dest, v); emitInfo(dest, info)

proc add*(dest: var TokenBuf; src: TokenBuf) {.inline.} =
  ## Append a whole buffer (classic `dest.add someTokenBuf`).
  addBufferSamePool(dest, src)

from nifcoreparse import nil
from nifreader import nil
from vfs import FileWriteMode, AlwaysWrite, OnlyIfChanged, vfsRead, vfsWrite

# Custom pragmas don't cross module boundaries, so re-declare `canRaise` locally
# (mirrors compat2.nim).
when defined(nimony):
  {.pragma: canRaise, raises.}
else:
  {.pragma: canRaise.}

proc writeFile*(b: var TokenBuf; filename: string; mode: FileWriteMode = AlwaysWrite) {.canRaise.} =
  ## Serialize the buffer to a textual `.nif` module file (nifcore renderer).
  let content = nifcoreparse.toModuleString(b, "." & nifreader.extractModuleSuffix(filename))
  if mode == OnlyIfChanged:
    let existingContent = try: vfsRead(filename) except: ""
    if existingContent == content: return
  vfsWrite(filename, content)

proc parseFromFile*(filename: string; sizeHint = 100): TokenBuf =
  ## Whole-file read (classic nifcursors.parseFromFile) via the nifcore reader.
  result = createTokenBuf(sizeHint)
  var r = nifreader.open(filename)
  discard nifreader.processDirectives(r)
  # dense: classic code reads `n.info` on any token (import origins, error
  # positions); sparse change-stream info would come back NoLineInfo there
  nifcoreparse.parse(r, result, denseLineInfo = true)
  nifreader.close(r)

proc parseFromBuffer*(input: string; thisModule: sink string; sizeHint = 100): TokenBuf =
  ## Parse NIF text into a buffer sharing the global pool/tags (shim invariant).
  nifcoreparse.parseFromBuffer(input, thisModule, sizeHint,
                               sharedPool = pool, sharedTags = globalTags,
                               denseLineInfo = true)
proc toString*(c: Cursor; produceLineInfo = true): string {.inline.} =
  ## Classic `toString(Cursor, produceLineInfo)`; nifcore's is keyword-arg
  ## based. The default matches classic nifcursors (`true`) — plugin inputs
  ## and written NIF files rely on it.
  nifcoreparse.toString(c, includeLineInfo = produceLineInfo)
proc toString*(b: TokenBuf; produceLineInfo = true): string {.inline.} =
  ## Read-only render (the nifcore renderer wants `var` for its cursor, but only
  ## reads); safe to alias an immutable buffer. Accepts both `var` and immutable.
  nifcoreparse.toString(cast[ptr TokenBuf](unsafeAddr b)[], includeLineInfo = produceLineInfo)

template linearScan*(n: var Cursor; body: untyped) =
  {.nifWrap.}
  ## Pre-order visit of every tag (`TagLit`) node strictly inside `n`'s subtree,
  ## `n` positioned at each; `body` may `break` (leaving `n` at the match) and
  ## must not advance `n`. `inc` gives pre-order over the flat token stream
  ## (enters tags, steps atoms; suffixes are skipped by `tokenWidth`).
  if n.isTagLit:
    discard enterScope(n)   # bound to the children; n now at the first child
    while hasMore(n):
      if n.isTagLit:
        body
      inc n

template copyInto*(dest: var TokenBuf; tag: TagId; info: NifLineInfo; body: CodeBlock) =
  {.nifWrap.}
  addParLe(dest, tag, info)
  body
  closeTag(dest)

template copyIntoUnchecked*(dest: var TokenBuf; tag: string; info: NifLineInfo; body: CodeBlock) =
  {.nifWrap.}
  addParLe(dest, globalTags.registerTag(tag), info)
  body
  closeTag(dest)

# ── Subtree / token moves ────────────────────────────────────────────────

proc takeTree*(dest: var TokenBuf; n: var Cursor) {.nifBalanced.} =
  dest.addSubtree n
  skip n

# ── Skip intents / structural helpers ────────────────────────────────────

type
  SkipIntent* = enum
    SkipTag       ## advance past a ParLe tag (entering a node to rewrite children)
    SkipParRi     ## advance past a closing paren
    SkipName      ## skip a name/SymbolDef child
    SkipExport    ## skip an export marker child
    SkipPragmas   ## skip a pragmas section
    SkipType      ## skip a type child
    SkipExpr      ## skip an expression child
    SkipStmt      ## skip a statement child
    SkipValue     ## skip a value/expression child
    SkipGenParams ## skip generic parameters
    SkipCond      ## skip a condition expression
    SkipBody      ## skip a body/stmts section
    SkipEffects   ## skip an effects section
    SkipResult    ## skip a result that has been handled separately
    SkipFull      ## skip an entire subtree being dropped or replaced

template skip*(c: var Cursor; intent: SkipIntent) {.nifAdvance.} =
  ## The intent is documentation only in the nifcore port (the classic runtime
  ## predicate depended on the ParLe/ParRi model). `skip` advances one subtree.
  skip(c)

template inc*(c: var Cursor; intent: SkipIntent) {.nifAdvance.} =
  ## As `skip(c, intent)` but advances past the head only (`inc`).
  inc c

type
  TagClass* = enum
    Anything, AnyExpr, AnyStmt, AnyType

template skip*(c: var Cursor; expected: TagClass) {.nifAdvance.} = skip(c)
  ## Categorical skip intent — documentation only in the nifcore port.
template inc*(c: var Cursor; expected: TagClass) {.nifAdvance.} = inc c

func consumeParRi*(c: var Cursor) {.inline.} =
  ## nifcore never materialises a close token — the scope end is implicit at
  ## `rem == 0`. There is nothing to advance past; this exists so classic
  ## `skipParRi` sites compile and stay no-ops.
  assert not hasMore(c), "consumeParRi: cursor not at a (virtual) ParRi"

func uoperand*(c: Cursor): uint32 {.inline.} = nifcore.uoperand(c.load)
func soperand*(c: Cursor): int32 {.inline.} = nifcore.soperand(c.load)

