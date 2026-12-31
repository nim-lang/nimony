## json — a NIF-backed JSON model for the Nimony stdlib.
##
## Built directly on `nifcore`, the same in-memory NIF representation the
## compiler's plugin API uses. A JSON document is **not** a tree of heap
## `ref JsonNode`s; it is a single flat `nifcore.TokenBuf`, navigated with a
## `JsonNode` — a thin wrapper over a `nifcore.Cursor`. The traversal verbs
## (`into` / `hasMore` / `skip`) and the
## builder verbs (`openTag` / `addStrLit` / …) are *literally the same calls* a
## plugin author uses on a compiler tree — so learning the JSON model and the
## NIF model is one act, not two. This is the unifying-stdlib idea: the concepts
## translate directly because the substrate is shared.
##
## Encoding (a JSON value as a `nifcore` tag-stream)::
##
##   null   → (null)              # 1 TagLit, empty body
##   <err>  → (null "message")    # parse error: a null carrying a diagnostic
##   true   → (true)
##   false  → (false)
##   42     → IntLit 42           # inline atom
##   2^64-1 → UIntLit 2^64-1     # an unsigned value, or a parsed integer beyond int64
##   3.14   → FloatLit 3.14
##   "hi"   → StrLit "hi"
##   [a,b]  → (aconstr a b)
##   {k:v}  → (oconstr (kv "k" v))
##
## Three layers, mirroring how `nifply` relates typed Nim to NIF:
##
## * **parse / read** — `parseJson` / `parseFile` build a `JsonTree`; navigate
##   with `kind`, `getStr`/`getInt`/…, `len`, `items`, `pairs`, `{}`.
## * **typed map** — `toJson` (typed Nim → JSON) and `fromJson` (JSON → typed
##   Nim), the JSON siblings of `nifply`'s `toNif`/`fromNif`. Same
##   `oconstr`/`kv`/`aconstr` tag vocabulary — differing only where idiomatic
##   JSON differs (fields keyed by their source name, enums as name-strings,
##   optional `"type"` discriminator).
## * **line info** — `parseJson` takes a `LineInfoMode`; under `KeepLineInfo`
##   each node carries a `nifcore.LineInfoLit`, the same cheap source-position
##   token NIF uses. Building (`toJson`) carries none — there is no source.

when defined(nimony):
  {.feature: "untyped".}      # generic bodies sem-checked at instantiation
  {.feature: "lenientnils".}  # nifcore returns nil pools for ownerless cursors

import std / [parsejson, streams, parseutils, assertions, formatfloat, syncio, typetraits, tables, opt]
import ../../src/lib/nifcore

export parsejson  # callers may want JsonParser, getTok, etc.

# ── Types ────────────────────────────────────────────────────────────────────

type
  JsonKind* = enum
    ## Tag-side kind of a JSON node. `JKNull` sits at ordinal 0 — the
    ## semantically appropriate "no value" answer. `nifcore`'s BiTable ids start
    ## at 1 (id 0 is the "not used" sentinel), so the `tagId` / `jsonKind` shims
    ## add and subtract 1 at the boundary. The string forms double as the NIF
    ## tag names registered by `createTags[JsonKind]`.
    JKNull       = (0, "null")
    JKTrue       = (1, "true")
    JKFalse      = (2, "false")
    JKObject     = (3, "oconstr")
    JKArray      = (4, "aconstr")
    JKKv         = (5, "kv")
    JKRaw        = (6, "rawnum")
      ## A `JString` whose body is emitted without quotes. The parser uses it
      ## for `rawIntegers` / `rawFloats` so the source spelling is preserved
      ## instead of being converted through `int64`/`float64`.

  JsonNodeKind* = enum
    ## High-level value kind, the way `std/json` exposes it. Combines tag-driven
    ## kinds (Null/Bool/Object/Array) with atom-driven kinds (Int/Float/String).
    JNull, JBool, JInt, JFloat, JString, JObject, JArray

  LineInfoMode* = enum
    ## Whether (and how precisely) `parseJson` attaches source positions to the
    ## nodes it builds. The cost is one trailing `nifcore.LineInfoLit` token per
    ## node; `DiscardLineInfo` emits none, so the buffer never grows for it.
    DiscardLineInfo     ## no positions (cheapest; default)
    KeepLineInfo        ## file + line per node
    KeepColumnInfo      ## file + line + column per node

  JsonOptions* = object
    ## Configuration threaded recursively through every `toJson` / `fromJson`
    ## overload. Lives in one place so the scalar leaves and the composite
    ## walkers agree on policy.
    typeFieldName*: string
      ## When non-empty, object encodings carry a discriminator pair
      ## `("<typeFieldName>": "<TypeName>")` as the first member — an ordinary
      ## JSON key/value, readable by any consumer. `fromJson` recognises and
      ## skips it. Empty (default) ⇒ no discriminator.
    allowMissingKeys*: bool   ## `fromJson`: a field without a member keeps its default
    allowExtraKeys*: bool     ## `fromJson`: a member that names no field is skipped
    readError: string         ## `fromJson`: why a reader raised; the entry copies it to the tree

  JsonTree* = object
    ## Owns the flat token buffer backing a JSON document. Move-only (the
    ## underlying `TokenBuf` forbids copy); a `JsonNode` obtained via `root` keeps
    ## the data alive independently through `nifcore`'s reference counting.
    buf*: TokenBuf
    readError: string  ## why the last `fromJson(tree, T)` raised; see `errorMsg`

  JsonNode* = object
    ## A handle to one node inside a `JsonTree`: a `nifcore.Cursor` wrapped so the
    ## read API (`kind`, `getStr`, `items`, …) can overload on `JsonNode`. That
    ## is the whole point of the wrapper — `nifcore` already exports a
    ## `kind(Cursor)`, and a second `kind(Cursor)` returning `JsonNodeKind` would
    ## be an outright redefinition. Wrapping the cursor changes the parameter
    ## type, so the two `kind`s coexist as ordinary overloads and the in-module
    ## `nifcore.` qualifications disappear. Copyable (the underlying `Cursor` is
    ## reference-counted), so nodes can be passed and stored freely.
    c*: Cursor

proc `=copy`(dest: var JsonTree; src: JsonTree) {.error.}

# ── Boundary shims (unchanged from the jsonnif blueprint) ────────────────────
# The +/-1 collapses to a single add/sub; both are register-only.

template tagId*(k: JsonKind): TagId   = TagId(uint32(k) + 1'u32)
template jsonKind*(t: TagId): JsonKind = cast[JsonKind](uint32(t) - 1'u32)

# ── Construction ─────────────────────────────────────────────────────────────

proc createJsonTree*(sharedPool: Pool = nil): JsonTree =
  ## Mint an empty tree. Pass `sharedPool` to intern this tree's string literals
  ## (and, under `Keep*LineInfo`, filenames) into a pool shared with other trees
  ## or other NIF adapters — cross-format dedup, the point of the split-pool
  ## design. Each tree still gets its own fresh `TagPool` so the `JsonKind` cast
  ## stays a register move.
  result = JsonTree(buf: createTokenBuf(16, sharedPool, createTags[JsonKind]()))

# ── Parser ───────────────────────────────────────────────────────────────────
#
# The whole parse path is `raises`-free: `lexbase` collects IO failures in
# `ioError`, and `parsejson` collects syntax errors in `err`/`kind` state. So we
# call `open`/`getTok`/`close` directly — no exceptions to guard.
#
# Errors are propagated *through the tree itself*. Wherever a value was expected
# but the input was malformed, the parser emits a `(null "<diagnostic>")` in that
# slot (see `emitError`). Under NIF rules that is still a perfectly valid `null`:
# a reader that never looks inside sees `JNull` and keeps going, so a broken
# document degrades gracefully rather than raising or silently truncating. Code
# that cares calls `isError` / `errorMsg` (per node) or `errorMsg(tree)` /
# `hasError(tree)` (whole document) to recover the first diagnostic and its
# source position. No separate error channel; the bad spot is marked in place.

proc emitInfo(p: var JsonParser; t: var JsonTree; mode: LineInfoMode;
              file: FileId) {.inline.} =
  ## Attach the current source position to the head token just emitted. Must run
  ## immediately after the `addX` / `openTag` so the `LineInfoLit` lands as that
  ## head's trailing suffix.
  if mode != DiscardLineInfo:
    let col = if mode == KeepColumnInfo: int32(getColumn(p)) else: 0'i32
    t.buf.appendLineInfo(file, int32(getLine(p)), col)

proc emitError(t: var JsonTree; msg: string) =
  ## Emit a standalone `(null "<msg>")` error placeholder without source position
  ## (used for file-level open/read failures).
  t.buf.openTag JKNull.tagId
  t.buf.addStrLit msg
  t.buf.closeTag()

proc emitError(p: var JsonParser; t: var JsonTree; mode: LineInfoMode;
               file: FileId; err: JsonError) =
  ## Emit an error placeholder — `(null "<diagnostic>")` — in the value slot the
  ## parser failed on. The node reads as an ordinary `JNull` to everything that
  ## does not look inside; `isError` / `errorMsg` recover the message. `setError`
  ## also records the (first) error in the parser state, keeping `hasError(p)`
  ## true. The message is built for *this* `err`, not the sticky `p.err`, so each
  ## placeholder names the error at its own position.
  setError(p, err)
  t.buf.openTag JKNull.tagId
  emitInfo(p, t, mode, file)
  t.buf.addStrLit errorMsgFor(p, err)
  t.buf.closeTag()

proc emitErrorKv(p: var JsonParser; t: var JsonTree; mode: LineInfoMode;
                 file: FileId; err: JsonError) =
  ## Wrap an `emitError` placeholder in an empty-keyed `kv` so it can sit in an
  ## object body without breaking the `(kv …)`-per-member invariant `pairs`
  ## relies on. Used for object-level failures (bad key, missing `}`).
  t.buf.openTag JKKv.tagId
  t.buf.addStrLit ""
  emitError(p, t, mode, file, err)
  t.buf.closeTag()

const
  JsonMaxDepth* = 1000
    ## Deepest array/object nesting `parseJson` accepts. The parser and every
    ## tree walker (`$`, `pretty`, `fromJson`, …) recurse once per level, so
    ## unbounded nesting in untrusted input would overflow the stack. A deeper
    ## value is replaced by a `(null "nesting too deep")` error placeholder and
    ## the rest of the input is discarded.

proc parseValue(p: var JsonParser; t: var JsonTree; mode: LineInfoMode; file: FileId;
                depth: int; rawIntegers, rawFloats: bool)

proc skipRest(p: var JsonParser) =
  ## After a structural error the parser cannot know where the broken
  ## container was meant to end, so the rest of the input is dropped. Every
  ## enclosing level then sees `tkEof` and marks its own truncation: the
  ## document is cut short *visibly*, never silently.
  while p.tok != tkEof: discard getTok(p)

proc parseObject(p: var JsonParser; t: var JsonTree; mode: LineInfoMode; file: FileId;
                 depth: int; rawIntegers, rawFloats: bool) =
  t.buf.openTag JKObject.tagId
  emitInfo(p, t, mode, file)
  discard getTok(p)
  var truncated = false
  while p.tok != tkCurlyRi and p.tok != tkEof:
    if p.tok != tkString:
      emitErrorKv(p, t, mode, file, errStringExpected)   # malformed key
      skipRest(p)
      truncated = true
      break
    t.buf.openTag JKKv.tagId
    t.buf.addStrLit p.a
    emitInfo(p, t, mode, file)
    discard getTok(p)
    if p.tok == tkColon:
      discard getTok(p)
      parseValue(p, t, mode, file, depth + 1, rawIntegers, rawFloats)
    else:
      emitError(p, t, mode, file, errColonExpected)      # value slot ← error null
    t.buf.closeTag()        # close kv
    if p.tok != tkComma: break
    discard getTok(p)
  if not truncated:
    if p.tok == tkCurlyRi:
      discard getTok(p)
    elif p.tok == tkEof:
      emitErrorKv(p, t, mode, file, errCurlyRiExpected)  # mark truncation in-tree
    else:
      emitErrorKv(p, t, mode, file, errCommaExpected)    # `{"a": 1 "b": 2}`
      skipRest(p)
  t.buf.closeTag()          # close oconstr

proc parseArray(p: var JsonParser; t: var JsonTree; mode: LineInfoMode; file: FileId;
                depth: int; rawIntegers, rawFloats: bool) =
  t.buf.openTag JKArray.tagId
  emitInfo(p, t, mode, file)
  discard getTok(p)
  while p.tok != tkBracketRi and p.tok != tkEof:
    parseValue(p, t, mode, file, depth + 1, rawIntegers, rawFloats)
    if p.tok != tkComma: break
    discard getTok(p)
  if p.tok == tkBracketRi:
    discard getTok(p)
  elif p.tok == tkEof:
    emitError(p, t, mode, file, errBracketRiExpected)    # mark truncation in-tree
  else:
    emitError(p, t, mode, file, errCommaExpected)        # `[1 2]`
    skipRest(p)
  t.buf.closeTag()

proc parseValue(p: var JsonParser; t: var JsonTree; mode: LineInfoMode; file: FileId;
                depth: int; rawIntegers, rawFloats: bool) =
  case p.tok
  of tkString:
    t.buf.addStrLit p.a; emitInfo(p, t, mode, file); discard getTok(p)
  of tkInt:
    if rawIntegers:
      t.buf.openTag JKRaw.tagId
      emitInfo(p, t, mode, file)
      t.buf.addStrLit p.a
      t.buf.closeTag()
    else:
      var v: BiggestInt = 0
      var u: BiggestUInt = 0
      if parseBiggestInt(p.a, v) > 0:
        t.buf.addIntLit int64(v)
      elif parseBiggestUInt(p.a, u) > 0:
        # Beyond int64 but within uint64 (e.g. C's UINT64_MAX in header dumps):
        # an unsigned atom keeps the value exact.
        t.buf.addUIntLit uint64(u)
      else:
        # Integer literal outside the int64..uint64 range: the standard JSON fallback
        # is to keep it as a (lossy) float atom rather than aborting the parse.
        var f: BiggestFloat = 0.0
        discard parseBiggestFloat(p.a, f)
        t.buf.addFloatLit float64(f)
      emitInfo(p, t, mode, file)
    discard getTok(p)
  of tkFloat:
    if rawFloats:
      t.buf.openTag JKRaw.tagId
      emitInfo(p, t, mode, file)
      t.buf.addStrLit p.a
      t.buf.closeTag()
    else:
      var v: BiggestFloat = 0.0
      discard parseBiggestFloat(p.a, v)
      t.buf.addFloatLit float64(v); emitInfo(p, t, mode, file)
    discard getTok(p)
  of tkTrue:
    t.buf.openTag JKTrue.tagId; emitInfo(p, t, mode, file); t.buf.closeTag()
    discard getTok(p)
  of tkFalse:
    t.buf.openTag JKFalse.tagId; emitInfo(p, t, mode, file); t.buf.closeTag()
    discard getTok(p)
  of tkNull:
    t.buf.openTag JKNull.tagId; emitInfo(p, t, mode, file); t.buf.closeTag()
    discard getTok(p)
  of tkCurlyLe, tkBracketLe:
    if depth >= JsonMaxDepth:
      # Too deep: mark the slot and drop the rest of the input, so neither
      # this parser nor any later tree walk recurses past the limit. Every
      # enclosing level then sees `tkEof` and closes with its own
      # truncation marker.
      emitError(p, t, mode, file, errNestingTooDeep)
      skipRest(p)
    elif p.tok == tkCurlyLe:
      parseObject(p, t, mode, file, depth, rawIntegers, rawFloats)
    else:
      parseArray(p, t, mode, file, depth, rawIntegers, rawFloats)
  else:
    # no value here — emit a (null "expr expected") placeholder and advance so
    # the caller's loop makes progress instead of spinning on the bad token.
    emitError(p, t, mode, file, errExprExpected)
    discard getTok(p)

proc parseInto(stream: Stream; filename: string; lineInfo: LineInfoMode;
               t: var JsonTree; rawIntegers, rawFloats: bool) =
  ## Shared worker: drive the event parser into the already-created `t`. Kept
  ## separate so each public overload builds its own `result` in place — `JsonTree`
  ## is move-only, so returning one overload's value from another would need a
  ## (non-existent) `=dup`.
  var p = default(JsonParser)
  open(p, stream, filename)
  var file = NoFile
  if lineInfo != DiscardLineInfo:
    file = t.buf.pool.filenames.getOrIncl(filename)
  let start = t.buf.len
  discard getTok(p)
  parseValue(p, t, lineInfo, file, 0, rawIntegers, rawFloats)
  if p.ioError:
    # A failed read ends the input early: what was parsed says nothing about
    # the document, so the document is one error placeholder, as when the
    # file cannot be opened.
    t.buf.shrink start
    emitError(t, filename & " Error: cannot read from file")
  elif p.tok != tkEof:
    # Trailing input after the document (`[1] [2]`, `{} x`): recorded as a
    # second top-level error node, which `errorMsg(tree)` looks at but `root`
    # never reaches.
    emitError(p, t, lineInfo, file, errEofExpected)
  close(p)

proc parseJson*(stream: Stream; filename = "";
                lineInfo = DiscardLineInfo; sharedPool: Pool = nil;
                rawIntegers = false; rawFloats = false): JsonTree =
  ## Parse a full document off `stream` into an in-memory `JsonTree`. Under
  ## `KeepLineInfo` / `KeepColumnInfo` every node records its source position
  ## (the filename interned in the tree's `pool`, deduped if `sharedPool` is
  ## passed) — the same cheap mechanism NIF trees use, which `std/json` cannot
  ## offer. `rawIntegers` / `rawFloats` keep the source spelling as raw-number
  ## nodes instead of converting them.
  result = createJsonTree(sharedPool)
  parseInto(stream, filename, lineInfo, result, rawIntegers, rawFloats)

proc parseJson*(buffer: string; filename = "input";
                lineInfo = DiscardLineInfo; sharedPool: Pool = nil;
                rawIntegers = false; rawFloats = false): JsonTree =
  result = createJsonTree(sharedPool)
  parseInto(newStringStream(buffer), filename, lineInfo, result,
            rawIntegers, rawFloats)

proc parseFile*(filename: string;
                lineInfo = DiscardLineInfo; sharedPool: Pool = nil;
                rawIntegers = false; rawFloats = false): JsonTree =
  ## A file that cannot be opened gives a document that is one error
  ## placeholder (see `errorMsg`).
  result = createJsonTree(sharedPool)
  var fs = newFileStream(filename, fmRead)
  if fs == nil:
    emitError(result, filename & " Error: cannot open file")
  else:
    parseInto(fs, filename, lineInfo, result, rawIntegers, rawFloats)

# ── Node accessors (forward to the wrapped Cursor) ───────────────────────────
# These let the rest of the module treat a `JsonNode` exactly the way the old
# code treated a bare `Cursor` — `c.skip`, `c.into`, `rawKind(c)` — without ever
# spelling out `c.c`. `rawKind` is the one true alias for `nifcore.kind`; with
# `kind` now taking a `JsonNode` there is no shadowing left to qualify around.

# `rawKind` / `cursorTagId` are *procs*, not templates: a template forwarding to
# the module-qualified `nifcore.kind` expands at the call site, and the generic
# `fromJson` instantiates in modules that never imported `nifcore`, so the
# qualifier would not resolve there. As procs they are sem-checked here, in
# json.nim's scope, once.
func rawKind(n: JsonNode): NifKind {.inline.}   = nifcore.kind(n.c)
func cursorTagId(n: JsonNode): TagId {.inline.} = nifcore.cursorTagId(n.c)
proc strVal(n: JsonNode): string {.inline.}     = strVal(n.c)
func intVal(n: JsonNode): int64 {.inline.}      = intVal(n.c)
func uintVal(n: JsonNode): uint64 {.inline.}    = uintVal(n.c)
func floatVal(n: JsonNode): float64 {.inline.}  = floatVal(n.c)
func inc(n: var JsonNode) {.inline.}            = inc n.c
func skip(n: var JsonNode) {.inline.}           = skip n.c
template hasMore(n: JsonNode): bool             = hasMore(n.c)
template into(n: var JsonNode; body: untyped)   = into(n.c, body)

# ── Read API ─────────────────────────────────────────────────────────────────

proc root*(t: JsonTree): JsonNode {.inline.} =
  JsonNode(c: readonlyCursorAt(t.buf, 0))

func isRawNumber(n: JsonNode): bool =
  rawKind(n) == TagLit and jsonKind(n.cursorTagId) == JKRaw

proc rawNumberStr(n: JsonNode): string =
  let body = sub(n.c)
  result = strVal(body)

func kind*(n: JsonNode): JsonNodeKind =
  ## Effective high-level kind of the node. Coexists with `nifcore.kind(Cursor)`
  ## as a plain overload because `n` is a `JsonNode`, not a `Cursor`.
  case rawKind(n)
  of IntLit, UIntLit: JInt
  of FloatLit: JFloat
  of StrLit:   JString
  of TagLit:
    case jsonKind(n.cursorTagId)
    of JKNull:           JNull
    of JKTrue, JKFalse:  JBool
    of JKObject:         JObject
    of JKArray:          JArray
    of JKKv:             JNull   # kv shouldn't appear where a value is expected
    of JKRaw:            JString  # raw number is string-shaped for readers
  else: JNull

func info*(n: JsonNode): NifLineInfo {.inline.} =
  ## Source position recorded for the node, or `NoNifLineInfo` when the tree was
  ## parsed with `DiscardLineInfo` (or built programmatically).
  rawLineInfo(n.c)

proc fileName*(n: JsonNode): string {.inline.} =
  ## Source filename for the node, or `""` when no line info is present.
  lineInfoFile(n.c)

proc getStr*(n: JsonNode; default = ""): string =
  if rawKind(n) == StrLit: strVal(n)
  elif isRawNumber(n): rawNumberStr(n)
  else: default

func getInt*(n: JsonNode; default: int64 = 0): int64 =
  ## An integer beyond `high(int64)` gives `default`; read it with
  ## `fromJson(n, uint64, opts)` or `getFloat`.
  case rawKind(n)
  of IntLit: intVal(n)
  of UIntLit:
    let u = uintVal(n)
    if u <= uint64(high(int64)): int64(u) else: default
  else: default

func getFloat*(n: JsonNode; default = 0.0): float =
  case rawKind(n)
  of FloatLit: floatVal(n)
  of IntLit:   float(intVal(n))
  of UIntLit:  float(uintVal(n))
  else:        default

func getBool*(n: JsonNode; default = false): bool =
  if rawKind(n) == TagLit:
    case jsonKind(n.cursorTagId)
    of JKTrue:  return true
    of JKFalse: return false
    else: discard
  default

# ── Error inspection ──────────────────────────────────────────────────────────
# A parse error is stored as a `null` carrying a diagnostic string: `(null
# "msg")`. To any reader that does not look inside it is a plain `JNull`, so a
# malformed document still traverses cleanly. These helpers are the *opt-in*
# channel that surfaces the diagnostic.

proc errorMsg*(n: JsonNode): string =
  ## If the node is an error placeholder (a `null` with a diagnostic string
  ## child, `(null "msg")`), return that message; otherwise `""`. A clean `null`
  ## — and any other node — yields `""`.
  result = ""
  if rawKind(n) == TagLit and jsonKind(n.cursorTagId) == JKNull:
    var c2 = n
    c2.into:
      while c2.hasMore:
        if rawKind(c2) == StrLit: result = strVal(c2)
        c2.skip

proc isError*(n: JsonNode): bool {.inline.} =
  ## True when the node is an error placeholder (see `errorMsg`).
  errorMsg(n).len > 0

proc firstErrorMsg(n: JsonNode): string =
  ## Depth-first search for the first error placeholder under `n`; `""` if clean.
  if isError(n): return errorMsg(n)
  result = ""
  case kind(n)
  of JArray:
    var c2 = n
    c2.into:
      while c2.hasMore:
        let m = firstErrorMsg(c2)
        if m.len > 0: return m
        c2.skip
  of JObject:
    var c2 = n
    c2.into:
      while c2.hasMore:
        # each member is a (kv key value); descend into the value
        var kv = c2
        kv.into:
          kv.inc                       # skip key
          let m = firstErrorMsg(kv)
          if m.len > 0: return m       # early-out: leaves `kv`'s `into` unbalanced,
                                       # but we exit the proc, so its assert is skipped
          kv.skip
        c2.skip
  else: discard

proc errorMsg*(t: JsonTree): string =
  ## The first error message embedded anywhere in the document (depth-first), or
  ## `""` if it parsed cleanly. Ignore it and malformed nodes simply read as
  ## `null`; consult it for the diagnostic and source position of the first
  ## failure. Trailing input after the document is reported here as well.
  ## Without a parse error, it is why the last `fromJson(t, T)` raised.
  result = ""
  var c = t.root
  while c.hasMore:
    result = firstErrorMsg(c)
    if result.len > 0: return
    c.skip
  result = t.readError

proc hasError*(t: JsonTree): bool {.inline.} =
  ## True when the document contains a parse error, or the last
  ## `fromJson(t, T)` raised (see `errorMsg`).
  errorMsg(t).len > 0

func len*(n: JsonNode): int =
  ## Number of elements (array) or members (object). 0 for scalars.
  result = 0
  case kind(n)
  of JArray, JObject:
    var c = n
    c.into:
      while c.hasMore:
        inc result
        c.skip
  else: discard

iterator items*(n: JsonNode): JsonNode =
  # Inline iterators are inferred `noSideEffect` by Nimony; the cursor traversal
  # helpers (`into`/`skip`, and `assert`'s failure path) count as effects, so we
  # vouch for purity the same way tables.nim does for its checked accessors.
  {.cast(noSideEffect).}:
    assert kind(n) == JArray, "items: not a JArray"
    var c2 = n
    c2.into:
      while c2.hasMore:
        yield c2
        c2.skip

iterator pairs*(n: JsonNode): (string, JsonNode) =
  {.cast(noSideEffect).}:
    assert kind(n) == JObject, "pairs: not a JObject"
    var c2 = n
    c2.into:
      while c2.hasMore:
        assert rawKind(c2) == TagLit and jsonKind(c2.cursorTagId) == JKKv,
               "malformed object: child is not a kv"
        c2.into:
          let key = strVal(c2)
          c2.inc
          yield (key, c2)
          c2.skip

proc nullNode(): JsonNode =
  ## A standalone `(null)`. The node's cursor keeps its one-token buffer alive,
  ## so it is as safe to read, skip and print as any node of a parsed tree.
  var t = createJsonTree()
  t.buf.openTag JKNull.tagId
  t.buf.closeTag()
  result = t.root

proc `{}`*(t: JsonTree; key: string): JsonNode =
  ## Object member lookup. Returns a `JNull` node when the root is not an
  ## object or the key is absent.
  var c = t.root
  if kind(c) == JObject:
    for k, v in pairs(c):
      if k == key:
        return v
  result = nullNode()

# ── Pretty-print ─────────────────────────────────────────────────────────────

func addEscaped(s: var string; c: char) {.inline.} =
  case c
  of '\L': s.add "\\n"
  of '\b': s.add "\\b"
  of '\f': s.add "\\f"
  of '\t': s.add "\\t"
  of '\r': s.add "\\r"
  of '"':  s.add "\\\""
  of '\\': s.add "\\\\"
  else:
    # RFC 8259 section 7: every control character must be escaped.
    const Hex = "0123456789abcdef"
    s.add "\\u00"
    s.add Hex[ord(c) shr 4]
    s.add Hex[ord(c) and 15]

func escapeJsonUnquoted*(s: string; result: var string) =
  ## Appends `s` to `result` as the body of a JSON string, without quotes,
  ## with the characters JSON requires escaped.
  var start = 0
  for i in 0 ..< s.len:
    let c = s[i]
    if c == '"' or c == '\\' or ord(c) < 0x20:
      if i > start:
        result.add toOpenArray(s, start, i - 1)
      addEscaped(result, c)
      start = i + 1
  if start < s.len:
    result.add toOpenArray(s, start, s.len - 1)

func escapeJsonUnquoted*(s: string): string =
  ## Returns `s` as the body of a JSON string, without quotes.
  result = newStringOfCap(s.len + s.len shr 3)
  escapeJsonUnquoted(s, result)

func escapeJson*(s: string; result: var string) =
  ## Appends `s` to `result` as a quoted JSON string.
  result.add '"'
  escapeJsonUnquoted(s, result)
  result.add '"'

func escapeJson*(s: string): string =
  ## Returns `s` as a quoted JSON string, with the characters JSON requires
  ## escaped.
  result = newStringOfCap(s.len + s.len shr 3 + 2)
  escapeJson(s, result)

proc emitUgly(c: var JsonNode; r: var string) =
  case rawKind(c)
  of IntLit:   r.addInt intVal(c); c.inc
  of UIntLit:  r.addInt uintVal(c); c.inc
  of FloatLit:
    let f = floatVal(c)
    # JSON has no number for NaN or the infinities: emit `null`, as `JSON.stringify` does.
    if f - f == 0.0: r.addFloat f
    else: r.add "null"
    c.inc
  of StrLit:   escapeJson(strVal(c), r); c.inc
  of TagLit:
    case jsonKind(c.cursorTagId)
    of JKTrue:  r.add "true"; c.skip
    of JKFalse: r.add "false"; c.skip
    of JKRaw:   r.add rawNumberStr(c); c.skip
    of JKArray:
      r.add '['
      var first = true
      c.into:
        while c.hasMore:
          if not first: r.add ','
          first = false
          emitUgly(c, r)
      r.add ']'
    of JKObject:
      r.add '{'
      var first = true
      c.into:
        while c.hasMore:
          if not first: r.add ','
          first = false
          assert jsonKind(c.cursorTagId) == JKKv
          c.into:
            escapeJson(strVal(c), r)
            r.add ':'
            c.inc
            emitUgly(c, r)
      r.add '}'
    of JKNull, JKKv: r.add "null"; c.skip
  else: r.add "null"; c.skip

proc `$`*(t: JsonTree): string =
  result = newStringOfCap(64)
  var c = JsonNode(c: readonlyCursorAt(t.buf, 0))
  emitUgly(c, result)

# ── Typed map: toJson (typed Nim → JSON) ─────────────────────────────────────
# Siblings of nifply's `toNif`. Every overload takes `opts` in the same
# position so the composite walkers can recurse with `toJson(t, field, opts)`.

func typeKey(name: string): string =
  ## The `"type"` discriminator: the type's name without its generic
  ## arguments (`Gen[int]` → `Gen`).
  result = ""
  for c in name:
    if c == '[': break
    result.add c

proc toJson*[T: SomeSignedInt](t: var JsonTree; x: T; opts: JsonOptions) =
  t.buf.addIntLit int64(x)
proc toJson*[T: SomeUnsignedInt](t: var JsonTree; x: T; opts: JsonOptions) =
  t.buf.addUIntLit uint64(x)
proc toJson*[T: SomeFloat](t: var JsonTree; x: T; opts: JsonOptions) =
  t.buf.addFloatLit float64(x)
proc toJson*(t: var JsonTree; x: string; opts: JsonOptions) =
  t.buf.addStrLit x
proc toJson*(t: var JsonTree; x: bool; opts: JsonOptions) =
  t.buf.buildTree (if x: JKTrue.tagId else: JKFalse.tagId):
    discard
proc toJson*[E: enum](t: var JsonTree; x: E; opts: JsonOptions) =
  t.buf.addStrLit $x                       # idiomatic JSON: enum by name

proc toJson*[T](t: var JsonTree; x: seq[T]; opts: JsonOptions) =
  t.buf.openTag JKArray.tagId
  for it in x:
    toJson(t, it, opts)
  t.buf.closeTag()

proc toJson*[O: object](t: var JsonTree; x: O; opts: JsonOptions) =
  t.buf.openTag JKObject.tagId
  if opts.typeFieldName.len > 0:
    t.buf.buildTree JKKv.tagId:
      t.buf.addStrLit opts.typeFieldName
      t.buf.addStrLit typeKey($O)
  for name, f in fieldPairs(x):
    t.buf.buildTree JKKv.tagId:
      t.buf.addStrLit name
      toJson(t, f, opts)                   # opts threads down
  t.buf.closeTag()

proc toJson*[V; M: Table[string, V] | OrderedTable[string, V]](t: var JsonTree; x: M; opts: JsonOptions) =
  t.buf.openTag JKObject.tagId
  for k, v in pairs(x):
    t.buf.buildTree JKKv.tagId:
      t.buf.addStrLit k
      toJson(t, v, opts)
  t.buf.closeTag()

proc toJson*[T](t: var JsonTree; x: Opt[T]; opts: JsonOptions) =
  if isSome(x):
    toJson(t, getOrQuit(x), opts)
  else:
    t.buf.buildTree JKNull.tagId:
      discard

proc toJson*[T](x: T; opts = JsonOptions()): JsonTree =
  ## Entry point: serialise `x` to a fresh `JsonTree`. Distinguished from the
  ## recursive workers by arity (1–2 args, no leading `var JsonTree`).
  result = createJsonTree()
  toJson(result, x, opts)

# ── Builder ──────────────────────────────────────────────────────────────────
# Writes a document value by value, for data whose shape is only known at run
# time. A fresh `createJsonTree()` takes one value; inside `buildArray` every
# value is an element, inside `buildObject` every `addMember` is a member.

proc toJson*(t: var JsonTree; x: JsonNode; opts: JsonOptions) =
  ## Copies the node, also from another tree.
  t.buf.addSubtree x.c

proc addNull*(t: var JsonTree) =
  ## Appends `null`.
  t.buf.openTag JKNull.tagId
  t.buf.closeTag()

proc addValue*[T](t: var JsonTree; x: T; opts = JsonOptions()) =
  ## Appends `x`, which can be anything `toJson` accepts.
  toJson(t, x, opts)

template buildArray*(t: var JsonTree; body: untyped) =
  ## Appends an array of the values `body` adds.
  t.buf.buildTree JKArray.tagId:
    body

template buildObject*(t: var JsonTree; body: untyped) =
  ## Appends an object of the members `body` adds. A repeated key is not
  ## detected.
  t.buf.buildTree JKObject.tagId:
    body

template buildMember*(t: var JsonTree; key: string; body: untyped) =
  ## Appends a member to the object being built; `body` adds its value.
  t.buf.buildTree JKKv.tagId:
    t.buf.addStrLit key
    body

proc addMember*[T](t: var JsonTree; key: string; x: T; opts = JsonOptions()) =
  ## Appends the member `key: x`, where `x` can be anything `toJson` accepts.
  t.buildMember key:
    toJson(t, x, opts)

# ── Typed map: fromJson (JSON → typed Nim) ───────────────────────────────────
# Siblings of nifply's `fromNif`. A mutating `var T` overload (used by the
# object walker via fieldPairs) delegates to the typedesc overloads.
# A mismatch records the reason in `opts` and raises `ValueError`; the entry
# point `fromJson(tree, T)` hands it on to `errorMsg(tree)`.

# The message is built out of line so that the readers, instantiated once
# per type, carry only a call and the `raise`.

func setReadError(opts: var JsonOptions; what: string; detail = "") {.noinline.} =
  opts.readError = what & detail

func setExpectError(opts: var JsonOptions; c: JsonNode; what: string) {.noinline.} =
  opts.readError = "expected " & what & ", found " & $kind(c)

template fail(opts: var JsonOptions; what: string; detail = "") =
  setReadError(opts, what, detail)
  raise ValueError

template expect(opts: var JsonOptions; c: JsonNode; what: string) =
  setExpectError(opts, c, what)
  raise ValueError

func fromJson*[T: SomeInteger](c: var JsonNode; t: typedesc[T]; opts: var JsonOptions): T {.raises.} =
  ## A value outside `T`'s range raises instead of wrapping around.
  case rawKind(c)
  of IntLit:
    let v = intVal(c)
    when T is SomeUnsignedInt:
      if v < 0: fail(opts, "out of range for ", $T)
      let u = uint64(v)
      if u < uint64(low(T)) or u > uint64(high(T)): fail(opts, "out of range for ", $T)
      result = T(u)
    else:
      if v < int64(low(T)) or v > int64(high(T)): fail(opts, "out of range for ", $T)
      result = T(v)
  of UIntLit:
    let u = uintVal(c)
    when T is SomeUnsignedInt:
      if u < uint64(low(T)) or u > uint64(high(T)): fail(opts, "out of range for ", $T)
      result = T(u)
    elif int64(high(T)) < 0:
      fail(opts, "out of range for ", $T)
    else:
      if u > uint64(high(T)): fail(opts, "out of range for ", $T)
      let v = int64(u)
      if v < int64(low(T)): fail(opts, "out of range for ", $T)
      result = T(v)
  else:
    expect(opts, c, "int")
  c.inc

func fromJson*[T: SomeFloat](c: var JsonNode; t: typedesc[T]; opts: var JsonOptions): T {.raises.} =
  ## Also reads an integer.
  case rawKind(c)
  of FloatLit: result = T(floatVal(c))
  of IntLit:   result = T(intVal(c))
  of UIntLit:  result = T(uintVal(c))
  else:        expect(opts, c, "number")
  c.inc

proc fromJson*(c: var JsonNode; t: typedesc[string]; opts: var JsonOptions): string {.raises.} =
  if rawKind(c) != StrLit: expect(opts, c, "string")
  result = strVal(c); c.inc
func fromJson*(c: var JsonNode; t: typedesc[bool]; opts: var JsonOptions): bool {.raises.} =
  if kind(c) != JBool: expect(opts, c, "bool")
  result = jsonKind(c.cursorTagId) == JKTrue
  c.skip

proc fromJson*[E: enum](c: var JsonNode; t: typedesc[E]; opts: var JsonOptions): E {.raises.} =
  if rawKind(c) != StrLit: expect(opts, c, "enum string")
  let s = strVal(c); c.inc
  for i in ord(E.low)..ord(E.high):
    # Walks the ordinals: an enum with holes has no `..` or `items`. A
    # hole's `$` is "", so "" matches only a real member of an ordinal enum.
    let e = cast[E](i)
    if $e == s and (s.len > 0 or E is OrdinalEnum): return e
  fail(opts, "unknown enum value: ", s)

proc fromJson*[T: not typedesc](c: var JsonNode; x: var T; opts: var JsonOptions) {.untyped, inline, raises.} =
  x = fromJson(c, T, opts)

proc fromJson*[T](c: var JsonNode; t: typedesc[seq[T]]; opts: var JsonOptions): seq[T] {.raises.} =
  if kind(c) != JArray: expect(opts, c, "array")
  result = @[]
  c.into:
    while c.hasMore:
      result.add fromJson(c, T, opts)

proc fromJson*[V; M: Table[string, V] | OrderedTable[string, V]](c: var JsonNode; t: typedesc[M]; opts: var JsonOptions): M {.raises.} =
  if kind(c) != JObject: expect(opts, c, "object")
  result = default(M)
  c.into:
    while c.hasMore:
      c.into:
        let k = strVal(c); c.inc
        result[k] = fromJson(c, V, opts)

proc fromJson*[T](c: var JsonNode; t: typedesc[Opt[T]]; opts: var JsonOptions): Opt[T] {.raises.} =
  if kind(c) != JNull:
    result = some(fromJson(c, T, opts))
  else:
    result = none[T]()
    c.skip

proc skipTypeField(c: var JsonNode; opts: JsonOptions) =
  ## If the next member is the `"type"` discriminator, consume it.
  if opts.typeFieldName.len > 0 and c.hasMore and
     rawKind(c) == TagLit and jsonKind(c.cursorTagId) == JKKv:
    var probe = c.c
    probe.peekInto:                  # reads only the key
      if strVal(probe) == opts.typeFieldName:
        c.skip                       # drop the whole kv pair

proc readField[T](m: var JsonNode; name: string; f: var T; opts: var JsonOptions): bool {.raises.} =
  ## Reads the member at `m` into `f` if its key is the field `name`; moves past it.
  ## The key is compared in place, without decoding it.
  m.into:
    result = strEquals(m.c, name)
    m.inc
    if result: fromJson(m, f, opts) else: m.skip

proc fromJson*[O: object](c: var JsonNode; t: typedesc[O]; opts: var JsonOptions): O {.noinit, raises.} =
  if kind(c) != JObject: expect(opts, c, "object")
  if opts.allowMissingKeys: result = default(O)
  c.into:
    skipTypeField(c, opts)
    let members = c
    var m = members
    for name, f in fieldPairs(result):
      var found = m.hasMore and readField(m, name, f, opts)
      if not found:
        m = members                  # JSON members are unordered: find by key
        while not found and m.hasMore: found = readField(m, name, f, opts)
      if found: c.skip               # one member per field; what is left is extra
      elif not opts.allowMissingKeys: fail(opts, "missing member: ", name)
    if c.hasMore and not opts.allowExtraKeys: fail(opts, "extra member")
    while c.hasMore: c.skip

proc fromJson*[T](t: var JsonTree; tt: typedesc[T]; opts = JsonOptions()): T {.raises.} =
  ## Entry point: deserialise the root of `t` into a `T`. When it raises,
  ## `errorMsg(t)` says why.
  t.readError = ""
  var c = t.root
  var o = opts
  o.readError = ""
  try:
    result = fromJson(c, T, o)
  except ErrorCode as e:
    # A user-written reader can raise without recording a reason.
    t.readError = if o.readError.len > 0: o.readError else: $e
    raise e
