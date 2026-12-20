## API for Nimony plugins.
##
## Plugins are out-of-process executables that nimony compiles itself
## (separate `bin/nimony c` invocation per plugin) and runs at sem time to
## transform NIF trees attached via the `.plugin` pragma. Authors write
## `import plugins` and use the `Replacer` API (preferred) or the
## lower-level `NifBuilder` / `NifCursor` primitives.
##
## See `doc/plugins.md` for the full guide.

{.feature: "untyped".}
{.feature: "assumeSync".}  # compiler-internal globals; single threaded

import std / [assertions, hashes, syncio, cmdline, os]
import ".." / ".." / "lib" / nifcore except symId, `$`, addSymUse, addSymDef
import ".." / ".." / "lib" / nifcoreparse except symId, `$`, addSymUse, addSymDef
from ".." / ".." / "lib" / bif import isBifFile, load, store, UnusedNameTag, DependencyTag
import ".." / ".." / "lib" / [bitabs, symparser]
import ".." / ".." / "models" / [tags, nimony_tags]
import ".." / nif_annotations
import ".." / ".." / "lib" / nifroles
export nifroles
export NimonyType, NimonyExpr, NimonyStmt, NimonyPragma, NimonyOther
export NifKind, SymId, TagId
export DotToken, CharLit, StrLit, IntLit, UIntLit, FloatLit
export Symbol, SymbolDef, Ident, TagLit
export isValid, hash
export skip, hasMore, into, loopInto
export addSubtree, addDotToken, addStrLit, addIntLit, addUIntLit
export addIdent, addCharLit, addFloatLit
export charLit
export nif_annotations

type
  NifBuilder* = nifcore.TokenBuf ## Move-only builder for generated NIF output.
  NifCursor* = nifcore.Cursor ## Reference-counted, bounded NIF read cursor.
  LineInfo* = nifcore.NifLineInfo ## Source location attached to a NIF value.

  SourcePos* = object ## Decoded source position.
    line*: int ## One-based source line, or zero when unavailable.
    col*: int ## One-based source column, or zero when unavailable.

const NoLineInfo* = NoNifLineInfo ## Source location for synthetic output.

proc createPluginTags(): TagPool =
  result = newTagPool()
  for tag in low(TagEnum)..high(TagEnum):
    if tag != InvalidTagId:
      let id = result.registerTag(TagData[tag][0])
      assert uint32(id) == uint32(tag),
        "Nimony tag pool is not ordinal-aligned for " & TagData[tag][0]

let
  pluginPool = newPool()
  pluginTags = createPluginTags()

# A plugin process shares a single pool world across every buffer in it, which is
# exactly the case `nifcore.fallbackPool`/`fallbackTags` exist for — and they
# now exist for it alone: nifcore declares them only under `-d:nimonyPlugin`,
# the define every plugin sub-compile carries, because the compiler side has
# been purged of them (nim-lang/nimony#2456). This is the global the plugin
# system is allowed to keep, and this is where it is installed.
#
# `NifBuilder` is an alias for `TokenBuf`, so a builder
# `createTree` did not mint (an object field, `default(...)`, a `seq` slot) has
# nil pools; `nifcore.ensurePools` then minted a private pool, and the first
# `withTree` died in `openTagEscaped` — a fresh pool declares no escape tag —
# as a bare `[Assertion Failure]` with no file and no line. Kind queries
# dispatch on `pluginTags` *identity* too, so such a builder also read back as
# `NoStmt`/`NoExpr` throughout.
#
# Stating it here is what makes the API total: every shape of `NifBuilder`
# lands in the plugin's own pools, not in a private one. The compiler side
# instead threads its pools into every buffer it mints and has no fallback at
# all, which is why the two globals below are the plugin build's alone — the
# `when` matches nifcore's own, so that `import plugins` from ordinary code
# (tests of the `ensuresNif` annotations, say) still compiles.
when defined(nimonyPlugin):
  nifcore.fallbackPool = pluginPool
  nifcore.fallbackTags = pluginTags

var
  unusedNameBase = ""
  nextUnusedName = 0
  fileDependencies: seq[string] = @[]

proc dependsOn*(path: string) =
  ## Records that this plugin run read `path`, so that a later build reruns the
  ## plugin when the file changes. Without it a plugin that reads outside its
  ## input is memoized forever: the compiler keys its cache on the input tree,
  ## which did not change (nim-lang/nimony#1378).
  ##
  ## Call it for every file the plugin opens. The path is made absolute against
  ## the plugin's working directory, which is the compiler's.
  ##
  ## Two limits worth knowing:
  ## * Only a path that exists is recorded: a file cannot be watched before it
  ##   is there, and a stale entry would force a rerun on every build. So
  ##   *creating* a file the plugin looked for and did not find invalidates
  ##   nothing, while deleting a recorded one does.
  ## * Naming a *directory* tracks add/remove of its direct entries and nothing
  ##   else, because that is all a directory mtime says; to follow the contents
  ##   of a tree, name each file.
  var full = ""
  try:
    full = absolutePath(path)
  except:
    discard "no working directory to resolve against: nothing to record"
  if (fileExists(full) or dirExists(full)) and full notin fileDependencies:
    fileDependencies.add full

proc appendInfo(buf: var NifBuilder; info: LineInfo) {.inline, nifEmits: "None".} =
  buf.appendLineInfo(info)

func isEmpty*(tree: NifBuilder): bool {.inline.} =
  ## Returns whether `tree` contains no NIF values.
  tree.len == 0

func info*(n: NifCursor): LineInfo {.inline.} =
  ## Returns the current value's source location, or `NoLineInfo` at exhaustion.
  n.rawLineInfo

func filePath*(info: LineInfo): string {.inline.} =
  ## Returns the source path stored in `info`, or `""` when unavailable.
  if info.file.isValid: pluginPool.filenames[info.file] else: ""

func lineCol*(info: LineInfo): SourcePos {.inline.} =
  ## Decodes the one-based line and column stored in `info`.
  SourcePos(line: int(info.line), col: int(info.col))

proc symText*(n: NifCursor): string {.inline.} =
  ## Returns the current `Symbol` or `SymbolDef` name.
  n.symName

func symText*(s: SymId): string {.inline.} =
  ## Resolves a plugin-pool symbol handle to its name.
  pluginPool.symString(s)

func symBasename*(s: SymId): string {.inline.} =
  ## Source identifier of `s` without module suffix (Nim spellings for error messages).
  pluginPool.symBasename(s)

proc identText*(n: NifCursor): string {.inline.} =
  ## Returns the current `Ident` text.
  n.strVal

proc stringValue*(n: NifCursor): string {.inline.} =
  ## Returns the current `StrLit` contents.
  n.strVal

func intValue*(n: NifCursor): BiggestInt {.inline.} =
  ## Returns the current signed integer literal.
  BiggestInt(n.intVal)

func uintValue*(n: NifCursor): BiggestUInt {.inline.} =
  ## Returns the current unsigned integer literal.
  BiggestUInt(n.uintVal)

func floatValue*(n: NifCursor): BiggestFloat {.inline.} =
  ## Returns the current floating-point literal.
  BiggestFloat(n.floatVal)

func tagId*(n: NifCursor): TagId {.inline.} =
  ## Returns the current `TagLit`'s raw tag handle.
  n.cursorTagId

proc tagText*(n: NifCursor): string {.inline.} =
  ## Returns the current `TagLit`'s textual tag name.
  n.tags.tags[n.cursorTagId]

func tagText*(tag: TagId): string {.inline.} =
  ## Resolves a plugin-pool tag handle to its textual name.
  pluginTags.tags[tag]

func tag*(n: NifCursor): TagId {.inline.} =
  ## Returns the error tag for atoms and exhausted cursors.
  if n.hasMore and n.kind == TagLit:
    n.cursorTagId
  else:
    cast[TagId](ErrTagId)

proc rawTag(n: NifCursor): TagEnum {.inline.} =
  if n.kind != TagLit or n.tags != pluginTags:
    return InvalidTagId
  let id = uint32(n.cursorTagId)
  if id <= uint32(high(TagEnum)): cast[TagEnum](id) else: InvalidTagId

proc stmtKind*(n: NifCursor): NimonyStmt {.inline.} =
  ## Returns the current statement tag, or `NoStmt`.
  let t = rawTag(n)
  if rawTagIsNimonyStmt(t): cast[NimonyStmt](t) else: NoStmt

proc exprKind*(n: NifCursor): NimonyExpr {.inline.} =
  ## Returns the current expression tag, or `NoExpr`.
  let t = rawTag(n)
  if rawTagIsNimonyExpr(t): cast[NimonyExpr](t) else: NoExpr

proc typeKind*(n: NifCursor): NimonyType {.inline.} =
  ## Returns the current type tag; `DotToken` is treated as `VoidT`.
  if n.kind == DotToken: VoidT
  else:
    let t = rawTag(n)
    if rawTagIsNimonyType(t): cast[NimonyType](t) else: NoType

proc otherKind*(n: NifCursor): NimonyOther {.inline.} =
  ## Returns the current substructure tag, or `NoSub`.
  let t = rawTag(n)
  if rawTagIsNimonyOther(t): cast[NimonyOther](t) else: NoSub

proc pragmaKind*(n: NifCursor): NimonyPragma {.inline.} =
  ## Returns the current pragma tag or identifier kind, or `NoPragma`.
  var t = InvalidTagId
  if n.kind == TagLit:
    t = rawTag(n)
  elif n.kind == Ident:
    let id = uint32(pluginTags.tags.getKeyId(n.identText))
    if id <= uint32(high(TagEnum)):
      t = cast[TagEnum](id)
  if rawTagIsNimonyPragma(t): cast[NimonyPragma](t) else: NoPragma

proc createTree*(): NifBuilder =
  ## Creates an empty plugin builder using the shared plugin pools.
  nifcore.createTokenBuf(sharedPool = pluginPool, sharedTags = pluginTags)

proc snapshot*(tree: var NifBuilder): NifCursor =
  ## Returns a stable read cursor at the first value in non-empty `tree`.
  assert not tree.isEmpty, "cannot snapshot empty NifBuilder"
  tree.beginRead()

template withTree*(
    t: var NifBuilder;
    kind: NimonyType|NimonyExpr|NimonyStmt|NimonyOther|NimonyPragma;
    info: LineInfo;
    body: untyped) =
  {.nifWrap.}
  ## Emits a tagged tree around the values produced by `body`.
  t.openTag(cast[TagId](kind))
  appendInfo(t, info)
  body
  t.closeTag()

proc openTree*(t: var NifBuilder; tag: TagId;
               info: LineInfo = NoLineInfo) {.nifOpens.} =
  ## Opens a tree using an existing plugin-pool tag handle.
  t.openTag(tag)
  appendInfo(t, info)

proc openTree*(t: var NifBuilder; tag: string;
               info: LineInfo = NoLineInfo) {.nifOpens.} =
  ## Opens a tree using a textual tag, interning it when necessary.
  t.openTag(pluginTags.tags.getOrIncl(tag))
  appendInfo(t, info)

proc closeTree*(t: var NifBuilder) {.nifCloses.} =
  ## Seals the most recently opened tree.
  t.closeTag()

proc takeTree*(t: var NifBuilder; n: var NifCursor) {.nifBalanced.} =
  ## Copies the current value or subtree into `t` and advances `n`.
  t.addSubtree(n)
  n.skip()

func enterPluginScope(n: var NifCursor): nifcore.CursorScope =
  nifcore.enterScope(n)

func leavePluginScope(n: var NifCursor; scope: nifcore.CursorScope) =
  nifcore.leaveScope(n, scope)

template copyInto*(t: var NifBuilder; n: var NifCursor; body: untyped) =
  {.nifWrap.}
  ## Copies `n`'s tag, transforms its children with `body`, and advances `n`.
  assert n.kind == TagLit, "copyInto requires cursor at TagLit"
  t.openTree(n.tagId, n.info)
  let inputScope = enterPluginScope(n)
  body
  leavePluginScope(n, inputScope)
  t.closeTree()

proc addTree*(t: var NifBuilder; child: NifBuilder) {.nifEmits: "Any".} =
  ## Appends every complete top-level value from `child`.
  t.addBufferSamePool(child)

proc addSymUse*(t: var NifBuilder; s: SymId;
                info: LineInfo) {.nifEmits: "Y".} =
  ## Appends a symbol use from a plugin-pool symbol handle.
  nifcore.addSymUse(t, s)
  appendInfo(t, info)

proc addSymUse*(t: var NifBuilder; s: string;
                info: LineInfo) {.nifEmits: "Y".} =
  ## Appends a symbol use from its textual name with source information.
  nifcore.addSymUse(t, s)
  appendInfo(t, info)

proc addSymDef*(t: var NifBuilder; s: SymId;
                info: LineInfo) {.nifEmits: "D".} =
  ## Appends a symbol definition from a plugin-pool symbol handle.
  nifcore.addSymDef(t, s)
  appendInfo(t, info)

proc addSymDef*(t: var NifBuilder; s: string;
                info: LineInfo) {.nifEmits: "D".} =
  ## Appends a symbol definition from its textual name.
  nifcore.addSymDef(t, s)
  appendInfo(t, info)

proc genSym*(): SymId =
  ## Returns a fresh local symbol supplied by the input's `.unusedname` hint.
  ##
  ## Pass the result to the regular `addSymDef` and `addSymUse` operations.
  assert unusedNameBase.len > 0,
    "genSym requires plugin input with an .unusedname directive"
  # Qualified: this module imports nifcore `except symId` (it has its own
  # `symId(Replacer)`), so the pool accessor has to be named through nifcore.
  result = nifcore.symId(pluginPool,
    unusedNameBase & "." & $nextUnusedName)
  inc nextUnusedName

proc addErrorMessage(t: var NifBuilder; msg: string; info: LineInfo) =
  t.addStrLit(msg)
  appendInfo(t, info)

proc buildErrorTree(info: LineInfo; msg: string; orig: NifCursor): NifBuilder =
  result = createTree()
  result.openTree("err", info)
  result.addSubtree(orig)
  result.addErrorMessage(msg, info)
  result.closeTree()

proc buildErrorTree(info: LineInfo; msg: string): NifBuilder =
  result = createTree()
  result.openTree("err", info)
  result.addDotToken()
  result.addErrorMessage(msg, info)
  result.closeTree()

proc needTypes*(syms: openArray[SymId]): NifBuilder =
  ## Return this as a template plugin's *entire* output to ask the compiler for
  ## the declarations of `syms`. The compiler appends them to the second input
  ## and runs the plugin again, so the next `loadTypeDefinitions()` has them.
  ##
  ## This is how a plugin resolves a nominal type. Object, enum, distinct and
  ## generic-instance types arrive in the main input as a bare `Symbol`, and a
  ## plugin — a separate process — has no way to look one up. Structural types
  ## (`ptr`, `array`, `tuple`, …) already arrive expanded and need no request.
  ##
  ## Ask for everything missing in one go: rounds cost a re-run, so a plugin
  ## walking a type graph should batch each level rather than ask one at a time.
  ## Asking again for something already provided is a compile-time error, which
  ## is what keeps the exchange finite.
  ##
  ## .. code-block:: nim
  ##   var missing: seq[SymId] = @[]
  ##   collectUnknownSyms(defs, arg, missing)
  ##   if missing.len > 0:
  ##     return needTypes(missing)
  result = createTree()
  result.withTree NeedtypesU, NoLineInfo:
    for s in syms:
      result.addSymUse s

proc needTypes*(s: SymId): NifBuilder =
  ## Single-symbol overload of `needTypes`.
  needTypes([s])

proc deferExpansion*(): NifBuilder =
  ## Return this as a template plugin's *entire* output to say: "I cannot answer
  ## while the arguments still contain type variables — ask me again once they
  ## are concrete."
  ##
  ## The compiler then leaves the sem-checked call in place instead of replacing
  ## it with an expansion. Generic instantiation substitutes into that call and
  ## re-checks it, which runs the plugin again with the instantiated types. It is
  ## an error to defer when no argument contains a generic parameter — that
  ## request could never be satisfied.
  ##
  ## .. code-block:: nim
  ##   if mentionsTypevar(arg):
  ##     return deferExpansion()
  result = createTree()
  result.withTree DeferexpansionU, NoLineInfo:
    discard

proc errorTree*(msg: string): NifBuilder =
  ## Builds a compiler error tree with no original expression attached.
  buildErrorTree(NoLineInfo, msg)

proc errorTree*(msg: string; info: LineInfo): NifBuilder =
  ## Builds a compiler error tree at `info` with no original expression attached.
  buildErrorTree(info, msg)

proc errorTree*(msg: string; at: NifCursor): NifBuilder =
  ## Builds a compiler error tree reported at `at`, attaching `at`.
  if at.hasMore:
    buildErrorTree(at.info, msg, at)
  else:
    buildErrorTree(at.info, msg)

proc errorTree*(msg: string; at, orig: NifCursor): NifBuilder =
  ## Builds a compiler error tree reported at `at`, attaching `orig`.
  if orig.hasMore:
    buildErrorTree(at.info, msg, orig)
  else:
    buildErrorTree(at.info, msg)

proc parseNifBuffer(text: string): nifcore.TokenBuf =
  # Internal helper used by `bindSymHelper` to parse a NIF source fragment
  # (e.g. `name.0.suffix` or `(cchoice s1 s2 …)`).
  result = parseFromBuffer(text, "", sharedPool = pluginPool,
                           sharedTags = pluginTags)

type
  BindSymRule* = enum ## Controls call-site lookup for `bindSym`.
    brClosed     ## Default: candidates fixed at the plugin's def-site;
                 ## sem at the call site won't add further overloads.
    brOpen       ## Open: sem at the call site augments the choice with
                 ## call-site visible overloads (full Nim-style mixin).
    brForceOpen  ## Always emit a sym-choice subtree, even with one match,
                 ## so call-site sem still augments the candidate set.

proc bindSymHelper*(t: var NifBuilder; nifText: string) =
  ## Runtime helper: parse `nifText` (a NIF source fragment) and append the
  ## resulting tokens to `t`. Called by `bindSym`'s sem rewrite — not intended
  ## for direct use.
  t.addTree(parseNifBuffer(nifText))

proc bindSym*(t: var NifBuilder; name: string;
              rule: BindSymRule = brClosed) {.magic: BindSymName.}
  ## Hygienic symbol reference for nimony-compiled plugins.
  ##
  ## At plugin sem time, `name` is resolved in the plugin module's *definition*
  ## scope and the call is rewritten to `bindSymHelper(t, "<NIF text>")` where
  ## the NIF text is either a single fully-qualified symbol (one match) or a
  ## `(cchoice …)` / `(ochoice …)` sym-choice subtree (multiple matches).
  ## At plugin runtime the helper appends those tokens to `t`.
  ##
  ## Single match emits one Symbol atom; multiple matches emit a `(cchoice …)`
  ## (closed) or `(ochoice …)` (open) subtree. `brForceOpen` always wraps in
  ## an `(ochoice …)`, even with one match, so call-site sem can still
  ## augment the candidate set.
  ##
  ## Because the symbol is resolved against the *plugin module's* scope, the
  ## emitted reference bypasses caller-site lookups and survives shadowing in
  ## the user's module.
  ##
  ## `name` must be a string literal — sem rejects non-literal arguments.

proc addEmptyNode*(t: var NifBuilder; info: LineInfo = NoLineInfo) {.nifEmits: "Dot".} =
  ## Appends a single empty placeholder node (`.`) to `t`.
  t.addDotToken()
  appendInfo(t, info)

proc addEmptyNode2*(t: var NifBuilder; info: LineInfo = NoLineInfo) =
  ## Appends two empty placeholder nodes (`. .`) to `t`.
  t.addEmptyNode(info)
  t.addEmptyNode(info)

proc addEmptyNode3*(t: var NifBuilder; info: LineInfo = NoLineInfo) =
  ## Appends three empty placeholder nodes (`. . .`) to `t`.
  t.addEmptyNode2(info)
  t.addEmptyNode(info)

proc addEmptyNode4*(t: var NifBuilder; info: LineInfo = NoLineInfo) =
  ## Appends four empty placeholder nodes (`. . . .`) to `t`.
  t.addEmptyNode2(info)
  t.addEmptyNode2(info)

func firstChild*(n: NifCursor): NifCursor {.inline.} =
  ## Returns a cursor positioned at the first child of `n`. `n` must be at
  ## a `TagLit`. The returned cursor's bounded `rem` is set to the sub-scope's
  ## body count so it can be used both for read-only `~` / `takeTree`
  ## extraction *and* for bounded iteration (`while c.hasMore: …`). `n`
  ## itself is unchanged.
  result = nifcore.childCursor(n)

iterator children*(n: NifCursor): NifCursor {.sideEffect.} =
  ## Yields a cursor at each child of the compound node `n`, in order. Yields
  ## nothing for an atom. `n` itself is unchanged.
  if n.kind == TagLit:
    var c = firstChild(n)
    while c.hasMore:
      yield c
      skip c

# ── Typed views of declarations ──────────────────────────────────────────
# A declaration is read by name instead of by child position: `asRoutine(n)`
# returns an object whose fields are cursors at the named parts, so the slot
# numbers live here and nowhere else. The objects and their fields follow
# `decls.nim`, which does the same inside the compiler. A view holds copies of
# cursors; the node it was made from does not move.

func slot(n: NifCursor; i: int): NifCursor =
  ## Cursor at child `i` of the compound node `n`.
  assert n.kind == TagLit, "a typed view needs a compound node"
  result = firstChild(n)
  var k = 0
  while k < i:
    skip result
    inc k

type
  Local* = object
    ## `(let name export pragmas type value)`. The same layout is used by `var`,
    ## `const`, `param`, `fld` and the other local-like declarations.
    name*, exported*, pragmas*, typ*, val*: NifCursor

  Routine* = object
    ## `(proc name export pattern typevars params rettype pragmas effects body)`.
    ## The same layout is used by `func`, `iterator`, `template` and the other
    ## routines. Walk the parameters with `for p in r.params.children` and read
    ## each one with `asLocal`.
    name*, exported*, pattern*, typevars*, params*, retType*,
      pragmas*, effects*, body*: NifCursor

  TypeDecl* = object
    ## `(type name export typevars pragmas body)`.
    name*, exported*, typevars*, pragmas*, body*: NifCursor

  ObjectDecl* = object
    ## `(object parent field*)`. `body` is the `object` node itself, so that
    ## `fields` can walk it.
    parentType*, body*: NifCursor

  ForStmt* = object
    ## `(for iter vars body)`.
    iter*, vars*, body*: NifCursor

type
  Call* = object
    ## A `(call fn arg*)` expression or statement; walk its arguments with `args`
    fn*: NifCursor
    node: NifCursor

  Dot* = object
    ## The object and field of `(dot object field depth? access?)`
    ## Optional inheritance and access metadata remain in the original tree
    obj*, field*: NifCursor

proc asCall*(c: NifCursor): Call =
  ## Read a `call` node without advancing it; other call-like tags are not accepted
  assert c.exprKind == CallX, "asCall needs a call node"
  Call(fn: slot(c, 0), node: c)

iterator args*(call: Call): NifCursor {.sideEffect.} =
  ## Yield the arguments in order, including none for a zero-argument call
  var c = firstChild(call.node)
  skip c
  while c.hasMore:
    yield c
    skip c

proc asDot*(c: NifCursor): Dot =
  ## Read field selection without advancing it; `ddot` is a different construct
  assert c.exprKind == DotX, "asDot needs a dot node"
  Dot(obj: slot(c, 0), field: slot(c, 1))

type
  BinaryOp* = object
    ## A typed built-in `(op type operand1 operand2)`; excludes call-like and boolean nodes
    typ*, operand1*, operand2*: NifCursor

  Conversion* = object
    ## The target type and operand of `conv`, `hconv`, or `dconv`
    typ*, operand*: NifCursor

  IfStmt* = object
    ## An `if` statement; read its ordered arms with `branches`
    node: NifCursor

  IfBranch* = object
    ## A conditional arm or the final else arm; `cond` is exhausted for else
    isElse*: bool
    cond*, body*: NifCursor

  WhileStmt* = object
    ## The condition and body of `(while condition body)`
    cond*, body*: NifCursor

proc asBinaryOp*(c: NifCursor): BinaryOp =
  ## Read only built-ins whose grammar is exactly `(op type operand1 operand2)`
  assert c.exprKind in {AddX, SubX, MulX, DivX, ModX, ShrX, ShlX, AshrX,
    BitandX, BitorX, BitxorX, EqX, NeqX, LeX, LtX},
    "asBinaryOp needs a typed binary built-in"
  BinaryOp(typ: slot(c, 0), operand1: slot(c, 1), operand2: slot(c, 2))

proc asConversion*(c: NifCursor): Conversion =
  ## Read a value conversion; `cast` and procedure calls are separate constructs
  assert c.exprKind in {ConvX, HconvX, DconvX},
    "asConversion needs conv, hconv or dconv"
  Conversion(typ: slot(c, 0), operand: slot(c, 1))

proc asIfStmt*(c: NifCursor): IfStmt =
  ## Read an `if` statement without advancing the input cursor
  assert c.stmtKind == IfS, "asIfStmt needs an if statement"
  IfStmt(node: c)

iterator branches*(statement: IfStmt): IfBranch {.sideEffect.} =
  ## Yield conditional arms and optional else in source order, without moving input
  for arm in statement.node.children:
    case arm.otherKind
    of ElifU:
      yield IfBranch(isElse: false, cond: slot(arm, 0), body: slot(arm, 1))
    of ElseU:
      yield IfBranch(isElse: true, cond: default(NifCursor), body: slot(arm, 0))
    else:
      assert false, "an if statement needs elif or else arms"

proc asWhileStmt*(c: NifCursor): WhileStmt =
  ## Read a while statement without advancing the input cursor
  assert c.stmtKind == WhileS, "asWhileStmt needs a while statement"
  WhileStmt(cond: slot(c, 0), body: slot(c, 1))

func asLocal*(c: NifCursor): Local =
  ## The named parts of a `let`, `var`, `const`, `param` or `fld` node.
  Local(name: slot(c, 0), exported: slot(c, 1), pragmas: slot(c, 2),
        typ: slot(c, 3), val: slot(c, 4))

func asRoutine*(c: NifCursor): Routine =
  ## The named parts of a `proc`, `func`, `iterator`, `template`, ... node.
  Routine(name: slot(c, 0), exported: slot(c, 1), pattern: slot(c, 2),
          typevars: slot(c, 3), params: slot(c, 4), retType: slot(c, 5),
          pragmas: slot(c, 6), effects: slot(c, 7), body: slot(c, 8))

proc isGeneric*(r: Routine): bool =
  ## True if the routine has generic parameters.
  r.typevars.otherKind == TypevarsU

func asTypeDecl*(c: NifCursor): TypeDecl =
  ## The named parts of a `type` node.
  TypeDecl(name: slot(c, 0), exported: slot(c, 1), typevars: slot(c, 2),
           pragmas: slot(c, 3), body: slot(c, 4))

proc isGeneric*(t: TypeDecl): bool =
  ## True if the type has generic parameters.
  t.typevars.otherKind == TypevarsU

proc asObjectDecl*(c: NifCursor): ObjectDecl =
  ## The named parts of an `object` type node.
  assert c.typeKind == ObjectT, "asObjectDecl needs an object type"
  ObjectDecl(parentType: slot(c, 0), body: c)

iterator fields*(o: ObjectDecl): Local {.sideEffect.} =
  ## Yields the fields declared directly in the object. Fields inside a `case`
  ## or `when` part are not yielded.
  var first = true
  for f in o.body.children:
    if first:
      first = false                     # the parent type
    elif f.otherKind in {FldU, GfldU}:
      yield asLocal(f)

proc asForStmt*(c: NifCursor): ForStmt =
  ## The named parts of a `for` statement.
  assert c.stmtKind == ForS, "asForStmt needs a for statement"
  ForStmt(iter: slot(c, 0), vars: slot(c, 1), body: slot(c, 2))

proc findDecl*(defs: NifCursor; s: SymId): NifCursor =
  ## Finds the `(type …)` or `(typevar …)` declaration for `s` in `defs`.
  ## Returns an exhausted cursor when there is no such declaration.
  result = default(NifCursor)
  if defs.stmtKind != StmtsS:
    return
  for n in defs.children:
    if n.kind == TagLit and
        (n.stmtKind == TypeS or n.otherKind in {TypevarU, StaticTypevarU}):
      if firstChild(n).symId == s:
        return n

proc findTypeDecl*(defs: NifCursor; s: SymId): NifCursor =
  ## Like `findDecl`, but only accepts `(type …)` declarations.
  result = findDecl(defs, s)
  if result.hasMore and result.stmtKind != TypeS:
    result = default(NifCursor)

proc isTypevarDecl*(decl: NifCursor): bool {.inline.} =
  ## Whether `decl` is a `(typevar …)` or `(statictypevar …)` declaration.
  decl.hasMore and decl.otherKind in {TypevarU, StaticTypevarU}

# ── Traversal templates ──────────────────────────────────────────────────
# Pure traversal helpers for reading/analyzing a tree without producing output.

template linearScan*(n: var NifCursor; body: untyped) =
  {.nifWrap.}
  ## Deep-scans all `TagLit` nodes in the subtree rooted at `n`.
  ## Inside `body`, `n` is positioned at each `TagLit` node in turn.
  ## `body` must **not** advance `n` — the template handles traversal.
  ##
  ## .. code-block:: nim
  ##   n.linearScan:
  ##     if n.stmtKind == IfS:
  ##       foundIf = true
  let outerCursor = n
  if n.hasMore and n.kind == TagLit:
    var scan = firstChild(n)
    while scan.hasMore:
      if scan.kind == TagLit:
        n = scan
        body
      scan.inc()
    n = outerCursor
    n.skip()

proc eqIdent*(n: NifCursor; name: string): bool =
  ## Returns true when `n` matches `name` exactly.
  case n.kind
  of Ident:
    result = n.identText == name
  of Symbol, SymbolDef:
    result = n.symText == name
  else:
    result = false

# ── Replacer API ──────────────────────────────────────────────────────────
# The Replacer bundles a NifBuilder (output) and NifCursor (input) into a
# single object with balanced operations for tree transformations.

type
  ChildKind* = enum ## Category asserted by `keep`, `drop`, and `replace`.
    Any       ## matches any token or subtree
    Expr      ## value expression (TagLit with expr tag, or Symbol/literal)
    Type      ## type expression (TagLit with type tag, or DotToken for void)
    Stmt      ## statement (TagLit with stmt tag)
    Def       ## SymbolDef
    Sym       ## Symbol use
    Dot       ## DotToken (empty placeholder)
    Lit       ## literal (IntLit, UIntLit, FloatLit, StrLit, CharLit)
    Nested    ## nested substructure (params, pragmas, etc.)

  Replacer* = object ## Input/output state for balanced NIF transformations.
    dest*: NifBuilder   ## Output builder — public for direct emit-only access.
    src: NifCursor      ## Input cursor — use getCursor/setCursor for raw access.

func isAtom*(t: Replacer): bool {.inline.} =
  ## True when the cursor is at a leaf token (not TagLit). Atoms cannot be
  ## entered with `keepTag`.
  t.src.kind != TagLit

# Delegated cursor accessors:
func kind*(t: Replacer): NifKind {.inline.} =
  ## Returns the source cursor's raw NIF kind.
  t.src.kind

func info*(t: Replacer): LineInfo {.inline.} =
  ## Returns the source cursor's location.
  t.src.info

proc stmtKind*(t: Replacer): NimonyStmt {.inline.} =
  ## Returns the source cursor's statement kind.
  t.src.stmtKind

proc exprKind*(t: Replacer): NimonyExpr {.inline.} =
  ## Returns the source cursor's expression kind.
  t.src.exprKind

proc typeKind*(t: Replacer): NimonyType {.inline.} =
  ## Returns the source cursor's type kind.
  t.src.typeKind

proc otherKind*(t: Replacer): NimonyOther {.inline.} =
  ## Returns the source cursor's substructure kind.
  t.src.otherKind

proc pragmaKind*(t: Replacer): NimonyPragma {.inline.} =
  ## Returns the source cursor's pragma kind.
  t.src.pragmaKind

proc symId*(t: Replacer): SymId {.inline.} =
  ## Returns the source cursor's symbol handle.
  t.src.symId

proc symText*(t: Replacer): string {.inline.} =
  ## Returns the source cursor's symbol text.
  t.src.symText

proc identText*(t: Replacer): string {.inline.} =
  ## Returns the source cursor's identifier text.
  t.src.identText

proc stringValue*(t: Replacer): string {.inline.} =
  ## Returns the source cursor's string literal.
  t.src.stringValue

func charLit*(t: Replacer): char {.inline.} =
  ## Returns the source cursor's character literal.
  t.src.charLit

func intValue*(t: Replacer): BiggestInt {.inline.} =
  ## Returns the source cursor's signed integer literal.
  t.src.intValue

func uintValue*(t: Replacer): BiggestUInt {.inline.} =
  ## Returns the source cursor's unsigned integer literal.
  t.src.uintValue

func floatValue*(t: Replacer): BiggestFloat {.inline.} =
  ## Returns the source cursor's floating-point literal.
  t.src.floatValue

func tagId*(t: Replacer): TagId {.inline.} =
  ## Returns the source cursor's raw tag handle.
  t.src.tagId

proc tagText*(t: Replacer): string {.inline.} =
  ## Returns the source cursor's textual tag.
  t.src.tagText

func tag*(t: Replacer): TagId {.inline.} =
  ## Returns the source cursor's tag or the error tag for an atom.
  t.src.tag

proc eqIdent*(t: Replacer; name: string): bool {.inline.} =
  ## Returns whether the source cursor names `name`.
  t.src.eqIdent(name)

# ── Kind checking ─────────────────────────────────────────────────────────

proc matchesChildKind(n: NifCursor; k: ChildKind): bool =
  case k
  of Any: true
  of Expr:
    case n.kind
    of TagLit: n.exprKind != NoExpr
    of Symbol, Ident, IntLit, UIntLit, FloatLit, StrLit, CharLit: true
    else: false
  of Type:
    n.kind == DotToken or (n.kind == TagLit and n.typeKind != NoType)
  of Stmt:
    n.kind == TagLit and n.stmtKind != NoStmt
  of Def:
    n.kind == SymbolDef
  of Sym:
    n.kind in {Symbol, Ident}
  of Dot:
    n.kind == DotToken
  of Lit:
    n.kind in {IntLit, UIntLit, FloatLit, StrLit, CharLit}
  of Nested:
    n.kind == TagLit and n.exprKind == NoExpr and n.stmtKind == NoStmt and
        n.typeKind == NoType

proc assertChild(n: NifCursor; k: ChildKind) {.inline.} =
  assert matchesChildKind(n, k),
    "expected " & $k & " but got kind=" & $n.kind

proc assertTag(n: NifCursor; expected: NimonyStmt) {.inline.} =
  assert n.stmtKind == expected,
    "expected " & $expected & " but got " & $n.stmtKind

proc assertTag(n: NifCursor; expected: NimonyExpr) {.inline.} =
  assert n.exprKind == expected,
    "expected " & $expected & " but got " & $n.exprKind

proc assertTag(n: NifCursor; expected: NimonyType) {.inline.} =
  assert n.typeKind == expected,
    "expected " & $expected & " but got " & $n.typeKind

proc assertTag(n: NifCursor; expected: NimonyPragma) {.inline.} =
  assert n.pragmaKind == expected,
    "expected " & $expected & " but got " & $n.pragmaKind

proc assertTag(n: NifCursor; expected: NimonyOther) {.inline.} =
  assert n.otherKind == expected,
    "expected " & $expected & " but got " & $n.otherKind

# ── Core operations ───────────────────────────────────────────────────────

proc keep*(t: var Replacer; expected: ChildKind) {.nifBalanced.} =
  ## Copy one child verbatim from input to output.
  assertChild(t.src, expected)
  t.dest.takeTree(t.src)

proc keep*(t: var Replacer; expected: NimonyStmt) {.nifBalanced.} =
  ## Copy one child, asserting a specific statement tag.
  assertTag(t.src, expected)
  t.dest.takeTree(t.src)

proc keep*(t: var Replacer; expected: NimonyExpr) {.nifBalanced.} =
  ## Copy one child, asserting a specific expression tag.
  assertTag(t.src, expected)
  t.dest.takeTree(t.src)

proc keep*(t: var Replacer; expected: NimonyType) {.nifBalanced.} =
  ## Copy one child, asserting a specific type tag.
  assertTag(t.src, expected)
  t.dest.takeTree(t.src)

proc keep*(t: var Replacer; expected: NimonyPragma) {.nifBalanced.} =
  ## Copy one child, asserting a specific pragma tag.
  assertTag(t.src, expected)
  t.dest.takeTree(t.src)

proc keep*(t: var Replacer; expected: NimonyOther) {.nifBalanced.} =
  ## Copy one child, asserting a specific substructure tag.
  assertTag(t.src, expected)
  t.dest.takeTree(t.src)

proc drop*(t: var Replacer; expected: ChildKind) {.nifReads.} =
  ## Skip one child from input without emitting.
  assertChild(t.src, expected)
  t.src.skip()

proc drop*(t: var Replacer; expected: NimonyStmt) {.nifReads.} =
  ## Skip one child, asserting a specific statement tag.
  assertTag(t.src, expected)
  t.src.skip()

proc drop*(t: var Replacer; expected: NimonyExpr) {.nifReads.} =
  ## Skip one child, asserting a specific expression tag.
  assertTag(t.src, expected)
  t.src.skip()

proc drop*(t: var Replacer; expected: NimonyType) {.nifReads.} =
  ## Skip one child, asserting a specific type tag.
  assertTag(t.src, expected)
  t.src.skip()

proc drop*(t: var Replacer; expected: NimonyPragma) {.nifReads.} =
  ## Skip one child, asserting a specific pragma tag.
  assertTag(t.src, expected)
  t.src.skip()

proc drop*(t: var Replacer; expected: NimonyOther) {.nifReads.} =
  ## Skip one child, asserting a specific substructure tag.
  assertTag(t.src, expected)
  t.src.skip()

proc replace*(t: var Replacer; expected: ChildKind; replacement: NifCursor) {.nifBalanced.} =
  ## Skip one child from input, emit replacement cursor tree instead.
  assertChild(t.src, expected)
  t.src.skip()
  t.dest.addSubtree(replacement)

proc replace*(t: var Replacer; expected: ChildKind;
              replacement: NifBuilder) {.nifBalanced.} =
  ## Skip one child from input, emit replacement builder tree instead.
  assertChild(t.src, expected)
  t.src.skip()
  t.dest.addTree(replacement)

proc replace*(t: var Replacer; expected: NimonyStmt; replacement: NifCursor) {.nifBalanced.} =
  ## Skip one child, asserting a specific statement tag, emit replacement.
  assertTag(t.src, expected)
  t.src.skip()
  t.dest.addSubtree(replacement)

proc replace*(t: var Replacer; expected: NimonyStmt;
              replacement: NifBuilder) {.nifBalanced.} =
  ## Skip one child, asserting a specific statement tag, emit replacement.
  assertTag(t.src, expected)
  t.src.skip()
  t.dest.addTree(replacement)

proc replace*(t: var Replacer; expected: NimonyExpr; replacement: NifCursor) {.nifBalanced.} =
  ## Skip one child, asserting a specific expression tag, emit replacement.
  assertTag(t.src, expected)
  t.src.skip()
  t.dest.addSubtree(replacement)

proc replace*(t: var Replacer; expected: NimonyExpr;
              replacement: NifBuilder) {.nifBalanced.} =
  ## Skip one child, asserting a specific expression tag, emit replacement.
  assertTag(t.src, expected)
  t.src.skip()
  t.dest.addTree(replacement)

proc replace*(t: var Replacer; expected: NimonyType; replacement: NifCursor) {.nifBalanced.} =
  ## Skip one child, asserting a specific type tag, emit replacement.
  assertTag(t.src, expected)
  t.src.skip()
  t.dest.addSubtree(replacement)

proc replace*(t: var Replacer; expected: NimonyType;
              replacement: NifBuilder) {.nifBalanced.} =
  ## Skip one child, asserting a specific type tag, emit replacement.
  assertTag(t.src, expected)
  t.src.skip()
  t.dest.addTree(replacement)

template keepTag*(t: var Replacer; body: untyped) =
  {.nifWrap.}
  ## Copy the opening tag from input to output, run `body` for children,
  ## close the output node and advance past the input subtree.
  assert t.src.kind == TagLit, "keepTag requires cursor at TagLit"
  t.dest.copyInto(t.src):
    body

template loopKeepTag*(t: var Replacer; body: untyped) =
  ## Copy the opening tag, iterate all children, close the node.
  ## The body must advance the cursor on every iteration.
  keepTag t:
    while t.src.hasMore:
      body

template replaceHead*(t: var Replacer;
                      tag: NimonyType|NimonyExpr|NimonyStmt|NimonyOther|NimonyPragma;
                      info: LineInfo; body: untyped) =
  {.nifWrap.}
  ## Like `keepTag` but emits a new tag instead of copying the input's tag.
  ## Enters the input tree via `into`, runs `body`
  ## (which must consume the children), then closes both input and output
  ## scopes.
  assert t.src.kind == TagLit, "replaceHead requires cursor at TagLit"
  t.dest.withTree(tag, info):
    let inputScope = enterPluginScope(t.src)
    body
    leavePluginScope(t.src, inputScope)

# ── Cursor access for analysis ────────────────────────────────────────────

func getCursor*(t: Replacer): NifCursor {.inline.} =
  ## Returns a copy of the current cursor position for independent analysis
  ## or for later use as a `replace` argument.
  t.src

func setCursor*(t: var Replacer; c: NifCursor) {.inline.} =
  ## Restores the cursor to a previously saved position.
  t.src = c

template peek*(t: var Replacer; body: untyped) =
  ## Saves the cursor, runs `body` (which may advance for read-ahead
  ## analysis), then restores the cursor.
  ## Inside `body`, use `getCursor(t)` to obtain a `NifCursor` for
  ## analysis procs. Prefer extracting analysis into a separate proc
  ## that takes `NifCursor` rather than manipulating the Replacer directly.
  let savedCursor = t.src
  body
  t.src = savedCursor

# ── Entry points ──────────────────────────────────────────────────────────

proc loadPluginTree(filename: string): NifBuilder =
  var hint = ""
  if isBifFile(filename):
    # Binary input behind an unchanged `.nif` name. `bif.load` mints fresh
    # pools (the bif invariant), but every kind query above dispatches on
    # `pluginTags` *identity*, so the content must be re-interned into the
    # plugin world — `addSubtree` re-interns tags, literals and line-info
    # filenames across pools. The text format's `.unusedname` directive
    # arrives as a leading `(unusedname X)` tree; peel it off here.
    var m = bif.load(filename)
    var c = beginRead(m.buf)
    if c.hasMore and c.kind == TagLit and
        m.buf.tags.tagName(c.cursorTagId) == UnusedNameTag:
      c.into:
        while c.hasMore:
          if c.kind == Symbol:
            hint = c.symName
          skip c
    result = createTree()
    while c.hasMore:
      result.addSubtree(c)
      skip c
    c.endRead()
  else:
    result = parseFromFile(
      filename, hint, sharedPool = pluginPool, sharedTags = pluginTags,
      denseLineInfo = true)
  if hint.len > 0:
    var hintBase = ""
    var hintNumber = 0
    let isLocal = splitLocalSymName(hint, hintBase, hintNumber)
    assert isLocal, "plugin .unusedname must be a local symbol"
    if unusedNameBase.len == 0:
      unusedNameBase = hintBase
      nextUnusedName = hintNumber
    else:
      assert unusedNameBase == hintBase,
        "plugin inputs must use the same .unusedname base"
      if nextUnusedName < hintNumber:
        nextUnusedName = hintNumber

proc writePluginTree(tree: var NifBuilder; filename: string) =
  # Binary bif behind the `.out.nif` name (the compiler sniffs the header;
  # decode with `niftools bif2nif` for debugging). The copy into a private
  # pool keeps the file compact — `tree` shares the big plugin pools, and
  # `store` writes a buffer's pools whole. The gensym hint travels as the
  # leading `(unusedname X)` tree, exactly as on the input side.
  var buf = createTokenBuf(tree.len + 4)
  if unusedNameBase.len > 0:
    buf.openTag(buf.tags.registerTag(UnusedNameTag))
    nifcore.addSymUse(buf, unusedNameBase & "." & $nextUnusedName)
    buf.closeTag()
  if fileDependencies.len > 0:
    # `(dependency …)`: the second sidecar tree, peeled off by `semos.runPlugin`
    # like the gensym hint above.
    buf.openTag(buf.tags.registerTag(DependencyTag))
    for d in fileDependencies:
      nifcore.addStrLit(buf, d)
    buf.closeTag()
  if tree.len > 0:
    var c = beginRead(tree)
    while c.hasMore:
      buf.addSubtree(c)
      skip c
    c.endRead()
  bif.store(buf, filename)

proc loadReplacer*(inputFile = paramStr(1)): Replacer =
  ## Loads the input NIF file and returns a `Replacer` ready for
  ## transformation. The cursor is positioned at the root of the input tree.
  var tree = loadPluginTree(inputFile)
  result = Replacer(dest: createTree(), src: snapshot(tree))

proc saveReplacer*(t: var Replacer; filename = paramStr(2)) =
  ## Writes the Replacer's output to `filename` (default: `paramStr(2)`).
  writePluginTree(t.dest, filename)

# ── Plugin input helpers ───────────────────────────────────────────────────

proc loadPluginInput*(filename = paramStr(1)): NifCursor =
  ## Loads a NIF file and returns a root `NifCursor` for reading it.
  ##
  ## For type plugins, use `loadTypeDefinitions()` to read the second input
  ## file (`paramStr(3)`) that carries the triggering type definitions.
  var tree = loadPluginTree(filename)
  result = snapshot(tree)

proc loadTypeDefinitions*(): NifCursor =
  ## Loads the second input file (`paramStr(3)`). Two kinds of plugin get one:
  ##
  ## - **Type plugins**: the definitions that triggered the plugin, shaped
  ##   `(stmts <type-sym1> <type-sym2> ...)` — bare symbols.
  ## - **Template plugins**: the declarations the plugin has asked for with
  ##   `needTypes`, shaped
  ##   `(stmts (type :Sym <export> <typevars> <pragmas> <body>)*)`, with
  ##   `(typevar :T …)` entries for symbols that turned out to be type
  ##   variables. Empty on the first round — a plugin that never calls
  ##   `needTypes` never gets anything, and pays nothing.
  ##
  ##   A generic instance's `<typevars>` slot holds `(at <head> <args>...)`,
  ##   which is where `genericHead` and `genericParams` come from.
  ##   See `lib/std/deps/typetraits.nim`.
  loadPluginInput(paramStr(3))

# ── Other modules ────────────────────────────────────────────────────────

type
  ForeignModule* = object
    ## The semchecked tree of one module, as `loadForeignModule` found it.
    path: string
    root: NifCursor

func symModule*(s: SymId): string =
  ## The module suffix of a global symbol: `"logIt.0.modxyz"` gives
  ## `"modxyz"`. A local symbol has none and gives `""`.
  extractModule(symText(s))

proc loadForeignModule*(suffix: string): ForeignModule =
  ## Loads the semchecked tree of the module named by `suffix` and records the
  ## file as a dependency of this plugin run (see `dependsOn`), so that the
  ## module is semchecked again and the plugin rerun when that module changes.
  ## Only this one module is read, never the modules it imports.
  ##
  ## The file is looked for in the nimcache of the build that runs the plugin,
  ## which is the directory of the plugin's input file. A module of the
  ## standard library lives in the stdlib cache instead and is *not found*, and
  ## neither is a module this build has not semchecked: `found` is false and
  ## nothing is recorded (a file left in the nimcache by an earlier build is
  ## read, though). A plugin has to treat that as "cannot tell", not as
  ## "has no such declaration".
  result = ForeignModule(path: "", root: default(NifCursor))
  if suffix.len == 0 or paramCount() < 1: return
  for ch in suffix:
    # a suffix names a file next to the input: it must not walk out of the directory
    if ch notin {'a'..'z', 'A'..'Z', '0'..'9', '_'}: return
  let path = parentDir(paramStr(1)) / (suffix & ".s.nif")
  if not fileExists(path): return
  dependsOn path
  result.path = path
  result.root = loadPluginInput(path)

proc loadForeignModule*(s: SymId): ForeignModule =
  ## Loads the module that defines the global symbol `s`; see the overload
  ## taking a module suffix.
  loadForeignModule(symModule(s))

func found*(m: ForeignModule): bool {.inline.} =
  ## Whether `loadForeignModule` found the module.
  m.path.len > 0

func path*(m: ForeignModule): string {.inline.} =
  ## The file the module was read from, or `""` when it was not found.
  m.path

proc findRoutine*(m: ForeignModule; s: SymId): NifCursor =
  ## Finds the declaration of the routine `s` (a `proc`, `func`, `iterator`,
  ## `converter`, `method`, `macro` or `template`) among the top-level
  ## declarations of `m`. Its body is included. Returns an exhausted cursor when
  ## there is no such declaration, or when `m` was not found.
  result = default(NifCursor)
  if not m.found or m.root.stmtKind != StmtsS: return
  for n in m.root.children:
    if n.kind == TagLit and
        n.stmtKind in {ProcS, FuncS, IteratorS, ConverterS, MethodS, MacroS, TemplateS}:
      if firstChild(n).symId == s:
        return n

proc findDecl*(m: ForeignModule; s: SymId): NifCursor =
  ## Like `findDecl(defs, s)` for the top-level declarations of `m`.
  result = default(NifCursor)
  if m.found:
    result = findDecl(m.root, s)

proc pluginName*(n: NifCursor): string =
  ## Returns the name of the symbol that triggered this plugin run.
  ##
  ## Template-plugin input has the shape `(stmts <name> <args...>)`.
  ## For-loop-plugin input has the shape
  ## `(forcall <name> (callargs ...) (unpackflat ...) <body>)`.
  ## In both cases the compiler prepends the invoked symbol's name as a bare
  ## identifier so that a single shared plugin can dispatch.
  ##
  ## Returns `""` when the input does not carry a leading identifier
  ## (e.g. for module or type plugins).
  var n = n
  if n.stmtKind == StmtsS or n.otherKind == ForcallU:
    n = firstChild(n)
  result = if n.kind == Ident: n.identText else: ""

proc callArgs*(n: NifCursor): NifCursor =
  ## Returns a cursor at the first call-site argument of a template-plugin
  ## input `(stmts <name> <arg1> <arg2> ...)`. Skips the `(stmts` wrapper
  ## and the leading name. Use `result.hasMore` to iterate.
  ##
  ## For for-loop plugins, use `forLoopCallArgs` instead.
  result = n
  if result.stmtKind == StmtsS:
    result = firstChild(result)
    skip result # advance past the name to the first real argument

proc forLoopCallArgs*(n: NifCursor): NifCursor =
  ## Returns a cursor at the `(callargs ...)` node of a for-loop plugin input.
  ## Enter it with `.into:` to iterate the call arguments:
  ##
  ## .. code-block:: nim
  ##   var c = forLoopCallArgs(n)
  ##   c.into:
  ##     while c.hasMore:
  ##       process(c)
  ##       skip c
  result = n
  if result.otherKind == ForcallU:
    result = firstChild(result) # name
    skip result                  # → (callargs ...

proc forLoopVars*(n: NifCursor): NifCursor =
  ## Returns a cursor at the loop variables of a for-loop plugin input.
  ##
  ## For-loop plugin input has the shape
  ## `(forcall <iter-name> (callargs ...) (unpackflat ...) <body>)`.
  ## The result points directly at the `(unpackflat …)` or `(unpacktup …)`
  ## subtree.
  result = n
  if result.otherKind == ForcallU:
    result = firstChild(result) # name
    skip result                  # (callargs ...)
    skip result                  # → (unpackflat ...) or (unpacktup ...)
  # result is now at the loop vars node, or exhausted if none

proc forLoopBody*(n: NifCursor): NifCursor =
  ## Returns a cursor at the loop body of a for-loop plugin input.
  ##
  ## For-loop plugin input has the shape
  ## `(forcall <iter-name> (callargs ...) (unpackflat ...) <body>)`.
  ## This proc scans past the iter name, call args, and loop vars to reach
  ## the body subtree.
  result = n
  if result.otherKind == ForcallU:
    result = firstChild(result)
    skip result # iterator name
    skip result # call arguments
    skip result # loop variables
  # result is now at the body (or exhausted if there is none)

proc renderTree*(tree: var NifBuilder): string =
  ## Renders the complete contents of `tree` as raw NIF text for debugging.
  ## Unlike `saveTree`, this omits line info and may contain multiple
  ## top-level fragments when the tree is still under construction.
  result = nifcoreparse.toString(tree, includeLineInfo = false)

proc saveTree*(tree: sink NifBuilder; filename: string) =
  ## Writes the complete contents of a mutable `NifBuilder` to `filename`.
  ## This preserves line info because it is intended for `.nif` output.
  var output = ensureMove(tree)
  writePluginTree(output, filename)

proc saveTree*(tree: sink NifBuilder) =
  ## Writes the complete contents of a mutable `NifBuilder` to `paramStr(2)`.
  ## This preserves line info because it is intended for `.nif` output.
  ##
  ## **Re-semantacking contract**: template and for-loop plugin output is
  ## re-semantacked by the compiler — identifiers are resolved, types are
  ## checked, and calls are instantiated just like normal source. This means
  ## the output can use raw identifiers (e.g. `addIdent "echo"`). Module and
  ## type plugin output is not re-semantacked — it must already be fully
  ## semanticked NIF (resolved symbols, typed expressions) because it
  ## directly replaces the module body.
  var output = ensureMove(tree)
  writePluginTree(output, paramStr(2))

proc renderNode*(n: NifCursor): string =
  ## Renders the current token or subtree as raw NIF text for debugging.
  ## This omits line info and only covers the subtree rooted at `n`.
  if not n.hasMore:
    result = "<bug: empty>"
  else:
    result = nifcoreparse.toString(n, includeLineInfo = false)
