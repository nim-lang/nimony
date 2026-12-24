#
#           Leng tag decoding for `nifcore` cursors
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution, for
#    details about the copyright.
#

## The `nifcore` counterpart of `lengc/leng_model`: tag decoders and declaration
## readers over **nifcore** cursors (no separate ParLe/ParRi; subtrees are
## bounded by jump fields). Originally `arkham/nifcdecl` in the `nativenif`
## repo; moved here so the shoggoth Leng optimizer and arkham's code generators
## share a single source (arkham already builds against nimony's `src/lib`).
##
## It reuses the canonical, NIF-API-independent enums from `models/leng_tags`
## (`LengStmt`, `LengExpr`, `LengType`, `LengPragma`, `LengOther`, `LengSym`, …)
## whose ordinals are the master tag ordinals. To make a parsed `nifcore`
## buffer's `cursorTagId` line up with those ordinals, seed the buffer's
## `TagPool` from the same master `TagData` (just like `nifstreams` seeds its
## global pool). Then `cast[LengStmt](tagId)` works exactly as in `leng_model`
## — but over `nifcore` cursors, keeping the enums clear of any NIF-API
## coupling.

import std / assertions
import nifcore
import ".." / models / [leng_tags, callconv_tags, tags]
export leng_tags, callconv_tags

proc createLengTagPool*(): TagPool =
  ## A `nifcore` tag pool seeded so each Leng tag's `TagId` equals its master
  ## `TagEnum` ordinal. Pass to `parseFromFile`/`parseFromBuffer` as
  ## `sharedTags` so `tagEnum`/`stmtKind`/… can decode by ordinal.
  result = newTagPool()
  for e in low(TagEnum)..high(TagEnum):
    if e == InvalidTagId: continue
    let id = result.registerTag(TagData[e][0])
    assert uint32(id) == uint32(TagData[e][1]),
      "nifc tag pool misalignment for " & TagData[e][0]

template tagEnumOf*(c: Cursor): TagEnum =
  (if c.kind == TagLit: cast[TagEnum](uint32(c.cursorTagId)) else: InvalidTagId)

template tagEnum*(c: Cursor): TagEnum =
  ## `leng_model`-compatible spelling of `tagEnumOf`.
  tagEnumOf(c)

# ── tag-class decoders ──────────────────────────────────────────────────────

func stmtKind*(c: Cursor): LengStmt {.inline.} =
  let e = tagEnumOf(c)
  if rawTagIsLengStmt(e): cast[LengStmt](e) else: NoStmt

func exprKind*(c: Cursor): LengExpr {.inline.} =
  let e = tagEnumOf(c)
  if rawTagIsLengExpr(e): cast[LengExpr](e) else: NoExpr

func isPlatformTest*(c: Cursor): bool {.inline.} =
  ## `(defined "linux" "bsd")`: Leng's platform test (see leng-spec.md,
  ## "Platform facts"). An `ite` whose condition is one is collapsed by the
  ## code generator to the arm `platformTestHolds` picks.
  c.kind == TagLit and c.exprKind == DefinedC

proc platformTestHolds*(c: Cursor; facts: openArray[string]): bool =
  ## Is one of the string literals of `(defined ...)` a platform fact?
  var r = sub(c)
  while r.hasMore:
    if r.kind == StrLit:
      let s = r.strVal
      for f in facts:
        if f == s: return true
    skip r
  result = false

proc platformArm*(ite: Cursor; facts: openArray[string]; arm: var Cursor): bool =
  ## `(ite (defined "a" ...) T E|.)`: the platform facts decide the `ite`, and
  ## only `arm` (T or E; `.` for a missing else) is code. The other arm may
  ## name what does not exist on this target. False for any other `ite`.
  var x = sub(ite)
  if not isPlatformTest(x): return false
  let holds = platformTestHolds(x, facts)
  skip x                                  # the condition
  if not holds: skip x                    # then
  arm = x
  result = true

func pragmaKind*(c: Cursor): LengPragma {.inline.} =
  let e = tagEnumOf(c)
  if rawTagIsLengPragma(e): cast[LengPragma](e) else: NoPragma

func substructureKind*(c: Cursor): LengOther {.inline.} =
  let e = tagEnumOf(c)
  if rawTagIsLengOther(e): cast[LengOther](e) else: NoSub

func typeKind*(c: Cursor): LengType {.inline.} =
  if c.kind == DotToken: return VoidT       # an empty type slot reads as void
  let e = tagEnumOf(c)
  if rawTagIsLengType(e): cast[LengType](e) else: NoType

func symKind*(c: Cursor): LengSym {.inline.} =
  let e = tagEnumOf(c)
  if rawTagIsLengSym(e): cast[LengSym](e) else: NoSym

func typeQual*(c: Cursor): LengTypeQualifier {.inline.} =
  let e = tagEnumOf(c)
  if rawTagIsLengTypeQualifier(e): cast[LengTypeQualifier](e) else: NoQualifier

func callConvKind*(c: Cursor): CallConv {.inline.} =
  let e = tagEnumOf(c)
  if rawTagIsCallConv(e): cast[CallConv](e) else: NoCallConv

# Read helpers:

func elementType*(n: Cursor): Cursor {.inline.} =
  ## First child of a (single-element) type node, e.g. the `T` of `(ptr T)`.
  ## In `nifcore`, `inc` past a `TagLit` head lands on the first body token.
  result = n
  inc result

const AddrKinds* = {AddrC, HaddrC}
  ## `(addr x)` and `(haddr x)` both denote x's address and lower identically:
  ## every consumer that only needs "this is an address-of" should match on this
  ## set. They are separate tags because a consumer that cares about *why* the
  ## address was taken can then tell them apart without a second channel —
  ## `(haddr x)` is the compiler binding a location for a `var`/`out` parameter,
  ## `(addr x)` is the user turning a location into a value. Matching one tag
  ## alone is almost always a bug; matching this set says "either" out loud.

# NB: `leng_model.tracebackTypeC` is intentionally not ported — it walks
# *backwards* via `unsafeDec`, which `nifcore` has no primitive for, and no
# current consumer needs it. Add a backward primitive to `nifcore` first if a
# caller appears.

# ── declaration readers (mirror leng_model; already in into/skip/hasMore idiom)

type
  TypeDecl* = object
    name*, pragmas*, body*: Cursor

func asTypeDeclImpl(n: var Cursor): TypeDecl =
  ## Reads child positions; advances `n` past the (type) scope close.
  assert n.stmtKind == TypeS
  n.into:
    result = TypeDecl(name: n)
    skip n
    result.pragmas = n
    skip n
    result.body = n
    skip n  # consume body so the into-epilogue closes the scope cleanly

func asTypeDecl*(n: Cursor): TypeDecl =
  var n = n
  asTypeDeclImpl(n)  # local cursor is dropped on return

func takeTypeDecl*(n: var Cursor): TypeDecl =
  asTypeDeclImpl(n)  # advances `n` past the close

type
  FieldDecl* = object
    name*, pragmas*, typ*: Cursor

func takeFieldDecl*(n: var Cursor): FieldDecl =
  assert n.substructureKind == FldU
  n.into:
    result = FieldDecl(name: n)
    skip n
    result.pragmas = n
    skip n
    result.typ = n
    skip n

type
  UnionBranch* = object
    ranges*: Cursor  ## the `(ranges ...)` selecting this branch; `.` for `else`
    body*: Cursor    ## the branch's anonymous `(object ...)`, or `.` if it
                     ## declares no fields (`of x: nil`)

func isUnionBranch*(n: Cursor): bool {.inline.} =
  ## True if `n` is a discriminated-union branch, i.e. a case object lowered by
  ## hexer rather than the untagged `{.union.}` form. The two shapes never mix,
  ## so testing the child tag is enough - see `doc/leng-spec.md`, UnionBranch.
  n.substructureKind in {OfU, ElseU}

func takeUnionBranch*(n: var Cursor): UnionBranch =
  ## Read a `(of RANGES BODY)` / `(else BODY)` branch and advance past it.
  ## Callers that only need the fields use `result.body`; debug info also reads
  ## `result.ranges` to name the branch after its discriminant values.
  ##
  ## Start from the nil-cursor default: an `else` branch has no ranges, so
  ## without this `result.ranges` is whatever the stack held — and
  ## `cursorIsNil(branch.ranges)` is exactly how `contracts_fir` and
  ## `llvmdebug` tell the two shapes apart. `strictdefs` rejects the field
  ## write into an uninitialized `result` for that reason.
  let isOf = n.substructureKind == OfU
  result = default(UnionBranch)
  n.into:
    if isOf:
      result.ranges = n
      skip n
    result.body = n
    skip n

func asUnionBranch*(n: Cursor): UnionBranch =
  var n = n
  takeUnionBranch(n)  # local cursor is dropped on return

type
  ParamDecl* = object
    name*, pragmas*, typ*: Cursor

func takeParamDecl*(n: var Cursor): ParamDecl =
  assert n.substructureKind == ParamU
  n.into:
    result = ParamDecl(name: n)
    skip n
    result.pragmas = n
    skip n
    result.typ = n
    skip n

type
  ProcType* = object
    params*, returnType*, pragmas*: Cursor

func takeProcType*(n: var Cursor): ProcType =
  if n.typeKind == ParamsT:
    # Already inside a (proc/proctype) scope; the caller entered. Read the
    # remaining sibling cursors without entering a new scope.
    assert n.typeKind == ParamsT or n.kind == DotToken
    result = ProcType(params: n)
    skip n
    result.returnType = n
    skip n
    result.pragmas = n
    skip n
    if n.kind == DotToken:
      inc n
  else:
    assert n.stmtKind == ProcS or n.typeKind == ProctypeT
    n.into:  # enter (proc ...) / (proctype ...)
      skip n # name
      assert n.typeKind == ParamsT or n.kind == DotToken
      result = ProcType(params: n)
      skip n
      result.returnType = n
      skip n
      result.pragmas = n
      skip n
      if n.hasMore and n.kind == DotToken:
        inc n
      while n.hasMore: skip n

type
  ProcDecl* = object
    name*, params*, returnType*, pragmas*, body*: Cursor

func takeProcDecl*(n: var Cursor): ProcDecl =
  assert n.stmtKind == ProcS
  n.into:
    result = ProcDecl(name: n)
    skip n
    result.params = n
    skip n
    result.returnType = n
    skip n
    result.pragmas = n
    skip n
    result.body = n
    skip n

type
  VarDecl* = object
    name*, pragmas*, typ*, value*: Cursor

func takeVarDecl*(n: var Cursor): VarDecl =
  assert n.stmtKind in {GvarS, TvarS, VarS, ConstS}
  n.into:
    result = VarDecl(name: n)
    skip n
    result.pragmas = n
    skip n
    result.typ = n
    skip n
    result.value = n
    skip n

# ── Tag-typed intent overloads (mirrors leng_model / nimony_model) ───────────

type LengTagKind* =
  LengStmt | LengExpr | LengType | LengOther | LengPragma | LengSym

# See `nimony_model.nim`'s `tagDispatch` for the rationale: tag-class
# templates dispatch via `when expected is X` and use `==`/`$` operators that
# don't exist on the union itself, so we mark them `.untyped` under nimony so
# the body isn't typechecked at definition time.
when defined(nimony):
  {.pragma: tagDispatch, untyped.}
else:
  {.pragma: tagDispatch.}

template kindMatches(c: Cursor; expected: LengTagKind): bool {.tagDispatch.} =
  when expected is LengStmt:    c.stmtKind == expected
  elif expected is LengExpr:    c.exprKind == expected
  elif expected is LengType:    c.typeKind == expected
  elif expected is LengOther:   c.substructureKind == expected
  elif expected is LengPragma:  c.pragmaKind == expected
  elif expected is LengSym:     c.symKind == expected
  else:                         false

template skip*(c: var Cursor; expected: LengTagKind) {.tagDispatch.} =
  assert kindMatches(c, expected),
    "skip " & $expected & ": cursor at kind=" & $c.kind
  skip c

template inc*(c: var Cursor; expected: LengTagKind) {.tagDispatch.} =
  assert kindMatches(c, expected),
    "inc " & $expected & ": cursor at kind=" & $c.kind
  inc c

template into*(c: var Cursor; expected: LengTagKind; body: untyped) {.tagDispatch.} =
  assert kindMatches(c, expected),
    "into " & $expected & ": cursor at kind=" & $c.kind
  into c:
    body

template loopInto*(c: var Cursor; expected: LengTagKind; body: untyped) {.tagDispatch.} =
  assert kindMatches(c, expected),
    "loopInto " & $expected & ": cursor at kind=" & $c.kind
  loopInto c:
    body

# ── control-flow shapes ─────────────────────────────────────────────────────

func twoWayParts*(c: Cursor; cond, thenArm, elseArm: var Cursor): bool =
  ## The parts of a two-way conditional: Leng's `(ite C T E|.)`, or the legacy
  ## `(if (elif C T) [(else E)])` with a single one-statement `elif`. `elseArm` is
  ## a `DotToken` cursor or nil when there is no else-branch. False for any other
  ## shape (an `elif` chain, a multi-statement arm).
  result = false
  if c.kind != TagLit: return
  if c.stmtKind == IteS:
    var cc = sub(c)
    if not cc.hasMore: return
    cond = cc; skip cc
    if not cc.hasMore: return
    thenArm = cc; skip cc
    elseArm = (if cc.hasMore: cc else: default(Cursor))
    return true
  if c.stmtKind != IfS: return
  var cc = sub(c)
  if not cc.hasMore or cc.substructureKind != ElifU: return
  var bc = sub(cc)
  cond = bc; skip bc
  if not bc.hasMore: return
  thenArm = bc; skip bc
  if bc.hasMore: return                       # more than one statement in the arm
  skip cc
  elseArm = default(Cursor)
  if cc.hasMore:
    if cc.substructureKind != ElseU: return   # an `elif` chain
    var ec = sub(cc)
    if not ec.hasMore: return
    elseArm = ec; skip ec
    if ec.hasMore: return
    skip cc
    if cc.hasMore: return
  result = true

func hasArm*(arm: Cursor): bool {.inline.} =
  ## Is `arm` (from `twoWayParts`) a real branch, not a missing or `.` else?
  not cursorIsNil(arm) and arm.hasMore and arm.kind != DotToken

func plainLit*(n: Cursor): Cursor {.inline.} =
  ## `(suf LIT "suffix")` / `(par X)` seen through to the literal: what a
  ## typed or parenthesized literal really is. Anything else is returned as is.
  result = n
  while result.kind == TagLit and result.exprKind in {SufC, ParC}:
    result = result.childCursor

proc rootOf*(c: Cursor): SymId =
  ## The access root of an lvalue: the first `Symbol` in the subtree at `c`
  ## that is not part of a type -- `x` in `x.f[i]` -- or `SymId(0)` if there is
  ## none.
  if not c.hasMore: return SymId(0)
  case c.kind
  of Symbol:
    result = symId(c)
  of TagLit:
    result = SymId(0)
    let typed = c.exprKind in {ConvC, CastC, BaseobjC}
    var n = c
    n.into:
      if typed and n.hasMore: skip n # the type
      while n.hasMore:
        if result == SymId(0): result = rootOf(n)
        skip n
  else:
    result = SymId(0)
