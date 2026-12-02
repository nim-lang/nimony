#       Nimony
# (c) Copyright 2024 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

import std / assertions
include ".." / lib / nifprelude
import ".." / lib / [stringviews, symparser]

import ".." / models / [tags, nimony_tags, callconv_tags]
export nimony_tags, callconv_tags

when not defined(nimony):
  # `alwaysInline` is a nimony proc pragma; give host Nim the nearest thing it
  # has. (nifcore carries the same shim, but a user pragma is not re-exported.)
  {.pragma: alwaysInline, inline.}

template tagEnum*(c: Cursor): TagEnum =
  ## Safe on any cursor position: atoms and scope ends yield `InvalidTagId`
  ## (same contract as nifcdecl.tagEnumOf).
  (if c.isTagLit: cast[TagEnum](cursorTagId(c)) else: InvalidTagId)

template tagEnum*(c: NifToken): TagEnum = cast[TagEnum](tagId(c))

proc stmtKind*(c: NifToken): NimonyStmt {.inline.} =
  if c.isTagLit and rawTagIsNimonyStmt(tagEnum(c)):
    result = cast[NimonyStmt](tagEnum(c))
  else:
    result = NoStmt

proc stmtKind*(c: Cursor): NimonyStmt {.inline.} =
  # Routed through `c.kind` so a bounded cursor at its scope's end (virtual
  # ParRi under `-d:virtualParRi`) yields the none-value instead of asserting.
  if c.isTagLit:
    result = stmtKind(c.load())
  else:
    result = NoStmt

proc pragmaKind*(c: Cursor): NimonyPragma {.inline.} =
  if c.isTagLit:
    let e = tagEnum(c)
    if rawTagIsNimonyPragma(e):
      result = cast[NimonyPragma](e)
    else:
      result = NoPragma
  elif c.isIdent:
    let tagId = globalTags.registerTag(pool.strings[c.strId])
    if tagId.int >= 0 and tagId.int <= high(TagEnum).int and rawTagIsNimonyPragma(cast[TagEnum](tagId)):
      result = cast[NimonyPragma](tagId)
    else:
      result = NoPragma
  else:
    result = NoPragma

proc substructureKind*(c: NifToken): NimonyOther {.inline.} =
  if c.isTagLit and rawTagIsNimonyOther(tagEnum(c)):
    result = cast[NimonyOther](tagId(c))
  else:
    result = NoSub

proc substructureKind*(c: Cursor): NimonyOther {.inline.} =
  if c.isTagLit:
    result = substructureKind(c.load())
  else:
    result = NoSub

proc typeKind*(c: Cursor): NimonyType {.alwaysInline.} =
  ## `tagEnum` is a template that re-tests `isTagLit`, so spelling it twice
  ## cost three `isTagLit` and two `cursorTagId` where one of each does — the
  ## Leng sibling in `nifcdecl` already hoists it.
  if c.isTagLit:
    let e = cast[TagEnum](cursorTagId(c))
    result = if rawTagIsNimonyType(e): cast[NimonyType](e) else: NoType
  elif c.isDotToken:
    result = VoidT
  else:
    result = NoType

proc callConvKind*(c: Cursor): CallConv {.inline.} =
  if c.isTagLit:
    if rawTagIsCallConv(tagEnum(c)):
      result = cast[CallConv](cursorTagId(c))
    else:
      result = NoCallConv
  elif c.isIdent:
    let tagId = globalTags.registerTag(pool.strings[c.strId])
    if rawTagIsCallConv(cast[TagEnum](tagId)):
      result = cast[CallConv](tagId)
    else:
      result = NoCallConv
  else:
    result = NoCallConv

proc exprKind*(c: NifToken): NimonyExpr {.inline.} =
  if c.isTagLit:
    if rawTagIsNimonyExpr(tagEnum(c)):
      result = cast[NimonyExpr](tagEnum(c))
    else:
      result = NoExpr
  else:
    result = NoExpr

proc exprKind*(c: Cursor): NimonyExpr {.inline.} =
  if c.isTagLit:
    result = exprKind(c.load())
  else:
    result = NoExpr

proc symKind*(c: Cursor): NimonySym {.inline.} =
  if c.isTagLit:
    if rawTagIsNimonySym(tagEnum(c)):
      result = cast[NimonySym](tagEnum(c))
    else:
      result = NoSym
  else:
    result = NoSym

proc cfKind*(c: Cursor): ControlFlowKind {.inline.} =
  if c.isTagLit:
    if rawTagIsControlFlowKind(tagEnum(c)):
      result = cast[ControlFlowKind](tagEnum(c))
    else:
      result = NoControlFlow
  else:
    result = NoControlFlow

proc hookKind*(x: TagId): HookKind {.inline.} =
  if rawTagIsHookKind(cast[TagEnum](x)):
    result = cast[HookKind](x)
  else:
    result = NoHook

template isParamsTag*(c: Cursor): bool = c.tagEnum == ParamsTagId

# Outdated aliases:
type
  SymKind* = NimonySym
  ExprKind* = NimonyExpr
  StmtKind* = NimonyStmt
  SubstructureKind* = NimonyOther
  PragmaKind* = NimonyPragma
  TypeKind* = NimonyType

# ── Tag-typed intent overloads for inc/skip/into/loopInto ───────────────────
# Concrete-tag intents document the expected node kind and fail loudly at
# runtime when reality differs. Use these when the tag is statically known
# (`n.into IfS: …`); use `TagClass` (Anything/AnyExpr/AnyStmt/AnyType) for
# the looser categorical intent; fall back to `SkipIntent` for role-style
# annotations (SkipName, SkipPragmas, …).

type NimonyTagKind* =
  NimonyStmt | NimonyExpr | NimonyType | NimonyOther | NimonyPragma | NimonySym

# Tag-typed `skip`/`inc`/`into`/`loopInto` overloads (and the `kindMatches`
# helper they share) take a tag-class argument. The body uses
# `when expected is X` to dispatch on which tag-class the caller passed.
# Nimony typechecks generic code, so a *typed* template here would force
# `==` and `$` to exist on the union type at definition time — they don't.
# Mark the templates `untyped` (under nimony) so the body is only checked
# at instantiation, when `expected` has a concrete tag-class type. Host
# Nim is fine with the typed form, so we keep the `NimonyTagKind` typing
# there for sharper sigs and IDE help.
when defined(nimony):
  {.pragma: tagDispatch, untyped.}
else:
  {.pragma: tagDispatch.}

template kindMatches(c: Cursor; expected: NimonyTagKind): bool {.tagDispatch.} =
  when expected is NimonyStmt:    c.stmtKind == expected
  elif expected is NimonyExpr:    c.exprKind == expected
  elif expected is NimonyType:    c.typeKind == expected
  elif expected is NimonyOther:   c.substructureKind == expected
  elif expected is NimonyPragma:  c.pragmaKind == expected
  elif expected is NimonySym:     c.symKind == expected
  else:                           false

template skip*(c: var Cursor; expected: NimonyTagKind) {.tagDispatch.} =
  assert kindMatches(c, expected),
    "skip " & $expected & ": cursor at kind=" & $c.kind &
    " (stmt=" & $c.stmtKind & " expr=" & $c.exprKind & " type=" & $c.typeKind & ")"
  skip c

template inc*(c: var Cursor; expected: NimonyTagKind) {.tagDispatch.} =
  assert kindMatches(c, expected),
    "inc " & $expected & ": cursor at kind=" & $c.kind &
    " (stmt=" & $c.stmtKind & " expr=" & $c.exprKind & " type=" & $c.typeKind & ")"
  inc c

template into*(c: var Cursor; expected: NimonyTagKind; body: untyped) {.tagDispatch.} =
  assert kindMatches(c, expected),
    "into " & $expected & ": cursor at kind=" & $c.kind &
    " (stmt=" & $c.stmtKind & " expr=" & $c.exprKind & " type=" & $c.typeKind & ")"
  into c:
    body

template loopInto*(c: var Cursor; expected: NimonyTagKind; body: untyped) {.tagDispatch.} =
  assert kindMatches(c, expected),
    "loopInto " & $expected & ": cursor at kind=" & $c.kind &
    " (stmt=" & $c.stmtKind & " expr=" & $c.exprKind & " type=" & $c.typeKind & ")"
  loopInto c:
    body

const
  IntT* = IT
  UIntT* = UT
  FloatT* = FT
  CharT* = CT
  HoleyEnumT* = OnumT
  InvokeT* = AtT

const
  RoutineKinds* = {ProcY, FuncY, IteratorY, TemplateY, MacroY, ConverterY, MethodY}
  CallKinds* = {CallX, CallstrlitX, CmdX, PrefixX, InfixX, HcallX, ProccallX, DelayX}
  CallKindsS* = {CallS, CallstrlitS, CmdS, PrefixS, InfixS, HcallS}
  ConvKinds* = {HconvX, ConvX, DconvX, CastX}
  TypeclassKinds* = {ConceptT, TypekindT, OrdinalT, OrT, AndT, NotT}
  RoutineTypes* = {ProcT, FuncT, IteratorT, TemplateT, MacroT, ConverterT, MethodT, ProctypeT, ItertypeT}
  TupleTypes* = {TupleT, ClosureTupleT}
    ## Both tags have the *same* structure — a flat list of (optionally
    ## `(kv name T)`-wrapped) element types — so every pass that only cares
    ## about the layout (hooks, sizeof, mangling, codegen) matches on this set.
    ## Only lambda lifting and the coroutine transform tell them apart; see
    ## `ClosureTupleT`.

proc addParLe*[T: enum](dest: var TokenBuf; kind: T; info = NoLineInfo) {.nifOpens.} =
  ## Open a tag from a kind enum (TypeKind/StmtKind/… all share TagEnum
  ## ordinals). A plain `enum` constraint so `ord` type-checks (a union
  ## constraint does not admit `ord`/`uint32` under nimony's Nim-2 generics).
  dest.addParLe(cast[TagId](uint32(ord(kind))), info)

proc addParPair*[T: enum](dest: var TokenBuf; kind: T; info = NoLineInfo) =
  dest.addParLe(cast[TagId](uint32(ord(kind))), info)
  dest.addParRi()

template setTagAt*(dest: var TokenBuf; pos: int; tag: TagId) =
  ## In-place retag of the token at `pos` (nifcore's `dest[pos]` yields a value,
  ## so it must be read, mutated, and written back).
  var t = dest[pos]
  setTag(t, tag)
  dest[pos] = t
template setSymIdAt*(dest: var TokenBuf; pos: int; sym: SymId) =
  var t = dest[pos]
  setSymId(t, sym)
  dest[pos] = t
proc lastValueStart*(b: TokenBuf): int =
  ## Index of the head of the last complete value in `b`: skips the trailing
  ## suffix tokens (line info / extended bits) that follow the value's head.
  result = b.len - 1
  while result > 0 and readonlyCursorAt(b, result).kind in {ExtendedSuffix, LineInfoLit}:
    dec result

proc retagAt*[T: enum](dest: var TokenBuf; pos: int; kind: T; info = NoLineInfo) =
  ## Rewrite the tag of an already-emitted open token at `pos`, preserving its
  ## sealed jump/body (the classic `dest[pos] = parLeToken(kind, info)` idiom).
  var t = dest[pos]
  setTag(t, cast[TagId](uint32(ord(kind))))
  dest[pos] = t
proc addParLe*(dest: var TokenBuf; tag: string; info = NoLineInfo) {.inline, nifOpens.} =
  ## Open a tag by name (replaces the classic `dest.add tagToken(tag)`).
  dest.addParLe(globalTags.registerTag(tag), info)

template copyIntoKind*(dest: var TokenBuf; kind: TypeKind|SymKind|ExprKind|StmtKind|SubstructureKind|PragmaKind;
                       info: NifLineInfo; body: untyped) =
  {.nifWrap.}
  dest.addParLe(kind, info)
  body
  dest.addParRi()

template copyIntoKinds*(dest: var TokenBuf; kinds: array[2, StmtKind]; info: NifLineInfo; body: untyped) =
  {.nifWrap.}
  dest.addParLe(kinds[0], info)
  dest.addParLe(kinds[1], info)
  body
  dest.addParRi()
  dest.addParRi()

proc skipParRi(n: var Cursor) =
  assert not n.hasMore, "expected ')'"
  consumeParRi n

template copyInto*(dest: var TokenBuf; n: var Cursor; body: untyped) =
  assert n.isTagLit
  dest.addParLe(n.cursorTagId, n.info)
  n.into:
    body
  dest.addParRi()

template takeInto*(dest: var TokenBuf; n: var Cursor; body: untyped) =
  ## Like `copyInto`, but the emitted closing `)` keeps the input close's
  ## line info — the exact behavior of the classic `takeTree`/`takeParRi`
  ## pair. Downstream sem phases read close infos (e.g. `addReturnResult`),
  ## so rewrites of `takeParRi` must use this, not `copyInto`. Under
  ## `-d:virtualParRi` an elided close yields NoLineInfo.
  assert n.isTagLit
  dest.addParLe(n.cursorTagId, n.info)
  n.into:
    body
    dest.addParRi(n.endInfo)

proc isAtom*(n: Cursor): bool {.inline.} = n.hasMore and not n.isTagLit

proc isChildless*(n: Cursor): bool {.inline.} =
  ## True for a sealed `TagLit` with an empty body, like the bare `proc`
  ## typeclass `(proctype)` written as `[T: proc]`. `hasMore` on the node
  ## itself answers a different question -- "are there more tokens left in
  ## this scope" -- and is true of every node that is there at all; only the
  ## body cursor carries the child count.
  n.isTagLit and not sub(n).hasMore

proc isStaticTag*(n: Cursor): bool {.inline.} =
  ## The childless `(static)` tag nifler emits for the `static` keyword at the
  ## head of `static T` / `static[T]`: `(cmd (static) T)` / `(at (static) T)`.
  n.typeKind == StaticT and isChildless(n)

proc copyIntoSymUse*(dest: var TokenBuf; s: SymId; info: NifLineInfo) {.inline, nifEmits: "Y".} =
  dest.addSymUse(s, info)

proc copyTree*(dest: var TokenBuf; src: TokenBuf) {.inline, nifEmits: "Any".} =
  dest.add src

proc copyTree*(dest: var TokenBuf; src: Cursor) {.inline, nifEmits: "Any".} =
  dest.addSubtree src

proc addEmpty*(dest: var TokenBuf; info: NifLineInfo = NoLineInfo) {.nifEmits: "Dot".} =
  dest.addDotToken(info)

proc addEmpty2*(dest: var TokenBuf; info: NifLineInfo = NoLineInfo) =
  dest.addDotToken(info)
  dest.addDotToken(info)

proc addEmpty3*(dest: var TokenBuf; info: NifLineInfo = NoLineInfo) =
  dest.addDotToken(info)
  dest.addDotToken(info)
  dest.addDotToken(info)

proc symNameId(s: SymId): StrId = pool.symNameId(s)

proc sameTreesNC(a, b: Cursor): bool =
  ## Structural equality on nifcore cursors, ignoring sparse line-info
  ## suffixes (they are not iterated as children).
  if a.hasMore != b.hasMore: return false
  if not a.hasMore: return true
  let ka = a.load.kind
  if ka != b.load.kind: return false
  case ka
  of TagLit:
    if cursorTagId(a) != cursorTagId(b): return false
    var ca = childCursor(a)
    var cb = childCursor(b)
    while ca.hasMore and cb.hasMore:
      if not sameTreesNC(ca, cb): return false
      skip ca
      skip cb
    result = ca.hasMore == cb.hasMore
  of Symbol, SymbolDef: result = symId(a) == symId(b)
  of IntLit:            result = intVal(a) == intVal(b)
  of UIntLit:           result = uintVal(a) == uintVal(b)
  of FloatLit:          result = floatVal(a) == floatVal(b)
  of StrLit, Ident:     result = strId(a) == strId(b)
  of CharLit:           result = charLit(a) == charLit(b)
  of DotToken:          result = true
  of ExtendedSuffix, LineInfoLit, UnknownToken, EofToken, ParLe, ParRi: result = true

proc sameTreesIgnoreSymIdsNC(a, b: Cursor): bool =
  let aName = a.hasMore and a.load.kind in {nifcore.Symbol, nifcore.SymbolDef, nifcore.Ident}
  let bName = b.hasMore and b.load.kind in {nifcore.Symbol, nifcore.SymbolDef, nifcore.Ident}
  if aName or bName:
    if not (aName and bName): return false
    let an = if a.load.kind == nifcore.Ident: a.strId else: symNameId(a.symId)
    let bn = if b.load.kind == nifcore.Ident: b.strId else: symNameId(b.symId)
    return an == bn
  if a.hasMore != b.hasMore: return false
  if not a.hasMore: return true
  let ka = a.load.kind
  if ka != b.load.kind: return false
  case ka
  of TagLit:
    if cursorTagId(a) != cursorTagId(b): return false
    var ca = childCursor(a)
    var cb = childCursor(b)
    while ca.hasMore and cb.hasMore:
      if not sameTreesIgnoreSymIdsNC(ca, cb): return false
      skip ca
      skip cb
    result = ca.hasMore == cb.hasMore
  of IntLit:            result = intVal(a) == intVal(b)
  of UIntLit:           result = uintVal(a) == uintVal(b)
  of FloatLit:          result = floatVal(a) == floatVal(b)
  of StrLit:            result = strId(a) == strId(b)
  of CharLit:           result = charLit(a) == charLit(b)
  of DotToken:          result = true
  of Symbol, SymbolDef, Ident, ExtendedSuffix, LineInfoLit,
     UnknownToken, EofToken, ParLe, ParRi: result = true

proc sameTrees*(a, b: Cursor): bool =
  return sameTreesNC(a, b)
proc sameTreesButIgnoreSymIds*(a, b: Cursor): bool =
  ## Like `sameTrees` but maps symbols back to their base identifier names.
  ## Used for forward declaration matching and concept requirement comparison.
  return sameTreesIgnoreSymIdsNC(a, b)
proc isDeclarative*(n: Cursor): bool =
  case n.stmtKind
  of FromimportS, ImportS, ExportS, IncludeS, ImportexceptS, TypeS, CommentS, TemplateS:
    result = true
  else:
    case n.substructureKind
    of PragmasU, TypevarsU:
      result = true
    else:
      case n.exprKind
      of TypeofX:
        result = true
      else:
        result = false

proc isCompileTimeType*(n: Cursor): bool {.inline.} =
  n.typeKind in {TypekindT, TypedescT, SymkindT, OrT, AndT, NotT, ConceptT, StaticT}

proc hookName*(op: HookKind): string =
  case op
  of DestroyH: "destroy"
  of WasmovedH: "wasMoved"
  of DupH: "dup"
  of CopyH: "copy"
  of SinkhH: "sink"
  of TraceH: "trace"
  of NoHook: "(NoHook)"

const
  NoSymId* = SymId(0)

proc extractPragma*(n: Cursor; kind: PragmaKind): Cursor =
  var n = n
  if not n.isDotToken:
    n.into:  # (pragmas …)
      while n.hasMore:
        if pragmaKind(n) == kind:
          inc n, SkipTag  # past the matched pragma's open
          return n  # caller reads the pragma's value at this position
        skip n
  result = default(Cursor)

proc hasPragma*(n: Cursor; kind: PragmaKind): bool =
  result = not cursorIsNil(extractPragma(n, kind))

proc hasPragmaOfValue*(n: Cursor; kind: PragmaKind; val: string): bool =
  let p = extractPragma(n, kind)
  result = not cursorIsNil(p) and p.isStringLit and pool.strings[p.strId] == val

const
  TypeModifiers* = {MutT, OutT, LentT, SinkT, StaticT}

proc removeModifier*(a: var Cursor) =
  if a.isTagLit and a.typeKind in TypeModifiers:
    inc a

proc skipModifier*(a: Cursor): Cursor =
  result = a
  removeModifier(result)

proc skipOwned*(a: Cursor): Cursor {.inline.} =
  ## `owned T` is a `T` for everything but ownership (RFC #575).
  result = a
  if result.isTagLit and result.typeKind == OwnedT:
    inc result

proc skipModifierAndOwned*(a: Cursor): Cursor {.inline.} =
  result = skipOwned(skipModifier(a))

const
  LocalDecls* = {VarS, LetS, ConstS, ResultS, CursorS, PatternvarS, GvarS, TvarS, GletS, TletS}

template skipToLocalType*(n) =
  inc n # skip ParLe
  inc n # skip name
  skip n # skip export marker
  skip n # skip pragmas

proc skipToReturnType*(n: var Cursor) =
  ## Advances `n` past the prefix slots so it points at the return type.
  ## Handles Nimony's compact proctype/itertype layout (`(<tag> <NilTag> (params) RetType ...)`)
  ## and the proc-decl-shaped layout (`(proc Name Export Pattern Typevars (params) RetType ...)`).
  let skipKind = n.typeKind
  inc n # skip ParLe
  if skipKind in {ProctypeT, ItertypeT}:
    skip n # nilability tag
    skip n # params
  else:
    skip n # name
    skip n # export marker
    skip n # pattern
    skip n # generics
    skip n # params

proc procHasPragma*(typ: Cursor; kind: PragmaKind): bool =
  var typ = typ
  if typ.typeKind in RoutineTypes:
    # A childless routine type is the bare `proc` typeclass, as written in
    # `[T: proc]`: nothing to walk to, and no pragmas to find.
    if isChildless(typ): return false
    skipToReturnType typ
    skip typ, SkipType # return type
    result = hasPragma(typ, kind)
  else:
    result = false

type
  Effect* = enum
    HasNoSideEffect
    HasSideEffect

proc whichEffect*(k: StmtKind; pragmas: Cursor): Effect =
  if k in {FuncS, IteratorS, ConverterS}:
    result = HasNoSideEffect
    if hasPragma(pragmas, SideEffectP):
      # explict override?
      result = HasSideEffect
  elif hasPragma(pragmas, NoSideEffectP):
    result = HasNoSideEffect
  else:
    result = HasSideEffect

proc calleeEffect*(calleeType: Cursor; pragmas: Cursor): Effect =
  ## The effect of CALLING something of type `calleeType`. `calleeType` is
  ## what `getType` answers for the callee: a routine decl tag
  ## (`proc`/`func`/`iterator`/…) or a routine type form
  ## (`proctype`/`itertype`). `iterator` is `noSideEffect` by default
  ## (doc/language.md), and the itertype of a first-class closure-iterator
  ## value says the same thing about the routine behind it — otherwise a
  ## `for` loop over an iter value would be rejected inside any `func` or
  ## iterator body, while the same loop over the iter sym is accepted.
  if calleeType.typeKind == ItertypeT:
    whichEffect(IteratorS, pragmas)
  else:
    whichEffect(calleeType.stmtKind, pragmas)

proc isAddrOfAconstrUarray*(n: Cursor): bool =
  ## True when `n` points at `(addr (aconstr (uarray T) …))`, the
  ## static-uarray-pointer shape `exprexec` produces for an evaluated
  ## const payload. `lengcgen` hoists exactly this shape into a module
  ## level `(const <anon> …)` and rewrites the site to
  ## `cast[ptr T](addr <anon>)`, so it is what makes the storage static;
  ## anything failing this test is an ordinary address-of. The `uarray`
  ## slot is the discriminator -- do not drop it.
  ## Checks the `addr` tag itself so the test is safe to apply to an
  ## arbitrary expression, not only inside an already-matched addr case.
  result = false
  if n.exprKind in {AddrX, HaddrX}:
    var inner = n
    inc inner # past addr tag
    if inner.exprKind == AconstrX:
      var typSlot = inner
      inc typSlot # past aconstr tag
      result = typSlot.typeKind == UarrayT

proc isNilAnnotation*(n: Cursor): bool {.inline.} =
  ## Returns true if `n` is a `(notnil)`, `(nil)`, or `(unchecked)` annotation.
  n.isTagLit and n.substructureKind in {NotnilU, NilU, UncheckedU}

proc skipNilAnnotation*(n: var Cursor) {.inline.} =
  ## Skip a trailing nil annotation `(notnil)`, `(nil)`, or `(unchecked)`
  ## plus any further attributes (importc/header/...) that `fitTypeToPragmas`
  ## may have appended when an importc'd pointer alias was inlined.
  while n.hasMore:
    skip n

proc needsTemp*(n: Cursor): bool =
  ## Must `n` be bound to a temporary to be evaluated more than once? A
  ## literal or a location built from symbols is read again for free; anything
  ## with a call or a constructor in it is not.
  # Pre-initialise: the contract analyser drops the `IfFalse cf s`
  # implication for the leaving-path cfvar raised inside the inner
  # while-loop, so it cannot prove `result` is set on the normal exit of
  # the AtX branch. `result = false` here is the bool default anyway —
  # run `bin/nimony c --verbose src/hexer/desugar.nim` (with this line
  # removed) to see the Final IR that trips the checker.
  result = false
  case n.kind
  of Symbol, IntLit, UIntLit, FloatLit, CharLit, StrLit:
    result = false
  of TagLit:
    var n = n
    case n.exprKind
    of NilX, FalseX, TrueX, InfX, NeginfX, NanX, SizeofX, CanFormCyclesX, SupportsCopyMemX:
      result = false
    of ExprX:
      n = sub(n)  # throwaway copy; bounds the probe under vpr
      let first = n
      skip n
      if not n.hasMore:
        # single element expr
        result = needsTemp(first)
      else:
        result = true
    of SufX:
      inc n
      result = needsTemp(n)
    of DconvX:
      inc n
      skip n
      result = needsTemp(n)
    of AtX, PatX, ArratX, TupatX, DotX, DdotX, ParX, AddrX, HaddrX:
      result = false
      n = sub(n)  # throwaway copy; bounds the walk under vpr
      while n.hasMore:
        if needsTemp(n):
          return true
        skip n
    of ErrX, DerefX, AndX, OrX, XorX, NotX, NegX, AlignofX,
        OffsetofX, OconstrX, AconstrX, BracketX, CurlyX, CurlyatX,
        OvfX, AddX, SubX, SuccX, PredX, MulX, DivX, ModX, ShrX, ShlX, BitandX,
        BitorX, BitxorX, BitnotX, EqX, NeqX, LeX, LtX, CastX,
        ConvX, CallX, CmdX, CchoiceX, OchoiceX, PragmaxX, QuotedX,
        HderefX, NewrefX, NewobjX, TupX, TupconstrX, SetconstrX,
        TabconstrX, AshrX, BaseobjX, HconvX, CallstrlitX, InfixX,
        PrefixX, HcallX, CompilesX, StaticX, DeclaredX, DefinedX, AstToStrX, BindSymX, BindSymNameX,
        InstanceofX, ProccallX, HighX, LowX, TypeofX, UnpackX,
        FieldsX, FieldpairsX, EnumtostrX, IsmainmoduleX, InstantiationinfoX,
        DefaultobjX, DefaulttupX, DefaultdistinctX, DelayX,
        Delay0X, SuspendX, DoX, PlussetX, MinussetX, MulsetX,
        XorsetX, EqsetX, LesetX, LtsetX, InsetX, CardX, EmoveX,
        DestroyX, DupX, CopyX, WasmovedX, SinkhX, TraceX,
        InternalTypeNameX, InternalFieldPairsX, FailedX, IsX,
        EnvpX, KvX, ToClosureX, PluginCallX, NoExpr:
      result = true
  else:
    result = true
