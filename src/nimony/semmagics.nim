#       Nimony
# (c) Copyright 2024 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

## Sem-checking of builtin "magic" expressions (defined/declared/compiles,
## bindSym, low/high, set ops, instanceof/is, deref/addr/sizeof, …).
##
## These handlers sit at the leaves of the sem recursion: they are dispatched
## to from `semExpr`'s big case in sem.nim, and the only way they re-enter the
## core is through three callbacks on `SemContext` (`semExprCB`, `commonTypeCB`,
## `semLocalTypeImplCB`). That lets this module compile separately from sem.nim
## instead of being textually `include`d, breaking the otherwise mutual
## recursion. The thin shims below restore the familiar `semExpr` / `commonType`
## / `semLocalType(Impl)` names so the handler bodies read exactly as they did
## inside sem.nim.

when defined(nimony):
  {.feature: "lenientnils".}
  {.feature: "untyped".}
import std / [tables, sets, assertions]
include ".." / lib / nifprelude
include ".." / lib / compat2
import ".." / lib / symparser
import nimony_model, builtintypes, decls, asthelpers, programs, sigmatch,
  nifconfig, typeprops, semdata, sembasics, semchecks, derefs,
  renderer, langmodes, semimport, typeallowed, semos

# --- thin shims forwarding into the sem core via SemContext callbacks ---

proc semExpr(c: var SemContext; dest: var TokenBuf; it: var Item; flags: set[SemFlag] = {}) =
  c.semExprCB(c, dest, it, flags)

proc commonType(c: var SemContext; dest: var TokenBuf; it: var Item; argBegin: int; expected: TypeCursor) =
  c.commonTypeCB(c, dest, it, argBegin, expected)

proc semLocalTypeImpl(c: var SemContext; dest: var TokenBuf; n: var Cursor; context: TypeDeclContext) =
  c.semLocalTypeImplCB(c, dest, n, context, false, SymId(0))

proc semLocalType(c: var SemContext; dest: var TokenBuf; n: var Cursor; context = InLocalDecl): TypeCursor =
  let insertPos = dest.len
  semLocalTypeImpl c, dest, n, context
  result = typeToCursor(c, dest, insertPos)

# --- handlers (moved verbatim from sem.nim) ---

proc getDottedIdent(n: var Cursor): string

proc getDottedIdentAux(n: var Cursor): string =
  if n.isTagLit and n.exprKind == DotX:
    n.into:
      result = getDottedIdent(n)
      let s = takeIdent(n)
      if s == StrId(0) or result == "":
        result = ""
      else:
        result.add(".")
        result.add(pool.strings[s])
  else:
    # treat as atom; consume the operand even when it is not a name
    let s = getIdent(n)
    skip n
    if s == StrId(0):
      result = ""
    else:
      result = pool.strings[s]

proc getDottedIdent(n: var Cursor): string =
  if n.isTagLit and n.cursorTagId == nifpools.ErrT:
    n.peekInto:
      result = getDottedIdentAux(n)
  else:
    result = getDottedIdentAux(n)

proc semDefined*(c: var SemContext; dest: var TokenBuf; it: var Item) =
  if sub(it.n).isStringLit:
    # `(defined "linux" "bsd")`, as `.feature: "totalWhens"` emits it (and a
    # generic body brings it back here): a platform test that stays opaque
    # until the backend folds it from its platform facts. It is a `bool`.
    let beforeExpr = dest.len
    takeTree dest, it.n
    let expected = it.typ
    it.typ = c.types.boolType
    commonType c, dest, it, beforeExpr, expected
    return
  var info = NoLineInfo
  var orig = default(Cursor)
  var name = ""
  it.n.into:
    info = it.n.info
    orig = it.n
    name = getDottedIdent(it.n)
  if name == "":
    c.buildErr dest, info, "invalid expression for defined: " & asNimCode(orig), orig
  else:
    let isDefined = c.g.config.isDefined(name)
    let beforeExpr = dest.len
    dest.addParLe(if isDefined: TrueX else: FalseX, info)
    dest.addParRi()
    let expected = it.typ
    it.typ = c.types.boolType
    commonType c, dest, it, beforeExpr, expected

proc isDeclaredInModule(c: var SemContext; dot: Cursor; found: var bool): bool =
  ## `declared(module.name)`. Returns false if the lhs of `dot` is not a
  ## module; an undeclared lhs counts as a module that lacks `name`.
  var n = dot
  var lhsBuf = createTokenBuf(4)
  var fieldName = StrId(0)
  var lhs = default(Item)
  n.into:
    lhs = Item(n: n, typ: c.types.autoType)
    semExpr c, lhsBuf, lhs, {AllowModuleSym}
    n = lhs.n
    fieldName = takeIdent(n)
    while n.hasMore: skip n
  lhs.n = cursorAt(lhsBuf, 0)
  let moduleSym = dotLhsModuleSym(lhs)
  if fieldName == StrId(0):
    result = false
  elif moduleSym != SymId(0):
    var scratch = createTokenBuf(4)
    let count =
      if moduleSym == c.selfModuleSym:
        buildSymChoiceForSelfModule(c, scratch, fieldName, lhs.n.info)
      else:
        buildSymChoiceForForeignModule(c, scratch, moduleSym, fieldName, lhs.n.info)
    found = count > 0
    result = true
  elif lhs.n.isTagLit and lhs.n.cursorTagId == nifpools.ErrT:
    found = false
    result = true
  else:
    result = false

proc semDeclared*(c: var SemContext; dest: var TokenBuf; it: var Item) =
  var info = NoLineInfo
  var orig = default(Cursor)
  var nameId = StrId(0)
  var found = false
  var valid = false
  it.n.into:
    info = it.n.info
    orig = it.n
    # XXX maybe always type the argument and check for Symbol/errored Ident instead
    let isError = it.n.isTagLit and it.n.cursorTagId == nifpools.ErrT
    if isError:
      # does not consider module quoted symbols for now
      it.n.peekInto:
        nameId = takeIdent(it.n)
      skip it.n
    elif it.n.isTagLit and it.n.exprKind == DotX:
      valid = isDeclaredInModule(c, it.n, found)
      skip it.n
    else:
      nameId = takeIdent(it.n)
    while it.n.hasMore: skip it.n
  if nameId != StrId(0):
    found = isDeclared(c, nameId)
    valid = true
  if not valid:
    c.buildErr dest, info, "invalid expression for declared: " & asNimCode(orig), orig
  else:
    let beforeExpr = dest.len
    dest.addParLe(if found: TrueX else: FalseX, info)
    dest.addParRi()
    let expected = it.typ
    it.typ = c.types.boolType
    commonType c, dest, it, beforeExpr, expected

proc hasError(dest: TokenBuf): bool =
  let errTag = globalTags.registerTag("err")
  var i = 0
  result = false
  while i < dest.len:
    if dest[i].kind == TagLit and dest[i].tagId == errTag:
      result = true
      break
    else:
      inc i

proc semCompiles*(c: var SemContext; dest: var TokenBuf; it: var Item) =
  var info = NoLineInfo
  var hadError = false
  let beforeExpr = dest.len
  it.n.into:
    info = it.n.info

    let oldScope = c.currentScope
    let oldProcRequestsLen = c.procRequests.len
    let oldTypeInstDeclsLen = c.typeInstDecls.len
    let oldInstantiatedFrom = c.instantiatedFrom.len
    let oldInWhen = c.inWhen
    let oldTemplateInstCounter = c.templateInstCounter
    let oldExpanded = c.expanded.len
    let oldIncludeStackLen = c.includeStack.len
    let oldDebugAllowErrors = c.debugAllowErrors
    c.debugAllowErrors = true

    c.openScope()
    var arg = Item(n: it.n, typ: c.types.autoType)
    semExpr(c, dest, arg)

    c.currentScope = oldScope

    hadError = hasError(dest)
    shrink dest, beforeExpr
    c.currentScope = oldScope
    c.procRequests.setLen(oldProcRequestsLen)
    c.typeInstDecls.setLen(oldTypeInstDeclsLen)
    c.instantiatedFrom.setLen(oldInstantiatedFrom)
    c.includeStack.setLen(oldIncludeStackLen)

    c.inWhen = oldInWhen
    c.templateInstCounter = oldTemplateInstCounter
    c.expanded.shrink(oldExpanded)
    c.debugAllowErrors = oldDebugAllowErrors

    skip it.n

  let expected = it.typ
  dest.addParLe(if hadError: FalseX else: TrueX, info)
  dest.addParRi()
  it.typ = c.types.boolType
  commonType c, dest, it, beforeExpr, expected


proc semAstToStr*(c: var SemContext; dest: var TokenBuf; it: var Item) =
  var info = NoLineInfo
  var astStr = ""
  it.n.into:
    info = it.n.info
    astStr = asNimCode(it.n)
    skip it.n

  let beforeExpr = dest.len
  dest.addStrLit(astStr, info)

  let expected = it.typ
  it.typ = c.types.stringType
  commonType c, dest, it, beforeExpr, expected

proc readBindSymRule(arg: Cursor): string =
  ## Best-effort extraction of the second `bindSym` arg as a rule name.
  ## Accepts an Ident, Symbol, or IntLit (0=brClosed, 1=brOpen, 2=brForceOpen)
  ## form; falls back to "" if it can't be classified, which the caller
  ## treats as `brClosed`.
  case arg.kind
  of Ident:
    result = pool.strings[arg.strId]
  of Symbol:
    var s = pool.symBasename(arg.symId)
    result = s
  of IntLit:
    case arg.intVal
    of 0: result = "brClosed"
    of 1: result = "brOpen"
    of 2: result = "brForceOpen"
    else: result = ""
  else:
    result = ""

func addNifSymbol(dest: var string; s: string) =
  ## Append `s` to `dest` the way NIF spells a symbol.
  ##
  ## `bindSym` round-trips the resolved symbol through text (see below), and a
  ## symbol name is not text: `@` introduces line info, `(`/`)` nest, and so on.
  ## `@.0.sysvq0asl` — `bindSym "@"`, the `@[…]` sequence constructor — came
  ## back from the re-parse as an unbalanced tree and the plugin died on
  ## "addBufferSamePool with unclosed source tags". The rules mirror
  ## `nifbuilder.addSymbolImpl`.
  const Hex = "0123456789ABCDEF"
  for i in 0 ..< s.len:
    let ch = s[i]
    let mustEscape =
      if i == 0: ch in {'.', '0'..'9', '+', '-', '~'} or ch < ' ' or ch in ControlChars
      else: ch == ' ' or ch < ' ' or ch in ControlChars
    if mustEscape:
      dest.add '\\'
      dest.add Hex[int(ch) shr 4 and 0xF]
      dest.add Hex[int(ch) and 0xF]
    else:
      dest.add ch

proc semBindSymName*(c: var SemContext; dest: var TokenBuf; it: var Item) =
  ## `bindSym(t: var NifBuilder; name: string; rule: BindSymRule = brClosed)` —
  ## sem-time magic for plugins that resolves `name` in the *current*
  ## (plugin module's def-site) scope and rewrites the call to a runtime
  ## helper that appends the resolved symbol(s) into `t`:
  ##
  ##   bindSymHelper(<t expr>, "<NIF text>")
  ##
  ## where the NIF text is either a single fully-qualified symbol (one match)
  ## or a `(cchoice …)` / `(ochoice …)` sym-choice subtree (multiple matches).
  ## `brForceOpen` always wraps in `(ochoice …)`, even for a single match, so
  ## call-site sem augments the candidate set.
  ##
  ## Round-tripping the symbol(s) through text keeps the magic simple — we
  ## only need to splice the `t` argument into the synthesized call; the
  ## actual symbol-token reconstruction happens at plugin runtime via
  ## `parseNifBuffer`.
  var tInfo = NoLineInfo
  var tBuf = createTokenBuf(8)
  var info = NoLineInfo
  var orig = default(Cursor)
  var nameStr = ""
  var ruleName = "brClosed"
  var failed = false
  it.n.into:                              # enter (bindSym
    # First arg: the builder. Capture its tokens so we can re-emit it inside
    # the synthesized call.
    tInfo = it.n.info
    tBuf.addSubtree it.n
    skip it.n

    # Second arg: the name string literal.
    info = it.n.info
    orig = it.n
    if it.n.kind != StrLit:
      c.buildErr dest, info,
        "bindSym expects a string literal as the name, got: " & asNimCode(orig), orig
      while it.n.hasMore: skip it.n
      failed = true
    else:
      nameStr = pool.strings[it.n.strId]
      skip it.n                           # consume the StrLit

      # Optional third arg: rule (default brClosed).
      if it.n.hasMore:
        let r = readBindSymRule(it.n)
        if r.len > 0:
          ruleName = r
        skip it.n
  if failed: return

  let identifier = pool.strings.getOrIncl(nameStr)
  var choiceBuf = createTokenBuf(8)
  let n = buildSymChoice(c, choiceBuf, identifier, info, FindAll)
  if n == 0:
    c.buildErr dest, info, "bindSym: undeclared identifier: '" & nameStr & "'", orig
    return

  var resolved: seq[SymId] = @[]
  var choice = beginRead(choiceBuf)
  if choice.isSymbol:
    resolved.add choice.symId
  elif choice.isTagLit:
    choice.peekInto:
      while choice.hasMore and choice.isSymbol:
        resolved.add choice.symId
        inc choice
  if resolved.len == 0:
    c.buildErr dest, info, "bindSym: cannot resolve '" & nameStr & "' to a symbol", orig
    return
  if resolved.len > 1:
    # The plugin's scope also holds what only the plugin imports, such as
    # nifcore's `skip` next to parseutils' `skip`. The program can refer to
    # none of it: its build never builds those modules. Keep only the
    # candidates that join the program, when there are any.
    let program = programModules(getFile(info), c.g.config)
    let systemSuffix = moduleSuffix(stdlibFile("std/system.nim"), c.g.config)
    var inProgram: seq[SymId] = @[]
    for s in resolved:
      let m = pool.symModule(s)
      if m == systemSuffix or m in program: inProgram.add s
    if inProgram.len > 0: resolved = inProgram

  let forceOpen = ruleName == "brForceOpen"
  var nifText = ""
  if resolved.len == 1 and not forceOpen:
    addNifSymbol nifText, pool.symString(resolved[0])
  else:
    let tag = if ruleName == "brClosed": "cchoice" else: "ochoice"
    nifText.add "("
    nifText.add tag
    for s in resolved:
      nifText.add " "
      addNifSymbol nifText, pool.symString(s)
    nifText.add ")"

  # Synthesize: bindSymHelper(<t expr>, "<nifText>") and re-sem so the helper
  # ident binds to `lib/plugins.bindSymHelper` and the call type-checks.
  var synthBuf = createTokenBuf(16 + tBuf.len)
  synthBuf.copyIntoKind CallS, tInfo:
    synthBuf.addIdent "bindSymHelper", tInfo
    synthBuf.addSubtree(beginRead(tBuf))
    synthBuf.addStrLit nifText, info
  # no sentinel closer: nifcore's closeTag asserts on an unmatched ParRi and
  # the bounded cursor already stops at the buffer end
  var inner = Item(n: cursorAt(synthBuf, 0), typ: it.typ)
  semExpr c, dest, inner
  it.typ = inner.typ

proc semBindSym*(c: var SemContext; dest: var TokenBuf; it: var Item) =
  ## `bindSym(name: string; rule: BindSymRule = brClosed): NimNode` — resolve
  ## `name` in the *current* (macro-definition) scope at sem time and replace
  ## the call with either
  ##   newSymNode("<full-sym-name>")           (single match)
  ## or
  ##   newSymChoiceNode(<rule>, ["<sym1>", …]) (multiple matches)
  ## The plugin emits the result as `(sym …)` / `(cchoice …)` / `(ochoice …)`,
  ## which sem at the macro call site treats as already-resolved (closed) or
  ## as an open-overload set (open).
  var info = NoLineInfo
  var orig = default(Cursor)
  var nameStr = ""
  var ruleName = "brClosed"
  var failed = false
  it.n.into:                              # enter (bindSym
    info = it.n.info
    orig = it.n
    if it.n.kind != StrLit:
      c.buildErr dest, info,
        "bindSym expects a string literal, got: " & asNimCode(orig), orig
      skip it.n
      while it.n.hasMore: skip it.n
      failed = true
    else:
      nameStr = pool.strings[it.n.strId]
      skip it.n                           # consume the StrLit

      # Optional second arg: rule (default brClosed).
      if it.n.hasMore:
        let r = readBindSymRule(it.n)
        if r.len > 0:
          ruleName = r
        skip it.n
  if failed: return

  # Look up `nameStr` in the macro's def scope (== current scope here).
  let identifier = pool.strings.getOrIncl(nameStr)
  var choiceBuf = createTokenBuf(8)
  let n = buildSymChoice(c, choiceBuf, identifier, info, FindAll)
  if n == 0:
    c.buildErr dest, info, "bindSym: undeclared identifier: '" & nameStr & "'", orig
    return

  # Collect every matching symbol from the choice buffer. `buildSymChoice`
  # writes either a single Symbol token or `(ochoice sym1 sym2 …)`.
  var resolved: seq[SymId] = @[]
  var choice = beginRead(choiceBuf)
  if choice.isSymbol:
    resolved.add choice.symId
  elif choice.isTagLit:
    choice.peekInto:
      while choice.hasMore and choice.isSymbol:
        resolved.add choice.symId
        inc choice
  if resolved.len == 0:
    c.buildErr dest, info, "bindSym: cannot resolve '" & nameStr & "' to a symbol", orig
    return

  # Build the synthesized call in a scratch buffer and re-run it through
  # `semExpr` so the helper Ident binds to `lib/std/macros.newSymNode` /
  # `newSymChoiceNode` and the call is properly typed.
  #
  # Emission rules:
  #   `brClosed`     single → newSymNode; multi → newSymChoiceNode(brClosed, …)
  #   `brOpen`       single → newSymNode; multi → newSymChoiceNode(brOpen, …)
  #   `brForceOpen`  always → newSymChoiceNode(brOpen, …) — even with one match,
  #                  so sem at the call site augments the choice with
  #                  call-site-visible overloads instead of treating it as
  #                  already-resolved.
  let forceOpen = ruleName == "brForceOpen"
  var synthBuf = createTokenBuf(16)
  if resolved.len == 1 and not forceOpen:
    synthBuf.copyIntoKind CallS, info:
      synthBuf.addIdent "newSymNode", info
      synthBuf.addStrLit pool.symString(resolved[0]), info
  else:
    synthBuf.copyIntoKind CallS, info:
      synthBuf.addIdent "newSymChoiceNode", info
      synthBuf.addIdent ruleName, info
      synthBuf.copyIntoKind BracketX, info:
        for s in resolved:
          synthBuf.addStrLit pool.symString(s), info
  # no sentinel closer: nifcore's closeTag asserts on an unmatched ParRi and
  # the bounded cursor already stops at the buffer end
  var inner = Item(n: cursorAt(synthBuf, 0), typ: it.typ)
  semExpr c, dest, inner
  it.typ = inner.typ

proc semIsMainModule*(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let info = it.n.info
  skip it.n
  let isMainModule = IsMain in c.moduleFlags
  c.queriedIsMain = true
  let beforeExpr = dest.len
  dest.addParLe(if isMainModule: TrueX else: FalseX, info)
  dest.addParRi()
  let expected = it.typ
  it.typ = c.types.boolType
  commonType c, dest, it, beforeExpr, expected

proc semInstantiationInfo*(c: var SemContext; dest: var TokenBuf; it: var Item) =
  ## `(instantiationinfo)` folds to a named tuple literal. Inside a template
  ## expansion it is the innermost template's call site (`semTemplateCall`
  ## keeps the stack); elsewhere it is the node's own position.
  let info = if c.templCallInfos.len > 0: c.templCallInfos[^1] else: it.n.info
  skip it.n
  var fname = ""
  if info.file.isValid:
    fname = realFile(pool.filenames[info.file])
    var i = fname.len - 1
    while i >= 0 and fname[i] != '/' and fname[i] != '\\':
      dec i
    if i >= 0: fname = fname.substr(i + 1)
  var buf = createTokenBuf(24)
  buf.addParLe(TupX, info)
  buf.addParLe(KvU, info)
  buf.addIdent("filename", info)
  buf.addStrLit(fname, info)
  buf.addParRi()
  buf.addParLe(KvU, info)
  buf.addIdent("line", info)
  buf.addIntLit(int64(info.line), info)
  buf.addParRi()
  buf.addParLe(KvU, info)
  buf.addIdent("column", info)
  buf.addIntLit(int64(info.col), info)
  buf.addParRi()
  buf.addParRi()
  if c.routine.kind == TemplateY:
    # Semchecking a template's own body: the call site is not known yet, so
    # keep the magic in the body (typed as the tuple it will become) and
    # fold it when the expansion is semchecked.
    var scratch = createTokenBuf(24)
    var x = Item(n: cursorAt(buf, 0), typ: it.typ)
    semExpr c, scratch, x
    dest.addParLe(InstantiationinfoX, info)
    dest.addParRi()
    it.typ = x.typ
  else:
    var x = Item(n: cursorAt(buf, 0), typ: it.typ)
    semExpr c, dest, x
    it.typ = x.typ

proc semEnumToStr*(c: var SemContext; dest: var TokenBuf; it: var Item) =
  ## `$` of an enum value stays `(enumtostr X)`: hexer's `desugar` turns it
  ## into a call of the one `$` per enum type it generates, and `expreval`
  ## folds it.
  let beforeExpr = dest.len
  let info = it.n.info
  copyInto dest, it.n:
    var x = Item(n: it.n, typ: c.types.autoType)
    semExpr c, dest, x
    it.n = x.n
    if not containsGenericParams(x.typ):
      # Only a nominal enum type has a `$`. A type class like
      # `ExprKind|StmtKind|TypeKind` has no single one.
      var typ = x.typ.skipModifier
      if typ.typeKind == RangetypeT:
        inc typ # a subrange is rendered by its base enum's `$`
      if typ.kind != Symbol:
        shrink dest, beforeExpr
        c.buildErr dest, info,
          "'$' is not available for type <" & typeToString(x.typ) & ">"
        return
  let expected = it.typ
  it.typ = c.types.stringType
  commonType c, dest, it, beforeExpr, expected

proc buildLowValue(c: var SemContext; dest: var TokenBuf; typ: Cursor; info: NifLineInfo) =
  case typ.kind
  of Symbol:
    let s = tryLoadSym(typ.symId)
    assert s.status == LacksNothing
    if s.decl.symKind != TypeY:
      c.buildErr dest, typ.info, "cannot get low value of non-type"
      return
    let decl = asTypeDecl(s.decl)
    case decl.body.typeKind
    of EnumT, HoleyEnumT, AnumT:
      # first field
      let edecl = asEnumDecl(decl.body)
      var field = edecl.body
      inc field, SkipTag
      skip field, SkipType
      if edecl.kind == AnumT:
        skip field, AnyType
      let first = asLocal(field)
      dest.addSymUse(first.name.symId, info)
    of NoType, ErrT, AtT, AndT, OrT, NotT, ProcT, FuncT, IteratorT, ConverterT, MethodT, MacroT,
       TemplateT, ObjectT, ProctypeT, IT, UT, FT, CT, BoolT, VoidT, PtrT, ArrayT, VarargsT,
       StaticT, TupleT, ClosureTupleT, RefT, MutT, OutT, LentT, SinkT, OwnedT, NiltT, ConceptT,
       ItertypeT, RangetypeT, UarrayT, SetT, AutoT, SymkindT, TypekindT, TypedescT,
       UntypedT, TypedT, CstringT, PointerT, OrdinalT, PluginCallT:
      c.buildErr dest, info, "invalid type for low: " & typeToString(typ)
    of DistinctT:
      # the base type's bound, converted: `high(Day)` is `Day(high(int))`
      var base = decl.body
      inc base # skip distinct tag
      dest.addParLe(ConvX, info)
      dest.addSymUse(typ.symId, info)
      buildLowValue(c, dest, base, info)
      dest.addParRi()
  of TagLit:
    case typ.typeKind
    of IntT:
      var bitsCursor = typ
      inc bitsCursor # skip int tag
      let bits = typebits(c.g.config, bitsCursor.load)
      dest.addParLe(SufX, info)
      let value =
        case bits
        of 8: low(int8).int64
        of 16: low(int16).int64
        of 32: low(int32).int64
        else: low(int64)
      dest.addIntLit(value, info)
      dest.addStrLit("i" & $bits, info)
      dest.addParRi()
    of UIntT:
      var bitsCursor = typ
      inc bitsCursor # skip uint tag
      let bits = typebits(c.g.config, bitsCursor.load)
      dest.addParLe(SufX, info)
      let value = 0'u64
      dest.addUIntLit(value, info)
      dest.addStrLit("u" & $bits, info)
      dest.addParRi()
    of CharT:
      dest.addCharLit('\0', info)
    of RangetypeT:
      var first = typ
      inc first
      let base = first
      skip first
      dest.addParLe(ConvX, info)
      dest.addSubtree base
      dest.addSubtree first
      dest.addParRi()
    of ArrayT:
      var index = typ
      inc index # tag
      skip index # element
      buildLowValue(c, dest, index, info)
    of BoolT:
      dest.addParLe(FalseX, info)
      dest.addParRi()
    of FloatT:
      # `(inf)` is typed as `float`; convert so `high(float32)` is a `float32`
      dest.addParLe(ConvX, info)
      dest.addSubtree typ
      dest.addParLe(NeginfX, info)
      dest.addParRi()
      dest.addParRi()
    of NoType, ErrT, AtT, AndT, OrT, NotT, ProcT, FuncT, IteratorT, ConverterT, MethodT, MacroT,
       TemplateT, ObjectT, EnumT, ProctypeT, VoidT, PtrT, VarargsT,
       StaticT, TupleT, ClosureTupleT, OnumT, AnumT, RefT, MutT, OutT, LentT, SinkT, OwnedT, NiltT, ConceptT,
       DistinctT, ItertypeT, UarrayT, SetT, AutoT, SymkindT, TypekindT, TypedescT,
       UntypedT, TypedT, CstringT, PointerT, OrdinalT, PluginCallT:
      c.buildErr dest, info, "invalid type for low: " & typeToString(typ)
  else:
    c.buildErr dest, info, "invalid type for low: " & typeToString(typ)

proc buildHighValue(c: var SemContext; dest: var TokenBuf; typ: Cursor; info: NifLineInfo) =
  case typ.kind
  of Symbol:
    let s = tryLoadSym(typ.symId)
    assert s.status == LacksNothing
    if s.decl.symKind != TypeY:
      c.buildErr dest, typ.info, "cannot get high value of non-type"
      return
    let decl = asTypeDecl(s.decl)
    case decl.body.typeKind
    of EnumT, HoleyEnumT, AnumT:
      # last field
      let edecl = asEnumDecl(decl.body)
      var field = edecl.body
      var lastField = field
      field.into:
        skip field, SkipType
        if edecl.kind == AnumT:
          skip field, AnyType
        lastField = field
        while field.hasMore:
          lastField = field
          skip field
      let last = asLocal(lastField)
      dest.addSymUse(last.name.symId, info)
    of NoType, ErrT, AtT, AndT, OrT, NotT, ProcT, FuncT, IteratorT, ConverterT, MethodT, MacroT,
       TemplateT, ObjectT, ProctypeT, IT, UT, FT, CT, BoolT, VoidT, PtrT, ArrayT, VarargsT,
       StaticT, TupleT, ClosureTupleT, RefT, MutT, OutT, LentT, SinkT, OwnedT, NiltT, ConceptT,
       ItertypeT, RangetypeT, UarrayT, SetT, AutoT, SymkindT, TypekindT, TypedescT,
       UntypedT, TypedT, CstringT, PointerT, OrdinalT, PluginCallT:
      c.buildErr dest, info, "invalid type for high: " & typeToString(typ)
    of DistinctT:
      # the base type's bound, converted: `high(Day)` is `Day(high(int))`
      var base = decl.body
      inc base # skip distinct tag
      dest.addParLe(ConvX, info)
      dest.addSymUse(typ.symId, info)
      buildHighValue(c, dest, base, info)
      dest.addParRi()
  of TagLit:
    case typ.typeKind
    of IntT:
      var bitsCursor = typ
      inc bitsCursor # skip int tag
      let bits = typebits(c.g.config, bitsCursor.load)
      dest.addParLe(SufX, info)
      let value =
        case bits
        of 8: high(int8).int64
        of 16: high(int16).int64
        of 32: high(int32).int64
        else: high(int64)
      dest.addIntLit(value, info)
      dest.addStrLit("i" & $bits, info)
      dest.addParRi()
    of UIntT:
      var bitsCursor = typ
      inc bitsCursor # skip uint tag
      let bits = typebits(c.g.config, bitsCursor.load)
      dest.addParLe(SufX, info)
      let value =
        case bits
        of 8: high(uint8).uint64
        of 16: high(uint16).uint64
        of 32: high(uint32).uint64
        else: high(uint64)
      dest.addUIntLit(value, info)
      dest.addStrLit("u" & $bits, info)
      dest.addParRi()
    of CharT:
      dest.addCharLit(high(char), info)
    of RangetypeT:
      var last = typ
      inc last
      let base = last
      skip last
      skip last
      dest.addParLe(ConvX, info)
      dest.addSubtree base
      dest.addSubtree last
      dest.addParRi()
    of ArrayT:
      var index = typ
      inc index # tag
      skip index # element
      buildHighValue(c, dest, index, info)
    of BoolT:
      dest.addParLe(TrueX, info)
      dest.addParRi()
    of FloatT:
      # `(inf)` is typed as `float`; convert so `high(float32)` is a `float32`
      dest.addParLe(ConvX, info)
      dest.addSubtree typ
      dest.addParLe(InfX, info)
      dest.addParRi()
      dest.addParRi()
    of NoType, ErrT, AtT, AndT, OrT, NotT, ProcT, FuncT, IteratorT, ConverterT, MethodT, MacroT,
       TemplateT, ObjectT, EnumT, ProctypeT, VoidT, PtrT, VarargsT,
       StaticT, TupleT, ClosureTupleT, OnumT, AnumT, RefT, MutT, OutT, LentT, SinkT, OwnedT, NiltT, ConceptT,
       DistinctT, ItertypeT, UarrayT, SetT, AutoT, SymkindT, TypekindT, TypedescT,
       UntypedT, TypedT, CstringT, PointerT, OrdinalT, PluginCallT:
      c.buildErr dest, info, "invalid type for high: " & typeToString(typ)
  else:
    c.buildErr dest, info, "invalid type for high: " & typeToString(typ)

proc semLow*(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let beforeExpr = dest.len
  let info = it.n.info
  var typ = default(TypeCursor)
  copyInto dest, it.n:
    typ = semLocalType(c, dest, it.n)
  if containsGenericParams(typ):
    discard
  else:
    dest.shrink beforeExpr
    buildLowValue(c, dest, typ, info)
  let expected = it.typ
  var resultType = typ
  if resultType.typeKind == ArrayT:
    inc resultType # skip tag, get to range type
    skip resultType # skip element type, get to range type
    if resultType.typeKind == RangetypeT:
      inc resultType # skip range tag, get to base type
  elif resultType.typeKind == RangetypeT:
    inc resultType # skip tag, get to base type
  it.typ = resultType
  commonType c, dest, it, beforeExpr, expected

proc semHigh*(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let beforeExpr = dest.len
  let info = it.n.info
  var typ = default(TypeCursor)
  copyInto dest, it.n:
    typ = semLocalType(c, dest, it.n)
  if containsGenericParams(typ):
    discard
  else:
    dest.shrink beforeExpr
    buildHighValue(c, dest, typ, info)
  let expected = it.typ
  var resultType = typ
  if resultType.typeKind == ArrayT:
    inc resultType # skip tag
    skip resultType # skip element type, get to range type
    if resultType.typeKind == RangetypeT:
      inc resultType # skip range tag, get to base type
  elif resultType.typeKind == RangetypeT:
    inc resultType # skip tag, get to base type
  it.typ = resultType
  commonType c, dest, it, beforeExpr, expected

proc semVoidHook*(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let beforeExpr = dest.len
  let expected = it.typ
  copyInto dest, it.n:
    it.typ = c.types.autoType
    semExpr c, dest, it
    if it.n.hasMore:
      # hook has 2nd argument:
      it.typ = c.types.autoType
      semExpr c, dest, it
  it.typ = c.types.voidType
  commonType c, dest, it, beforeExpr, expected

proc semDupHook*(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let beforeExpr = dest.len
  let expected = it.typ
  copyInto dest, it.n:
    it.typ = c.types.autoType
    semExpr c, dest, it
  it.typ = skipModifier(it.typ)
  commonType c, dest, it, beforeExpr, expected

proc semDeref*(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let beforeExpr = dest.len
  let info = it.n.info
  let expected = it.typ
  var arg = Item(typ: c.types.autoType)
  copyInto dest, it.n:
    arg.n = it.n
    semExpr c, dest, arg
    it.n = arg.n
  let t = skipModifier(arg.typ)
  case t.typeKind
  of RefT, PtrT:
    it.typ = t
    inc it.typ # get to base type
  of NoType, ErrT, AtT, AndT, OrT, NotT, ProcT, FuncT, IteratorT, ConverterT, MethodT, MacroT,
     TemplateT, ObjectT, EnumT, ProctypeT, IT, UT, FT, CT, BoolT, VoidT, ArrayT, VarargsT,
     StaticT, TupleT, ClosureTupleT, OnumT, AnumT, MutT, OutT, LentT, SinkT, OwnedT, NiltT, ConceptT,
     DistinctT, ItertypeT, RangetypeT, UarrayT, SetT, AutoT, SymkindT, TypekindT, TypedescT,
     UntypedT, TypedT, CstringT, PointerT, OrdinalT, PluginCallT:
    c.buildErr dest, info, "invalid type for deref: " & typeToString(t)
  commonType c, dest, it, beforeExpr, expected

proc semFailed*(c: var SemContext; dest: var TokenBuf; it: var Item) =
  # It is not yet clear how this should work.
  let beforeExpr = dest.len
  let expected = it.typ
  copyInto dest, it.n:
    var arg = Item(n: it.n, typ: c.types.autoType)
    semExpr c, dest, arg
    it.n = arg.n
  it.typ = c.types.boolType
  commonType c, dest, it, beforeExpr, expected

proc semAddr*(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let beforeExpr = dest.len
  let expected = it.typ
  var arg = Item(typ: c.types.autoType)
  copyInto dest, it.n:
    let beforeArg = dest.len
    arg.n = it.n
    semExpr c, dest, arg
    it.n = arg.n
    let a = cursorAt(dest, beforeArg)
    # `UarrayT` admits internal-only aconstr literals such as
    # `(aconstr (uarray T) e1 …)` emitted by exprexec's ptr-to-nif rule;
    # `addr` then wraps them into a pointer that hexer's nifcgen hoists to
    # an anonymous module-level static. Users can't normally produce a
    # `UarrayT`-typed value (it's a size-unknown internal type), so this
    # arm doesn't widen the addr-of-literal surface for hand-written code.
    if isAddressable(a) or arg.typ.typeKind in {MutT, LentT, UarrayT}:
      discard
    else:
      # the error keeps the operand: checking this `addr` again (a subscript
      # does) finds the error inside and does not wrap it a second time
      c.buildErrAt dest, beforeArg, "invalid expression for `addr` operation: " & asNimCode(a)

  var base = skipModifier(arg.typ)
  if base.typeKind in RoutineTypes - {ProctypeT, ItertypeT}:
    var buf = createTokenBuf(16) # a proc literal's declaration: its proc type
    base = semLocalType(c, buf, base)
  it.typ = ptrTypeOf(c, dest, base)
  commonType c, dest, it, beforeExpr, expected

proc semSizeof*(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let beforeExpr = dest.len
  let expected = it.typ
  let info = it.n.info
  var err = default(TypeError)
  copyInto dest, it.n:
    # handle types
    let typeStart = dest.len
    semLocalTypeImpl c, dest, it.n, InLocalDecl
    err = checkTypeAllowed(cursorAt(dest, typeStart), PosSizeof, ProcY)
  if not cursorIsNil(err.bad):
    # a type class, `void`, `var T`, ...: no size (nimony-bugs-llms#750)
    dest.shrink beforeExpr
    c.buildErr dest, info, err.msg
  it.typ = c.types.intType
  commonType c, dest, it, beforeExpr, expected

proc semCanFormCycles*(c: var SemContext; dest: var TokenBuf; it: var Item) =
  ## `(canFormCycles T)`: stays a node until `derefs` folds it, the lifter
  ## being the one that knows what the cycle collector traces.
  let beforeExpr = dest.len
  let expected = it.typ
  copyInto dest, it.n:
    semLocalTypeImpl c, dest, it.n, InLocalDecl
  it.typ = c.types.boolType
  commonType c, dest, it, beforeExpr, expected

proc hasHook(c: var SemContext; s: SymId): bool =
  ## Any hook at all: a `=copy` or `=dup` alone must run too (#3090).
  let hooks = hooksOf(c, s)
  for op in low(AttachedOp)..high(AttachedOp):
    if hooks.a[op] != NoSymId: return true
  result = false

proc needsHooks(c: var SemContext; t: TypeCursor; depth: int): bool =
  ## Does a value of type `t` have a hook, its own or a field's, or own
  ## something its `=destroy` must release? The lifter's `isTrivial` answers
  ## the same question after sem; `when` needs the answer now. Unknown shapes
  ## answer yes.
  if depth > 50: return true
  case t.kind
  of Symbol:
    let s = t.symId
    let origin = skipTypeInstSym(s)
    if hasHook(c, s) or (origin != s and hasHook(c, origin)):
      return true
    let res = tryLoadSym(s)
    if res.status != LacksNothing or res.decl.symKind != TypeY: return true
    let decl = asTypeDecl(res.decl)
    if decl.isGeneric: return true
    result = needsHooks(c, decl.body, depth + 1)
  of TagLit:
    case t.typeKind
    of IntT, UIntT, FloatT, BoolT, CharT, PtrT, MutT, OutT, LentT, SetT,
       EnumT, HoleyEnumT, AnumT, VoidT, CstringT, PointerT, OrdinalT,
       UarrayT, RangetypeT:
      result = false
    of RoutineTypes:
      result = procHasPragma(t, ClosureP)
    of RefT, OwnedT:
      result = true
    of SinkT, ArrayT, DistinctT:
      result = needsHooks(c, t.childCursor, depth + 1)
    of ObjectT:
      var n = t
      inc n                                   # the `(object` token
      if n.kind != DotToken and needsHooks(c, n, depth + 1): return true
      skip n                                  # the base type
      var iter = initObjFieldIter()
      result = false
      while nextField(iter, n):
        let field = takeLocal(n, SkipFinalParRi)
        if not hasPragma(field.pragmas, CursorP) and
            needsHooks(c, field.typ, depth + 1):
          return true
    of TupleT:
      var n = sub(t)
      result = false
      while n.hasMore:
        if needsHooks(c, getTupleFieldType(n), depth + 1): return true
        skip n
    else:
      result = true
  else:
    result = true

proc semSupportsCopyMem*(c: var SemContext; dest: var TokenBuf; it: var Item) =
  ## `(supportsCopyMem T)`: folded here, as soon as `T` is known, because its
  ## use is `when not supportsCopyMem(T): {.error.}`. In a generic it stays a
  ## node until the instance has a concrete `T`.
  let beforeExpr = dest.len
  let expected = it.typ
  let info = it.n.info
  copyInto dest, it.n:
    semLocalTypeImpl c, dest, it.n, InLocalDecl
  var known = false
  var answer = false
  var typ = cursorAt(dest, beforeExpr)
  inc typ                                 # into `(supportsCopyMem`
  if c.inGenericDefinition == 0 and not containsGenericParams(typ):
    known = true
    answer = not needsHooks(c, typ, 0)
  endRead(typ)
  if known:
    dest.shrink beforeExpr
    dest.addParLe(if answer: TrueX else: FalseX, info)
    dest.addParRi()
  it.typ = c.types.boolType
  commonType c, dest, it, beforeExpr, expected

proc semInclExcl*(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let info = it.n.info
  copyInto dest, it.n:
    let typeStart = dest.len
    semLocalTypeImpl c, dest, it.n, InLocalDecl
    let typ = typeToCursor(c, dest, typeStart)
    var op = Item(n: it.n, typ: typ)
    semExpr c, dest, op
    if op.typ.typeKind == SetT:
      inc op.typ
    else:
      c.buildErr dest, info, "expected set type"
    semExpr c, dest, op
    it.n = op.n
  producesVoid c, dest, info, it.typ

proc semIncDec*(c: var SemContext; dest: var TokenBuf; it: var Item) =
  ## `(inc T x y?)` / `(dec T x y?)`: `x` is the location, of type `T`; the
  ## optional step is any ordinal.
  let info = it.n.info
  copyInto dest, it.n:
    let typeStart = dest.len
    semLocalTypeImpl c, dest, it.n, InLocalDecl
    let typ = typeToCursor(c, dest, typeStart)
    var x = Item(n: it.n, typ: typ)
    semExpr c, dest, x
    if x.n.hasMore:
      var y = Item(n: x.n, typ: c.types.autoType)
      semExpr c, dest, y
      x.n = y.n
    it.n = x.n
  producesVoid c, dest, info, it.typ

proc semSuccPred*(c: var SemContext; dest: var TokenBuf; it: var Item) =
  ## `(succ T x y?)` / `(pred T x y?)`: a value of type `T`, the optional step
  ## is any ordinal.
  let beforeExpr = dest.len
  var typ = default(TypeCursor)
  copyInto dest, it.n:
    let typeStart = dest.len
    semLocalTypeImpl c, dest, it.n, InLocalDecl
    typ = typeToCursor(c, dest, typeStart)
    var x = Item(n: it.n, typ: typ)
    semExpr c, dest, x
    if x.n.hasMore:
      var y = Item(n: x.n, typ: c.types.autoType)
      semExpr c, dest, y
      x.n = y.n
    it.n = x.n
  let expected = it.typ
  it.typ = typ
  commonType c, dest, it, beforeExpr, expected

proc semInSet*(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let info = it.n.info
  let beforeExpr = dest.len
  copyInto dest, it.n:
    let typeStart = dest.len
    semLocalTypeImpl c, dest, it.n, InLocalDecl
    let typ = typeToCursor(c, dest, typeStart)
    var op = Item(n: it.n, typ: typ)
    semExpr c, dest, op
    if op.typ.typeKind == SetT:
      inc op.typ
    else:
      c.buildErr dest, info, "expected set type"
    semExpr c, dest, op
    it.n = op.n
  let expected = it.typ
  it.typ = c.types.boolType
  commonType c, dest, it, beforeExpr, expected

proc semCardSet*(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let beforeExpr = dest.len
  copyInto dest, it.n:
    let typeStart = dest.len
    semLocalTypeImpl c, dest, it.n, InLocalDecl
    let typ = typeToCursor(c, dest, typeStart)
    var op = Item(n: it.n, typ: typ)
    semExpr c, dest, op
    it.n = op.n
  let expected = it.typ
  it.typ = c.types.intType
  commonType c, dest, it, beforeExpr, expected

proc semInstanceof*(c: var SemContext; dest: var TokenBuf; it: var Item) =
  type
    State = enum
      NoSubtype
      LacksRtti
      MaybeSubtype
      AlwaysSubtype

  let info = it.n.info
  let beforeExpr = dest.len
  let expected = it.typ
  var arg = Item(typ: c.types.autoType)
  var beforeType = 0
  var ok = MaybeSubtype
  copyInto dest, it.n:
    arg.n = it.n
    semExpr c, dest, arg
    it.n = arg.n
    # handle types
    beforeType = dest.len
    semLocalTypeImpl c, dest, it.n, InLocalDecl
    if c.inGenericDefinition == 0:
      let t = cursorAt(dest, beforeType)
      if t.isSymbol and arg.typ.isSymbol:
        let xtyp = arg.typ.symId
        let targetSym = t.symId
        ok = NoSubtype
        if xtyp == targetSym:
          # XXX report "always true" here
          ok = AlwaysSubtype
        else:
          let targetBase = skipTypeInstSym(targetSym)
          for xsubtype in inheritanceChain(xtyp):
            let subBase = skipTypeInstSym(xsubtype)
            if subBase == targetBase:
              ok = AlwaysSubtype
              break
        if ok == NoSubtype:
          let xBase = skipTypeInstSym(xtyp)
          for subtype in inheritanceChain(targetSym):
            let subBase = skipTypeInstSym(subtype)
            if xBase == subBase:
              ok = MaybeSubtype
              break
          if not hasRtti(xtyp):
            ok = LacksRtti
  case ok
  of MaybeSubtype, AlwaysSubtype:
    discard
  of NoSubtype, LacksRtti:
    let tstr = asNimCode(cursorAt(dest, beforeType))
    dest.shrink beforeExpr
    if ok == NoSubtype:
      c.buildErr dest, info, "type of " & asNimCode(arg.n) & " is never a subtype of " & tstr
    else:
      c.buildErr dest, info, "base type of " & asNimCode(arg.n) & " is " & tstr & " which lacks RTTI and cannot be used in an `of` check"
  it.typ = c.types.boolType
  commonType c, dest, it, beforeExpr, expected

proc semInternalTypeName*(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let beforeExpr = dest.len
  let info = it.n.info
  var typeName = ""
  var isGeneric = false
  copyInto dest, it.n:
    let typ = semLocalType(c, dest, it.n)
    if containsGenericParams(typ):
      isGeneric = true
    else:
      typeName = pool.symString(typ.symId)
  if not isGeneric:
    # only after `copyInto` closed its tag: shrinking away an open tag would
    # leave the close unmatched (nifcore's closeTag asserts)
    dest.shrink beforeExpr
    dest.addStrLit typeName, info
  let expected = it.typ
  it.typ = c.types.stringType
  commonType c, dest, it, beforeExpr, expected

proc semIs*(c: var SemContext; dest: var TokenBuf; it: var Item) =
  let beforeExpr = dest.len
  let info = it.n.info
  let orig = it.n
  var lhsExpr = orig
  inc lhsExpr
  var rhsExpr = lhsExpr
  skip rhsExpr
  var lhs = Item(typ: c.types.autoType)
  var rhs = default(TypeCursor)
  it.n.into:
    lhs.n = it.n
    semExpr c, dest, lhs
    it.n = lhs.n
    if lhs.typ.typeKind == TypedescT:
      inc lhs.typ

    if it.n.exprKind == TupconstrX:
      it.n.peekInto:
        rhs = semLocalType(c, dest, it.n, InGenericConstraint)
    else:
      rhs = semLocalType(c, dest, it.n, InGenericConstraint) # a type class, as a constraint
  dest.shrink beforeExpr # delete LHS and RHS
  if containsGenericParams(lhs.typ) or containsGenericParams(rhs):
    # Keep the unpreprocessed operand expressions so template/generic
    # instantiation can substitute formals and re-run `semIs`. Defer whenever
    # `inGeneric > 0` too: in template bodies operands can still be `untyped`,
    # which would make `containsGenericParams` false and wrongly fold to `false`.
    dest.addParLe(orig.cursorTagId, orig.info)
    dest.addSubtree lhsExpr
    dest.addSubtree rhsExpr
    dest.addParRi()
  else:
    var m = createMatch(addr c)
    let matched =
      if isTypeclassConstraint(rhs):
        var formal = rhs
        matchesConstraint(m, formal, lhs.typ)
      else:
        typematch m, rhs, lhs
        isMatchForIs(m, rhs)
    if matched:
      dest.addParPair(TrueX, info)
    else:
      dest.addParPair(FalseX, info)
  let expected = it.typ
  it.typ = c.types.boolType
  commonType c, dest, it, beforeExpr, expected
