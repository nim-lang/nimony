# included in sem.nim

const LocalSigKinds = {LetY, VarY, GletY, GvarY, TletY, TvarY}
  ## let/var-family locals that get a signature-phase pass at toplevel
  ## (explicit-type only). See `localSigGuard` / nim-lang/nimony#1974.

proc writtenSignature(n: Cursor): TokenBuf =
  ## The generic params, params and return type of a routine as written in
  ## the source. `n` is the routine's input positioned at its generic params.
  ## Forward declarations are matched with their implementations by these
  ## tokens, not by the types they denote: `MyInt` and `int` differ even
  ## when `MyInt = int`. See doc/language.md, "Forward declarations".
  result = createTokenBuf(32)
  var n = n
  result.addParLe(StmtsS, n.info)
  for i in 0..2:
    result.takeTree n
  result.addParRi()

proc addForwardDecl(c: var SemContext; symId: SymId; kind: SymKind; info: NifLineInfo;
                    signature: sink TokenBuf) =
  ## Register a forward declaration candidate.
  c.forwardDeclsByName.mgetOrPut(symToIdent(symId), @[]).add symId
  # `currentScope` is the routine's parameter scope here
  c.forwardDecls[symId] = ForwardDecl(kind: kind, info: info, scope: c.currentScope.up,
                                      signature: signature, implemented: isImplementedForwardDecl(c, symId))

proc implementedForwardDecl(c: var SemContext; n: Cursor; kind: SymKind): SymId =
  ## The forward declaration that the routine `n` of `kind`, at its name and
  ## not checked yet, implements: one of `kind` in the current scope whose generic params,
  ## params and return type are written with the same tokens.
  result = NoSymId
  var n = n
  if n.isSymbolDef: return
  let lit = takeIdent(n)
  if lit == StrId(0) or not c.forwardDeclsByName.hasKey(lit): return
  skip n # export marker
  skip n # pattern
  let inputSignature = n
  for _ in 1..5: skip n # generic params, params, return type, pragmas, effects
  if n.isDotToken: return # no body
  var signature = writtenSignature(inputSignature)
  for sym in c.forwardDeclsByName.getOrDefault(lit):
    let fwd = addr c.forwardDecls.getOrQuit(sym)
    if not fwd.implemented and fwd.kind == kind and fwd.scope == c.currentScope and
        sameTreesButIgnoreSymIds(readonlyCursorAt(fwd.signature, 0),
                                 beginRead(signature)):
      return sym

func nextSibling(n: Cursor): Cursor {.inline.} =
  result = n
  skip result

proc isTrailingRetOf(n: Cursor; res: SymId): bool =
  ## `n` is the `(ret result)` that `addReturnResult` appended: the body's last
  ## statement, returning the symbol `res`.
  result = false
  if n.stmtKind == RetS and isLastSon(n):
    var x = n
    inc x
    result = x.kind == Symbol and x.symId == res

proc processBodyStatements(c: var SemContext; dest: var TokenBuf; it: var Item;
                           lastSonInfo: var NifLineInfo; beforeLastSon: var int) =
  ## Process all statements in the proc body, treating the last one as an
  ## expression unless it cannot be the routine's value. Stops in front of
  ## the trailing `(ret result)` of a body that was sem-checked once already;
  ## the caller processes it.
  ##
  ## Such a body (a routine declared in a template, which is checked when the
  ## template is defined and again where it is expanded) starts with its
  ## `(result ...)` declaration and ends with `(ret result)`. Its value is the
  ## statement before that `ret`: `proc g(): string = $v` with an untyped `v`
  ## could not be turned into `result = $v` the first time (nimony#2906).
  var oldRes = SymId(0)
  # The tail of a routine that returns nothing, or of an iterator (which
  # produces its values with `yield`), is not the routine's value.
  let returnType = c.routine.returnType
  let tailIsStmt = c.routine.kind == IteratorY or classifyType(c, returnType) == VoidT
  while it.n.hasMore:
    if it.n.stmtKind == ResultS and c.routine.resId == SymId(0) and oldRes == SymId(0):
      var d = it.n
      inc d
      if d.kind == SymbolDef: oldRes = d.symId
      let declPos = dest.len
      semStmt c, dest, it.n, false
      var decl = cursorAt(dest, declPos)
      if decl.stmtKind == ResultS:
        inc decl
        if decl.kind == SymbolDef: c.routine.resId = decl.symId
      endRead decl
    elif isTailStmt(it.n) and tailIsStmt:
      # Then the body is a statement list, its last son included: it gets
      # the discard rule like every other statement.
      beforeLastSon = dest.len
      lastSonInfo = it.n.info
      semStmt c, dest, it.n, false
      it.typ = c.types.voidType
    elif isTailStmt(it.n):
      beforeLastSon = dest.len
      lastSonInfo = it.n.info
      # The last expression is the routine's result, so like `return` it is
      # checked against the return type. Only for sum type constructors: the
      # last statement may also be `result = ...` or another statement without
      # a value, which an expected type would reject.
      if c.routine.kind != TemplateY and c.routine.resId != SymId(0) and
          yieldsSumTypeConstr(c, it.n):
        it.typ = c.routine.returnType
      semExpr c, dest, it, {AllowEmpty}
    elif oldRes != SymId(0) and it.n.exprKind != NoExpr and
        isTrailingRetOf(nextSibling(it.n), oldRes):
      # Only a bare expression: a body checked before turned every typed tail
      # into `result = x`, and a statement there (`{.assume: ...}`) stays one.
      beforeLastSon = dest.len
      lastSonInfo = it.n.info
      semExpr c, dest, it, {AllowEmpty}
      break
    else:
      semStmt c, dest, it.n, false

proc handleTemplateReturnType(c: var SemContext; dest: var TokenBuf; it: var Item;
                              lastSonInfo: NifLineInfo; beforeLastSon: int) =
  ## Handle return type checking for templates.
  case c.routine.returnType.typeKind
  of UntypedT:
    discard "ok"
  of VoidT:
    let returnType = c.routine.returnType
    typecheck(c, dest, lastSonInfo, it.typ, returnType)
  of NoType, ErrT, AtT, AndT, OrT, NotT, ProcT, FuncT, IteratorT, ConverterT, MethodT, MacroT,
     TemplateT, ObjectT, EnumT, ProctypeT, IT, UT, FT, CT, BoolT, PtrT, ArrayT, VarargsT,
     StaticT, TupleT, ClosureTupleT, OnumT, AnumT, RefT, MutT, OutT, LentT, SinkT, OwnedT, NiltT, ConceptT,
     DistinctT, ItertypeT, RangetypeT, UarrayT, SetT, AutoT, SymkindT, TypekindT, TypedescT,
     TypedT, CstringT, PointerT, OrdinalT, PluginCallT:
    let returnType = c.routine.returnType
    commonType c, dest, it, beforeLastSon, returnType

proc handleProcReturnType(c: var SemContext; dest: var TokenBuf; it: var Item;
                          lastSonInfo: NifLineInfo; beforeLastSon: int) =
  ## Handle return type for regular procedures, transforming `expr` to `result = expr` if needed.
  let returnType = c.routine.returnType
  if classifyType(c, it.typ) in {VoidT, UntypedT}:
    discard "ok"
  elif c.routine.resId != SymId(0):
    commonType c, dest, it, beforeLastSon, returnType
    # nifcore cannot splice an unbalanced `(asgn resId` open; collect the
    # last-son subtree, drop it, and re-emit it wrapped in `(asgn resId …)`.
    var lastSon = createTokenBuf(dest.len - beforeLastSon + 2)
    var lastSonN = cursorAt(dest, beforeLastSon)
    lastSon.addUnstructured lastSonN
    # Drop the rc before rewinding: a live cursor turns `shrink` into a full
    # copy of `dest`.
    endRead lastSonN
    dest.shrink beforeLastSon
    dest.addParLe(AsgnS, lastSonInfo)
    dest.addSymUse(c.routine.resId, lastSonInfo)
    var reemit = cursorAt(lastSon, 0)
    dest.addUnstructured reemit
    endRead reemit
    dest.addParRi()
  else:
    commonType c, dest, it, beforeLastSon, returnType

proc semProcBody(c: var SemContext; dest: var TokenBuf; itB: var Item) =
  ## Consumes the rest of the body's `(stmts)` scope; the caller entered it
  ## and closes it (see `withProcBody`).
  var it = Item(n: itB.n, typ: c.types.autoType)
  var lastSonInfo = itB.n.info
  var beforeLastSon = dest.len
  processBodyStatements(c, dest, it, lastSonInfo, beforeLastSon)
  if c.routine.kind == TemplateY:
    handleTemplateReturnType(c, dest, it, lastSonInfo, beforeLastSon)
  else:
    handleProcReturnType(c, dest, it, lastSonInfo, beforeLastSon)
  while it.n.hasMore:
    semStmt c, dest, it.n, false # the trailing `(ret result)`, if any
  itB.n = it.n


proc exportMarkerBecomesNifTag(c: var SemContext; dest: var TokenBuf; insertPos: int; crucial: CrucialPragma) =
  assert crucial.magic.len > 0
  let info = readonlyCursorAt(dest, insertPos).info

  # built through `add` so the tree is properly sealed — a raw token array
  # carries no jump and `replace` would splice a broken subtree
  var nifTag = createTokenBuf(4)
  nifTag.addParLe(globalTags.registerTag(crucial.magic), info)
  if crucial.bits != 0:
    nifTag.addIntLit(crucial.bits, info)
  nifTag.addParRi(info)
  dest.replace cursorAt(nifTag, 0), insertPos

proc semLocalValue(c: var SemContext; dest: var TokenBuf; it: var Item; crucial: CrucialPragma;
                   kind: SymKind) =
  if ThreadvarP in crucial.flags:
    c.buildErr dest, it.n.info, "a `threadvar` cannot have an init value"
    skip it.n
  elif kind in {ParamY, StaticParamY}:
    let outer = c.paramDefaultScope
    c.paramDefaultScope = c.currentScope
    semExpr c, dest, it
    c.paramDefaultScope = outer
  else:
    semExpr c, dest, it

proc isStaticHead(n: Cursor): bool =
  ## `n` is the `static` identifier, or the `static` magic that an untyped
  ## template or generic body already bound it to.
  if n.isIdent:
    result = pool.strings[n.strId] == "static"
  elif n.isSymbol:
    let res = tryLoadSym(n.symId)
    result = res.status == LacksNothing
    if result:
      var decl = res.decl
      inc decl # the symbol kind
      inc decl # the name; a magic is in the export marker slot
      result = decl.exprKind == StaticX
  else:
    result = false

proc isStaticConstraint(n: Cursor): bool =
  ## Detects the `static[T]` / `static T` / bare `static` constraint forms of a
  ## parameter before semchecking: nifler keeps `static` as a plain identifier,
  ## giving `(at static T)` for `static[T]` and `(cmd static T)` for the prefix
  ## form `static T`. A `(static T)` type is accepted as well.
  if n.typeKind == StaticT: return true
  var n = n
  if n.exprKind in {AtX, CmdX}: inc n
  isStaticHead(n)

proc isStaticSugarHead(n: Cursor): bool =
  ## True when the `AtX`/`CmdX` cursor `n` is the `static[T]` / `static T`
  ## sugar, i.e. its head is `static` — as opposed to an
  ## already-desugared element type that is itself an invocation such as
  ## `Shape[N]` (`(at Shape N)`).
  var head = n
  inc head # past `at`
  result = isStaticHead(head)

proc reportTypeNotAllowed(c: var SemContext; dest: var TokenBuf; t: Cursor;
                          pos: TypePos; routine: SymKind; typeStart: int;
                          info: NifLineInfo): bool =
  ## Replaces the type at `typeStart` with an error when `t` may not be used at
  ## `pos` (see `typeallowed`).
  let err = checkTypeAllowed(t, pos, routine)
  result = not cursorIsNil(err.bad)
  if result:
    let msg = err.msg
    dest.shrink typeStart
    c.buildErr dest, info, msg

proc semStaticElemType(c: var SemContext; dest: var TokenBuf; n: var Cursor) =
  ## The element type `T` of `static[T]`: no `set` (see `typeallowed`).
  let typeStart = dest.len
  let info = n.info
  discard semLocalType(c, dest, n)
  discard reportTypeNotAllowed(c, dest, readonlyCursorAt(dest, typeStart),
                               PosStatic, c.routine.kind, typeStart, info)

proc semStaticTypevarType(c: var SemContext; dest: var TokenBuf; n: var Cursor) =
  ## Sem the element type of a value generic parameter (`N: static[int]`). The
  ## type slot of the resulting `staticTypevar` holds the plain element type;
  ## a `static` wrapper never enters the checked type system (issue #2089).
  let info = n.info
  if n.typeKind == StaticT:
    n.into:
      if not n.hasMore:
        c.buildErr dest, info, "`static` requires an explicit element type, e.g. `static[int]`"
      else:
        semStaticElemType c, dest, n
  elif n.exprKind in {AtX, CmdX} and isStaticSugarHead(n):
    # the `static[T]` sugar: nifler renders it as `(at static T)`. An `AtX` whose
    # head is *not* the `static` identifier is an already-desugared element type
    # that is itself a generic instantiation (e.g. `Shape[N]` -> `(at Shape N)`),
    # handled by the `else` branch below.
    n.into:
      skip n # the `static` identifier
      if not n.hasMore:
        c.buildErr dest, info, "`static` requires an explicit element type, e.g. `static[int]`"
      else:
        semStaticElemType c, dest, n
        if n.hasMore:
          c.buildErr dest, info, "`static` takes a single element type"
          while n.hasMore: skip n
  elif isStaticHead(n):
    # bare `static`
    skip n
    c.buildErr dest, info, "`static` requires an explicit element type, e.g. `static[int]`"
  else:
    # already desugared (re-semming a `staticTypevar` declaration): the slot
    # holds the plain element type
    semStaticElemType c, dest, n

func parseDefineInt(s: string; value: var int64): bool =
  ## `strutils.parseBiggestInt` already rejects everything that needs rejecting
  ## here -- trailing junk, an empty string, and a value too large for an
  ## `int64` (`parseutils` hands that back as a negative length, which
  ## `parseBiggestInt` turns into `ValueError`) -- while accepting a sign and `_`
  ## separators the way an integer literal is written. It is `.raises`, and the
  ## `try` is what keeps that contained instead of spreading through sem.
  try:
    value = parseBiggestInt(s)
    result = true
  except:
    result = false

proc semDefineOverride(c: var SemContext; dest: var TokenBuf; it: var Item;
                       crucial: CrucialPragma; name: StrId): bool =
  ## `{.intdefine.}` / `{.booldefine.}` / `{.strdefine.}`: when the key is given
  ## on the command line the written initializer is dropped and the command-line
  ## value takes its place. The replacement goes through the ordinary
  ## const-expression path, so the constant's declared type still applies and a
  ## narrower type still range-checks.
  ##
  ## Returns whether it replaced the initializer; an unset key leaves the
  ## written default alone, which is the whole point of the feature.
  let pk =
    if IntdefineP in crucial.flags: IntdefineP
    elif BooldefineP in crucial.flags: BooldefineP
    elif StrdefineP in crucial.flags: StrdefineP
    else: NoPragma
  if pk == NoPragma: return false
  if it.n.exprKind == ErrX:
    # A const declaration is sem'd twice (signatures, then bodies) and the
    # second pass reads the first pass's output. If that output is an error --
    # the value did not fit the declared type -- overriding again would `skip`
    # the error node away and the diagnostic with it. Leave it to the ordinary
    # path, which reports it exactly as it does for a written literal.
    return false
  let key = if crucial.defineKey.len > 0: crucial.defineKey else: pool.strings[name]
  var val = ""
  if not c.g.config.defineValue(key, val): return false

  let info = it.n.info
  var lit = createTokenBuf(4)
  case pk
  of IntdefineP:
    var num = 0'i64
    if not parseDefineInt(val, num):
      c.buildErr dest, info, "`-d:" & key & "` is not an integer: " & val
      skip it.n
      return true
    lit.addIntLit(num, info)
  of StrdefineP:
    lit.addStrLit(val, info)
  else:
    # A bare `-d:key` means `true`, as in Nim.
    var b = true
    case val.normalize
    of "", "true", "on", "1": b = true
    of "false", "off", "0": b = false
    else:
      c.buildErr dest, info, "`-d:" & key & "` is not a boolean: " & val
      skip it.n
      return true
    lit.addParLe(if b: TrueX else: FalseX, info)
    lit.addParRi()

  skip it.n # the written initializer is replaced, not evaluated
  # Drive the original `Item` over the synthesized literal rather than a copy:
  # `it.typ` is a cursor, and a copy of it does not take part in the buffer's
  # refcounting the same way, which silently turned the expected type into
  # `auto` and let an out-of-range value through.
  let resume = it.n
  it.n = beginRead(lit)
  withNewScope c:
    semConstExpr c, dest, it
  it.n = resume
  return true

func isInferredRoutineType(n: Cursor): bool =
  ## The type slot of a local that was checked before holds the routine
  ## declaration its value is, `let f = proc () = ...`: no one writes that,
  ## the type was inferred. Checking it again as a type would turn it into a
  ## nameless `(proc . . . .)` (a routine declared in a template is checked at
  ## the definition and again at the expansion, nimony#2906); infer it again
  ## from the value instead, which names the routine of this expansion.
  n.typeKind in {ProcT, FuncT, IteratorT, ConverterT, MethodT} and
    n.childCursor.isSymbolDef

proc isTypeclassParamType(typ: Cursor; routine: SymKind): bool =
  ## A parameter type that would make its routine an implicit generic: a bare
  ## type class (`enum`, `typedesc`), or for a routine that is compiled (not a
  ## template or macro, where it is a mere constraint on the argument) a
  ## union/intersection/negation class such as `int or float`, a named one
  ## like `SomeInteger` (#3135) or a concept.
  typ.typeKind == TypekindT or (routine notin {TemplateY, MacroY} and isTypeClass(typ))

proc implicitTypevar(c: var SemContext; cls: SymId; constraint: Cursor; info: NifLineInfo): SymId =
  ## The typevar a type class parameter type declares for the routine; the
  ## one already declared for the same named type class `cls`.
  result = NoSymId
  for i in 0 ..< c.routine.implicitTypevars.len:
    let (prev, tv) = c.routine.implicitTypevars[i]
    if cls != NoSymId and prev == cls: result = tv
  if result == NoSymId:
    var input = createTokenBuf(8)
    input.addParLe TypevarU, info
    input.addIdent pool.strings.getOrIncl("`T" & $c.routine.implicitTypevars.len), info
    input.addDotToken info # export marker
    input.addDotToken info # pragmas
    input.addSubtree constraint
    input.addDotToken info # default
    input.addParRi info
    var n = beginRead(input)
    var decl = createTokenBuf(8)
    semLocal c, decl, n, TypevarY # declares and publishes it
    result = readonlyCursorAt(decl, 0).childCursor.symId
    if c.routine.implicitTypevars.len == 0:
      inc c.routine.inGeneric
      inc c.inGenericDefinition
    c.routine.implicitTypevars.add (cls, result)

proc implicitGenericParam(c: var SemContext; dest: var TokenBuf; written, typ: Cursor;
                          typeStart: int; info: NifLineInfo): Cursor =
  ## `implicitGenerics`: a parameter type that is a type class, also under
  ## `var`/`out`/`sink`, becomes a typevar constrained by it, as if written
  ## with a `[T]` section. Parameters naming the same type class (`SomeInteger`,
  ## `system.SomeInteger`, a concept) share the typevar.
  result = typ
  let wrapper = typ.typeKind
  let isWrapped = wrapper in {MutT, OutT, SinkT}
  let cls = if isWrapped: typ.childCursor else: typ
  let isTypedesc = cls.typeKind == TypekindT and cls.childCursor.typeKind == TypedescT
  if not isTypedesc and isTypeClass(cls):
    let name = if isWrapped and written.typeKind == wrapper: written.childCursor else: written
    let key =
      if cls.isSymbol: cls.symId
      elif name.isIdent or name.isSymbol or name.exprKind == DotX: c.inlinedAlias
      else: NoSymId
    let tv = implicitTypevar(c, key, cls, info)
    dest.shrink typeStart
    if isWrapped: dest.addParLe(wrapper, info)
    dest.addSymUse tv, info
    if isWrapped: dest.addParRi info
    result = typeToCursor(c, dest, typeStart)

proc addImplicitTypevars(c: var SemContext; dest: var TokenBuf; typevarsAt: int) =
  ## The typevars the parameters declared join the routine's `(typevars …)`:
  ## from here on, and in the next phase, it is an ordinary generic routine.
  var tv = createTokenBuf(16)
  let explicit = readonlyCursorAt(dest, typevarsAt)
  if explicit.isDotToken:
    tv.addParLe TypevarsU, explicit.info
  else:
    tv.addSubtree explicit
    tv.reopenLastTree 0
  for i in 0 ..< c.routine.implicitTypevars.len:
    tv.addSubtree tryLoadSym(c.routine.implicitTypevars[i][1]).decl
  tv.addParRi()
  dest.replace cursorAt(tv, 0), typevarsAt

proc hasMagicPragma(n: Cursor): bool =
  ## Peeks at a routine's not yet semchecked pragmas for `magic`: its
  ## parameters are checked before its pragmas are.
  result = false
  if n.substructureKind == PragmasU:
    var p = sub(n)
    while p.hasMore and not result:
      var k = p
      if k.substructureKind == KvU or k.exprKind == CallX: inc k
      result = pragmaKind(k) == MagicP
      skip p

proc checkLocalTypeAllowed(c: var SemContext; dest: var TokenBuf; typ: var TypeCursor;
                           typeStart: int; info: NifLineInfo; kind: SymKind) =
  let pos =
    case kind
    of ParamY: PosParam
    of FldY, GfldY: PosField
    else: PosLocal
  if pos == PosParam and c.routine.isMagic: return
  if reportTypeNotAllowed(c, dest, typ, pos, c.routine.kind, typeStart, info):
    typ = typeToCursor(c, dest, typeStart)

func isRoutineGlobal(c: var SemContext; kind: SymKind; crucial: CrucialPragma): bool =
  ## A `var x {.global.}` or `{.threadvar.}` inside a routine: one location for
  ## the whole program (or thread), which xelim moves to module scope
  ## (`xelim.trLocal`). A template's expansion brings it back as the
  ## `gvar`/`glet`/`tvar`/`tlet` its definition was tagged with.
  kind in LocalSigKinds and {GlobalP, ThreadvarP} * crucial.flags != {} and
    c.currentScope.kind != ToplevelScope

proc firstLocalUse(n: Cursor; defined: var HashSet[SymId]): Cursor =
  ## The first use in `n` of a local that `n` does not declare itself, or nil.
  result = default(Cursor)
  case n.kind
  of SymbolDef:
    defined.incl n.symId
  of Symbol:
    if pool.symIsLocal(n.symId) and not defined.contains(n.symId):
      result = n
  of TagLit:
    var child = sub(n)
    while child.hasMore and cursorIsNil(result):
      result = firstLocalUse(child, defined)
      skip child
  else: discard

proc checkRoutineGlobalInit(c: var SemContext; dest: var TokenBuf; typePos: int) =
  ## The initializer runs once at module scope, where the routine's locals and
  ## parameters do not exist.
  var n = cursorAt(dest, typePos)
  skip n # the type
  let valuePos = cursorToPosition(dest, n)
  var defined = initHashSet[SymId]()
  let use = firstLocalUse(n, defined)
  var culprit = NoSymId
  var info = NoLineInfo
  if not cursorIsNil(use):
    culprit = use.symId
    info = use.info
  endRead n
  if culprit != NoSymId:
    # the error replaces the value so the declaration keeps its arity
    dest.shrink valuePos
    c.buildErr dest, info, "the initializer of a `.global` variable cannot refer to the local `" &
      pool.symBasename(culprit) & "`"

proc checkDeclaredType(c: var SemContext; dest: var TokenBuf; written, typ: TypeCursor;
                       typeStart: int; info: NifLineInfo; kind: SymKind): TypeCursor =
  ## The checks of a declared type `typ` (at `typeStart` in `dest`), written
  ## as `written` at the declaration or given by `using`.
  result = typ
  if kind == ParamY and c.currentScope == c.routine.paramScope:
    result = implicitGenericParam(c, dest, written, result, typeStart, info)
  if kind == ParamY and isTypeclassParamType(result, c.routine.kind):
    # A bare type class as a parameter type. `typedesc` is a meta type like
    # `untyped`/`typed` and only a template or macro may take it; any other
    # use would be an implicit generic, which only `implicitGenerics` has.
    let isMetaType = result.typeKind == TypekindT and
      result.childCursor.typeKind == TypedescT
    if not isMetaType or c.routine.kind notin {TemplateY, MacroY}:
      let what = asNimCode(written)
      dest.shrink typeStart
      if isMetaType:
        c.buildErr dest, info, "a bare 'typedesc' parameter is only valid for templates and macros; use an explicit generic parameter such as `proc f[T](x: typedesc[T])`"
      else:
        c.buildErr dest, info, "type class '" & what & "' cannot be used as a parameter type; use an explicit generic parameter such as `proc f[T: " & what & "](x: T)`"
      result = typeToCursor(c, dest, typeStart)
  if kind notin {ResultY, PatternvarY} and result.typeKind != ErrT:
    checkLocalTypeAllowed c, dest, result, typeStart, info, kind

proc hasStaticInit(n: Cursor): bool =
  ## Whether a global with the initializer `n` starts out as static data and
  ## needs no code at startup. A conservative subset of
  ## `lengcgen.isStaticInitValue`: a scalar literal.
  case n.kind
  of IntLit, UIntLit, FloatLit, CharLit:
    result = true
  of TagLit:
    result = n.exprKind in {TrueX, FalseX}
  else:
    result = false

proc semLocal(c: var SemContext; dest: var TokenBuf; n: var Cursor; kind: SymKind) =
  var kind = kind
  if kind == TypevarY:
    # `N: static[int]` declares a *value* generic parameter. Detect the
    # `static` constraint before the symbol is declared so that both the
    # symbol kind and the declaration tag become `staticTypevar`.
    var constraint = n
    inc constraint # tag
    skip constraint # name
    skip constraint # export marker
    skip constraint # pragmas
    if isStaticConstraint(constraint):
      kind = StaticTypevarY
  elif kind == ParamY:
    # `x: static[int]` declares a *constant parameter*: the call-site argument
    # must be a constant expression. The type slot holds the plain element
    # type; the static-ness lives in the `staticParam` tag.
    var typ = n
    inc typ # tag
    skip typ # name
    skip typ # export marker
    skip typ # pragmas
    if isStaticConstraint(typ):
      kind = StaticParamY
  let declStart = dest.len
  let entryCursor = n  # saved for the signature-phase rollback below
  dest.addParLe(n.cursorTagId, n.info)
  var delayed = default(DelayedSym)
  var crucial = default(CrucialPragma)
  n.into:
    delayed = handleSymDef(c, dest, n, kind) # 0
    let beforeExportMarker = dest.len
    wantExportMarker c, dest, n # 1
    crucial = CrucialPragma(sym: delayed.s.name)
    let beforePragmas = dest.len
    let pragmasInfo = n.info
    semPragmas c, dest, n, crucial, kind # 2
    if kind in {VarY, LetY} and c.currentScope.kind != ToplevelScope and
        c.routine.kind notin {TemplateY, MacroY} and # checked where it expands
        {ImportcP, ImportcppP, ImportjsP, ExportcP} * crucial.flags != {} and
        {GlobalP, ThreadvarP} * crucial.flags == {}:
      # the C variable is not this routine's storage (nimony-bugs-llms#521)
      dest.shrink beforePragmas
      dest.addParLe PragmasU, pragmasInfo # an error in its list stays as it is when re-checked
      c.buildErr dest, pragmasInfo, "an importc/exportc variable must be global: " &
        "declare it at module level or as a `let` with `{.global.}`"
      dest.addParRi()
    if crucial.magic.len > 0:
      exportMarkerBecomesNifTag c, dest, beforeExportMarker, crucial
    let routineGlobal = isRoutineGlobal(c, kind, crucial)
    if routineGlobal and delayed.status == OkNew and pool.symIsLocal(delayed.s.name):
      # xelim moves it to module scope (`xelim.trLocal`), where it needs a
      # module-unique name like any global (#3158, #3167).
      delayed.s.name = newSymId(c, delayed.s.name, forceGlobal = true)
      setSymIdAt(dest, delayed.s.pos, delayed.s.name)
    if delayed.status == OkExistingFresh and InjectP in crucial.flags:
      # symbol is injected, add it to scope
      delayed.status = OkNew

    var beforeType = -1

    case kind
    of TypevarY:
      discard semLocalType(c, dest, n, InGenericConstraint)
      wantDot c, dest, n, "a generic parameter cannot have a default value"
    of StaticTypevarY:
      semStaticTypevarType c, dest, n
      wantDot c, dest, n, "a generic parameter cannot have a default value"
    of StaticParamY:
      beforeType = dest.len
      semStaticTypevarType c, dest, n
      if n.isDotToken:
        takeTree dest, n
      else:
        # a default value: it is substituted at the call site, so it has to
        # satisfy the same constant-argument restriction as an explicit one
        var it = Item(n: n, typ: typeToCursor(c, dest, beforeType))
        let valueStart = dest.len
        semLocalValue c, dest, it, crucial, kind
        n = it.n
        if not isConstantArg(readonlyCursorAt(dest, valueStart)):
          dest.shrink valueStart
          c.buildErr dest, delayed.info, "default value of a `static` parameter must be a constant expression"
    of ParamY, LetY, VarY, ConstY, CursorY, PatternvarY, ResultY, FldY, GfldY, GletY, TletY, GvarY, TvarY:
      beforeType = dest.len
      if n.isDotToken or isInferredRoutineType(n):
        # no explicit type given:
        let inferredType = n
        let unresolved = c.routine.unresolvedTypes
        skip n # 3
        let orig = n
        var it = Item(n: n, typ: c.types.autoType)
        if kind == ConstY:
          if not semDefineOverride(c, dest, it, crucial, delayed.lit):
            withNewScope c:
              semConstExpr c, dest, it # 4
        elif kind == ParamY and it.n.isDotToken:
          if c.routine.kind in {TemplateY, MacroY}:
            # `using` is not applied to templates and macros (doc/language.md)
            it.typ = c.types.untypedType
            dest.takeTree it.n # empty value slot
          elif c.usingStmtMap.hasKey(delayed.lit):
            # checked as a type written here, the one the `using` resolved
            var typBuf = createTokenBuf(8)
            let typ = c.usingStmtMap.getOrQuit(delayed.lit)
            typBuf.addSubtree typ
            it.typ = checkDeclaredType(c, typBuf, typ, typeToCursor(c, typBuf, 0), 0, delayed.info, kind)
            dest.takeTree it.n # empty value slot
          else:
            # A parameter without a type and without a default value. Produce an
            # error *type* (mirroring how an unresolved named type is handled) and
            # leave the value slot empty. The error node must end up in the type
            # slot, not be appended after the empty value: an extra node there
            # makes the param over-full and crashes a later phase (issue #2012).
            var errBuf = createTokenBuf(4)
            c.buildErr errBuf, it.n.info, "type or init value expected"
            it.typ = typeToCursor(c, errBuf, 0)
            dest.takeTree it.n # empty value slot
        elif kind in {FldY, GfldY}:
          # A field with a default value always has a written type. The
          # default is dropped: a construction must not evaluate it against
          # the error type.
          skip it.n
          dest.addDotToken(delayed.info)
          var errBuf = createTokenBuf(4)
          c.buildErr errBuf, delayed.info, "field '" & pool.strings[delayed.lit] &
            "' with a default value needs a type"
          it.typ = typeToCursor(c, errBuf, 0)
        else:
          semLocalValue c, dest, it, crucial, kind # 4
        n = it.n
        var typ = skipModifier(it.typ)
        if kind == ParamY and c.routine.unresolvedTypes != unresolved:
          # Infer the parameter type from its default after the template call
          dest.shrink beforeType
          dest.addSubtree orig
          typ = inferredType
        elif classifyType(c, typ) == VoidT:
          # This error replaces the value, so the decl keeps its arity (an
          # extra child crashes the phase that reads the decl again). An
          # error inside the value is the one `buildErr` reports.
          # Point at the declared name (the decl's close info is elided under vpr):
          var errBuf = createTokenBuf()
          c.buildErr errBuf, delayed.info, "expression '" & asNimCode(orig) & "' has no type (or is ambiguous)",
            readonlyCursorAt(dest, beforeType)
          dest.shrink beforeType
          dest.add errBuf
        insertType c, dest, typ, beforeType
      else:
        let typeStart = dest.len
        let typeInfo = n.info
        let writtenType = n
        c.inlinedAlias = NoSymId
        c.inlinedAliasDepth = c.templCallInfos.len
        var typ = semLocalType(c, dest, n) # 3
        typ = checkDeclaredType(c, dest, writtenType, typ, typeStart, typeInfo, kind)
        if n.isDotToken:
          # empty value
          takeTree dest, n
        elif c.phase == SemcheckSignatures and kind in LocalSigKinds:
          if hasErrorSince(dest, beforeType):
            # The explicit type did not resolve in the signature phase — e.g.
            # it is injected by a template that only expands in the body phase
            # (tests/nimony/templates/tinject.nim). Abandon the early signature:
            # roll back everything emitted for this decl and leave it verbatim
            # for phase 3. The bail happens before `addSym`/`publish`, and the
            # `handleSymDef` Ident path adds nothing to `freshSyms`, so the only
            # residue is a never-referenced SymId — the rollback is otherwise
            # complete.
            dest.shrink declStart
            n = entryCursor
            takeTree dest, n
            return
          # Signature pass for a toplevel let/var with an explicit type:
          # the symbol and its type are established above; carry the init
          # value verbatim instead of semchecking it. Skipping `semExpr`
          # here avoids phase-2 macro expansion and forward references to
          # not-yet-signatured procs (the reasons toplevel let/var were
          # body-only). Phase 3 re-sems this decl fully. See `localSigGuard`.
          takeTree dest, n
        elif c.phase == SemcheckSignatures and kind == ParamY and
            c.routine.unresolvedTypes != 0:
          # A default value can construct the very type we are waiting for
          takeTree dest, n
        elif c.phase == SemcheckSignatures and kind in {FldY, GfldY}:
          # A field default is an expression evaluated at each construction,
          # like a parameter default. It is carried as written here and
          # checked once in the body phase (`semFieldDefaults`), after every
          # type and layout of the section is known.
          takeTree dest, n
        else:
          var it = Item(n: n, typ: typ)
          if kind == ConstY:
            if not semDefineOverride(c, dest, it, crucial, delayed.lit):
              withNewScope c:
                semConstExpr c, dest, it # 4
          else:
            semLocalValue c, dest, it, crucial, kind # 4
          n = it.n
          # an erroneous declared type stays: patching it with the value's
          # type would drop the error and leave only its follow-up mismatch
          if kind != PatternvarY and typ.typeKind != ErrT:
            patchType c, dest, it.typ, beforeType
      if kind == ParamY and c.routine.unresolvedTypes == 0:
        # A varargs hint needs a concrete openArray instance
        compatAnnotateVarargsParam c, dest, beforeType
      if routineGlobal and c.routine.kind notin {TemplateY, MacroY}:
        # a template's parameters are substituted at its expansion
        checkRoutineGlobalInit c, dest, beforeType
    else:
      bug "semLocal"

    if beforeType != -1:
      let hasError = c.addSymForwardError delayed

      if hasError:
        var valueCursor = cursorAt(dest, beforeType)
        skip valueCursor # skips types
        let newValuePos = cursorToPosition(dest, valueCursor)
        var valueBuf = createTokenBuf()
        valueBuf.addSubtree valueCursor
        shrink dest, newValuePos

        let orig = beginRead(valueBuf)
        c.buildErr dest, delayed.info, "attempt to redeclare: " & pool.strings[delayed.lit], orig

    else:
      c.addSym dest, delayed
    dest.addParRi(n.endInfo)

  # `setTag` (not `parLeToken` overwrite): the decl's TagLit is sealed by
  # now, retagging must preserve its jump field under `-d:virtualParRi`.
  if kind == LetY:
    if ThreadvarP in crucial.flags:
      setTagAt(dest, declStart, TagId(TletS))
    elif GlobalP in crucial.flags or c.currentScope.kind == ToplevelScope:
      setTagAt(dest, declStart, TagId(GletS))
  elif kind == VarY:
    if ThreadvarP in crucial.flags:
      setTagAt(dest, declStart, TagId(TvarS))
    elif GlobalP in crucial.flags or c.currentScope.kind == ToplevelScope:
      setTagAt(dest, declStart, TagId(GvarS))
  elif kind == GfldY:
    setTagAt(dest, declStart, TagId(GfldY))
  elif kind == StaticTypevarY:
    # the input tree used the `typevar` tag; the declaration's static-ness
    # lives in the tag, so retag it
    setTagAt(dest, declStart, TagId(StaticTypevarY))
  elif kind == StaticParamY:
    setTagAt(dest, declStart, TagId(StaticParamY))
  if c.phase == SemcheckBodies and HasStartupCode notin c.flags and
      c.inGenericDefinition == 0 and
      readonlyCursorAt(dest, declStart).stmtKind in {GvarS, GletS, TvarS, TletS}:
    # The `.global` of a generic routine or a template belongs to the module
    # that instantiates it, and this check runs again there for the instance.
    let value = asLocal(readonlyCursorAt(dest, declStart)).val
    if value.kind == DotToken:
      # static data, unless its type gets a `=wasMoved` call. That is asked
      # when the module is checked (`semmain.initProcSections`): the hooks
      # of the type can still be registered after this declaration.
      c.valuelessGlobals.add delayed.s.name
    elif not hasStaticInit(value):
      # hexer moves the initializer into the init proc, of a routine's
      # `.global` too (xelim hoists it to module scope)
      c.flags.incl HasStartupCode
  if kind notin {FldY, GfldY}:
    publish c, dest, delayed.s.name, declStart

proc semLocal(c: var SemContext; dest: var TokenBuf; it: var Item; kind: SymKind) =
  let info = it.n.info
  semLocal c, dest, it.n, kind
  producesVoid c, dest, info, it.typ

proc recordDeferredLocal*(c: var SemContext; n: Cursor) =
  ## Record a deferred toplevel let/var, keyed by its identifier, so a later
  ## signature-phase `when` can resolve it on demand. See `localSigGuard`.
  var name = n
  inc name  # past the (let/var tag
  if name.isIdent:
    c.deferredLocals[name.strId] = n

proc typeSymsAvailable(c: var SemContext; n: var Cursor): bool =
  ## Linear scan over an unsemmed type expression: true iff every name it
  ## references is already available in the signature phase — each `Ident`
  ## is declared in the current scopes/imports and each `Symbol` (e.g.
  ## template-injected) loads to a non-typevar decl. A generic `T` is *not*
  ## available (it still needs instantiation), so `var x: T` stays deferred
  ## while a fully-concrete `seq[int]` resolves. Consumes the subtree on
  ## `true`; on `false` the search stops immediately and `n` is left
  ## mid-subtree (callers pass a copy and abandon it).
  ##
  ## This is the atom-visiting analog of the `linearScan` traversal primitive
  ## (nim-lang/nimony#2064): a whole-subtree walk that, unlike `linearScan`
  ## (which stops at each `TagLit`), must also inspect the leaf `Ident`/`Symbol`
  ## tokens. When that primitive lands on master, fold this onto it.
  case n.kind
  of Ident:
    if not isDeclared(c, n.strId): return false
    inc n
  of Symbol:
    let res = tryLoadSym(n.symId)
    if res.status != LacksNothing or res.decl.tagEnum == TypevarTagId:
      return false
    inc n
  of TagLit:
    n.loopInto:
      if not typeSymsAvailable(c, n): return false
  else:
    inc n
  result = true

proc resolveDeferredLocal(c: var SemContext; ident: StrId): bool =
  ## On-demand signature resolution for a deferred toplevel let/var: sem just
  ## its signature into a throwaway buffer so the symbol becomes visible
  ## (scope + prog.mem) to a signature-phase `when` condition. The allocated
  ## symbol is remembered in `onDemandResolved` so that phase 3 reuses it (via
  ## `handleSymDef`) instead of redeclaring the decl — keeping the body-phase
  ## output equivalent to deferring normally. See `semIdentImpl`,
  ## nim-lang/nimony#1974.
  if not c.deferredLocals.hasKey(ident): return false
  # `getOrDefault` (not `[]`) to avoid the raising `Table.[]` in effect-checked
  # code; `hasKey` above already guarantees the key is present.
  var decl = c.deferredLocals.getOrDefault(ident, default(Cursor))
  c.deferredLocals.del ident  # resolve at most once
  # A plain `if` (not `case`) because this is a partial map over the handful of
  # local-decl kinds; `case n.stmtKind` would demand an `else`, which the source
  # validator forbids (it enforces exhaustive enumeration for tag discriminators).
  let sk = decl.stmtKind
  let kind =
    if sk == LetS: LetY
    elif sk == VarS: VarY
    elif sk == GletS: GletY
    elif sk == GvarS: GvarY
    elif sk == TletS: TletY
    elif sk == TvarS: TvarY
    else: return false
  # Availability gate (review, nim-lang/nimony#1974): resolve early only when
  # every symbol the explicit type references is already available in the
  # signature phase; otherwise leave the decl fully deferred, so the `when`
  # reference degrades to a clean "undeclared". The rollback in `semLocal`
  # below remains as the safety net for types that pass the scan but still
  # fail to sem.
  var typ = decl
  inc typ   # past the (let/var tag
  skip typ  # name
  skip typ  # export marker
  skip typ  # pragmas
  if typ.isDotToken: return false  # inferred: needs the init value
  if not typeSymsAvailable(c, typ): return false
  var scratch = createTokenBuf()
  # Force the signature phase so `semLocal` takes its value-verbatim path
  # (the `when` condition is folded at a temporarily-forced body phase).
  let savedPhase = c.phase
  c.phase = SemcheckSignatures
  # The decl is a toplevel one, wherever the `when` condition looked it up:
  # declare it in the toplevel scope, and keep it out of the rollback of a
  # shadow scope open there (a call's argument scope).
  let lookupScope = c.currentScope
  var top = c.currentScope
  while top.kind != ToplevelScope: top = top.up
  c.currentScope = top
  let undo = suspendShadows(top)
  semLocal(c, scratch, decl, kind)
  resumeShadows(top, undo)
  c.currentScope = lookupScope
  c.phase = savedPhase
  var scratchName = default(Cursor)
  if scratch.len > 1 and readonlyCursorAt(scratch, 0).kind == TagLit:
    scratchName = childCursor(readonlyCursorAt(scratch, 0))
  if not cursorIsNil(scratchName) and scratchName.hasMore and scratchName.kind == SymbolDef:
    c.onDemandResolved[ident] = scratchName.symId
    result = true
  else:
    # The type did not resolve in the signature phase (e.g. template-injected);
    # `semLocal` rolled its output back. Leave the decl fully deferred.
    result = false

proc semEnumOrdinalValue(c: var SemContext; dest: var TokenBuf; n: var Cursor): xint =
  let info = n.info
  let oldPhase = c.phase
  c.phase = SemcheckBodies
  let before = dest.len
  let autoType = c.types.autoType
  result = evalConstIntExpr(c, dest, n, autoType)
  if not isNaN(result):
    var err = false
    let valI = asSigned(result, err)
    if not err:
      dest.shrink before
      dest.addIntLit(valI, info)
    else:
      let valU = asUnsigned(result, err)
      if not err:
        dest.shrink before
        dest.addUIntLit(valU, info)
  c.phase = oldPhase

proc takeExplicitValue(c: var SemContext; dest: var TokenBuf; state: var EnumTypeState;
                       value: xint; valueStart: int; info: NifLineInfo) =
  # `state.thisValue` is the previous field's value + 1. The spec requires the
  # ordinal values in ascending order; an equal value is "value already handled".
  if state.hasPrevField and value < state.thisValue - createXint(1'i64):
    dest.shrink valueStart
    c.buildErr dest, info, "enum field values must be in ascending order"
  # A hole is a gap between a field and the field before it. The first field
  # has no predecessor, so its explicit value, `1` or any other, is no hole.
  if state.hasPrevField and value != state.thisValue:
    state.hasHole = true
  state.thisValue = value

proc semEnumField(c: var SemContext; dest: var TokenBuf; n: var Cursor; state: var EnumTypeState) =
  let declStart = dest.len
  var delayed = default(DelayedSym)
  dest.addParLe(n.cursorTagId, n.info)
  n.into:
    delayed = handleSymDef(c, dest, n, EfldY) # 0
    if delayed.status == OkExistingFresh:
      # XXX original nim always injects enum fields regardless of the enum sym itself,
      # this does the same here
      delayed.status = OkNew
    if state.declaredNames.contains delayed.lit:
      delayed.status = ErrRedef
    else:
      state.declaredNames.incl delayed.lit
    let beforeExportMarker = dest.len
    if n.isDotToken:
      if state.isExported:
        # if enum type is exported, enum field is exported
        dest.addIdent(pool.strings.getOrIncl("x"), n.info)
      else:
        dest.addSubtree n
      inc n # 1
    else:
      wantExportMarker c, dest, n # 1
    var crucial = CrucialPragma(sym: delayed.s.name)
    semPragmas c, dest, n, crucial, EfldY # 2
    if state.isBoolType and crucial.magic.len == 0:
      # bool type, set magic to fields if unset
      if state.thisValue == zero():
        crucial.magic = "false"
      else:
        crucial.magic = "true"
    if crucial.magic.len > 0:
      exportMarkerBecomesNifTag c, dest, beforeExportMarker, crucial
    # a symbol or ident here comes from re-checking an already checked enum
    # (compile-time evaluation copies the declaration into its program),
    # `(auto)` from an untyped template body:
    if n.isDotToken or n.isSymbol or n.isIdent or n.typeKind == AutoT:
      if state.isBoolType:
        dest.addParLe(BoolT, n.info)
        dest.addParRi()
      else:
        dest.addSymUse(state.enumType, n.info)
      skip n # 3
    else:
      c.buildErr dest, n.info, "enum field's type must be empty"
      skip n

    if n.isDotToken:
      # empty value
      let info = readonlyCursorAt(dest, declStart).info
      dest.addParLe(TupX, info)
      c.addXint dest, state.thisValue, info
      dest.addStrLit(delayed.lit, info)
      dest.addParRi()
      inc n
    else:
      if n.isTagLit and n.exprKind == TupX:
        takeInto dest, n:
          let valueStart = dest.len
          let info = n.info
          let explicitValue = semEnumOrdinalValue(c, dest, n) # 4
          takeExplicitValue c, dest, state, explicitValue, valueStart, info
          dest.add evalExpr(c, n)
      else:
        var ec = initEvalContext(addr c)
        var valueCursor = n
        let fieldValue = eval(ec, valueCursor)
        if fieldValue.isStringLit:
          dest.addParLe(TupX, n.info)
          c.addXint dest, state.thisValue, n.info
          dest.addSubtree fieldValue
          dest.addParRi()
          n = valueCursor
        else:
          dest.addParLe(TupX, n.info)
          let valueStart = dest.len
          let info = n.info
          let explicitValue = semEnumOrdinalValue(c, dest, n) # 4
          takeExplicitValue c, dest, state, explicitValue, valueStart, info
          dest.addStrLit(delayed.lit, n.endInfo)
          dest.addParRi()
    dest.addParRi(n.endInfo)
  if delayed.status == OkNew:
    addOverloadable(c.currentScope, delayed.lit, delayed.s)
  elif delayed.status == ErrRedef:
    c.buildErr dest, delayed.info, "attempt to redeclare: " & pool.strings[delayed.lit]
  publish c, dest, delayed.s.name, declStart

proc semGenericParam(c: var SemContext; dest: var TokenBuf; n: var Cursor) =
  if n.substructureKind == TypevarU:
    semLocal c, dest, n, TypevarY
  elif n.substructureKind == StaticTypevarU:
    # re-semming an already desugared value generic parameter
    semLocal c, dest, n, StaticTypevarY
  else:
    buildErr c, dest, n.info, "expected 'typevar'"

proc semGenericParams(c: var SemContext; dest: var TokenBuf; n: var Cursor) =
  if n.isDotToken:
    takeTree dest, n
  elif n.substructureKind == TypevarsU:
    inc c.routine.inGeneric
    inc c.inGenericDefinition
    takeInto dest, n:
      while n.hasMore:
        semGenericParam c, dest, n
  elif n.typeKind == InvokeT:
    inc c.routine.inInst
    # `(invoke ORIGIN args…)`: the body about to be semchecked was written in
    # ORIGIN's module, not in the module driving the instantiation. Matters for
    # `{.untyped.}` generics, whose bodies are published unresolved and whose
    # field accesses therefore resolve here for the first time (#1988).
    var origin = n
    inc origin
    if origin.isSymbol:
      let originRes = tryLoadSym(origin.symId)
      if originRes.status == LacksNothing:
        c.visOwner.add VisOwner(module: pool.symModule(origin.symId),
                                file: originRes.decl.info.file.uint32)
    takeTree dest, n
  else:
    buildErr c, dest, n.info, "expected '.' or 'typevars'"

proc semParam(c: var SemContext; dest: var TokenBuf; n: var Cursor) =
  if n.substructureKind == ParamU:
    semLocal c, dest, n, ParamY
  elif n.substructureKind == StaticParamU:
    # re-semming an already desugared constant parameter
    semLocal c, dest, n, StaticParamY
  else:
    buildErr c, dest, n.info, "expected 'param'"
    skip n

proc semParams(c: var SemContext; dest: var TokenBuf; n: var Cursor) =
  if n.isDotToken:
    takeTree dest, n
  elif n.substructureKind == ParamsU:
    takeInto dest, n:
      while n.hasMore:
        semParam c, dest, n
  else:
    buildErr c, dest, n.info, "expected '.' or 'params'"
    skip n

func endsInReturn(n: Cursor): bool =
  ## Control never falls off the end of the statement `n`: it is a `return`
  ## or a `raise`, or a statement list whose last statement is one. Not a
  ## `block`, which a `break` leaves at its end.
  let k = n.stmtKind
  if k in {RetS, RaiseS}:
    result = true
  elif k in {StmtsS, ScopeS}:
    result = false
    var last = default(Cursor)
    var hasLast = false
    var it = n
    it.into:
      while it.hasMore:
        if not it.isDotToken:
          last = it
          hasLast = true
        skip it
    if hasLast: result = endsInReturn(last)
  else:
    result = false

proc addReturnResult(c: var SemContext; dest: var TokenBuf; resId: SymId; info: NifLineInfo; bodyStart: int) =
  ## Ends the body with `return result` unless it already ends in a return:
  ## `return f(x)` then leaves an unreachable `(ret result)` behind it, and
  ## every later pass has to cope with a body returning two different symbols
  ## — the inliner, for one, forwards the callee's result into the call's
  ## destination only when every `ret` returns the same local.
  if resId != SymId(0):
    var body = cursorAt(dest, bodyStart)
    let exits = endsInReturn(body)
    endRead body
    if not exits:
      dest.reopenLastTree bodyStart # reopen the body `(stmts)`
      buildTree(dest, RetS, info):
        dest.addSymUse resId, info
      dest.addParRi() # add it back

proc semBorrow(c: var SemContext; dest: var TokenBuf; fn: StrId; beforeParams: int) =
  let signature = cursorAt(dest, beforeParams)
  var procBody = genBorrowedProcBody(c, fn, signature, signature.info)
  var n = cursorAt(procBody, 0)
  if n.exprKind == ErrX:
    # No distinct parameter to convert from: the generated "body" is the error
    # itself, so hand it over as-is. Opening it as a `(stmts` would splice the
    # message into a malformed tree and lose it.
    dest.copyTree n
    return
  var it = Item(n: n, typ: c.types.autoType)
  var resId = SymId(0)
  let bodyStart = dest.len
  dest.addParLe(it.n.cursorTagId, it.n.info)  # `(stmts`
  it.n.into:
    resId = declareResult(c, dest, it.n.info)
    semProcBody c, dest, it
    dest.addParRi(it.n.endInfo)
  addReturnResult c, dest, resId, readonlyCursorAt(procBody, procBody.len - 1).info, bodyStart

proc getParamsType(c: var SemContext; dest: var TokenBuf; paramsAt: int): seq[TypeCursor] =
  result = @[]
  if dest[paramsAt].kind != DotToken:
    var n = cursorAt(dest, paramsAt)
    if n.substructureKind == ParamsU:
      inc n
      while n.hasMore:
        if isParamLike(n.symKind):
          var local = takeLocal(n, SkipFinalParRi)
          result.add local.typ
        else:
          break

proc getObjSymId(c: var SemContext; obj: TypeCursor): SymId =
  var obj = skipModifier(obj)
  while true:
    if obj.typeKind == InvokeT:
      inc obj
    else:
      break
  if obj.isSymbol:
    result = obj.symId
  else:
    result = SymId(0)

proc checkTypeHook(c: var SemContext; dest: var TokenBuf; params: seq[TypeCursor]; op: HookKind; info: NifLineInfo) =
  var cond: bool
  let returnType = c.routine.returnType
  case op
  of NoHook:
    return
  of DestroyH:
    cond = classifyType(c, returnType) == VoidT and params.len == 1
    if not cond:
      buildErr c, dest, info, "signature for '=destroy' must be proc[T: object](x: T)"
  of TraceH:
    cond = classifyType(c, returnType) == VoidT and params.len == 2 and
      classifyType(c, params[0]) == MutT and classifyType(c, params[1]) == PointerT
  of WasmovedH:
    cond = classifyType(c, returnType) == VoidT and
        params.len == 1 and classifyType(c, params[0]) == MutT
  of CopyH:
    cond = classifyType(c, returnType) == VoidT and params.len == 2 and
      classifyType(c, params[0]) == MutT
  of SinkhH:
    cond = classifyType(c, returnType) == VoidT and params.len == 2 and
      classifyType(c, params[0]) == MutT
  of DupH:
    cond = params.len == 1 and sameTrees(params[0], c.routine.returnType)

  if cond:
    let obj = getObjSymId(c, params[0])

    if obj == SymId(0):
      cond = false
    else:
      let res = tryLoadSym(obj)
      assert res.status == LacksNothing
      if res.decl.symKind == TypeY:
        let typeDecl = asTypeDecl(res.decl)

        if not (classifyType(c, typeDecl.body) == ObjectT):
          cond = false
      else:
        cond = false

  if not cond:
    case op
    of NoHook:
      discard
    of DestroyH:
      buildErr c, dest, info, "signature for '=destroy' must be proc[T: object](x: T)"
    of TraceH:
      buildErr c, dest, info, "signature for '=trace' must be proc[T: object](x: var T; env: pointer)"
    of WasmovedH:
      buildErr c, dest, info, "signature for '=wasMoved' must be proc[T: object](x: var T)"
    of CopyH:
      buildErr c, dest, info, "signature for '=copy' must be proc[T: object](x: var T; y: T)"
    of SinkhH:
      buildErr c, dest, info, "signature for '=sink' must be proc[T: object](x: var T; y: T)"
    of DupH:
      buildErr c, dest, info, "signature for '=dup' must be proc[T: object](x: T): T"

func hookToAttachedOp(op: HookKind): AttachedOp =
  case op
  of DestroyH: attachedDestroy
  of WasmovedH: attachedWasMoved
  of CopyH: attachedCopy
  of SinkhH: attachedSink
  of DupH: attachedDup
  of TraceH, NoHook: attachedTrace

proc registerHook(c: var SemContext; obj: SymId, symId: SymId, op: HookKind; isGeneric: bool) =
  # a hook lives in its type's declaration; `=destroy(x: int)` has no
  # declaration to attach to, `checkTypeHook` reported it (#3091)
  if obj == SymId(0): return
  let attachedOp = hookToAttachedOp(op)
  # track per-type for embedding in type declarations:
  c.typeHooks[].mgetOrPut(obj, HooksPerType()).a[attachedOp] = symId

proc checkCopyDupAgree(c: var SemContext; dest: var TokenBuf; obj, symId: SymId;
                       op: HookKind; isError: bool; info: NifLineInfo) =
  ## `=dup` is a copy too: if both hooks are explicitly given they must agree
  ## on `.error`, or a copy forbidden by one would be allowed by the other.
  if isError: c.errorHooks.incl symId
  if op in {CopyH, DupH}:
    let other = if op == CopyH: attachedDup else: attachedCopy
    let otherSym = c.typeHooks[].getOrDefault(obj).a[other]
    if otherSym != SymId(0) and otherSym != symId and
        (otherSym in c.errorHooks) != isError:
      let (e, o) = if isError: (hookName(hookToAttachedOp(op)), hookName(other))
                   else: (hookName(other), hookName(hookToAttachedOp(op)))
      buildErr c, dest, info, "'=" & e & "' is .error but '=" & o &
        "' is not; both hooks must agree on .error"

proc getHookName(symId: SymId): string =
  result = pool.symBasename(symId)
  #result = result.normalize

proc semHook(c: var SemContext; dest: var TokenBuf; name: string; beforeParams: int; symId: SymId, info: NifLineInfo): TypeCursor =
  let params = getParamsType(c, dest, beforeParams)
  case name
  of "=destroy":
    checkTypeHook(c, dest, params, DestroyH, info)
    result = params[0]
  of "=wasMoved":
    checkTypeHook(c, dest, params, WasmovedH, info)
    result = params[0]
  of "=trace":
    checkTypeHook(c, dest, params, TraceH, info)
    result = params[0]
  of "=copy":
    checkTypeHook(c, dest, params, CopyH, info)
    result = params[0]
  of "=sink":
    checkTypeHook(c, dest, params, SinkhH, info)
    result = params[0]
  of "=dup":
    checkTypeHook(c, dest, params, DupH, info)
    result = params[0]
  else:
    bug "unreachable"
  # The passes that inject hook calls (duplifier, destroyer, lifter) run after
  # exception lowering, so an error a hook returns would be dropped.
  if dest[beforeParams].kind != DotToken:
    var pragmas = cursorAt(dest, beforeParams)
    skip pragmas # params
    skip pragmas # return type
    let raises = hasPragma(pragmas, RaisesP)
    endRead pragmas
    if raises:
      buildErr c, dest, info, "hook '" & name & "' cannot be .raises"

func hookToKind(name: string): HookKind =
  case name
  of "=destroy": DestroyH
  of "=wasMoved": WasmovedH
  of "=trace": TraceH
  of "=copy": CopyH
  of "=sink": SinkhH
  of "=dup": DupH
  else: NoHook

proc attachConverter(c: var SemContext; dest: var TokenBuf; symId: SymId;
                     beforeExportMarker, beforeGenericParams: int): string =
  ## Returns the error, to be reported after the routine.
  result = ""
  # like a method's class, through one `ref`/`ptr`
  let root = nominalRoot(c.routine.returnType, skipPtrs = true)
  if root == SymId(0) and LenientConvertersFeature notin c.features:
    result = "cannot attach converter to type " & typeToString(c.routine.returnType)
  else:
    c.converters.mgetOrPut(root, @[]).add(symId)
    if dest[beforeExportMarker].kind != DotToken:
      # exported
      if not (dest[beforeGenericParams].kind == TagLit and
          globalTags.tags[dest[beforeGenericParams].tagId] == $InvokeT):
        # don't register instances
        c.converterIndexMap.add((root, symId))

proc classHead(cls: SymId): SymId =
  ## The generic type `cls` is an instance of, or `cls` itself: a generic
  ## method is attached to the head.
  result = cls
  let res = tryLoadSym(cls)
  if res.status == LacksNothing:
    var inv = asTypeDecl(res.decl).typevars
    if inv.typeKind == InvokeT:
      inc inv
      if inv.isSymbol: result = inv.symId

proc overriddenMethod(c: SemContext; root: SymId; signature: StrId): SymId =
  ## The method that a method of `root` with `signature` overrides: the one
  ## with that signature on the nearest ancestor, or `NoSymId`.
  result = NoSymId
  for inh in inheritanceChain(root):
    for m in loadVTable(inh):
      if m.signature == signature: return m.fn
    if c.classes.hasKey(inh):
      for m in c.classes.getOrQuit(inh).methods:
        if m.signature == signature: return m.fn

proc checkOverrideEffects*(c: var SemContext; dest: var TokenBuf) =
  ## A call is judged by the method it resolves to statically, so an override
  ## may have fewer side effects than the method it overrides, never more.
  ## Asked once the methods of every generic instance are known: the method an
  ## override of a generic one overrides is the instance. An instance is
  ## reported as the generic method, once: its own position is a call's.
  var bad: seq[SymId] = @[]
  for cls, entry in c.classes:
    for m in entry.methods:
      if pool.symModule(m.fn) == c.thisModuleSuffix:
        let fn = tryLoadSym(m.fn)
        let overridden = overriddenMethod(c, cls, m.signature)
        if fn.status == LacksNothing and overridden != NoSymId and
            whichEffect(MethodS, asRoutine(fn.decl).pragmas) == HasSideEffect:
          let base = tryLoadSym(overridden)
          if base.status == LacksNothing and
              whichEffect(base.decl.stmtKind, asRoutine(base.decl).pragmas) == HasNoSideEffect:
            let typevars = asRoutine(fn.decl).typevars
            let written = if typevars.typeKind == InvokeT: typevars.childCursor.symId else: m.fn
            if written notin bad: bad.add written
  for fn in bad:
    buildErr c, dest, tryLoadSym(fn).decl.info, "'" & pool.symBasename(fn) &
      "' overrides a `noSideEffect` method and must be `noSideEffect` too"

proc attachMethod(c: var SemContext; dest: var TokenBuf; symId: SymId;
                  beforeParams, beforeGenericParams: int): string =
  ## The error that keeps `symId` from being a method, or "".
  result = ""
  var params = cursorAt(dest, beforeParams)
  let paramsNode = params
  var root = SymId(0)
  var signature = StrId(0)
  var hasFirstParam = false
  var isBase = false
  if params.isTagLit:
    inc params
    if isParamLike(params.substructureKind):
      hasFirstParam = true
      inc params
      skip params, SkipName # name
      skip params, SkipExport # export marker
      skip params, SkipPragmas # pragmas
      root = getClass(params) # can be a generic instance symbol
      var methodName = pool.symBasename(symId)
      signature = pool.strings.getOrIncl(methodKey(methodName, paramsNode))
      var pragmas = paramsNode
      skip pragmas # params
      skip pragmas # return type
      isBase = hasPragma(pragmas, BaseP)
  if not hasFirstParam:
    # `params` is not sitting on a type here, so don't render one: without a
    # first parameter there is nothing a method could dispatch on (#2279).
    result = "'method' needs a parameter that has an object type"
  elif root == SymId(0) or not isObjectType(root):
    result = "cannot attach method to type " & typeToString(params)
  elif isBase and
      pool.symModule(classHead(root)) != c.thisModuleSuffix and
      pool.symModule(classHead(root)) notin c.cycleGroup:
    # Only the class's module emits its vtable, so only it can add a slot
    # (Araq on llms#175). An override fills a slot that already exists.
    result = "a base method must be declared in the module that declares its class: " &
      typeToString(params)
  elif dest[beforeGenericParams].substructureKind == TypevarsU and
      not isGeneric(asTypeDecl(tryLoadSym(root).decl)):
    # A vtable slot needs code, and a generic method only gets code per
    # instance of its class's typevars: a concrete class has none.
    result = "a generic method needs a generic class: " & typeToString(params)
  else:
    let methodIsInstance = dest[beforeGenericParams].kind == TagLit and dest[beforeGenericParams].tagId == TagId(InvokeT)
    var symToRegister = symId
    if methodIsInstance:
      symToRegister = childCursor(readonlyCursorAt(dest, beforeGenericParams)).symId

    # Also add to c.classes for vtable generation
    let methodEntry = MethodIndexEntry(fn: symToRegister, signature: signature)
    if c.classes.hasKey(root):
      c.classes.getOrQuit(root).methods.add methodEntry
    else:
      c.classes[root] = ClassEntry(methods: @[methodEntry])

proc hookThatShouldBeMethod(c: var SemContext; dest: var TokenBuf; hk: HookKind; beforeParams: int): bool =
  case hk
  of DestroyH, TraceH:
    result = false
    var params = cursorAt(dest, beforeParams)
    if params.isTagLit:
      inc params
      if isParamLike(params.substructureKind):
        inc params
        skip params, SkipName # name
        skip params, SkipExport # export marker
        skip params, SkipPragmas # pragmas
        # a `pure` hierarchy has no type header to dispatch through:
        result = isInheritable(params, true) and hasRtti(getClass(params))
  else:
    result = false

func needsImplementation(kind: SymKind; crucial: CrucialPragma): bool =
  ## Is a routine without a body a forward declaration, whose implementation
  ## must follow in the same module? Not when it is provided elsewhere
  ## (foreign code, a magic, an intrinsic, a plugin) or there is none by
  ## design (`.error`, `.borrow`).
  kind in {ProcY, FuncY, IteratorY, ConverterY, MethodY} and
    crucial.magic.len == 0 and
    {ImportcP, ImportcppP, ImportjsP, ErrorP, BorrowP, PluginP,
     IntrinsicP, InstructionP} * crucial.flags == {}

func hasForeignBody(kind: SymKind; crucial: CrucialPragma): bool =
  ## Is the routine implemented by foreign code, whatever is written as its
  ## body? The back ends declare it only and refuse a body, except for an
  ## `.inline` one.
  kind in {ProcY, FuncY, IteratorY, ConverterY, MethodY} and
    {ImportcP, ImportcppP, ImportjsP} * crucial.flags != {} and
    InlineP notin crucial.flags

proc registerForwardDecl(c: var SemContext; inputSignature: Cursor; info: NifLineInfo;
                         symId: SymId; kind: SymKind; crucial: CrucialPragma) =
  ## A routine without a body that needs one is a forward declaration. Its
  ## implementation declares the same symbol (see `implementedForwardDecl`),
  ## and `writeOutput` strips the forward decl's `(proc ...)`. One that is
  ## never implemented is reported by `checkForwardDeclsImplemented`.
  if needsImplementation(kind, crucial):
    addForwardDecl(c, symId, kind, info, writtenSignature(inputSignature))

proc attachSpecialProc(c: var SemContext; dest: var TokenBuf; kind: SymKind;
                       symId: SymId; declStart, beforeExportMarker, beforeGenericParams, beforeParams: int;
                       hk: HookKind; isMagic: bool): string =
  ## Attach converters, methods, or hooks that should become methods. The
  ## error is returned, to be reported after the routine.
  result = ""
  if kind == ConverterY:
    result = attachConverter(c, dest, symId, beforeExportMarker, beforeGenericParams)
  elif kind == MethodY:
    result = attachMethod(c, dest, symId, beforeParams, beforeGenericParams)
  elif isMagic:
    # Magic hooks (`=destroy` etc. with a `.magic`) never become methods.
    # Their `(magicname)` tag also replaced the export marker, so the
    # `before*` positions can be stale — do not read them here.
    discard
  elif dest[beforeGenericParams].kind == TagLit and
      dest[beforeGenericParams].substructureKind == TypevarsU:
    # A generic hook is attached per instantiation (its typevars slot is
    # then an `(invoke ...)`), never as-is.
    discard
  elif hookThatShouldBeMethod(c, dest, hk, beforeParams):
    setTagAt(dest, declStart, TagId(MethodS)) # keeps the sealed jump
    result = attachMethod(c, dest, symId, beforeParams, beforeGenericParams)

func untypedIsActive(c: SemContext; crucial: CrucialPragma): bool {.inline.} =
  result = UntypedP in crucial.flags or UntypedFeature in c.features

proc hasNimNodeParam(dest: var TokenBuf; beforeParams: int): bool =
  ## Whether the `(params ...)` at `beforeParams` has a `param` that is not
  ## `varargs`: the plugin passes it as a `NimNode`. A `static` parameter is
  ## tagged `staticParam`, so it does not count.
  result = false
  var n = cursorAt(dest, beforeParams)
  if n.substructureKind != ParamsU:
    return
  n.loopInto:
    if n.substructureKind == ParamU and asLocal(n).typ.typeKind != VarargsT:
      return true
    skip n

proc takeRawMacroBody(dest: var TokenBuf; n: var Cursor) =
  ## Copies the unchecked body of a macro with `NimNode` params (see
  ## `semBodyCheckBody`). The body stays raw, but it is published in the
  ## `.s.nif`, whose grammar requires a type for every `const`: an untyped
  ## `const` gets `(auto)`, just as `semTemplLocal` does for untyped generics.
  ## The plugin's sem then infers the type from the value.
  if not n.isTagLit:
    dest.takeTree n
  elif n.stmtKind == ConstS:
    dest.takeInto n:
      for i in 0 ..< 3: # name, exported, pragmas
        takeRawMacroBody dest, n
      if n.kind == DotToken:
        dest.addParLe(AutoT, n.info)
        dest.addParRi()
        inc n
      while n.hasMore:
        takeRawMacroBody dest, n
  else:
    dest.takeInto n:
      while n.hasMore:
        takeRawMacroBody dest, n

proc checkVarResultSignature(c: var SemContext; dest: var TokenBuf; beforeParams: int;
                             crucial: CrucialPragma) =
  ## A `var T` result cannot borrow from a plain first parameter (see
  ## `typeallowed.checkVarResultSource`). Reported as the body's first
  ## statement: the signature keeps its `var` result, so the call sites get
  ## no follow-up errors. A forward declaration's implementation reports it.
  ## `.establishesBorrow` states that the result lies in the argument.
  if c.routine.inGeneric == 0 and not c.routine.isMagic and
      EstablishesBorrowP notin crucial.flags and
      c.routine.kind in {ProcY, FuncY, ConverterY, MethodY, IteratorY}:
    let params = readonlyCursorAt(dest, beforeParams)
    var ret = params
    skip ret
    let info = ret.info
    let msg = checkVarResultSource(params, ret).msg
    if msg.len > 0:
      c.buildErr dest, info, msg

proc semBodyGenericInst(c: var SemContext; dest: var TokenBuf; it: var Item;
                        crucial: CrucialPragma; symId: SymId; beforeParams: int; hk: HookKind) =
  ## Process proc body for generic instantiation pass.
  if it.n.stmtKind != StmtsS:
    bug "(stmts) expected, but got ", it.n
  c.openScope() # open body scope
  var resId = SymId(0)
  let bodyStart = dest.len
  dest.addParLe(it.n.cursorTagId, it.n.info)
  checkVarResultSignature c, dest, beforeParams, crucial
  it.n.into:
    # The body may already carry an explicit `(result ...)` declaration from a
    # module that was not compiled in untyped mode. In that case we must not
    # declare `result` a second time.
    if untypedIsActive(c, crucial) and it.n.stmtKind != ResultS:
      # for untyped generic procs, need to add result symbol now
      resId = declareResult(c, dest, it.n.info)
    semProcBody c, dest, it
    dest.addParRi(it.n.endInfo)
  c.closeScope() # close body scope
  c.closeScope() # close parameter scope
  if resId != SymId(0):
    addReturnResult c, dest, resId, it.n.endInfo, bodyStart
  if hk != NoHook:
    let params = getParamsType(c, dest, beforeParams)
    assert params.len >= 1
    let obj = getObjSymId(c, params[0])
    registerHook(c, obj, symId, hk, false)

proc semBodyCheckBody(c: var SemContext; dest: var TokenBuf; it: var Item;
                      kind: SymKind; crucial: CrucialPragma; symId: SymId;
                      beforeGenericParams, beforeParams: int; hookName: string; info: NifLineInfo) =
  ## Process proc body for body checking pass.
  if it.n.stmtKind != StmtsS:
    bug "(stmts) expected, but got ", it.n
  c.openScope() # open body scope
  var resId = SymId(0)
  let bodyStart = dest.len
  if kind == MacroY and hasNimNodeParam(dest, beforeParams):
    # The user's macro takes a NimNode param. We can't type-check
    # uses like `body[0]` / `body.kind` at the user-side because its
    # declared type (`untyped`, `int`) has no NimNode methods. The plugin sub-compile
    # rewrites those param types to NimNode and does the real sem; here
    # we just store the body as raw AST. Downstream passes (derefs etc.)
    # already skip MacroS bodies. Side-effect: nested macro calls in this
    # body don't expand at user-side; they'd be re-resolved by the plugin
    # under the plugin's import scope.
    takeRawMacroBody dest, it.n
  elif kind == MacroY:
    # Macro without NimNode params — sem normally so nested macro
    # calls expand at user-sem time (see project_macro_plugins.md).
    dest.addParLe(it.n.cursorTagId, it.n.info)
    it.n.into:
      if it.n.stmtKind != ResultS:
        resId = declareResult(c, dest, it.n.info)
      semProcBody c, dest, it
      dest.addParRi(it.n.endInfo)
  elif untypedIsActive(c, crucial) and c.routine.inGeneric > 0: # includes templates
    # should eventually be default for compat mode
    let mode = if kind == TemplateY: UntypedTemplate else: UntypedGeneric
    let dirty = kind == TemplateY and DirtyP in crucial.flags
    var ctx = createUntypedContext(addr c, mode, dirty)
    addParams(ctx, dest, beforeGenericParams)
    addParams(ctx, dest, beforeParams)
    semTemplBody ctx, dest, it.n
  else:
    dest.addParLe(it.n.cursorTagId, it.n.info)
    checkVarResultSignature c, dest, beforeParams, crucial
    it.n.into:
      # Don't declare `result` again if the body already carries an explicit
      # `(result ...)` decl — happens when the proc body has already been
      # sem-checked once and is being re-fed through sem (e.g. via the
      # `executeExpr` sub-compile machinery).
      if it.n.stmtKind != ResultS:
        resId = declareResult(c, dest, it.n.info)
      semProcBody c, dest, it
      dest.addParRi(it.n.endInfo)
  c.closeScope() # close body scope
  c.closeScope() # close parameter scope
  addReturnResult c, dest, resId, it.n.endInfo, bodyStart
  let hk = hookToKind(hookName)
  if hk != NoHook:
    let objCursor = semHook(c, dest, hookName, beforeParams, symId, info)
    let obj = getObjSymId(c, objCursor)
    checkCopyDupAgree(c, dest, obj, symId, hk, false, info)
    registerHook(c, obj, symId, hk, c.routine.inGeneric > 0)

proc semEmptyBody(c: var SemContext; dest: var TokenBuf; it: var Item;
                  kind: SymKind; crucial: CrucialPragma; pass: PassKind;
                  symId: SymId; beforeParams: int; hookName: string; info: NifLineInfo) =
  ## Handle proc with empty body (forward decl, .error, .borrow, or extern).
  if ErrorP in crucial.flags and pass in {checkGenericInst, checkBody}:
    let hk = hookToKind(hookName)
    if hk != NoHook:
      let objCursor = semHook(c, dest, hookName, beforeParams, symId, info)
      let obj = getObjSymId(c, objCursor)
      # Only register when signature is valid (obj != 0); checkTypeHook may have buildErr'd
      if obj != SymId(0):
        checkCopyDupAgree(c, dest, obj, symId, hk, true, info)
        registerHook(c, obj, symId, hk, c.routine.inGeneric > 0)
    takeTree dest, it.n
  elif BorrowP in crucial.flags and pass in {checkGenericInst, checkBody}:
    if kind notin {ProcY, FuncY, ConverterY, TemplateY, MethodY}:
      c.buildErr dest, it.n.info, ".borrow only valid for proc, func, converter, template or method"
      inc it.n # skip DotToken
    elif kind != TemplateY and c.routine.inGeneric > 0:
      # A generic routine's parameters are still typevars here, so there is no
      # distinct base to convert to. Leave the body empty and let each
      # instantiation build it: `checkGenericInst` runs with concrete types.
      # Templates are excluded: they carry `inGeneric > 0` unconditionally and
      # have no separate instantiation pass to defer to.
      takeTree dest, it.n
    else:
      semBorrow(c, dest, symToIdent(symId), beforeParams)
      inc it.n # skip DotToken
  else:
    takeTree dest, it.n
  c.closeScope() # close parameter scope

proc addConceptBound(c: var SemContext; t: Cursor) =
  var t = t
  if t.typeKind == InvokeT:
    var head = t
    inc head
    if head.isSymbol and isConceptSym(head.symId):
      var buf = createTokenBuf(8)
      buf.addSubtree t
      c.routine.conceptBounds.add typeToCursor(c, buf, 0)
  elif t.typeKind == AndT:
    # `or` only guarantees what all of its alternatives provide; not tracked.
    t.into:
      while t.hasMore:
        addConceptBound c, t
        skip t

proc collectConceptBounds(c: var SemContext; routineSym: SymId) =
  ## Remembers the concept invocations constraining the (just published)
  ## signature's typevars, as in `C: Findable[T]`, for lookups in the routine's
  ## body, see `addConceptBoundMethods`.
  let res = tryLoadSym(routineSym)
  if res.status == LacksNothing:
    let r = asRoutine(res.decl)
    if r.typevars.substructureKind == TypevarsU:
      var tv = r.typevars
      tv.into TypevarsU:
        while tv.hasMore:
          addConceptBound c, asLocal(tv).typ
          skip tv

proc semProcImpl(c: var SemContext; dest: var TokenBuf; it: var Item; kind: SymKind; pass: PassKind; newName = NoSymId) =
  let info = it.n.info
  let atToplevel = c.currentScope.kind == ToplevelScope
  var deferSignature = false
  let declStart = dest.len
  dest.addParLe(it.n.cursorTagId, it.n.info)
  it.n.into:
    let beforeName = dest.len

    var symId = SymId(0)
    var status = OkNew
    var implementedFwd = false
    var fwdExported = false
    var implementsFwd = false
    var lacksBody = false
    var nestedFwd = false
    let nameInfo = it.n.info
    let isAnon = it.n.isDotToken
    if isAnon:
      symId = newName
      status = OkNew
      dest.addSymDef(symId, it.n.info)
      inc it.n
    else:
      let fwd = implementedForwardDecl(c, it.n, kind)
      if fwd != NoSymId:
        # A forward declaration and its implementation are one symbol, which
        # the forward declaration put in scope and registered.
        symId = fwd
        status = OkExisting
        c.forwardDecls.getOrQuit(fwd).implemented = true
        let fwdDecl = tryLoadSym(fwd).decl
        # its tag: a hook that is a method was retagged `method`
        setTagAt(dest, declStart, fwdDecl.cursorTagId)
        implementsFwd = true
        fwdExported = not asRoutine(fwdDecl).exported.isDotToken
        dest.addSymDef(symId, it.n.info)
        skip it.n
      else:
        (symId, status) = declareOverloadableSym(c, dest, it, kind)

    let beforeExportMarker = dest.len
    var nestedExport = false
    let publicImplOfPrivateFwd = implementsFwd and not fwdExported and not it.n.isDotToken
    if fwdExported and it.n.isDotToken:
      # exported by the forward declaration
      dest.addIdent(pool.strings.getOrIncl("x"), it.n.info)
      inc it.n
    elif isNestedExport(c, it.n):
      # Not in the export slot: a tag there reads as a magic. It goes to the
      # `effects` slot below.
      dest.addDotToken()
      inc it.n
      nestedExport = true
    else:
      wantExportMarker c, dest, it.n
    if it.n.isDotToken:
      takeTree dest, it.n
    else:
      buildErr c, dest, it.n.info, "TR pattern not implemented"
      skip it.n
    c.routine = createSemRoutine(kind, c.routine)
    c.routine.sym = symId
    # Save/restore rather than a matching `dec`: both the template case below
    # and `semGenericParams` bump `inGenericDefinition`, and an error path must
    # not leak either increment into the enclosing definition. Captured before
    # this routine's own increments.
    let outerGenericDefinition = c.inGenericDefinition
    # Likewise for the origin-module stack: `semGenericParams` pushes on the
    # `(invoke …)` branch, so restore by length rather than a paired `pop`.
    let outerVisOwner = c.visOwner.len
    # 'break' and 'continue' are valid in a template regardless of whether we
    # really have a loop or not:
    if kind == TemplateY:
      inc c.routine.inLoop
      inc c.routine.inGeneric
      inc c.inGenericDefinition

    try:
      c.openScope() # open parameter scope
      let beforeGenericParams = dest.len
      let inputSignature = it.n
      c.routine.canDeferTypes = pass == checkSignatures and atToplevel and
        (status == OkNew or implementsFwd)
      semGenericParams c, dest, it.n
      if c.visOwner.len == outerVisOwner:
        # Not a generic instantiation (`semGenericParams` pushes ORIGIN's module
        # for those). A routine's body is written in the module that declares
        # the routine, so that is what its field accesses must be judged
        # against. Establishing it here rather than inheriting matters because
        # sem re-enters for decls that are not part of an in-flight expansion —
        # e.g. a type's `=destroy` hook semchecked lazily while a generic from
        # another module is being instantiated would otherwise be judged
        # against that generic's module and lose access to its own fields.
        c.visOwner.add VisOwner(module: pool.symModule(symId),
                                file: info.file.uint32)
      var beforeParams = dest.len
      block:
        var pragmas = it.n
        skip pragmas # params
        skip pragmas # return type
        c.routine.isMagic = hasMagicPragma(pragmas)
      if ImplicitGenericsFeature in c.features and kind notin {TemplateY, MacroY} and
          not isAnon and pass != checkConceptProc:
        # not where a type class is a constraint (template, macro) or where no
        # generic routine can be (a proc literal, a concept's requirement)
        c.routine.paramScope = c.currentScope
      semParams c, dest, it.n
      if c.routine.implicitTypevars.len > 0:
        let before = dest.len
        addImplicitTypevars c, dest, beforeGenericParams
        beforeParams += dest.len - before
      if c.routine.inGeneric > 0 and c.routine.parent.kind != NoSym and c.routine.parent.inGeneric == 0:
        c.genericInnerProcs.incl(symId)
      let returnTypeStart = dest.len
      let returnTypeInfo = it.n.info
      var returnType = semReturnType(c, dest, it.n)
      c.routine.canDeferTypes = false
      deferSignature = c.routine.unresolvedTypes != 0
      if not c.routine.isMagic and returnType.typeKind != ErrT and
          reportTypeNotAllowed(c, dest, returnType, PosReturn, kind,
                               returnTypeStart, returnTypeInfo):
        returnType = typeToCursor(c, dest, returnTypeStart)
      c.routine.returnType = returnType
      var crucial = CrucialPragma(sym: symId)
      let beforePragmas = dest.len
      semPragmas c, dest, it.n, crucial, kind
      if isAnon and kind == IteratorY and AutoClosuresFeature in c.features and
          ClosureP notin crucial.flags:
        # `autoclosures` covers the iterator literal too: an anonymous iterator
        # can only be a closure iterator (an inline one is inlined at the `for`
        # that names it, and this one has no name to be named by), so the
        # feature marks it exactly as it marks a nested proc literal. Without
        # the feature the annotation is required.
        crucial.flags.incl ClosureP
        addImpliedPragma c, dest, beforePragmas, ClosureP, info
      when false:
        # Research (PR #3121): a hook is `.noSideEffect` unless it says
        # `.sideEffect`, like a `func`. Disabled: not worth the churn; write
        # the hook as a `func` to get this.
        if kind == ProcY and hookToKind(getHookName(symId)) != NoHook and
            crucial.flags * {NoSideEffectP, SideEffectP} == {}:
          crucial.flags.incl NoSideEffectP
          addImpliedPragma c, dest, beforePragmas, NoSideEffectP, info
      c.routine.pragmas = crucial.flags
      c.routine.raisesType = crucial.raisesType
      if crucial.hasVarargs.isValid:
        addVarargsParameter c, dest, beforeParams, crucial.hasVarargs
      if crucial.magic.len > 0:
        exportMarkerBecomesNifTag c, dest, beforeExportMarker, crucial
      if status == OkExistingFresh and InjectP in crucial.flags:
        # symbol is injected, add it to scope
        let s = Sym(kind: kind, name: symId, pos: beforeName)
        var name = pool.symBasename(symId)
        # go up a scope for the parameter scope:
        c.currentScope.up.addOverloadable(pool.strings.getOrIncl(name), s)
      # An intrinsic's signature is unified against its row here, where the
      # params and the return type are already in `dest`. The message lands in
      # the `effects` slot — the one routine slot that already accepts an
      # `(err …)`, so the tree stays positionally intact.
      # `{.interrupt.}` is checked in the same place and lands in the same slot:
      # its rule is also about the params and the return type, and also cannot be
      # stated until they are in `dest`.
      let intrinsicErr =
        if nestedExport:
          NestedExportErr
        elif crucial.intrinsic != NoIntrinsicOp:
          intrinsicSignatureError(c, dest, beforeParams, crucial.intrinsic)
        elif InterruptP in crucial.flags:
          interruptSignatureError(dest, beforeParams)
        elif kind notin {TemplateY, MacroY} and bareVarargsInside(dest, beforeParams):
          BareVarargsErr
        else:
          ""
      if it.n.isDotToken:
        if intrinsicErr.len > 0:
          inc it.n
          buildErr c, dest, info, intrinsicErr
        else:
          takeTree dest, it.n
      elif it.n.exprKind == ErrX:
        # An error an earlier pass already recorded in this slot (sem runs the
        # signature phase before the body phase and re-reads what it produced).
        # Pass it through instead of reporting a bogus second complaint.
        takeTree dest, it.n
      else:
        buildErr c, dest, it.n.info, "`effects` must be empty"
        skip it.n

      # Forward declarations: a toplevel routine is declared in the signature
      # phase, a nested one in the body phase. `OkNew` is its first sem.
      if status == OkNew and pass in {checkSignatures, checkBody} and it.n.isDotToken:
        nestedFwd = c.routine.parent.kind != NoSym and needsImplementation(kind, crucial)
        if not nestedFwd: registerForwardDecl(c, inputSignature, info, symId, kind, crucial)

      # A forward declaration checked again (at toplevel, in the body phase)
      # must not replace its implementation; `writeOutput` strips it.
      implementedFwd = it.n.isDotToken and isImplementedForwardDecl(c, symId)
      if not implementedFwd: publishSignature dest, symId, declStart
      if c.routine.inGeneric > 0:
        collectConceptBounds c, symId
      let hookName = getHookName(symId)
      let hk = hookToKind(hookName)
      var attachErr = ""
      if status in {OkNew, OkExistingFresh}:
        attachErr = attachSpecialProc(c, dest, kind, symId, declStart, beforeExportMarker,
                          beforeGenericParams, beforeParams, hk,
                          isMagic = crucial.magic.len > 0)
      let beforeBody = dest.len
      # a bodyless template is only valid as a custom pragma, a plugin's entry or a borrow
      lacksBody = it.n.isDotToken and (kind == MacroY or
        kind == TemplateY and crucial.flags * {PragmaP, PluginP, BorrowP} == {})
      if not it.n.isDotToken and pass != checkConceptProc and hasForeignBody(kind, crucial):
        # A doc comment, `runnableExamples` or a fallback: Nim drops it too.
        dest.addDotToken()
        skip it.n
        c.closeScope() # close parameter scope
      elif not it.n.isDotToken:
        var list = createTokenBuf(0)
        let body = it.n
        it.n = bodyAsList(body, list)
        case pass
        of checkGenericInst:
          semBodyGenericInst(c, dest, it, crucial, symId, beforeParams, hk)
        of checkBody:
          semBodyCheckBody(c, dest, it, kind, crucial, symId,
                           beforeGenericParams, beforeParams, hookName, info)
        of checkSignatures:
          if hk notin {NoHook, CopyH, DupH}:
            # Known from the signature already, so a body checked before the
            # hook's own (`when` asking `needsHooks`, a `{.cyclic.}` sibling
            # instantiating the type) sees it. The body pass registers it
            # again, after validating the signature. `=copy` and `=dup` wait
            # for it: `checkCopyDupAgree` reports on the second of the two.
            let params = getParamsType(c, dest, beforeParams)
            if params.len >= 1:
              let obj = getObjSymId(c, params[0])
              registerHook(c, obj, symId, hk, c.routine.inGeneric > 0)
          dest.takeTree it.n
          c.closeScope() # close parameter scope
        of checkConceptProc:
          c.closeScope() # close parameter scope
          if it.n.isDotToken:
            inc it.n
          else:
            c.buildErr dest, it.n.info, "inside a `concept` a routine cannot have a body"
            skip it.n
        it.n = body
        skip it.n
      else:
        semEmptyBody(c, dest, it, kind, crucial, pass, symId, beforeParams, hookName, info)
      if c.routine.hasDefer and kind != TemplateY:
        # A template's `defer` is lowered where it is expanded: lowering it here
        # would close its `try` at the end of the expansion instead of the
        # caller's scope, as if the template body were a scope of its own.
        transformDefer dest, beforeBody
      dest.addParRi(it.n.endInfo)
      if not atToplevel and status in {OkNew, OkExistingFresh} and
          dest[declStart].kind == TagLit and dest[declStart].tagId == TagId(MethodS):
        # A statement of its own after the routine: in the body slot it would
        # give the routine one child too many.
        c.buildErr dest, info, "'method' is only allowed at top level"
      if attachErr.len > 0:
        c.buildErr dest, info, attachErr
      if nestedFwd:
        c.buildErr dest, info, "forward declarations are not supported inside a routine"
      if publicImplOfPrivateFwd:
        c.buildErr dest, nameInfo, "public implementation of a non-public forward declaration"
    finally:
      c.inGenericDefinition = outerGenericDefinition
      c.visOwner.setLen outerVisOwner
      c.routine = c.routine.parent
  if newName == NoSymId:
    producesVoid c, dest, info, it.typ
  if deferSignature:
    programs.publish symId, dest, declStart, SemcheckSignatureDeferred
  elif not implementedFwd:
    publish c, dest, symId, declStart
  onRoutineDeclSem c

  if lacksBody and pass == checkBody:
    # nothing to build a plugin from or to expand: neither has forward declarations
    c.buildErr dest, info, "implementation of '" & pool.symBasename(symId) & "' expected"
  elif kind == MacroY and pass == checkBody:
    let macroDecl = cursorAt(dest, declStart)
    let macroBinPath = compileMacroPlugin(c.g.config.nifcachePath, macroDecl, symId, info,
                                          c.hostCommandLineArgs, c.g.config.stdcacheRoot)
    if macroBinPath.len > 0:
      c.compiledMacros[symId] = macroBinPath

proc findMacroInvocs(c: SemContext; n: Cursor; kind: SymKind): seq[Cursor] =
  # find all macro/template identifiers in pragmas to invoke them with parent proc definition
  result = newSeq[Cursor]()
  if kind in RoutineKinds:
    var n = asRoutine(n).pragmas
    if n.substructureKind == PragmasU:
      n = sub(n) # bound the walk; peek only, never left
      while n.hasMore:
        if n.exprKind == ErrX or n.substructureKind == KvU:
          skip n
        elif pragmaKind(n) != NoPragma or callConvKind(n) != NoCallConv or
            (IgnoreStyleFeature in c.features and n.isIdent and
             pragmaKindByStyle(n.strId) != NoPragma):
          # known builtin pragma — skip; under ignoreStyle this also covers
          # variants like `noInline` / `no_inline` so they don't get
          # mis-routed to the macro-invocation path below.
          skip n
        else:
          let hasParRi = n.isTagLit
          let start = n
          if n.exprKind == CallX:
            inc n
          let name = getIdent(n)
          # `pragmaKind`: a builtin pragma in call syntax, `importc("x")`
          if name != StrId(0) and pragmaKind(n) == NoPragma and
              not isCustomPragmaTemplate(c, name) and
              not (name in c.userPragmas and not hasParRi):
            result.add start
            n = start
            skip n
          else:
            skip n

proc copyExcept(dest: var TokenBuf; n: var Cursor; excl: seq[Cursor]; i: var int) =
  ## Copies the subtree at `n` while dropping the subtrees listed in `excl`
  ## (which must appear in document order).
  if i < excl.len and n == excl[i]:
    skip n, SkipFull
    inc i
  elif n.isTagLit:
    dest.addParLe(n.cursorTagId, n.info)
    n.into:
      while n.hasMore:
        copyExcept(dest, n, excl, i)
      dest.addParRi(n.endInfo)
  else:
    dest.takeTree n

proc transformMacroInvoc(c: var SemContext; dest: var TokenBuf; it: var Item; macroInvocsPos: seq[Cursor]) =
  # transform `proc foo() {.macrofoo, macrobar.}` to `macrobar: macrofoo: proc foo()`.
  var inBuf = createTokenBuf()

  # adds last one in macroInvocsPos to buf first as it is invoked last.
  let info = it.n.info
  for i in countdown(macroInvocsPos.len - 1, 0):
    inBuf.addParLe CallX, info
    var n = macroInvocsPos[i]
    if n.exprKind == CallX:
      n.into:
        assert n.isIdent
        inBuf.addSubtree n
        inc n
        while n.hasMore:
          inBuf.takeTree n
    else:
      assert n.isIdent
      inBuf.addSubtree n
    inBuf.addParLe StmtsS, info

  var n = it.n
  # copies the proc def to inBuf excepts all macros and templates to avoid
  # recursive macro invocations and invocations of them at unexpected places.
  var i = 0
  copyExcept(inBuf, n, macroInvocsPos, i)
  for i in 0 ..< macroInvocsPos.len:
    inBuf.addParRi  # close StmtsS
    inBuf.addParRi  # close CallX
  var it2 = Item(n: cursorAt(inBuf, 0), typ: c.types.autoType)
  #echo "macro invoc in: ", toString it2.n
  #let lastDestLen = dest.len
  semCall c, dest, it2, {}
  #[
  if dest.len > lastDestLen:
    echo "macro invoc out: ", toString cursorAt(dest, lastDestLen)
    endRead dest
  else:
    echo "macro invoc out: empty"
  ]#
  it.n = n
  it.typ = it2.typ

proc semProc(c: var SemContext; dest: var TokenBuf; it: var Item; kind: SymKind; pass: PassKind) =
  let macroInvocsPos = findMacroInvocs(c, it.n, kind)
  if macroInvocsPos.len > 0:
    if pass == checkBody:
      transformMacroInvoc(c, dest, it, macroInvocsPos)
    else:
      dest.takeTree it.n
  elif it.n.childCursor.isDotToken:
    # anon routine
    let info = it.n.childCursor.info
    let name = identToSym(c, "`anonproc", ProcY)

    var anons = createTokenBuf()
    semProcImpl c, anons, it, kind, pass, name
    let exprStart = dest.len
    dest.addParLe(ExprX, info)
    dest.addParLe(StmtsS, info)
    let anonTypePos = dest.len
    dest.add anons
    dest.addParRi()
    dest.addSymUse(name, info)
    dest.addParRi()
    let expected = it.typ
    it.typ = typeToCursor(c, dest, anonTypePos)
    commonType c, dest, it, exprStart, expected

  else:
    semProcImpl c, dest, it, kind, pass

proc isObjectOnlyPragmaMisplaced(p: Cursor; body: Cursor): bool =
  ## `packed` & co. are only for object types. Later passes replace the inline
  ## body of `ref object` / `ptr object` with a symbol that stands for the
  ## synthesized inner object type; accept that form as valid — the first
  ## pass has already validated the shape. A `distinct` view
  ## (`distinct openArray[T]`) is a view, too (#3251).
  let pk = pragmaKind(p)
  if pk notin {ViewP, HasViewP, InheritableP, FinalP, PackedP, UnionP, AcyclicP}:
    return false
  var b = body
  if b.typeKind in {RefT, PtrT}:
    inc b
  result = b.kind != Symbol and b.typeKind != ObjectT and
    not (pk in {ViewP, HasViewP} and b.typeKind == DistinctT)

proc checkObjectOnlyPragmas(c: var SemContext; dest: var TokenBuf; pragmasStart: int; body: Cursor) =
  ## Run on the written pragmas, so a user pragma or a pushed pragma that
  ## names `packed` & co. is checked like a written one.
  var found = false
  var p = readonlyCursorAt(dest, pragmasStart)
  if p.substructureKind == PragmasU:
    p.loopInto:
      if isObjectOnlyPragmaMisplaced(p, body): found = true
      skip p
  if not found: return
  var buf = createTokenBuf()
  p = readonlyCursorAt(dest, pragmasStart)
  buf.addParLe(p.cursorTagId, p.info)
  p.loopInto:
    if isObjectOnlyPragmaMisplaced(p, body):
      buildErr c, buf, p.info, $pragmaKind(p) & " pragma is only allowed on object types", p
      skip p
    else:
      buf.takeTree p
  buf.addParRi()
  dest.shrink pragmasStart
  dest.add buf

proc semTypePragmas(c: var SemContext; dest: var TokenBuf; n: var Cursor; sym: SymId; beforeExportMarker: int): CrucialPragma =
  result = CrucialPragma(sym: sym)
  let pragmasStart = dest.len
  semPragmas c, dest, n, result, TypeY # 2
  checkObjectOnlyPragmas c, dest, pragmasStart, n
  if result.magic.len > 0:
    exportMarkerBecomesNifTag c, dest, beforeExportMarker, result

proc isRefPtrObjectBody(c: SemContext; typ: Cursor): bool =
  ## True for the `ref`/`ptr` that `semTypeSection` produced from an inline
  ## `ref object`/`ptr object`: its pointee is the inner object symbol (or an
  ## invocation of it) that `buildInnerObjDecl` created.
  result = false
  if typ.typeKind in {RefT, PtrT}:
    var pointee = typ
    inc pointee
    if pointee.typeKind == InvokeT:
      inc pointee
    result = pointee.isSymbol and c.refObjOwners.hasKey(pointee.symId)

proc fitTypeToPragmas(c: var SemContext; dest: var TokenBuf; pragmas: CrucialPragma; typeStart: int) =
  if {ImportcP, ImportcppP} * pragmas.flags != {}:
    let typ = cursorAt(dest, typeStart)
    if isNominal(typ.typeKind) or isRefPtrObjectBody(c, typ):
      # ok: for `ref/ptr object` the importc pragma sits on the inner object
      discard
    elif typ.typeKind in {IntT, UIntT, FloatT, CharT, PointerT, CstringT}:
      let info = typ.info
      let kind = if ImportcP in pragmas.flags: ImportcP else: ImportcppP
      var attrs = createTokenBuf(8)
      attrs.addParLe(kind, info)
      attrs.addStrLit(pool.strings.getOrIncl(pragmas.externName), info)
      attrs.addParRi()
      if HeaderP in pragmas.flags:
        assert pragmas.headerFileTok.isStringLit
        attrs.addParLe(HeaderP, info)
        attrs.add pragmas.headerFileTok
        attrs.addParRi()
      # Imported aliases of scalar builtins must override the C spelling
      # (`importc`/`importcpp` + optional `header`) rather than stack with
      # existing builtin attributes like `(importc "int")`. The payload
      # shape varies per type kind: `(i 32)` carries a single bit-size
      # literal, `(pointer)` is empty, `(pointer (notnil))` wraps a
      # nilness annotation. We preserve the kind-specific payload, drop
      # any pre-existing attrs, then attach the new ones.
      var rebuilt = createTokenBuf(8 + attrs.len)
      var t = typ
      let tk = typ.typeKind
      rebuilt.addParLe(t.cursorTagId, t.info)
      t = sub(t) # (i/u/f/c/pointer/cstring; `t` is a copy
      case tk
      of IntT, UIntT, FloatT, CharT:
        takeTree rebuilt, t # bit-size literal
      of PointerT, CstringT:
        if t.hasMore and t.substructureKind in {NotnilU, NilU, UncheckedU}:
          takeTree rebuilt, t
      else: discard
      while t.hasMore:
        skip t
      rebuilt.addUnstructured cursorAt(attrs, 0)
      rebuilt.addParRi()
      dest.replace cursorAt(rebuilt, 0), typeStart
    else:
      let err = "cannot import type " & typeToString(typ)
      c.buildErrAt dest, typeStart, err

proc takeInnerObjPragmas(dest: var TokenBuf; n: var Cursor; basename: string) =
  ## Copy the pragmas of a `ptr/ref object` to its inner object; an `importc`
  ## name loses a trailing `*` and a bare `importc` gets the outer name.
  if n.substructureKind == PragmasU:
    dest.takeInto n:
      while n.hasMore:
        var p = n
        let isKv = p.substructureKind == KvU
        if isKv: inc p
        let kind = p.pragmaKind
        if kind in {ImportcP, ImportcppP}:
          let pragmaInfo = p.info
          var cname = basename
          if isKv:
            inc p
            if p.isStringLit: cname = pool.strings[p.strId]
          if cname.endsWith('*'):
            cname = cname.substr(0, cname.len - 2).strip(leading = false)
          dest.buildTree KvU, pragmaInfo:
            dest.addIdent(if kind == ImportcP: "importc" else: "importcpp", pragmaInfo)
            dest.addStrLit(cname, pragmaInfo)
          skip n
        else:
          takeTree dest, n
  else:
    takeTree dest, n

proc buildInnerObjDecl(c: var SemContext; decl: Cursor; sym: var SymId): TokenBuf =
  ## build inner object type declaration from full ref/ptr object decl
  result = createTokenBuf(64)

  # make anon object symbol from `sym` and set `sym` to it:
  let isGlobal = not pool.symIsLocal(sym)
  let basename = pool.symBasename(sym)
  var objName = basename & ".Obj"
  if isGlobal: c.makeGlobalSym(objName)
  else: c.makeLocalSym(objName)
  sym = pool.symId(objName)

  var n = decl
  result.addParLe(n.cursorTagId, n.info) # (type
  n.into:
    result.addSymDef(sym, n.info)
    skip n, SkipName # name
    takeTree result, n # copy exported (?)
    takeTree result, n # copy typevars
    # ^ may need to build fresh identifiers
    takeInnerObjPragmas result, n, basename
    assert n.typeKind in {RefT, PtrT}
    n.into: # (ref/ptr
      takeTree result, n # copy (object)
    result.addParRi(n.endInfo) # ) from type

proc invokeInnerObj(c: var SemContext; dest: var TokenBuf; genericsPos: int; objSym: SymId; info: NifLineInfo) =
  var params = cursorAt(dest, genericsPos)
  if params.substructureKind == TypevarsU:
    # build an invocation of the inner object type; enterScope bounds the
    # walk (the typevars' close token is elided under -d:virtualParRi)
    params = sub(params)
    var invokeBuf = createTokenBuf(16)
    invokeBuf.buildTree InvokeT, info:
      invokeBuf.addSymUse(objSym, info)
      while params.hasMore:
        let typevar = asTypevar(params).name
        if typevar.isSymbolDef:
          invokeBuf.addSymUse(typevar.symId, typevar.info)
        else:
          # assume it was left as an identifier
          invokeBuf.addSubtree typevar
        skip params
    dest.add invokeBuf
  else:
    # enough to use object sym directly
    dest.addSymUse(objSym, info)

proc holdsByValue(t: Cursor; target: SymId; visited: var HashSet[SymId]): bool

proc componentsHoldByValue(n: Cursor; target: SymId; visited: var HashSet[SymId]): bool =
  ## Walks the fields of an object body from `n` on, into `case` and `when`
  ## branches. Skips anything else, such as an `err` left by a field that did
  ## not semcheck, which `nextField` would reject.
  result = false
  var n = n
  while not result and n.hasMore:
    let k = n.substructureKind
    if k in {FldU, GfldU}:
      result = holdsByValue(asLocal(n).typ, target, visited)
    elif k in {CaseU, WhenU, StmtsU, ElseU, OfU, ElifU}:
      var branch = sub(n)
      if k in {OfU, ElifU}:
        skip branch # the `of` values or the `elif` condition
      result = componentsHoldByValue(branch, target, visited)
    skip n

proc holdsByValue(t: Cursor; target: SymId; visited: var HashSet[SymId]): bool =
  ## Does a value of type `t` store a `target` inline: through object fields
  ## and base objects, tuple and array elements or a distinct base? Every
  ## other type, `ref` and `ptr` among them, stores its target elsewhere.
  ## A declaration whose body is not semchecked yet has no symbols to follow.
  ## `target == SymId(0)` asks for any `.view` type instead (#3251). In a
  ## generic body a view is also an invocation of a `.view` generic, such as
  ## `openArray[T]`; a field of type `T` is decided per instance.
  result = false
  if t.kind == Symbol:
    let s = t.symId
    if s == target: return true
    if visited.containsOrIncl(s): return false
    let res = tryLoadSym(s)
    if res.status == LacksNothing and res.decl.symKind == TypeY:
      let decl = asTypeDecl(res.decl)
      if target == SymId(0) and (hasPragma(decl.pragmas, ViewP) or
          hasPragma(decl.pragmas, HasViewP)):
        return true
      result = not decl.isGeneric and holdsByValue(decl.body, target, visited)
  elif t.typeKind == InvokeT:
    if target == SymId(0):
      let head = t.childCursor
      if head.kind == Symbol:
        let res = tryLoadSym(head.symId)
        result = res.status == LacksNothing and res.decl.symKind == TypeY and
          hasPragma(asTypeDecl(res.decl).pragmas, ViewP)
  elif t.typeKind in {DistinctT, ArrayT, UarrayT}:
    result = holdsByValue(t.childCursor, target, visited)
  elif t.typeKind == TupleT:
    var n = sub(t)
    while not result and n.hasMore:
      result = holdsByValue(getTupleFieldType(n), target, visited)
      skip n
  elif t.typeKind == ObjectT:
    var n = sub(t)
    var base = n
    if base.typeKind in {RefT, PtrT}:
      inc base # `ref object of B` names B's object as `ref B.Obj`
    result = holdsByValue(base, target, visited)
    skip n
    result = result or componentsHoldByValue(n, target, visited)

proc semFieldDefaults(c: var SemContext; dest: var TokenBuf; n: var Cursor) =
  ## Copies a checked object body and types each field's default, which the
  ## signature phase carried as written (`semLocal`). Runs in the body phase
  ## when it reaches the declaration, or earlier on demand
  ## (`loadSymWithPhase`), in the declaration's scope: a default may use any
  ## routine, constant or type of the module, and every layout is known.
  if n.isTagLit:
    let isField = n.substructureKind in {FldU, GfldU}
    dest.takeInto n:
      if isField:
        takeTree dest, n # name
        takeTree dest, n # export marker
        takeTree dest, n # pragmas
        let typeStart = dest.len
        semFieldDefaults c, dest, n # type: may be an object with fields itself
        if n.isDotToken or readonlyCursorAt(dest, typeStart).typeKind == ErrT:
          # no default, or the field's type is the error already reported
          takeTree dest, n
        else:
          var it = Item(n: n, typ: typeToCursor(c, dest, typeStart))
          semExpr c, dest, it
          n = it.n
      while n.hasMore:
        semFieldDefaults c, dest, n
  else:
    takeTree dest, n

proc markHasView(c: var SemContext; dest: var TokenBuf; declStart, typeStart: int;
                 sym: SymId) =
  ## An `object` or `distinct` type that holds a view by value borrows like a
  ## view does. It gets the internal `.hasView` pragma here: the calling
  ## convention (see `firstParamPassedByRef`) and the borrow rules ask the
  ## declaration, so they never have to search a type for a view (#3251). It
  ## does not become a `.view` itself: a `var` of it is an ordinary pointer
  ## (see `varIsTheView`), so its other fields stay writable. A generic
  ## instance is decided here too, as whether `Option[T]` holds a view depends
  ## on `T`. The inner object of a `ref object` lives on the heap and is not
  ## checked.
  let body = readonlyCursorAt(dest, typeStart)
  if body.typeKind notin {ObjectT, DistinctT} or c.refObjOwners.hasKey(sym):
    return
  var pragmasPos = declStart + tokenWidth(readonlyCursorAt(dest, declStart))
  for i in 0 ..< 3: # name, export marker, generic params
    pragmasPos += subtreeWidth(readonlyCursorAt(dest, pragmasPos))
  let pragmas = readonlyCursorAt(dest, pragmasPos)
  if hasPragma(pragmas, ViewP) or hasPragma(pragmas, HasViewP): return
  var visited = initHashSet[SymId]()
  if not holdsByValue(body, SymId(0), visited): return
  var newPragmas = createTokenBuf(8)
  if pragmas.isDotToken:
    newPragmas.addParLe(PragmasU, body.info)
  else:
    newPragmas.addParLe(PragmasU, pragmas.info)
    var p = sub(pragmas)
    while p.hasMore:
      newPragmas.takeTree p
  newPragmas.addParLe(HasViewP, body.info)
  newPragmas.addParRi()
  newPragmas.addParRi()
  dest.replace cursorAt(newPragmas, 0), pragmasPos

proc declareSumTypeBranches(c: var SemContext; dest: var TokenBuf; n: var Cursor) =
  ## The `anum` a sum type synthesized (`synthSumTypeDiscriminator`), met as a
  ## declaration: in a generic routine's instance it is a copy whose branch
  ## constructors were renamed, so those are declared now, in the scope of the
  ## type, as the definition's were.
  let anumStart = dest.len
  dest.takeTree n
  var e = readonlyCursorAt(dest, anumStart)
  e.into:
    skip e # base type
    skip e # owner type
    while e.hasMore:
      let efldStart = e
      var name = StrId(0)
      var sym = SymId(0)
      e.into:
        sym = e.symId
        skip e # name
        skip e # export marker
        skip e # pragmas
        skip e # type
        e.into: # (tup ordinal "name")
          skip e
          name = e.strId
          skip e
      if not prog.mem.hasKey(sym) and c.typeDeclScope != nil:
        var efldBuf = createTokenBuf(10)
        efldBuf.addSubtree efldStart
        programs.publish sym, efldBuf, c.phase
        c.typeDeclScope.addOverloadable(name, Sym(kind: EfldY, name: sym, pos: ImportedPos))

proc isAnumDecl(n: Cursor): bool =
  ## the declaration of a sum type's synthesized `anum`
  n.stmtKind == TypeS and asTypeDecl(n).body.typeKind == AnumT

proc isEarlyCheckedType(c: var SemContext; s: SymId): bool =
  ## Checked ahead of its in-order visit by `tryCheckDeclEarly`
  c.phase in {SemcheckSignatures, SemcheckBodies} and prog.mem.hasKey(s) and
    prog.mem[s].phase >= c.phase and
    canCheckTypeEarly(c, readonlyCursorAt(prog.mem[s].buffer, 0), c.phase)

proc semTypeSectionImpl(c: var SemContext; dest: var TokenBuf; n: var Cursor) =
  let startCursor = n
  let nameCursor = n.childCursor
  let deferred = c.phase == SemcheckBodies and nameCursor.kind == SymbolDef and
    prog.mem.signatureDeferred(nameCursor.symId)
  var deferType = false
  if nameCursor.kind == SymbolDef and isEarlyCheckedType(c, nameCursor.symId):
    # a concept that a child declared earlier in the section inherits from was
    # checked then; checking it again would declare a second `Self`. Likewise
    # an object used earlier (`object of Base`, a generic instantiated before
    # its declaration): a second check of a sum type would synthesize a second
    # discriminator and second branch constructors (nimony#3427)
    dest.add prog.mem[nameCursor.symId].buffer
    skip n
    return
  let declStart = dest.len
  var delayed = default(DelayedSym)
  var isRefPtrObj = false
  var innerObjDecl = initTokenBuf()
  var redeclared = false
  dest.addParLe(n.cursorTagId, n.info)
  n.into:
    # name, export marker, generic params, pragmas, body
    delayed = handleSymDef(c, dest, n, TypeY) # 0
    let beforeExportMarker = dest.len
    let typeIsExported = handleExportMarker(c, dest, n) # 1

    let beforeGenerics = dest.len
    var isGeneric: bool
    let prevGeneric = c.routine.inGeneric
    let prevGenericDefinition = c.inGenericDefinition
    let prevInst = c.routine.inInst
    let prevVisOwner = c.visOwner.len
    if prevGenericDefinition > 0 and c.currentScope.kind == NormalScope:
      c.genericLocalTypes.incl delayed.s.name
    if n.isDotToken:
      takeTree dest, n
      isGeneric = false
    else:
      let oldScopeKind = c.currentScope.kind
      openScope c
      semGenericParams c, dest, n
      # copy toplevel scope status for exported fields
      c.currentScope.kind = oldScopeKind
      isGeneric = true

    let crucial = semTypePragmas(c, dest, n, delayed.s.name, beforeExportMarker)
    # `type T = ref object` is split into the alias `T` and the object `T.Obj`.
    # The type a user names -- and the one a sum type constructor must produce
    # -- is `T`, so it is `T` that owns a synthesized `anum`, not `T.Obj`.
    let ownerSym = c.refObjOwners.getOrDefault(delayed.s.name, delayed.s.name)
    if delayed.status == OkExistingFresh and InjectP in crucial.flags:
      # symbol is injected, add it to scope
      delayed.status = OkNew

    if c.phase == SemcheckSignatures or deferred or
        (delayed.status in {OkNew, OkExistingFresh} and
          c.phase != SemcheckTopLevelSyms):
      # body:
      if n.isDotToken:
        takeTree dest, n
      else:
        let typeStart = dest.len
        c.typesInProgress.add delayed.s.name
        let canDefer = c.routine.canDeferTypes
        let unresolved = c.routine.unresolvedTypes
        c.routine.canDeferTypes = c.phase == SemcheckSignatures and
          c.currentScope.kind == ToplevelScope and c.routine.kind == NoSym
        case n.typeKind
        of EnumT, HoleyEnumT:
          semEnumType(c, dest, n, delayed.s.name, beforeExportMarker, crucial.size)
        of AnumT:
          declareSumTypeBranches c, dest, n
        of RefT, PtrT:
          var obj = n
          inc obj
          if obj.typeKind == ObjectT:
            isRefPtrObj = true
            var objSym = delayed.s.name
            innerObjDecl = buildInnerObjDecl(c, startCursor, objSym)
            c.refObjOwners[objSym] = delayed.s.name
            dest.addParLe(n.cursorTagId, n.info) # ref/ptr tag
            n.into:
              invokeInnerObj(c, dest, beforeGenerics, objSym, n.info)
              skip n
              dest.addParRi(n.endInfo)
          else:
            semLocalTypeImpl c, dest, n, InTypeSection, typeIsExported, ownerSym
        of NoType, ErrT, AtT, AndT, OrT, NotT, ProcT, FuncT, IteratorT, ConverterT, MethodT, MacroT,
           TemplateT, ObjectT, ProctypeT, IT, UT, FT, CT, BoolT, VoidT, ArrayT, VarargsT,
           StaticT, TupleT, ClosureTupleT, MutT, OutT, LentT, SinkT, OwnedT, NiltT, ConceptT,
           DistinctT, ItertypeT, RangetypeT, UarrayT, SetT, AutoT, SymkindT, TypekindT, TypedescT,
           UntypedT, TypedT, CstringT, PointerT, OrdinalT, PluginCallT:
          semLocalTypeImpl c, dest, n, InTypeSection, typeIsExported, ownerSym
        deferType = c.routine.unresolvedTypes != unresolved
        c.routine.canDeferTypes = canDefer
        c.routine.unresolvedTypes = unresolved
        discard c.typesInProgress.pop()
        if c.inGenericDefinition == 0:
          # a cycle is found once its last member is checked: every other
          # member's body is semchecked by then
          var visited = initHashSet[SymId]()
          if holdsByValue(cursorAt(dest, typeStart), delayed.s.name, visited):
            dest.shrink typeStart
            c.buildErr dest, delayed.info,
              "illegal recursion in type '" & pool.symBasename(ownerSym) & "'"
        fitTypeToPragmas(c, dest, crucial, typeStart)
        markHasView(c, dest, declStart, typeStart, delayed.s.name)
        let body = readonlyCursorAt(dest, typeStart)
        let bodyInfo = body.info
        if body.typeKind != ErrT:
          discard reportTypeNotAllowed(c, dest, body, PosTypeDecl, TypeY,
                                       typeStart, bodyInfo)
    else:
      if n.typeKind in {RefT, PtrT}:
        var obj = n
        inc obj
        if obj.typeKind == ObjectT:
          # handle these here too for better forward decls
          isRefPtrObj = true
          var objSym = delayed.s.name
          innerObjDecl = buildInnerObjDecl(c, startCursor, objSym)
          c.refObjOwners[objSym] = delayed.s.name
          dest.addParLe(n.cursorTagId, n.info) # ref/ptr tag
          n.into:
            invokeInnerObj(c, dest, beforeGenerics, objSym, n.info)
            skip n
            dest.addParRi(n.endInfo)
      if not isRefPtrObj: # body not already handled
        if c.phase == SemcheckBodies and n.typeKind == ObjectT:
          # the declaration was checked in the signature phase: its field
          # defaults are now
          semFieldDefaults c, dest, n # body
        elif isGeneric:
          # capture typevars for instantiation of forward declared types to work
          var ctx = createUntypedContext(addr c, UntypedForwardGeneric)
          addParams(ctx, dest, beforeGenerics)
          semTemplBody ctx, dest, n # body
        else:
          dest.takeTree n # body
    if isGeneric:
      closeScope c
      c.inGenericDefinition = prevGenericDefinition
      c.routine.inGeneric = prevGeneric # revert increase by semGenericParams
      c.routine.inInst = prevInst
      c.visOwner.setLen prevVisOwner

    redeclared = c.addSymForwardError(delayed)
    dest.addParRi(n.endInfo)

  if redeclared:
    # The whole declaration becomes the error: later phases read a type
    # declaration by position and an extra child would derail them.
    dest.shrink declStart
    c.buildErr dest, delayed.info, "attempt to redeclare: " & pool.strings[delayed.lit]
    return

  if deferType:
    programs.publish delayed.s.name, dest, declStart, SemcheckSignatureDeferred
  else:
    publish c, dest, delayed.s.name, declStart

  if isRefPtrObj:
    if c.phase > SemcheckTopLevelSyms:
      var topLevelDest = createTokenBuf(64)
      var topLevelRead = beginRead(innerObjDecl)
      var phase = SemcheckTopLevelSyms
      swap c.phase, phase
      semTypeSection c, topLevelDest, topLevelRead
      swap c.phase, phase
      innerObjDecl = topLevelDest
    if c.phase > SemcheckSignatures:
      # need to go through signature phase if not applied yet since decl already has sym
      var sigDest = createTokenBuf(64)
      var sigRead = beginRead(innerObjDecl)
      var phase = SemcheckSignatures
      swap c.phase, phase
      semTypeSection c, sigDest, sigRead
      swap c.phase, phase
      innerObjDecl = sigDest
    var decl = beginRead(innerObjDecl)
    # the object goes before the alias that names it: a copy of the section
    # (a generic instance) renames a use only after the declaration
    var objDest = createTokenBuf(64)
    # the `anum` the signature check synthesized precedes the object
    while decl.hasMore and isAnumDecl(decl):
      objDest.takeTree decl
    semTypeSection c, objDest, decl
    dest.insert objDest, declStart

proc semTypeSection(c: var SemContext; dest: var TokenBuf; n: var Cursor) =
  ## A sum type's synthesized `anum` precedes the declaration that owns it, so
  ## that an instance of a generic routine, which checks its local types one
  ## by one, knows it when it checks the object. Its branch constructors join
  ## the scope of that declaration: both exist only as far as the declaration
  ## does. A call argument's check that is then dropped for the argument as
  ## written (`untyped`) takes them along (#3416).
  var sumtypes = createTokenBuf()
  swap c.declSumtypes, sumtypes
  let outerScope = c.typeDeclScope
  c.typeDeclScope = c.currentScope
  let declStart = dest.len
  semTypeSectionImpl c, dest, n
  c.typeDeclScope = outerScope
  swap c.declSumtypes, sumtypes
  if sumtypes.len > 0:
    dest.insert sumtypes, declStart

proc addTupleAccess(buf: var TokenBuf; lvalue: SymId; i: int; info: NifLineInfo) =
  buf.addParLe(TupatX, info)
  buf.addSymUse(lvalue, info)
  buf.addIntLit(i, info)
  buf.addParRi()

proc semUnpackDecl(c: var SemContext; dest: var TokenBuf; it: var Item) =
  case c.phase
  of SemcheckTopLevelSyms:
    dest.takeTree it.n
    return
  of SemcheckSignatureDeferred, SemcheckSignaturesInProgress, SemcheckSignatures:
    var kindTag = it.n
    while kindTag.stmtKind == UnpackdeclS:
      inc kindTag # unpackdecl tag
      skip kindTag, SkipValue # value
      assert kindTag.substructureKind == UnpacktupU
      inc kindTag # unpacktup tag
    let kind = kindTag.symKind
    if kind != ConstY:
      dest.takeTree it.n
      return
  of SemcheckBodiesInProgress, SemcheckBodies: discard

  let info = it.n.info
  it.n.into: # skip tag
    # `(unpackdecl VALUE (unpacktup ...) T?)`: `let (a, b): T = x` types the
    # value as `T`
    var expected = c.types.autoType
    var declared = it.n
    skip declared # value
    skip declared # unpacktup
    var typeBuf = createTokenBuf(8)
    if declared.hasMore:
      expected = semLocalType(c, typeBuf, declared)
    var tup = Item(n: it.n, typ: expected)
    let tupInfo = tup.n.info
    var tupBuf = createTokenBuf(16)
    semExpr c, tupBuf, tup
    it.n = tup.n
    let tupleType = skipModifier(tup.typ)
    if tupleType.typeKind != TupleT:
      c.buildErr dest, tupInfo, "expected tuple for tuple unpacking"
      while it.n.hasMore: skip it.n
    else:
      if it.n.substructureKind != UnpacktupU:
        error "illformed AST: `unpacktup` inside `unpackdecl` expected, got ", it.n
      it.n.into: # skip unpacktup tag
        var kindTag = it.n
        while kindTag.stmtKind == UnpackdeclS:
          # skip nested unpacks as well
          inc kindTag # unpackdecl tag
          skip kindTag, SkipValue # value
          assert kindTag.substructureKind == UnpacktupU
          inc kindTag # unpacktup tag
        let kind = kindTag.symKind
        let tmpName = identToSym(c, "`tmptup", kind)

        # build local for tuple:
        let tmpStart = dest.len
        dest.buildTree kind, info:
          dest.addSymDef(tmpName, info) # 0: name
          dest.addDotToken() # 1: export
          dest.addDotToken() # 2: pragma
          dest.addSubtree tupleType # 3: type
          dest.add tupBuf # 4: value
        publish c, dest, tmpName, tmpStart

        # iterate over unpacktup:
        var declBuf = createTokenBuf(32)
        var i = 0
        while it.n.hasMore:
          let declInfo = it.n.info
          if it.n.stmtKind == UnpackdeclS:
            takeInto declBuf, it.n:
              assert it.n.isDotToken # value
              inc it.n
              declBuf.addTupleAccess(tmpName, i, declInfo)
              takeTree declBuf, it.n # unpacktup
              if it.n.hasMore: takeTree declBuf, it.n # type
          else:
            takeInto declBuf, it.n:
              takeTree declBuf, it.n # 0: name
              takeTree declBuf, it.n # 1: export
              takeTree declBuf, it.n # 2: pragma
              takeTree declBuf, it.n # 3: type
              assert it.n.isDotToken # value
              inc it.n
              declBuf.addTupleAccess(tmpName, i, declInfo) # 4: value
          var decl = cursorAt(declBuf, 0)
          semStmt c, dest, decl, false
          declBuf.shrink 0
          inc i
      if it.n.hasMore: skip it.n # type, already used for the value
  producesVoid c, dest, info, it.typ

proc semUsing(c: var SemContext; output: var TokenBuf; n: var Cursor) =
  # `using` has no runtime effect: the checked entries live in `usingStmtMap`
  # only, a type class in the output would reach the Final IR as an `or`.
  var dest = createTokenBuf(16)
  takeInto dest, n:
    while n.hasMore:
      assert n.substructureKind == FldU
      takeInto dest, n:
        var ident = StrId(0)
        if n.isIdent:
          ident = n.strId
          takeTree dest, n
        else:
          c.buildErr dest, n.info, "identifier is expected", n
          skip n

        # export marker
        if n.isDotToken:
          takeTree dest, n
        else:
          c.buildErr dest, n.info, "identifiers under using statements cannot be exported", n
          skip n

        # pragma
        # currently no pragmas can be used in using statements
        if n.isDotToken:
          takeTree dest, n
        elif n.substructureKind == PragmasU:
          c.buildErr dest, n.info, "using statements supports no pragmas", n
          skip n
        else:
          c.buildErr dest, n.info, "illformed AST inside using statement", n
          skip n

        let typ = semLocalType(c, dest, n)
        if ident != StrId(0):
          c.usingStmtMap[ident] = typ

        if n.isDotToken:
          takeTree dest, n
        else:
          c.buildErr dest, n.info, "illformed AST inside using statement", n
          skip n
  if hasErrorSince(dest, 0):
    output.add dest # an erroneous entry stays for the error report

proc semDo(c: var SemContext; dest: var TokenBuf; it: var Item; pass: PassKind) =
  let info = it.n.info
  var anons = createTokenBuf()
  it.n.into:
    # transform the do notation to an anon proc
    anons.addParLe(ProcS, info)
    anons.addEmpty info # name
    anons.addEmpty3 info # export, pattern, typevars
    anons.takeTree it.n  # params
    anons.takeTree it.n  # return type
    anons.addEmpty info  # pragma
    anons.addEmpty info  # effects
    anons.takeTree it.n  # body
    anons.addParRi(it.n.endInfo)
  var anonIt = Item(n: beginRead(anons), typ: it.typ)
  semProc c, dest, anonIt, ProcY, pass
  it.typ = anonIt.typ
