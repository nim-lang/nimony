# included in sem.nim

proc semObjectComponent(c: var SemContext; dest: var TokenBuf; n: var Cursor;
                        state: var SemObjectState) =
  case n.substructureKind
  of FldU:
    if state.guarded:
      semLocal(c, dest, n, GfldY)
    else:
      semLocal(c, dest, n, FldY)
  of GfldU:
    semLocal(c, dest, n, GfldY)
  of WhenU:
    var it = Item(n: n, typ: c.types.autoType)
    semWhenImpl(c, dest, it, ObjectWhen, state)
    n = it.n
  of CaseU:
    var probe = n
    inc probe
    if probe.substructureKind == FldU:
      inc probe
    let isGuardedCase = probe.isDotToken
    if isGuardedCase:
      if state.isAnum:
        c.buildErr dest, n.info,
          "only one empty `case` section is allowed in an object type"
      state.isAnum = true
    let oldGuarded = state.guarded
    if isGuardedCase:
      state.guarded = true
    var it = Item(n: n, typ: c.types.autoType)
    semCaseImpl(c, dest, it, ObjectCase, state)
    state.guarded = oldGuarded
    n = it.n
  of StmtsU:
    n.into:
      while n.hasMore:
        semObjectComponent c, dest, n, state
  of NilU:
    takeTree dest, n
  else:
    buildErr c, dest, n.info, "illformed AST inside object: " & asNimCode(n)
    skip n

proc countInheritedFieldNames(objType: Cursor; counts: var Table[string, int]; depth = 0) =
  ## Walk `objType`'s base chain, counting field names (by basename) so that a
  ## field shadowing an inherited one continues the numbering (`.1`, `.2`, …).
  ## For a non-inheriting object this leaves `counts` empty, so every field is
  ## numbered `.0` — independent of semcheck order.
  if depth > 50: return # guard against malformed inheritance cycles
  var t = objType
  if t.typeKind in {RefT, PtrT}: inc t
  discard skipInvoke(t) # field names do not depend on the generic arguments
  if t.kind != Symbol: return
  let res = tryLoadSym(t.symId)
  if res.status != LacksNothing: return
  let decl = asTypeDecl(res.decl)
  if decl.kind != TypeY: return
  var body = decl.body
  if body.typeKind in {RefT, PtrT}: inc body
  if body.typeKind != ObjectT: return
  var n = body
  n = sub(n) # into (object; bound the walk, `n` is a copy
  let baseType = n
  skip n # skip inheritance slot
  var iter = initObjFieldIter()
  while nextField(iter, n):
    var f = n
    inc f # skip fld/gfld tag
    if f.isSymbolDef:
      var name = pool.symBasename(f.symId)
      counts[name] = counts.getOrDefault(name, 0) + 1
    skip n # advance past this whole field
  if not baseType.isDotToken:
    countInheritedFieldNames(baseType, counts, depth+1)

proc semObjectType(c: var SemContext; dest: var TokenBuf; n: var Cursor;
                   state: var SemObjectState) =
  # `c.fieldCounts` is scoped to the object type being declared. Save and clear
  # it so a nested anonymous object type (an inline field type) gets its own
  # numbering; restore the outer object's counts on exit.
  var savedFieldCounts = initTable[string, int]()
  swap savedFieldCounts, c.fieldCounts
  dest.takeInto n:
    # inherits from?
    if n.isDotToken:
      takeTree dest, n
    else:
      let beforeType = dest.len
      let info = n.info
      let unresolved = c.routine.unresolvedTypes
      semLocalTypeImpl c, dest, n, InLocalDecl
      var parent = readonlyCursorAt(dest, beforeType)
      if parent.typeKind in {RefT, PtrT}: inc parent
      if c.inGenericDefinition == 0 and parent.isSymbol: # may be declared later
        discard loadSymWithPhase(c, parent.symId, SemcheckSignatures)
      let inheritsFrom = cursorAt(dest, beforeType)
      if c.inGenericDefinition == 0 and c.routine.unresolvedTypes == unresolved and
          not isInheritable(inheritsFrom, true):
        let msg = "cannot inherit from type: " & asNimCode(inheritsFrom)
        # the type is the origin: an erroneous type keeps its own diagnostic
        c.combineErr dest, beforeType, info, msg
      else:
        # seed the field-name counts from the base chain so a shadowing field
        # continues the numbering (`.1`, …); fresh names start at `.0`.
        countInheritedFieldNames(inheritsFrom, c.fieldCounts)
    if n.isDotToken:
      takeTree dest, n
    else:
      # object fields:
      let oldScopeKind = c.currentScope.kind
      withNewScope c:
        # copy toplevel scope status for exported fields
        c.currentScope.kind = oldScopeKind
        while n.hasMore:
          semObjectComponent c, dest, n, state
  swap c.fieldCounts, savedFieldCounts

proc semTupleType(c: var SemContext; dest: var TokenBuf; n: var Cursor) =
  dest.addParLe(TupleT, n.info)
  n.into: # the input tag may be TupX, hence no `takeInto`
    # tuple fields:
    withNewScope c:
      while n.hasMore:
        if n.substructureKind == KvU:
          dest.takeInto n:
            let nameCursor = n
            let name = takeIdent(n)
            if name == StrId(0):
              c.buildErr dest, nameCursor.info, "invalid tuple field name", nameCursor
            else:
              dest.addIdent(name, nameCursor.info)
            semLocalTypeImpl c, dest, n, InLocalDecl
        else:
          semLocalTypeImpl c, dest, n, InLocalDecl
    dest.addParRi(n.endInfo)

type
  EnumTypeState = object
    isBoolType: bool # `bool` is a magic enum and needs special handling
    isExported: bool
    enumType: SymId
    thisValue: xint
    hasHole: bool
    hasPrevField: bool # a field was declared before the current one
    declaredNames: HashSet[StrId]

proc semEnumField(c: var SemContext; dest: var TokenBuf; n: var Cursor; state: var EnumTypeState)

func sizeToBaseType(c: var SemContext; size: int; signed: bool): Cursor =
  ## Maps a `{.size: X.}` value in bytes to the corresponding integer type.
  ## Matches Nim's C codegen: 1 -> uint8, 2 -> uint16, 4 -> int32, 8 -> int64;
  ## 1 and 2 are signed when a field is negative.
  case size
  of 1: result = if signed: c.types.int8Type else: c.types.uint8Type
  of 2: result = if signed: c.types.int16Type else: c.types.uint16Type
  of 4: result = c.types.int32Type
  of 8: result = c.types.int64Type
  else: result = c.types.uint8Type

proc semEnumType(c: var SemContext; dest: var TokenBuf; n: var Cursor; enumType: SymId; beforeExportMarker: int; pragmaSize: int = 0) =
  let start = dest.len
  dest.takeInto n:
    let baseTypeStart = dest.len
    takeTree dest, n
    let magicToken = dest[beforeExportMarker]
    var state = EnumTypeState(enumType: enumType, thisValue: createXint(0'i64), hasHole: false,
      isBoolType: magicToken.isTagLit and globalTags.tags[magicToken.tagId] == $BoolT,
      isExported: not magicToken.isDotToken)
    var signed = false
    var lastValue = state.thisValue
    while n.substructureKind == EfldU:
      semEnumField(c, dest, n, state)
      if state.thisValue.isNegative:
        signed = true
      lastValue = state.thisValue
      inc state.thisValue
      state.hasPrevField = true
    if state.hasHole:
      dest.retagAt(start, HoleyEnumT, readonlyCursorAt(dest, start).info)
    var baseType: Cursor
    if pragmaSize > 0:
      baseType = sizeToBaseType(c, pragmaSize, signed)
    elif signed:
      baseType = c.types.int32Type
    else:
      var err = false
      let max = asUnsigned(lastValue, err)
      # according to old size align computation:
      if max <= high(uint8).uint64:
        baseType = c.types.uint8Type
      elif max <= high(uint16).uint64:
        baseType = c.types.uint16Type
      elif max <= high(uint32).uint64:
        baseType = c.types.int32Type # according to old codegen
      else:
        baseType = c.types.int64Type # according to old codegen
    dest.replace baseType, baseTypeStart

proc declareConceptSelf(c: var SemContext; dest: var TokenBuf; info: NifLineInfo) =
  let name = pool.strings.getOrIncl("Self")
  let result = identToSym(c, name, TypevarY)
  let s = Sym(kind: TypevarY, name: result,
              pos: dest.len)
  discard c.currentScope.addNonOverloadable(name, s)
  let declStart = dest.len
  buildTree dest, TypevarY, info:
    dest.addSymDef(result, info) # name
    dest.addDotToken() # export marker
    dest.addDotToken() # pragmas
    dest.addDotToken() # typ
    dest.addDotToken() # value
  publish c, dest, result, declStart

proc semInvoke(c: var SemContext; dest: var TokenBuf; n: var Cursor; context = InLocalDecl)

type
  ConceptParent = object
    head: SymId
    body: TokenBuf

proc semOneConceptParent(c: var SemContext; dest: var TokenBuf; n: var Cursor;
                         ownerSym: SymId; parents: var seq[ConceptParent]; hadError: var bool) =
  let info = n.info
  let parentName = if n.kind == Ident: pool.strings[n.strId] else: ""
  let before = dest.len
  if n.exprKind == AtX or n.typeKind == AtT or n.typeKind == InvokeT:
    semInvoke c, dest, n
  else:
    semLocalTypeImpl c, dest, n, InLocalDecl
  let parentType = cursorAt(dest, before)
  let ps = conceptParentHeadSym(parentType)
  if ps == SymId(0):
    # An ambiguous name (e.g. a concept redeclared next to `system`'s) sems to a
    # symbol choice, not a symbol: report the redeclaration instead of the
    # misleading "can only inherit from other concepts" (nim-lang/nimony#2260).
    # (The name lookup reports the ambiguity as an error around the choice.)
    var ambiguous = parentType.exprKind in {CchoiceX, OchoiceX}
    if parentType.exprKind == ErrX:
      let choice = parentType.childCursor
      ambiguous = choice.exprKind in {CchoiceX, OchoiceX}
      if not ambiguous:
        # the parent's own error, already in `dest`, is the diagnostic
        hadError = true
        return
    dest.shrink before
    hadError = true
    if ambiguous:
      c.buildErr dest, info, "ambiguous identifier" &
        (if parentName.len > 0: ": " & parentName else: "") & "; it is declared in multiple modules"
    else:
      c.buildErr dest, info, "concept can only inherit from other concepts"
    return
  dest.shrink before
  # a parent declared later in the section is checked first; one still in
  # progress inherits, directly or not, from this concept
  if ps == ownerSym or
      loadSymWithPhase(c, ps, SemcheckSignatures).status != LacksNothing and
        ensurePhase(ps, SemcheckSignatures) == PhaseCycle:
    hadError = true
    c.buildErr dest, info, "concept inheritance cycle detected"
    return
  if not isConceptSym(ps):
    hadError = true
    c.buildErr dest, info, "concept can only inherit from other concepts, got: " & typeToString(parentType)
    return
  if conceptExtends(ps, ownerSym):
    hadError = true
    c.buildErr dest, info, "concept inheritance cycle detected"
    return
  for existing in parents:
    if existing.head == ps:
      return
  var parent = ConceptParent(head: ps, body: createTokenBuf(8))
  parent.body.addSubtree parentType
  parents.add parent

proc semConceptParents(c: var SemContext; dest: var TokenBuf; n: var Cursor;
                      ownerSym: SymId; hadError: var bool): bool =
  let info = n.info
  if n.isDotToken:
    takeTree dest, n
    return false
  var parents: seq[ConceptParent] = @[]
  # `(and A B)` is the list this proc emits for several parents; a generic
  # concept's instance is checked again from that form
  if n.exprKind == ParX or n.typeKind == AndT:
    n.into:
      while n.hasMore:
        # the first refused parent's `(err)` takes the slot
        if hadError: skip n
        else: semOneConceptParent c, dest, n, ownerSym, parents, hadError
  else:
    semOneConceptParent c, dest, n, ownerSym, parents, hadError
  if hadError:
    discard "the slot is that error"
  elif parents.len == 0:
    dest.addDotToken()
  elif parents.len == 1:
    dest.add parents[0].body
  else:
    dest.addParLe(AndT, info)
    for p in parents:
      dest.add p.body
    dest.addParRi()
  result = parents.len > 0

proc semConceptType(c: var SemContext; dest: var TokenBuf; n: var Cursor; ownerSym: SymId) =
  let conceptStart = dest.len
  dest.takeInto n:
    # Nifler layout: `(concept S0 S1 Parents Body)` with two reserved slots.
    wantDot c, dest, n, "a concept has no parameters; use `Self` for the checked type"
    wantDot c, dest, n, "a concept cannot have pragmas"
    var parentsFailed = false
    let hasParents = semConceptParents(c, dest, n, ownerSym, parentsFailed)
    let oldScopeKind = c.currentScope.kind
    # `Self` is this concept's own: in the section's scope a later concept's
    # requirements would resolve to it
    withNewScope c:
      # make syms of routines in toplevel concept also toplevel:
      c.currentScope.kind = oldScopeKind
      if n.symKind == TypevarY:
        let selfStart = dest.len
        takeTree dest, n
        # Generic instantiations copy Self from the concept body; publish it so
        # requirement signatures can resolve the instantiated Self sym.
        var selfNode = cursorAt(dest, selfStart)
        inc selfNode
        if selfNode.isSymbolDef:
          publish c, dest, selfNode.symId, selfStart
      else:
        declareConceptSelf c, dest, n.info
      let bodyInfo = n.info
      if n.stmtKind == StmtsS:
        var hasLocalReqs = false
        dest.takeInto n:
          while n.hasMore:
            let k = n.symKind
            if k in RoutineKinds:
              hasLocalReqs = true
              var it = Item(n: n, typ: c.types.voidType)
              semProc(c, dest, it, k, checkConceptProc)
              n = it.n
            elif n.stmtKind == CommentS:
              takeTree dest, n
            else:
              buildErr c, dest, n.info, "illformed AST inside concept: " & asNimCode(n)
              skip n
        if not hasParents and not hasLocalReqs and not parentsFailed:
          c.buildErr dest, bodyInfo, "concept must declare at least one requirement or inherit from another concept"
      elif n.isDotToken:
        skip n
        if hasParents or parentsFailed:
          # a broken parent list already reported its own error; don't pile on
          dest.addParLe(StmtsS, bodyInfo)
          dest.addParRi()
        else:
          c.buildErr dest, bodyInfo, "concept must declare at least one requirement or inherit from another concept"
      else:
        bug "(stmts) or empty body expected, but got: ", n
        skip n
  onConceptDeclSem(c, ownerSym, dest, conceptStart)

proc copyPragmasWithoutHooks(dest: var TokenBuf; pragmas: Cursor) =
  ## An instance has its own hooks and `(methods)`; those of an imported
  ## generic type are generic and have no code.
  var n = pragmas
  if n.isDotToken:
    dest.addDotToken()
    return
  if not n.isTagLit:
    dest.copyTree pragmas
    return
  dest.takeInto n: # pragmas tag
    while n.hasMore:
      if n.isTagLit and (hookKind(n.cursorTagId) != NoHook or n.pragmaKind == MethodsP):
        skip n
      else:
        dest.takeTree n

proc subsGenericTypeFromArgs(c: var SemContext; dest: var TokenBuf;
                             info: NifLineInfo; instSuffix: string;
                             origin, targetSym: SymId; decl: TypeDecl; args: Cursor) =
  #[
  What we need to do is rather simple: A generic instantiation is
  the typical (type :Name ex generic_params pragmas body) tuple but
  this time the generic_params list the used `Invoke` construct for the
  instantiation.
  ]#
  var inferred = initTable[SymId, Cursor]()
  var err = 0

  dest.buildTree TypeS, info:
    dest.addSymDef(targetSym, info)
    dest.addDotToken() # export
    dest.buildTree InvokeT, info:
      dest.addSymUse(origin, info)
      var a = args
      var typevars = decl.typevars
      typevars = sub(typevars) # bound the typevar walk
      while a.hasMore and typevars.hasMore:
        var tv = typevars
        assert tv.substructureKind in {TypevarU, StaticTypevarU}
        inc tv
        assert tv.isSymbolDef
        inferred[tv.symId] = a
        takeTree dest, a
        skip typevars
      if a.hasMore:
        err = -1
      elif typevars.hasMore:
        err = 1
    # take the pragmas from the origin, but drop hook pragmas
    copyPragmasWithoutHooks(dest, decl.pragmas)
    if err == 0:
      var sc = SubsContext(params: addr inferred, instSuffix: instSuffix)
      subs(c, dest, sc, decl.body)
      addFreshSyms(c, sc)
    elif err == 1:
      dest.buildLocalErr info, "too few generic arguments provided"
    else:
      dest.buildLocalErr info, "too many generic arguments provided"

proc isRangeExpr(n: Cursor): bool =
  var n = n
  if n.exprKind notin {CallX, InfixX}:
    return false
  inc n
  let name = takeIdent(n)
  result = name != StrId(0) and pool.strings[name] == ".."

proc addRangeBound(c: var SemContext; dest: var TokenBuf; n: var Cursor) =
  ## Emit one bound of a range type. A bound that still mentions a generic
  ## value parameter (e.g. `N-1` in `range[0..N-1]` for `N: static[int]`) is
  ## kept symbolic and folded when the type is instantiated, mirroring how
  ## `semArrayType` defers a symbolic array length.
  if containsGenericParams(n):
    dest.addSubtree n
    skip n
  else:
    var err = false
    let value = asSigned(evalOrdinal(c, n), err)
    if err:
      c.buildErr dest, n.info, "could not evaluate as ordinal", n
    else:
      dest.addIntLit(value, n.info)
    skip n

proc addRangeValues(c: var SemContext; dest: var TokenBuf; n: var Cursor) =
  addRangeBound c, dest, n
  addRangeBound c, dest, n

proc rangeBase(t: TypeCursor): TypeCursor =
  ## The base type for a range with bounds of type `t`: a range of a subrange
  ## (`range[R(1)..R(3)]`) is carved out of R's base. Follows plain aliases.
  var body = t
  while body.isSymbol:
    let s = tryLoadSym(body.symId)
    if s.status != LacksNothing or s.decl.symKind != TypeY: return t
    body = asTypeDecl(s.decl).body
  result = if body.typeKind == RangetypeT: body.childCursor else: t

proc semRangeTypeFromExpr(c: var SemContext; dest: var TokenBuf; n: var Cursor; info: NifLineInfo) =
  let callStart = n # call tag
  n = sub(n)
  skip n # `..`
  dest.addParLe(RangetypeT, info)
  var it = Item(n: n, typ: c.types.autoType)
  var valuesBuf = createTokenBuf(4)

  # expression needs to be fully evaluated, switch to body phase
  var phase = SemcheckBodies
  swap c.phase, phase
  semExpr c, valuesBuf, it
  removeModifier(it.typ)
  semExpr c, valuesBuf, it

  swap c.phase, phase
  n = it.n
  # insert base type:
  dest.addSubtree rangeBase(it.typ)
  var values = cursorAt(valuesBuf, 0)
  addRangeValues c, dest, values
  dest.addParRi(n.endInfo)
  n = callStart; skip n

const InvocableTypeMagics = {ArrayT, RangetypeT, VarargsT,
  PtrT, RefT, UarrayT, SetT, StaticT, TypedescT,
  SinkT, LentT, OwnedT}

proc checkOwnedBase(c: var SemContext; dest: var TokenBuf; ownedStart: int; info: NifLineInfo) =
  ## `owned` applies to the two reference counted shared handles only:
  ## `ref T` and closures (RFC #575). `seq` and `string` are already unique,
  ## so `owned` on them is rejected rather than erased.
  var base = readonlyCursorAt(dest, ownedStart)
  inc base
  let written = base # for the message: `seq[int]`, not its object
  var errMsg = ""
  var counter = 20
  while counter > 0 and base.isSymbol:
    dec counter
    let s = base.symId
    if prog.mem.hasKey(s) and prog.mem[s].phase < SemcheckSignaturesInProgress:
      # forward declared, e.g. `next: owned Node` inside `Node`'s own
      # declaration; checked again once the declaration is resolved
      return
    let res = tryLoadSym(s)
    if res.status != LacksNothing: break
    let decl = asTypeDecl(res.decl)
    if decl.kind != TypeY: break
    if decl.typevars.substructureKind == TypevarsU:
      break # generic type: checked at instantiation
    base = decl.body
  if base.isSymbol or base.kind == DotToken:
    discard "generic parameter or unresolved: checked after instantiation"
  else:
    case base.typeKind
    of RefT, OwnedT, AtT, OrT, AndT, NotT, ConceptT, TypedescT, UntypedT,
       TypedT, AutoT:
      discard
    of ProctypeT, ItertypeT:
      if not procHasPragma(base, ClosureP):
        errMsg = "'owned' requires a closure, but '" & typeToString(written) &
          "' is not a closure type"
    of DistinctT:
      discard "a distinct ref is still a ref"
    else:
      errMsg = "'owned' is only valid for 'ref' and closure types, but got '" &
        typeToString(written) & "'"
  if errMsg.len > 0:
    c.buildErrAt dest, ownedStart, errMsg

proc semMagicInvoke(c: var SemContext; dest: var TokenBuf; n: var Cursor; kind: TypeKind; info: NifLineInfo; invokeStart: Cursor) =
  # `n` is at first arg, inside the invoke scope owned by `semInvoke`;
  # this proc consumes the remaining args and leaves the invoke scope.
  var typeBuf = createTokenBuf(16)
  typeBuf.addParLe(kind, info)
  # reorder invocation according to type specifications:
  case kind
  of ArrayT:
    # invoked as array[len, elem], but needs to become (array elem len)
    let indexPart = n
    skip n
    takeTree typeBuf, n # element type
    typeBuf.addSubtree indexPart
    typeBuf.addParRi(n.endInfo)
    n = invokeStart; skip n
  of RangetypeT:
    # range types are invoked as `range[a..b]`
    if isRangeExpr(n):
      # don't bother calling semLocalTypeImpl, fully build type here
      semRangeTypeFromExpr c, dest, n, info
    else:
      c.buildErr dest, info, "expected `a..b` expression for range type"
      while n.hasMore: skip n
    n = invokeStart; skip n
    return
  of PtrT, RefT, UarrayT, SetT, StaticT, TypedescT, SinkT, LentT, OwnedT:
    # unary invocations
    takeTree typeBuf, n
    typeBuf.addParRi(n.endInfo)
    n = invokeStart; skip n
  of VarargsT:
    takeTree typeBuf, n
    if n.hasMore:
      # optional varargs call
      takeTree typeBuf, n
    typeBuf.addParRi(n.endInfo)
    n = invokeStart; skip n
  else:
    bug "unreachable" # see type kind check for magicKind
  var m = cursorAt(typeBuf, 0)
  semLocalTypeImpl c, dest, m, InLocalDecl

proc semInvokeImpl(c: var SemContext; dest: var TokenBuf; n: var Cursor;
                   context: TypeDeclContext; open: var OpenInvoke; allowWildcards: bool) =
  ## `allowWildcards`: `n` is a constructor's type, whose arguments written `_`
  ## the constructor infers from its fields; when there is one, `dest` gets
  ## the bare generic type and `open` the arguments that were written.
  let typeStart = dest.len
  let info = n.info
  dest.addParLe(n.cursorTagId, n.info) # copy `at`
  let invokeStart = n
  let unresolved = c.routine.unresolvedTypes
  n = sub(n)
  semLocalTypeImpl c, dest, n, InInvokeHead

  var headId: SymId = SymId(0)
  var decl = default TypeDecl
  var ok = false
  var headErr = ""
  # The `(at …)` head emitted above is still open (sealed only at the end of
  # this proc), so `childCursor`'s jump is not valid yet; address the first
  # child by raw position instead.
  let headPos = typeStart + tokenWidth(readonlyCursorAt(dest, typeStart))
  let invokeHead =
    if headPos < dest.len: readonlyCursorAt(dest, headPos)
    else: default(Cursor)
  if invokeHead.isSymbol:
    headId = invokeHead.symId
    # `Holder = object (m: Mask[int])` before `Mask[T]` in the same type
    # section: the instance is built from the generic's declaration, which
    # must be checked first; its raw form lacks what the check synthesizes
    # (a sum type's discriminator and branch constructors, nimony#3427).
    discard loadSymWithPhase(c, headId, SemcheckSignatures)
    decl = getTypeSection(headId)
    if c.routine.canDeferTypes and c.phase == SemcheckSignatures and prog.mem.signatureDeferred(headId):
      inc c.routine.unresolvedTypes
    elif decl.kind != TypeY:
      headErr = "cannot attempt to instantiate a non-type"
    elif decl.typevars.substructureKind != TypevarsU:
      headErr = "cannot attempt to instantiate a concrete type"
    else:
      ok = true
  else:
    # symbol may have inlined into a magic
    let kind = invokeHead.typeKind
    if kind in InvocableTypeMagics:
      # magics that can be invoked
      dest.shrink typeStart
      semMagicInvoke(c, dest, n, kind, info, invokeStart)
      return
    else:
      headErr = "cannot attempt to instantiate a non-type"

  # One walk over the generic parameters: sem each explicit argument as a
  # compile-time value or a type (`AllowValues`), bind/validate it exactly like
  # an explicit routine instantiation does, and emit its canonical (folded)
  # form. Only a generic type has parameters to walk; `ok` already implies it,
  # whereas `decl.kind == TypeY` also holds for a concrete type like `Foo` in
  # `Foo[T]`, whose `typevars` is a DotToken (#2440).
  var paramCount = 0
  var argCount = 0
  var m = createMatch(addr c)
  let usedTypevarsInitial = c.usedTypevars
  let beforeArgs = dest.len
  var argErr = ""
  var argErrInfo = info
  var hasWildcard = false
  if ok:
    for (v, kind, elemType) in genericParams(headId):
      inc paramCount
      if n.hasMore:
        inc argCount
        if allowWildcards and n.isIdent and pool.strings[n.strId] == "_":
          # left open: the constructor's fields determine it
          hasWildcard = true
          inc n
          continue
        let argInfo = n.info
        var argBuf = createTokenBuf(16)
        semLocalTypeImpl c, argBuf, n, AllowValues
        if c.routine.unresolvedTypes != unresolved:
          # Keep bindings such as the type variable in `seq[(Point, T)]`
          dest.add argBuf
          continue
        if kind == TypevarY and argErr.len == 0:
          # `seq[var int]`: rejected here, before the instance is built
          # around it and reports the error inside `seq`'s declaration
          let err = checkTypeAllowed(beginRead(argBuf), PosGenericArg, c.routine.kind)
          if not cursorIsNil(err.bad):
            argErr = err.msg
            argErrInfo = argInfo
        if not m.err:
          matchExplicitGenericArg m, v, kind, elemType, beginRead(argBuf)
          if not m.err: dest.addSubtree m.inferred.getOrQuit(v)
  while n.hasMore:
    inc argCount
    if ok or c.routine.unresolvedTypes != unresolved:
      semLocalTypeImpl c, dest, n, AllowValues
    else:
      # a head without generic parameters gives its arguments no meaning:
      # checking them would only report errors in them, or instantiate
      skip n
  # no generic params were used:
  let isConcrete = usedTypevarsInitial == c.usedTypevars and headId notin c.genericLocalTypes

  dest.addParRi(n.endInfo)
  n = invokeStart; skip n
  if c.routine.unresolvedTypes != unresolved and not m.err and argErr.len == 0:
    return # Do not instantiate a generic until all its arguments are known
  if not ok:
    # A head without generic parameters makes `(at …)` no invocation at all,
    # so it becomes one error: the head's own if it has one, else `headErr`.
    var headBuf = createTokenBuf(8)
    if headPos < dest.len:
      let head = readonlyCursorAt(dest, headPos)
      if head.typeKind == ErrT: headBuf.addSubtree head
    dest.shrink typeStart
    if headBuf.len > 0:
      dest.add headBuf
    else:
      c.buildErr dest, info, headErr
    return
  if paramCount != argCount:
    dest.shrink typeStart
    c.buildErr dest, info, "wrong amount of generic parameters for type " & pool.symBasename(headId) &
      ", expected " & $paramCount & " but got " & $argCount
    return
  if m.err:
    dest.shrink typeStart
    c.buildErr dest, m.errorInfo, genericArgErrorMsg(m)
    return
  if argErr.len > 0:
    dest.shrink typeStart
    c.buildErr dest, argErrInfo, argErr
    return
  if hasWildcard:
    # No instance without every argument; the constructor completes it:
    open.head = headId
    for (v, _, _) in genericParams(headId):
      if m.inferred.hasKey(v):
        var argBuf = createTokenBuf(8)
        argBuf.addSubtree m.inferred.getOrQuit(v)
        open.written[v] = typeToCursor(c, argBuf, 0)
    dest.shrink typeStart
    dest.addSymUse(headId, info)
    return

  if isConcrete or
      # structural types are inlined even with generic arguments
      not isNominal(decl.body.typeKind):
    # we have to be eager in generic type instantiations so that type-checking
    # can do its job properly:
    let key = typeToCanon(dest, typeStart)
    var sym = Sym(kind: TypeY, name: SymId(0), pos: InvalidPos) # pos unused by semTypeSym
    if c.instantiatedTypes.hasKey(key):
      let cachedSym = c.instantiatedTypes.getOrQuit(key)
      dest.shrink typeStart
      dest.addSymUse(cachedSym, info)
      sym.name = cachedSym
    elif c.inTypeInst >= MaxInstantiationDepth:
      # `Foo[N]` whose body mentions `Foo[N+1]` (or `Foo[seq[T]]`) would
      # otherwise instantiate forever (#3473)
      dest.shrink typeStart
      c.buildErr dest, info, "generic instantiation too nested (limit is " &
        $MaxInstantiationDepth & "): " & pool.symBasename(headId)
      return
    else:
      var args = cursorAt(dest, beforeArgs)
      let instSuffix = instToSuffix(dest, typeStart)
      let targetSym = newInstSymId(c, headId, instSuffix)
      c.instantiatedTypes[key] = targetSym
      if isConcrete:
        c.typeInstDecls.add targetSym
      var sub = createTokenBuf(30)
      subsGenericTypeFromArgs c, sub, info, instSuffix, headId, targetSym, decl, args
      let oldScope = c.currentScope
      # move to top level scope:
      while c.currentScope.up != nil:
        c.currentScope = c.currentScope.up
      inc c.inTypeInst
      # the instance is checked as a declaration of its own:
      var typesInProgress: seq[SymId] = @[]
      swap c.typesInProgress, typesInProgress
      var phase = SemcheckTopLevelSyms
      var topLevel = createTokenBuf(30)
      swap c.phase, phase
      var tn = beginRead(sub)
      semTypeSection c, topLevel, tn
      c.phase = SemcheckSignatures
      var instance = createTokenBuf(30)
      tn = beginRead(topLevel)
      semTypeSection c, instance, tn
      swap c.phase, phase
      swap c.typesInProgress, typesInProgress
      dec c.inTypeInst
      c.currentScope = oldScope
      # an object instance's field defaults are typed on demand
      # (`loadSymWithPhase`); any other instance is complete
      let complete = asTypeDecl(readonlyCursorAt(instance, 0)).body.typeKind != ObjectT
      publish targetSym, ensureMove instance,
        (if complete: SemcheckBodies else: SemcheckSignatures)
      dest.shrink typeStart
      dest.addSymUse(targetSym, info)
      sym.name = targetSym
    assert sym.name != SymId(0)
    semTypeSym c, dest, sym, info, typeStart, context

proc semInvoke(c: var SemContext; dest: var TokenBuf; n: var Cursor; context = InLocalDecl) =
  var open = OpenInvoke()
  semInvokeImpl c, dest, n, context, open, allowWildcards = false

proc semConstrInvoke(c: var SemContext; dest: var TokenBuf; n: var Cursor;
                     open: var OpenInvoke): TypeCursor =
  ## The type `T[A, B]` of a constructor `T[A, B](...)` or `T[A, B].Branch(...)`,
  ## which may write `_` for an argument; see `OpenInvoke`.
  let insertPos = dest.len
  semInvokeImpl c, dest, n, InInvokeHead, open, allowWildcards = true
  result = typeToCursor(c, dest, insertPos)

proc isSymbolicLength(n: Cursor): bool =
  ## In an `array` index slot that still mentions generic parameters, tell a
  ## symbolic *length* (`array[N, T]` for `N: static[int]`, `array[2*N, T]`)
  ## apart from an unresolved index *type* (`array[I, T]`). Only a length may
  ## be turned into a range type here; a type has to be left alone so that
  ## instantiation can derive its own `low(I) .. high(I)` bounds.
  var n = n
  if n.exprKind == ExprX and isPureTypeValueExpr(n):
    n = typeValueExpr(n)
  case n.kind
  of Symbol:
    let res = tryLoadSym(n.symId)
    result = res.status == LacksNothing and res.decl.symKind == StaticTypevarY
  of TagLit:
    if n.typeKind == PluginCallT:
      # a deferred plugin call: only the template's declared return type says
      # whether it stands for a length or for an index type
      var head = n
      inc head # tag
      result = head.isSymbol and not pluginReturnsType(head.symId)
    else:
      # a type in tag form -- `(at Generic T)` included -- has a type kind; an
      # arithmetic expression such as `(mul (i 64) 2 N)` has not.
      result = n.typeKind == NoType
  else:
    result = false

proc buildNegativeLengthErr(c: var SemContext; dest: var TokenBuf; info: NifLineInfo;
                            length: xint; orig: Cursor) =
  c.buildErr dest, info, "array length cannot be negative, but was " & $length, orig

proc semArrayType(c: var SemContext; dest: var TokenBuf; n: var Cursor; context: TypeDeclContext) =
  let info = n.info
  dest.addParLe(n.cursorTagId, n.info)
  let arrayStart = n
  n = sub(n)
  semLocalTypeImpl c, dest, n, InLocalDecl
  # index type, possibilities are:
  # 1. length as integer
  # 2. range expression i.e. `a..b`
  # 3. full ordinal type i.e. `uint8`, `Enum`, `range[a..b]`
  # 4. standalone unresolved expression/type variable, could resolve to 1 or 3
  let indexStart = dest.len
  let indexExpr = n
  if isRangeExpr(n):
    semRangeTypeFromExpr c, dest, n, info
  else:
    var indexBuf = createTokenBuf(4)
    semLocalTypeImpl c, indexBuf, n, AllowValues
    var index = cursorAt(indexBuf, 0)
    if index.typeKind == RangetypeT:
      # direct range type
      dest.addSubtree index
    elif isOrdinalType(index):
      # ordinal type, turn it into a range type
      dest.addParLe(RangetypeT, index.info)
      dest.addSubtree index # base type
      var err = false
      let first = asSigned(firstOrd(c, index), err)
      if err:
        c.buildErr dest, index.info, "could not get first index of ordinal type: " & typeToString(index)
      else:
        dest.addIntLit(first, index.info)
      err = false
      let last = asSigned(lastOrd(c, index), err)
      if err:
        c.buildErr dest, index.info, "could not get last index of ordinal type: " & typeToString(index)
      else:
        dest.addIntLit(last, index.info)
      dest.addParRi()
    elif containsGenericParams(index):
      if isSymbolicLength(index):
        # A length that is still symbolic. Canonicalize it to `0 .. len-1` right
        # here so that the generic form of the array has the same *shape* as
        # every instance of it. Leaving the bare length in the index slot puts a
        # value where every consumer expects a type -- `system.high` is declared
        # as `high[I, T](x: array[I, T]): I`, so `I` would bind to `N` and the
        # result type of `high(a.elems)` would be a value, not a type
        # (nim-lang/nimony#2485). The bounds are folded when the type is
        # instantiated, exactly like the `range[0..N-1]` that `addRangeBound`
        # already keeps symbolic.
        dest.addParLe(RangetypeT, info)
        dest.addSubtree c.types.intType
        dest.addIntLit 0, info
        dest.addParLe(SubX, info)
        dest.addSubtree c.types.intType
        dest.addSubtree index
        dest.addIntLit 1, info
        dest.addParRi()
        dest.addParRi()
      else:
        # unresolved index types are left alone
        dest.addSubtree index
    elif index.typeKind != NoType:
      c.buildErr dest, index.info, "invalid array index type: " & typeToString(index), index
    else:
      # length expression
      var err = false
      let length = asSigned(evalOrdinal(c, index), err)
      if err:
        c.buildErr dest, index.info, "invalid array index type: " & typeToString(index), index
      elif length < 0:
        # before `length - 1`, which overflows for `low(int)`
        buildNegativeLengthErr c, dest, info, createXint(length), indexExpr
      else:
        dest.addParLe(RangetypeT, info)
        let ordinal = evalExpr(c, index)
        if ordinal[0].kind == UIntLit:
          dest.addSubtree c.types.uintType
        else:
          dest.addSubtree c.types.intType
        dest.addIntLit 0, info
        dest.addIntLit length - 1, info
        dest.addParRi()
  # `lo .. lo-1` is the empty array; NaN (a length still symbolic) is not negative
  let length = lengthOrd(c, readonlyCursorAt(dest, indexStart))
  if length.isNegative:
    dest.shrink indexStart
    buildNegativeLengthErr c, dest, info, length, indexExpr
  dest.addParRi(n.endInfo)
  n = arrayStart; skip n

proc semRangeType(c: var SemContext; dest: var TokenBuf; n: var Cursor; context: TypeDeclContext) =
  dest.takeInto n:
    var baseBuf = createTokenBuf(4)
    semLocalTypeImpl c, baseBuf, n, InLocalDecl
    dest.addSubtree rangeBase(cursorAt(baseBuf, 0))
    var valuesBuf = createTokenBuf(4)
    semLocalTypeImpl c, valuesBuf, n, AllowValues
    semLocalTypeImpl c, valuesBuf, n, AllowValues
    var values = cursorAt(valuesBuf, 0)
    addRangeValues c, dest, values

proc tryTypeClass(c: var SemContext; dest: var TokenBuf; n: var Cursor): bool =
  # if the type tree has no children, interpret it as a type kind typeclass
  var op = n
  op = sub(op) # bounded: empty tree when nothing remains
  if not op.hasMore:
    dest.addParLe(TypekindT, n.info)
    takeTree dest, n
    dest.addParRi()
    result = true
  else:
    result = false

proc isOrExpr(n: Cursor): bool =
  # old nim special cases `|` infixes in type contexts
  result = n.exprKind == InfixX
  if result:
    var n = n
    inc n
    let name = takeIdent(n)
    result = name != StrId(0) and (pool.strings[name] == "|" or pool.strings[name] == "or")

proc isAndExpr(n: Cursor): bool =
  result = n.exprKind == InfixX
  if result:
    var n = n
    inc n
    let name = takeIdent(n)
    result = name != StrId(0) and (pool.strings[name] == "and")

proc isNotExpr(n: Cursor): bool =
  result = n.exprKind == PrefixX
  if result:
    var n = n
    inc n
    let name = takeIdent(n)
    result = name != StrId(0) and (pool.strings[name] == "not")

proc stripNilAnnotation(dest: var TokenBuf; minPos: int) =
  ## If the last tree in `dest` is a `(notnil)`, `(nil)`, or `(unchecked)` annotation pair,
  ## remove it. This is needed because semLocalTypeImpl may add a default `(notnil)` annotation
  ## that must be stripped before adding an explicit annotation.
  # an empty pair is a single sealed TagLit (jump 0) possibly followed by
  # line-info suffix tokens; `lastValueStart` finds the head.
  let start = lastValueStart(dest)
  if start >= minPos:
    let last = readonlyCursorAt(dest, start)
    if last.kind == TagLit and cursorJump(last) == 0:
      let t = last.substructureKind
      if t in {NotnilU, NilU, UncheckedU}:
        dest.shrink start
proc handleNotnilType(c: var SemContext; dest: var TokenBuf; nn: var Cursor; context: TypeDeclContext): bool =
  result = false
  let info = nn.info
  var n = nn
  let infixStart = n # skip infix
  n = sub(n)
  skip n # skip `not` identifier
  let before = dest.len
  semLocalTypeImpl c, dest, n, context
  if n.exprKind == NilX:
    skip n
    let nd = cursorAt(dest, before)
    if nd.typeKind in {RefT, PtrT, PointerT, CstringT}:
      dest.reopenLastTree before # reopen the pointer to patch its annotation
      stripNilAnnotation dest, before
      dest.addParPair NotnilU, info
      dest.addParRi()
    elif containsGenericParams(nd):
      # keep as is, will be checked later after generic instantiation:
      dest.shrink before
      dest.addSubtree nn
    else:
      dest.shrink before
      c.buildErr dest, info, "`not nil` only valid for a ptr/ref type"
    n = infixStart; skip n
    nn = n
    result = true
  else:
    dest.shrink before

func isPointerTypeClass(n: Cursor): bool {.inline.} =
  result = n.typeKind == TypekindT and
    n.childCursor.typeKind in {RefT, PtrT, PointerT, CstringT, ProctypeT}

proc handleOwnedType(c: var SemContext; dest: var TokenBuf; nn: var Cursor; context: TypeDeclContext): bool =
  ## `owned T` in a type position (RFC #575).
  result = false
  if nn.exprKind in {CmdX, PrefixX, CallX}:
    let start = nn
    var n = nn
    let info = n.info
    n = sub(n)
    let u = getIdent(n)
    if u != StrId(0) and pool.strings[u] == "owned":
      skip n
      if n.hasMore:
        var arg = n
        skip n
        if not n.hasMore:
          result = true
          var buf = createTokenBuf(16)
          buf.addParLe(OwnedT, info)
          buf.addSubtree arg
          buf.addParRi()
          var m = beginRead(buf)
          semLocalTypeImpl c, dest, m, context
          nn = start
          skip nn

proc isSpelledOpenArray(n: Cursor): bool =
  ## Is `n` a literally written `openArray[X]`? An alias, or a type parameter
  ## that stands for an `openArray`, is not.
  result = false
  if n.exprKind == AtX:
    let head = n.childCursor
    if head.kind == Ident:
      result = pool.strings[head.strId] == "openArray"
    elif head.isSymbol:
      result = head.symId == pool.symId(OpenArrayHeadName)

proc semVarOpenArray(c: var SemContext; dest: var TokenBuf; n: var Cursor;
                     context: TypeDeclContext) =
  ## `var openArray[X]` is another spelling of `MutOpenArray[X]`.
  var buf = createTokenBuf(8)
  var arg = n.childCursor
  buf.addParLe(AtX, arg.info)
  arg = sub(arg)
  buf.addSymUse(pool.symId(MutOpenArrayHeadName), arg.info)
  skip arg
  while arg.hasMore: buf.takeTree arg
  buf.addParRi()
  var src = beginRead(buf)
  semLocalTypeImpl c, dest, src, context
  skip n

proc handleNilableType(c: var SemContext; dest: var TokenBuf; nn: var Cursor; context: TypeDeclContext): bool =
  result = false
  if nn.exprKind == InfixX:
    # (nil ref <as ident> T)
    var n = nn
    let infixStart = n
    n = sub(n)
    let info = n.info
    let ptrkind = takeIdent(n)
    var ptrk = NoType
    if ptrkind != StrId(0):
      if pool.strings[ptrkind] == "ref": ptrk = RefT
      elif pool.strings[ptrkind] == "ptr": ptrk = PtrT
      elif pool.strings[ptrkind] == "not":
        return handleNotnilType(c, dest, nn, context)
    if ptrk != NoType and n.exprKind == NilX:
      skip n # skip `nil`
      dest.addParLe ptrk, info
      semLocalTypeImpl c, dest, n, context
      dest.addParPair NilX, info
      dest.addParRi(n.endInfo)
      n = infixStart; skip n
      nn = n
      result = true
    else:
      let u = getIdent(n)
      if ptrk != NoType and u != StrId(0) and pool.strings[u] == "unchecked":
        skip n # skip `unchecked`
        dest.addParLe ptrk, info
        semLocalTypeImpl c, dest, n, context
        dest.addParPair UncheckedU, info
        dest.addParRi(n.endInfo)
        n = infixStart; skip n
        nn = n
        result = true

  elif nn.exprKind in {PrefixX, CmdX}:
    # `nil RootRef`
    var n = nn
    let info = n.info
    let prefixStart = n
    n = sub(n)
    var annotation = NoSub
    if n.exprKind == NilX:
      annotation = NilU
    else:
      let u = getIdent(n)
      if u != StrId(0) and pool.strings[u] == "unchecked":
        annotation = UncheckedU
    if annotation != NoSub:
      skip n
      let before = dest.len
      semLocalTypeImpl c, dest, n, context
      let nd = cursorAt(dest, before)
      if nd.typeKind in {RefT, PtrT, PointerT, CstringT}:
        dest.reopenLastTree before # reopen the pointer to patch its annotation
        stripNilAnnotation dest, before
        dest.addParPair annotation, info
        dest.addParRi()
      elif nd.typeKind in {ProctypeT, ItertypeT}:
        discard
        # Slot 0 of `(proctype <NilTag> ...)` is the nilability marker, and
        # `(itertype ...)` has the same head (doc/tags.md), so `nil iterator
        # (): int` is spelled the same way `nil proc ()` is. Set
        # it directly — it's either a placeholder dot inserted by
        # `semLocalTypeImpl` or a marker we now overwrite with `annotation`.
        # The head (and the placeholder dot) may carry line-info suffix
        # tokens, so step by tokenWidth, not by 1.
        let nilTagPos = before + tokenWidth(readonlyCursorAt(dest, before))
        if dest[nilTagPos].kind == DotToken:
          # replace dot with `(annotation)`. The tail is re-appended with
          # `addRaw` — it is an already-sealed span whose (elided) closes
          # must not touch the open-tags bookkeeping. The proctype's sealed
          # jump stays valid: an empty pair occupies exactly one token under
          # `-d:virtualParRi`, just like the dot it replaces.
          var tail = newSeq[NifToken]()
          for k in (nilTagPos+1) ..< dest.len: tail.add dest[k]
          dest.shrink nilTagPos
          # no info on the pair: an info would append a suffix token and grow
          # the sealed span; the dot's own suffix (if any) is in `tail` and
          # re-attaches to the pair, keeping the original position info.
          dest.addParPair annotation
          for t in tail: dest.add t
        elif dest[nilTagPos].kind == TagLit and
             dest[nilTagPos].substructureKind in {NotnilU, UncheckedU, NilU}:
          dest.retagAt(nilTagPos, annotation, info)
      elif containsGenericParams(nd):
        # keep as is, will be checked later after generic instantiation:
        dest.shrink before
        dest.addSubtree nn
      elif nd.isPointerTypeClass:
        dest.shrink before
        dest.addSubtree nd
      else:
        dest.shrink before
        c.buildErr dest, info, "`nil` only valid for a ptr/ref type"
      n = prefixStart; skip n
      nn = n
      result = true

proc semLocalTypeImpl*(c: var SemContext; dest: var TokenBuf; n: var Cursor;
                      context: TypeDeclContext; exported: bool = false; ownerSym: SymId = SymId(0)) =
  let info = n.info
  case n.kind
  of Ident:
    let start = dest.len
    let s = semIdent(c, dest, n, {PreferTypes})
    semTypeSym c, dest, s, info, start, context
  of Symbol:
    let start = dest.len
    let s = fetchSym(c, n.symId)
    dest.addSubtree n
    inc n
    semTypeSym c, dest, s, info, start, context
  of TagLit:
    case typeKind(n)
    of NoType:
      let xkind = exprKind(n)
      if xkind == QuotedX:
        let start = dest.len
        let s = semQuoted(c, dest, n, {PreferTypes})
        semTypeSym c, dest, s, info, start, context
      elif xkind in {ParX, TupX} and not sub(n).hasMore:
        # `()` is an empty tuple *value*; the empty tuple type is `tuple[]`
        # (nifler emits `(par)` at the top level, `(tup)` when nested)
        c.buildErr dest, info, "type expected, but got: ()"
        skip n
      elif xkind == ParX:
        let parStart = n
        n = sub(n)
        semLocalTypeImpl c, dest, n, context
        n = parStart; skip n
      elif xkind == TupX:
        semTupleType c, dest, n
      elif handleOwnedType(c, dest, n, context):
        discard "handled"
      elif handleNilableType(c, dest, n, context):
        discard "handled"
      elif isOrExpr(n):
        # old nim special cases `|` infixes in type contexts
        # XXX `or` case temporarily handled here instead of magic overload in system
        # (scope stack instead of ParRi counting; flattens nested infixes)
        dest.addParLe(OrT, info)
        var scopes = @[n]
        n = sub(n)
        skip n # `|`
        while scopes.len > 0:
          if not n.hasMore:
            let h = scopes.pop(); n = h; skip n
          elif isOrExpr(n):
            scopes.add n
            n = sub(n)
            skip n # `|`
          else:
            semLocalTypeImpl c, dest, n, context
        dest.addParRi()
      elif isAndExpr(n):
        # XXX temporarily handled here instead of magic overload in system
        dest.addParLe(AndT, info)
        var scopes = @[n]
        n = sub(n)
        skip n # `and`
        while scopes.len > 0:
          if not n.hasMore:
            let h = scopes.pop(); n = h; skip n
          elif isAndExpr(n):
            scopes.add n
            n = sub(n)
            skip n # `and`
          else:
            semLocalTypeImpl c, dest, n, context
        dest.addParRi()
      elif isNotExpr(n):
        # XXX temporarily handled here instead of magic overload in system
        dest.addParLe(NotT, info)
        let notStart = n
        n = sub(n)
        skip n # `not`
        semLocalTypeImpl c, dest, n, context
        dest.addParRi(n.endInfo)
        n = notStart; skip n
      elif false and isRangeExpr(n):
        # a..b, interpret as range type but only without AllowValues
        # to prevent conflict with HSlice
        # disabled for now, array types special case range expressions
        semRangeTypeFromExpr c, dest, n, info
      else:
        semTypeExpr c, dest, n, context, info
    of IntT, FloatT, CharT, BoolT, UIntT, NiltT, AutoT,
        SymkindT, UntypedT, TypedT, TypekindT, OrdinalT:
      takeTree dest, n
    of CstringT, PointerT:
      dest.takeInto n: # open tag
        if n.hasMore:
          takeTree dest, n # existing notnil, nil, unchecked annotation
        elif LenientNilsFeature notin c.features:
          dest.addParPair NotnilU, info
        else:
          dest.addParPair UncheckedU, info
        # Carry over any further attributes (e.g. importc/header injected by
        # `fitTypeToPragmas` on imported pointer aliases like `posix_spawnattr_t`).
        while n.hasMore:
          takeTree dest, n
    of VoidT:
      if context == InReturnTypeDecl:
        skip n
        dest.addDotToken()
      else:
        takeTree dest, n
    of PtrT, RefT:
      if tryTypeClass(c, dest, n):
        return
      dest.takeInto n:
        if exprKind(n) == BracketX:
          # ptr[T] or ref[T], extract T
          let bracketStart = n
          n = sub(n)
          semLocalTypeImpl c, dest, n, InLocalDecl
          n = bracketStart; skip n
        else:
          semLocalTypeImpl c, dest, n, InLocalDecl
        if n.hasMore:
          takeTree dest, n # notnil, nil, unchecked
        elif LenientNilsFeature notin c.features:
          dest.addParPair NotnilU, info
        else:
          dest.addParPair UncheckedU, info
    of MutT, OutT, LentT, SinkT, UarrayT,
       StaticT, TypedescT:
      if tryTypeClass(c, dest, n):
        return
      if n.typeKind == MutT and isSpelledOpenArray(n.childCursor):
        semVarOpenArray c, dest, n, context
        return
      dest.takeInto n:
        semLocalTypeImpl c, dest, n, InLocalDecl
    of OwnedT:
      if tryTypeClass(c, dest, n):
        return
      var inner = createTokenBuf(16)
      n.into:
        semLocalTypeImpl c, inner, n, InLocalDecl
      if beginRead(inner).typeKind == OwnedT:
        dest.add inner # `owned owned T` is `owned T`
      else:
        let ownedStart = dest.len
        dest.addParLe(OwnedT, info)
        dest.add inner
        dest.addParRi()
        checkOwnedBase c, dest, ownedStart, info
    of SetT:
      if tryTypeClass(c, dest, n):
        return
      let setStart = dest.len
      var elemTypeStart = 0
      dest.takeInto n:
        elemTypeStart = dest.len
        semLocalTypeImpl c, dest, n, InLocalDecl
      let elemType = cursorAt(dest, elemTypeStart)
      var errMsg = ""
      if containsGenericParams(elemType):
        # allow
        discard
      elif elemType.kind == Symbol and prog.mem.hasKey(elemType.symId) and
          prog.mem[elemType.symId].phase < SemcheckSignaturesInProgress:
        # forward declared element type; the checks below run when the type
        # is semchecked again after the declaration has been resolved, see #2098
        discard
      elif not isOrdinalType(elemType, allowEnumWithHoles = true):
        errMsg = "set element type must be ordinal"
      else:
        let length = lengthOrd(c, elemType)
        if length.isNaN or length > MaxSetElements:
          errMsg = "type " & typeToString(elemType) & " is too large to be a set element type"
      if errMsg.len > 0:
        # replace the `(set ...)` tree with the error node; an appended
        # sibling would give the enclosing decl an extra child:
        c.buildErrAt dest, setStart, errMsg
    of OrT, AndT, NotT:
      dest.takeInto n:
        while n.hasMore:
          semLocalTypeImpl c, dest, n, context
    of TupleT:
      if tryTypeClass(c, dest, n):
        return
      semTupleType c, dest, n
    of ArrayT:
      if tryTypeClass(c, dest, n):
        return
      semArrayType c, dest, n, context
    of RangetypeT:
      if tryTypeClass(c, dest, n):
        return
      semRangeType c, dest, n, context
    of VarargsT:
      dest.takeInto n:
        if n.hasMore:
          semLocalTypeImpl c, dest, n, InLocalDecl
          if n.hasMore and n.kind != StrLit:
            # optional converter
            var it = Item(n: n, typ: c.types.autoType)
            semExpr c, dest, it, {KeepMagics, AllowOverloads}
            # XXX Check the expression is a symchoice or a sym
            n = it.n
          if n.isStringLit:
            # openArray mangle hint from `compatAnnotateVarargsParam`. Re-emit
            # verbatim so the published signature keeps it; hexer reads the
            # hint and resolves the openArray instance Sym at codegen time.
            dest.addSubtree n
            inc n
    of ObjectT:
      if tryTypeClass(c, dest, n):
        discard
      elif context != InTypeSection:
        c.buildErr dest, info, "`object` type must be defined in a `type` section"
        skip n
      else:
        var state = SemObjectState(isExported: exported, isAnum: false, ownerSym: ownerSym)
        semObjectType c, dest, n, state
    of EnumT, HoleyEnumT, AnumT:
      if tryTypeClass(c, dest, n):
        discard
      else:
        c.buildErr dest, info, "`enum` type must be defined in a `type` section"
        skip n
    of ConceptT:
      if context != InTypeSection:
        c.buildErr dest, info, "`concept` type must be defined in a `type` section"
        skip n
      else:
        semConceptType c, dest, n, ownerSym
    of DistinctT:
      if tryTypeClass(c, dest, n):
        discard
      elif context != InTypeSection:
        c.buildErr dest, info, "`distinct` type must be defined in a `type` section"
        skip n
      else:
        dest.takeInto n:
          semLocalTypeImpl c, dest, n, InLocalDecl
    of RoutineTypes:
      if tryTypeClass(c, dest, n):
        return
      let tk = typeKind(n)
      let isTypeForm = tk in {ProctypeT, ItertypeT}
      # A routine declaration in a type slot (`seq[typeof(cl)]` for
      # `let cl = proc ...`) stands for its type: write that type, as
      # `semExprSym` does for a routine symbol, so checking it again is a no-op.
      let typeStart = dest.len
      if isTypeForm: dest.addParLe(n.cursorTagId, n.info)
      elif tk == IteratorT and hasPragma(asRoutine(n).pragmas, ClosureP):
        dest.addParLe(ItertypeT, n.info)
      else: dest.addParLe(ProctypeT, n.info)
      let routineStart = n
      n = sub(n)
      # Type-form routine literals: `(proctype <NilTag> (params...) T ...)` and
      # `(itertype <NilTag> (params...) T ...)`. Both have the same canonical
      # head — a nilability tag in slot 0 — so the canonicalisation logic
      # below treats them uniformly. `(proc ...)`/`(iterator ...)` decls take
      # the `else` branch: their name, header slots and body are dropped.
      let nilTagPos = dest.len
      var sourceIsNewLayout = false
      let defaultMark =
        if LenientNilsFeature notin c.features: NotnilU
        else: UncheckedU
      if isTypeForm:
        # Detect input layout: nifler's source-form has 4 leading `.` slots
        # (name/export/pattern/generics) before `(params...)`. Sem may also
        # feed back its own already-canonicalised form, where slot 0 is the
        # nilability tag (`(notnil)`/`(nil)`/`(unchecked)`) or a single `.`
        # placeholder before `(params...)`.
        sourceIsNewLayout =
          n.substructureKind in {NotnilU, NilU, UncheckedU} or
          (n.isDotToken and (block:
            var probe = n; inc probe
            probe.substructureKind == ParamsU))
        # Slot 0 carries the nilability tag. Default to notnil (or unchecked
        # in lenientnils mode); patched to `nil` below if the source carries
        # a trailing nil suffix.
        if sourceIsNewLayout:
          if n.isDotToken:
            dest.addParPair defaultMark, info
            inc n
          else:
            takeTree dest, n
        else:
          dest.addParPair defaultMark, info
          for _ in 0..3:
            if n.isDotToken: inc n
      else:
        dest.addParPair defaultMark, info
        for _ in 0..3: skip n # name, export marker, pattern, generics
      let beforeParams = dest.len
      c.openScope()
      semParams c, dest, n
      semLocalTypeImpl c, dest, n, InReturnTypeDecl
      var crucial = default CrucialPragma
      let beforePragmas = dest.len
      semPragmas c, dest, n, crucial, ProcY, forProcType = true
      if tk == ItertypeT and AutoClosuresFeature in c.features and
          {ClosureP, PassiveP} * crucial.flags == {}:
        # Under `autoclosures`, `iterator(): T` means the closure-iterator
        # type. Writing the pragma out here is what makes the two spellings the
        # same tree — every `procHasPragma(typ, ClosureP)` downstream (typenav's
        # closure projection, hexer's `isClosure`, the iter-value trampoline)
        # tests for it, and none of them should have to know about the feature.
        # Without the feature the annotation is required, as for proc types
        # (doc/language.md, "Closures").
        addImpliedPragma c, dest, beforePragmas, ClosureP, info
      if readonlyCursorAt(dest, typeStart).typeKind == ProctypeT and
          not hasCallConv(readonlyCursorAt(dest, beforePragmas)):
        # `nimcall` is the default calling convention (doc/language.md): written
        # out, so a proc type that spells it is the same tree as one that does not
        addImpliedPragma c, dest, beforePragmas, Nimcall, info
      var hasNilSuffix = false
      if isTypeForm and not sourceIsNewLayout:
        var n2 = n
        skip n2 # exceptions dot
        if n2.hasMore: skip n2 # body dot
        hasNilSuffix = n2.exprKind == NilX
        if hasNilSuffix:
          dest.retagAt(nilTagPos, NilU, info)
        # consume the legacy trailing exceptions/body slots from input
        if n.isDotToken: inc n
        if n.isDotToken: inc n
      elif not isTypeForm:
        while n.hasMore: skip n # exceptions, body
      # close it here so that pragmas like `requires` can refer to the params:
      c.closeScope()
      if hasNilSuffix:
        skip n
      let varargsIter = readonlyCursorAt(dest, typeStart).typeKind == ItertypeT and crucial.hasVarargs.isValid
      if crucial.hasVarargs.isValid and not varargsIter:
        # while the routine tree is still open — see `addVarargsParameter`
        addVarargsParameter c, dest, beforeParams, crucial.hasVarargs
      let bareInside = bareVarargsInside(dest, beforeParams)
      dest.addParRi(n.endInfo)
      n = routineStart; skip n
      if bareInside:
        dest.shrink typeStart
        c.buildErr dest, info, BareVarargsErr
      elif varargsIter:
        dest.shrink typeStart
        c.buildErr dest, crucial.hasVarargs, "`varargs` pragma is only allowed on procs, proc types and templates"
    of InvokeT:
      semInvoke c, dest, n, context
    of PluginCallT:
      # A deferred plugin call in a type slot. `context` is forwarded so a
      # value-returning plugin deferred into a value-allowing slot (an
      # `array[binomial(N, K), T]` length, say) re-checks under `AllowValues`
      # and its ordinal result is accepted as a length rather than misread as
      # an (invalid) index type.
      let info = n.info
      var callBuf = pluginCallToCall(n, info)
      var call = beginRead(callBuf)
      semTypeExpr c, dest, call, context, info
      endRead call
    of ErrT, ClosureTupleT:
      # `ClosureTupleT` is a hexer-internal lowering and never reaches sem.
      takeTree dest, n
  of DotToken:
    if context in {InReturnTypeDecl, InGenericConstraint}:
      takeTree dest, n
    else:
      c.buildErr dest, info, "not a type", n
      inc n
  else:
    if handleOwnedType(c, dest, n, context):
      discard "handled"
    elif handleNilableType(c, dest, n, context):
      discard "handled"
    else:
      semTypeExpr c, dest, n, context, info

