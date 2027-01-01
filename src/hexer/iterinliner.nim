import std / [assertions, tables, hashes, sets, syncio]
include ".." / lib / nifprelude
include ".." / lib / compat2
import hexer_context, passes
import ".." / nimony / [nimony_model, programs, decls, typenav, builtintypes]
import ".." / finalir / finalir_model
import duplifier, lifter, closuretypes


proc createDecl(e: var EContext; dest: var TokenBuf; destSym: SymId;
        typ: var Cursor; value: var Cursor;
        info: NifLineInfo; kind: StmtKind; needsAddr: bool) =
  assert typ.hasMore
  dest.addParLe kind, info
  dest.addSymDef(destSym, info)
  dest.addDotToken()
  dest.addDotToken()
  takeTree(dest, typ)
  if needsAddr:
    dest.copyIntoKind HaddrX, info:
      takeTree(dest, value)
  else:
    takeTree(dest, value)
  dest.addParRi()

proc createTupleAccess(left: TokenBuf; i: int; info: NifLineInfo): TokenBuf =
  result = createTokenBuf()
  result.addParLe(TupatX, info)
  result.add left
  result.addIntLit(i, info)
  result.addParRi()

proc getForVars(e: var EContext, forVars: Cursor): seq[Cursor] =
  result = @[]
  var forVars = forVars
  if forVars.substructureKind notin {UnpackflatU, UnpacktupU}:
    error e, "`unpackflat` or `unpacktup` expected, but got: ", forVars
  forVars = sub(forVars) # unpackflat/unpacktup; peek only, never left
  while forVars.hasMore:
    result.add forVars
    skip forVars

type
  LoopVarAlias = object
    ## A loop variable bound to a yielded symbol reads that symbol, the
    ## iterator's local: no copy. A routine declared in the body must not
    ## see the iterator's local, though: a closure would capture it and read
    ## its later values (`for i in 0 ..< 3` closures printed `3 3 3`). Inside
    ## a routine the loop variable is `own`, a local of this body copy,
    ## declared from `target` only when a routine uses it.
    target: SymId
    own: SymId     ## SymId(0) until a routine uses the loop variable
    typ: Cursor    ## the loop variable's type
    info: NifLineInfo

  BodyMapping = object
    names: Table[SymId, SymId]          ## renamed locals, labels, routines
    aliases: Table[SymId, LoopVarAlias] ## loop variables bound to a symbol

proc connectSingleExprToLoopVar(e: var EContext; dest: var TokenBuf; c: var Cursor;
          forVar: Cursor; res: var BodyMapping) =
  let local = asLocal(forVar)
  let destSym = local.name.symId
  let info = local.name.info
  case c.kind
  of Symbol:
    res.aliases[destSym] = LoopVarAlias(target: c.symId, typ: local.typ, info: info)
    inc c, SkipName
  else:
    var typ = local.typ
    # Fresh SymId per yield expansion
    let freshSym = pool.symId("`ii." & $e.getTmpId)
    res.names[destSym] = freshSym
    createDecl(e, dest, freshSym, typ, c, info, VarS, needsAddr=false)

proc unpackTupleAccess(e: var EContext; dest: var TokenBuf; forVar: Cursor;
                       left: TokenBuf; i: int; info: NifLineInfo; typ: Cursor;
                       needsAddr: bool; res: var BodyMapping) =
  assert typ.hasMore
  let local = asLocal(forVar)
  # A fresh symbol per yield, and a mapping entry so the body reads it —
  # exactly what `connectSingleExprToLoopVar` does for the single-variable
  # case. Re-using the for-loop variable's own symbol declared it once per
  # `yield`, so an iterator with two of them emitted two `(let :f.0 …)` for the
  # same name in one proc. The C backend keeps them apart by scope; the native
  # one resolves a symbol by name, so the second declaration took over the
  # first's storage and `for (f, l) in it()` read `f` from the wrong yield.
  let destSym = local.name.symId
  let freshSym = pool.symId("`ii." & $e.getTmpId)
  res.names[destSym] = freshSym
  var tupBuf = createTupleAccess(left, i, info)
  var tup = beginRead(tupBuf)
  var localTyp = local.typ
  createDecl(e, dest, freshSym, localTyp, tup, info, LetS, needsAddr)

proc startTupleAccess(s: SymId; info: NifLineInfo; needsDeref: bool): TokenBuf =
  result = createTokenBuf()
  if needsDeref:
    result.copyIntoKind HderefX, info:
      result.addSymUse(s, info)
  else:
    result.addSymUse(s, info)

proc createYieldMapping(e: var EContext; dest: var TokenBuf; c: var Cursor, vars: Cursor, yieldType: Cursor): BodyMapping =
  result = BodyMapping(names: initTable[SymId, SymId](),
                       aliases: initTable[SymId, LoopVarAlias]())

  let forVars = getForVars(e, vars)

  if forVars.len == 1:
    connectSingleExprToLoopVar(e, dest, c, forVars[0], result)
  else:
    if c.isTagLit and c.exprKind == TupX:
      c.into:
        var i = 0
        while c.hasMore:
          connectSingleExprToLoopVar(e, dest, c, forVars[i], result)
          inc i
    else:
      let tmpId: SymId
      let info: NifLineInfo
      var typ = yieldType.skipModifier()
      let needsDeref = yieldType.typeKind in {LentT, MutT}
      assert typ.typeKind == TupleT
      if c.isSymbol:
        tmpId = c.symId
        info = c.info
        inc c, SkipName
      else:
        tmpId = pool.symId("`ii." & $e.getTmpId)
        info = c.info
        var typCur = yieldType
        createDecl(e, dest, tmpId, typCur, c, info, LetS, needsAddr=false)

      typ = sub(typ) # skips tuple; peek only, never left
      for i in 0..<forVars.len:
        let isKvU = typ.substructureKind == KvU
        var kvStart = default(Cursor)
        if isKvU:
          kvStart = typ; typ = sub(typ) # skip tag
          skip typ # skip name

        if forVars[i].substructureKind in {UnpacktupU, UnpackflatU}:
          var counter = 0
          var unpackCursor = forVars[i]
          unpackCursor = sub(unpackCursor) # peek only, never left
          var left = startTupleAccess(tmpId, info, needsDeref)
          # The yielded element may itself be wrapped in `var`/`lent`/etc.
          # (e.g. `pairs(seq[T])` yields `(int, var T)`). Peel any modifier
          # before walking into the inner tuple, and remember to close it at
          # the end so the outer `typ` cursor advances past the whole element.
          # Modifier-wrapped element types lower to a pointer, so the access
          # path needs an `hderef` around `tmp[i]` before indexing into the
          # inner tuple.
          let hasModifier = typ.isTagLit and typ.typeKind in TypeModifiers
          var leftTupleAccess = createTupleAccess(left, i, info)
          var modStart = default(Cursor)
          if hasModifier:
            var deref = createTokenBuf()
            deref.copyIntoKind HderefX, info:
              deref.add leftTupleAccess
            leftTupleAccess = deref
            modStart = typ; typ = sub(typ)
          assert typ.typeKind == TupleT
          typ.into:
            # When we deref'd a `var`/`lent`/... element above, the resulting
            # tuple-field accesses are by-value but the for-vars are still typed
            # as `var T`/`lent T`/... — sem propagates the outer modifier to
            # every unpacked sub-var. Pass `needsAddr` through so each `let sym
            # = (tupat ...)` is wrapped in `(haddr ...)`.
            let innerNeedsAddr = needsDeref or hasModifier
            while unpackCursor.hasMore:
              unpackTupleAccess(e, dest, unpackCursor, leftTupleAccess, counter, info, typ, innerNeedsAddr, result)
              inc counter
              skip unpackCursor
              skip typ
          if hasModifier:
            typ = modStart; skip typ
        else:
          var left = startTupleAccess(tmpId, info, needsDeref)
          unpackTupleAccess(e, dest, forVars[i], left, i, info, typ, needsDeref, result)
          skip typ

        if isKvU:
          typ = kvStart; skip typ

proc transformStmt(e: var EContext; dest: var TokenBuf; c: var Cursor)
proc transformForFir(e: var EContext; dest: var TokenBuf; c: var Cursor)

proc replaceSymbol(e: var EContext; dest: var TokenBuf; c: var Cursor;
                   relations: var Table[SymId, SymId]; byAddr: HashSet[SymId];
                   substs: Table[SymId, Cursor]) =
  case c.kind
  of DotToken:
    dest.addSubtree c
    inc c
  of TagLit:
    case c.stmtKind
    of VarS, LetS, CursorS, PatternvarS:
      takeInto dest, c:
        let oldName = c.symId
        let newName = pool.symId("`lf." & $e.instId)
        inc e.instId
        relations[oldName] = newName
        dest.addSymDef(newName, c.info)
        inc c
        while c.hasMore:
          replaceSymbol(e, dest, c, relations, byAddr, substs)
    of PragmasS:
      # Pragma lists declare no locals to rename, so copy them verbatim instead
      # of descending. This also keeps us from treating a `(cursor)` *pragma* as
      # a `cursor` declaration — the two share a tag — which would misread the
      # following `)` as the decl's name.
      dest.takeTree c
    of MacroS:
      # The plugin owns the macro body; it is not sem'd code.
      dest.takeTree c
    of CallS, CmdS, GvarS, TvarS, ConstS, ResultS, GletS, TletS,
        ProcS, FuncS, IteratorS, ConverterS, MethodS,
        TemplateS, TypeS, BlockS, EmitS, AsgnS, ScopeS, IfS,
        WhenS, BreakS, ContinueS, ForS, WhileS, CoroforS, CaseS,
        RetS, YldS, StmtsS, AlwaysS, PragmaxS, InclS, ExclS, IncS, DecS,
        IncludeS, ImportS, ImportasS, FromimportS, ImportexceptS,
        ExportS, ExportexceptS, CommentS, DiscardS, TryS, RaiseS,
        UnpackdeclS, AssumeS, AssertS, InvariantS, CallstrlitS, InfixS,
        PrefixS, HcallS, StaticstmtS, BindS, MixinS, UsingS,
        AsmS, DeferS, LabS, JmpS, NoStmt:
      if c.substructureKind == KvU:
        # In KvU: first element is field name, don't substitute it
        takeInto dest, c:
          dest.takeTree c
          while c.hasMore:
            replaceSymbol(e, dest, c, relations, byAddr, substs)
      elif c.exprKind in {DotX, DdotX}:
        takeInto dest, c:
          replaceSymbol(e, dest, c, relations, byAddr, substs)
          while c.hasMore:
            dest.takeTree c
      else:
        takeInto dest, c:
          while c.hasMore:
            replaceSymbol(e, dest, c, relations, byAddr, substs)
  of Symbol:
    let s = c.symId
    if substs.hasKey(s):
      dest.addSubtree substs.getOrQuit(s)
    elif relations.hasKey(s):
      let r = relations.getOrQuit(s)
      if r in byAddr:
        dest.copyIntoKind HderefX, c.info:
          dest.addSymUse(r, c.info)
      else:
        dest.addSymUse(r, c.info)
    else:
      dest.addSubtree c
    inc c
  else:
    takeTree(dest, c)

proc emitCancelCheck(e: var EContext; dest: var TokenBuf; info: NifLineInfo) =
  ## A loop that is left early, and an iterator value that goes away, resume
  ## their iterator once more (`=destroy(Join)`): it returns, and that
  ## destroys what the iterator still holds.
  var ret = createTokenBuf(2)
  ret.copyIntoKind RetS, info:
    ret.addDotToken()
  emitIterCheck dest, "`iterCheck." & $getTmpId(e), "iterCancelled", ret, info

proc rewriteYieldsAndCopy(e: var EContext; dest: var TokenBuf;
                           c: var Cursor; resultSym: SymId; takeArgs: TokenBuf) =
  ## Walk one subtree from `c` into `dest`, rewriting each `(yld v)` (where v
  ## is not the dot-token) into the sequence `(asgn resultSym v); (yld .)`,
  ## followed by the checks a resumed iterator starts with.
  ## Nested proc/iter/template/macro/type decls are passed through verbatim
  ## (they have their own yield contexts, if any).
  case c.kind
  of TagLit:
    let sk = c.stmtKind
    if sk == YldS:
      let info = c.info
      let headTag = c.cursorTagId
      c.into: # past yld tag
        if c.isDotToken:
          # bare yield (void return) — leave as-is
          dest.addParLe(headTag, info)
          dest.takeTree c # the dot token
        else:
          # (yld v) ⇒ (asgn resultSym v) ; (yld .)
          dest.copyIntoKind AsgnS, info:
            dest.addSymUse resultSym, info
            dest.takeTree c # v
          dest.addParLe(headTag, info)
          dest.addDotToken()
        dest.addParRi(c.endInfo) # close original yld
      emitCancelCheck e, dest, info
      if takeArgs.len > 0:
        emitIterCheck dest, "`iterCheck." & $getTmpId(e), "iterRestarted", takeArgs, info
    elif sk in {ProcS, FuncS, IteratorS, ConverterS, MethodS, MacroS,
                TemplateS, TypeS}:
      dest.takeTree c
    else:
      takeInto dest, c:
        while c.hasMore:
          rewriteYieldsAndCopy(e, dest, c, resultSym, takeArgs)
  else:
    dest.takeTree c

proc ownIterParams(e: var EContext; dest: var TokenBuf; params: var Cursor;
                   locals, takeArgs: var TokenBuf) =
  ## A `.closure` iterator value outlives the call that passed its arguments. So
  ## its body owns a by-value argument that has a destructor, as a local under
  ## the parameter's name: `locals` declares it, `takeArgs` copies (or, for
  ## `sink`, moves) the argument into it.
  dest.takeInto params:
    while params.hasMore:
      dest.takeInto params:
        let name = params
        inc params
        var typ = params
        skip typ # exported
        skip typ # pragmas
        let isSink = typ.typeKind == SinkT
        let valueType = if isSink: typ.childCursor else: typ
        let info = name.info
        var arg = name.symId
        if typ.typeKind notin {MutT, OutT, LentT}:
          var lowered = loweredClosureType(valueType)
          if hasDestroyHook(e.liftingCtx[], beginRead(lowered)):
            arg = pool.symId("`iterArg." & $getTmpId(e))
            locals.copyIntoKind VarS, info:
              locals.addSymDef name.symId, info
              locals.addDotToken() # exported
              locals.addDotToken() # pragmas
              locals.copyTree valueType
              locals.addDotToken() # no value yet
            if isSink:
              takeArgs.copyIntoKind SinkhX, info:
                takeArgs.copyIntoKind HaddrX, info:
                  takeArgs.addSymUse name.symId, info
                takeArgs.addSymUse arg, info
              takeArgs.copyIntoKind WasmovedX, info:
                takeArgs.copyIntoKind HaddrX, info:
                  takeArgs.addSymUse arg, info
            else:
              takeArgs.copyIntoKind AsgnS, info:
                takeArgs.addSymUse name.symId, info
                takeArgs.addSymUse arg, info
        dest.addSymDef arg, info
        while params.hasMore: dest.takeTree params

proc rewriteClosureIter(e: var EContext; dest: var TokenBuf;
                        c: var Cursor; retType: Cursor; isClosure: bool) =
  ## Inject `(result :synth . . T .)` at the head of a `.closure` iterator's
  ## body and rewrite every `(yld v)` to `(asgn synth v); (yld .)`. With this,
  ## destroyer sees a typed asgn to a `result` local and injects the proper
  ## `=destroy old; =copy/move new` hooks. cps.nim's existing ResultS handling
  ## then lifts `synth` to `(deref env.result.0)`.
  let synthResultSym = pool.symId(
    "`coroResult." & $getTmpId(e) & "." & e.main)

  dest.addParLe(c.cursorTagId, c.info) # IteratorS tag
  let iterStart = c
  c = sub(c)
  var locals = createTokenBuf(0)
  var takeArgs = createTokenBuf(0)
  for i in 0..<BodyPos:
    if i == ParamsPos and isClosure and c.isTagLit:
      ownIterParams e, dest, c, locals, takeArgs
    else:
      dest.takeTree c

  # Now at body. Either DotToken (forward decl) or a (stmts ...).
  if c.isDotToken:
    dest.takeTree c
    dest.addParRi(c.endInfo)
    c = iterStart; skip c
    return
  if c.stmtKind != StmtsS:
    dest.takeTree c
    dest.addParRi(c.endInfo)
    c = iterStart; skip c
    return

  dest.addParLe(c.cursorTagId, c.info) # body's StmtsS opening
  c.into:

    let info = c.info
    dest.copyIntoKind ResultS, info:
      dest.addSymDef synthResultSym, info
      dest.addDotToken() # exported
      dest.addDotToken() # pragmas
      dest.copyTree retType
      dest.addDotToken() # value
    dest.add locals
    dest.add takeArgs
    if isClosure:
      # `attach`: a call of an iterator value that has finished
      emitCancelCheck e, dest, info

    # Inline the body's own for-loops first: `transformStmt`'s IteratorS case
    # routes a `.closure`/`.passive` iter decl straight here, so nothing else
    # ever descends into its body. An inner `for i in a..b:` would survive as
    # a `(for ...)` into duplifier, which then trips over the for-var that no
    # pass ever declared ("could not find symbol: i.0").
    # Inlining must run before the yield rewrite: the inline iterator's
    # expansion copies the loop body once per inner yield, and each copy may
    # contain an outer `(yld ...)` that still needs rewriting.
    var bodyBuf = createTokenBuf()
    while c.hasMore:
      transformStmt(e, bodyBuf, c)

    var body = beginRead(bodyBuf)
    while body.hasMore:
      rewriteYieldsAndCopy(e, dest, body, synthResultSym, takeArgs)

    dest.addParRi(c.endInfo) # close body stmts
  dest.addParRi(c.endInfo) # close iter decl
  c = iterStart; skip c

# ----------------------------------------------------------------------------
# A `for` arrives lowered:
#
#   (for <iter call> <vars> (scope <body> (continue .)))  (lab :exit)
#
# `break` is already a `(jmp exit)` and `continue` a `jmp` to a label in front
# of the back-edge, so each `yield` becomes a copy of the body without the
# back-edge. Every copy gets fresh names for its locals and labels.

const NestedRoutines = {ProcS, FuncS, IteratorS, ConverterS, MethodS}
  ## Routines declared inside a copied body: each copy of the body gets its
  ## own, and their uses of the body's renamed locals are renamed with it.

proc noteBorrowTemp(e: var EContext; decl: Cursor; name: SymId) =
  ## Records in `e.borrowTemps` that the local `decl`, emitted as `name`, is a
  ## temp xelim hoisted a `var`/`lent` call into.
  let local = asLocal(decl)
  if local.typ.typeKind in {MutT, LentT} and hasPragma(local.pragmas, InlineP):
    e.borrowTemps.incl name

proc collectDefs(e: var EContext; n: Cursor; mapping: var Table[SymId, SymId]) =
  ## A fresh name for every local and label `n` declares. Labels have to be
  ## known up front: a `jmp` comes before its `lab`. A nested routine gets a
  ## fresh name too (one definition per copy), but what it declares inside is
  ## its own and keeps its names. A routine's name is global (sem gives a nested
  ## one `inner.0.<suffix>` too), so the copy's name stays global: a local name
  ## would reach module scope unqualified and collide with another module's
  ## copies (#2645, #2681).
  if n.isTagLit and n.stmtKind in NestedRoutines:
    let d = n.childCursor
    if d.kind == SymbolDef:
      mapping[d.symId] = pool.symId("`iir." & $e.localDeclCounters & "." & e.main)
      inc e.localDeclCounters
  elif n.isTagLit and n.stmtKind notin {MacroS, TemplateS, TypeS, PragmasS}:
    if n.stmtKind in {VarS, LetS, CursorS, PatternvarS, ResultS, LabS}:
      let d = n.childCursor
      if d.kind == SymbolDef:
        let fresh = pool.symId("`ii." & $e.getTmpId)
        mapping[d.symId] = fresh
        if n.stmtKind != LabS: noteBorrowTemp(e, n, fresh)
    var it = sub(n)   # peek only, never left
    while it.hasMore:
      collectDefs(e, it, mapping)
      skip it

proc mapUse(e: var EContext; mapping: var BodyMapping; s: SymId; inRoutine: bool): SymId =
  if mapping.aliases.hasKey(s):
    let a = addr mapping.aliases.getOrQuit(s)
    if not inRoutine:
      result = a.target
    else:
      if a.own == SymId(0):
        a.own = pool.symId("`ii." & $e.getTmpId)
      result = a.own
  else:
    result = mapping.names.getOrDefault(s, s)

proc copyFreshened(e: var EContext; dest: var TokenBuf; c: var Cursor;
                   mapping: var BodyMapping; inRoutine = false) =
  ## Copy `c`, renaming the symbols (uses and definitions) in `mapping`.
  ## `inRoutine`: `c` is inside a routine the body declares (see
  ## `LoopVarAlias`).
  case c.kind
  of TagLit:
    if c.exprKind in {DotX, DdotX}:
      dest.addParLe(c.cursorTagId, c.info)
      c.into:
        copyFreshened(e, dest, c, mapping, inRoutine) # object expression
        while c.hasMore:
          dest.takeTree c # field selector + optional depth/access token
        dest.addParRi(c.endInfo)
    elif c.substructureKind == KvU:
      dest.addParLe(c.cursorTagId, c.info)
      c.into:
        dest.takeTree c # field name
        while c.hasMore:
          copyFreshened(e, dest, c, mapping, inRoutine)
        dest.addParRi(c.endInfo)
    elif c.stmtKind in {MacroS, TemplateS, TypeS, PragmasS}:
      dest.takeTree c
    else:
      # Nested routines included: a closure declared in the body refers to
      # the body's locals, which this copy renames, so its uses must follow.
      # `mapping` holds only the enclosing body's names, so the routine's
      # own declarations are copied unchanged.
      let start = dest.len
      let isRoutine = c.stmtKind in NestedRoutines
      let routineSym =
        if isRoutine and c.childCursor.kind == SymbolDef:
          mapping.names.getOrDefault(c.childCursor.symId)
        else:
          SymId(0)
      dest.addParLe(c.cursorTagId, c.info)
      c.into:
        while c.hasMore:
          copyFreshened(e, dest, c, mapping, inRoutine or isRoutine)
        dest.addParRi(c.endInfo)
      if routineSym != SymId(0):
        # the copy's name is a fresh global: later passes look it up
        publish routineSym, dest, start
  of Symbol:
    dest.addSymUse(mapUse(e, mapping, c.symId, inRoutine), c.info)
    inc c
  of SymbolDef:
    dest.addSymDef(mapping.names.getOrDefault(c.symId, c.symId), c.info)
    inc c
  else:
    dest.addSubtree c
    inc c

proc inlineForBody(e: var EContext; dest: var TokenBuf; c: var Cursor;
                   mapping: var BodyMapping) =
  ## One statement of a `for` body: `copyFreshened`, with every nested `for`
  ## inlined afresh for each copy of the enclosing body.
  if c.stmtKind == ForS:
    var forBuf = createTokenBuf()
    copyFreshened(e, forBuf, c, mapping)
    var f = beginRead(forBuf)
    transformForFir(e, dest, f)
  elif c.stmtKind in NestedRoutines:
    # A routine declared in the body is copied like the rest, but its own
    # body still has to go through this pass: nothing else descends into it,
    # so an inner `for` would survive into the destroyer (#3350).
    let d = c.childCursor
    let routineSym =
      if d.kind == SymbolDef: mapping.names.getOrDefault(d.symId)
      else: SymId(0)
    var routineBuf = createTokenBuf()
    copyFreshened(e, routineBuf, c, mapping)
    var r = beginRead(routineBuf)
    let start = dest.len
    transformStmt(e, dest, r)
    if routineSym != SymId(0) and dest.len > start:
      # later passes look the copy up: publish the transformed one
      publish routineSym, dest, start
  elif c.kind != TagLit or c.exprKind in {DotX, DdotX} or
      c.substructureKind == KvU or
      c.stmtKind in {ProcS, FuncS, IteratorS, ConverterS, MethodS, MacroS,
                     TemplateS, TypeS, PragmasS}:
    copyFreshened(e, dest, c, mapping)
  else:
    dest.addParLe(c.cursorTagId, c.info)
    c.into:
      while c.hasMore:
        inlineForBody(e, dest, c, mapping)
      dest.addParRi(c.endInfo)

proc emitForBody(e: var EContext; dest: var TokenBuf; body: Cursor;
                 mapping: var BodyMapping; prefix: TokenBuf) =
  ## `(scope <prefix> <body without its back-edge>)`. The back-edge is the
  ## body's last statement and its only `continue`. A loop variable that a
  ## routine in the body uses is declared in front of the scope (see
  ## `LoopVarAlias`); the body has to be copied first to know which.
  var b = body
  let info = b.info
  var scope = createTokenBuf(64)
  scope.addParLe ScopeS, info
  scope.add prefix
  if b.stmtKind in {StmtsS, ScopeS}:
    b = sub(b)   # peek only, never left
    while b.hasMore:
      var probe = b
      skip probe
      if b.stmtKind == ContinueS and not probe.hasMore:
        skip b, ContinueS # falling off the copy does it
      else:
        inlineForBody(e, scope, b, mapping)
  else:
    inlineForBody(e, scope, b, mapping)
  scope.addParRi()
  for a in mapping.aliases.values:
    if a.own != SymId(0):
      dest.copyIntoKind LetS, a.info:
        dest.addSymDef a.own, a.info
        dest.addDotToken() # exported
        dest.addDotToken() # pragmas
        dest.copyTree a.typ
        dest.addSymUse a.target, a.info
  dest.add scope

type
  IterExit = object
    lab: SymId   ## where the iterator's `return` goes: past the expansion.
                 ## The `(lab)` goes after the expansion's `scope`, never
                 ## inside it: inside, the `jmp` would stay within the scope
                 ## that owns the iterator's locals, so the destroyer unwinds
                 ## nothing at the jump and then destroys, after the label,
                 ## every local of that scope — also the ones declared after
                 ## the `return` and never initialized on that path.
    used: bool

proc inlineIteratorBodyFir(e: var EContext; dest: var TokenBuf;
                           c: var Cursor; forStmt: ForStmt; yieldType: Cursor;
                           exit: var IterExit) =
  if c.isTagLit:
    if c.stmtKind == YldS:
      c.into: # skips yield
        var mapping = createYieldMapping(e, dest, c, forStmt.vars, yieldType)
        collectDefs(e, forStmt.body, mapping.names)
        emitForBody(e, dest, forStmt.body, mapping, createTokenBuf(0))
    elif c.stmtKind == RetS:
      # The iterator's own `return` ends the loop; one in the loop body is
      # the caller's and was copied by `emitForBody`, not walked here.
      if exit.lab == SymId(0):
        exit.lab = pool.symId("`ii." & $e.getTmpId)
      exit.used = true
      dest.copyIntoKind JmpS, c.info:
        dest.addSymUse exit.lab, c.info
      skip c, SkipFull # replaced by the `jmp`
    elif c.stmtKind in {ProcS, FuncS, IteratorS, ConverterS, MethodS, MacroS,
                        TemplateS, TypeS}:
      dest.takeTree c
    else:
      takeInto dest, c:
        while c.hasMore:
          inlineIteratorBodyFir(e, dest, c, forStmt, yieldType, exit)
  else:
    takeTree(dest, c)

proc emitCoroForFir(e: var EContext; dest: var TokenBuf; forStmt: ForStmt) =
  ## A `for` over a closure iterator becomes a `corofor`. `break` and
  ## `continue` are already `jmp`s, so no block is needed.
  var iterCur = forStmt.iter
  if iterCur.exprKind == HderefX:
    inc iterCur
  if iterCur.exprKind notin CallKinds:
    error e, "closure iterator must be invoked directly in a for-loop, got: ",
      forStmt.iter
  let info = iterCur.info
  let forVars = getForVars(e, forStmt.vars)
  let forLoopVarSym: SymId
  if forVars.len == 1:
    dest.copyTree forVars[0]
    forLoopVarSym = asLocal(forVars[0]).name.symId
  else:
    var symProbe = iterCur
    inc symProbe # past Call tag
    if not symProbe.isSymbol:
      error e, "closure iterator call must target a symbol, got: ", iterCur
    let res = tryLoadSym(symProbe.symId)
    if res.status != LacksNothing:
      error e, "could not load closure-iter sym: " & pool.symString(symProbe.symId)
    let routine = asRoutine(res.decl, SkipInclBody)
    var retType = routine.retType
    if retType.typeKind in {MutT, LentT}:
      inc retType
    forLoopVarSym = pool.symId("`coroTup." & $getTmpId(e))
    dest.copyIntoKind LetS, info:
      dest.addSymDef forLoopVarSym, info
      dest.addDotToken() # exported
      dest.addDotToken() # pragmas
      dest.copyTree retType
      dest.addDotToken() # no initializer — iter writes through slot

  dest.addParLe CoroforS, info
  var callCur = forStmt.iter
  if callCur.exprKind == HderefX:
    inc callCur
  dest.addParLe(callCur.cursorTagId, callCur.info)
  callCur = sub(callCur) # drained below; the close is synthesized
  while callCur.hasMore:
    dest.takeTree callCur
  dest.copyIntoKind HaddrX, info:
    dest.addSymUse forLoopVarSym, info
  dest.addParRi() # close iter call

  var prefix = createTokenBuf(16)
  if forVars.len > 1:
    for i, fv in forVars.pairs:
      let local = asLocal(fv)
      prefix.addParLe fv.stmtKind, fv.info
      prefix.addSymDef local.name.symId, fv.info
      prefix.addDotToken() # exported
      prefix.addDotToken() # pragmas
      prefix.copyTree local.typ
      prefix.copyIntoKind TupatX, info:
        prefix.addSymUse forLoopVarSym, info
        prefix.addIntLit i, info
      prefix.addParRi() # close decl
  var noMapping = BodyMapping()
  emitForBody(e, dest, forStmt.body, noMapping, prefix)
  dest.addParRi() # close corofor

proc isLocation(n: Cursor): bool =
  ## A variable or a path into one: something `haddr` can take.
  var n = n
  while true:
    if n.kind == Symbol: return true
    if n.kind != TagLit: return false
    let k = n.exprKind
    if k in {DotX, TupatX, ArratX, AtX}:
      inc n
    else:
      return k in {DdotX, HderefX, DerefX, PatX}

proc isSimpleLocation(e: EContext; n: Cursor): bool =
  ## A variable, or a field, tuple element or constant index of one, possibly
  ## behind a dereference: cheap to evaluate again, and evaluating it again
  ## names the same location unless the loop body changes it. A hoisted
  ## `s[0]` is not: its temp holds an address that was computed once.
  var n = n
  while true:
    if n.kind == Symbol: return n.symId notin e.borrowTemps
    if n.kind != TagLit: return false
    let k = n.exprKind
    if k notin {DotX, DdotX, TupatX, ArratX, AtX, HderefX, DerefX}: return false
    let isIndex = k in {TupatX, ArratX, AtX}
    var arg = n.childCursor
    skip arg # the operand
    while arg.hasMore:
      if arg.kind == TagLit or (isIndex and arg.kind == Symbol): return false
      skip arg
    inc n

proc bindsToLocation(typ, arg: Cursor): bool =
  ## Is the argument `arg` a location the caller's code can change during the
  ## loop? A `var` or `sink` parameter is already bound as it must be.
  result = typ.typeKind notin {MutT, OutT, LentT, SinkT, TypedescT, StaticT} and
    isLocation(arg)

proc borrowsFirstArg(e: var EContext; vars: Cursor): bool =
  ## Does a loop variable point into the iterator's first argument? Contract
  ## analysis then keeps that argument borrowed for the whole loop
  ## (`contracts_fir.declareForVars`), so its address stays valid.
  result = false
  var vars = vars
  if vars.substructureKind in {UnpackflatU, UnpacktupU}:
    vars = sub(vars) # peek only, never left
    while vars.hasMore:
      if borrowsFirstArg(e, vars): return true
      skip vars
  elif isLocal(vars.symKind):
    result = asLocal(vars).typ.typeKind in {MutT, LentT}

proc expandInlineIterator(e: var EContext; dest: var TokenBuf; forStmt: ForStmt;
                          iter, iterDecl: Cursor; exit: var IterExit) =
  ## `iter` is at the callee of the iterator call.
  var iter = iter
  let routine = asRoutine(iterDecl, SkipInclBody)
  var w = createTokenBuf(64)
  w.addParLe StmtsS, forStmt.iter.info
  var params = routine.params
  params = sub(params) # (params; peek only, never left
  inc iter # name
  var relationsMap = initTable[SymId, SymId]()
  var byAddr = initHashSet[SymId]()
  var substs = initTable[SymId, Cursor]()
  var paramCount = 0
  var argIndex = 0
  while params.hasMore:
    let isFirst = argIndex == 0
    inc argIndex
    let param = asLocal(params)
    var typ = param.typ
    let name = param.name
    if typ.typeKind in {TypedescT, StaticT}:
      # Compile-time parameter: no local, the backend has no type for it.
      if iter.kind == Symbol:
        relationsMap[name.symId] = iter.symId
      skip iter
      skip params
      continue
    if bindsToLocation(typ, iter) and isSimpleLocation(e, iter):
      # The parameter stands for the caller's location (see below); a simple
      # one is written out at every use instead of through a pointer.
      substs[name.symId] = iter
      skip iter
      skip params
      continue
    let newName = pool.symId("`lf." & $e.instId)
    inc e.instId
    if bindsToLocation(typ, iter) and isFirst and borrowsFirstArg(e, forStmt.vars):
      # Bound like a `var` parameter: a `var` loop variable writes through it.
      w.addParLe CursorS, name.info
      w.addSymDef(newName, name.info)
      w.addDotToken()
      w.addDotToken()
      w.copyIntoKind MutT, name.info:
        w.takeTree typ
      w.copyIntoKind HaddrX, name.info:
        w.takeTree iter
      w.addParRi()
      byAddr.incl newName
    else:
      # An element like `s[k]` is a value of its own, copied and destroyed
      # like any other local: its address dangles once the loop body grows `s`
      # (#3821), and a bitwise copy once it replaces `s[k]` (#3425).
      createDecl(e, w, newName, typ, iter, name.info,
                 if bindsToLocation(typ, iter) or constructsValue(iter): VarS else: CursorS,
                 needsAddr=false)
    relationsMap[name.symId] = newName
    inc paramCount
    skip params
  var body = routine.body
  replaceSymbol(e, w, body, relationsMap, byAddr, substs)
  w.addParRi()

  # Fresh names for what the body declares, but not for the parameter
  # declarations: their values are the caller's arguments.
  var freshBuf = createTokenBuf(w.len)
  var lc = beginRead(w)
  freshBuf.addParLe(lc.cursorTagId, lc.info)
  lc.into:
    for i in 0 ..< paramCount:
      freshBuf.takeTree lc
    var fresh = BodyMapping()
    var probe = lc
    while probe.hasMore:
      collectDefs(e, probe, fresh.names)
      skip probe
    while lc.hasMore:
      copyFreshened(e, freshBuf, lc, fresh)
  freshBuf.addParRi()
  var inner = createTokenBuf(freshBuf.len)
  var fc = beginRead(freshBuf)
  transformStmt(e, inner, fc) # the iterator's own `for`s
  var ic = beginRead(inner)
  ic.into: # the wrapper's `stmts`: its children go straight into the scope
    while ic.hasMore:
      inlineIteratorBodyFir(e, dest, ic, forStmt, routine.retType, exit)

proc inlineIteratorFir(e: var EContext; dest: var TokenBuf; forStmt: ForStmt;
                       exit: var IterExit) =
  var iter = forStmt.iter
  if iter.exprKind == HderefX:
    inc iter
  assert iter.exprKind in CallKinds
  inc iter
  var iterDecl = default(Cursor)
  if iter.kind == Symbol:
    let res = tryLoadSym(iter.symId)
    if res.status == LacksNothing and res.decl.stmtKind == IteratorS:
      let r = asRoutine(res.decl, SkipInclBody)
      if not (hasPragma(r.pragmas, ClosureP) or hasPragma(r.pragmas, PassiveP)):
        iterDecl = res.decl
  if cursorIsNil(iterDecl):
    emitCoroForFir(e, dest, forStmt)
  else:
    expandInlineIterator(e, dest, forStmt, iter, iterDecl, exit)

proc transformForFir(e: var EContext; dest: var TokenBuf; c: var Cursor) =
  ## The whole expansion is one `scope`, so the iterator's parameters and
  ## locals die at its end; the `(lab exit)` after the `for` stays in place.
  ## The iterator's `return` label follows the scope too (see `IterExit`).
  let forStmt = asForStmt(c)
  var exit = IterExit()
  dest.addParLe ScopeS, c.info
  inlineIteratorFir(e, dest, forStmt, exit)
  dest.addParRi()
  if exit.used:
    dest.copyIntoKind LabS, forStmt.iter.info:
      dest.addSymDef exit.lab, forStmt.iter.info
  skip c

proc transformStmt(e: var EContext; dest: var TokenBuf; c: var Cursor) =
  case c.kind
  of DotToken:
    dest.addSubtree c
    inc c
  of TagLit:
    case c.stmtKind
    of StmtsS, AlwaysS:
      takeInto dest, c:
        while c.hasMore:
          transformStmt(e, dest, c)
    of ForS:
      transformForFir(e, dest, c)
    of IteratorS:
      let routine = asRoutine(c, SkipExclBody)
      let iterSym = routine.name.symId
      let isClosureIter = hasPragma(routine.pragmas, ClosureP) or
                          hasPragma(routine.pragmas, PassiveP)
      let isGeneric = routine.typevars.substructureKind == TypevarsU
      if isClosureIter and not isGeneric:
        # Inject `result: T` + rewrite `(yld v)` so destroyer/duplifier see
        # a typed asgn and inject =destroy/=copy hooks. cps.nim then lifts
        # `result` to `*env.result.0`. Generic closure-iter templates pass
        # through unchanged — only concrete instances need this rewrite.
        # `.passive` iters share the same lowering as `.closure` iters here.
        rewriteClosureIter(e, dest, c, routine.retType, hasPragma(routine.pragmas, ClosureP))
      elif isClosureIter:
        # Generic template: pass through verbatim; cps.nim also leaves it
        # alone so the dangling generic decl never references a coro frame
        # type that nobody defines.
        dest.takeTree c
      elif isLocalDecl(iterSym):
        var buf = createTokenBuf()
        takeTree(buf, c)
        publish iterSym, buf
      else:
        skip(c, SkipFull)
    of TemplateS, MacroS:
      dest.takeTree c
    of FuncS, ProcS, ConverterS, MethodS:
      takeInto dest, c:
        takeTree(dest, c) # name
        takeTree(dest, c) # exported
        takeTree(dest, c) # pattern
        let isGeneric = c.substructureKind == TypevarsU
        for i in 3..<BodyPos:
          takeTree(dest, c)
        if isGeneric:
          takeTree(dest, c)
        else:
          transformStmt(e, dest, c)
    of VarS, LetS, CursorS, PatternvarS, ResultS:
      # We transform `var x {.cursor.} = y` into `cursor x = y` here because
      # this is the first step of the backend pipeline.
      let before = dest.len
      noteBorrowTemp(e, c, c.childCursor.symId)
      var hasCursorPragma = false
      takeInto dest, c:
        for i in 0..<LocalValuePos:
          if i == LocalPragmasPos:
            if hasPragma(c, CursorP):
              hasCursorPragma = true
          takeTree(dest, c)
        transformStmt(e, dest, c)
      if hasCursorPragma:
        # `setTag` keeps an already-sealed jump intact; `parLeToken` would
        # reset it
        setTagAt(dest, before, cast[TagId](CursorS))
    of GvarS, GletS, TvarS, TletS, ConstS:
      takeInto dest, c:
        for i in 0..<LocalValuePos:
          takeTree(dest, c)
        transformStmt(e, dest, c)
    of TypeS:
      # Type bodies contain field decls and field-level pragmas (e.g. the
      # `.cursor` annotation on a field). Their tags overlap with
      # statement tags but their layout is not statement-shaped, so
      # descending into them with `transformStmt` mis-parses them.
      # Type bodies don't need iterator transformations.
      dest.takeTree c
    of CallS, CmdS, EmitS, AsgnS, ScopeS, IfS, WhileS, BreakS,
        ContinueS, BlockS,
        WhenS, CaseS, RetS, YldS, PragmasS, PragmaxS, InclS,
        ExclS, IncS, DecS, IncludeS, ImportS, ImportasS, FromimportS,
        ImportexceptS, ExportS, ExportexceptS, CommentS, DiscardS,
        TryS, RaiseS, UnpackdeclS, AssumeS, AssertS, InvariantS, CallstrlitS,
        InfixS, PrefixS, HcallS, StaticstmtS, BindS, MixinS,
        UsingS, AsmS, DeferS, CoroforS, LabS, JmpS, NoStmt:
      takeInto dest, c:
        while c.hasMore:
          transformStmt(e, dest, c)
  else:
    takeTree(dest, c)

proc elimForLoops*(e: var EContext; dest: var TokenBuf; c: var Cursor) =
  transformStmt(e, dest, c)
