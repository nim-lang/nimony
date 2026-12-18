#
#
#           Hexer Compiler
#        (c) Copyright 2025 Andreas Rumpf
#
#    See the file "license.txt", included in this
#    distribution, for details about the copyright.
#

##[
Lambda lifting uses multiple passes:

- Determine which local variables cross proc boundaries. Map these to an environment.
  An environment is a scope that is allocated on the heap.
- Each usage of such a local becomes `env.local` but the `env` is not always the same:
  The outer env is itself a local variable, the inner env is a proc parameter.
- Procs that use a local variable that crosses a proc boundary are marked as "closure"
  ("uses environment").
- **Usages** of closure procs are turned from `fn` to `(fn, env)` and these tuple calls are
  turned from `(fn, env)(args)` to `fn(args, env)`. The tuple creation/unpacking can
  be optimized further.
- If all usages of closure procs do not escape, the environment can be allocated on
  the stack. As an approximation, closure procs do not escape if they are only used
  as the `fn` value in a function call `fn(args)`.
- A single indirection might not be enough. Consider:

```nim
  proc outerA =
    var a, b: int
    proc outerB =
      proc innerA = use(a)
      proc innerB = use(b); innerA()
      innerB()
```

Here `outerB` is also a closure.

]##

import std / [assertions, sets, tables, hashes, syncio]
include ".." / lib / nifprelude
include ".." / lib / compat2
import ".." / lib / symparser
import ".." / nimony / [nimony_model, decls, programs, typenav, sizeof, expreval, xints, builtintypes, langmodes, renderer, reporters, typeprops]
import hexer_context, passes
include ".." / nimony / nif_annotations
import coro_transform
import eraiser
import ".." / finalir / finalir_model
# Bring the iter-value tuple constants/helpers into scope as
# unqualified names. `ResultParamName` / `CallerParamName` are the
# canonical names; lambdalifting's old aliases (`IterResultParamName`,
# `IterCallerParamName`) are gone — they were the same strings.
# `BareRootObjName` is the real `RootObj` (the env-slot type); the
# misleadingly-named `RootObjName` over in coro_transform is
# `CoroutineBase` and is not the right thing for the env slot. Don't
# confuse them.

type
  EnvMode = enum
    EnvIsLocal    ## the env object/ref is a local of the proc that created it
    EnvIsParam    ## it arrived through the lowered closure's `ep.0` param —
                  ## or, inside a capturing `.closure` iter, through the
                  ## `ep.0 LOCAL that `preLowerIter` loads from the coro
                  ## frame's env slot; either way `s` is the erased pointer
  CurrentEnv = object
    s: SymId
    typ: SymId
    mode: EnvMode
    needsHeap: bool

  EnvField = object
    objType: SymId
    field: SymId
    typ: Cursor
    isCursor: bool
      ## the captured local was `{.cursor.}` — the env field must be a
      ## non-owning `.cursor` field too, or hoisting it into the heap env
      ## re-forms the very ref cycle the cursor was written to break
      ## (env strongly owns the object that owns the closure -> leak).

  UpLink = object
    ## An environment owned by a nested routine points to the environment
    ## its own `ep.0` carried, through the `field` it stores that in.
    field: SymId
    parent: SymId  ## the env type the field points to
    heap: bool

  ProcContext = object
    ## Per-lifting-root state: created when either pass enters a top-level
    ## routine, carried from pass 1 to pass 2 via `Context.procEnvs`, and
    ## never consulted for any other root — so a local SymId reused by an
    ## unrelated routine (sem restarts numbering per proc; iterinliner's
    ## `ii temps reset per proc) can never observe another root's captures.
    ## The key keeps the env object type sym alongside the local sym; within
    ## one root every capture targets `procStack[0]`'s single shared env, so
    ## the type half is constant here — kept for shape-compatibility with
    ## `envTypeForProc` lookups.
    localToEnv: OrderedTable[(SymId, SymId), EnvField]
    env: CurrentEnv
    raisingLoopVars: HashSet[SymId]
      ## The loop variables of this root's `for` loops over a `.raises`
      ## `.closure` iterator. Such an iterator yields into an `(ErrorCode, T)`
      ## slot — `addLengReturnType`'s answer, which `coro_transform` gives its
      ## frame — so pass 2 declares the variable as that tuple, projects its
      ## uses onto the value half and checks the code once the loop is over.
      ## Pass 1 finds them: the declaration comes before the loop.

  Context = object
    counter: int
    typeCache: TypeCache
    thisModuleSuffix: string
    procStack: seq[SymId]
    dest: TokenBuf
    closureProcs, createsEnv, escapes: HashSet[SymId]
    nestedProcs: OrderedTable[SymId, bool]
      ## the routines nested inside the current lifting root (root itself
      ## excluded). Cleared when the root is done — `closureProcs` is
      ## module-wide, so the propagation below must not follow an edge into
      ## an unrelated root's closure.
    nestedRefs: seq[(SymId, SymId)]
      ## (user, used) edges: a nested routine of the current root MENTIONING
      ## another routine of it — in call position or as a value. Feeds
      ## `propagateEnvNeed`.
    currentProc: ProcContext
    parentOf: Table[SymId, SymId]
      ## nested routine -> the routine (or module level statement) it is
      ## declared in. Filled by pass 1.
    envCreatorOf: Table[SymId, SymId]
      ## closure routine -> the routine whose environment its `ep.0` carries:
      ## the nearest routine at or above its parent that creates one
    upLinks: Table[SymId, UpLink]
      ## env type -> its link to the enclosing environment, for an env owned
      ## by a routine that is itself a closure (#3160)
    liftDepth: int
      ## the `procStack` depth of the routines that are not lifted: 1 inside
      ## a module level statement that is a lifting root, 0 otherwise
    toplevelStmts: int
      ## counts the module level statements that are lifting roots, see
      ## `toplevelRoot`
    procEnvs: OrderedTable[SymId, ProcContext]
      ## finished roots, keyed by root sym: pass 1 deposits each root's
      ## ProcContext here; pass 2 re-installs it while walking that root;
      ## `genObjectTypes` emits every root's env object types from it.
    envFieldType: Table[SymId, Cursor] ## env field sym -> captured local's type
      ## (typenav cannot type `(envp ...)` nodes, so `genCall` resolves a
      ## capture-rewritten callee's type through this instead — field syms
      ## are counter-minted per module, so this table is safely module-wide)
    iterStepType: TokenBuf ## `system.Join`: the type `trPassiveCoroFor`
      ## registers its cells with
    coroCtx: coro_transform.Context
      ## Shadow `coro_transform.Context` used to drive `.closure` iter
      ## state-machine generation. We loan our `typeCache` to it via
      ## `swap` while `transformCoroutineDecl` runs, then swap back.
      ## `coroTypes` and `shouldPublish` accumulate here across all
      ## iters in the module and get flushed in `elimLambdas`.
    hoisted: TokenBuf
      ## Statements `genCall` and `emitIterValue` put in front of the current
      ## statement (callee temp, iterator frame); the Final
      ## IR has no `(expr …)`. `treStmt` splices them in.
    thunks: Table[SymId, SymId]
      ## routine -> its `cthunk`, see `nonClosureToClosure`
    methodThunks: Table[SymId, SymId]
      ## method -> the thunk that is its value, see `methodThunk`
    thunkDecls: TokenBuf
      ## the thunks generated
      ## while walking the module; emitted in front of the module's statements
    raisingIterTypes: HashSet[SymId]
      ## `itertype` aliases of `.raises` iterators. Pass 1 rewrites an alias to
      ## its `(closureTuple ...)` shape, and that shape no longer says whether
      ## the iterator raises — a non-raising iterator yielding an
      ## `(ErrorCode, T)` has the same ABI — so the alias remembers it here.
    raisesLowered: HashSet[SymId]
      ## The procs `transformClosureIter` cut a `.closure` iterator into. Their
      ## exceptions were lowered before the cut, so the eraiser skips them.
    pendingIterSigs: seq[(SymId, TokenBuf)]
      ## Rewritten `.closure` iter signatures, snapshotted by
      ## `transformClosureIter` while `shouldPublish` offsets still
      ## index the buffer the iter was written into (for a nested
      ## iter that is treProcLift's local lift buffer, not stmtsBuf).
      ## Published at the end of pass 2 — publishing earlier would
      ## flip `tryLoadSym(iterSym)` mid-pass and confuse the
      ## iter-sym-as-value check.

proc tr(c: var Context; dest: var TokenBuf; n: var Cursor)
  {.ensuresNif: addedAny(dest).}
proc isClosureCoroFor(c: var Context; n: Cursor): bool
proc capturedBaseType(c: var Context; o: Cursor): Cursor

proc isClosureIterDecl(n: Cursor): bool =
  ## True if `n` is at an `(iterator :sym …)` whose pragmas carry
  ## `.closure`. Used by pass 1 and pass 2 (route
  ## to `transformClosureIter`).
  if n.stmtKind != IteratorS: return false
  var m = n
  inc m   # past iterator tag
  for _ in 0..<ProcPragmasPos:
    skip m
  hasPragma(m, ClosureP)

proc trSons(c: var Context; dest: var TokenBuf; n: var Cursor) =
  copyInto dest, n:
    while n.hasMore:
      tr(c, dest, n)

proc isClosure(typ: Cursor): bool {.inline.} = procHasPragma(typ, ClosureP)

proc trKv(c: var Context; dest: var TokenBuf; n: var Cursor) =
  ## `(kv FIELD value)` object-constructor pairs: the key is a field
  ## identity, not a value use. It can share a SymId with a captured
  ## local/param of the same spelling; recursing would rewrite it into an
  ## `(envp …)` access and corrupt the constructor (lengc then reports
  ## "expected field name but got (envp …)"). Take the key verbatim and
  ## only rewrite the value(s). Mirrors pass 2's `treKv` and the DotX/DdotX
  ## selector guard; same class as iterinliner's field-identity guard.
  copyInto dest, n:
    dest.takeTree n # key (field identity — never rewrite)
    while n.hasMore:
      tr(c, dest, n)

proc trLocal(c: var Context; dest: var TokenBuf; n: var Cursor) =
  let kind = n.symKind
  copyInto dest, n:
    let name = n.symId
    takeTree dest, n # name
    takeTree dest, n # export marker
    takeTree dest, n # pragmas
    let typ = n
    tr(c, dest, n)
    c.typeCache.registerLocal(name, kind, typ, n)
    if kind == ParamY:
      # sem copied the default to every call site: it is dead here and
      # must not count as a capture, so drop it
      dest.addDotToken()
      skip n
    else:
      tr(c, dest, n)  # value

proc envTypeForProc(c: var Context; procId: SymId): SymId =
  let s = pool.symVersionedBasename(procId)
  result = pool.symId(derivedName(s, "env") & "." & c.thisModuleSuffix)

func creatorOf(c: var Context; x: SymId): SymId =
  ## The nearest routine at or above `x` that creates an environment.
  result = x
  while result != SymId(0) and not c.createsEnv.contains(result):
    result = c.parentOf.getOrDefault(result)

proc propagateEnvNeed(c: var Context; root: SymId) =
  ## A nested routine that mentions a sibling needing the environment needs
  ## the environment too — it has to forward one it does not own:
  ##
  ## ```nim
  ##   proc runIt(k: int) =
  ##     proc isK(n: int): bool = n == k   # captures -> closure
  ##     proc probe(n: int) = echo isK(n)  # captures nothing, yet needs the env
  ##     probe(3)
  ## ```
  ##
  ## Without this, `probe` got no `ep` parameter and pass 2 fell into its
  ## "toplevel .closure proc for interop" branch and passed `nil` as `isK`'s
  ## environment: a SIGSEGV on the first captured-variable read (#2378). A
  ## sibling used as a value (`let f = isK`) hits the same nil in the
  ## `(fn, env)` tuple, hence `noteNestedRef` sits on the symbol use, not on
  ## the call — same place Nim's `detectCapturedVars` treats an inner closure
  ## reference exactly like a captured variable.
  ##
  ## The root is deliberately not propagated to: it owns the env-local.
  ##
  ## Transitive (`a` uses `b` uses a capturing `c`) and order-independent (the
  ## sibling may be declared, or become a closure, only later), hence the
  ## fixpoint over the edges collected for the whole root. Nim instead recurses
  ## into an unprocessed callee's body on first sight; we cannot, the body is
  ## simply the next tree in the buffer.
  ##
  ## Every routine owning captured locals has an environment of its own, so a
  ## call made in a nested routine of each call gets a fresh one (#3160). The
  ## environment `used` expects is its parent's creator's; every routine from
  ## `user` up to that creator has to carry it — a creator in between gets it
  ## through its environment's up link.
  var changed = true
  while changed:
    changed = false
    for i in 0 ..< c.nestedRefs.len:
      let (user, used) = c.nestedRefs[i]
      if used in c.nestedProcs and used in c.closureProcs and
          (user in c.nestedProcs or user == root):
        let creator = creatorOf(c, c.parentOf.getOrDefault(used))
        var x = user
        while x != creator and x in c.nestedProcs:
          if x notin c.closureProcs:
            c.closureProcs.incl x
            changed = true
          x = c.parentOf.getOrDefault(x)
  c.nestedRefs.shrink 0
  let heap = c.escapes.contains(root)
  let nested = move c.nestedProcs # move out: the loop below mutates `c`
  for q in nested.keys:
    if q in c.closureProcs:
      let creator = creatorOf(c, c.parentOf.getOrDefault(q))
      c.envCreatorOf[q] = creator
      if q in c.createsEnv and creator != SymId(0):
        let field = pool.symId("up`f." & $c.counter & "." & c.thisModuleSuffix)
        inc c.counter
        c.upLinks[c.envTypeForProc(q)] = UpLink(field: field,
          parent: c.envTypeForProc(creator), heap: heap)

proc trProc(c: var Context; dest: var TokenBuf; n: var Cursor) =
  #c.typeCache.openScope(ProcScope)
  let decl = n
  copyInto dest, n:
    let symId = n.symId
    if c.procStack.len == 0:
      c.currentProc = ProcContext()   # fresh per lifting root
    c.procStack.add(symId)
    if c.procStack.len > 1:
      c.nestedProcs[symId] = true
      c.parentOf[symId] = c.procStack[c.procStack.len-2]
    var isConcrete = true # assume it is concrete
    for i in 0..<BodyPos:
      if i == ParamsPos:
        c.typeCache.openProcScope(symId, decl, n)
        c.typeCache.registerParams(symId, decl, n)
      elif i == TypevarsPos:
        isConcrete = n.substructureKind != TypevarsU
      elif i == ProcPragmasPos:
        if hasPragma(n, ClosureP):
          c.escapes.incl symId
      if i == ParamsPos:
        takeInto dest, n:
          while n.hasMore:
            trLocal c, dest, n
      else:
        takeTree dest, n
    if isConcrete:
      tr(c, dest, n)
    else:
      takeTree dest, n
    discard c.procStack.pop()
    if c.procStack.len == 0:
      propagateEnvNeed c, symId
      c.procEnvs[symId] = move c.currentProc   # hand the root's state to pass 2
  c.typeCache.closeScope()

proc trIterDecl(c: var Context; dest: var TokenBuf; n: var Cursor) =
  ## Pass 1 over a `.closure` iter decl. Same walk as `trProc` — push the
  ## iter on the proc stack, open a proc scope for its params, walk the
  ## body — so a use of an enclosing proc's local inside the body is seen
  ## as the cross-proc capture it is and gets the `(envp …)` rewrite.
  ## Pass 2 then routes that access through the iter's coroutine frame
  ## (`transformClosureIter`).
  ##
  ## Unlike `trProc` this does not read `.closure` as "escapes": on an
  ## iterator the pragma says "resumable iter value", not "closure proc".
  ## What we do mark is the lifting root: an iter value can be returned
  ## from the enclosing proc (that is the whole point of
  ## `proc makeIter(): iterator …`), and an iter's own environment lives in
  ## its frame across yields, so the environments must live on the heap.
  let decl = n
  copyInto dest, n:
    let symId = n.symId
    if c.procStack.len == 0:
      c.currentProc = ProcContext()   # fresh per lifting root
    c.procStack.add(symId)
    c.escapes.incl c.procStack[0]
    if c.procStack.len > 1:
      c.parentOf[symId] = c.procStack[c.procStack.len-2]
      # participate in `propagateEnvNeed`: a routine that mentions a
      # capturing iter has to carry the environment to the point where the
      # iter's value (and with it the env slot in its frame) is built.
      c.nestedProcs[symId] = true
    var isConcrete = true # assume it is concrete
    for i in 0..<BodyPos:
      if i == ParamsPos:
        c.typeCache.openProcScope(symId, decl, n)
        c.typeCache.registerParams(symId, decl, n)
        takeInto dest, n:
          while n.hasMore:
            trLocal c, dest, n
      else:
        if i == TypevarsPos:
          isConcrete = n.substructureKind != TypevarsU
        takeTree dest, n
    if isConcrete:
      tr(c, dest, n)
    else:
      takeTree dest, n
    discard c.procStack.pop()
    if c.procStack.len == 0:
      propagateEnvNeed c, symId
      c.procEnvs[symId] = move c.currentProc
  c.typeCache.closeScope()

proc localToField(c: var Context; n: Cursor; local, typ: SymId; isCursor = false): SymId =
  if c.currentProc.localToEnv.hasKey((typ, local)):
    result = c.currentProc.localToEnv.getOrQuit((typ, local)).field
  else:
    var name = pool.symBasename(local)
    name.add "`f."
    name.add $c.counter
    inc c.counter
    name.add "."
    name.add c.thisModuleSuffix
    result = pool.symId(name)
    var localTyp = c.typeCache.getType(n)
    # A captured `sink` parameter moves into the env: the field owns a plain
    # `T` (the lifter hooks no `sink T` field, #348).
    if localTyp.typeKind == SinkT: inc localTyp
    c.currentProc.localToEnv[(typ, local)] = EnvField(objType: typ, field: result, typ: localTyp, isCursor: isCursor)
    c.envFieldType[result] = localTyp

func noteNestedRef(c: var Context; used: SymId) =
  ## Remember that the innermost nested routine mentions `used`. Whether
  ## `used` turns out to need the environment is not known yet — it may not
  ## even be analysed yet — so the decision is deferred to `propagateEnvNeed`.
  ## This covers capturing `.closure` iters too: building an iter's value is
  ## the only moment its environment can be bound (see `emitIterValue`), so
  ## every routine mentioning it — and, transitively via the fixpoint, the
  ## chain up to the env's owner — has to carry the environment.
  if c.procStack.len > 1:
    c.nestedRefs.add (c.procStack[c.procStack.len-1], used)

proc trCall(c: var Context; dest: var TokenBuf; n: var Cursor) =
  takeInto dest, n:
    if n.kind == Symbol and
        c.typeCache.getLocalInfo(n.symId).kind notin {ParamY, StaticParamY, LetY, VarY, ResultY}:
      # if a closure proc is called, we don't want to see it as "escaping".
      # But when the callee is a local holding a closure value, it must still
      # go through `tr`: a cross-proc use in call position is a capture like
      # any other and needs the envp rewrite, otherwise the enclosing proc
      # never creates an environment for it.
      noteNestedRef c, n.symId
      dest.addSubtree n
      inc n
    while n.hasMore:
      tr(c, dest, n)

proc itertypeNeedsTuple(n: Cursor): bool {.inline.} =
  ## True when an itertype's pragmas tag it as a `.closure` iter (Nim-style
  ## resumable, ref-based shared env). `.passive` iters keep the existing
  ## non-ref CPS lowering: cps's `trProctype` rewrites their itertype to a
  ## plain function pointer with the wrapper signature, no tuple wrap.
  n.typeKind == ItertypeT and procHasPragma(n, ClosureP)

proc trNil(c: var Context; dest: var TokenBuf; n: var Cursor) =
  let info = n.info
  n.into:
    # `(nil <Type>)` for a closure proctype or itertype (.closure / .passive)
    # lowers to a `{fnptr, env}` tuple constructor — that's the runtime shape
    # of Nim closures and of our wrapper-signature iter values.
    let isIter = n.hasMore and itertypeNeedsTuple(n)
    let isCloseable = n.hasMore and (isIter or procHasPragma(n, ClosureP))
    if isIter:
      dest.copyIntoKind TupconstrX, info:
        # rewrite the inner itertype to its wrapper-shape tuple
        emitIterTupleTypeFromParams(dest, n, info)
        if n.hasMore: skip n # might have another nil value
        dest.addParPair NilX, info
        dest.addParPair NilX, info
    elif isCloseable:
      # nil closure must be a tuple:
      dest.copyIntoKind TupconstrX, info:
        dest.takeTree n # type
        if n.hasMore: skip n # might have another nil value
        dest.addParPair NilX, info
        dest.addParPair NilX, info
    else:
      dest.addParLe NilX, (if n.hasMore: n.info else: n.endInfo)
      while n.hasMore: takeTree dest, n
      dest.addParRi(n.endInfo)

const
  ToplevelRootKinds = {BlockS, IfS, WhenS, CaseS, TryS, ScopeS, CoroforS}
    ## module level statements with locals of their own

func isToplevelRoot(n: Cursor): bool =
  ## A module level `while` arrives as the Final IR's `(loop)`. The loop as a
  ## whole is the root: an environment around its body would leave the
  ## trailing `(continue)` nested inside it.
  n.stmtKind in ToplevelRootKinds or n.finalIrKind == LoopV

proc closureLoopVar(call: Cursor): SymId =
  ## The `forLoopVar` of a closure corofor's `(call iter args...
  ## (haddr forLoopVar))`: always the trailing argument. `NoSymId` when it is
  ## not a plain local (pass 1 turns a captured one into an env access).
  result = NoSymId
  var n = call
  n = sub(n)   # peek only, never left
  skip n       # the callee
  var last = default(Cursor)
  while n.hasMore:
    last = n
    skip n
  if not cursorIsNil(last) and last.exprKind == HaddrX and
      last.childCursor.kind == Symbol:
    result = last.childCursor.symId

proc iterCallRaises(c: var Context; call: Cursor): bool =
  ## Is the corofor's iterator a `.raises` one? Asked of what nimsem said: an
  ## iter decl's pragmas, or an iter value's `itertype` — directly or through
  ## an alias, see `raisingIterTypes`.
  let callee = call.childCursor
  if callee.kind == Symbol and isClosureIterSym(callee.symId):
    let res = tryLoadSym(callee.symId)
    return res.status == LacksNothing and
           hasPragma(asRoutine(res.decl).pragmas, RaisesP)
  var t = c.typeCache.getType(callee)
  while t.kind == Symbol:
    if c.raisingIterTypes.contains(t.symId): return true
    let res = tryLoadSym(t.symId)
    if res.status != LacksNothing or res.decl.stmtKind != TypeS: break
    t = asTypeDecl(res.decl).body
  t = capturedBaseType(c, callee)
  result = t.typeKind == ItertypeT and procHasPragma(t, RaisesP)

proc noteRaisingLoopVar(c: var Context; n: Cursor) =
  ## Pass 1, at a `corofor`: see `ProcContext.raisingLoopVars`.
  if isClosureCoroFor(c, n):
    let call = n.childCursor
    if iterCallRaises(c, call):
      let v = closureLoopVar(call)
      if v != NoSymId: c.currentProc.raisingLoopVars.incl v

proc toplevelRoot(c: var Context): SymId =
  ## A routine inside a module level statement such as a `block` may capture
  ## the statement's locals (#2555). Such a statement owns the environment
  ## like a proc owns the environment of its nested routines: it is a lifting
  ## root of its own, named after its position so that both passes agree.
  result = pool.symId("`tlstmt." & $c.toplevelStmts & "." & c.thisModuleSuffix)
  inc c.toplevelStmts

proc trToplevelStmt(c: var Context; dest: var TokenBuf; n: var Cursor) =
  let root = toplevelRoot(c)
  c.currentProc = ProcContext()
  c.procStack.add root
  tr(c, dest, n)
  discard c.procStack.pop()
  propagateEnvNeed c, root
  c.procEnvs[root] = move c.currentProc

proc tr(c: var Context; dest: var TokenBuf; n: var Cursor) =
  case n.kind
  of DotToken, UnknownToken, EofToken, ParLe, ParRi, ExtendedSuffix, LineInfoLit, Ident, SymbolDef,
     IntLit, UIntLit, FloatLit, CharLit, StrLit:
    takeTree dest, n
  of Symbol:
    let loc = c.typeCache.getLocalInfo(n.symId)
    # CursorY included: a captured `{.cursor.}` local must also be hoisted into
    # the environment. Omitting it left the closure body referencing the outer
    # local symbol directly (never rewritten to an env access); the following
    # duplifier pass then hit "could not find symbol" doing getType on a symbol
    # that lives in no scope it can see. The env field is marked `.cursor` (see
    # localToField / genObjectTypes) so hoisting preserves the non-owning
    # semantics rather than re-forming the ref cycle.
    if loc.kind in {ParamY, StaticParamY, LetY, VarY, ResultY, CursorY}:
      let cross = loc.crossedProc.int
      if cross > 0:
        # The local belongs to the routine `cross` levels up: its env gets
        # the field, so that every call of that routine, and every instance
        # of a `.closure` iterator, has its own (#3160).
        let owner = max(0, c.procStack.len - 1 - cross)
        for i in owner + 1 ..< c.procStack.len:
          c.closureProcs.incl(c.procStack[i])
        let destEnv = c.procStack[owner]
        c.createsEnv.incl destEnv
        let envType = c.envTypeForProc(destEnv)
        let fld = c.localToField(n, n.symId, envType, isCursor = loc.kind == CursorY)
        #[
          proc outerA =
            var a: int
            proc outerB =
              var b: int
              proc inner =
                use a # uses env from outerA
                use b # uses env from outerB

        `inner` has one environment parameter: `outerB`'s env. `outerB`'s env
        has an up link to `outerA`'s (see `UpLink`), pass 2 follows it.
        ]#
        dest.copyIntoKind EnvpX, n.info:
          dest.addSymUse envType, n.info
          dest.addSymUse fld, n.info
        inc n
      else:
        takeTree dest, n
    elif loc.kind in {ProcY, FuncY, IteratorY, ConverterY, MethodY}:
      # usage of a closure proc not within a call? --> The closure does escape:
      if c.procStack.len > 0:
        #c.escapes.incl n.symId
        c.escapes.incl c.procStack[0]
      # A closure sibling used as a value needs the environment just as much
      # as one that is called; pass 2 builds its `(fn, env)` tuple from the
      # env of whoever mentions it.
      noteNestedRef c, n.symId
      takeTree dest, n
    else:
      takeTree dest, n
  of TagLit:
    if c.procStack.len == 0 and isToplevelRoot(n):
      trToplevelStmt c, dest, n
      return
    if n.stmtKind == CoroforS:
      noteRaisingLoopVar c, n
    case n.stmtKind
    of LocalDecls:
      trLocal c, dest, n
    of ProcS, FuncS, MethodS, ConverterS:
      trProc c, dest, n
    of TypeS:
      # Type alias body for an itertype must be rewritten to the wrapper-shape
      # tuple before the lifter runs (lifter is in duplifier/destroyer, which
      # is after lambdalifting and before cps). Otherwise the lifter follows
      # the alias, sees ItertypeT, marks trivial (RoutineTypes branch in
      # lifter.isTrivial), and never generates destroy/copy hooks for the
      # iter-value env slot.
      let typeStart = dest.len
      var typeSym = SymId(0)
      var publishIt = false
      takeInto dest, n:       # TypeS tag
        if n.kind == SymbolDef:
          typeSym = n.symId
        takeTree dest, n        # name
        takeTree dest, n        # exported
        takeTree dest, n        # typevars
        takeTree dest, n        # pragmas
        if typeSym != SymId(0) and itertypeNeedsTuple(n):
          if procHasPragma(n, RaisesP): c.raisingIterTypes.incl typeSym
          emitIterTupleTypeFromParams(dest, n, n.info)
          publishIt = true
        while n.hasMore: takeTree dest, n
      if publishIt:
        programs.publish(typeSym, dest, typeStart)
    of IteratorS:
      # `.closure` iter decls are owned by lambdalifting (pass 2
      # generates the state machine via coro_transform). Their bodies
      # still have to be walked here, or a capture inside one is never
      # discovered and pass 2 emits a body referring to a local of a proc
      # that is not on the stack any more. `.passive` iters belong to cps
      # and pass through untouched.
      if isClosureIterDecl(n):
        trIterDecl c, dest, n
      else:
        takeTree dest, n
    of EmitS:
      # its operands are expressions: a captured local named there needs
      # the same rewrite as anywhere else
      trSons(c, dest, n)
    of MacroS, TemplateS, BreakS, ContinueS,
      ForS, IncludeS, ImportS, FromimportS, ImportexceptS,
      ExportS, CommentS,
      PragmasS, LabS, JmpS:
      # a `lab`/`jmp` operand is a label, not a value
      takeTree dest, n
    of ScopeS:
      c.typeCache.openScope()
      trSons(c, dest, n)
      c.typeCache.closeScope()
    of CallS, CmdS, BlockS, AsgnS, IfS, WhenS, WhileS, CoroforS,
      CaseS, RetS, YldS, StmtsS, AlwaysS, PragmaxS, InclS, ExclS, IncS, DecS, ImportasS,
      ExportexceptS, DiscardS, TryS, RaiseS, UnpackdeclS,
      AssumeS, AssertS, InvariantS, CallstrlitS, InfixS, PrefixS, HcallS,
      StaticstmtS, BindS, MixinS, UsingS, AsmS, DeferS,
      NoStmt:
      case n.exprKind
      of CallKinds:
        trCall c, dest, n
      of TypeofX:
        takeTree dest, n
      of NilX:
        trNil c, dest, n
      of DotX, DdotX:
        # The selector is a field identity, not a value use. It can
        # share a SymId with a captured local/param of the same
        # spelling; recursing would rewrite it into an `(envp …)`
        # access and corrupt the dot. (Same guard as pass 2's tre and
        # coro_transform's coroTr.)
        takeInto dest, n:
          tr c, dest, n            # object expression
          takeTree dest, n         # field selector
          while n.hasMore:
            takeTree dest, n       # optional inheritance depth / access token
      of ToClosureX:
        trSons(c, dest, n)
      of ErrX, SufX, AtX, DerefX, PatX, ParX, AddrX,
        InfX, NeginfX, NanX, FalseX, TrueX, AndX, OrX, XorX,
        NotX, NegX, SizeofX, CanFormCyclesX, SupportsCopyMemX, AlignofX, OffsetofX, OconstrX,
        AconstrX, BracketX, CurlyX, CurlyatX, OvfX, AddX, SuccX, PredX,
        SubX, MulX, DivX, ModX, ShrX, ShlX, BitandX, BitorX,
        BitxorX, BitnotX, EqX, NeqX, LeX, LtX, CastX, ConvX,
        CchoiceX, OchoiceX, PragmaxX, QuotedX, HderefX,
        HaddrX, NewrefX, NewobjX, TupX, TupconstrX, SetconstrX,
        TabconstrX, AshrX, BaseobjX, HconvX, DconvX, CompilesX, StaticX,
        DeclaredX, DefinedX, AstToStrX, BindSymX, BindSymNameX, InstanceofX, HighX,
        LowX, UnpackX, FieldsX, FieldpairsX, EnumtostrX,
        IsmainmoduleX, InstantiationinfoX, DefaultobjX, DefaulttupX,
        DefaultdistinctX, Delay0X, SuspendX, ExprX, DoX,
        ArratX, TupatX, PlussetX, MinussetX, MulsetX, XorsetX,
        EqsetX, LesetX, LtsetX, InsetX, CardX, EmoveX,
        DestroyX, DupX, CopyX, WasmovedX, SinkhX, TraceX,
        InternalTypeNameX, InternalFieldPairsX, FailedX, IsX,
        EnvpX, KvX, PluginCallX, NoExpr:
        if n.substructureKind == KvU:
          # `(kv FIELD value)` object-constructor pair: guard the
          # field-identity key against the capture rewrite (KvX table
          # keys are real value uses and stay in trSons).
          trKv(c, dest, n)
        else:
          trSons(c, dest, n)
  else:
    bug "unexpected ')' inside" # classic: a physical ParRi; nifcore: suffix kinds (never heads)

when false:
  proc paramsWithClosurePragma(typ: Cursor): bool =
    var typ = typ
    skip typ
    skip typ # return type
    result = hasPragma(typ, ClosureP)

const
  # Lambdalifting-specific names (not in coro_transform). The lowered closure
  # env *param* (`ep.0`), its emitter and the `(ref RootObj)` env slot live in
  # `closuretypes` as `ClosureEnvParamName` / `addClosureEnvParam` /
  # `addRootRef`, shared with every pass that must emit the identical shape;
  # only the env *local* stays local here.
  EnvLocalName = "`el.0"

# `RootObjName` / `coroWrapperProcName` / `emitIterTupleType*` /
# `isClosureIterSym` now live in `coro_transform`, `isLiftedClosureTuple` in
# `closuretypes`. The wrapper-signature shape is owned there too, so both
# passes stay in lock-step automatically.

type
  UntypedEnvMode = enum
    WantValue, WantAddr

proc untypedEnv(dest: var TokenBuf; info: NifLineInfo; env: CurrentEnv; mode=WantValue)
  {.ensuresNif: addedExpr(dest).} =
  if env.s == SymId(0):
    bug "lambdalifting untypedEnv: no environment in scope at " & infoToStr(info)
  case env.mode
  of EnvIsLocal:
    dest.copyIntoKind CastX, info:
      if env.needsHeap:
        dest.addRootRef info
      else:
        dest.copyIntoKind PointerT, info: discard
      if mode == WantAddr:
        dest.copyIntoKind AddrX, info:
          dest.addSymUse env.s, info
      else:
        dest.addSymUse env.s, info
  of EnvIsParam:
    # The parameter already has the erased type and is already the
    # env's address: for a stack env `ep.0 is `pointer` (the caller
    # passed `addr el.0`), for a heap env it's `(ref RootObj)`. Either
    # way forward it as-is regardless of `mode` — WantAddr here would
    # take the address of the parameter slot (ptr-to-ptr), so a nested
    # closure calling a deeper closure handed it garbage.
    dest.addSymUse env.s, info

proc typedEnv(dest: var TokenBuf; info: NifLineInfo; env: CurrentEnv)
  {.ensuresNif: addedExpr(dest).} =
  if env.s == SymId(0):
    bug "lambdalifting typedEnv: no environment in scope at " & infoToStr(info)
  case env.mode
  of EnvIsLocal:
    # the local already has the full type:
    dest.addSymUse env.s, info
  of EnvIsParam:
    # the parameter has the erased type:
    dest.copyIntoKind CastX, info:
      dest.copyIntoKind (if env.needsHeap: RefT else: PtrT), info:
        dest.addSymUse env.typ, info
      dest.addSymUse env.s, info

proc envPath(c: var Context; target: SymId; info: NifLineInfo): seq[SymId] =
  ## The env types from the current environment up to `target`, following
  ## the up links.
  result = @[c.currentProc.env.typ]
  while result[^1] != target:
    let link = c.upLinks.getOrDefault(result[^1])
    if link.field == SymId(0):
      bug "lambdalifting: no environment of " & pool.symString(target) &
          " reachable at " & infoToStr(info)
    result.add link.parent

proc emitEnvObj(c: var Context; dest: var TokenBuf; path: seq[SymId]; i: int;
                info: NifLineInfo) =
  ## The env object `path[i]`, reached from the current environment.
  let env = c.currentProc.env
  if i == 0:
    if env.mode == EnvIsLocal and not env.needsHeap:
      dest.addSymUse env.s, info
    else:
      dest.copyIntoKind DerefX, info:
        typedEnv dest, info, env
  else:
    dest.copyIntoKind DerefX, info:
      dest.copyIntoKind CastX, info:
        dest.copyIntoKind (if env.needsHeap: RefT else: PtrT), info:
          dest.addSymUse path[i], info
        dest.copyIntoKind DotX, info:
          emitEnvObj c, dest, path, i-1, info
          dest.addSymUse c.upLinks.getOrQuit(path[i-1]).field, info

proc emitEnvArg(c: var Context; dest: var TokenBuf; routine: SymId;
                info: NifLineInfo; mode = WantValue)
    {.ensuresNif: addedExpr(dest).} =
  ## The environment the closure `routine` expects, erased: the current one,
  ## or one reached through up links when `routine` is declared further out.
  let creator = c.envCreatorOf.getOrDefault(routine)
  let target = if creator == SymId(0): SymId(0) else: c.envTypeForProc(creator)
  if c.currentProc.env.s == SymId(0):
    dest.copyIntoKind NilX, info: discard
  elif target == SymId(0) or target == c.currentProc.env.typ:
    untypedEnv dest, info, c.currentProc.env, mode
  else:
    let path = envPath(c, target, info)
    dest.copyIntoKind DotX, info:
      emitEnvObj c, dest, path, path.len-2, info
      dest.addSymUse c.upLinks.getOrQuit(path[^2]).field, info

proc envTypeOfParent(c: var Context; routine: SymId): SymId =
  ## The type of the environment the closure `routine`'s `ep.0` carries.
  let creator = c.envCreatorOf.getOrDefault(routine)
  result = c.envTypeForProc(if creator == SymId(0): c.procStack[0] else: creator)

proc tre(c: var Context; dest: var TokenBuf; n: var Cursor)
  {.ensuresNif: addedAny(dest).}
proc treStmt(c: var Context; dest: var TokenBuf; n: var Cursor)

proc emitIterValue(c: var Context; dest: var TokenBuf; iterSym: SymId; info: NifLineInfo)
    {.ensuresNif: addedExpr(dest).} =
  ## Emit the value of a `.closure` iter: the `(wrapper, frame)` tuple.
  ## Each evaluation allocates its own frame, so two values of the same
  ## iter have independent state (Nim's semantics).
  ##
  ## This is also the one and only place where a capturing iter's
  ## environment is bound — the exact counterpart of the `(fn, env)`
  ## tuple a closure proc value gets. The env pointer cannot be handed
  ## over at the call site: `it()` is written where the value is
  ## *consumed*, which is typically another proc entirely. So it is
  ## stored into the frame here, and the body's prologue loads it back
  ## into its `ep.0 local (see `preLowerIter`).
  coro_transform.publishWrapperSignature(iterSym, c.thisModuleSuffix)
  let captures = c.closureProcs.contains(iterSym)
  if captures and c.currentProc.env.s == SymId(0):
    # `propagateEnvNeed` makes every routine that builds the value carry the
    # environment. Loud beats a nil env at run time.
    bug "lambdalifting: no environment for the iterator " &
        pool.symString(iterSym) & " at " & infoToStr(info)
  var frameSym = SymId(0)
  # The frame setup goes in front of the current statement (`treStmt`).
  if captures:
    frameSym = pool.symId("`iterFrame." & $c.counter & "." & c.thisModuleSuffix)
    inc c.counter
    var setup = createTokenBuf(16)
    setup.copyIntoKind VarS, info:
      setup.addSymDef frameSym, info
      setup.addDotToken() # no export marker
      setup.addDotToken() # no pragmas
      setup.copyIntoKind RefT, info:
        setup.addSymUse coro_transform.coroTypeForExternIter(iterSym), info
      setup.copyIntoKind NewobjX, info:
        setup.copyIntoKind RefT, info:
          setup.addSymUse coro_transform.coroTypeForExternIter(iterSym), info
    c.typeCache.registerLocal(frameSym, VarY, default(Cursor))
    setup.copyIntoKind AsgnS, info:
      setup.copyIntoKind DotX, info:
        setup.copyIntoKind DerefX, info:
          setup.addSymUse frameSym, info
        setup.addSymUse coro_transform.coroEnvFieldForIter(iterSym), info
      emitEnvArg c, setup, iterSym, info
    c.hoisted.add setup
  dest.copyIntoKind TupconstrX, info:
    emitIterTupleTypeFromSym(dest, iterSym, info)
    dest.addSymUse coro_transform.coroWrapperForExternIter(iterSym), info
    dest.copyIntoKind CastX, info:
      dest.copyIntoKind RefT, info:
        dest.addSymUse pool.symId(BareRootObjName), info
      if captures:
        dest.addSymUse frameSym, info
      else:
        dest.copyIntoKind NewobjX, info:
          dest.copyIntoKind RefT, info:
            dest.addSymUse coro_transform.coroTypeForExternIter(iterSym), info

# ---------------------------------------------------------------------
# Hooks installed on `coroCtx`. Lambdalifting drives the coro-transform
# pipeline for `.closure` iters only — there is no `.passive` here,
# nested procs have been lifted out of the iter body before
# coro_transform sees it, and the type-slot rewrites have already been
# done at the lambdalifting level. So most hooks are pass-through; the
# `.passive`-flavour ones are bug-guards.
# ---------------------------------------------------------------------

func llIsPassiveProc(c: var coro_transform.Context; s: SymId): bool = false
func llIsPassiveCall(c: var coro_transform.Context; n: Cursor): bool = false

proc llTrPassiveCall(c: var coro_transform.Context; dest: var TokenBuf;
                     n: var Cursor; target: Cursor) =
  bug "`.passive` call lowering invoked inside a `.closure` iter body"

proc llTrBug(c: var coro_transform.Context; dest: var TokenBuf; n: var Cursor) =
  bug "delay/suspend lowering invoked inside a `.closure` iter body"

proc llTakeTree(c: var coro_transform.Context; dest: var TokenBuf; n: var Cursor) =
  takeTree dest, n

func lambdaHooks(): coro_transform.Hooks =
  coro_transform.Hooks(
    isPassiveProc: llIsPassiveProc,
    isPassiveCall: llIsPassiveCall,
    trPassiveCall: llTrPassiveCall,
    trDelay: llTrBug,
    trDelay0: llTrBug,
    trSuspend: llTrBug,
    trProctype: llTakeTree,
    trCoroutine: llTakeTree
  )

proc genEnvLocal(c: var Context; dest: var TokenBuf; owner: SymId; needsHeap: bool;
                 name = pool.symId(EnvLocalName)) =
  ## Declares the environment local of `owner` and makes it the current
  ## environment. A closure `owner` links it to the one its `ep.0` carries.
  let envTyp = c.envTypeForProc(owner)
  let link = c.upLinks.getOrDefault(envTyp)
  c.currentProc.env = CurrentEnv(s: name, mode: EnvIsLocal, typ: envTyp, needsHeap: needsHeap)
  dest.copyIntoKind VarS, NoLineInfo:
    dest.addSymDef c.currentProc.env.s, NoLineInfo
    dest.addDotToken() # no export marker
    dest.addDotToken() # no pragmas
    if needsHeap:
      dest.copyIntoKind RefT, NoLineInfo:
        dest.addSymUse c.currentProc.env.typ, NoLineInfo
      dest.copyIntoKind NewobjX, NoLineInfo:
        dest.copyIntoKind RefT, NoLineInfo:
          dest.addSymUse c.currentProc.env.typ, NoLineInfo
    else:
      dest.addSymUse c.currentProc.env.typ, NoLineInfo
      dest.addDotToken() # no default value
  if needsHeap:
    # Note: If the environment is on the stack, a single `wasMoved`
    # hook will be generated for it so we don't need to do anything here.
    # Otherwise, we need to init the environment via the `=wasMoved` hooks:
    var fields: seq[SymId] = @[]
    for _, field in c.currentProc.localToEnv:
      if field.objType == c.currentProc.env.typ:
        fields.add field.field
    if link.field != SymId(0): fields.add link.field
    for field in fields:
      dest.copyIntoKind WasmovedX, NoLineInfo:
        dest.copyIntoKind HaddrX, NoLineInfo:
          dest.copyIntoKind DotX, NoLineInfo:
            dest.copyIntoKind DerefX, NoLineInfo:
              dest.addSymUse c.currentProc.env.s, NoLineInfo
            dest.addSymUse field, NoLineInfo
  if link.field != SymId(0) and c.closureProcs.contains(owner):
    dest.copyIntoKind AsgnS, NoLineInfo:
      dest.copyIntoKind DotX, NoLineInfo:
        emitEnvObj c, dest, @[envTyp], 0, NoLineInfo
        dest.addSymUse link.field, NoLineInfo
      dest.addSymUse pool.symId(ClosureEnvParamName), NoLineInfo

proc preLowerIter(c: var Context; n: var Cursor; iterSym: SymId;
                  captures: bool): TokenBuf =
  ## Run pass 2's ordinary closure lowering over a `.closure` iter decl,
  ## before the coroutine transform gets to see it. The iter body is code
  ## like any other: it can call a closure (which needs the env argument
  ## appended), declare a closure-typed local (whose type must become the
  ## `(closureTuple …)` shape), contain a nested proc (to be lifted out),
  ## contain a `for` loop over another closure iter (a `(corofor ...)` that
  ## `trClosureCoroFor` has to turn into a trampoline) — and, when it
  ## `captures`, read a local of the enclosing proc.
  ##
  ## For that last one the body is lowered exactly like a closure proc
  ## body (`EnvIsParam`): the env pointer of a capturing iter lives in its
  ## coroutine frame (`emitIterValue` puts it there when the iter value is
  ## built), and the body-prologue below loads it once into an `ep.0
  ## local spelled like a closure's env param. From the coroutine
  ## transform's side that local is nothing special either: its own
  ## liveness pass hoists it into the frame precisely when a capture is
  ## read after a `yield`, like any other local live across a suspension.
  ##
  ## An iter whose own locals are captured creates its environment in the
  ## prologue, like a proc, so each instance has its own (#3160). Its
  ## local, too, lives in the frame.
  ##
  ## A capture-free iter has no such env to load, so it gets the walk
  ## without the prologue. It still needs the walk: everything `tre`
  ## rewrites has to happen while the body is still one linear tree.
  ## `transformCoroutineDecl` converts it to the Final IR and cuts it into
  ## state procs, and a `corofor` expanded after that cut emits its
  ## trampoline `while` as a plain construct — a `yield` inside the loop
  ## body then lowers to a `return` that no state ever resumes
  ## (nim-lang/nimony#2487).
  result = createTokenBuf(64)
  let decl = n
  let info = n.info
  var init = createTokenBuf(10)
  let oldEnv = c.currentProc.env
  if captures:
    c.currentProc.env = CurrentEnv(s: pool.symId(ClosureEnvParamName),
                                   typ: c.envTypeOfParent(iterSym),
                                   mode: EnvIsParam,
                                   needsHeap: true)
    init.copyIntoKind VarS, info:
      init.addSymDef c.currentProc.env.s, info
      init.addDotToken() # no export marker
      init.addDotToken() # no pragmas
      init.addRootRef info
      init.copyIntoKind DotX, info:
        init.copyIntoKind DerefX, info:
          init.addSymUse pool.symId(coro_transform.EnvParamName), info
        init.addSymUse coro_transform.coroEnvFieldForIter(iterSym), info
  if c.createsEnv.contains(iterSym):
    genEnvLocal c, init, iterSym, needsHeap = true
  c.procStack.add iterSym
  var isConcrete = true
  copyInto result, n:
    for i in 0..<BodyPos:
      if i == ParamsPos:
        c.typeCache.openProcScope(iterSym, decl, n)
        if captures:
          c.typeCache.registerLocal(pool.symId(ClosureEnvParamName), VarY, default(Cursor))
        if c.createsEnv.contains(iterSym):
          c.typeCache.registerLocal(pool.symId(EnvLocalName), VarY, default(Cursor))
        if n.substructureKind == ParamsU:
          # A `.closure` proctype in a parameter or the return type becomes
          # its (fn, env) tuple, as `treParams` / `treType` do for a proc;
          # `loweredClosureType`, because the iter-value tuple emitters
          # (`emitIterTupleType*`) rebuild the wrapper's proctype from the
          # nimsem decl with it and must agree token for token. The type
          # navigator gets the unlowered type, and a param that a nested
          # closure captures is written into the environment, as
          # `treParams` does for a proc.
          copyInto result, n:
            while n.hasMore:
              assert isParamLike(n.substructureKind)
              copyInto result, n:
                let name = n.symId
                let paramInfo = n.info
                takeTree result, n # name
                takeTree result, n # export marker
                takeTree result, n # pragmas
                c.typeCache.registerLocal(name, ParamY, n)
                result.add loweredClosureType(n)
                skip n # type
                takeTree result, n # default value
                let fld = c.currentProc.localToEnv.getOrDefault((c.currentProc.env.typ, name))
                if fld.field != SymId(0):
                  init.copyIntoKind AsgnS, paramInfo:
                    init.copyIntoKind DotX, paramInfo:
                      init.copyIntoKind DerefX, paramInfo:
                        init.typedEnv paramInfo, c.currentProc.env
                      init.addSymUse fld.field, paramInfo
                    init.addSymUse name, paramInfo
        else:
          takeTree result, n
      else:
        if i == TypevarsPos:
          isConcrete = n.substructureKind != TypevarsU
        if i == ReturnTypePos:
          result.add loweredClosureType(n)
          skip n
        else:
          takeTree result, n
    if isConcrete and n.stmtKind == StmtsS:
      copyInto result, n:
        result.add init
        while n.hasMore:
          treStmt(c, result, n)
    else:
      takeTree result, n
  discard c.procStack.pop()
  c.typeCache.closeScope()
  c.currentProc.env = oldEnv

proc transformClosureIter(c: var Context; dest: var TokenBuf; n: var Cursor) =
  ## Run coro_transform's full pipeline on a `.closure` iter decl:
  ## state procs, coro frame type, wrapper proc, signature patch.
  ##
  ## State transfer: loan our `typeCache` to `coroCtx` for the
  ## duration of the call (so type lookups against locals we already
  ## registered keep working) and reclaim it after. `coroTypes` /
  ## `shouldPublish` stay on `coroCtx`; flushed by `elimLambdas`.
  ##
  ## Both kinds of iter are pre-lowered (see `preLowerIter`); a capture-free
  ## one just gets the walk without the env prologue.
  let iterSym = n.childCursor.symId
  if c.procStack.len == 0:
    c.currentProc = c.procEnvs.getOrDefault(iterSym)   # pass 1's state for this root
  let captures = c.closureProcs.contains(iterSym)
  if captures:
    # Pass 1 found captures in this body: tell coro_transform to grow the
    # frame by the env slot that `emitIterValue` fills in and `preLowerIter`
    # reads back.
    c.coroCtx.pendingCapturedEnvField = coro_transform.coroEnvFieldForIter(iterSym)
  # Routines nested in the body are lifted into `c.dest`, which is the output
  # buffer only while a routine is being lifted (`treProcLift`).
  let outermost = c.procStack.len == c.liftDepth
  if outermost: swap c.dest, dest
  var lowered = preLowerIter(c, n, iterSym, captures)   # consumes `n`
  if outermost: swap c.dest, dest
  # Exceptions are lowered before the cut into state procs, in the order a
  # `.passive` iterator gets them (eraiser, then cps): afterwards a raise
  # would sit in a state proc, whose return value is the `Continuation`.
  var eraised = createTokenBuf(lowered.len + lowered.len div 4)
  lowerRaisesOfRoutine(eraised, beginRead(lowered), c.coroCtx.ptrSize * 8)
  var m = beginRead(eraised)
  swap c.coroCtx.typeCache, c.typeCache
  let publishedBefore = c.coroCtx.shouldPublish.len
  let emittedBefore = dest.len
  coro_transform.transformCoroutineDecl(c.coroCtx, dest, m)
  swap c.coroCtx.typeCache, c.typeCache
  block:
    var r = cursorAt(dest, emittedBefore)
    while r.hasMore:
      if r.stmtKind in {ProcS, FuncS, MethodS, ConverterS, IteratorS}:
        let name = r.childCursor
        if name.kind == SymbolDef: c.raisesLowered.incl name.symId
      skip r
    endRead r
  # Snapshot the rewritten signature now, while `shouldPublish.start`
  # still indexes `dest`. For a nested iter `dest` is treProcLift's
  # local lift buffer which is concatenated (at a shifted offset) into
  # the outer buffer afterwards — flushing against stmtsBuf at the end
  # of the pass would read a random subtree and publish garbage.
  for i in publishedBefore ..< c.coroCtx.shouldPublish.len:
    let entry = c.coroCtx.shouldPublish[i]
    var buf = createTokenBuf(16)
    buf.copyTree dest.cursorAt(entry.start)
    c.pendingIterSigs.add (entry.sym, ensureMove buf)
  c.coroCtx.shouldPublish.setLen publishedBefore

proc isIterValueType(typ: Cursor): bool {.inline.} =
  ## The type of a first-class `.closure` iterator value: the source-level
  ## `itertype`, or the `(closureTuple <wrapper-proctype> (ref RootObj))` that
  ## pass 1's itertype rewrite turns it into. A `.passive` itertype is not one
  ## — those corofors belong to cps.
  not cursorIsNil(typ) and
    (typ.typeKind == ClosureTupleT or
     (typ.typeKind == ItertypeT and procHasPragma(typ, ClosureP)))

proc isClosureCoroFor(c: var Context; n: Cursor): bool =
  ## Peek at a `(corofor (call <target> …) …)` to decide whether this
  ## corofor is for a `.closure` iter (lambdalifting handles) or a
  ## `.passive` iter (cps handles, lambdalifting passes through).
  ##
  ## Three target shapes reach here:
  ##   1. Symbol of an `.closure` iter decl — direct iter call.
  ##   2. Symbol of a local of iter-value type — iter value call.
  ##   3. Non-Symbol expression (e.g. `(tupat g 0)`) emitted by
  ##      lambdalifting's genCall pre-extraction — iter value call.
  ## `.passive` iter direct calls leave the target as Symbol of a
  ## non-`.closure` iter decl, which falls through to cps.
  assert n.stmtKind == CoroforS
  var m = n
  inc m  # past corofor tag
  if m.exprKind notin CallKinds: return false
  inc m  # past call tag
  if m.kind == Symbol and isClosureIterSym(m.symId):
    return true
  # Inspect the target's type — covers iter-value locals (case 3) and any
  # non-Symbol target that nonetheless has iter-shaped type (case 4).
  # `capturedBaseType`, not `typeCache.getType`: a captured iter value has
  # already been rewritten by pass 1 to `(envp EnvType field)`, which typenav
  # cannot type at all (it answers `auto`) — the field's type lives only in
  # `c.envFieldType`. `trClosureCoroFor`'s case 4 expands such a target.
  result = isIterValueType(capturedBaseType(c, m))

proc trClosureCoroFor(c: var Context; dest: var TokenBuf; n: var Cursor) =
  ## Expand `(corofor (call closure-iter args... (haddr forLoopVar)) (block ...))`
  ## into the trampoline. Mirrors `coro_transform.trCoroFor` but walks
  ## the body via lambdalifting's `tre` (so closure captures inside
  ## the for-loop body get rewritten to env accesses).
  let info = n.info
  n.into: # skip (corofor

    # ---- first child: (call iter-or-tupat args... (haddr forLoopVar)) ----
    assert n.exprKind in CallKinds, "corofor: expected iter call as first child"
    let callStart = n # past CallS tag
    n = sub(n)
    # Extract the call target. Five shapes, in the order the branches
    # below test for them:
    #   1. Symbol of a capturing iter decl — bound to a real iter value
    #      first, so the loop can hand the wrapper our environment.
    #   2. Symbol of a capture-free iter decl — direct call routed through
    #      its init wrapper.
    #   3. Symbol of an iter-value local — pull fn-slot and env-slot
    #      out via `(tupat g 0)` / `(tupat g 1)`. The env-slot becomes
    #      the wrapper-call's `caller.env`, triggering the wrapper's
    #      reuse branch so iter state persists across loops.
    #   4. An iter-value expression that is not a symbol (a capture's
    #      `(envp EnvType field)`, a call's result) — bound to a local,
    #      then as case 3.
    #   5. Pre-extracted expression (e.g. a `(tupat g 0)` already
    #      emitted by upstream genCall) — use verbatim and look for
    #      the trailing tupat env-arg further down.
    # Track which branch we took for the target — this is the only
    # reliable signal for "does the arg list have an upstream env-arg?".
    # Probing the last arg for TupatX is unsound: a regular arg like
    # `(tupat someTuple 0)` would falsely match.
    var targetBuf = createTokenBuf(4)
    var valSymForEnv: SymId = SymId(0)  # cases 1/3/4: synthesize env-arg from this
    var valInfoForEnv: NifLineInfo = default(NifLineInfo)
    var upstreamEnvArg = false           # case 5: env-arg is penultimate arg
    if n.kind == Symbol and isClosureIterSym(n.symId) and
        c.closureProcs.contains(n.symId):
      # A capturing iter called directly (`for x in nested()`). The
      # fresh-frame branch of the wrapper allocates the frame itself,
      # with no way to reach our environment; so bind a proper iter
      # value here — env and all — and drive the loop through that,
      # exactly as for an iter value that arrived from somewhere else.
      let valSym = pool.symId("`iterVal." & $c.counter & "." & c.thisModuleSuffix)
      inc c.counter
      valInfoForEnv = n.info
      dest.copyIntoKind LetS, valInfoForEnv:
        dest.addSymDef valSym, valInfoForEnv
        dest.addDotToken() # no export marker
        dest.addDotToken() # no pragmas
        emitIterTupleTypeFromSym(dest, n.symId, valInfoForEnv)
        emitIterValue c, dest, n.symId, valInfoForEnv
      c.typeCache.registerLocal(valSym, LetY, default(Cursor))
      valSymForEnv = valSym
      targetBuf.copyIntoKind TupatX, valInfoForEnv:
        targetBuf.addSymUse valSymForEnv, valInfoForEnv
        targetBuf.addIntLit 0, valInfoForEnv
      inc n
    elif n.kind == Symbol and isClosureIterSym(n.symId):
      targetBuf.addSymUse coro_transform.coroWrapperForExternIter(n.symId), n.info
      coro_transform.publishWrapperSignature(n.symId, c.thisModuleSuffix)
      inc n
    elif n.kind == Symbol:
      valSymForEnv = n.symId
      valInfoForEnv = n.info
      targetBuf.copyIntoKind TupatX, valInfoForEnv:
        targetBuf.addSymUse valSymForEnv, valInfoForEnv
        targetBuf.addIntLit 0, valInfoForEnv
      inc n
    elif isIterValueType(capturedBaseType(c, n)):
      # 4. An iter value that is not a plain symbol — typically one reached
      #    through a capture, which pass 1 rewrote to `(envp EnvType field)`.
      #    Same trampoline as case 3, but the target is an expression, so bind
      #    it to a local first: it is read twice (fn slot and env slot) and
      #    re-evaluating an env access per read would be wasteful at best.
      #    The type test is what keeps case 5's already-extracted `(tupat g 0)`
      #    out of here: that one is a bare proctype, not an iter value.
      let typ = capturedBaseType(c, n)
      let valSym = pool.symId("`iterVal." & $c.counter & "." & c.thisModuleSuffix)
      inc c.counter
      valInfoForEnv = n.info
      dest.copyIntoKind LetS, valInfoForEnv:
        dest.addSymDef valSym, valInfoForEnv
        dest.addDotToken() # no export marker
        dest.addDotToken() # no pragmas
        if typ.typeKind == ItertypeT:
          var t = typ
          emitIterTupleTypeFromParams(dest, t, valInfoForEnv)
        else:
          dest.copyTree typ            # already the lifted `(closureTuple …)`
        tre c, dest, n                 # the target, capture-rewritten
      c.typeCache.registerLocal(valSym, LetY, default(Cursor))
      valSymForEnv = valSym
      targetBuf.copyIntoKind TupatX, valInfoForEnv:
        targetBuf.addSymUse valSymForEnv, valInfoForEnv
        targetBuf.addIntLit 0, valInfoForEnv
    else:
      upstreamEnvArg = true
      targetBuf.takeTree n

    # Cursors are stable into the source buffer — walk once to count args
    # and remember the cursor at each arg's start position; emit later
    # via `addSubtree` from those cursor copies.
    let argsStart = n
    var lastArgPos = default(Cursor)
    var penultimateArgPos = default(Cursor)
    var argCount = 0
    while n.hasMore:
      penultimateArgPos = lastArgPos
      lastArgPos = n
      skip n
      inc argCount
    n = callStart; skip n # close iter call

    # Structural invariant maintained by the corofor producer (sem/hexer
    # genCall): `(haddr forLoopVar)` is the trailing arg, optionally
    # preceded by an env-arg when the target was pre-extracted. We
    # don't probe `lastArgPos.exprKind == HaddrX` — a regular iter arg
    # of `addr` shape would falsely match.
    let trailingCount = if upstreamEnvArg: 2 else: 1
    assert argCount >= trailingCount, "corofor: iter call missing args"
    let realArgCount = argCount - trailingCount

    # A raising iterator's slot: `treLocal` declared the loop variable as the
    # success tuple. Its code half says `Success` until the iterator raises —
    # which also ends it, so the code is checked once the loop is over.
    var raisingLoopVar = closureLoopVar(callStart)
    if not c.currentProc.raisingLoopVars.contains(raisingLoopVar):
      raisingLoopVar = NoSymId
    if raisingLoopVar != NoSymId:
      dest.copyIntoKind AsgnS, info:
        dest.copyIntoKind TupatX, info:
          dest.addSymUse raisingLoopVar, info
          dest.addIntLit 0, info
        dest.addSymUse pool.symId(SuccessName), info

    # ---- emit `var it: Continuation = wrapper(args..., addr forLoopVar, callerCont)` ----
    # For iter-value calls the callerCont's env is the iter value's
    # env-slot ref (so `caller.env != nil` → wrapper reuse branch).
    # For direct iter-sym calls the callerCont is the Stop sentinel
    # (`caller.env == nil` → wrapper fresh-frame branch).
    let itSym = pool.symId("`coroIt." & $c.counter & "." & c.thisModuleSuffix)
    inc c.counter
    c.typeCache.registerLocal(itSym, VarY, default(Cursor))
    dest.copyIntoKind VarS, info:
      dest.addSymDef itSym, info
      dest.addDotToken() # exported
      dest.addDotToken() # pragmas
      dest.addSymUse pool.symId(ContinuationName), info
      dest.copyIntoKind CallS, info:
        dest.add targetBuf
        var w = argsStart
        for i in 0 ..< realArgCount:
          tre c, dest, w   # ordinary code: captures, raising loop variables
        var addrW = lastArgPos
        if raisingLoopVar != NoSymId:
          dest.takeTree addrW # the whole success tuple, not its value half
        else:
          tre c, dest, addrW  # the loop variable may live in the environment
        if upstreamEnvArg or valSymForEnv != SymId(0):
          # iter-value call: caller = `Continuation(fn: nil, env: addr(envSlot[]))`.
          # A bare `(cast (ptr CoroutineBase) ref)` would be a raw
          # bit-cast giving the ref-struct ptr (where the rc lives),
          # not the data ptr — so the wrapper would read garbage when
          # it accesses `caller.env.callee` etc. `(haddr (hderef ref))`
          # peels the ARC header and yields the underlying object's
          # address, which is the right shape for `ptr CoroutineBase`.
          dest.copyIntoKind OconstrX, info:
            dest.addSymUse pool.symId(ContinuationName), info
            dest.copyIntoKind KvU, info:
              dest.addSymUse pool.symId(FnFieldName), info
              dest.addParPair NilX, info
            dest.copyIntoKind KvU, info:
              dest.addSymUse pool.symId(EnvFieldName), info
              dest.copyIntoKind CastX, info:
                dest.copyIntoKind PtrT, info:
                  dest.addSymUse pool.symId(coro_transform.RootObjName), info
                dest.copyIntoKind HaddrX, info:
                  dest.copyIntoKind HderefX, info:
                    if upstreamEnvArg:
                      var envW = penultimateArgPos
                      dest.takeTree envW
                    else:
                      dest.copyIntoKind TupatX, valInfoForEnv:
                        dest.addSymUse valSymForEnv, valInfoForEnv
                        dest.addIntLit 1, valInfoForEnv
        else:
          coro_transform.emitStopContinuation(dest, info)

    # `myEnv` snapshot + try/while/finally — shared with cps's
    # `.passive` expansion via `coro_transform.emitWhileBegin`/
    # `emitWhileEnd`. The body walk uses `tre` (capture-rewriting), as
    # opposed to cps's `tr` (passive-state-machine emission); that's the
    # only behavioural difference between the two corofor expansions.
    let myEnvSym = pool.symId("`coroEnv." & $c.counter & "." & c.thisModuleSuffix)
    inc c.counter
    c.typeCache.registerLocal(myEnvSym, LetY, default(Cursor))

    let exitLab = pool.symId("`coroExit." & $c.counter & "." & c.thisModuleSuffix)
    inc c.counter
    coro_transform.emitWhileBegin(dest, info, itSym, myEnvSym, exitLab)
    while n.hasMore:
      tre(c, dest, n)
    coro_transform.emitWhileEnd(dest, info, itSym, exitLab)
    if raisingLoopVar != NoSymId:
      # A plain `raise` of the code: unwinding is the eraiser's job.
      dest.copyIntoKind IteV, info:
        dest.copyIntoKind TupatX, info:
          dest.addSymUse raisingLoopVar, info
          dest.addIntLit 0, info
        dest.copyIntoKind StmtsS, info:
          dest.copyIntoKind RaiseS, info:
            dest.copyIntoKind TupatX, info:
              dest.addSymUse raisingLoopVar, info
              dest.addIntLit 0, info
        dest.addDotToken()


proc treSons(c: var Context; dest: var TokenBuf; n: var Cursor) =
  copyInto dest, n:
    while n.hasMore:
      tre(c, dest, n)

proc treTypeParam(c: var Context; dest: var TokenBuf; n: var Cursor) =
  ## A param of a lowered routine type. A default value says nothing about the
  ## type, and the symbols it names may not be in scope where the type is
  ## written out (an env field's type, after the captured locals moved).
  copyInto dest, n:
    for i in 0..3: tre c, dest, n # name, export marker, pragmas, type
    skip n
    dest.addDotToken()

proc treTypeParams(c: var Context; dest: var TokenBuf; n: var Cursor) =
  copyInto dest, n:
    while n.hasMore:
      treTypeParam c, dest, n

proc openIterCell(c: var Context; dest: var TokenBuf; info: NifLineInfo): SymId =
  ## A `for` over a `.passive` iterator gets its `system.Join` here, as an
  ## ordinary local the destroyer sees: `Join`'s `=destroy` closes an
  ## iterator the loop leaves early, on every way out of the scope. cps's
  ## `trCoroFor` finds the cell as the call's trailing `(haddr cell)`:
  ##
  ##   (scope (var cell Join .)
  ##          (corofor (call iter args... (haddr forLoopVar) (haddr cell)) BODY))
  ##
  ## Opens the scope and declares the cell; the caller emits the corofor.
  result = pool.symId("`iterStep." & $c.counter & "." & c.thisModuleSuffix)
  inc c.counter
  let typ = beginRead(c.iterStepType)
  c.typeCache.registerLocal(result, VarY, typ)
  dest.addParLe ScopeS, info
  dest.copyIntoKind VarS, info:
    dest.addSymDef result, info
    dest.addDotToken() # exported
    dest.addDotToken() # pragmas
    dest.addSymUse typ.symId, info
    dest.addDotToken() # set up by `attach`

proc takeIterCall(call: var TokenBuf; n: var Cursor; cell: SymId; info: NifLineInfo) =
  ## The corofor's iterator call, with `(haddr cell)` appended.
  call.addParLe(n.cursorTagId, n.info)
  n.into:
    while n.hasMore: call.takeTree n
  call.copyIntoKind HaddrX, info:
    call.addSymUse cell, info
  call.addParRi()

proc trPassiveCoroFor(c: var Context; dest: var TokenBuf; n: var Cursor) =
  let info = n.info
  let cell = openIterCell(c, dest, info)
  copyInto dest, n: # corofor
    var call = createTokenBuf(16)
    takeIterCall call, n, cell, info
    var r = beginRead(call)
    tre(c, dest, r)
    while n.hasMore:
      tre(c, dest, n)
  dest.addParRi() # close scope

proc addIterCells(c: var Context; dest: var TokenBuf; n: var Cursor) =
  ## `trPassiveCoroFor` for the body of a `.passive` iterator, which this pass
  ## otherwise copies verbatim.
  if n.kind != TagLit:
    dest.takeTree n
  elif n.stmtKind == CoroforS:
    let info = n.info
    let cell = openIterCell(c, dest, info)
    copyInto dest, n:
      takeIterCall dest, n, cell, info
      while n.hasMore:
        addIterCells c, dest, n
    dest.addParRi() # close scope
  else:
    copyInto dest, n:
      while n.hasMore:
        addIterCells c, dest, n

proc treStmt(c: var Context; dest: var TokenBuf; n: var Cursor) =
  ## One statement, preceded by whatever `genCall` hoisted out of it. The
  ## enclosing statement's hoists are saved and restored around it.
  var outer = createTokenBuf(0)
  swap outer, c.hoisted
  let start = dest.len
  tre(c, dest, n)
  if c.hoisted.len > 0:
    dest.insert(c.hoisted, start)
  swap outer, c.hoisted

proc treStmts(c: var Context; dest: var TokenBuf; n: var Cursor) =
  copyInto dest, n:
    while n.hasMore:
      treStmt(c, dest, n)

proc toProcType(c: var Context; dest: var TokenBuf; n: Cursor)
  {.ensuresNif: addedType(dest).}

proc treProcType(c: var Context; dest: var TokenBuf; n: var Cursor) =
  if itertypeNeedsTuple(n) or (n.typeKind == IteratorT and isClosure(n)): # a literal's type
    # Closure / passive iterators get the wrapper-signature tuple shape
    # rather than the closure-proc shape. The wrapper signature lives in cps;
    # we mirror it here so the lifter sees the final tuple shape at
    # duplifier/destroyer time and hooks line up with cps's wrapper-proc
    # emission. `.closure` and `.passive` iters share the same tuple shape;
    # they differ only at the cps trampoline level.
    emitIterTupleTypeFromParams(dest, n, n.info)
  elif isClosure(n):
    # The type is really a `(closureTuple fn env)`. `toProcType` below is the
    # only place that turns a routine — a decl or a proctype — into the lowered
    # fn slot, so a closure's declared type and the tupconstrs built for its
    # values cannot drift apart. `closuretypes.addClosureTuple` is the third
    # producer of this shape, for foreign decls this pass never walks; it has
    # to match token for token.
    let info = n.info
    copyIntoKind dest, ClosureTupleT, info:
      toProcType c, dest, n
      addRootRef dest, info
    skip n, SkipType # `toProcType` read a copy; consume the original here
  else:
    # `itertype` (a first-class closure-iterator value) has the same compact
    # 4-field shape as `proctype`; treating it as an 8-field routine decl walks
    # `BodyPos` fields past the end of the tree. Under nifcore there is no
    # `ParRi` token to stop on, so that overrun reads off the end of the buffer
    # and trips nifcore's cursor assert instead (issue #2177).
    let isCompactRoutine = n.typeKind in {ProctypeT, ItertypeT}
    takeInto dest, n:
      if isCompactRoutine:
        # compact layout: nilability, params, retType, pragmas
        for i in 0..3:
          if not n.hasMore: break
          if i == 1: treTypeParams c, dest, n
          else: tre c, dest, n
      else:
        for i in 0..<BodyPos:
          if i == ParamsPos: treTypeParams c, dest, n
          else: tre c, dest, n
        if n.hasMore:
          dest.takeTree n # don't transform the potential proc body here

proc treType(c: var Context; dest: var TokenBuf; n: var Cursor)
  {.ensuresNif: addedType(dest).} =
  # Like `tre` but prefer the type interpretation. (Matters for ProcS etc.)
  if n.typeKind in RoutineTypes:
    treProcType(c, dest, n)
  else:
    tre(c, dest, n)

proc treLocal(c: var Context; dest: var TokenBuf; n: var Cursor) =
  let s = n.childCursor.symId
  let fld = c.currentProc.localToEnv.getOrDefault((c.currentProc.env.typ, s))
  let kind = n.symKind
  if fld.field != SymId(0):
    # the local is already a field of an environment object
    let info = n.info
    n.into: # into the decl
      let name = n.symId
      for i in 1..3: skip n
      # register the local anyway to keep the type navigator happy:
      c.typeCache.registerLocal(name, kind, n)
      skip n # type
      if n.kind != DotToken:
        # generate an assignment:
        dest.copyIntoKind AsgnS, info:
          dest.copyIntoKind DotX, info:
            # Deref for a heap env (ref) but also for EnvIsParam with a
            # stack env: typedEnv then yields `(cast (ptr EnvT) ep)` — a
            # pointer either way. Only an EnvIsLocal stack env-local is
            # the object directly.
            if c.currentProc.env.needsHeap or c.currentProc.env.mode == EnvIsParam:
              dest.copyIntoKind DerefX, info:
                dest.typedEnv info, c.currentProc.env
            else:
              dest.typedEnv info, c.currentProc.env
            dest.addSymUse fld.field, info
          tre c, dest, n # value
      else:
        inc n # the dot value
  else:
    copyInto dest, n:
      let name = n.symId
      takeTree dest, n # name
      takeTree dest, n # export marker
      takeTree dest, n # pragmas
      c.typeCache.registerLocal(name, kind, n)
      let beforeType = dest.len
      # The loop variable of a raising closure iterator is its yield slot,
      # the success tuple. Registered with its source type all the same: every
      # use is projected onto the value half.
      let widen = c.currentProc.raisingLoopVars.contains(name)
      if widen:
        dest.addParLe TupleT, n.info
        dest.addSymUse pool.symId(ErrorCodeName), n.info
      treType c, dest, n # type (might grow an environment parameter)
      if widen:
        dest.addParRi()
      tre c, dest, n # value

proc treParams(c: var Context; dest, init: var TokenBuf; n: var Cursor; doAddEnvParam: bool; envTyp: SymId; ownsEnvLocal: bool;
               routine: SymId) =
  copyInto dest, n:
    while n.hasMore:
      assert isParamLike(n.substructureKind)
      copyInto dest, n:
        let name = n.symId
        let paramInfo = n.info # `n` sits at the scope's end below
        takeTree dest, n # name
        takeTree dest, n # export marker
        takeTree dest, n # pragmas
        c.typeCache.registerLocal(name, ParamY, n)
        treType c, dest, n # type (might grow an environment parameter)
        tre c, dest, n # value

        # parameter might have been captured:
        let fld = c.currentProc.localToEnv.getOrDefault((c.envTypeForProc(routine), name))
        if fld.field != SymId(0):
          # XXX Check here for memory safety violations: Cannot capture a `var T` parameter
          # We're emitting `<env>.<field> = <param>` into the
          # body-prologue (treProcBody splices `init` after the env-local
          # decl). `c.currentProc.env` isn't usable yet — it'll be set up by
          # treProcBody after this — so build the env access directly.
          # Which `<env>` depends on who owns the environment object:
          #
          # - this proc creates it (`createsEnv`): the `el.0 env-local.
          #   `envTyp == SymId(0)` means "heap env" (the caller sets it
          #   that way when the closureOwner escapes): the env-local is
          #   `ref EnvT` and needs a deref before `.field`; for stack
          #   env the env-local is the object.
          # - this proc is a closure receiving the owner's env through
          #   the `ep.0 param (its own param captured by a deeper
          #   closure): cast the erased param to the field's env object
          #   type and deref — mirrors pass 2's EnvpX lowering.
          init.copyIntoKind AsgnS, paramInfo:
            init.copyIntoKind DotX, paramInfo:
              if ownsEnvLocal:
                if envTyp == SymId(0):
                  init.copyIntoKind DerefX, paramInfo:
                    init.addSymUse pool.symId(EnvLocalName), paramInfo
                else:
                  init.addSymUse pool.symId(EnvLocalName), paramInfo
              elif doAddEnvParam:
                init.copyIntoKind DerefX, paramInfo:
                  init.copyIntoKind CastX, paramInfo:
                    init.copyIntoKind (if envTyp == SymId(0): RefT else: PtrT), paramInfo:
                      init.addSymUse fld.objType, paramInfo
                    init.addSymUse pool.symId(ClosureEnvParamName), paramInfo
              else:
                bug "lambdalifting treParams: captured param but no environment access at " & infoToStr(paramInfo)
              init.addSymUse fld.field, paramInfo
            init.addSymUse name, paramInfo

    if doAddEnvParam:
      addClosureEnvParam dest, n.endInfo, envTyp

proc treProcBody(c: var Context; dest, init: var TokenBuf; n: var Cursor; sym: SymId; needsHeap: bool) =
  if n.stmtKind == StmtsS:
    copyInto dest, n:
      let oldEnv = c.currentProc.env
      if c.createsEnv.contains(sym):
        genEnvLocal c, dest, sym, needsHeap
      elif c.closureProcs.contains(sym):
        # The `ep.0 param carries the environment of the nearest enclosing
        # routine that creates one; type it as that.
        c.currentProc.env = CurrentEnv(s: pool.symId(ClosureEnvParamName), mode: EnvIsParam, typ: c.envTypeOfParent(sym), needsHeap: needsHeap)
      else:
        c.currentProc.env = CurrentEnv(s: SymId(0), mode: EnvIsParam, typ: SymId(0), needsHeap: needsHeap)
      dest.add init
      while n.hasMore:
        treStmt(c, dest, n)
      var needsHeapB = c.currentProc.env.needsHeap
      c.currentProc.env = oldEnv
      c.currentProc.env.needsHeap = c.currentProc.env.needsHeap or needsHeapB
  else:
    tre(c, dest, n)

proc treProc(c: var Context; dest: var TokenBuf; n: var Cursor): SymId =
  ## Returns the routine's symbol when the decl is concrete (so the
  ## caller can schedule the rewritten decl for republishing), else 0.
  result = SymId(0)
  var init = createTokenBuf(10)
  let decl = n
  copyInto dest, n:
    var isConcrete = true # assume it is concrete
    let sym = n.symId
    if c.procStack.len == 0:
      c.currentProc = c.procEnvs.getOrDefault(sym)   # pass 1's state for this root
    c.procStack.add(sym)
    let closureOwner = c.procStack[0]
    let needsHeap = c.escapes.contains(closureOwner)
    for i in 0..<BodyPos:
      if i == ParamsPos:
        c.typeCache.openProcScope(sym, decl, n)
        let envType = if needsHeap: SymId(0) else: c.envTypeForProc(closureOwner)
        treParams c, dest, init, n, c.closureProcs.contains(sym), envType,
                  c.createsEnv.contains(sym), sym
      else:
        if i == TypevarsPos:
          isConcrete = n.substructureKind != TypevarsU
        if i == ReturnTypePos and isConcrete:
          treType c, dest, n
        else:
          takeTree dest, n

    if isConcrete:
      treProcBody(c, dest, init, n, sym, needsHeap)
      result = sym
    else:
      takeTree dest, n
    discard c.procStack.pop()
  c.typeCache.closeScope()

proc treProcLift(c: var Context; dest: var TokenBuf; n: var Cursor) =
  # a routine directly inside a module level statement stays where it is, in
  # the scope of the statement's constants and types
  let outermost = c.procStack.len == c.liftDepth
  if outermost:
    swap c.dest, dest
  var lift = createTokenBuf(16)
  discard treProc(c, lift, n)
  c.dest.add lift
  if outermost:
    swap c.dest, dest

proc treToplevelStmt(c: var Context; dest: var TokenBuf; n: var Cursor) =
  ## Pass 2 of `trToplevelStmt`: the statement gets the environment local.
  let root = toplevelRoot(c)
  c.currentProc = c.procEnvs.getOrDefault(root)
  c.procStack.add root
  c.liftDepth = 1
  if c.createsEnv.contains(root):
    # all module level statements end up in the same init proc, so every
    # statement's environment local needs a name of its own: backends that
    # allocate locals per proc do not keep same-named locals of sibling
    # scopes apart
    let envLocal = pool.symId("`el." & $c.counter)
    inc c.counter
    dest.copyIntoKind ScopeS, n.info:
      genEnvLocal c, dest, root, c.escapes.contains(root), envLocal
      treStmt c, dest, n
  else:
    treStmt c, dest, n
  c.liftDepth = 0
  c.currentProc = ProcContext()
  discard c.procStack.pop()

proc isStaticCall(c: var Context;s: SymId): bool =
  let res = tryLoadSym(s)
  if res.status == LacksNothing:
    let fn = asRoutine(res.decl)
    result = isRoutine(fn.kind)
  else:
    let local = c.typeCache.getLocalInfo(s)
    result = isRoutine(local.kind)

proc capturedBaseType(c: var Context; o: Cursor): Cursor =
  ## Type an object expression that may bottom out at a pass-1 capture
  ## rewrite `(envp EnvType field)`. typenav cannot type `envp` (the env
  ## field's type only lives in `c.envFieldType`, not the global symtab), so
  ## `getType` on any dot chain rooted at one falls back to `auto`. Walk the
  ## chain here, resolving the envp leaf through `envFieldType` and every
  ## intermediate field through `lookupField` (which handles ref/ptr auto-
  ## deref). `hderef`/`deref` wrappers are transparent — `lookupField` derefs
  ## the ref itself. Returns nil for any shape we don't recognize.
  # Shape probe, not a dispatch: recognize the few wrapper forms and
  # delegate every other expr kind to typenav (an if/elif chain, like
  # duplifier's probes — a `case` here would need to enumerate the whole
  # NimonyExpr enum only to say "getType" for all of it).
  let k = o.exprKind
  if k == EnvpX:
    var f = o
    inc f # past env type symbol
    inc f # at the field symbol
    result =
      if f.kind == Symbol and c.envFieldType.hasKey(f.symId):
        c.envFieldType.getOrQuit(f.symId)
      else:
        default(Cursor)
  elif k in {HderefX, DerefX}:
    var inner = o
    inc inner
    result = capturedBaseType(c, inner)
  elif k in {DotX, DdotX}:
    var obj = o
    inc obj # past dot / ddot tag
    var fld = obj
    skip fld # past object expression -> field symbol
    let objTyp = capturedBaseType(c, obj)
    result =
      if fld.kind == Symbol and not cursorIsNil(objTyp):
        lookupField(c.typeCache, objTyp, fld.symId)
      else:
        default(Cursor)
  else:
    result = c.typeCache.getType(o, {SkipAliases})

proc genClosureValueCall(c: var Context; dest: var TokenBuf; n: var Cursor;
                         callNode, typ: Cursor) =
  ## A call through a closure value, `n` at the callee: `(fn, env)` is called as
  ## `fn(args, env)`, always: the fn slot holds an env-taking routine even for a
  ## plain proc converted to a closure (see `nonClosureToClosure`). The Final
  ## IR has no expression-level control flow, so an expression callee is bound
  ## to a temp in front of the current statement (`hoisted`).
  let info = callNode.info
  # `callee` is the (fn, env) tuple, read once per slot. A symbol callee is
  # translated like any other read of it (`tre`'s Symbol case: a local moved
  # into the env becomes its env field, #343; a raising closure iterator's
  # loop variable its value half), giving a path with no side effects.
  var callee = createTokenBuf(8)
  if n.kind == Symbol:
    tre c, callee, n
  else:
    # An expression callee: the (fn, env) tuple is bound to a temp first.
    let tmp = pool.symId("`llTemp." & $c.counter)
    inc c.counter
    var value = createTokenBuf(16)
    tre c, value, n          # what the value itself hoists comes first
    var decl = createTokenBuf(16)
    decl.copyIntoKind VarS, info:
      decl.addSymDef tmp, info
      decl.addDotToken() # no export marker
      decl.addDotToken() # no pragmas
      var t = typ
      # treType, not tre: a captured lambda's type can be decl-shaped
      # (`(proc ...)`), which `tre` would lift as a declaration.
      treType c, decl, t
      decl.add value
    c.hoisted.add decl
    callee.addSymUse tmp, info
  var args = createTokenBuf(16)
  while n.hasMore:
    tre(c, args, n)
  var call = createTokenBuf(16)
  call.addParLe(callNode.cursorTagId, info)
  call.copyIntoKind TupatX, info:  # the fn slot
    call.add callee
    call.addIntLit 0, info
  call.add args
  call.copyIntoKind TupatX, info:  # the env slot
    call.add callee
    call.addIntLit 1, info
  call.addParRi()
  dest.add call

proc genCall(c: var Context; dest: var TokenBuf; n: var Cursor) =
  let info = n.info
  let callNode = n  # the call node itself
  let callStart = n
  n = sub(n)
  var typ = c.typeCache.getType(n, {SkipAliases})
  if n.exprKind == EnvpX:
    # capture-rewritten callee `(envp EnvType field)` from pass 1: typenav
    # cannot type envp nodes, so resolve the captured local's type through
    # the field instead — otherwise a captured-closure call is emitted as
    # a plain call of the tuple value.
    var fieldSym = n
    inc fieldSym # at the env type symbol
    inc fieldSym # at the field symbol
    if fieldSym.kind == Symbol and c.envFieldType.hasKey(fieldSym.symId):
      typ = c.envFieldType.getOrQuit(fieldSym.symId)
  elif not (isClosure(typ) or isLiftedClosureTuple(typ)) and
       n.exprKind in {DotX, DdotX}:
    # A closure-typed object field reached through a captured env — the
    # call-position sibling of the direct-envp case above (and of the
    # nil-compare shape generalization in coro_transform, 7bbe47b0). Pass 1
    # rewrote the object base of `state.onDrawImageRecreated()` to
    # `(envp …)`, which typenav cannot type, so `getType` on the whole dot
    # fell back to `auto`; the closure call would then be emitted as a
    # direct call of the tuple value (clang: "called object type '…tuple…'
    # is not a function"). Re-resolve the callee's type through the env-aware
    # `capturedBaseType` walk and take the closure field type. Only overrides
    # when the field itself is a closure, so a non-captured dot (getType
    # already succeeds) and a plain-proc field (a nimcall proctype) are left
    # untouched.
    var obj = n
    inc obj  # past the dot / ddot tag
    var fld = obj
    skip fld # past the object expression -> field symbol
    let objTyp = capturedBaseType(c, obj)
    if fld.kind == Symbol and not cursorIsNil(objTyp):
      let ftyp = lookupField(c.typeCache, objTyp, fld.symId)
      if isClosure(ftyp) or isLiftedClosureTuple(ftyp):
        typ = ftyp
  # A `sink`/`lent` closure parameter, captured or not, is called like the
  # closure itself.
  typ = typ.skipModifier
  # Upstream #2142: `isStatic` is computed up-front and drives `wantsEnv` below
  # (a static call to a proc that captures nothing is no longer a closure). Our
  # `var typ` re-resolution above (envp / captured-dot callees) feeds the
  # non-static `else` branch of `wantsEnv`, so both survive.
  let isStatic = n.kind == Symbol and isStaticCall(c, n.symId)
  # A closure iter-value call target type can appear here in two guises:
  #   - raw `(itertype … (pragmas (closure)))` — `isClosure` matches.
  #   - lifted `(closureTuple <proctype> (ref RootObj))` — `isLiftedClosureTuple`
  #     matches (when getType already follows the alias to the rewritten
  #     body). `.passive` iter values are not iter-value tuples; cps's
  #     `trProctype` lowers them to plain function pointers, and they
  #     reach genCall as ordinary proctype calls — not wrapped.
  #
  # Iter sym in static call position (`countup(1, 5)` inside a corofor)
  # is not a closure-value call — coro_transform.trCoroFor rewrites
  # this to a wrapper-proc call with explicit `StopContinuation`. We
  # must not append an env-arg here, otherwise the trampoline expects
  # the env-arg to be the addr-of-result and bails.
  let wantsEnv = if isStatic:
                   c.closureProcs.contains(n.symId)
                 else:
                   isClosure(typ) or isLiftedClosureTuple(typ)
  if wantsEnv and not isStatic:
    genClosureValueCall(c, dest, n, callNode, typ)
  else:
    dest.addParLe(callNode.cursorTagId, callNode.info)
    let callee = if isStatic: n.symId else: SymId(0)
    if isStatic:
      takeTree dest, n
    while n.hasMore:
      tre(c, dest, n)
    if wantsEnv:
      # The environment as the last parameter. `nil` for toplevel closures
      # that have been declared .closure for interop: there is none.
      let mode = if c.currentProc.env.needsHeap: WantValue else: WantAddr
      emitEnvArg c, dest, callee, info, mode
    dest.addParRi()
  n = callStart; skip n

proc toProcType(c: var Context; dest: var TokenBuf; n: Cursor) =
  ## The lowered fn slot of a closure: the routine (decl or proctype) at `n`
  ## with the `ep.0` env param appended. `n` is a copy — nothing is consumed.
  var n = n
  let info = n.info
  copyIntoKind dest, ProctypeT, info:
    dest.addDotToken() # nilability tag
    let inputKind = n.typeKind
    n.into:
      if inputKind in {ProctypeT, ItertypeT}:
        skip n # nilability tag
      elif inputKind in RoutineTypes:
        skipRoutineDeclPrefix(n, inputKind)
      copyIntoKind dest, ParamsU, n.info:
        if n.kind == DotToken:
          inc n
        else:
          n.into:
            while n.hasMore:
              treTypeParam c, dest, n
        addClosureEnvParam dest, info, SymId(0)
      tre c, dest, n # return type
      # pragmas:
      tre c, dest, n
      while n.hasMore: skip n

proc treKv(c: var Context; dest: var TokenBuf; n: var Cursor) =
  copyInto dest, n:
    dest.takeTree n # key
    while n.hasMore:
      tre(c, dest, n)

proc thunkHead(c: var Context; dest: var TokenBuf; sym: SymId; origTyp: Cursor;
               info: NifLineInfo; withEnv = true): (seq[SymId], Cursor) =
  ## Opens the routine `sym` with `origTyp`'s parameters plus, if `withEnv`,
  ## the env parameter, its return type and, of its pragmas, the calling convention,
  ## `.raises` and `.passive` (cps lowers the thunk along
  ## with the callee). Returns the parameter names and the (untranslated) return
  ## type; `thunkBody` adds the body.
  result = (newSeq[SymId](), default(Cursor))
  dest.addParLe ProcS, info
  dest.addSymDef sym, info
  dest.addDotToken() # no export marker
  dest.addDotToken() # no pattern
  dest.addDotToken() # no generic params
  var n = origTyp
  let k = n.typeKind
  n.into:
    if k in {ProctypeT, ItertypeT}:
      skip n # nilability tag
    elif k in RoutineTypes:
      skipRoutineDeclPrefix(n, k)
    dest.copyIntoKind ParamsU, info:
      if n.kind == DotToken:
        inc n
      else:
        n.into:
          while n.hasMore:
            result[0].add asLocal(n).name.symId
            tre c, dest, n
      if withEnv: addClosureEnvParam dest, info, SymId(0)
    result[1] = n
    treType c, dest, n # return type
    # `importc`, `exportc` and the like belong to `origTyp` alone
    var kept = createTokenBuf(4)
    if n.substructureKind == PragmasU:
      n.into:
        while n.hasMore:
          if n.pragmaKind in {RaisesP, PassiveP} or n.callConvKind != NoCallConv:
            kept.takeTree n
          else:
            skip n
    else:
      skip n
    if kept.len > 0:
      dest.copyIntoKind PragmasU, info:
        dest.add kept
    else:
      dest.addDotToken()
    while n.hasMore: skip n
  dest.addDotToken() # no effects

proc thunkBody(c: var Context; dest: var TokenBuf; callee: TokenBuf;
               params: seq[SymId]; retType: Cursor; info: NifLineInfo) =
  ## `callee(params)`, its result returned; closes the routine `thunkHead`
  ## opened.
  var call = createTokenBuf(16)
  call.copyIntoKind CallX, info:
    call.add callee
    for p in params: call.addSymUse p, info
  dest.copyIntoKind StmtsS, info:
    if isVoidType(retType):
      dest.add call
    else:
      let res = pool.symId("`ctRes.0")
      dest.copyIntoKind ResultS, info:
        dest.addSymDef res, info
        dest.addDotToken() # no export marker
        dest.addDotToken() # no pragmas
        var rt = retType
        treType c, dest, rt
        dest.addDotToken() # no value
      dest.copyIntoKind AsgnS, info:
        dest.addSymUse res, info
        dest.add call
      dest.copyIntoKind RetS, info:
        dest.addSymUse res, info
  dest.addParRi() # close the routine

proc thunkFor(c: var Context; p: SymId; origTyp: Cursor; info: NifLineInfo): SymId =
  ## The `cthunk` of the routine `p`: `p`'s signature plus the env parameter,
  ## forwarding to `p`. One per routine and module.
  result = c.thunks.getOrDefault(p)
  if result == SymId(0):
    result = pool.symId("`cthunk." & $c.counter & "." & c.thisModuleSuffix)
    inc c.counter
    c.thunks[p] = result
    var decl = createTokenBuf(32)
    let (params, retType) = thunkHead(c, decl, result, origTyp, info)
    var callee = createTokenBuf(1)
    callee.addSymUse p, info
    thunkBody(c, decl, callee, params, retType, info)
    programs.publish(result, decl, 0)
    c.thunkDecls.add decl

proc methodThunk(c: var Context; p: SymId; origTyp: Cursor; info: NifLineInfo): SymId =
  ## The value of the method `p`: `p`'s signature, no env parameter, forwarding
  ## to `p`; `vtables` dispatches that call. One per method and module.
  result = c.methodThunks.getOrDefault(p)
  if result == SymId(0):
    # A method value: named after the method and keyed by what tells it
    # apart from a same-named one (its module, or its instance key), the
    # way a generic instance is keyed under its `name.disamb`. Every module
    # derives the same name, so DCE merges the copies (`dce2`) and the
    # value is one routine program-wide, as `==` requires.
    let s = pool.sym(p)
    let key = if pool.symIsInstantiation(p): pool.strings[s.dedup]
              else: "I" & pool.symModule(p)
    result = pool.symId(pool.strings[s.name] & "`mthunk", s.disamb,
                        c.thisModuleSuffix, key)
    c.methodThunks[p] = result
    var decl = createTokenBuf(32)
    let (params, retType) = thunkHead(c, decl, result, origTyp, info, withEnv = false)
    var callee = createTokenBuf(1)
    callee.addSymUse p, info
    thunkBody(c, decl, callee, params, retType, info)
    programs.publish(result, decl, 0)
    c.thunkDecls.add decl

proc nonClosureToClosure(c: var Context; dest: var TokenBuf; n: var Cursor; origTyp: Cursor; info: NifLineInfo) =
  ## A routine as a closure value. A closure is always called with its env
  ## (`genClosureValueCall`), so the fn slot gets the routine's `cthunk`, an
  ## env-taking routine, and the env is nil. Storing the bare routine and
  ## calling it without an env when the env is nil had the caller pick a
  ## signature the stored routine may not have; wasm's `call_indirect` traps
  ## on that (#2755). Only a routine converts implicitly: sigmatch rejects a
  ## proc value, which has no static routine to forward to.
  if not (n.kind == Symbol and c.typeCache.fetchSymKind(n.symId) in RoutineKinds):
    bug "toClosure of a proc value; sigmatch accepts only a routine"
  let fn = thunkFor(c, n.symId, origTyp, info)
  inc n
  dest.copyIntoKind TupconstrX, info:
    dest.copyIntoKind ClosureTupleT, info:
      c.toProcType(dest, origTyp)
      dest.addRootRef info
    dest.copyIntoKind CastX, info:
      c.toProcType(dest, origTyp)
      dest.addSymUse fn, info
    dest.addParPair NilX, info

proc treToClosure(c: var Context; dest: var TokenBuf; n: var Cursor) =
  let info = n.info
  let origTyp = c.typeCache.getType(n, {SkipAliases})
  n.into:
    nonClosureToClosure c, dest, n, origTyp, info

proc tre(c: var Context; dest: var TokenBuf; n: var Cursor) =
  case n.kind
  of Symbol:
    # is this the usage of a proc symbol that is a closure? If so,
    # turn it into a `(fn, env)` tuple and generate the environment.
    let origTyp = c.typeCache.getType(n, {SkipAliases})
    let info = n.info
    if isClosureIterSym(n.symId):
      # Closure iter sym used as a value — emit the wrapper-shape
      # iter-value tuple. Lambdalifting owns `.closure` iter
      # transformation (state machine + wrapper generated in
      # `transformClosureIter`), so the iter sym refers to the
      # state-machine entry (5 params: a, b, this, result, caller),
      # not a callable matching the tuple's declared type. The
      # wrapper sym (`iter.init.<mod>`) matches the declared 4-param
      # wrapper proctype; emit that directly.
      #
      # Pre-publish a placeholder signature for the wrapper so
      # downstream passes (eraiser / duplifier / destroyer) can
      # resolve its type before cps would have generated it.
      #
      # Env slot: eagerly allocate `(newobj (ref CoroType))` so the
      # iter value owns its frame. Each evaluation of an iter-sym at
      # a value position creates an independent frame. The wrapper's
      # `caller.env != nil` reuse branch detects on first call (via
      # `this.callee == nil`) that this is a fresh frame and inits
      # it; subsequent calls dispatch via the resume slot
      # (`caller.fn`). This is Nim's shared-state semantics:
      # `let g = countup(1, 5); for x in g(): if x == 3: break; for x
      # in g(): echo x` resumes at 4 instead of restarting at 1.
      # The frame is wrapped in `(cast (ref RootObj) …)` because the
      # tuple slot's declared type is `(ref RootObj)` — Nim's real
      # `RootObj`, the base of the `CoroutineBase` hierarchy
      # `CoroType` inherits from.
      #
      # Important: this must come before the generic closure-proc
      # branch because iter decls match `RoutineKinds`/`isClosure`
      # too, but the env-injection path below would feed them the
      # wrong shape.
      emitIterValue c, dest, n.symId, info
      inc n
    elif origTyp.typeKind == MethodT:
      # A method as a value dispatches like a call of it (doc/language.md,
      # "Methods"): the value is a thunk whose body is that call, which
      # `vtables` dispatches. A call's head never gets here (`genCall`).
      dest.addSymUse methodThunk(c, n.symId, origTyp, info), info
      inc n
    elif origTyp.typeKind in RoutineTypes and isClosure(origTyp) and c.typeCache.fetchSymKind(n.symId) in RoutineKinds:
      if c.closureProcs.contains(n.symId):
        dest.copyIntoKind TupconstrX, info:
          dest.copyIntoKind ClosureTupleT, info:
            c.toProcType(dest, origTyp)
            dest.addRootRef info
          dest.addSymUse n.symId, info
          # nil where no enclosing environment exists, see `emitEnvArg`
          emitEnvArg c, dest, n.symId, info
        inc n, SkipExpr
      else:
        # proc with closure pragma but doesn't capture any variables.
        # so it is actually not closure.
        nonClosureToClosure c, dest, n, origTyp, info
    else:
      let repWith = c.currentProc.localToEnv.getOrDefault((c.currentProc.env.typ, n.symId))
      if repWith.field != SymId(0):
        # For an EnvIsLocal stack env, `typedEnv` returns the env
        # object directly — deref-ing it is a type error NIFC rejects.
        # A heap env (ref) needs the deref, and so does EnvIsParam with
        # a stack env: there typedEnv yields `(cast (ptr EnvT) ep)` — a
        # pointer either way (mirrors `treLocal`'s branch).
        dest.copyIntoKind DotX, info:
          if c.currentProc.env.needsHeap or c.currentProc.env.mode == EnvIsParam:
            dest.copyIntoKind DerefX, info:
              dest.typedEnv info, c.currentProc.env
          else:
            dest.typedEnv info, c.currentProc.env
          dest.addSymUse repWith.field, info
        inc n, SkipExpr
      elif c.currentProc.raisingLoopVars.contains(n.symId):
        # a raising closure iterator's loop variable, see `treLocal`
        dest.copyIntoKind TupatX, info:
          dest.addSymUse n.symId, info
          dest.addIntLit 1, info
        inc n, SkipExpr
      else:
        takeTree dest, n
  of DotToken, UnknownToken, EofToken, ParLe, ParRi, ExtendedSuffix, LineInfoLit, Ident, SymbolDef,
     IntLit, UIntLit, FloatLit, CharLit, StrLit:
    takeTree dest, n
  of TagLit:
    if c.procStack.len == 0 and isToplevelRoot(n):
      treToplevelStmt c, dest, n
      return
    case n.stmtKind
    of LocalDecls:
      treLocal c, dest, n
    of ProcS, FuncS, MethodS, ConverterS:
      treProcLift c, dest, n
    of IteratorS:
      # `.closure` iter decls: run the coro-transform pipeline here
      # so the state machine + frame type + wrapper are emitted at
      # lambdalifting time. The decl is retagged ProcS in the
      # process, so cps's `(IteratorY and ClosureP)` gate no longer
      # fires on it. `.passive` iter decls pass through to cps as
      # before.
      if isClosureIterDecl(n):
        transformClosureIter c, dest, n
      else:
        addIterCells c, dest, n
    of TypeS:
      # Rewrite closure proctypes inside type-declaration bodies to the
      # `(tuple <proctype> (ref RootObj))` shape: object fields
      # (`Handler.handler`), type aliases, and generic instances
      # (`seq[proc()]`'s payload). Upstream #2251 (issue #2244) lifts the body
      # via `treType`; we additionally (a) skip an already-lowered pass-1
      # itertype tuple, and (b) republish the rewritten type via
      # `programs.publish` so cross-module consumers see the lowered shape
      # (our `86774db7e`/`309a7d455` — upstream candidate: this republish is
      # the only remaining fork delta at this site).
      let typeStart = dest.len
      var typeSym = SymId(0)
      takeInto dest, n:       # TypeS tag
        if n.kind == SymbolDef:
          typeSym = n.symId
        takeTree dest, n        # name
        takeTree dest, n        # exported
        takeTree dest, n        # typevars
        takeTree dest, n        # pragmas
        if isLiftedClosureTuple(n):
          # already the stable lowered shape (pass 1 itertype rewrite)
          takeTree dest, n
        elif n.hasMore:
          treType c, dest, n    # body (upstream's empty-body guard)
        while n.hasMore: takeTree dest, n
      if typeSym != SymId(0):
        programs.publish(typeSym, dest, typeStart)
    of EmitS:
      # its operands are expressions: a captured local named there needs
      # the same rewrite as anywhere else
      treSons(c, dest, n)
    of MacroS, TemplateS, BreakS, ContinueS,
      ForS, IncludeS, ImportS, FromimportS, ImportexceptS,
      ExportS, CommentS,
      PragmasS, LabS, JmpS:
      # a `lab`/`jmp` operand is a label, not a value
      takeTree dest, n
    of ScopeS:
      c.typeCache.openScope()
      treStmts(c, dest, n)
      c.typeCache.closeScope()
    of StmtsS, AlwaysS:
      treStmts(c, dest, n)
    of CoroforS:
      # `.closure` iter corofors are owned by lambdalifting — we expand
      # them into the trampoline here so the body walk goes through
      # `tre` (capture rewriting). `.passive` iter corofors pass
      # through to cps's `coro_transform.trCoroFor`.
      if isClosureCoroFor(c, n):
        trClosureCoroFor c, dest, n
      else:
        trPassiveCoroFor c, dest, n
    of CallS, CmdS, BlockS, AsgnS, IfS, WhenS, WhileS,
      CaseS, RetS, YldS, PragmaxS, InclS, ExclS, IncS, DecS, ImportasS,
      ExportexceptS, DiscardS, TryS, RaiseS, UnpackdeclS,
      AssumeS, AssertS, InvariantS, CallstrlitS, InfixS, PrefixS, HcallS,
      StaticstmtS, BindS, MixinS, UsingS, AsmS, DeferS,
      NoStmt:
      case n.exprKind
      of CallKinds:
        genCall(c, dest, n)
      of DotX, DdotX:
        takeInto dest, n:
          tre c, dest, n
          takeTree dest, n # don't look up field names here
          if n.hasMore: takeTree dest, n # optional inheritance depth
          if n.hasMore: takeTree dest, n # optional access-token string lit
      of CastX, ConvX:
        takeInto dest, n:
          treType c, dest, n
          while n.hasMore:
            tre c, dest, n
      of EnvpX:
        let info = n.info
        n.into:
          let path = envPath(c, n.symId, info)
          inc n # the env type
          dest.copyIntoKind DotX, info:
            emitEnvObj c, dest, path, path.high, info
            assert n.kind == Symbol
            dest.takeTree n # the symbol
      of TypeofX:
        takeTree dest, n
      of ToClosureX:
        treToClosure c, dest, n
      of ErrX, SufX, AtX, DerefX, PatX, ParX, AddrX, NilX,
        InfX, NeginfX, NanX, FalseX, TrueX, AndX, OrX, XorX,
        NotX, NegX, SizeofX, CanFormCyclesX, SupportsCopyMemX, AlignofX, OffsetofX, OconstrX,
        AconstrX, BracketX, CurlyX, CurlyatX, OvfX, AddX, SuccX, PredX,
        SubX, MulX, DivX, ModX, ShrX, ShlX, BitandX, BitorX,
        BitxorX, BitnotX, EqX, NeqX, LeX, LtX, CchoiceX,
        OchoiceX, PragmaxX, QuotedX, HderefX, HaddrX,
        NewrefX, NewobjX, TupX, TupconstrX, SetconstrX,
        TabconstrX, AshrX, BaseobjX, HconvX, DconvX,
        CompilesX, StaticX, DeclaredX, DefinedX, AstToStrX, BindSymX, BindSymNameX, InstanceofX,
        HighX, LowX, UnpackX, FieldsX, FieldpairsX,
        EnumtostrX, IsmainmoduleX, InstantiationinfoX, DefaultobjX, DefaulttupX,
        DefaultdistinctX, Delay0X, SuspendX, ExprX, DoX,
        ArratX, TupatX, PlussetX, MinussetX, MulsetX, XorsetX,
        EqsetX, LesetX, LtsetX, InsetX, CardX, EmoveX,
        DestroyX, DupX, CopyX, WasmovedX, SinkhX, TraceX,
        InternalTypeNameX, InternalFieldPairsX, FailedX, IsX,
        KvX, PluginCallX, NoExpr:
        if isLiftedClosureTuple(n):
          # An iter-value tuple or closure-proc tuple emitted by an earlier
          # pass — don't recurse into it, otherwise treProcType would fire
          # again on the inner ProctypeT and wrap it in another tuple. The
          # shape is stable already; take it verbatim.
          takeTree dest, n
        elif n.typeKind in RoutineTypes:
          treProcType(c, dest, n)
        elif n.substructureKind == KvU:
          treKv(c, dest, n)
        else:
          treSons(c, dest, n)
  else:
    bug "unexpected ')' inside" # classic: a physical ParRi; nifcore: suffix kinds (never heads)

proc genObjectTypes(c: var Context; dest: var TokenBuf) =
  var objectTypes = initOrderedTable[SymId, seq[EnvField]]()
  for _, procCtx in c.procEnvs:
    for local, field in procCtx.localToEnv:
      objectTypes.mgetOrPut(field.objType, @[]).add(field)
  for objType, fields in objectTypes:
    let link = c.upLinks.getOrDefault(objType)
    let beforeType = dest.len
    dest.copyIntoKind TypeS, NoLineInfo:
      dest.addSymDef objType, NoLineInfo
      dest.addDotToken() # no export marker
      dest.addDotToken() # no generic params
      dest.addDotToken() # no pragmas
      dest.copyIntoKind ObjectT, NoLineInfo:
        # inherits from RootObj:
        dest.addSymUse pool.symId(BareRootObjName), NoLineInfo
        for field in items fields:
          let beforeField = dest.len
          dest.copyIntoKind FldY, NoLineInfo:
            dest.addSymDef field.field, NoLineInfo
            dest.addDotToken() # no export marker
            if field.isCursor:
              # non-owning field: the lifter skips it in the env's =destroy/
              # =dup/=copy hooks, so the captured object keeps its original
              # owner and the closure->env->object cycle stays broken.
              dest.copyIntoKind PragmasU, NoLineInfo:
                dest.addParPair CursorP, NoLineInfo
            else:
              dest.addDotToken() # no pragmas
            var n = field.typ
            # treType, not tre: a captured lambda's type is decl-shaped
            # (`(proc ...)`), which `tre`'s stmtKind dispatch would treat
            # as a proc declaration and lift — the field must get the
            # lowered closure-tuple type instead.
            treType(c, dest, n) # type might need an environment parameter
            dest.addDotToken() # no default value
          programs.publish(field.field, dest, beforeField)
        if link.field != SymId(0):
          let beforeField = dest.len
          dest.copyIntoKind FldY, NoLineInfo:
            dest.addSymDef link.field, NoLineInfo
            dest.addDotToken() # no export marker
            dest.addDotToken() # no pragmas
            if link.heap:
              dest.addRootRef NoLineInfo
            else:
              dest.copyIntoKind PointerT, NoLineInfo: discard
            dest.addDotToken() # no default value
          programs.publish(link.field, dest, beforeField)
    programs.publish(objType, dest, beforeType)

proc elimLambdas*(pass: var Pass; raisesLowered, refErrorRoutines: var HashSet[SymId]) =
  ## `raisesLowered` receives the routines whose exceptions this pass has
  ## already lowered, see `transformClosureIter`. `refErrorRoutines` receives
  ## the state procs a `ret` of which can leave with a `ref` error in flight,
  ## see `coro_transform.Context.refErrorRoutines`.
  var n = pass.n  # Extract cursor locally
  var c = Context(counter: 0, dest: initTokenBuf(),
                  typeCache: createTypeCache(pass.bits), thisModuleSuffix: pass.moduleSuffix,
                  iterStepType: createTokenBuf(1))
  c.iterStepType.addSymUse pool.symId("Join.0." & SystemModuleSuffix), NoLineInfo
  c.coroCtx = coro_transform.Context(
    thisModuleSuffix: pass.moduleSuffix,
    typeCache: createTypeCache(pass.bits),   # placeholder; swapped with c.typeCache per call
    coroTypes: createTokenBuf(10),
    continuationProcImpl: coro_transform.generateContinuationProcImpl(),
    hooks: lambdaHooks(),
    nextTemp: pass.nextTemp,        # nested Final-IR runs continue the xelim counter
    ptrSize: pass.bits div 8
  )
  c.hoisted = createTokenBuf(0)
  c.thunkDecls = createTokenBuf(0)
  c.typeCache.openScope()
  tr c, pass.dest, n
  c.typeCache.closeScope()

  # second pass: generate environments and rewrite closure types/symbols.
  # Runs unconditionally: closure pressure can arrive from anywhere — a decl
  # body alias, a foreign closure value called through a field, a
  # closure-typed nil — and every detection scheme tried here missed one of
  # them. On a closure-free module the pass is a near-identity walk.
  if true:
    c.toplevelStmts = 0
    c.typeCache.openScope()
    let cap = pass.dest.len
    var oldDest = move pass.dest
    pass.dest = createTokenBuf(cap)
    var n2 = beginRead(oldDest)
    assert n2.stmtKind == StmtsS
    pass.dest.addParLe(n2.cursorTagId, n2.info)  # stmts opener
    n2.into:
      genObjectTypes(c, pass.dest)
      # Walk statements into a side buffer so we can prepend any
      # `.closure` iter coro frame types that `transformClosureIter`
      # accumulates during the walk. The state procs and wrappers
      # reference those types, so they must appear first in the output
      # (alongside the env types).
      var stmtsBuf = createTokenBuf(cap)
      while n2.hasMore:
        treStmt(c, stmtsBuf, n2)
      # Publish the rewritten iter signatures now — the snapshots were
      # taken by `transformClosureIter` while the offsets were valid
      # (nested iters land in treProcLift's lift buffer, not stmtsBuf,
      # so buffer-relative offsets can't be replayed here). Publishing
      # earlier would change `tryLoadSym(iterSym)` mid-pass and
      # confuse the iter-sym-as-value check.
      for (sym, sig) in c.pendingIterSigs.mitems:
        publishSignature sig, sym, 0
      pass.dest.add c.coroCtx.coroTypes
      pass.dest.add c.thunkDecls
      pass.dest.add stmtsBuf
      pass.dest.addParRi(n2.endInfo)
    pass.nextTemp = c.coroCtx.nextTemp
    c.typeCache.closeScope()
  raisesLowered = move c.raisesLowered
  refErrorRoutines = move c.coroCtx.refErrorRoutines

  #echo "PRODUCED ", toString(pass.dest, false)
