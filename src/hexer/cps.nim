#
#
#           Hexer Compiler
#        (c) Copyright 2025 Andreas Rumpf
#
#    See the file "license.txt", included in this
#    distribution, for details about the copyright.
#

##[
Thin adapter for the shared coroutine transform. It runs after the
destroyer and cuts every coroutine of the module, `.passive` routines and
`.closure` iters alike, into state procs.

The bulk of the CPS state-machine machinery moved into
`src/hexer/coro_transform.nim`. This module:

  - Implements the `.passive`-specific hooks the shared transform calls
    back into (passive-call recognition, passive-call emission, delay /
    suspend / delay0 lowering, the proctype/itertype shape rewrite, and
    the top-level `proc`/`iterator` dispatcher).
  - Installs those hooks on `Context` and runs the top-level pass via
    `transformToCps`.

The example below summarises what the shared transform produces. See
`coro_transform.nim` for the full design notes; this file only narrates
the `.passive` flavour.

  iterator it(x: int): int {.closure.} =
    for i in 0..<x:
      yield i

becomes (sketch):

  type
    ItCoroutine* = object of CoroutineBase
      x, i: int
      dest: ptr int

  proc itNext(coro: ptr ItCoroutine): Continuation =
    coro.i += 1
    result = Continuation(fn: itStart, env: coro)

  proc itStart(coro: ptr ItCoroutine): Continuation =
    if coro.i < coro.x:
      result = Continuation(fn: itNext, env: coro)
    else:
      result = Continuation(fn: nil, env: nil)

  proc createItCoroutine(this: ptr ItCoroutine; x: int; dest: ptr int; caller: Continuation): Continuation =
    this[] = ItCoroutine(x: x, i: 0, dest: dest, caller: caller)
    return itStart(this)

For a passive proc:

  proc foo(x: int) {.passive.} =
    bar()
    baz()

the transformation produces a similar state-procs trio plus an init
wrapper. See `coro_transform.nim` for the full lowering rules.
]##

import std / [assertions, sets, tables]
when defined(nimony):
  {.feature: "lenientnils".}
include ".." / lib / nifprelude
include ".." / lib / compat2
import ".." / nimony / [nimony_model, decls, programs, typenav, builtintypes, typeprops]
import passes
include ".." / nimony / nif_annotations
import coro_transform, lifter

# ---------------------------------------------------------------------
# `.passive`-specific predicates
# ---------------------------------------------------------------------

proc isPassive*(c: var Context; s: SymId): bool =
  let typ = c.typeCache.lookupSymbol(s)
  if not cursorIsNil(typ) and procHasPragma(typ, PassiveP):
    return true
  return false

proc passiveProcHook(c: var Context; s: SymId): bool =
  ## `Hooks.isPassiveProc`: a `{.passive.}` routine that is not an iterator.
  isProc(c, s) and isPassive(c, s)

proc passiveCallHook(c: var Context; n: Cursor): bool =
  ## `Hooks.isPassiveCall`: a call whose statically known target type
  ## carries `{.passive.}`. `delay`/`delay0`/`suspend` are not passive
  ## calls — they're their own lowering shape.
  if n.exprKind in CallKinds - {DelayX}:
    let typ = c.typeCache.getType(n.childCursor, {SkipAliases})
    return procHasPragma(typ, PassiveP)
  return false

# ---------------------------------------------------------------------
# Passive call / delay / suspend emitters
# ---------------------------------------------------------------------

proc emitCompleteFromNormal(c: var Context; dest: var TokenBuf;
                            contVar: SymId; info: NifLineInfo) =
  dest.copyIntoKind CallS, info:
    dest.addSymUse pool.symId("complete.0." & SystemModuleSuffix), info
    dest.addSymUse contVar, info

proc trPassiveCall(c: var Context; dest: var TokenBuf; n: var Cursor; target: Cursor) =
  if c.currentProc.isClosureIter:
    refusePassiveInClosureIter n, "call a `.passive` routine"
  let typ = c.typeCache.getType(n.childCursor, {SkipAliases})
  let retType = getType(c.typeCache, n)
  if not isVoidType(retType):
    assert not cursorIsNil(target), "passive call without target"
  # A `.raises` coroutine hands its ErrorCode back through the result slot, so
  # it has one even when it returns nothing — see `patchParamList`.
  let hasResult = (procHasPragma(typ, RaisesP) or not isVoidType(retType)) and
                  not cursorIsNil(target)
  case c.currentProc.kind
  of IsNormal:
    # passive call from within a normal proc:
    let info = n.info
    # fallback to init wrapper call for methods, closures, proctype
    # calls because we cant restore its coroTypeForProc
    if typ.typeKind == MethodT or procHasPragma(typ, ClosureP) or typ.childCursor.kind == DotToken or n.childCursor.symKind notin RoutineKinds:
      let contVar = pool.symId("`contVar." & $c.currentProc.counter)
      inc c.currentProc.counter
      copyIntoKind dest, VarS, info:
        dest.addSymDef contVar, info
        dest.addDotToken() # exported
        dest.addDotToken() # pragmas
        dest.addSymUse pool.symId(ContinuationName), info
        # constructor call as initializer:
        copyIntoKind dest, CallS, info:
          let callStart = n
          n = sub(n)
          if n.kind == Symbol and typ.childCursor.kind == SymbolDef:
            publishWrapperSignature(n.symId, c.thisModuleSuffix)
            dest.addSymUse coroWrapperProc(c, n.symId), info
            inc n
          else:
            coroTr(c, dest, n)
          while n.hasMore:
            coroTr(c, dest, n)
          n = callStart; skip n
          if hasResult:
            dest.copyIntoKind AddrX, info:
              dest.copyTree target
          # add StopContinuation:
          dest.copyIntoKind OconstrX, info:
            dest.addSymUse pool.symId(ContinuationName), info
            dest.copyIntoKind KvU, info:
              dest.addSymUse pool.symId(FnFieldName), info
              dest.addParPair NilX, info
            dest.copyIntoKind KvU, info:
              dest.addSymUse pool.symId(EnvFieldName), info
              dest.addParPair NilX, info
      emitCompleteFromNormal(c, dest, contVar, info)
    else:
      # Stack-allocate the callee's frame (statically known callee).
      # Null callee.callee (see emitStackFrameTag) so deallocFrame is a
      # nop — `callee == nil` marks the frame as stack-allocated.
      let coroVar = pool.symId("`coroVar." & $c.currentProc.counter)
      inc c.currentProc.counter
      var sym = n.childCursor.symId
      copyIntoKind dest, VarS, info:
        dest.addSymDef coroVar, info
        dest.addDotToken() # exported
        dest.addDotToken() # pragmas
        dest.addSymUse coroTypeForProc(c, sym), info
        dest.addDotToken() # default value
      let contVar = pool.symId("`contVar." & $c.currentProc.counter)
      inc c.currentProc.counter
      copyIntoKind dest, VarS, info:
        dest.addSymDef contVar, info
        dest.addDotToken() # exported
        dest.addDotToken() # pragmas
        dest.addSymUse pool.symId(ContinuationName), info
        # constructor call as initializer:
        copyIntoKind dest, CallS, info:
          dest.addSymUse sym, info
          let callStart = n
          n = sub(n)
          skip n # fn already handled
          while n.hasMore:
            coroTr(c, dest, n)
          n = callStart; skip n
          dest.copyIntoKind AddrX, info:
            dest.addSymUse coroVar, info
          if hasResult:
            dest.copyIntoKind AddrX, info:
              dest.copyTree target
          # add StopContinuation:
          dest.copyIntoKind OconstrX, info:
            dest.addSymUse pool.symId(ContinuationName), info
            dest.copyIntoKind KvU, info:
              dest.addSymUse pool.symId(FnFieldName), info
              dest.addParPair NilX, info
            dest.copyIntoKind KvU, info:
              dest.addSymUse pool.symId(EnvFieldName), info
              dest.addParPair NilX, info
      # Tag as stack-allocated:
      emitStackFrameTag(c, dest, coroVar, info)
      emitCompleteFromNormal(c, dest, contVar, info)
  of IsIterator, IsPassive:
    # passive call from within a passive proc:
    # The callee's frame is heap-allocated via allocFrame; the callee
    # frees it via deallocFrame before returning. This supports
    # recursion.  target = call fn, args -->
    # return fnConstructor(addr this.frame, args, addr target, Continuation(nextState, this))
    let state = getNextState(c.currentProc.cf, n)
    assert state != -1
    let info = n.info

    # We cannot generate `return fnConstruct(args)` directly here
    # because the rest of the pipeline already assumes code like
    # `let tmp = fnConstruct(args); return tmp` so that is what we
    # generate here:
    let contVar = pool.symId("`contVar." & $c.currentProc.counter)
    inc c.currentProc.counter
    dest.addParLe VarS, info
    dest.addSymDef contVar, info
    dest.addDotToken() # exported
    dest.addDotToken() # pragmas
    dest.addSymUse pool.symId(ContinuationName), info

    let fn = n.childCursor
    if fn.kind == Symbol and fn.symId == pool.symId("iterAdvance.0." & SystemModuleSuffix):
      # A `for` loop's step (`coro_transform.lowerPassiveFor`): run the
      # iterator now, and continue here once it yields or finishes.
      copyIntoKind dest, CallS, info:
        dest.addSymUse pool.symId("iterSwitch.0." & SystemModuleSuffix), info
        let callStart = n
        n = sub(n)
        skip n # iterAdvance
        coroTr(c, dest, n) # addr cell
        n = callStart; skip n
        contNextState c, dest, state, info
      dest.addParRi() # VarS
      dest.copyIntoKind RetS, info:
        dest.addSymUse contVar, info
      return

    # value: emit constructor call with heap-allocated frame:
    copyIntoKind dest, CallS, info:
      let callStart = n
      n = sub(n)
      if n.kind == Symbol and typ.childCursor.kind == SymbolDef:
        publishWrapperSignature(n.symId, c.thisModuleSuffix)
        dest.addSymUse coroWrapperProc(c, n.symId), info
        inc n
      else:
        coroTr(c, dest, n)
      while n.hasMore:
        coroTr(c, dest, n)
      n = callStart; skip n

      if hasResult:
        dest.copyIntoKind AddrX, info:
          dest.copyTree target
      contNextState c, dest, state, info

    dest.addParRi() # VarS

    copyIntoKind dest, RetS, info:
      dest.addSymUse contVar, info

proc trDelay0(c: var Context; dest: var TokenBuf; n: var Cursor) =
  ## `(delay0)` — no-arg form: jump to the next suspension point.
  c.awaitingSuspendPark = true
  let info = n.info
  let callSite = n
  n.into: # delay0
    let state = getNextState(c.currentProc.cf, n)
    if state == -1:
      # The ordinary user mistake of calling `delay()` with no suspension
      # point behind it, not an internal invariant: report it at the call site.
      error "`delay()` with no arguments must be followed by a suspension point in the same state; add `suspend()` or a call to a `.passive` routine after it: ", callSite
    contNextState(c, dest, state, info)

proc trSuspend(c: var Context; dest: var TokenBuf; n: var Cursor) =
  ## `(suspend)` — parks only after a preceding `(delay0)` in the same
  ## state (`Continuation(fn: nil, env: this)`). A bare `suspend()` is a
  ## synchronous transition to the next state so the trampoline drives on.
  let info = n.info
  var state = -1
  n.into: # suspend
    state = getNextState(c.currentProc.cf, n)
  let park = c.awaitingSuspendPark
  c.awaitingSuspendPark = false
  dest.copyIntoKind RetS, info:
    if park:
      dest.copyIntoKind OconstrX, info:
        dest.addSymUse pool.symId(ContinuationName), info
        dest.copyIntoKind KvU, info:
          dest.addSymUse pool.symId(FnFieldName), info
          dest.addParPair NilX, info
        dest.copyIntoKind KvU, info:
          dest.addSymUse pool.symId(EnvFieldName), info
          dest.copyIntoKind CastX, info:
            dest.copyIntoKind PtrT, info:
              dest.addSymUse pool.symId(RootObjName), info
            dest.addSymUse pool.symId(EnvParamName), info
    else:
      assert state != -1
      contNextState(c, dest, state, info)

proc trDelay(c: var Context; dest: var TokenBuf; n: var Cursor) =
  ## `(delay fn args)` — fn-args form; typenav returns
  ## `Continuation` for `DelayX`.
  let info = n.info
  let delayStart = n # skip delay tag
  n = sub(n)
  if n.kind == Symbol:
    let sym = n.symId
    # A method has to be dispatched, and its vtable slot holds the `init`
    # wrapper, not the state proc; the wrapper allocates the frame itself.
    let calleeKind = c.typeCache.getType(n, {SkipAliases}).typeKind
    let isMethod = calleeKind == MethodT
    # A variable of a `.passive` proc type holds that wrapper, which allocates
    # the frame itself, like a method's.
    let isValue = calleeKind == ProctypeT
    let callee = n
    inc n, SkipName    # the fn symbol, re-emitted below
    # Create a child coroutine and return it as a Continuation without
    # yielding. The callee's frame is heap-allocated via allocFrame.
    copyIntoKind dest, CallS, info:
      if isMethod:
        publishWrapperSignature(sym, c.thisModuleSuffix)
        dest.addSymUse coroWrapperProc(c, sym), info
      elif isValue:
        var v = callee
        coroTr(c, dest, v) # a parameter or local may live in the frame
      else:
        dest.addSymUse sym, info
      while n.hasMore:
        coroTr(c, dest, n)
      if not isMethod and not isValue:
        emitAllocFrame(c, dest, sym, info)
      # Pass StopContinuation as the caller so the child doesn't
      # resume anyone on finish.
      dest.copyIntoKind OconstrX, info:
        dest.addSymUse pool.symId(ContinuationName), info
        dest.copyIntoKind KvU, info:
          dest.addSymUse pool.symId(FnFieldName), info
          dest.addParPair NilX, info
        dest.copyIntoKind KvU, info:
          dest.addSymUse pool.symId(EnvFieldName), info
          dest.addParPair NilX, info
    n = delayStart; skip n, SkipFull # the delay, already translated
  else:
    dest.copyIntoKind ErrT, info:
      dest.addStrLit "`delay` expects a call expression"
    while n.hasMore: skip n, SkipFull # drop the malformed arguments
    n = delayStart; skip n, SkipFull

# ---------------------------------------------------------------------
# Proctype / itertype shape rewrite — coroutine-shaped types get the
# wrapper signature `(args..., result: ptr T, caller: Continuation):
# Continuation`. Itertype lowers to a `(tuple <proctype> (ref RootObj))`
# matching closure procs.
# ---------------------------------------------------------------------

proc trProctype(c: var Context; dest: var TokenBuf; n: var Cursor) =
  if n.isTagLit:
    let nk = n.typeKind
    let isPassiveProc = nk == ProctypeT and procHasPragma(n, PassiveP)
    # An itertype is a coroutine-shaped value type. `.closure` iter values
    # carry a captured environment, so they lower to a
    # `(closureTuple <wrapper-proctype> (ref RootObj))` — same runtime shape as
    # closure procs. `.passive` iters have no environment (their wrapper
    # always allocates a fresh frame, see `generateCoroutineHelpers`), so
    # — exactly like a `.passive` proc — they lower to a bare wrapper
    # proctype function pointer, not a tuple.
    let isClosureIterType = nk == ItertypeT and not procHasPragma(n, PassiveP)
    let isPassiveIterType = nk == ItertypeT and procHasPragma(n, PassiveP)
    # A childless routine type is the bare typeclass, as written in `[T: proc]`
    # / `[T: iterator]`: no signature to lower, so copy it through.
    let isTypeclass = nk in {ProctypeT, ItertypeT} and isChildless(n)
    if not isTypeclass and (isPassiveProc or isClosureIterType or isPassiveIterType):
      var info = n.info
      if isClosureIterType:
        # open the (closureTuple … (ref RootObj)) wrapper
        dest.addParLe ClosureTupleT, info
      var ptStart = default(Cursor)
      if isPassiveProc:
        dest.addParLe(n.cursorTagId, n.info)  # proctype tag (passive proc)
        ptStart = n; n = sub(n)
      else:
        # itertype → wrapper proctype (both `.closure` and `.passive`)
        dest.addParLe ProctypeT, info
        ptStart = n; n = sub(n)          # consume original itertype tag
      dest.takeTree n         # nilability tag
      dest.addParLe(n.cursorTagId, n.info)  # params tag
      n.into:
        while n.hasMore:
          trProctype(c, dest, n)
      # return type becomes a ptr parameter:
      if not isVoidType(n):
        dest.copyIntoKind ParamU, info:
          dest.addSymDef pool.symId(ResultParamName), info
          dest.addDotToken() # export
          dest.addDotToken() # pragmas
          dest.copyIntoKind PtrT, info:
            trProctype(c, dest, n)
          dest.addDotToken() # default value
      else:
        skip n, SkipType
      # here we add caller param
      dest.copyIntoKind ParamU, info:
        dest.addSymDef pool.symId(CallerParamName), info
        dest.addDotToken() # export
        dest.addDotToken() # pragmas
        dest.addSymUse pool.symId(ContinuationName), info
        dest.addDotToken() # default value
      dest.addParRi()
      dest.addSymUse pool.symId(ContinuationName), info
      while n.hasMore:
        trProctype(c, dest, n)
      dest.addParRi(n.endInfo)
      n = ptStart; skip n
      if isClosureIterType:
        # proctype is already closed; add the env slot and close the tuple
        dest.copyIntoKind RefT, info:
          dest.addSymUse pool.symId(BareRootObjName), info
        dest.addParRi() # close tuple
    else:
      copyInto dest, n:
        while n.hasMore:
          trProctype(c, dest, n)
  else:
    dest.takeTree n

# ---------------------------------------------------------------------
# Top-level pass + hook wiring.
#
# The coroutine decl dispatcher itself (`transformCoroutineDecl`) is in
# coro_transform.nim; it cuts `.passive` routines and `.closure` iters
# alike, and the hook below points at it.
# ---------------------------------------------------------------------

func passiveHooks(): Hooks =
  Hooks(
    isPassiveProc: passiveProcHook,
    isPassiveCall: passiveCallHook,
    trPassiveCall: trPassiveCall,
    trDelay: trDelay,
    trDelay0: trDelay0,
    trSuspend: trSuspend,
    trProctype: trProctype,
    trCoroutine: transformCoroutineDecl
  )

proc transformToCps*(pass: var Pass; lifter: ref LiftingCtx) =
  ## `lifter`: where the hooks of a frame's parameters (`paramOwner`)
  ## are looked up. The duplifier and the destroyer requested them, so nothing
  ## is lifted here.
  var n = pass.n  # Extract cursor locally
  var c = Context(thisModuleSuffix: pass.moduleSuffix, lifter: lifter,
    typeCache: createTypeCache(pass.bits), coroTypes: createTokenBuf(10),
    continuationProcImpl: generateContinuationProcImpl(),
    hooks: passiveHooks(), nextTemp: pass.nextTemp,
    ptrSize: pass.bits div 8)
  c.typeCache.openScope()
  assert n.stmtKind == StmtsS
  c.coroTypes.addParLe(n.cursorTagId, n.info) # the `(stmts` open tag
  n.into:
    while n.hasMore:
      coroTr(c, pass.dest, n)
    for (sym, start) in c.shouldPublish:
      var buf = createTokenBuf(16)
      buf.copyTree pass.dest.cursorAt(start)
      publishSignature buf, sym, 0
    for i in 0..<c.loweredTypeDecls.len:
      programs.publish(c.loweredTypeDecls[i].sym, move c.loweredTypeDecls[i].decl)
    c.coroTypes.add pass.dest # concat coroTypes and other statements
    c.coroTypes.addParRi() # close the root; its source ParRi may be elided
  swap c.coroTypes, pass.dest
  pass.nextTemp = c.nextTemp
  c.typeCache.closeScope()

when isMainModule:
  const
    inp = """ (stmts
 (proc :pa.0.slaldpees1 . . .
  (params
   (param :inp.0 . . string.0.sysvq0asl .)) .
  (pragmas
   (passive)) .
  (stmts
   (if
    (elif
     (true)
     (stmts
      (stmts
       (stmts
        (cmd ignore))
       (cmd ignore)))))))
 (cmd pa.0.slaldpees1 "abcdef")

 (proc :other.0.slaldpees1 . . .
  (params
   (param :inp.0 . . string.0.sysvq0asl .)) .
  (pragmas) .
  (stmts)
  )

 )"""
  var buf = parseFromBuffer(inp, "slaldpees1")
  # A standalone debug driver: no target, so the host's width is stated.
  var pass = Pass(n: beginRead(buf), dest: createTokenBuf(10),
                  moduleSuffix: "slaldpees1", bits: sizeof(int)*8)
  transformToCps(pass, createLiftingCtx("slaldpees1", sizeof(int)*8))
