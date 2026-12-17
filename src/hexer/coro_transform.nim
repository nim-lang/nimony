#
#
#           Hexer Compiler
#        (c) Copyright 2025 Andreas Rumpf
#
#    See the file "license.txt", included in this
#    distribution, for details about the copyright.
#

##[
Shared coroutine state-machine transform.

This module contains the body-walking dispatcher, state-machine
generators, frame-type generator, wrapper-proc generator, and for-loop
trampoline for coroutine-shaped routines. Both flavours of coroutines
share it:

  - `.passive` procs / `.passive` iters (driven from `complete`,
    factory-allocated frame, owned by the trampoline).
  - `.closure` iters (Nim-compatible resumable iter values, with a frame
    the wrapper allocates for a direct call and an iter value owns
    otherwise).

Both run after the destroyer, in `cps`: the body has its destructors in place
and owns its locals. An abandoned iterator is resumed so that it returns from
its `yield` (`desugar`'s cancellation check) and destroys them on the way.

The flavour-specific bits — recognising a `.passive` call, emitting the
call itself, lowering `delay`/`delay0`/`suspend`, the
proctype-to-wrapper-signature rewrite, the top-level coroutine
entrypoint — live behind a `Hooks` proc-field record on `Context`.
The consumer, cps.nim, installs its hooks before invoking `tr`.

Default hook implementations behave as "no `.passive` in scope". A
consumer can install only the hooks it actually needs; defaults answer
"no" / "pass through" for the rest.
]##

import std / [assertions, sets, tables, hashes, syncio]
when defined(nimony):
  {.feature: "lenientnils".}
include ".." / lib / nifprelude
include ".." / lib / compat2
import ".." / lib / symparser
import ".." / nimony / [nimony_model, decls, programs, typenav, sizeof, expreval, xints, builtintypes, langmodes, renderer, reporters, typeprops]
import ".." / finalir / finalir_model
import passes, defaultvalues, constparams, duplifier, closuretypes, lifter
export closuretypes  # the lowered-closure shape, shared with the passes below
include ".." / nimony / nif_annotations

## Note: `ContinuationName` lives in `builtintypes` (re-imported via the
## `nimony / [..., builtintypes, ...]` line above); we don't redefine it
## here.

const
  ContinuationProcName* = "ContinuationProc.0." & SystemModuleSuffix
  RootObjName* = "CoroutineBase.0." & SystemModuleSuffix
    ## Misleadingly named: this is `CoroutineBase`, used for
    ## `(ptr CoroutineBase)` throughout the coroutine internals. Kept
    ## for source compatibility — the iter-value env slot uses
    ## `BareRootObjName` (real RootObj) instead.
  # `BareRootObjName` (the real `RootObj`, the iter-value tuple's env slot),
  # `ClosureEnvParamName` and `addClosureEnvParam` (the env param appended to a
  # lowered closure signature, distinct from the coroutine's `this.0` env
  # below) live in `closuretypes`, which sits below `lifter` so every pass that
  # must emit the identical env slot can reach it. Re-exported above.
  EnvParamName* = "`this.0"
    ## The coroutine's env param. Lives here — like `RootObjName` and the
    ## wrapper-signature shape — so lambdalifting's pass-2 lowering stays in
    ## lock-step with it off one definition.
  FnFieldName* = "fn.0"
  EnvFieldName* = "env.0"
  CallerFieldName* = "caller.0"
  CalleeFieldName* = "callee.0"
  ResultFieldName* = "`result.0"
  AllocFrameProcName* = "allocFrame.0." & SystemModuleSuffix
  ClosureIterBaseName* = "ClosureIterBase.0." & SystemModuleSuffix
    ## The base of a `.closure` iter's frame: its `=destroy` closes an iter
    ## that an iterator value abandoned.
  IterCapturedEnvName* = "iterCapturedEnv.0." & SystemModuleSuffix
    ## Lambdalifting's placeholder for the frame's capture slot, see
    ## `trIterCapturedEnv`.
  IterStopName = "iterStop.0." & SystemModuleSuffix
  DeallocFrameProcName* = "deallocFrame.0." & SystemModuleSuffix

type
  EnvField* = object
    objType*: SymId
    field*: SymId
    typeAsSym*: SymId
    pragmas*, typ*: Cursor
    def*: int
    use*: int

  RoutineKind* = enum
    IsNormal, IsIterator, IsPassive

  ProcContext* = object
    localToEnv*: OrderedTable[SymId, EnvField]
    constrFields*: HashSet[SymId]
      ## The frame fields the frame constructor already mentions, filled
      ## in by `patchParamList`. `completeFrameConstr` defaults every
      ## *other* field of the frame type against this set, which is what
      ## keeps the constructor total.
    cf*: TokenBuf
    resultSym*: SymId
    counter*: int
    labelCounter*: int = 1
    loopHeads*: seq[int]
      ## One entry per enclosing loop, innermost last: the state label of a
      ## SUSPENDING loop, or `KeptLoop` for one that stays a single
      ## `(loop ...)` construct. A Final IR `(continue .)` is the back-edge of
      ## the INNERMOST loop only, so it lowers against the top of this stack:
      ## a `jmp` to that state label, or — for a kept loop — the marker copied
      ## through untouched, because `coroTr` is what translates that one. A
      ## kept loop has to push too: without an entry of its own its back-edge
      ## would lower against the enclosing suspending loop and turn the inner
      ## loop into a single iteration per outer round.
    resultIsTuple*: bool
      ## The result slot is a `(ErrorCode, T)`, i.e. this was a `.raises`
      ## routine that returns a value and the `eraiser` gave its signature
      ## the success tuple. The code lives at index 0. A `void` raising
      ## coroutine's slot is a bare `ErrorCode` and is written whole.
    resultSlotType*: TokenBuf
      ## The return type `patchParamList` built the result param from. Needed
      ## again by `generateCoroutineType` for a routine that does have a result slot
      ## but no `result` local to lift into it — which is what a `void`
      ## `.raises` routine is once its signature returns an `ErrorCode`.
    kind*: RoutineKind
    isClosureIter*: bool
      ## True for `.closure` iters specifically. Drives the resume-slot
      ## writeback at yield sites and the two-branch wrapper body.
      ## `.passive` iters use the factory model and don't set this.
    capturedEnvField*: SymId
      ## Set for a `.closure` iter whose body captures locals of the
      ## enclosing proc: the coro frame grows one extra field holding the
      ## erased `(ref RootObj)` pointer to that proc's lambdalifting
      ## environment. Whoever creates the frame (lambdalifting, at the
      ## point where the iter value is built) fills it in; every
      ## `(envp EnvType field)` in the body reads the capture back
      ## through it. `SymId(0)` = this iter captures nothing.

  TrHook* = proc (c: var Context; dest: var TokenBuf; n: var Cursor) {.nimcall.}
  TrPassiveCallHook* = proc (c: var Context; dest: var TokenBuf; n: var Cursor; target: Cursor) {.nimcall.}
  SymPredHook* = proc (c: var Context; s: SymId): bool {.nimcall.}
  CursorPredHook* = proc (c: var Context; n: Cursor): bool {.nimcall.}

  Hooks* = object
    ## Flavour-specific call-backs. Installed by the consumer before
    ## any shared transform proc runs.
    isPassiveProc*: SymPredHook
                               ## True if `s` denotes a routine with
                               ## `{.passive.}` (used by `tr`'s
                               ## Symbol path to rewrite the sym to
                               ## its `init.` wrapper).
    isPassiveCall*: CursorPredHook
                               ## True if `n` is a call whose target
                               ## has `{.passive.}` (i.e. a
                               ## suspension point).
    trPassiveCall*: TrPassiveCallHook
                               ## Emit a `.passive` call.  `target`
                               ## is the lvalue receiving the call's
                               ## result, or `default(Cursor)` for a
                               ## void call.
    trDelay*: TrHook           ## handles `(delay …)`
    trDelay0*: TrHook          ## handles `(delay0)`
    trSuspend*: TrHook         ## handles `(suspend)`
    trProctype*: TrHook        ## handles ProctypeT / ItertypeT bodies
    trCoroutine*: TrHook       ## handles ProcS/FuncS/MethodS/
                               ## ConverterS/IteratorS — decides
                               ## whether the routine is a coroutine
                               ## and emits the state machine if so.

  Context* = object
    counter*: int
    ptrSize*: int
      ## Target pointer size in bytes. Needed to give `int`/`uint`/`float`
      ## a concrete width when a default value for one is synthesized.
    nextTemp*: int
      ## Continues the outer pipeline's xelim temp counter through the
      ## nested per-coroutine Final-IR runs (treIteratorBody) — restarting at
      ## 0 re-mints `x.N SymIds that collide with still-live outer temps.
    typeCache*: TypeCache
    sizeofCache*: SizeofCache
      ## Memoizes the type sizes `nextArgRole` asks about while `trGoto`
      ## decides which actuals have to arrive as an address.
    thisModuleSuffix*: string
    procStack*: seq[SymId]
    currentProc*: ProcContext
    continuationProcImpl*: Cursor
    shouldPublish*: seq[tuple[sym: SymId, start: int]]
    loweredTypeDecls*: seq[tuple[sym: SymId, decl: TokenBuf]]
      ## Type declarations whose `.passive` proctypes `coroTr` rewrote to the
      ## wrapper form. Published only once the whole module is translated:
      ## while it runs, every type this pass asks typenav about has to be
      ## nimsem's, and a field's type is read from its object's declaration.
    lifter*: ref LiftingCtx
      ## Looks up the `=dup` and `=destroy` of the parameters a frame copies or
      ## re-delivers (`paramOwner`). The destroyer requested them, so nothing is
      ## lifted here: the pipeline asserts that cps lifted none.
    coroTypes*: TokenBuf
    hooks*: Hooks
    awaitingSuspendPark*: bool
      ## Set by `(delay0)`; consumed by the following `(suspend)` to
      ## decide between real parking and a synchronous state transition.

proc generateContinuationProcImpl*(): Cursor =
  ## Load the `ContinuationProc` typedef body from system, returned as
  ## a Cursor pointing at the proctype literal. Cps and lambdalifting
  ## both feed this into `Context.continuationProcImpl`; the value is
  ## used by `contNextState` / `stashResumeFn` / wrapper emission as
  ## the cast target for state-proc symbols.
  let symId = pool.symId(ContinuationProcName)
  let impl = programs.tryLoadSym(symId)
  if impl.status == LacksNothing:
    let t = asTypeDecl(impl.decl)
    if t.kind == TypeY:
      return t.body
  return default(Cursor)

proc coroTr*(c: var Context; dest: var TokenBuf; n: var Cursor)
  {.ensuresNif: addedAny(dest).}
proc coroTrSons*(c: var Context; dest: var TokenBuf; n: var Cursor)
  ## `coroTr` / `coroTrSons` (rather than the unqualified `tr` / `trSons`)
  ## so they don't overload-collide with the `tr` / `trSons` that
  ## `lambdalifting` and other consumers naturally name their local
  ## body walkers.

# ---------------------------------------------------------------------
# Naming helpers
# ---------------------------------------------------------------------

proc coroHelperName*(routineSym: SymId; tag, fallbackSuffix: string): SymId =
  ## Mint the name of a coroutine helper (`coro` frame type, `init` wrapper,
  ## `s<state>` state proc) derived from `routineSym`.
  ##
  ## The suffix is the DEFINING module's, never the transforming module's:
  ## the helpers are generated once, by the module that declares the routine,
  ## so a caller in another module has to arrive at the same name for the two
  ## to link up. `fallbackSuffix` covers a bare symbol (no module segment),
  ## which is what a symbol this pass minted itself looks like.
  ##
  ## `symWithoutModule` — not `symVersionedBasename` — because it
  ## preserves an intermediate `I<hash>` segment: two instantiations of one
  ## generic (`gen.12.Iaaaa.mod`, `gen.12.Ibbbb.mod`) would otherwise share
  ## the stem `gen.12` and collide on every helper name.
  ##
  ## The `init` wrapper is the routine's address — what a proc value, a vtable
  ## slot or a caller names — so for an instantiation it carries the
  ## routine's key: every module that has the instance names the same
  ## wrapper and DCE merges the copies, as it merges the routine itself.
  let owning = pool.symModule(routineSym)
  let module = if owning.len > 0: owning else: fallbackSuffix
  if tag == "init" and pool.symIsInstantiation(routineSym):
    let s = pool.sym(routineSym)
    result = pool.symId(pool.strings[s.name] & "`" & tag, s.disamb, module,
                        pool.strings[s.dedup])
  else:
    result = pool.symId(
      derivedName(pool.symWithoutModule(routineSym), tag) & "." & module)

proc coroTypeForProc*(c: Context; procId: SymId): SymId =
  coroHelperName(procId, "coro", c.thisModuleSuffix)

proc coroWrapperProc*(c: Context; procId: SymId): SymId =
  coroHelperName(procId, "init", c.thisModuleSuffix)

proc stateToProcName*(c: Context; sym: SymId; state: int): SymId =
  coroHelperName(sym, "s" & $state, c.thisModuleSuffix)

proc localToFieldname*(c: var Context; local: SymId): SymId =
  var name = pool.symBasename(local)
  name.add "`f."
  name.add $c.counter
  inc c.counter
  name.add "."
  name.add c.thisModuleSuffix
  result = pool.symId(name)

proc coroWrapperForExternIter*(iterSym: SymId): SymId =
  ## Context-free spelling of `coroWrapperProc` for lambdalifting, which
  ## holds its own `Context` type and so cannot pass ours. Same name, same
  ## rule — the iterator's own module suffix.
  coroHelperName(iterSym, "init", "")

proc coroTypeForExternIter*(iterSym: SymId): SymId =
  ## Context-free spelling of `coroTypeForProc`; see above.
  coroHelperName(iterSym, "coro", "")

proc coroFrameInitForExternIter*(iterSym: SymId): SymId =
  ## The proc that lays out a new iterator value's frame (`generateFrameInit`),
  ## spelled for lambdalifting like `coroWrapperForExternIter`.
  coroHelperName(iterSym, "frame", "")

proc coroEnvFieldForIter*(iterSym: SymId): SymId =
  ## The frame field holding a capturing `.closure` iter's env pointer.
  ## Derived from the iter sym exactly like the frame type and the
  ## wrapper, so the frame-creation site (lambdalifting) and the
  ## frame-reading sites (the state machine, generated here) arrive at
  ## the same name without having to agree on an order.
  coroHelperName(iterSym, "cenv", "")

proc publishWrapperSignature*(routineSym: SymId; moduleSuffix: string) =
  ## Publish a placeholder signature for a coroutine's `init` wrapper so
  ## downstream passes (eraiser / duplifier / destroyer / constparams) can
  ## resolve its type via `tryLoadSym` even though no wrapper decl exists in
  ## this process. Hexer-generated symbols never enter a module's sem index,
  ## which is the one thing both callers are up against:
  ##
  ##  * lambdalifting expands a same-module `.closure` iter corofor into a
  ##    trampoline that names the wrapper before cps has emitted it;
  ##  * cps compiles a call to a foreign `.passive` proc, whose wrapper the
  ##    DEFINING module's hexer run emits — there is no later point in *this*
  ##    run at which it becomes loadable.
  ##
  ## `tryLoadSym` on the wrapper is the whole guard. A module-suffix test
  ## would be wrong in both directions: the foreign case is exactly the one
  ## that needs publishing, and the same-module case is already covered by
  ## the wrapper resolving once cps has emitted it.
  ##
  ## The shape mirrors what `generateCoroutineHelpers` emits: original params,
  ## then `(param result (ptr T))` if non-void, then
  ## `(param caller Continuation)`, return type `Continuation`, and the
  ## routine's own pragmas — copied, not synthesized, because a foreign
  ## wrapper's placeholder is never replaced by the real signature in this
  ## process and `constparams.trCall` reads `raises` off it to decide whether
  ## the call returns an `(ErrorCode, T)` tuple. Body is empty (`.`); for a
  ## same-module routine cps's `publishSignature` overwrites this entry.
  let wrapperSym = coroHelperName(routineSym, "init", moduleSuffix)
  if tryLoadSym(wrapperSym).status == LacksNothing:
    return  # already published: an earlier call, or cps's own emission

  let res = tryLoadSym(routineSym)
  if res.status != LacksNothing:
    return  # signature unrecoverable; let the downstream lookup fail loudly
  let fn = asRoutine(res.decl)
  let info = NoLineInfo

  var buf = createTokenBuf(40)
  # A method's wrapper is what its vtable slot holds (`vtables_backend`), so
  # it stays a `method`: that is how a call to it is recognized as dispatch.
  buf.addParLe (if res.decl.symKind == MethodY: MethodS else: ProcS), info
  buf.addSymDef wrapperSym, info
  buf.addDotToken() # exported
  buf.addDotToken() # pattern
  buf.addDotToken() # typevars
  buf.copyIntoKind ParamsU, info:
    var p = fn.params
    if p.kind != DotToken:
      p = sub(p) # peek walk, never left
      while p.hasMore:
        assert isParamLike(p.substructureKind)
        takeInto buf, p:
          buf.takeTree p # name
          buf.takeTree p # exported
          buf.takeTree p # pragmas
          buf.add loweredClosureType(p) # type, as `preLowerIter` has it
          skip p
          buf.takeTree p # default value
    # `fn` is the nimsem declaration, as every signature is; the mapping is
    # applied here as in `generateCoroutineHelpers`.
    let raises = hasPragma(fn.pragmas, RaisesP)
    var ret = fn.retType
    if raises or not isVoidType(ret):
      buf.copyIntoKind ParamU, info:
        buf.addSymDef pool.symId(ResultParamName), info
        buf.addDotToken() # export
        buf.addDotToken() # pragmas
        buf.copyIntoKind PtrT, info:
          var lowered = loweredClosureType(ret)
          addLengReturnType(buf, beginRead(lowered), fn.pragmas, info)
        buf.addDotToken() # default value
    buf.copyIntoKind ParamU, info:
      buf.addSymDef pool.symId(CallerParamName), info
      buf.addDotToken() # export
      buf.addDotToken() # pragmas
      buf.addSymUse pool.symId(ContinuationName), info
      buf.addDotToken() # default value
  buf.addSymUse pool.symId(ContinuationName), info
  addPragmasWithoutRaises(buf, fn.pragmas)
  buf.addDotToken() # effects
  buf.addDotToken() # body — empty, cps replaces with the real body
  buf.addParRi() # close proc
  programs.publish(wrapperSym, buf, SemcheckSignatures)


proc publishFrameInitSignature*(iterSym: SymId; moduleSuffix: string) =
  ## Publish a placeholder signature of `generateFrameInit`'s proc, as
  ## `publishWrapperSignature` does for the wrapper: lambdalifting names it
  ## where it builds an iterator value, before cps has laid the frame out.
  let sym = coroHelperName(iterSym, "frame", moduleSuffix)
  if tryLoadSym(sym).status == LacksNothing:
    return  # already published: an earlier call, or cps's own emission
  const info = NoLineInfo
  var buf = createTokenBuf(20)
  buf.copyIntoKind ProcS, info:
    buf.addSymDef sym, info
    buf.addDotToken() # exported
    buf.addDotToken() # pattern
    buf.addDotToken() # typevars
    buf.copyIntoKind ParamsU, info:
      buf.copyIntoKind ParamU, info:
        buf.addSymDef pool.symId(EnvParamName), info
        buf.addDotToken() # export
        buf.addDotToken() # pragmas
        buf.copyIntoKind PtrT, info:
          buf.addSymUse coroHelperName(iterSym, "coro", moduleSuffix), info
        buf.addDotToken() # default value
    buf.addDotToken() # return type
    buf.addDotToken() # pragmas
    buf.addDotToken() # effects
    buf.addDotToken() # body — cps emits the real one
  programs.publish(sym, buf, SemcheckSignatures)
# ---------------------------------------------------------------------
# Iter-value tuple-type emitters
#
# `.closure` iter values are lowered to `(tuple <wrapper-proctype>
# (ref RootObj))` — structurally identical to closure procs, so the
# lifter handles destroy/copy/sink hooks for iter values uniformly.
#
# Two entry points: one consumes an `(itertype …)` cursor in-place (used
# in type slots), the other re-builds the shape from an iterator sym's
# decl (used at iter-sym-as-value sites and iter-nil tupconstrs).
# Lambdalifting and cps both call these to keep the wrapper-signature
# shape in lock-step with `generateCoroutineHelpers`.
# ---------------------------------------------------------------------

proc emitIterTupleTypeFromSym*(dest: var TokenBuf; iterSym: SymId; info: NifLineInfo) =
  ## `emitIterTupleType` for an iterator sym's decl. Used at
  ## iter-sym-as-value and iter-nil sites where we don't have an itertype
  ## tree on hand.
  let res = tryLoadSym(iterSym)
  assert res.status == LacksNothing, "iter sym not loaded: " & pool.symString(iterSym)
  let fn = asRoutine(res.decl)
  emitIterTupleType(dest, fn.params, fn.retType, fn.pragmas, info)

proc isClosureIterSym*(s: SymId): bool =
  ## True for `.closure` iter decls only — those are the ones that lower
  ## to the iter-value tuple (Nim-compatible ref-based env). `.passive`
  ## iters stay as plain function pointers via cps's `trProctype`, so
  ## they don't go through the tupconstr emission in lambdalifting's
  ## tre Symbol path.
  let res = tryLoadSym(s)
  if res.status == LacksNothing and res.decl.symKind == IteratorY:
    let routine = asRoutine(res.decl)
    return hasPragma(routine.pragmas, ClosureP)
  return false

# ---------------------------------------------------------------------
# Predicates
# ---------------------------------------------------------------------

proc isProc*(c: var Context; s: SymId): bool =
  ## A routine that is not an iterator: every kind `trCoroutine` lowers
  ## to a state proc plus `init` wrapper.
  const Kinds = {ProcY, FuncY, ConverterY, MethodY}
  let res = tryLoadSym(s)
  if res.status == LacksNothing:
    result = res.decl.symKind in Kinds
  else:
    let info = getLocalInfo(c.typeCache, s)
    result = info.kind in Kinds

proc isClosureIter*(s: SymId): bool =
  ## True for any coroutine-shaped iter decl — `.closure` or `.passive`.
  ## `tr`'s Symbol path uses this to rewrite the iter sym (as it
  ## appears in value positions) to its wrapper sym.
  let res = tryLoadSym(s)
  if res.status == LacksNothing and res.decl.symKind == IteratorY:
    let routine = asRoutine(res.decl)
    return hasPragma(routine.pragmas, ClosureP) or
           hasPragma(routine.pragmas, PassiveP)
  return false

proc getNextState*(buf: TokenBuf; n: Cursor): int =
  var pos = cursorToPosition(buf, n)
  while pos < buf.len:
    # raw linear scan: only TagLit tokens carry a tagId (suffix/literal bits
    # alias it), and the head may carry a line-info suffix before its child
    if buf[pos].kind == TagLit and buf[pos].tagId == TagId(LabS):
      let operand = readonlyCursorAt(buf, pos + tokenWidth(readonlyCursorAt(buf, pos)))
      # Skip `xelim`'s structured merge labels: only the CPS state machine's
      # own integer-labelled `lab` names a state (`doc/final_ir.md`).
      if operand.kind == IntLit:
        return int(operand.intVal)
    inc pos
  return -1

proc coroTrSons*(c: var Context; dest: var TokenBuf; n: var Cursor) =
  copyInto dest, n:
    while n.hasMore:
      coroTr(c, dest, n)

# ---------------------------------------------------------------------
# IR emitters — operate on (ptr CoroutineBase) frames via `this.0`
# ---------------------------------------------------------------------

proc contNextState*(c: var Context; dest: var TokenBuf; state: int; info: NifLineInfo) =
  assert state >= 0
  if cursorIsNil(c.continuationProcImpl):
    bug "could not load system.ContinuationProc"
  dest.copyIntoKind OconstrX, info:
    dest.addSymUse pool.symId(ContinuationName), info
    dest.copyIntoKind KvU, info:
      dest.addSymUse pool.symId(FnFieldName), info
      dest.copyIntoKind CastX, info:
        dest.copyTree c.continuationProcImpl
        dest.addSymUse stateToProcName(c, c.procStack[^1], state), info
    dest.copyIntoKind KvU, info:
      dest.addSymUse pool.symId(EnvFieldName), info
      dest.copyIntoKind CastX, info:
        dest.copyIntoKind PtrT, info:
          dest.addSymUse pool.symId(RootObjName), info
        dest.addSymUse pool.symId(EnvParamName), info

proc baseDepth(c: Context): int =
  ## How far up the frame type `CoroutineBase` and its `caller`/`callee` are:
  ## a `.closure` iter's frame inherits it by way of `ClosureIterBase`.
  if c.currentProc.isClosureIter: 2 else: 1

proc stashResumeFn*(c: var Context; dest: var TokenBuf; state: int; info: NifLineInfo) =
  ## For `.closure` iters: emit
  ##   `this.caller.fn = cast[ContinuationProc](next_state)`
  ## so the wrapper, on a subsequent iter-value call, reads this slot
  ## to find where to resume; `iterStop` once it has finished (`state < 0`).
  ## `caller.env` doubles as the ownership marker:
  ##   - nil   → wrapper-allocated, frame deallocated at final state.
  ##   - !nil  → iter-value-owned, final state just returns (nil, nil);
  ##     the `ref` frees the frame when the last iter value goes.
  if not c.currentProc.isClosureIter: return
  if cursorIsNil(c.continuationProcImpl):
    bug "could not load system.ContinuationProc"
  dest.copyIntoKind AsgnS, info:
    dest.copyIntoKind DotX, info:
      dest.copyIntoKind DotX, info:
        dest.copyIntoKind DerefX, info:
          dest.addSymUse pool.symId(EnvParamName), info
        dest.addSymUse pool.symId(CallerFieldName), info
        dest.addIntLit c.baseDepth, info # CallerFieldName lives on the CoroutineBase super
      dest.addSymUse pool.symId(FnFieldName), info
      dest.addIntLit 0, info # FnFieldName is a direct field of Continuation
    if state < 0:
      dest.copyIntoKind CastX, info:
        dest.copyTree c.continuationProcImpl
        dest.addSymUse pool.symId(IterStopName), info
    else:
      dest.copyIntoKind CastX, info:
        dest.copyTree c.continuationProcImpl
        dest.addSymUse stateToProcName(c, c.procStack[^1], state), info

proc emitAllocFrame*(c: var Context; dest: var TokenBuf; calleeSym: SymId; info: NifLineInfo) =
  ## Emit: cast[ptr CalleeCoroutine](allocFrame(sizeof(CalleeCoroutine)))
  dest.copyIntoKind CastX, info:
    dest.copyIntoKind PtrT, info:
      dest.addSymUse coroTypeForProc(c, calleeSym), info
    dest.copyIntoKind CallX, info:
      dest.addSymUse pool.symId(AllocFrameProcName), info
      dest.copyIntoKind SizeofX, info:
        dest.addSymUse coroTypeForProc(c, calleeSym), info

proc emitDeallocFrame*(c: var Context; dest: var TokenBuf; info: NifLineInfo) =
  ## Emit: deallocFrame(cast[ptr CoroutineBase](this))
  dest.copyIntoKind CallS, info:
    dest.addSymUse pool.symId(DeallocFrameProcName), info
    dest.copyIntoKind CastX, info:
      dest.copyIntoKind PtrT, info:
        dest.addSymUse pool.symId(RootObjName), info
      dest.addSymUse pool.symId(EnvParamName), info

proc emitStopContinuation*(dest: var TokenBuf; info: NifLineInfo) =
  ## Emit `Continuation(fn: nil, env: nil)` — the sentinel "no caller"
  ## continuation passed to closure-iterator init wrappers.
  dest.copyIntoKind OconstrX, info:
    dest.addSymUse pool.symId(ContinuationName), info
    dest.copyIntoKind KvU, info:
      dest.addSymUse pool.symId(FnFieldName), info
      dest.addParPair NilX, info
    dest.copyIntoKind KvU, info:
      dest.addSymUse pool.symId(EnvFieldName), info
      dest.addParPair NilX, info

proc emitFinalReturn*(c: var Context; dest: var TokenBuf; info: NifLineInfo) =
  ## Emit the terminating return for a coroutine state machine.
  ##
  ## `.passive` procs / `.passive` iters: save `this.caller`,
  ## deallocFrame, return the saved caller — control flows back to the
  ## passive caller's continuation.
  ##
  ## `.closure` iters: `caller.fn` is the *resume slot* (overwritten at
  ## every yield), so we cannot read it back for the final return — it
  ## points at the last-yielded state proc, not at Stop. Instead emit a
  ## literal `Continuation(fn: nil, env: nil)` directly, after setting the
  ## resume slot to `iterStop`: finished. `caller.env` is the ownership
  ## marker:
  ##   - `caller.env == nil`  → wrapper-allocated frame; deallocFrame
  ##     here.
  ##   - `caller.env != nil`  → iter-value-owned; the `ref` frees it when
  ##     the last iter value goes, so we just return Stop.
  ## Either way the body has destroyed its locals by now.
  if c.currentProc.isClosureIter:
    let envSym = pool.symId(EnvParamName)
    let callerFld = pool.symId(CallerFieldName)
    let envFld = pool.symId(EnvFieldName)
    # Finished: the resume slot gets `iterStop`, so resuming the iter again
    # ends at once and `closeClosureIter` has nothing left to do.
    stashResumeFn(c, dest, -1, info)
    # if (*this).caller.env == nil: deallocFrame
    dest.copyIntoKind IteV, info:
      dest.copyIntoKind EqX, info:
        dest.addParPair PointerT, info
        dest.copyIntoKind DotX, info:
          dest.copyIntoKind DotX, info:
            dest.copyIntoKind DerefX, info:
              dest.addSymUse envSym, info
            dest.addSymUse callerFld, info
            dest.addIntLit c.baseDepth, info # CallerFieldName lives on the super
          dest.addSymUse envFld, info
          dest.addIntLit 0, info # EnvFieldName is direct field of Continuation
        dest.addParPair NilX, info
      dest.copyIntoKind StmtsS, info:
        # The body destroyed its locals on its way here, the frame holds
        # nothing more.
        emitDeallocFrame(c, dest, info)
      dest.addDotToken()
    dest.copyIntoKind RetS, info:
      emitStopContinuation(dest, info)
    return
  let tmpVar = pool.symId("`tmpCaller." & $c.currentProc.counter)
  inc c.currentProc.counter
  dest.copyIntoKind VarS, info:
    dest.addSymDef tmpVar, info
    dest.addDotToken() # exported
    dest.addDotToken() # pragmas
    dest.addSymUse pool.symId(ContinuationName), info
    dest.copyIntoKind DotX, info:
      dest.copyIntoKind DerefX, info:
        dest.addSymUse pool.symId(EnvParamName), info
      dest.addSymUse pool.symId(CallerFieldName), info
      dest.addIntLit 1, info # field is in superclass
  emitDeallocFrame(c, dest, info)
  dest.copyIntoKind RetS, info:
    dest.addSymUse tmpVar, info

proc emitStackFrameTag*(c: var Context; dest: var TokenBuf; coroVar: SymId; info: NifLineInfo) =
  ## Emit: coroVar.callee = nil
  ## Marks the frame as stack-allocated so deallocFrame is a nop.
  dest.copyIntoKind AsgnS, info:
    dest.copyIntoKind DotX, info:
      dest.addSymUse coroVar, info
      dest.addSymUse pool.symId(CalleeFieldName), info
      dest.addIntLit 1, info # field is in superclass
    dest.addParPair NilX, info

proc emitItEnv(dest: var TokenBuf; info: NifLineInfo;
               itSym, envFieldSym: SymId) =
  dest.copyIntoKind DotX, info:
    dest.addSymUse itSym, info
    dest.addSymUse envFieldSym, info
    dest.addIntLit 0, info # direct field of Continuation

proc emitWhileBegin*(dest: var TokenBuf; info: NifLineInfo;
                     itSym, myEnvSym, exitLab: SymId) =
  ## Open half of the corofor trampoline (shared by cps's `.passive`
  ## and lambdalifting's `.closure` expansions). Emits, in the Final IR:
  ##
  ##   let myEnv = it.env
  ##   try:
  ##     loop:
  ##       it = advance(it)
  ##       ite stopping(it): jmp exitLab
  ##       ite it.env == myEnv:
  ##         <body-stmts goes here — emit between begin and end>
  ##       continue
  ##     lab exitLab
  ##
  ## The caller follows with body emission, then `emitWhileEnd` with the same
  ## `exitLab`.
  let envFieldSym = pool.symId(EnvFieldName)
  let advanceSym = pool.symId("advance.0." & SystemModuleSuffix)
  let stoppingSym = pool.symId("stopping.0." & SystemModuleSuffix)

  dest.copyIntoKind LetS, info:
    dest.addSymDef myEnvSym, info
    dest.addDotToken() # exported
    dest.addDotToken() # pragmas
    dest.copyIntoKind PtrT, info:
      dest.addSymUse pool.symId(RootObjName), info
    emitItEnv(dest, info, itSym, envFieldSym)

  dest.addParLe TryS, info
  dest.addParLe ScopeS, info   # try body
  dest.addParLe LoopV, info
  dest.addParLe ScopeS, info   # loop body
  dest.copyIntoKind AsgnS, info:
    dest.addSymUse itSym, info
    dest.copyIntoKind CallS, info:
      dest.addSymUse advanceSym, info
      dest.addSymUse itSym, info
  dest.copyIntoKind IteV, info:
    dest.copyIntoKind CallS, info:
      dest.addSymUse stoppingSym, info
      dest.addSymUse itSym, info
    dest.copyIntoKind StmtsS, info:
      dest.copyIntoKind JmpS, info:
        dest.addSymUse exitLab, info
    dest.addDotToken()
  dest.addParLe IteV, info
  dest.copyIntoKind EqX, info:
    dest.addParPair PointerT, info
    emitItEnv(dest, info, itSym, envFieldSym)
    dest.addSymUse myEnvSym, info
  dest.addParLe StmtsS, info     # body-stmts open

proc emitWhileEnd*(dest: var TokenBuf; info: NifLineInfo; itSym, exitLab: SymId) =
  ## Close half of the corofor trampoline. Balances `emitWhileBegin`'s
  ## opens and emits `finally: finalizeCoroutine(addr it)`.
  let finalizeSym = pool.symId("finalizeCoroutine.0." & SystemModuleSuffix)
  dest.addParRi()  # close body StmtsS
  dest.addDotToken() # no else
  dest.addParRi()  # close IteV
  dest.copyIntoKind ContinueV, info:
    dest.addDotToken()
  dest.addParRi()  # close loop-body ScopeS
  dest.addParRi()  # close LoopV
  dest.copyIntoKind LabS, info:
    dest.addSymDef exitLab, info
  dest.addParRi()  # close try-body ScopeS
  dest.copyIntoKind FinU, info:
    dest.copyIntoKind StmtsS, info:
      dest.copyIntoKind CallS, info:
        dest.addSymUse finalizeSym, info
        dest.copyIntoKind HaddrX, info:
          dest.addSymUse itSym, info
  dest.addParRi()  # close try

# ---------------------------------------------------------------------
# trCoroFor — expand a `(corofor ...)` into the trampoline
# ---------------------------------------------------------------------

proc sysCall(name: string): SymId = pool.symId(name & ".0." & SystemModuleSuffix)

proc emitCellAddr(c: var Context; dest: var TokenBuf; cell: SymId; info: NifLineInfo) =
  ## `addr cell` — through `coroTr`, which turns a lifted local into its frame
  ## field.
  var b = createTokenBuf(1)
  b.addSymUse cell, info
  var r = beginRead(b)
  dest.copyIntoKind AddrX, info:
    coroTr(c, dest, r)

proc emitIterInit(c: var Context; dest: var TokenBuf; n: var Cursor): SymId =
  ## `n` is the corofor's `(call iter-or-value args... (haddr forLoopVar)
  ## (haddr cell))`. Emits `attach(addr cell, iter.init(args...,
  ## addr forLoopVar, StopContinuation))`: the init hands back the iterator's
  ## first step, and `attach` makes the loop's `system.Join` that frame's
  ## `caller`. Returns the cell.
  assert n.exprKind in CallKinds, "corofor: expected iter call as first child"
  let info = n.info
  let callStart = n
  n = sub(n)
  # The branch we take here is the only reliable signal for whether
  # the arg list has an upstream env-arg (case 3, non-Symbol target).
  # Probing the last arg for TupatX is unsound: a regular `(tupat
  # someTuple 0)` arg would falsely match.
  var targetBuf = createTokenBuf(4)
  var upstreamEnvArg = false
  if n.kind == Symbol and isClosureIter(n.symId):
    # Direct `.passive` iter decl call — route through the iter's init wrapper.
    # A foreign iter's wrapper exists only in its own module's hexer run.
    publishWrapperSignature(n.symId, c.thisModuleSuffix)
    targetBuf.addSymUse coroWrapperProc(c, n.symId), n.info
    inc n
  elif n.kind == Symbol:
    # Iter-value local: a `.passive` iter value is a bare function pointer
    # to the wrapper (no env tuple — see cps's `trProctype`), so call it
    # directly. The wrapper always allocates a fresh frame.
    targetBuf.addSymUse n.symId, n.info
    inc n
  else:
    upstreamEnvArg = true
    targetBuf.takeTree n

  # Structural invariant from the corofor producers: the trailing args are
  # `(haddr forLoopVar)` (iterinliner) and `(haddr cell)` (lambdalifting's
  # `trPassiveCoroFor`), optionally preceded by an env-arg when the target
  # was pre-extracted. Don't probe `HaddrX` — a regular iter arg of `addr`
  # shape would falsely match.
  let argsStart = n
  var loopVarArg = default(Cursor)
  var cellArg = default(Cursor)
  var argCount = 0
  while n.hasMore:
    loopVarArg = cellArg
    cellArg = n
    skip n
    inc argCount
  n = callStart; skip n # close iter call
  let trailingCount = if upstreamEnvArg: 3 else: 2
  assert argCount >= trailingCount, "corofor: iter call missing args"
  let realArgCount = argCount - trailingCount
  result = cellArg.childCursor.symId

  dest.copyIntoKind CallS, info:
    dest.addSymUse sysCall("attach"), info
    coroTr(c, dest, cellArg)
    dest.copyIntoKind CallS, info:
      dest.add targetBuf
      var w = argsStart
      for i in 0 ..< realArgCount:
        coroTr(c, dest, w)
      coroTr(c, dest, loopVarArg)
      emitStopContinuation(dest, info)

proc emitRegularFor(c: var Context; dest: var TokenBuf; n: var Cursor;
                    info: NifLineInfo) =
  let cell = emitIterInit(c, dest, n)
  let exitLab = pool.symId("`coroExit." & $c.currentProc.counter)
  inc c.currentProc.counter
  dest.addParLe LoopV, info
  dest.addParLe ScopeS, info   # loop body
  dest.copyIntoKind IteV, info:
    dest.copyIntoKind NotX, info:
      dest.copyIntoKind CallS, info:
        dest.addSymUse sysCall("iterNext"), info
        emitCellAddr c, dest, cell, info
    dest.copyIntoKind StmtsS, info:
      dest.copyIntoKind JmpS, info:
        dest.addSymUse exitLab, info
    dest.addDotToken()
  while n.hasMore:
    coroTr(c, dest, n)
  dest.copyIntoKind ContinueV, info:
    dest.addDotToken()
  dest.addParRi()  # close loop body
  dest.addParRi()  # close LoopV
  dest.copyIntoKind LabS, info:
    dest.addSymDef exitLab, info

proc trCoroFor*(c: var Context; dest: var TokenBuf; n: var Cursor) =
  ## A `for` loop over a `.passive` iterator. Its `system.Join` cell is a local
  ## declared by lambdalifting (`trPassiveCoroFor`), so the destroyer has
  ## already put `Join`'s `=destroy` — which closes an iterator the loop
  ## leaves early — on every way out of its scope.
  ##
  ## In a regular routine, `(corofor (call iter args... (haddr forLoopVar)
  ## (haddr cell)) BODY)` becomes
  ##
  ##   attach(addr cell, iter.init(args..., addr forLoopVar,
  ##                               StopContinuation))
  ##   loop:
  ##     if not iterNext(addr cell): jmp exit   # runs a step to completion
  ##     BODY
  ##   lab exit
  ##
  ## In a `.passive` routine the loop has already been laid out by `trGoto`
  ## (`lowerPassiveFor`), which leaves `(corofor CALL .)` behind for the init
  ## alone.
  let info = n.info
  n.into: # skip (corofor
    var probe = n
    skip probe
    if probe.kind == DotToken:
      # the `lowerPassiveFor` marker: the loop is laid out already
      discard emitIterInit(c, dest, n)
      inc n # the dot
    else:
      emitRegularFor c, dest, n, info

# ---------------------------------------------------------------------
# Shared call / asgn / local dispatchers — route to .passive hooks
# when the call/asgn rhs is a passive call.
# ---------------------------------------------------------------------

proc trIterCancelled(c: var Context; dest: var TokenBuf; n: var Cursor) =
  ## `desugar`'s check after a `.passive` iterator's `yield` asks about the
  ## frame, which exists only from here on.
  let info = n.info
  copyIntoKind dest, CallX, info:
    dest.addSymUse n.childCursor.symId, info
    dest.copyIntoKind CastX, info:
      dest.copyIntoKind PtrT, info:
        dest.addSymUse pool.symId(RootObjName), info
      dest.addSymUse pool.symId(EnvParamName), info
  skip n, SkipFull # the argument-less call, replaced

proc trIterCapturedEnv(c: var Context; dest: var TokenBuf; n: var Cursor) =
  ## Lambdalifting's placeholder for the address of a capturing `.closure`
  ## iter's capture slot: the frame is laid out from here on.
  let info = n.info
  dest.copyIntoKind HaddrX, info:
    dest.copyIntoKind DotX, info:
      dest.copyIntoKind DerefX, info:
        dest.addSymUse pool.symId(EnvParamName), info
      dest.addSymUse c.currentProc.capturedEnvField, info
      dest.addIntLit 0, info
  skip n, SkipFull # the argument-less call, replaced

proc trCall*(c: var Context; dest: var TokenBuf; n: var Cursor) =
  let fn = n.childCursor
  if fn.kind == Symbol and
      fn.symId in [sysCall("iterCancelled"), sysCall("closureIterCancelled")]:
    trIterCancelled c, dest, n
    return
  if fn.kind == Symbol and fn.symId == pool.symId(IterCapturedEnvName):
    trIterCapturedEnv c, dest, n
    return
  let typ = c.typeCache.getType(fn, {SkipAliases})
  if procHasPragma(typ, PassiveP):
    var retType = getType(c.typeCache, n)
    # `retType` is the Nimony answer. A `.raises` callee hands back an
    # `ErrorCode` beside it — or instead of it — so the temp receiving the call
    # has to be the Leng type, and a callee that returns nothing still has one.
    # See `builtintypes.addLengReturnType`.
    let raises = procHasPragma(typ, RaisesP)
    let hasResult = raises or not isVoidType(retType)
    if hasResult:
      let info = n.info
      dest.copyIntoKind ExprX, info:
        let tmpVar = pool.symId("`tmpCpsResult." & $c.currentProc.counter)
        inc c.currentProc.counter
        var target = createTokenBuf(1)
        target.addSymUse tmpVar, info
        dest.copyIntoKind VarS, info:
          dest.addSymDef tmpVar, info
          dest.addDotToken() # exported
          dest.addDotToken() # pragmas
          if raises:
            # spelled out rather than `addLengReturnType`, because the value
            # half still has to go through `coroTr`'s proctype rewriting
            if isVoidType(retType):
              dest.addSymUse pool.symId(ErrorCodeName), info
            else:
              dest.copyIntoKind TupleT, info:
                dest.addSymUse pool.symId(ErrorCodeName), info
                coroTr c, dest, retType
          else:
            coroTr c, dest, retType # type
          dest.addDotToken()
        c.hooks.trPassiveCall(c, dest, n, beginRead target)
        dest.addSymUse tmpVar, info
    else:
      c.hooks.trPassiveCall(c, dest, n, default(Cursor))
  else:
    coroTrSons(c, dest, n)

proc trLocalValue*(c: var Context; dest: var TokenBuf; n: var Cursor; lhs: Cursor) =
  if c.hooks.isPassiveCall(c, n):
    c.hooks.trPassiveCall(c, dest, n, lhs)
  else:
    dest.copyIntoKind AsgnS, n.info:
      dest.copyTree lhs
      coroTr c, dest, n

proc trAsgn*(c: var Context; dest: var TokenBuf; n: var Cursor) =
  var rhs = n.childCursor
  skip rhs
  if c.hooks.isPassiveCall(c, rhs):
    var lhsTransformed = createTokenBuf(6)
    n.into:
      coroTr c, lhsTransformed, n
      c.hooks.trPassiveCall(c, dest, n, beginRead lhsTransformed)
  else:
    copyInto dest, n:
      coroTr c, dest, n
      coroTr c, dest, n

proc trLocal*(c: var Context; dest: var TokenBuf; n: var Cursor) =
  let sym = n.childCursor.symId
  let kind = n.symKind
  let info = n.info

  let field = c.currentProc.localToEnv.getOrDefault(sym)
  if field.def != field.use:
    n.into:
      skip n, SkipName # name
      skip n, SkipExport # exported
      skip n, SkipPragmas # pragmas
      c.typeCache.registerLocal(sym, kind, n)
      skip n, SkipType # type
      if n.kind == DotToken:
        inc n
      else:
        var lhs = createTokenBuf(6)
        lhs.copyIntoKind DotX, info:
          lhs.copyIntoKind DerefX, info:
            lhs.addSymUse pool.symId(EnvParamName), info
          lhs.addSymUse field.field, info
        trLocalValue(c, dest, n, beginRead lhs)
  else:
    var pcall = false
    var callExpr = default(Cursor)
    copyInto dest, n:
      let target = n
      takeTree dest, n # name
      takeTree dest, n # export marker
      takeTree dest, n # pragmas
      c.typeCache.registerLocal(sym, kind, n)
      # Use trProctype hook for the type slot so inline itertypes /
      # passive proctypes get the wrapper-signature rewrite — same
      # coverage as the TypeS path. sem often inlines named iter types
      # into use-site type slots, so without this the let's type
      # disagrees with what `consume(g: MyIter)`-style param types
      # get.
      c.hooks.trProctype(c, dest, n) # type
      pcall = c.hooks.isPassiveCall(c, n)
      if pcall:
        callExpr = n
        dest.addDotToken()
        skip n
      else:
        coroTr(c, dest, n)
    if pcall:
      var symBuf = createTokenBuf(1)
      symBuf.addSymUse target.symId, info
      c.hooks.trPassiveCall(c, dest, callExpr, beginRead symBuf)

# ---------------------------------------------------------------------
# State-machine entries — body-level structural lowering of yield/return
# ---------------------------------------------------------------------

proc declareContinuationResult*(c: var Context; dest: var TokenBuf; info: NifLineInfo) =
  dest.copyIntoKind ResultS, info:
    dest.addSymDef pool.symId("result.0"), info
    dest.addDotToken() # exported
    dest.addDotToken() # pragmas
    dest.addSymUse pool.symId(ContinuationName), info
    dest.addDotToken() # default value

proc newLocalProc*(c: var Context; dest: var TokenBuf; state: int; sym: SymId) =
  c.awaitingSuspendPark = false
  const info = NoLineInfo
  let procBegin = dest.len
  dest.addParLe ProcS, info
  let name = stateToProcName(c, sym, state)
  dest.addSymDef name, info
  for i in 0..<3:
    dest.addDotToken() # exported, pattern, typevars
  dest.copyIntoKind ParamsU, info:
    dest.copyIntoKind ParamY, info:
      dest.addSymDef pool.symId(EnvParamName), info
      dest.addDotToken() # export
      dest.addDotToken() # pragmas
      dest.copyIntoKind PtrT, info:
        dest.addSymUse coroTypeForProc(c, sym), info
      dest.addDotToken() # default value

  dest.addSymUse pool.symId(ContinuationName), info
  dest.addDotToken() # pragmas
  dest.addDotToken() # effects

  publishSignature dest, name, procBegin

  dest.addParLe StmtsS, info # body
  declareContinuationResult c, dest, info
  when defined(cpsDebugStates):
    dest.copyIntoKind CmdS, info:
      dest.addSymUse pool.symId("write.0.syn1lfpjv"), info
      dest.addSymUse pool.symId("stdout.0.syn1lfpjv"), info
      dest.addStrLit pool.symVersionedBasename(sym) & ".s" & $state & "\n"

proc gotoNextState*(c: var Context; dest: var TokenBuf; state: int; info: NifLineInfo) =
  # generate: `return state(this)`
  dest.copyIntoKind RetS, info:
    dest.copyIntoKind CallS, info:
      dest.addSymUse stateToProcName(c, c.procStack[^1], state), info
      dest.addSymUse pool.symId(EnvParamName), info

proc emitResultSlot(c: var Context; dest: var TokenBuf; info: NifLineInfo) =
  ## `(*this).result[]` — the caller's storage for what this coroutine
  ## produces, which for a `.raises` coroutine is where its ErrorCode goes too.
  dest.copyIntoKind DerefX, info:
    dest.copyIntoKind DotX, info:
      dest.copyIntoKind DerefX, info:
        dest.addSymUse pool.symId(EnvParamName), info
      dest.addSymUse pool.symId(ResultFieldName), info

proc returnValue*(c: var Context; dest: var TokenBuf; n: var Cursor;
                  info: NifLineInfo; isRaise = false) =
  n.into: # yield/return/raise
    if n.kind == DotToken or (n.kind == Symbol and n.symId == c.currentProc.resultSym):
      inc n
    elif isVoidType(getType(c.typeCache, n)) and n.kind != Symbol:
      # void type for Symbol can happen for `raise` statements:
      coroTr c, dest, n
    elif isRaise and c.currentProc.resultIsTuple and n.exprKind != TupconstrX:
      # A bare code rather than the success tuple the `eraiser` builds at a
      # proc-exit raise. The value half of the slot keeps whatever it held,
      # exactly as an ordinary routine leaves it.
      dest.copyIntoKind AsgnS, info:
        dest.copyIntoKind TupatX, info:
          emitResultSlot(c, dest, info)
          dest.addIntLit 0, info
        coroTr c, dest, n
    else:
      dest.copyIntoKind AsgnS, info:
        emitResultSlot(c, dest, info)
        coroTr c, dest, n

proc trYield*(c: var Context; dest: var TokenBuf; n: var Cursor) =
  # yield ex
  # -->
  # this.res[] = ex
  # this.caller.fn = cast[ContinuationProc](nextState)  # .closure iters only
  # return Continuation(fn: stateToProcName(c, sym, nextState), env: this)
  #
  # The returned Continuation does not hand control to `this.caller` —
  # for `.closure` iters that slot is not a return target. State procs
  # are driven directly by the for-loop trampoline's `advance(it) =
  # it.fn(it.env)`; the returned `(nextState, this)` is what the next
  # `advance` invokes to resume. `this.caller.fn = nextState` is a
  # separate cache used only by the wrapper's reuse branch when the
  # iter value is called as `g()` outside the loop (see
  # `tclosure_iter_shared_state.nim`); `this.caller.env` is the
  # ownership marker read by `emitFinalReturn`.
  #
  # A `.passive` iter hands control to the loop instead: its `caller` is the
  # loop's `system.Join`, and `iterYield` leaves the resume point there.
  # Returning `(nextState, this)` made the loop tell a yield from any other
  # step by frame identity, and a passive call inside the iter returns into
  # that same frame without having yielded.
  let state = getNextState(c.currentProc.cf, n)
  assert state != -1
  let info = n.info
  returnValue(c, dest, n, info)
  if c.currentProc.isClosureIter:
    stashResumeFn(c, dest, state, info)
    dest.copyIntoKind RetS, info:
      contNextState(c, dest, state, info)
  else:
    dest.copyIntoKind RetS, info:
      dest.copyIntoKind CallS, info:
        dest.addSymUse pool.symId("iterYield.0." & SystemModuleSuffix), info
        dest.copyIntoKind DotX, info:
          dest.copyIntoKind DerefX, info:
            dest.addSymUse pool.symId(EnvParamName), info
          dest.addSymUse pool.symId(CallerFieldName), info
          dest.addIntLit 1, info # field is in superclass
        contNextState(c, dest, state, info)

proc trReturn*(c: var Context; dest: var TokenBuf; n: var Cursor) =
  # return/raise x -->
  # this.res[] = x
  # var tmpCaller = this.caller; deallocFrame(this); return tmpCaller
  #
  # A `raise` leaves as a return. A state proc's return type is the
  # `Continuation` the trampoline drives next, and it is not an error channel:
  # the code went into the result slot above, which is where the caller's
  # `(failed tmp)` reads it. Emitting the source's own tag here instead would
  # hand `(raise <Continuation>)` to a proc that does not raise.
  let isRaise = n.stmtKind == RaiseS
  let info = n.info
  returnValue(c, dest, n, info, isRaise)
  if c.currentProc.isClosureIter:
    # `.closure` iters: caller.fn holds the resume slot, not a return
    # target. Emit the same shape as emitFinalReturn.
    emitFinalReturn(c, dest, info)
    return
  let tmpVar = pool.symId("`tmpCaller." & $c.currentProc.counter)
  inc c.currentProc.counter
  dest.copyIntoKind VarS, info:
    dest.addSymDef tmpVar, info
    dest.addDotToken() # exported
    dest.addDotToken() # pragmas
    dest.addSymUse pool.symId(ContinuationName), info
    dest.copyIntoKind DotX, info:
      dest.copyIntoKind DerefX, info:
        dest.addSymUse pool.symId(EnvParamName), info
      dest.addSymUse pool.symId(CallerFieldName), info
      dest.addIntLit 1, info # field is in superclass
  emitDeallocFrame(c, dest, info)
  dest.copyIntoKind RetS, info:
    dest.addSymUse tmpVar, info

# ---------------------------------------------------------------------
# Lifetime + state analysis
# ---------------------------------------------------------------------

const
  AddressTaken = -1
    ## A `use` state no `def` can equal — `currentState` only ever comes from a
    ## non-negative `lab` literal — so a local marked with it always becomes a
    ## frame field.

proc markAddressTaken(c: var Context; n: Cursor) =
  ## A local whose address is taken has to live in the frame, not in whichever
  ## state proc happens to contain the `addr`. The pointer can be stored
  ## anywhere and read in a later state, i.e. after that proc returned, and the
  ## `def != use` rule below cannot see it: taking an address is not a use in a
  ## different state. It is also the rule the lifetime extension below rests
  ## on: the local it gives an escaping temporary is worth nothing unless the
  ## `(haddr)` next to it pins that local to the frame.
  ##
  ## Derefs are not followed: `addr p[]` is an address of what `p` points at,
  ## which is not `p`'s own storage and says nothing about where `p` must live.
  var n = n
  while true:
    case n.exprKind
    of DotX, TupatX, AtX, ArratX, AddrX, HaddrX:
      inc n
    of ConvKinds:
      inc n
      skip n # type part
    of BaseobjX:
      inc n
      skip n # type part
      skip n # skip intlit
    else:
      break
  if n.kind == Symbol:
    let known = c.currentProc.localToEnv.getOrDefault(n.symId, EnvField(def: -2))
    if known.def != -2:
      c.currentProc.localToEnv.getOrQuit(n.symId).use = AddressTaken

proc establishesBorrow(c: var Context; call: Cursor): bool =
  ## Is `call` a call to a routine marked `.establishesBorrow.`? Same
  ## question as `contracts_fir.establishesBorrow`.
  result = false
  var fn = call
  inc fn # the callee
  var fnType = skipProcTypeToParams(getType(c.typeCache, fn))
  if fnType.isParamsTag:
    skip fnType # params
    skip fnType # return type
    result = hasPragma(fnType, EstablishesBorrowP)

proc escapingLocalsImpl(c: var Context; n: var Cursor; currentState: var int) =
  ## Processes the single tree/token at `n`, advancing past it.
  if n.stmtKind == LabS and n.childCursor.kind == IntLit:
    # Only the CPS state machine's own integer-labelled `lab` marks a state
    # boundary. A symbol-labelled one is `xelim`'s structured merge label
    # (`doc/final_ir.md`) and is opaque here.
    currentState = int(n.childCursor.intVal)

  let sk = n.stmtKind
  case sk
  of LocalDecls:
    n.into:
      let mine = n.symId
      if sk == ResultS:
        c.currentProc.resultSym = mine
      skip n # name
      skip n # exported
      let pragmas = n
      skip n # pragmas
      c.currentProc.localToEnv[mine] = EnvField(
        objType: coroTypeForProc(c, c.procStack[^1]),
        field: if sk == ResultS: pool.symId(ResultFieldName) else: localToFieldname(c, mine),
        pragmas: pragmas,
        typ: n,
        def: currentState,
        use: currentState)
      # so `isPassiveCall` can type a call whose target is this local
      c.typeCache.registerLocal(mine, cast[SymKind](sk), n)
      skip n # type
      if n.hasMore and c.hooks.isPassiveCall(c, n):
        # `let x = passiveCall()`: the callee writes `x` when it completes,
        # after this state proc returned, so `x` must live in the frame.
        c.currentProc.localToEnv.getOrQuit(mine).use = AddressTaken
      while n.hasMore:
        escapingLocalsImpl c, n, currentState # the value
  else:
    case n.kind
    of TagLit:
      if sk == AsgnS:
        var rhs = n.childCursor
        skip rhs
        if c.hooks.isPassiveCall(c, rhs):
          # `x = passiveCall()`: the same result slot as the `let` above.
          markAddressTaken c, n.childCursor
      if n.exprKind in {AddrX, HaddrX}:
        markAddressTaken c, n.childCursor
      elif n.exprKind in CallKinds and establishesBorrow(c, n):
        # The result points into the first argument (`toOpenArray`): that
        # takes its address just like an explicit `addr`.
        var arg = n
        inc arg
        skip arg # the callee
        if arg.hasMore: markAddressTaken c, arg
      n.loopInto:
        escapingLocalsImpl c, n, currentState
    of Symbol:
      let def = c.currentProc.localToEnv.getOrDefault(n.symId, EnvField(def: -2)).def
      if def != -2:
        if def != currentState:
          c.currentProc.localToEnv.getOrQuit(n.symId).use = currentState
      inc n
    else:
      inc n

proc escapingLocals*(c: var Context; n: Cursor) =
  if n.isDotToken: return
  var currentState = 0
  var n = n
  # The locals registered on the way are this walk's own; the main traversal
  # registers them again.
  c.typeCache.openScope()
  escapingLocalsImpl c, n, currentState
  c.typeCache.closeScope()

proc containsSuspensionPoint*(c: var Context; n: Cursor): bool =
  var n = n
  if n.stmtKind == YldS or c.hooks.isPassiveCall(c, n) or n.exprKind == SuspendX:
    return true
  # `linearScan` visits the nested nodes; the root was checked above.
  #
  # Register the locals we walk past. `isPassiveCall` types the call target,
  # and this predicate reaches nodes nested arbitrarily deep before the main
  # traversal has registered the locals declared beside them. A local declared
  # inside this subtree and used as a passive call's target therefore failed
  # the typenav lookup outright:
  #
  #   proc drv() {.passive.} =
  #     if true:
  #       let h = arr[0]        # declared inside the branch…
  #       discard h(5)          # …and the call target -> could not find symbol: h.0
  #
  # The same local declared outside the branch was fine, because the main pass
  # had already registered it — which is why this only ever showed up for
  # `if`/`while` regions, and why a bare `block:` (never handed to this
  # predicate) compiled. Registration happens in a scope of our own so nothing
  # leaks back to the caller; the main traversal registers these again later.
  result = false
  c.typeCache.openScope()
  linearScan n:
    let sk = n.stmtKind
    if sk in {LetS, CursorS, PatternvarS, VarS, TvarS, TletS, GvarS, GletS}:
      # A plain child walk, not `into`: `into` asserts its body consumed every
      # child, and we only want the four leading slots (name, export marker,
      # pragmas, type) — the init value is none of our business here.
      var d = n.childCursor      # at the name
      let name = d.symId
      inc d                      # name
      skip d, SkipExport         # export marker
      skip d, SkipPragmas        # pragmas
      c.typeCache.registerLocal(name, cast[SymKind](sk), d)
    if sk == YldS or c.hooks.isPassiveCall(c, n) or n.exprKind == SuspendX:
      result = true
      break
  c.typeCache.closeScope()

const
  KeptLoop* = -1
    ## `ProcContext.loopHeads` entry for a loop kept as a `(loop ...)`
    ## construct: it names no state, so it is no jump target.

proc emitJump*(dest: var TokenBuf; label: int; info: NifLineInfo) =
  dest.addParLe(JmpS, info)
  dest.addIntLit label, info
  dest.addParRi()

proc emitLabel*(dest: var TokenBuf; label: int; info: NifLineInfo) =
  dest.addParLe(LabS, info)
  dest.addIntLit label, info
  dest.addParRi()

proc trGoto*(c: var Context; dest: var TokenBuf; n: var Cursor)

# ---------------------------------------------------------------------
# Lifetime extension for escaping data
# ---------------------------------------------------------------------
#
# A state proc is not the coroutine's activation record. It runs, it returns,
# and its stack is gone — while the frame, and everything the frame points at,
# has to survive until the coroutine is resumed and, for a `.passive` callee,
# until that callee has run to completion. So the coroutine has exactly one
# kind of storage that outlives a state: the frame.
#
# `escapingLocals` below decides which named locals go there — the `def != use`
# rule, plus `markAddressTaken` for a local a pointer is kept to. Neither rule
# can see data that has no name at all, and a value that is only ever an
# argument does not get one until much later: `constparams.trConstRef` gives a
# literal or a constructor a temporary to take the address of, and by then the
# body has been cut and that temporary is a local of a single state proc. The
# pointer taken from it lives on — in an `openArray` in the frame, in the
# `.passive` callee's own frame — so the length arrives intact and the data
# pointer points into a dead stack slot.
#
# The fix is to name that data here, while there is still one body to name it
# in: an actual that will reach its callee as an address gets a local of the
# coroutine, `markAddressTaken` pins the local to the frame, and the later
# `trConstRef` finds an argument that already has an address and leaves it
# alone. `nextArgRole` is the shared classifier, so the two passes cannot
# disagree about which actual goes with which formal.
#
# This rides on `trGoto`'s walk rather than adding a pass of its own: `trGoto`
# already rewrites the whole body, already maintains the type cache this needs,
# and runs right before `escapingLocals` — which is precisely the window in
# which "give it a name" is still enough to mean "put it in the frame".

proc trGotoValue(c: var Context; dest: var TokenBuf; n: var Cursor)

proc extendLifetime(c: var Context; dest: var TokenBuf; n: var Cursor) =
  ## `n` is an actual the callee receives as an address. If it has no storage
  ## of its own to take an address of, give it some — as a local, which the
  ## `(haddr)` below then pins to the frame.
  if not constructsValue(n):
    # An lvalue already has storage of its own, and whether that storage is
    # durable enough is the ordinary escape question `escapingLocals` answers:
    # a borrow which outlives the call is one the caller kept, and keeping it
    # means an `addr` that `markAddressTaken` can see — `toOpenArray` is
    # `.inline`, so the `(haddr local)` inside it is in this body already.
    trGotoValue c, dest, n
    return
  let info = n.info
  let argType = getType(c.typeCache, n)
  let symId = pool.symId("`coroTemp." & $c.currentProc.counter)
  inc c.currentProc.counter
  # The `(expr (stmts ...) v)` shape rather than a statement hoisted in front
  # of the enclosing one: it keeps the value's evaluation exactly where it was,
  # which matters as soon as a second argument of the same call has side
  # effects. `xelim_final` flattens it at the end of the pipeline, the same way
  # it flattens the temporaries `constparams` and `vtables` emit.
  copyIntoKind dest, ExprX, info:
    copyIntoKind dest, StmtsS, info:
      copyIntoKind dest, VarS, info:
        addSymDef dest, symId, info
        dest.addEmpty2 info # export marker, pragmas
        copyTree dest, argType
        c.typeCache.registerLocal(symId, VarY, argType)
        trGotoValue c, dest, n # the value
    copyIntoKind dest, HaddrX, info:
      dest.addSymUse symId, info

proc trGotoCall(c: var Context; dest: var TokenBuf; n: var Cursor) =
  var fnType = skipProcTypeToParams(getType(c.typeCache, n.childCursor))
  if not fnType.isParamsTag:
    # Nothing with formal parameters to walk against; just recurse.
    copyInto dest, n:
      while n.hasMore: trGotoValue c, dest, n
    return
  dest.addParLe(n.cursorTagId, n.info)
  n.into:
    trGotoValue c, dest, n # the `fn`
    var w = initArgWalker(fnType)
    while n.hasMore:
      case nextArgRole(w, c.ptrSize, c.sizeofCache)
      of argConstRef: extendLifetime c, dest, n
      of argPlain, argCompileTime: trGotoValue c, dest, n
  dest.addParRi(n.endInfo)

proc trGotoValue(c: var Context; dest: var TokenBuf; n: var Cursor) =
  ## Copy an expression, extending the lifetime of every escaping temporary
  ## inside it. Used wherever `trGoto` would otherwise `takeTree` a value.
  case n.kind
  of TagLit:
    if n.exprKind in CallKinds:
      trGotoCall c, dest, n
    else:
      copyInto dest, n:
        while n.hasMore: trGotoValue c, dest, n
  else:
    takeTree dest, n

proc emitSymJump(dest: var TokenBuf; label: SymId; info: NifLineInfo) =
  dest.addParLe(JmpS, info)
  dest.addSymUse label, info
  dest.addParRi()

proc emitSymLabel(dest: var TokenBuf; label: SymId; info: NifLineInfo) =
  dest.addParLe(LabS, info)
  dest.addSymDef label, info
  dest.addParRi()

proc trGotoScoped(c: var Context; dest: var TokenBuf; n: var Cursor) =
  ## A *body slot* of a construct we are keeping (`ite` arm, `loop` body, a
  ## `case` branch). Exactly one `(stmts ...)` node has to come out — the
  ## flattening `trGoto` does for the goto stream would splice several
  ## statements into a slot that holds one.
  if n.stmtKind in {StmtsS, ScopeS}:
    dest.addParLe(n.cursorTagId, n.info)
    n.into:
      while n.hasMore:
        trGoto c, dest, n
    dest.addParRi()
  else:
    dest.copyIntoKind StmtsS, n.info:
      trGoto c, dest, n

proc trGotoBuf(c: var Context; dest: var TokenBuf; buf: var TokenBuf) =
  ## Run the goto conversion over a freshly synthesized statement list so the
  ## synthesized `ite`s get the same suspension-point splitting as the ones
  ## that came out of `finalir`. `buf` may die on return even though `trGoto`
  ## registers a local's type in the `TypeCache` as a Cursor into it: a Cursor
  ## holds a reference on the buffer's `CursorOwner`, so the token storage
  ## outlives the `TokenBuf` for exactly as long as something still points at
  ## it.
  var m = beginRead(buf)
  while m.hasMore:
    trGoto c, dest, m

proc emitErrorCodeOf(c: var Context; dest: var TokenBuf; n: var Cursor) =
  ## The error code of a raise operand. An enclosing `try`'s tracker is an
  ## `ErrorCode`, and inside a routine that itself raises, the `eraiser` has
  ## already given the raise the whole success tuple — the code is its first
  ## element. Getting this wrong does not fail to compile, it puts the returned
  ## value where the code belongs.
  if n.exprKind == TupconstrX:
    let start = n
    n = sub(n)
    skip n          # the tuple type
    dest.takeTree n # the code
    n = start; skip n
  else:
    dest.takeTree n

proc lowerPassiveFor(c: var Context; dest: var TokenBuf; n: var Cursor)

proc trGoto*(c: var Context; dest: var TokenBuf; n: var Cursor) =
  var info = n.info
  case n.finalIrKind
  of ContinueV:
    # The back-edge of the INNERMOST enclosing loop. For a suspending one that
    # is the jump to its head state, emitted by the `LoopV` case below. For a
    # loop kept as a construct the marker stays as it is, for `lengcgen`.
    # At the top level of a body (which the Final IR never produces) there is
    # nothing to jump to.
    if c.currentProc.loopHeads.len == 0:
      skip n
    elif c.currentProc.loopHeads[^1] == KeptLoop:
      dest.takeTree n
    else:
      emitJump dest, c.currentProc.loopHeads[^1], info
      skip n
  of LoopV:
    if containsSuspensionPoint(c, n):
      # A Final IR `(loop (stmts BODY (continue .)))` is unconditional: there
      # is no condition slot to rotate and no prelude to split off, because
      # `finalir.trWhile` already turned `while cond` into a leading guard
      # whose `else` is a `(jmp loopExit)`. So the whole construct is one
      # state label plus a back-edge to it, and every way out is already a
      # `jmp` to the `(lab loopExit)` the Final IR emitted after the loop.
      let head = c.currentProc.labelCounter
      inc c.currentProc.labelCounter
      emitJump dest, head, info                     # fall into the head state
      emitLabel dest, head, info
      c.currentProc.loopHeads.add head
      n.into:                                       # (loop ...)
        assert n.stmtKind in {StmtsS, ScopeS}, $n.kind
        n.into:                                     # the body
          while n.hasMore:
            trGoto c, dest, n                       # `(continue .)` -> jmp head
      discard c.currentProc.loopHeads.pop()
    else:
      # Kept as a construct, but still WALKED: a `raise` in here belongs to an
      # enclosing `try` and has to be redirected even though no state boundary
      # falls inside. Copying the subtree verbatim would leave it a proc exit.
      dest.addParLe(n.cursorTagId, info)
      c.currentProc.loopHeads.add KeptLoop
      n.into:
        trGotoScoped c, dest, n
      discard c.currentProc.loopHeads.pop()
      dest.addParRi()
  of IteV:
    if containsSuspensionPoint(c, n):
      n.into:
        var lthen = c.currentProc.labelCounter
        inc c.currentProc.labelCounter
        var lelse = c.currentProc.labelCounter
        inc c.currentProc.labelCounter
        var lend = c.currentProc.labelCounter
        inc c.currentProc.labelCounter
        dest.copyIntoKind IteV, info:
          trGotoValue c, dest, n # cond
          dest.copyIntoKind StmtsS, info:
            emitJump dest, lthen, info
          dest.addDotToken()
        var thenCur = n
        skip n
        var elseCur = n
        if n.hasMore: skip n
        # Else-branch presence: the missing-else case presents as a `DotToken`
        # placeholder (`finalir.trIf`) or, for an `ite` whose else slot was
        # elided altogether, as the scope's close. Treating the scope end as
        # "no else" prevents `elseCur.into:` from asserting on a non-ParLe
        # cursor.
        if elseCur.hasMore and elseCur.isTagLit:
          emitJump dest, lelse, info
          emitLabel dest, lelse, info
          elseCur.into:
            while elseCur.hasMore:
              trGoto c, dest, elseCur
        emitJump dest, lend, info
        emitLabel dest, lthen, info
        thenCur.into:
          while thenCur.hasMore:
            trGoto c, dest, thenCur
        emitJump dest, lend, info
        emitLabel dest, lend, info
    else:
      dest.addParLe(n.cursorTagId, info)
      n.into:
        trGotoValue c, dest, n         # condition
        trGotoScoped c, dest, n        # then
        if n.hasMore:
          if n.isTagLit: trGotoScoped c, dest, n   # else
          else: dest.takeTree n                    # `.`: no else
        while n.hasMore: skip n
      dest.addParRi()
  else:
    let sk = n.stmtKind
    let ek = n.exprKind
    if sk == YldS or c.hooks.isPassiveCall(c, n) or ek == SuspendX:
      trGotoValue c, dest, n
      emitLabel dest, c.currentProc.labelCounter, info
      inc c.currentProc.labelCounter
    else:
      case n.kind
      of TagLit:
        if n.exprKind in CallKinds:
          # Also reached for a `(call ...)` in statement position: same tree,
          # same actuals, and its arguments escape the same way.
          trGotoCall c, dest, n
          return
        case n.stmtKind
        of LocalDecls - {ResultS}:
          let sym = n.childCursor.symId
          let kind = n.symKind
          var addLabel = false
          takeInto dest, n:
            dest.takeTree n
            dest.takeTree n
            dest.takeTree n
            c.typeCache.registerLocal(sym, kind, n)
            # dont change type, tr will traverse it again later
            dest.takeTree n
            addLabel = c.hooks.isPassiveCall(c, n)
            trGotoValue c, dest, n
          if addLabel:
            emitLabel dest, c.currentProc.labelCounter, info
            inc c.currentProc.labelCounter
        of AsgnS:
          # The value is the second operand: a passive call there ends the
          # state, so the label goes after the whole assignment.
          #
          # At the root of the value, never nested inside it. `coroTr` lowers
          # a passive call into a `return` of the next continuation, so
          # everything after it in the same statement belongs to the state the
          # resume lands in — which a label placed after the assignment cannot
          # express. A value that merely contains a suspension point is a
          # shape this pass cannot lower at all, so it says so instead of
          # emitting an assignment that sits on the far side of the transition
          # and never runs (the eraiser's old `result = (Success, call())`).
          var addLabel = false
          takeInto dest, n:
            trGotoValue c, dest, n                 # destination
            addLabel = c.hooks.isPassiveCall(c, n)
            if not addLabel and containsSuspensionPoint(c, n):
              bug "cps: suspension point nested inside an assignment's value"
            trGotoValue c, dest, n                 # value
          if addLabel:
            emitLabel dest, c.currentProc.labelCounter, info
            inc c.currentProc.labelCounter
        of CallS, CmdS, ResultS, ProcS, FuncS, IteratorS,
            ConverterS, MethodS, MacroS, TemplateS, TypeS,
            BlockS, EmitS, IfS, WhenS,
            BreakS, ContinueS, ForS, WhileS,
            RetS, YldS, PragmasS, InclS, ExclS, IncS, DecS,
            IncludeS, ImportS, ImportasS, FromimportS,
            ImportexceptS, ExportS, ExportexceptS, CommentS,
            DiscardS, UnpackdeclS, AssumeS,
            AssertS, InvariantS, CallstrlitS, InfixS, PrefixS, HcallS,
            StaticstmtS, BindS, MixinS, UsingS, AsmS,
            DeferS, LabS, JmpS, NoStmt:
          dest.addParLe(n.cursorTagId, n.info)
          n.into:
            while n.hasMore:
              trGoto c, dest, n
          dest.addParRi()
        of CoroforS:
          var probe = n.childCursor
          skip probe
          if probe.kind == DotToken:
            dest.takeTree n                         # `lowerPassiveFor`'s marker
          else:
            lowerPassiveFor c, dest, n
        of PragmaxS:
          # `(pragmax (pragmas ...) BODY)`: exactly one body, which `trGoto`
          # would flatten into several statements. A body that suspends must
          # be flattened all the same — its state labels belong at the top
          # level. Its pragmas still matter to `constparams` (any one of them
          # can be `keepOverflowFlag`), so the flattened body is cut at each
          # state label and every piece gets the wrapper back.
          let pragmas = n.childCursor
          if containsSuspensionPoint(c, n):
            let info = n.info
            var body = createTokenBuf(64)
            n.into:
              skip n                                # pragmas
              while n.hasMore: trGoto c, body, n
            var b = beginRead(body)
            var wrapped = false
            while b.hasMore:
              if b.stmtKind == LabS and b.childCursor.kind == IntLit:
                if wrapped:
                  dest.addParRi()                   # stmts
                  dest.addParRi()                   # pragmax
                  wrapped = false
              elif not wrapped:
                dest.addParLe(PragmaxS, info)
                dest.addSubtree pragmas
                dest.addParLe(StmtsS, info)
                wrapped = true
              dest.takeTree b
            if wrapped:
              dest.addParRi()
              dest.addParRi()
            endRead b
          else:
            dest.addParLe(n.cursorTagId, n.info)
            n.into:
              dest.takeTree n                       # pragmas
              trGotoScoped c, dest, n
            dest.addParRi()
        of CaseS:
          # `finalir` keeps `case` as a construct ("Format as existing"), so
          # unlike `nj.nim` — which lowered every branch to an `ite` chain —
          # the state machine meets it head on. A branch that suspends gets
          # the same treatment as an `ite` arm: the dispatch keeps only the
          # jumps, and each body is laid out flat behind its own label.
          if containsSuspensionPoint(c, n):
            let caseStart = n
            let lend = c.currentProc.labelCounter
            inc c.currentProc.labelCounter
            var labels: seq[int] = @[]
            var hasElse = false
            dest.addParLe(n.cursorTagId, info)      # the dispatch: jumps only
            n.into:
              trGotoValue c, dest, n                # selector
              while n.hasMore:
                let subK = n.substructureKind
                if subK in {OfU, ElseU}:
                  let l = c.currentProc.labelCounter
                  inc c.currentProc.labelCounter
                  labels.add l
                  if subK == ElseU: hasElse = true
                  dest.addParLe(n.cursorTagId, n.info)
                  n.into:
                    if subK == OfU: dest.takeTree n # ranges
                    dest.copyIntoKind StmtsS, n.info:
                      emitJump dest, l, n.info
                    while n.hasMore: skip n
                  dest.addParRi()
                else:
                  dest.takeTree n
            dest.addParRi()
            if not hasElse:
              emitJump dest, lend, info             # no branch matched
            var b = caseStart
            b = sub(b)
            skip b                                  # past the selector
            var i = 0
            while b.hasMore:
              if b.substructureKind in {OfU, ElseU}:
                emitLabel dest, labels[i], info
                var body = sub(b)
                if b.substructureKind == OfU: skip body   # ranges
                body.into:
                  while body.hasMore:
                    trGoto c, dest, body
                emitJump dest, lend, info
                inc i
              skip b
            emitLabel dest, lend, info
            n = caseStart; skip n
          else:
            dest.addParLe(n.cursorTagId, info)
            n.into:
              trGotoValue c, dest, n                # selector
              while n.hasMore:
                let subK = n.substructureKind
                if subK in {OfU, ElseU}:
                  dest.addParLe(n.cursorTagId, n.info)
                  n.into:
                    if subK == OfU: dest.takeTree n # ranges
                    trGotoScoped c, dest, n         # branch body
                    while n.hasMore: skip n
                  dest.addParRi()
                else:
                  dest.takeTree n
            dest.addParRi()
        of TryS:
          # The only `try` left for the goto stream is the handler-less
          # `try`/`finally` cps itself builds for the `corofor` trampoline —
          # the `eraiser` lowered every source-level one. Nothing in it
          # raises, so it flattens to "body, then finally", which is what the
          # error-tracker lowering degenerated to for it anyway.
          let tryStart = n
          var b = sub(n)
          trGoto c, dest, b
          var m = b
          if m.substructureKind == ExceptU:
            bug "`except` should have been lowered by the eraiser"
          if m.substructureKind == FinU:
            var f = sub(m)
            trGoto c, dest, f
          n = tryStart; skip n
        of RaiseS:
          # Always a proc exit now, taken by `coroTr.trReturn`, which writes
          # the code into the frame's result slot. The `try` regions this used
          # to track are `lab`/`jmp` pairs by the time they get here, and
          # `repairCrossStateJumps` already turns the ones that span a state
          # boundary into real state transitions — which is all the error
          # tracker ever did.
          dest.addParLe(n.cursorTagId, n.info)
          n.into:
            while n.hasMore:
              emitErrorCodeOf c, dest, n
          dest.addParRi()
        of AlwaysS:
          # A replicated `finally` stays one node unless it suspends: then it
          # spans several state procs and is flattened like any list below.
          if containsSuspensionPoint(c, n):
            n.into:
              while n.hasMore:
                trGoto c, dest, n
          else:
            dest.addParLe(n.cursorTagId, n.info)
            n.into:
              while n.hasMore:
                trGoto c, dest, n
            dest.addParRi()
        of StmtsS, ScopeS:
          # FLATTEN. The state machine's `(lab k)` closes the current state
          # proc and opens the next one, so it can only live at the top level
          # of the body: a label emitted inside a nested list would close that
          # list's parens instead of the proc's. A `(scope ...)` with no
          # suspension point gets no state label and stays whole: its locals
          # and the destructors the destroyer put at its end stay in one
          # block.
          if n.stmtKind == ScopeS and not containsSuspensionPoint(c, n):
            trGotoScoped c, dest, n
          else:
            n.into:
              while n.hasMore:
                trGoto c, dest, n
      else:
        dest.takeTree n

proc refusePassiveInClosureIter*(call: Cursor; what: string) {.noreturn.} =
  ## A `.closure` iterator is resumed by a plain loop that cannot wait, so it
  ## has nowhere to park a `.passive` call or step that suspends. Reports
  ## `call` by the name of the routine it calls, or for a closure value
  ## (`(tupat f 0)`) by the first name in it.
  var fn = call.childCursor
  var nested = 0
  while fn.kind != Symbol and (fn.kind == TagLit or nested > 0):
    if fn.kind == TagLit: inc nested
    elif fn.kind == ParRi: dec nested
    inc fn
  var name = createTokenBuf(1)
  if fn.kind == Symbol:
    var s = pool.syms[fn.symId]
    extractBasename s
    name.addIdent(s, call.info)
  else:
    name.addIdent("<expression>", call.info)
  error "a `.closure` iterator cannot " & what &
    ", which would suspend it while its loop cannot wait: ", beginRead(name)

proc lowerPassiveFor(c: var Context; dest: var TokenBuf; n: var Cursor) =
  ## A `for` loop over a `.passive` iterator inside a coroutine. Advancing the
  ## iterator is a suspension point like any passive call, so the loop is laid
  ## out as ordinary Final IR first and then goes through `trGoto` itself:
  ##
  ##   (corofor CALL .)             # the init, see `trCoroFor`
  ##   loop:
  ##     iterAdvance(addr cell)     # suspends; resumes once the step is over
  ##     if iterFinished(addr cell): jmp exit
  ##     BODY
  ##   lab exit
  ##
  ## A park in the iterator is then a park of this coroutine too, and the body
  ## may suspend as well. The cell's `=destroy` is already on every way out.
  let info = n.info
  let exitLab = pool.symId("`coroExit." & $c.currentProc.counter)
  inc c.currentProc.counter
  var buf = createTokenBuf(64)
  n.into:
    if c.currentProc.isClosureIter:
      refusePassiveInClosureIter n, "loop over a `.passive` iterator"
    var arg = sub(n)
    var lastArg = arg
    while arg.hasMore:
      lastArg = arg
      skip arg
    let cell = lastArg.childCursor.symId # `(haddr cell)`, see `emitIterInit`
    buf.copyIntoKind CoroforS, info:
      buf.takeTree n                     # the iterator call
      buf.addDotToken()
    buf.copyIntoKind LoopV, info:
      buf.copyIntoKind StmtsS, info:
        buf.copyIntoKind CallS, info:
          buf.addSymUse sysCall("iterAdvance"), info
          buf.copyIntoKind AddrX, info:
            buf.addSymUse cell, info
        buf.copyIntoKind IteV, info:
          buf.copyIntoKind CallS, info:
            buf.addSymUse sysCall("iterFinished"), info
            buf.copyIntoKind AddrX, info:
              buf.addSymUse cell, info
          buf.copyIntoKind StmtsS, info:
            buf.copyIntoKind JmpS, info:
              buf.addSymUse exitLab, info
          buf.addDotToken()
        while n.hasMore:
          buf.takeTree n
        buf.copyIntoKind ContinueV, info:
          buf.addDotToken()
  buf.copyIntoKind LabS, info:
    buf.addSymDef exitLab, info
  trGotoBuf c, dest, buf

proc toGoto*(c: var Context; n: Cursor): TokenBuf =
  result = createTokenBuf(300)
  assert n.stmtKind in {StmtsS, ScopeS}, $n.kind
  var n = n
  # `trGoto` flattens `(stmts ...)`, so the body's own wrapper is emitted here.
  result.addParLe(n.cursorTagId, n.info)
  n.into:
    while n.hasMore:
      trGoto(c, result, n)
  result.addParRi()

proc rewriteCrossStateJumps(n: var Cursor; dest: var TokenBuf; states: Table[SymId, int]) =
  if n.kind == TagLit:
    let sk = n.stmtKind
    if sk in {LabS, JmpS}:
      let op = n.childCursor
      if op.kind in {Symbol, SymbolDef} and states.hasKey(op.symId):
        let state = states.getOrDefault(op.symId)
        if sk == LabS:
          emitJump dest, state, n.info # preserve the fall-through edge
          emitLabel dest, state, n.info
        else:
          emitJump dest, state, n.info
        skip n
        return
    dest.addParLe(n.cursorTagId, n.info)
    n.into:
      while n.hasMore:
        rewriteCrossStateJumps(n, dest, states)
    dest.addParRi()
  else:
    takeTree dest, n

proc repairCrossStateJumps(c: var Context) =
  ## The Final IR's own control flow is `(jmp L)` to a later `(lab :L)`: a loop
  ## exit, a `break`, an `if`/`elif` merge, a short-circuit `and`/`or`. Those
  ## are *structured* transfers — they stay inside one function, and `lengcgen`
  ## maps them straight to a C label and `goto`.
  ##
  ## The state machine cuts the body into one proc per `(lab k)`, so a symbolic
  ## jump whose label ends up in a *different* state proc has no target left. A
  ## state transition is what a cross-proc jump has to be, so convert exactly
  ## those pairs: the jump becomes `(jmp k)` and the label gets a fall-through
  ## `(jmp k)` in front of it, mirroring `trGoto`'s own emitJump/emitLabel
  ## pattern so the edge that used to fall into the label still reaches it.
  ##
  ## Pairs that stay within one state are left alone — a `goto` is cheaper than
  ## a trampoline bounce, and every state label that survives here is a local
  ## the state proc must otherwise hand to the frame.
  ##
  ## Must run before `escapingLocals` so locals that now cross a state boundary
  ## are moved into the frame.
  ##
  ## ITERATED to a fixed point, and that is not a detail: converting a pair
  ## PLANTS a new `(lab k)` where its label was, which is itself a new state
  ## boundary and can split a pair that was intra-state a moment ago. #2366 is
  ## exactly that shape — the `and` of a `while` condition and the loop's own
  ## exit share a segment until the exit is converted, and the surviving
  ## `goto` then names a label that moved to the next state proc.
  template buf: TokenBuf = c.currentProc.cf
  while true:
    var seg = 0
    var labSeg = initTable[SymId, int]()
    var jmps: seq[(SymId, int)] = @[]
    var pos = 0
    while pos < buf.len:
      if buf[pos].kind == TagLit and
         (buf[pos].tagId == TagId(LabS) or buf[pos].tagId == TagId(JmpS)):
        let isLab = buf[pos].tagId == TagId(LabS)
        let operand = readonlyCursorAt(buf, pos + tokenWidth(readonlyCursorAt(buf, pos)))
        if operand.kind == IntLit:
          if isLab: inc seg
        elif operand.kind in {Symbol, SymbolDef}:
          if isLab:
            labSeg[operand.symId] = seg
          else:
            jmps.add (operand.symId, seg)
      inc pos
    var states = initTable[SymId, int]()
    for (s, jseg) in jmps:
      if labSeg.getOrDefault(s, jseg) != jseg and not states.hasKey(s):
        states[s] = c.currentProc.labelCounter
        inc c.currentProc.labelCounter
    # Every round retires at least one symbolic label, so this terminates.
    if states.len == 0: break
    var dest = createTokenBuf(buf.len + 16)
    var n = beginRead(buf)
    while n.hasMore:
      rewriteCrossStateJumps(n, dest, states)
    c.currentProc.cf = ensureMove dest

# ---------------------------------------------------------------------
# Body lowering — produce the state-machine procs for a single
# coroutine routine
# ---------------------------------------------------------------------

proc emitFieldDefaults(c: var Context; init: var TokenBuf; all: bool)

proc completeFrameConstr(c: var Context; init: var TokenBuf) =
  ## Close the frame constructor `patchParamList` left open, defaulting
  ## every field it did not mention.
  ##
  ## `oconstr` is total — it names every field of its type — and this is
  ## where the coroutine frame's constructor earns that. The C back end
  ## forgives less than totality, since a designated initializer zeroes
  ## whatever it does not mention, but the native one stores exactly the
  ## fields the constructor lists, so a field left out here holds
  ## whatever the frame's storage held: stack garbage for the
  ## stack-allocated frames `cps` emits. A garbage `string` field is then
  ## a `=destroy` reading a wild length and freeing a wild pointer.
  ##
  ## The fields at stake are the iterator's own locals, hoisted into the
  ## frame — so `escapingLocals` must have run, and the predicate here is
  ## the one `generateCoroutineType` uses to decide which locals become
  ## fields at all. The two must agree exactly: a field the type has and
  ## the constructor lacks is the bug above, and a field the constructor
  ## has and the type lacks does not compile.
  emitFieldDefaults(c, init, all = false)
  init.addParRi() # object constructor
  init.addParRi() # assignment

proc emitFieldDefaults(c: var Context; init: var TokenBuf; all: bool) =
  ## The `kv`s defaulting the frame's parameter, local and result fields:
  ## those the constructor does not name already, or `all` of them.
  const info = NoLineInfo
  # `coroTr` takes `c` as `var`, so the table is moved out of `c` for the loop
  # rather than borrowed. `coroTr` looks every symbol up in it, but it only
  # translates field types here, and a type never names a lifted local: the
  # lookups miss either way.
  var localToEnv = move c.currentProc.localToEnv
  for key, value in localToEnv.pairs:
    if (value.def != value.use or key == c.currentProc.resultSym) and
       (all or value.field notin c.currentProc.constrFields):
      # The default's type has to be the field's own, and the field got
      # its type from `coroTr` (`generateCoroutineType`) — which is not a
      # copy: it rewrites an iterator proctype into its wrapper's
      # signature, turning a closure tuple into a plain proc pointer. Run
      # the same rewrite here or the constructor hands a two-word closure
      # to a one-word field.
      var typBuf = createTokenBuf(16)
      var typ = value.typ
      coroTr(c, typBuf, typ)
      let fieldType = beginRead(typBuf)
      init.copyIntoKind KvU, info:
        init.addSymUse value.field, info
        if key == c.currentProc.resultSym:
          # The result field is a `(ptr T)`: the frame does not own the
          # result, it points at the caller's location for it.
          init.copyIntoKind NilX, info:
            init.copyIntoKind PtrT, info:
              init.addSubtree fieldType
        else:
          addDefaultValue(init, fieldType, info, c.ptrSize)
  c.currentProc.localToEnv = move localToEnv

proc treIteratorBody*(c: var Context; dest: var TokenBuf; init: var TokenBuf; iter: Cursor; sym: SymId) =
  # The body is already in the Final IR (`doc/final_ir.md`), kept in
  # `c.currentProc.cf`. Its `lab`/`jmp`s are where the state machine can cut
  # it: `toGoto` only decides which of them become state transitions.
  #
  # This used to run `nj.nim`, whose whole job is the opposite one: it
  # ELIMINATES jumps, materialising a monotone `mflag` guard per construct and
  # wrapping every following statement in `(ite (not g) ...)`. The state
  # machine then had `toGoto` put the jumps back. Two inverse rewrites in a
  # row, and the guard machinery's else-exploitation is what produced the
  # unbalanced `ite` of #2362's sibling (see `tests/nimony/cps/treturn_or_guard.nim`).
  var nExt = iter
  inc nExt  # skip ProcS/IteratorS tag, now at first header subtree
  for i in 0..<BodyPos:
    skip nExt
  var bodyBuf = createTokenBuf(64)
  bodyBuf.copyTree nExt
  c.currentProc.cf = ensureMove bodyBuf

  when defined(logPasses):
    echo "========= FINAL IR ======="
    echo c.currentProc.cf.toString(false)
    echo ""
  c.currentProc.cf = toGoto(c, beginRead(c.currentProc.cf))
  repairCrossStateJumps(c)
  when defined(logPasses):
    echo "========= GOTO ======="
    echo c.currentProc.cf.toString(false)
    echo ""

  var n = beginRead(c.currentProc.cf)
  escapingLocals(c, n)
  completeFrameConstr(c, init)

  assert n.stmtKind in {StmtsS, ScopeS}
  dest.addParLe(n.cursorTagId, n.info)
  n.into:
    dest.add init
    declareContinuationResult c, dest, NoLineInfo
    dest.copyIntoKind RetS, n.info:
      contNextState(c, dest, 0, n.info)
    dest.addParRi() # close stmts
    dest.addParRi() # close proc decl
    newLocalProc c, dest, 0, c.procStack[^1]
    while n.hasMore:
      coroTr c, dest, n

proc generateCoroutineType*(c: var Context; dest: var TokenBuf; sym: SymId) =
  const info = NoLineInfo
  let beforeType = dest.len
  let objType = coroTypeForProc(c, sym)
  copyIntoKind dest, TypeS, info:
    dest.addSymDef objType, info
    dest.addDotToken() # exported
    dest.addDotToken() # typevars
    dest.addDotToken() # pragmas
    copyIntoKind dest, ObjectT, info:
      # we inherit from CoroutineBase, a `.closure` iter by way of
      # ClosureIterBase:
      if c.currentProc.isClosureIter:
        dest.addSymUse pool.symId(ClosureIterBaseName), info
      else:
        dest.addSymUse pool.symId(RootObjName), info
      # Moved out for the loop, as in the constructor above.
      var localToEnv = move c.currentProc.localToEnv
      for key, value in localToEnv.pairs:
        if value.def != value.use or key == c.currentProc.resultSym:
          let beforeField = dest.len
          copyIntoKind dest, FldU, info:
            dest.addSymDef value.field, info
            dest.addDotToken() # exported
            var typ = value.typ
            if cursorIsNil(value.pragmas):
              dest.addDotToken()
            else:
              dest.copyTree value.pragmas
            if key == c.currentProc.resultSym:
              # No success-tuple wrapping here even for a raising coroutine:
              # `eraiser.trResultDecl` has already retyped the `result`
              # local, so `typ` is the tuple and `patchParamList` built the
              # matching pointer from the raw return type.
              dest.copyIntoKind PtrT, info:
                coroTr c, dest, typ
            elif value.typeAsSym != SymId(0):
              dest.addSymUse value.typeAsSym, info
            else:
              coroTr c, dest, typ
            dest.addDotToken() # default value
          programs.publish(value.field, dest, beforeField)
      c.currentProc.localToEnv = move localToEnv
      if c.currentProc.resultSym == SymId(0) and
         pool.symId(ResultFieldName) in c.currentProc.constrFields:
        # A result slot with no `result` local for `escapingLocals` to lift
        # into it. That is what a `void` `.raises` routine looks like after
        # the `eraiser`: its signature returns an `ErrorCode` it never names.
        # `patchParamList` has already put the pointer into the constructor.
        let beforeField = dest.len
        copyIntoKind dest, FldU, info:
          dest.addSymDef pool.symId(ResultFieldName), info
          dest.addDotToken() # exported
          dest.addDotToken() # pragmas
          dest.copyIntoKind PtrT, info:
            dest.addSubtree beginRead(c.currentProc.resultSlotType)
          dest.addDotToken() # default value
        programs.publish(pool.symId(ResultFieldName), dest, beforeField)
      if c.currentProc.capturedEnvField != SymId(0):
        # The capture slot: erased to `(ref RootObj)` like a closure
        # proc's env, so the frame type doesn't depend on the enclosing
        # proc's env object and the lifter treats it as an ordinary
        # owning ref field (the iter value keeps the env alive).
        let beforeField = dest.len
        copyIntoKind dest, FldU, info:
          dest.addSymDef c.currentProc.capturedEnvField, info
          dest.addDotToken() # exported
          dest.addDotToken() # pragmas
          copyIntoKind dest, RefT, info:
            dest.addSymUse pool.symId(BareRootObjName), info
          dest.addDotToken() # default value
        programs.publish(c.currentProc.capturedEnvField, dest, beforeField)
  programs.publish(objType, dest, beforeType)

proc emitFreshFrameCall(c: var Context; d: var TokenBuf; sym: SymId; params: Cursor; hasResult: bool; info: NifLineInfo) =
  ## Identical to the original single-branch wrapper body: alloc a
  ## fresh frame, delegate to the iter entry.
  d.copyIntoKind RetS, info:
    d.copyIntoKind ProccallX, info:
      d.addSymUse sym, info
      var p = params
      if p.kind != DotToken:
        p = sub(p) # peek walk, never left
        while p.hasMore:
          assert isParamLike(p.substructureKind)
          p.into:
            d.addSymUse p.symId, info
            skip p, SkipName # name
            skip p, SkipExport # exported
            skip p, SkipPragmas # pragmas
            skip p, SkipType # type
            skip p, SkipValue # default value
      emitAllocFrame(c, d, sym, info)
      if hasResult:
        d.addSymUse pool.symId(ResultParamName), info
      d.addSymUse pool.symId(CallerParamName), info

proc emitFieldAccess(dest: var TokenBuf; thisLocal, field: SymId; info: NifLineInfo) =
  dest.copyIntoKind DotX, info:
    dest.copyIntoKind DerefX, info:
      dest.addSymUse thisLocal, info
    dest.addSymUse field, info
    dest.addIntLit 0, info

proc deliverParams(c: var Context; dest: var TokenBuf; thisLocal: SymId;
                   routine: Routine; info: NifLineInfo) =
  ## The reuse branch of a `.closure` iter's wrapper hands the frame the
  ## call's arguments. A parameter the frame owns (`paramOwner`)
  ## is replaced the way the duplifier spells an assignment: the old value is
  ## destroyed, then the frame takes a `=dup` of a lent argument or the `sink`
  ## argument itself. Unless the iter has finished (`iterStop` in its resume
  ## slot): its body destroyed its parameters on its way out, so it takes
  ## none, and a `sink` argument, which the wrapper owns, is destroyed here.
  var delivered = createTokenBuf(16)
  var dropped = createTokenBuf(4)
  var p = routine.params
  if p.isTagLit:
    p = sub(p)  # throwaway copy; bounds the walk under vpr
    while p.hasMore:
      assert isParamLike(p.substructureKind)
      p.into:
        let paramSym = p.symId
        let field = c.currentProc.localToEnv.getOrDefault(paramSym)
        skip p, SkipName
        skip p, SkipExport
        skip p, SkipPragmas
        let typ = p
        if field.field != SymId(0):
          let owner = paramOwner(routine, typ)
          var destructor = NoSymId
          var dupHook = NoSymId
          if owner != poCaller:
            destructor = getDestructor(c.lifter[], ownedParamType(owner, typ), info)
          if owner == poSink and destructor != NoSymId:
            dropped.addDestroyCall destructor, info, CallS:
              dropped.addSymUse paramSym, info
          if owner == poFrameCopy:
            dupHook = getHook(c.lifter[], attachedDup, typ, info)
          if destructor != NoSymId:
            delivered.addDestroyCall destructor, info, CallS:
              emitFieldAccess delivered, thisLocal, field.field, info
          delivered.copyIntoKind AsgnS, info:
            emitFieldAccess delivered, thisLocal, field.field, info
            if dupHook != NoSymId:
              delivered.copyIntoKind CallX, info:
                delivered.addSymUse dupHook, info
                delivered.addSymUse paramSym, info
            else:
              delivered.addSymUse paramSym, info
        skip p, SkipType
        skip p, SkipValue
  if delivered.len == 0: return
  # if closureIterCancelled(this): dropped else: delivered
  dest.copyIntoKind IteV, info:
    dest.copyIntoKind CallX, info:
      dest.addSymUse sysCall("closureIterCancelled"), info
      dest.copyIntoKind CastX, info:
        dest.copyIntoKind PtrT, info:
          dest.addSymUse pool.symId(RootObjName), info
        dest.addSymUse thisLocal, info
    dest.copyIntoKind StmtsS, info:
      dest.add dropped
    dest.copyIntoKind StmtsS, info:
      dest.add delivered

proc generateFrameInit(c: var Context; dest: var TokenBuf; sym: SymId) =
  ## `proc it`frame(this: ptr it`coro)`: a total constructor for a new
  ## iterator value's frame. Lambdalifting allocates that frame before cps
  ## has laid it out, so the frame it builds names only what its placeholder
  ## type has (`publishFramePlaceholder`); this names every field cps added,
  ## defaulted, before the value takes its capture slot. Its first call then
  ## finds parameters and locals defaulted, as a wrapper-allocated frame's
  ## constructor leaves them.
  const info = NoLineInfo
  let name = coroHelperName(sym, "frame", c.thisModuleSuffix)
  let coroSym = coroTypeForProc(c, sym)
  let thisParam = pool.symId(EnvParamName)
  let start = dest.len
  dest.addParLe ProcS, info
  dest.addSymDef name, info
  for i in 0..<3:
    dest.addDotToken() # exported, pattern, typevars
  dest.copyIntoKind ParamsU, info:
    dest.copyIntoKind ParamU, info:
      dest.addSymDef thisParam, info
      dest.addDotToken() # export
      dest.addDotToken() # pragmas
      dest.copyIntoKind PtrT, info:
        dest.addSymUse coroSym, info
      dest.addDotToken() # default value
  dest.addDotToken() # return type
  dest.addDotToken() # pragmas
  dest.addDotToken() # effects
  publishSignature dest, name, start
  dest.copyIntoKind StmtsS, info:
    dest.copyIntoKind AsgnS, info:
      dest.copyIntoKind DerefX, info:
        dest.addSymUse thisParam, info
      dest.addParLe OconstrX, info
      dest.addSymUse coroSym, info
      dest.copyIntoKind KvU, info:
        dest.addSymUse pool.symId(CallerFieldName), info
        emitStopContinuation(dest, info)
        dest.addIntLit c.baseDepth, info # field is in superclass
      dest.copyIntoKind KvU, info:
        dest.addSymUse pool.symId(CalleeFieldName), info
        dest.copyIntoKind NilX, info:
          dest.copyIntoKind PtrT, info:
            dest.addSymUse pool.symId(RootObjName), info
        dest.addIntLit c.baseDepth, info # field is in superclass
      if c.currentProc.capturedEnvField != SymId(0):
        dest.copyIntoKind KvU, info:
          dest.addSymUse c.currentProc.capturedEnvField, info
          dest.copyIntoKind NilX, info:
            addRootRef dest, info
      emitFieldDefaults(c, dest, all = true)
      dest.addParRi() # oconstr
  dest.addParRi() # proc

proc generateCoroutineHelpers*(c: var Context; dest: var TokenBuf; sym: SymId; iter: Cursor) =
  let newSym = coroWrapperProc(c, sym)
  let info = iter.info
  var hasResult = false
  var n: Cursor = iter
  var params: Cursor

  var start = dest.len

  let srcKind = symKind(n)
  if srcKind == IteratorY:
    dest.addParLe ProcS, info
  else:
    # copy the decl head only (classic `takeToken`), then descend
    dest.addParLe(n.cursorTagId, n.info)
  inc n
  skip n         # skip original name
  dest.addSymDef newSym, info
  dest.takeTree n # exported
  dest.takeTree n # pattern
  dest.takeTree n # TypevarsU

  dest.copyIntoKind ParamsU, info:
    params = n
    c.typeCache.openProcScope(newSym, iter, n)
    if n.kind == DotToken:
      inc n
    else:
      n.into:
        while n.hasMore:
          assert isParamLike(n.substructureKind)
          takeInto dest, n:
            let paramSym = n.symId
            dest.takeTree n # name
            dest.takeTree n # exported
            dest.takeTree n # pragmas
            c.typeCache.registerLocal(paramSym, ParamY, n)
            coroTr c, dest, n # type
            dest.takeTree n # default value
    var pragmas = n
    skip pragmas # the return type
    hasResult = hasPragma(pragmas, RaisesP) or not isVoidType(n)
    if hasResult:
      dest.copyIntoKind ParamU, info:
        dest.addSymDef pool.symId(ResultParamName), info
        dest.addDotToken() # export
        dest.addDotToken() # pragmas
        dest.copyIntoKind PtrT, info:
          addLengReturnType(dest, n, pragmas, info)
        dest.addDotToken() # default value
    skip n
    dest.copyIntoKind ParamU, info:
      dest.addSymDef pool.symId(CallerParamName), info
      dest.addDotToken() # export
      dest.addDotToken() # pragmas
      dest.addSymUse pool.symId(ContinuationName), info
      dest.addDotToken() # default value
  dest.addSymUse pool.symId(ContinuationName), info
  addPragmasWithoutRaises(dest, n)
  skip n          # the routine's pragmas, filtered above
  dest.takeTree n # effects

  publishSignature dest, newSym, start

  let isClosureIter = srcKind == IteratorY and hasPragma(asRoutine(iter).pragmas, ClosureP)

  dest.copyIntoKind StmtsS, info:
    if not isClosureIter:
      emitFreshFrameCall(c, dest, sym, params, hasResult, info)
    else:
      let callerParam = pool.symId(CallerParamName)
      let envFld = pool.symId(EnvFieldName)
      let callerFld = pool.symId(CallerFieldName)
      let fnFld = pool.symId(FnFieldName)
      let coroSym = coroTypeForProc(c, sym)
      dest.copyIntoKind IteV, info:
        dest.copyIntoKind EqX, info:
          dest.addParPair PointerT, info
          dest.copyIntoKind DotX, info:
            dest.addSymUse callerParam, info
            dest.addSymUse envFld, info
            dest.addIntLit 0, info # direct field of Continuation
          dest.addParPair NilX, info
        dest.copyIntoKind StmtsS, info:
          emitFreshFrameCall(c, dest, sym, params, hasResult, info)
        dest.copyIntoKind StmtsS, info:
          let thisLocal = pool.symId("`thisReuse." & $c.currentProc.counter & "." & c.thisModuleSuffix)
          inc c.currentProc.counter
          dest.copyIntoKind LetS, info:
            dest.addSymDef thisLocal, info
            dest.addDotToken() # exported
            dest.addDotToken() # pragmas
            dest.copyIntoKind PtrT, info:
              dest.addSymUse coroSym, info
            dest.copyIntoKind CastX, info:
              dest.copyIntoKind PtrT, info:
                dest.addSymUse coroSym, info
              dest.copyIntoKind DotX, info:
                dest.addSymUse callerParam, info
                dest.addSymUse envFld, info
                dest.addIntLit 0, info
          # The parameters are delivered again, Nim-style: the frame takes the
          # new arguments. It owns its parameters (`paramOwner`),
          # so a delivery replaces the old value through the hooks. A finished
          # iter's body has destroyed them already and takes nothing: a `sink`
          # argument is destroyed instead.
          deliverParams(c, dest, thisLocal, asRoutine(iter), info)
          if hasResult:
            dest.copyIntoKind AsgnS, info:
              dest.copyIntoKind DotX, info:
                dest.copyIntoKind DerefX, info:
                  dest.addSymUse thisLocal, info
                dest.addSymUse pool.symId(ResultFieldName), info
                dest.addIntLit 0, info
              dest.addSymUse pool.symId(ResultParamName), info
          let calleeFld = pool.symId(CalleeFieldName)
          dest.copyIntoKind IteV, info:
            dest.copyIntoKind EqX, info:
              dest.addParPair PointerT, info
              dest.copyIntoKind DotX, info:
                dest.copyIntoKind DerefX, info:
                  dest.addSymUse thisLocal, info
                dest.addSymUse calleeFld, info
                dest.addIntLit c.baseDepth, info # super
              dest.addParPair NilX, info
            dest.copyIntoKind StmtsS, info:
              dest.copyIntoKind AsgnS, info:
                dest.copyIntoKind DotX, info:
                  dest.copyIntoKind DerefX, info:
                    dest.addSymUse thisLocal, info
                  dest.addSymUse calleeFld, info
                  dest.addIntLit c.baseDepth, info
                dest.copyIntoKind CastX, info:
                  dest.copyIntoKind PtrT, info:
                    dest.addSymUse pool.symId(RootObjName), info
                  dest.addSymUse thisLocal, info
              dest.copyIntoKind AsgnS, info:
                dest.copyIntoKind DotX, info:
                  dest.copyIntoKind DotX, info:
                    dest.copyIntoKind DerefX, info:
                      dest.addSymUse thisLocal, info
                    dest.addSymUse callerFld, info
                    dest.addIntLit c.baseDepth, info
                  dest.addSymUse envFld, info
                  dest.addIntLit 0, info
                dest.copyIntoKind CastX, info:
                  dest.copyIntoKind PtrT, info:
                    dest.addSymUse pool.symId(RootObjName), info
                  dest.addSymUse thisLocal, info
              dest.copyIntoKind RetS, info:
                dest.copyIntoKind OconstrX, info:
                  dest.addSymUse pool.symId(ContinuationName), info
                  dest.copyIntoKind KvU, info:
                    dest.addSymUse fnFld, info
                    dest.copyIntoKind CastX, info:
                      dest.copyTree c.continuationProcImpl
                      dest.addSymUse stateToProcName(c, sym, 0), info
                  dest.copyIntoKind KvU, info:
                    dest.addSymUse envFld, info
                    dest.copyIntoKind CastX, info:
                      dest.copyIntoKind PtrT, info:
                        dest.addSymUse pool.symId(RootObjName), info
                      dest.addSymUse thisLocal, info
            dest.addDotToken()
          dest.copyIntoKind RetS, info:
            dest.copyIntoKind OconstrX, info:
              dest.addSymUse pool.symId(ContinuationName), info
              dest.copyIntoKind KvU, info:
                dest.addSymUse fnFld, info
                dest.copyIntoKind DotX, info:
                  dest.copyIntoKind DotX, info:
                    dest.copyIntoKind DerefX, info:
                      dest.addSymUse thisLocal, info
                    dest.addSymUse callerFld, info
                    dest.addIntLit c.baseDepth, info # super
                  dest.addSymUse fnFld, info
                  dest.addIntLit 0, info
              dest.copyIntoKind KvU, info:
                dest.addSymUse envFld, info
                dest.copyIntoKind CastX, info:
                  dest.copyIntoKind PtrT, info:
                    dest.addSymUse pool.symId(RootObjName), info
                  dest.addSymUse thisLocal, info
  dest.addParRi() # ProcS

  c.typeCache.closeScope()

proc registerParamsInTypecache*(c: var Context; sym: SymId; origParams: Cursor) =
  var n = origParams
  if n.isTagLit:
    n = sub(n)  # throwaway copy; bounds the walk under vpr
    while n.hasMore:
      assert isParamLike(n.substructureKind)
      n.into:
        let paramSym = n.symId
        skip n, SkipName # name
        skip n, SkipExport # exported
        skip n, SkipPragmas # pragmas
        c.typeCache.registerLocal(paramSym, ParamY, n)
        skip n, SkipType # type
        skip n, SkipValue # default value

proc patchParamList*(c: var Context; dest, init: var TokenBuf; sym: SymId;
                     paramsBegin, paramsEnd: int; origParams, pragmas: Cursor;
                     routine: Routine) =
  let info = readonlyCursorAt(dest, paramsBegin).info
  var retType = createTokenBuf(4)
  # The signature is nimsem's, so the result slot holds the Leng return type:
  # a `.raises` routine hands back its success tuple through it — or, when it
  # returns nothing, its `ErrorCode`, so it still gets a slot.
  block:
    var nimonyRet = createTokenBuf(4)
    # balanced span: raw copy keeps its seals
    for i in paramsEnd..<dest.len: nimonyRet.add dest[i]
    addLengReturnType(retType, beginRead(nimonyRet), pragmas, info)
  c.currentProc.resultIsTuple = beginRead(retType).typeKind == TupleT
  block:
    var t = createTokenBuf(8)
    t.addSubtree beginRead(retType)
    c.currentProc.resultSlotType = ensureMove t

  dest.shrink paramsBegin
  let thisParam = pool.symId(EnvParamName)
  dest.copyIntoKind ParamsU, info:
    init.addParLe AsgnS, info
    init.copyIntoKind DerefX, info:
      init.addSymUse thisParam, info
    init.addParLe OconstrX, info
    init.addSymUse coroTypeForProc(c, sym), info
    var n = origParams
    if n.kind != DotToken:
      n = sub(n) # peek walk, never left
      while n.hasMore:
        assert isParamLike(n.substructureKind)
        var field = SymId(0)
        var paramSym = SymId(0)
        var dupHook = NoSymId
        takeInto dest, n:
          paramSym = n.symId
          dest.takeTree n # name
          dest.takeTree n # exported
          let pragmas = n
          dest.takeTree n # pragmas
          field = localToFieldname(c, paramSym)
          # the frame owns a `sink` parameter as a plain `T` (#348)
          let fieldTyp = if n.typeKind == SinkT: n.childCursor else: n
          c.currentProc.localToEnv[paramSym] = EnvField(
            objType: coroTypeForProc(c, sym),
            field: field,
            pragmas: pragmas,
            typ: fieldTyp,
            def: -1,
            use: 0)
          c.typeCache.registerLocal(paramSym, ParamY, n)
          if paramOwner(routine, n) == poFrameCopy:
            dupHook = getHook(c.lifter[], attachedDup, n, info)
          c.hooks.trProctype(c, dest, n) # type
          dest.takeTree n # default value

        c.currentProc.constrFields.incl field
        init.copyIntoKind KvU, info:
          init.addSymUse field, info
          # A parameter the caller lends: the frame takes its own copy, which
          # the body destroys (`paramOwner`).
          if dupHook != NoSymId:
            init.copyIntoKind CallX, info:
              init.addSymUse dupHook, info
              init.addSymUse paramSym, info
          else:
            init.addSymUse paramSym, info

    dest.copyIntoKind ParamU, info:
      dest.addSymDef thisParam, info
      dest.addDotToken() # export
      dest.addDotToken() # pragmas
      dest.copyIntoKind PtrT, info:
        dest.addSymUse coroTypeForProc(c, sym), info
      dest.addDotToken() # default value

    n = beginRead(retType)
    if not isVoidType(n):
      dest.copyIntoKind ParamU, info:
        dest.addSymDef pool.symId(ResultParamName), info
        dest.addDotToken() # export
        dest.addDotToken() # pragmas
        dest.copyIntoKind PtrT, info:
          dest.copyTree retType
        dest.addDotToken() # default value
      c.currentProc.constrFields.incl pool.symId(ResultFieldName)
      init.copyIntoKind KvU, info:
        init.addSymUse pool.symId(ResultFieldName), info
        init.addSymUse pool.symId(ResultParamName), info
    dest.copyIntoKind ParamU, info:
      dest.addSymDef pool.symId(CallerParamName), info
      dest.addDotToken() # export
      dest.addDotToken() # pragmas
      dest.addSymUse pool.symId(ContinuationName), info
      dest.addDotToken() # default value
    init.copyIntoKind KvU, info:
      init.addSymUse pool.symId(CallerFieldName), info
      init.addSymUse pool.symId(CallerParamName), info
      init.addIntLit c.baseDepth, info # field is in superclass
    init.copyIntoKind KvU, info:
      init.addSymUse pool.symId(CalleeFieldName), info
      init.copyIntoKind CastX, info:
        init.copyIntoKind PtrT, info:
          init.addSymUse pool.symId(RootObjName), info
        init.addSymUse thisParam, info
      init.addIntLit c.baseDepth, info # field is in superclass

  # The `oconstr` and the `asgn` around it stay open: the frame's local
  # fields are not known yet — `escapingLocals` discovers them while the
  # body is transformed — and an `oconstr` may not be closed before every
  # field of the type is in it. `completeFrameConstr` finishes both.
  dest.addSymUse pool.symId(ContinuationName), info

# ---------------------------------------------------------------------
# Top-level coroutine decl transformer.
#
# Walks a single `(proc|iterator :sym ...)` decl. If the pragmas mark it
# as a coroutine (`.passive` proc, `.passive` iter, or `.closure` iter),
# runs the full state-machine pipeline:
#
#   1. patchParamList   — rewrite signature (this, result, caller params).
#   2. treIteratorBody  — NJ-eliminate jumps, split body into state procs.
#   3. emitFinalReturn  — terminating return after the body.
#   4. generateCoroutineType    — the coro frame type.
#   5. generateCoroutineHelpers — the init wrapper.
#
# Otherwise: passes through unchanged.
#
# `cps.nim` drives this proc for both flavours, installed on
# `Hooks.trCoroutine`.
# ---------------------------------------------------------------------

proc usesCapturedEnv(decl: Cursor): bool =
  ## Does this `.closure` iter read its captures through the frame's capture
  ## slot? Lambdalifting publishes that slot with the placeholder frame type
  ## (`publishFramePlaceholder`) exactly when the iter captures.
  result = false
  if decl.stmtKind != IteratorS: return
  result = tryLoadSym(coroEnvFieldForIter(decl.childCursor.symId)).status == LacksNothing

proc transformCoroutineDecl*(c: var Context; dest: var TokenBuf; n: var Cursor) =
  let kind =
    if n.stmtKind == IteratorS: IteratorY
    else: NoSym
  var currentProc = ProcContext(kind: IsNormal, cf: initTokenBuf(),
                                resultSlotType: initTokenBuf())
  swap(c.currentProc, currentProc)
  if usesCapturedEnv(n):
    c.currentProc.capturedEnvField = coroEnvFieldForIter(n.childCursor.symId)
  var init = createTokenBuf(20)
  let iter = n
  var paramsEnd = -1
  var paramsBegin = -1
  var origParams = default(Cursor)
  let procStart = dest.len # position of the head (addParLe may also emit a
                           # line-info suffix, so `dest.len - 1` would be off)
  dest.addParLe(n.cursorTagId, n.info) # ProcS etc.
  let procScopeStart = n
  n = sub(n)
  var isConcrete = true # assume it is concrete
  let sym = n.symId
  c.procStack.add(sym)
  var isCoroutine = false
  for i in 0..<BodyPos:
    if i == ParamsPos:
      origParams = n
      c.typeCache.openProcScope(sym, iter, n)
      paramsBegin = dest.len
    elif i == ReturnTypePos:
      paramsEnd = dest.len
    elif i == ProcPragmasPos:
      if (kind == IteratorY and hasPragma(n, ClosureP)) or hasPragma(n, PassiveP):
        isCoroutine = true
        c.currentProc.kind = (if kind == IteratorY: IsIterator else: IsPassive)
        c.currentProc.isClosureIter = kind == IteratorY and hasPragma(n, ClosureP)
        # Only concrete coroutines get lowered: their signature gets
        # the state-machine wrapper params and their tag becomes
        # `proc`. Generic templates pass through unchanged — only
        # their instances are coroutine-transformed.
        if isConcrete:
          if kind == IteratorY or iter.stmtKind == MethodS:
            # retag in place: `parLeToken` would reset an already-set jump.
            # A method's state proc is never dispatched to — its `init`
            # wrapper is what the vtable slot holds — so it stops being one.
            setTagAt(dest, procStart, cast[TagId](ProcS))
          patchParamList c, dest, init, sym, paramsBegin, paramsEnd, origParams, n,
                         asRoutine(iter)
      if isCoroutine and isConcrete:
        # The state machine returns a `Continuation` and cannot fail; the
        # error, if there is one, went into the frame's result slot.
        addPragmasWithoutRaises(dest, n)
        skip n
        continue
    elif i == TypevarsPos:
      isConcrete = n.substructureKind != TypevarsU
    # function declaration can have (delay) tag inside but it just
    # needs to change proctypes
    c.hooks.trProctype(c, dest, n)

  if isConcrete and isCoroutine:
    c.shouldPublish.add (sym: sym, start: procStart)
    treIteratorBody(c, dest, init, iter, sym)
    skip n # we used the body from the control flow graph
    # Emit implicit final return: deallocFrame + return caller
    emitFinalReturn(c, dest, NoLineInfo)
    dest.addParRi() # stmts
  elif isConcrete:
    registerParamsInTypecache(c, sym, origParams)
    if not n.isTagLit:
      dest.addSubtree n
      inc n
    else:
      coroTrSons(c, dest, n)
  else:
    takeTree dest, n
  dest.addParRi(n.endInfo) # ProcS
  n = procScopeStart; skip n
  discard c.procStack.pop()
  c.typeCache.closeScope()
  if isCoroutine and isConcrete:
    var coroTypes = move c.coroTypes
    generateCoroutineType(c, coroTypes, sym)
    c.coroTypes = move coroTypes
    generateCoroutineHelpers(c, dest, sym, iter)
    if c.currentProc.isClosureIter:
      generateFrameInit(c, dest, sym)
  swap(c.currentProc, currentProc)

# ---------------------------------------------------------------------
# Body-walking dispatcher — recursive `tr`
# ---------------------------------------------------------------------

proc coroTr*(c: var Context; dest: var TokenBuf; n: var Cursor) =
  case n.kind
  of DotToken, EofToken, Ident, SymbolDef,
     IntLit, UIntLit, FloatLit, CharLit, StrLit:
    takeTree dest, n
  of Symbol:
    if isProc(c, n.symId) and c.hooks.isPassiveProc(c, n.symId):
      dest.addSymUse coroWrapperProc(c, n.symId), n.info
      inc n
    elif isClosureIter(n.symId):
      # Post-lambdalifting an iter sym only ever appears in the fn slot
      # of a lambdalifting-emitted iter-value tupconstr. Rewrite to the
      # wrapper sym now that cps is about to generate it.
      dest.addSymUse coroWrapperProc(c, n.symId), n.info
      inc n
    else:
      let field = c.currentProc.localToEnv.getOrDefault(n.symId)
      if field.def != field.use or n.symId == c.currentProc.resultSym:
        let info = n.info
        let isResult = n.symId == c.currentProc.resultSym
        if isResult:
          dest.addParLe DerefX, info
        dest.copyIntoKind DotX, info:
          dest.copyIntoKind DerefX, info:
            dest.addSymUse pool.symId(EnvParamName), info
          dest.addSymUse field.field, info
        if isResult:
          dest.addParRi()
        inc n
      else:
        takeTree dest, n
  of UnknownToken:
    takeTree dest, n
  of TagLit:
    case n.stmtKind
    of LocalDecls - {ResultS}:
      trLocal c, dest, n
    of ResultS:
      if c.currentProc.kind == IsNormal:
        trLocal c, dest, n
      else:
        skip n
    of ProcS, FuncS, MethodS, ConverterS, IteratorS:
      c.hooks.trCoroutine(c, dest, n)
    of TypeS:
      let typeStart = dest.len
      var typeSym = SymId(0)
      takeInto dest, n: # TypeS tag
        if n.kind == SymbolDef:
          typeSym = n.symId
        takeTree dest, n # name
        takeTree dest, n # exported
        takeTree dest, n # typevars
        takeTree dest, n # pragmas
        c.hooks.trProctype(c, dest, n) # body
      if typeSym != SymId(0):
        var decl = createTokenBuf(dest.len - typeStart + 1)
        for i in typeStart..<dest.len: decl.add dest[i]
        c.loweredTypeDecls.add (sym: typeSym, decl: ensureMove decl)
    of EmitS:
      # operands are expressions: a body local that lives in the frame
      # is named through it
      coroTrSons(c, dest, n)
    of MacroS, TemplateS, BreakS, ContinueS,
      ForS, IncludeS, ImportS, FromimportS, ImportexceptS,
      ExportS, CommentS,
      PragmasS:
      takeTree dest, n
    of YldS:
      trYield c, dest, n
    of RetS, RaiseS:
      if c.currentProc.kind == IsNormal:
        coroTrSons(c, dest, n)
      else:
        trReturn c, dest, n
    of AsgnS:
      trAsgn c, dest, n
    of ScopeS:
      c.typeCache.openScope()
      coroTrSons(c, dest, n)
      c.typeCache.closeScope()
    of CoroforS:
      trCoroFor c, dest, n
    of CallS, CmdS, BlockS, IfS, WhenS, WhileS, CaseS,
        StmtsS, AlwaysS, PragmaxS, InclS, ExclS, IncS, DecS, ImportasS,
        ExportexceptS, DiscardS, TryS, UnpackdeclS,
        AssumeS, AssertS, InvariantS, CallstrlitS, InfixS, PrefixS,
        HcallS, StaticstmtS, BindS, MixinS, UsingS,
        AsmS, DeferS, LabS, JmpS, NoStmt:
      case n.exprKind
      of CallKinds - {DelayX}:
        trCall c, dest, n
      of DelayX:
        c.hooks.trDelay(c, dest, n)
      of Delay0X:
        c.hooks.trDelay0(c, dest, n)
      of SuspendX:
        c.hooks.trSuspend(c, dest, n)
      of TypeofX:
        takeTree dest, n
      of DotX, DdotX:
        # The selector is a field identity, not a value use. It can share a
        # SymId with a lifted local or parameter of the same spelling; running
        # it through `coroTr` would replace the field name with an environment
        # access and produce malformed `(dot obj (dot ...))` NIF.
        takeInto dest, n:
          coroTr c, dest, n
          takeTree dest, n # field
          if n.hasMore: takeTree dest, n # optional inheritance depth
          if n.hasMore: takeTree dest, n # optional private-access token
      of ErrX, SufX, AtX, DerefX, PatX, ParX, HconvX, ConvX,
          AddrX, NilX, InfX, NeginfX, NanX, FalseX,
          TrueX, AndX, OrX, XorX, NotX, NegX, SizeofX, CanFormCyclesX, SupportsCopyMemX,
          AlignofX, OffsetofX, OconstrX, AconstrX,
          BracketX, CurlyX, CurlyatX, OvfX, AddX, SubX, SuccX, PredX,
          MulX, DivX, ModX, ShrX, ShlX, BitandX, BitorX,
          BitxorX, BitnotX, EqX, NeqX, LeX, LtX, CastX,
          CchoiceX, OchoiceX, PragmaxX, QuotedX,
          HderefX, HaddrX, NewrefX, NewobjX,
          TupX, TupconstrX, SetconstrX, TabconstrX,
          AshrX, BaseobjX, DconvX, CompilesX, StaticX,
          DeclaredX, DefinedX, AstToStrX, BindSymX, BindSymNameX, InstanceofX,
          HighX, LowX, UnpackX, FieldsX, FieldpairsX,
          EnumtostrX, IsmainmoduleX, InstantiationinfoX, DefaultobjX,
          DefaulttupX, DefaultdistinctX, ExprX, DoX,
          ArratX, TupatX, PlussetX, MinussetX, MulsetX,
          XorsetX, EqsetX, LesetX, LtsetX, InsetX,
          CardX, EmoveX, DestroyX, DupX, CopyX,
          WasmovedX, SinkhX, TraceX,
          InternalTypeNameX, InternalFieldPairsX,
          FailedX, IsX, EnvpX, KvX, ToClosureX, PluginCallX, NoExpr:
        if n.typeKind == ProctypeT:
          c.hooks.trProctype(c, dest, n)
        else:
          case n.stmtKind
          of JmpS:
            # Two different `jmp`s meet here. The CPS state machine's own
            # carries an integer state id (this pass and `togoto` produce
            # it); the structured Nimony one carries a label symbol and is
            # `xelim`'s short-circuit lowering, which must survive to Leng
            # untouched (`doc/final_ir.md`).
            if n.childCursor.kind == IntLit:
              n.into:
                gotoNextState(c, dest, int(n.intVal), n.info)
                inc n
            else:
              takeTree dest, n
          of LabS:
            if n.childCursor.kind == IntLit:
              dest.addParRi() # close stmts
              dest.addParRi() # close proc decl
              n.into:
                newLocalProc c, dest, int(n.intVal), c.procStack[^1]
                inc n
            else:
              takeTree dest, n
          else:
            # Not an `elif` branch of the `case` above: nimony's own `case`
            # takes `of` and `else` and nothing else, so an `elif` here is
            # dropped on the floor — which is exactly how this guard, written
            # as one, silently unmade `coroTr` in the self-hosted hexer. See
            # `semCaseImpl`, which now rejects the form instead.
            if n.substructureKind == KvU:
              # `(kv FIELD value)` object-constructor pair: the key is a
              # field identity, not a value use. It can share a SymId with a
              # lifted local of the same spelling — sem's `name.N` numbering
              # makes that ordinary — and running it through `coroTr` would
              # replace the field name with a frame access, leaving lengc to
              # report "expected field name but got: (dot …)". Take the key
              # verbatim and rewrite only the value(s). This is the `DotX` /
              # `DdotX` selector guard above in its other position, and the
              # twin of `lambdalifting`'s `trKv` / `treKv`. A `KvX` table key
              # is a real value use, so it stays in `coroTrSons`.
              copyInto dest, n:
                dest.takeTree n # key (field identity — never rewrite)
                while n.hasMore:
                  coroTr(c, dest, n)
            else:
              coroTrSons(c, dest, n)
  else:
    bug "unexpected ')' inside"
