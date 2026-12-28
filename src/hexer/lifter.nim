#
#
#           Hexer Compiler
#        (c) Copyright 2025 Andreas Rumpf
#
#    See the file "license.txt", included in this
#    distribution, for details about the copyright.
#

##[

The lifter "lifts" a hook like `=destroy` or `=copy` from type `T`
to type `(T, T)`, etc.

]##

import std/[assertions, tables, hashes, sets, strutils, syncio]

when defined(nimony):
  {.feature: "lenientnils".}
include ".." / lib / nifprelude
include ".." / lib / compat2
import ".." / lib / [nifindexes, symparser, treemangler]
import ".." / nimony / [nimony_model, decls, programs, typenav, expreval, xints, builtintypes, typekeys, typeprops]
import closuretypes

proc isMutFirstParam*(destroyProc: SymId): bool =
  result = false
  let res = tryLoadSym(destroyProc)
  if res.status == LacksNothing:
    let routine = asRoutine(res.decl)
    var params = routine.params
    inc params
    let firstParam = asLocal(params)
    if firstParam.typ.typeKind in {MutT, OutT}:
      result = true

type
  TypeCursor = Cursor

  GenHookRequest = object
    sym: SymId
    typ: TypeCursor
    op: AttachedOp
    cellOp: bool ## `--mm:orc`: the cell operation of the ref type `typ`

  LiftingCtx* = object
    dest*: TokenBuf
    errorInstances*: HashSet[SymId]
      ## generic hook instances the frontend found `.error` (derefs), not
      ## yet in a declaration `tryLoadSym` could show
    op: AttachedOp
    routineKind: SymKind
    calledErrorHook: NifLineInfo
    calledErrorHookSet: bool
      ## the flag for `.error` propagation. `calledErrorHook` only carries
      ## the position for the message; it may legitimately be `NoLineInfo`
      ## (an index-jumped decl load cannot resolve its relative line infos),
      ## so info-validity must not double as the flag.
    info: NifLineInfo
    requests: seq[GenHookRequest]
    structuralTypeToHook: array[AttachedOp, Table[string, SymId]]
    nominalTypeToHook: array[AttachedOp, Table[SymId, SymId]]
    hookNames: Table[string, int]
    thisModuleSuffix: string
    bits*: int
    frontendHooks*: ref Table[SymId, HooksPerType]
      ## Hooks not yet embedded in a type's pragmas. The lifter reads this
      ## table and caches every hook it forges for a nominal type there, so
      ## the next lookup finds it instead of generating a second symbol. A
      ## `{.cyclic.}` group hands all its members the same table (the cyclic
      ## code lives in `semmain`, not here); every other module gets its own.
    closureTuples: seq[TokenBuf]
      ## the lowered shapes handed to `requestLifting`, which keeps cursors
      ## into them: they must live as long as the context does
    cycles*: bool
      ## `--cycles`: the runtime collects cycles (it says `{.enableTrace.}`,
      ## see `NifConfig.cycles`). Refs carry the collector's header word, hooks
      ## follow the protocol of `lib/std/system/orc.nim` and `=trace` is lifted.
    cyclicRefs: Table[string, bool] ## `canFormCycle` per ref type
    tracedTypes: Table[SymId, bool]  ## `needsTrace` per nominal type
    cellOps: Table[string, SymId]    ## the cell operation per ref type

# A `.closure` proctype is hooked as the (fn, env) pair it is at runtime
# (`closuretypes.loweredClosureType`): in the frontend, before lambdalifting,
# just like in hexer for the type of a foreign decl. This is Nim's
# `accessEnv`: the env is a `ref RootObj` whose `=destroy` and `=trace`
# dispatch dynamically, so the hook never needs the env's real type.

proc loweredOf(c: var LiftingCtx; typ: TypeCursor): TypeCursor =
  ## `closuretypes.loweredClosureType`, kept alive in `c.closureTuples`.
  c.closureTuples.add loweredClosureType(typ)
  result = cursorAt(c.closureTuples[c.closureTuples.len-1], 0)

# Phase 1: Determine if the =hook is trivial:

when not defined(nimony):
  proc isTrivial*(c: var LiftingCtx; typ: TypeCursor): bool

proc isGenericHook(hookSym: SymId): bool =
  ## Check if a hook is generic (has type parameters)
  let res = tryLoadSym(hookSym)
  if res.status == LacksNothing:
    let r = asRoutine(res.decl)
    result = r.typevars.substructureKind == TypevarsU
  else:
    result = false

proc loadHook(c: var LiftingCtx; op: AttachedOp; s: SymId): SymId =
  result = c.nominalTypeToHook[op].getOrDefault(s)
  if result == SymId(0):
    # Check frontend hooks first (for current module during derefs pass)
    if c.frontendHooks != nil and c.frontendHooks[].hasKey(s):
      result = c.frontendHooks[].getOrQuit(s).a[op]
    if result == SymId(0):
      result = tryLoadHook(op, s)
    if result != SymId(0):
      # Filter out generic hooks - they need instantiation first
      if isGenericHook(result):
        result = SymId(0)
      else:
        c.nominalTypeToHook[op][s] = result

proc hasDestroyHook*(c: var LiftingCtx; typ: TypeCursor): bool =
  ## Specifically checks whether `typ` has a `=destroy` hook reachable.
  ## Unlike `isTrivial`, this does not depend on the lifter's current
  ## `c.op` (which floats with each `getHook` call), so it is safe to
  ## call from the duplifier mid-pass without risk of misclassifying
  ## types that define `=destroy` but no `=dup`/`=copy` (e.g. TokenBuf).
  if typ.kind == Symbol:
    let s = typ.symId
    if c.nominalTypeToHook[attachedDestroy].hasKey(s):
      return true
    if c.frontendHooks != nil and c.frontendHooks[].hasKey(s):
      if c.frontendHooks[].getOrQuit(s).a[attachedDestroy] != SymId(0):
        return true
    if tryLoadHook(attachedDestroy, s) != SymId(0):
      return true
    let saved = c.op
    c.op = attachedDestroy
    result = not isTrivial(c, typ)
    c.op = saved
  else:
    let saved = c.op
    c.op = attachedDestroy
    result = not isTrivial(c, typ)
    c.op = saved

proc lookupHookSym(c: var LiftingCtx; op: AttachedOp; s: SymId): SymId =
  result = SymId(0)
  if c.frontendHooks != nil and c.frontendHooks[].hasKey(s):
    result = c.frontendHooks[].getOrQuit(s).a[op]
  if result == SymId(0):
    result = tryLoadHook(op, s)

proc isErrorHook(c: LiftingCtx; s: SymId): bool =
  if s == SymId(0): return false
  if s in c.errorInstances: return true
  let res = tryLoadSym(s)
  if res.status == LacksNothing:
    let r = asRoutine(res.decl)
    return hasPragma(r.pragmas, ErrorP)
  return false

proc hasUserCopyHook(c: var LiftingCtx; s: SymId): bool =
  ## A user `=copy`/`=dup`/`=sink` makes the type non-trivial even without a
  ## `=destroy` (a no-op one is lifted), else copies would never reach it.
  for op in [attachedDup, attachedCopy, attachedSink]:
    if lookupHookSym(c, op, s) != SymId(0):
      return true
  result = false

proc isWrittenHook(s: SymId): bool =
  ## Not one of ours: `genProcDecl` marks them `(lifted)`. One still queued
  ## cannot be loaded yet, every written one can.
  if s == SymId(0): return false
  let res = tryLoadSym(s)
  result = res.status == LacksNothing and res.decl.symKind.isRoutine and
    not hasPragma(asRoutine(res.decl).pragmas, LiftedP)

proc hasHook(c: var LiftingCtx; s: SymId): bool =
  result = c.nominalTypeToHook[c.op].hasKey(s) or
           lookupHookSym(c, c.op, s) != SymId(0)
  if not result and c.op in {attachedCopy, attachedDup}:
    # The sibling hook (`=copy` ↔ `=dup`) being `.error` means the user
    # forbade copying. Treat the type as non-trivial so the lifter
    # synthesizes a hook for `c.op` and `genProcDecl`'s sibling check
    # propagates `.error` into it. Without this, a type with only field-
    # trivial layout and only `.error =copy` would silently bit-copy
    # through assignment.
    let siblingOp = if c.op == attachedCopy: attachedDup else: attachedCopy
    let sibling = lookupHookSym(c, siblingOp, s)
    # a written `=copy` without a `=dup`: the derived `=dup` calls it (#3090)
    result = isErrorHook(c, sibling) or (c.op == attachedDup and isWrittenHook(sibling))
  elif not result and c.op == attachedDestroy:
    result = hasUserCopyHook(c, s)

proc siblingHookError(c: var LiftingCtx; typ: TypeCursor;
                      siblingOp: AttachedOp): (bool, NifLineInfo) =
  ## Returns (true, the sibling `=copy`/`=dup` hook's `name.info`) if it is
  ## marked `.error` for the (nominal) type `typ`. The info may be
  ## `NoLineInfo` even when the flag is true (index-jumped decl loads have
  ## no resolvable line infos).
  result = (false, NoLineInfo)
  if not (typ.isSymbol or typ.isSymbolDef):
    return
  let siblingSym = lookupHookSym(c, siblingOp, typ.symId)
  if not isErrorHook(c, siblingSym):
    return
  let res = tryLoadSym(siblingSym)
  let r = asRoutine(res.decl)
  result = (true, r.name.info)

proc getCompilerProc(c: var LiftingCtx; name: string): SymId =
  result = pool.symId(name & ".0." & SystemModuleSuffix)

# Cycle analysis (`--mm:orc`), after Nim's `types.canFormAcycle`.
#
# Two different questions, answered by one walk over the type graph:
#
# * `canFormCycle(ref T)`: can a cell of type `T` be part of a cycle, i.e. can
#   `T` reach a `ref T` again? Then its `=destroy` registers candidate roots and
#   its `=trace` pushes it for the collector. Conservative where the static type
#   does not tell: an inheritable object (a subclass may add the edge back) and
#   a closure (the environment may hold anything) count as cyclic.
# * `needsTrace(T)` (the library's `canFormCycles(T)`): does a value of type `T` own a ref the collector must
#   follow? That is: does it contain a `ref U` with `canFormCycle(ref U)`.
#   A value that cannot itself be part of a cycle may still hold the only edge
#   into one (a field of a cyclic object of type `seq[Node]`).
#
# What the walk follows is exactly what `=trace` visits, so the two cannot
# disagree: owned fields, tuple and array elements, the base object -- never a
# `.cursor` field (it owns nothing: tracing it would subtract an edge that is
# not counted in `rc`, and the collector would free a live object) and never a
# raw `ptr`, except below a type with a hand-written `=trace` (`seq`'s buffer):
# such a hook says the pointer is owned and it traces the pointee itself.
# `{.acyclic.}` on a type cuts the walk there.

proc isUserTrace(hook: SymId): bool =
  ## A hand-written `=trace` (`=trace.0.m`), not one the lifter synthesized
  ## (`=trace_<key>.0.m`).
  let name = pool.symBasename(hook)
  result = name.startsWith("=trace") and (name.len == 6 or name[6] != '_')

proc hasUserTrace(c: var LiftingCtx; s: SymId): bool =
  let hook = lookupHookSym(c, attachedTrace, s)
  result = hook != SymId(0) and isUserTrace(hook)

proc resolveAliases(t: TypeCursor): TypeCursor =
  ## Follows `type A = B` chains to the first symbol whose declaration is not
  ## itself just another symbol.
  result = t
  var counter = 20
  while counter > 0 and result.isSymbol:
    dec counter
    let res = tryLoadSym(result.symId)
    if res.status != LacksNothing: break
    let decl = asTypeDecl(res.decl)
    if decl.kind != TypeY or not decl.body.isSymbol: break
    result = decl.body

proc refTarget(refType: TypeCursor): SymId =
  ## The identity of what `refType` points to: the pointee's symbol
  ## (`ref NodeObj`, `Node = ref NodeObj`), or for `Node = ref object ...` the
  ## ref type's own symbol since its object has none. `NoSymId` for an
  ## anonymous structural `ref (object ...)`, which cannot be recursive.
  result = NoSymId
  var t = resolveAliases(refType)
  var owner = NoSymId
  if t.isSymbol:
    owner = t.symId
    t = toTypeImpl(t)
  if t.typeKind == RefT:
    let elem = resolveAliases(t.childCursor)
    result = if elem.isSymbol: elem.symId else: owner

proc isAcyclicDecl(decl: TypeDecl): bool {.inline.} =
  hasPragma(decl.pragmas, AcyclicP)

type
  CycleWalk = object
    target: SymId    ## `canFormCycle`: the pointee identity to find again;
                     ## `NoSymId` for `needsTrace`
    visited: seq[(SymId, bool)]

proc canFormCycle(c: var LiftingCtx; refType: TypeCursor): bool

proc walksToCycle(c: var LiftingCtx; w: var CycleWalk; t: TypeCursor; followPtr: bool;
                  plain: bool; owned = false): bool
  ## `plain`: whether the walk crossed a reference that is not `owned`. Owning
  ## edges are move-only and so form a forest (RFC #575): a cycle back to the
  ## target is only possible if it contains a non-owned edge. Owned edges must
  ## still be followed as a cycle can pass through them (`A.owned -> B`,
  ## `B.plain -> A`). `owned`: the edge `t` spells is wrapped in `(owned ...)`.

proc walksToCycleObj(c: var LiftingCtx; w: var CycleWalk; body: TypeCursor; followPtr, plain: bool): bool =
  ## `body` is an `(object ...)`.
  result = false
  var n = body
  n = sub(n) # into the object; bounds the walk
  let parent = n
  if parent.kind != DotToken and walksToCycle(c, w, parent, followPtr, plain):
    return true
  skip n
  var iter = initObjFieldIter()
  while nextField(iter, n):
    let field = takeLocal(n, SkipFinalParRi)
    if field.kind in {FldY, GfldY} and not hasPragma(field.pragmas, CursorP):
      if walksToCycle(c, w, field.typ, followPtr, plain):
        return true

proc walksToCycleRef(c: var LiftingCtx; w: var CycleWalk; refType: TypeCursor; followPtr, plain, owned: bool): bool =
  let plain = plain or not owned
  if w.target == NoSymId:
    # `needsTrace`: this is an edge; it matters iff its target is cyclic
    result = canFormCycle(c, refType)
  elif refTarget(refType) == w.target:
    result = plain
  else:
    let impl = toTypeImpl(resolveAliases(refType))
    result = walksToCycle(c, w, impl.childCursor, followPtr, plain)

proc walksToCycle(c: var LiftingCtx; w: var CycleWalk; t: TypeCursor; followPtr: bool;
                  plain: bool; owned = false): bool =
  result = false
  if t.isSymbol:
    let s = t.symId
    # `plain` is part of the key: a type first reached only via owned edges
    # must be revisited when it is also reachable via a plain edge.
    let key = (s, plain or not owned)
    if key in w.visited: return false
    w.visited.add key
    let res = tryLoadSym(s)
    if res.status != LacksNothing: return false
    let decl = asTypeDecl(res.decl)
    if decl.kind != TypeY or isAcyclicDecl(decl): return false
    let body = decl.body
    case body.typeKind
    of RefT:
      result = walksToCycleRef(c, w, t, followPtr, plain, owned)
    of ObjectT:
      # a subclass can add the edge back that this class lacks:
      if hasRtti(s): return true
      result = walksToCycleObj(c, w, body, followPtr or hasUserTrace(c, s), plain)
    else:
      result = walksToCycle(c, w, body, followPtr, plain, owned)
    return result

  case t.typeKind
  of RefT:
    result = walksToCycleRef(c, w, t, followPtr, plain, owned)
  of PtrT, UarrayT:
    result = followPtr and walksToCycle(c, w, t.childCursor, followPtr, plain)
  of ObjectT:
    result = walksToCycleObj(c, w, t, followPtr, plain)
  of SinkT, ArrayT, DistinctT:
    result = walksToCycle(c, w, t.childCursor, followPtr, plain, owned)
  of OwnedT:
    result = walksToCycle(c, w, t.childCursor, followPtr, plain, owned = true)
  of TupleT, ClosureTupleT:
    var tup = t
    tup = sub(tup)
    while tup.hasMore:
      if walksToCycle(c, w, getTupleFieldType(tup), followPtr, plain):
        return true
      skip tup
  of RoutineTypes:
    # The environment of a closure is a `ref RootObj`: it may hold anything.
    # Any spelling of it, lowered or not, so the frontend and hexer agree.
    # That of an `owned` closure is acyclic by contract, checked where the
    # closure is formed (RFC #575).
    result = isClosureValueType(t) and not owned
  else:
    result = false

proc canFormCycle(c: var LiftingCtx; refType: TypeCursor): bool =
  ## Can a cell of type `refType` be part of a cycle? See above.
  if not c.cycles: return false
  let key = mangle(refType, Frontend, c.bits)
  if c.cyclicRefs.hasKey(key):
    return c.cyclicRefs.getOrQuit(key)
  # break recursion through `needsTrace` walks: assume acyclic while computing
  c.cyclicRefs[key] = false
  result = false
  var t = resolveAliases(refType)
  var acyclic = false
  if t.isSymbol:
    let res = tryLoadSym(t.symId)
    if res.status == LacksNothing:
      let decl = asTypeDecl(res.decl)
      acyclic = decl.kind == TypeY and isAcyclicDecl(decl)
    t = toTypeImpl(t)
  if not acyclic and t.typeKind == RefT:
    var w = CycleWalk(target: refTarget(refType))
    if w.target != NoSymId:
      result = walksToCycle(c, w, t.childCursor, false, false)
  c.cyclicRefs[key] = result

proc ownedClosureEnvCulprit*(c: var LiftingCtx; envRef: TypeCursor): Cursor =
  ## RFC #575: an `owned` closure promises that its environment cannot be part
  ## of a cycle, which the classification above relies on. Answers the field
  ## of the environment `envRef` (a `ref` to the lifted environment object)
  ## through which a cycle is possible, or a nil cursor. The environment
  ## derives from the empty `RootObj` but is final, so its own RTTI does not
  ## count.
  result = default(Cursor)
  let target = refTarget(envRef)
  if target == NoSymId: return
  let res = tryLoadSym(target)
  if res.status != LacksNothing: return
  let decl = asTypeDecl(res.decl)
  if decl.kind != TypeY or decl.body.typeKind != ObjectT: return
  var n = decl.body
  n = sub(n)
  skip n # the `RootObj` base
  var iter = initObjFieldIter()
  while nextField(iter, n):
    let field = takeLocal(n, SkipFinalParRi)
    if field.kind in {FldY, GfldY} and not hasPragma(field.pragmas, CursorP):
      var w = CycleWalk(target: target)
      if walksToCycle(c, w, field.typ, false, false):
        return field.name

proc needsTrace(c: var LiftingCtx; typ: TypeCursor): bool =
  ## Does a value of type `typ` own a ref the cycle collector must follow?
  if not c.cycles: return false
  if typ.isSymbol and c.tracedTypes.hasKey(typ.symId):
    return c.tracedTypes.getOrQuit(typ.symId)
  var w = CycleWalk(target: NoSymId)
  result = walksToCycle(c, w, typ, false, false)
  if typ.isSymbol:
    c.tracedTypes[typ.symId] = result

proc needsTraceOf*(c: var LiftingCtx; typ: TypeCursor): bool =
  ## `canFormCycles(T)` in the library (see `derefs`): the same answer the
  ## lifted `=trace` hooks are built from.
  needsTrace(c, typ)

proc elemHasRtti(refType: TypeCursor): bool =
  ## `ref T` with `T` in an inheritance hierarchy: its cells can be reached
  ## through a static type other than this one.
  let t = resolveAliases(refType)
  if t.isSymbol:
    let impl = toTypeImpl(t)
    if impl.typeKind == RefT:
      let elem = resolveAliases(impl.childCursor)
      if elem.isSymbol:
        result = hasRtti(elem.symId)
      else:
        # `Node = ref object of Base`
        result = hasRtti(t.symId)
    else:
      result = false
  elif t.typeKind == RefT:
    let elem = resolveAliases(t.childCursor)
    result = elem.isSymbol and hasRtti(elem.symId)
  else:
    result = false

proc isTrivialForFields(c: var LiftingCtx; n: Cursor): bool =
  var n = n
  var iter = initObjFieldIter()
  while nextField(iter, n):
    let field = takeLocal(n, SkipFinalParRi)
    if field.kind in {FldY, GfldY}:
      # `{.cursor.}` fields are non-owning aliases — they're trivially
      # bit-copied/discarded by the auto-derived hooks (see
      # `unravelObjField`). Treat them as trivial here so an object
      # whose only destructor-relevant field is `{.cursor.}` doesn't
      # need a non-empty `=destroy`/`=wasMoved` synthesised for it —
      # which would trip the "empty hook created" assertion in
      # `genProcDecl`.
      if hasPragma(field.pragmas, CursorP):
        continue
      if not isTrivial(c, field.typ):
        return false
    else:
      skip n
  return true

proc isTrivialObjectBody(c: var LiftingCtx; body: Cursor): bool =
  var n = body
  if n.typeKind in {RefT, PtrT}:
    inc n
  n = sub(n) # skip `(object` token; bound the walk, `n` is a copy

  let baseType = inheritedObjectType(n)
  skip n # skip basetype
  if n.hasMore and n.kind != DotToken:
    result = isTrivialForFields(c, n)
  else:
    result = true
  if result:
    if baseType.kind == DotToken:
      result = true
    else:
      result = isTrivial(c, baseType)

proc isTrivialTypeDecl(c: var LiftingCtx; n: Cursor): bool =
  let r = asTypeDecl(n)
  assert(not r.isGeneric)
  case r.body.typeKind
  of PtrT:
    result = true
  of RefT:
    result = false
  of ObjectT:
    result = isTrivialObjectBody(c, r.body)
    if result and hasRtti(r.pragmas):
      if c.op == attachedWasMoved:
        # We set the RTTI field in `=wasMoved` so objects with a vtable are not trivial.
        result = false
      elif c.op == attachedDestroy:
        # A value of an inheritable type may really be a derived object that
        # owns resources, and its `=destroy` is a method: the destroy has to
        # be dispatched through the vtable even when this class itself has
        # nothing to release. `RootObj` is the case that matters: a closure's
        # environment is `(ref RootObj)` to everyone but its maker, and
        # treating `RootObj` as trivial freed the env block without ever
        # running the env's own destructor — every captured string, ref or
        # resource leaked. The synthesized `=destroy_RootObj` is an empty
        # method; the vtable slot is the point.
        result = false
  of DistinctT:
    # A `distinct T` with no hooks of its own inherits the triviality of its
    # base type: `distinct string` is non-trivial (it owns the same heap
    # buffer) and needs the base type's `=destroy`/`=dup`. Without this the
    # `else` branch below treated every named distinct as trivial, so the
    # duplifier moved instead of copied — a use-after-free for resource types.
    result = isTrivial(c, r.body.childCursor)
  of ProctypeT:
    # `type Cb = proc() {.closure.}`: the alias of a closure value owns an env
    result = not isClosureProcType(r.body)
  of OwnedT:
    result = isTrivial(c, r.body)
  else:
    result = true

proc isTrivial*(c: var LiftingCtx; typ: TypeCursor): bool =
  if c.op == attachedTrace:
    # `=trace` visits the refs the cycle collector follows and nothing else: a
    # `string` has a `=destroy` but nothing to trace.
    return not needsTrace(c, typ)
  if c.op == attachedSink:
    # a `=sink` not provided is `=destroy` plus `copyMem` (spec, "`=sink`
    # hook"), so it is trivial exactly when `=destroy` is
    c.op = attachedDestroy
    result = isTrivial(c, typ)
    c.op = attachedSink
    return result
  if typ.kind == Symbol:
    let res = tryLoadSym(typ.symId)
    if res.status == LacksNothing:
      if hasHook(c, typ.symId): return false
      return isTrivialTypeDecl(c, res.decl)
    else:
      bug "could not load: " & pool.symString(typ.symId)

  case typ.typeKind
  of IntT, UIntT, FloatT, BoolT, CharT, PtrT,
     MutT, OutT, SetT,
     EnumT, HoleyEnumT, AnumT, VoidT, AutoT, SymkindT,
     CstringT, PointerT, OrdinalT,
     UarrayT, VarargsT, RangetypeT, TypedescT,
     RoutineTypes:
    # ItertypeT (part of RoutineTypes) is currently lowered to an opaque
    # pointer (see nifcgen.trType), so trivial. When we promote
    # `Iterator[T]` to a managed ref envelope, ItertypeT needs to split out
    # of this branch and flip to `result = false` so destructor hooks run.
    # An un-rewritten `.closure` proctype is the (fn, env) pair: not trivial.
    result = not isClosureProcType(typ)
  of RefT:
    result = false
  of LentT:
    result = true # lent types are borrowed; no hooks needed
  of ErrT:
    # The type of an erroneous expression (`typenav.getType` of `(err)`), such
    # as a temp xelim binds a discarded `(err)` to. The module is rejected
    # once its errors are reported; nothing runs a hook for it.
    result = true
  of SinkT, ArrayT:
    result = isTrivial(c, typ.childCursor)
  of OwnedT:
    # the owning edge cannot be copied, only moved (RFC #575):
    result = c.op notin {attachedCopy, attachedDup} and isTrivial(c, typ.childCursor)
  of ObjectT:
    result = isTrivialObjectBody(c, typ)
  of TupleT, ClosureTupleT:
    var tup = typ
    tup = sub(tup)  # throwaway copy; bounds the walk under vpr
    while tup.hasMore:
      let field = getTupleFieldType(tup)
      if not isTrivial(c, field):
        return false
      skip tup
    result = true
  of NoType, NiltT, OrT, AndT, NotT, ConceptT, DistinctT, StaticT, InvokeT,
     TypekindT, UntypedT, TypedT, PluginCallT:
    # `PluginCallT` is frontend-only: a deferred plugin call is resolved by
    # every instantiation, and only instantiations reach hexer.
    echo "isTrivial: ", toString(typ, false)
    bug "bug in isTrival computation"

# Phase 2: Do the lifting

proc genCallHook(c: var LiftingCtx; s: SymId; paramA, paramB: TokenBuf; forceStatic = false) =
  # forceStatic=true generates (proccall fn args...) for static dispatch;
  # otherwise generates (call fn args...)
  let callKind = if forceStatic: ProccallX else: CallX
  copyIntoKind c.dest, callKind, c.info:
    copyIntoSymUse c.dest, s, c.info
    case c.op
    of attachedWasMoved:
      if paramA[0].kind == Symbol:
        # &*param cancel out to `param`:
        copyTree c.dest, paramA
      else:
        copyIntoKind c.dest, HaddrX, c.info:
          copyTree c.dest, paramA
    of attachedDestroy:
      if isMutFirstParam(s):
        copyIntoKind c.dest, HaddrX, c.info:
          copyTree c.dest, paramA
      else:
        copyTree c.dest, paramA
    of attachedDup:
      copyTree c.dest, paramB
    of attachedTrace:
      if paramA[0].kind == Symbol:
        # &*param cancel out to `param`:
        copyTree c.dest, paramA
      else:
        copyIntoKind c.dest, HaddrX, c.info:
          copyTree c.dest, paramA
      copyTree c.dest, paramB
    of attachedCopy, attachedSink:
      if paramA[0].kind == Symbol:
        copyTree c.dest, paramA
      else:
        copyIntoKind c.dest, HaddrX, c.info:
          copyTree c.dest, paramA
      copyTree c.dest, paramB

proc genTrivialOp(c: var LiftingCtx; paramA, paramB: TokenBuf) =
  case c.op
  of attachedDestroy, attachedWasMoved: discard
  of attachedCopy, attachedSink, attachedDup:
    copyIntoKind c.dest, AsgnS, c.info:
      copyTree c.dest, paramA
      copyTree c.dest, paramB
  of attachedTrace: discard

proc generateHookName(c: var LiftingCtx; prefix, key: string): string =
  result = prefix & "_" & key
  var counter = addr c.hookNames.mgetOrPut(result, -1)
  counter[] += 1
  result.add '.'
  result.addInt counter[]
  result.add '.'
  result.add c.thisModuleSuffix

proc rememberFrontendHook(c: var LiftingCtx; op: AttachedOp; s: SymId;
                          hook: SymId) =
  ## Cache a forged hook in the frontend table, which is what `loadHook`
  ## consults before a type's pragmas exist. `mgetOrPut` rather than `[]`:
  ## this runs in the compiler's own sem pass, where `Table.[]` is `.raises`
  ## and no handler is in scope.
  if c.frontendHooks != nil and hook != SymId(0):
    c.frontendHooks[].mgetOrPut(s, HooksPerType()).a[op] = hook

proc requestLifting(c: var LiftingCtx; op: AttachedOp; t: TypeCursor): SymId =
  if (t.isSymbol or t.isSymbolDef):
    result = loadHook(c, op, t.symId)
    if result != SymId(0):
      return result

  let key = mangle(t, Frontend, c.bits)
  result = c.structuralTypeToHook[op].getOrDefault(key)
  if result == SymId(0):
    let name = generateHookName(c, "=" & hookName(op), key)
    result = pool.symId(name)
    # Check if this hook already exists (e.g., generated by frontend)
    let existing = tryLoadSym(result)
    if existing.status == LacksNothing:
      # Hook already exists, don't regenerate
      c.structuralTypeToHook[op][key] = result
    else:
      c.requests.add GenHookRequest(sym: result, typ: t, op: op)
      c.structuralTypeToHook[op][key] = result
  # Cache the symbol in the frontend table so every later lookup for this type
  # finds it — the next `getHook` in this module, and any other module sharing
  # the table. For RTTI classes that agreement is required: dispatch goes
  # through the class's vtable, which must name the very symbol its consumers
  # call ("method `=destroy_...` not found in class" otherwise).
  if (t.isSymbol or t.isSymbolDef):
    c.rememberFrontendHook(op, t.symId, result)

proc maybeCallHook(c: var LiftingCtx; s: SymId; paramA, paramB: TokenBuf; forceStatic = false) =
  ## forceStatic=true generates static dispatch for parent hook calls
  if s != NoSymId:
    let res = tryLoadSym(s)
    if res.status == LacksNothing:
      let r = asRoutine(res.decl)
      if hasPragma(r.pragmas, ErrorP) or s in c.errorInstances:
        c.calledErrorHook = r.name.info
        c.calledErrorHookSet = true
    if c.op == attachedDup:
      copyIntoKind c.dest, AsgnS, c.info:
        copyTree c.dest, paramA
        genCallHook c, s, paramA, paramB, forceStatic
    else:
      genCallHook c, s, paramA, paramB, forceStatic

proc isCyclicCell(c: var LiftingCtx; refType: Cursor): bool {.inline.} =
  c.cycles and (canFormCycle(c, refType) or elemHasRtti(refType))

proc isOwnedAcyclicRef(c: var LiftingCtx; owned: TypeCursor): bool =
  ## `owned ref T` whose cell cannot form a cycle.
  let base = toTypeImpl(owned.childCursor)
  result = base.typeKind == RefT and not isCyclicCell(c, owned.childCursor)

proc lift(c: var LiftingCtx; typ: TypeCursor): SymId =
  # Goal: We produce a call to some function. Maybe this function must be
  # synthesized, if so this will be done by calling `requestLifting`.
  if isTrivial(c, typ):
    return NoSymId

  # Speculative `.error` propagation: when the *current* hook being
  # generated is `=copy` or `=dup`, and the sub-type's sibling is `.error`,
  # the sub-hook will end up `.error` once it is generated. The sub-hook
  # may not exist yet (it's only just been queued), so `maybeCallHook`'s
  # pragma check on the sym would miss it. Look at the sub-type's sibling
  # here and propagate `.error` into the *enclosing* hook now.
  if c.op in {attachedCopy, attachedDup} and not c.calledErrorHookSet:
    let siblingOp = if c.op == attachedCopy: attachedDup else: attachedCopy
    let (isErr, info) = siblingHookError(c, typ, siblingOp)
    if isErr:
      c.calledErrorHook = info
      c.calledErrorHookSet = true

  let orig = typ
  let typ = toTypeImpl typ
  case typ.typeKind
  of PtrT:
    bug "ptr T should have been a 'trivial' type"
  of ObjectT, DistinctT, TupleT, ClosureTupleT, ArrayT, RefT:
    if not (orig.isSymbol or orig.isSymbolDef) and containsClosureProcType(typ):
      # a structural type spelled with un-rewritten `.closure` proctypes
      # (a tuple of closures answered by typenav for a call's result): the
      # hook must take the lowered layout the value actually has
      result = requestLifting(c, c.op, loweredOf(c, typ))
    else:
      result = requestLifting(c, c.op, orig)
  of ProctypeT:
    # a `.closure` proctype: hook the tuple it is at runtime
    if isClosureProcType(typ):
      result = requestLifting(c, c.op, loweredOf(c, typ))
    else:
      result = NoSymId
  of OwnedT:
    # The owning edge is an ordinary counted reference, but it is unique and
    # so cannot be copied, only moved or converted to an unowned reference
    # (RFC #575): its `=copy`/`=dup` is `.error`, which makes every value
    # type with an owned field move-only. The other hooks are `T`'s.
    if c.op in {attachedCopy, attachedDup}:
      # the hook requested here is `.error` once generated, but the enclosing
      # one must know now:
      c.calledErrorHook = c.info
      c.calledErrorHookSet = true
      result = requestLifting(c, c.op, orig)
    elif c.op == attachedDestroy and isOwnedAcyclicRef(c, typ):
      # releasing the owning edge of an acyclic cell: see `arcDecOwned`
      result = requestLifting(c, c.op, orig)
    else:
      result = lift(c, typ.childCursor)
  else:
    result = NoSymId

when not defined(nimony):
  proc unravel(c: var LiftingCtx; typ: TypeCursor; paramA, paramB: TokenBuf)

func needsDeref(c: var LiftingCtx; obj: TokenBuf; paramPos: int): bool {.inline.} =
  result = (c.op in {attachedTrace, attachedWasMoved} or (c.op in {attachedCopy, attachedSink} and paramPos == 0)) and
    obj[0].kind == Symbol # still access to the parameter directly

proc accessObjField(c: var LiftingCtx; obj: TokenBuf; name: Cursor; paramPos = 0; depth = 0): TokenBuf =
  assert name.kind == SymbolDef
  let nameSym = name.symId
  result = createTokenBuf(4)
  let nd = needsDeref(c, obj, paramPos)
  copyIntoKind(result, DotX, c.info):
    if nd:
      result.addParLe HderefX, c.info
    copyTree result, obj
    if nd:
      result.addParRi()
    copyIntoSymUse result, nameSym, c.info
    result.addIntLit(depth, c.info)

proc accessTupField(c: var LiftingCtx; tup: TokenBuf; idx: int; paramPos = 0): TokenBuf =
  result = createTokenBuf(4)
  let nd = needsDeref(c, tup, paramPos)
  copyIntoKind(result, TupatX, c.info):
    if nd:
      copyIntoKind(result, HderefX, c.info):
        copyTree result, tup
    else:
      copyTree result, tup
    result.addIntLit(idx, c.info)

proc unravelObjField(c: var LiftingCtx; n: var Cursor; paramA, paramB: TokenBuf; depth: int) =
  let r = takeLocal(n, SkipFinalParRi)
  assert r.kind in {FldY, GfldY}
  # create `paramA.field` because we need to do `paramA.field = paramB.field` etc.
  let fieldType = r.typ
  # `.cursor` fields are non-owning. They participate in the lifecycle
  # hooks like a trivial (bit-copy) value: no recursive destroy/trace,
  # no RC bump on copy/dup. See doc/borrowchecking.md.
  let isCursor = hasPragma(r.pragmas, CursorP)
  case c.op
  of attachedDestroy, attachedTrace, attachedWasMoved:
    let a = accessObjField(c, paramA, r.name, depth = depth)
    if isCursor:
      genTrivialOp c, a, paramB
    else:
      unravel c, fieldType, a, paramB
  of attachedCopy, attachedSink, attachedDup:
    let a = accessObjField(c, paramA, r.name, 0, depth = depth)
    let b = accessObjField(c, paramB, r.name, 1, depth = depth)
    if isCursor:
      genTrivialOp c, a, b
    else:
      unravel c, fieldType, a, b

proc unravelObjFieldsForward(c: var LiftingCtx; n: var Cursor; paramA, paramB: TokenBuf; depth: int;
                             onlyFirst = false) =
  ## Processes the fields from `n` on. With `onlyFirst` it stops after the first
  ## field or `case` section, so that a caller which handles the fields in an
  ## order of its own does not process the siblings behind it a second time.
  while n.hasMore:
    case n.substructureKind
    of CaseU:
      # XXX for now counts each case object field as separate
      # (`=copy`/`=sink` of a case object: see `unravelDispatch`)
      let info = n.info
      let caseStart = n
      n = sub(n)
      var selector = n
      if c.op != attachedDestroy:
        # copy the selector before case stmt, but destroy after case stmt
        unravelObjField c, selector, paramA, paramB, depth

      var selectorField = takeLocal(n, SkipFinalParRi)
      let dest = accessObjField(c, paramA, selectorField.name, depth = depth)

      if c.op == attachedWasMoved:
        # `=wasMoved` is called on memory that is not necessarily initialized:
        # a proc's `result` slot receives `=wasMoved` followed by `=destroy`
        # before its first assignment (see `some[T]` in `std/opt`). Dispatching
        # on the discriminant reads that garbage, in both hooks. The pair is
        # self-neutralizing only while the two loads agree — `=wasMoved` clears
        # the payload of whatever branch it read, so the `=destroy` behind it
        # finds an empty one. Nothing guarantees they agree: an uninitialized
        # load is `undef`, and the optimizer may materialize it independently
        # per use. `=wasMoved` reading None while `=destroy` reads Some frees a
        # `string` that was never constructed. So select the branch instead of
        # reading it: write the discriminant, then let the dispatch below clear
        # exactly that branch. Every op a `=wasMoved` emits is a pure write, so
        # the result is a valid, trivially-destroyable value either way.
        var firstBranch = n
        if firstBranch.substructureKind == OfU:
          var ranges = sub(firstBranch)
          if ranges.substructureKind == RangesU:
            var val = sub(ranges)
            # `of lo..hi` lists a `range` node rather than a plain value; the
            # low bound selects the same branch and is a value we can assign.
            if val.substructureKind == RangeU:
              val = sub(val)
            copyIntoKind c.dest, AsgnS, c.info:
              copyTree c.dest, dest
              copyTree c.dest, val

      c.dest.addParLe CaseU, info
      c.dest.add dest

      while n.hasMore:
        case n.substructureKind
        of OfU:
          takeInto c.dest, n:
            c.dest.takeTree(n)
            assert n.stmtKind == StmtsS
            takeInto c.dest, n:
              unravelObjFieldsForward c, n, paramA, paramB, depth
        of ElseU:
          takeInto c.dest, n:
            assert n.stmtKind == StmtsS
            takeInto c.dest, n:
              unravelObjFieldsForward c, n, paramA, paramB, depth
        else:
          error "expected `of` or `else` inside `case`"

      c.dest.addParRi(n.endInfo) # end of case
      n = caseStart; skip n

      if c.op == attachedDestroy:
        # destroy the selector after case stmt
        unravelObjField c, selector, paramA, paramB, depth
    of FldU, GfldU:
      unravelObjField c, n, paramA, paramB, depth
    of NilU:
      skip n
    else:
      error "illformed AST inside object: ", n
    if onlyFirst: break

proc unravelObjFields(c: var LiftingCtx; n: var Cursor; paramA, paramB: TokenBuf; depth: int) =
  if c.op != attachedDestroy:
    unravelObjFieldsForward c, n, paramA, paramB, depth
  else:
    # For destruction, process fields in reverse declaration order.
    # Collect field cursor positions first, then process in reverse.
    var fieldPositions: seq[Cursor] = @[]
    var scan = n
    while scan.hasMore:
      case scan.substructureKind
      of CaseU, FldU, GfldU:
        fieldPositions.add scan
        skip scan
      of NilU:
        skip scan
      else:
        error "illformed AST inside object: ", scan
    for i in countdown(fieldPositions.high, 0):
      var cur = fieldPositions[i]
      case cur.substructureKind
      of CaseU:
        unravelObjFieldsForward c, cur, paramA, paramB, depth, onlyFirst = true
      of FldU, GfldU:
        unravelObjField c, cur, paramA, paramB, depth
      else:
        discard
    n = scan

proc baseobjOf(c: var LiftingCtx; typ: Cursor; x: TokenBuf; paramPos = 0): TokenBuf =
  result = createTokenBuf(6)
  # When `x` is a `var T` parameter (a pointer in the backend) it must be
  # dereferenced before taking its base subobject, exactly like field access in
  # `accessObjField`; otherwise codegen emits `x.Q` on a pointer instead of
  # `x->Q`.
  let nd = needsDeref(c, x, paramPos)
  copyIntoKind result, BaseobjX, c.info:
    copyTree result, typ
    result.addIntLit(+1, c.info)
    if nd:
      result.addParLe HderefX, c.info
    copyTree result, x
    if nd:
      result.addParRi()

proc parentParamB(c: var LiftingCtx; parent: Cursor; paramB: TokenBuf): TokenBuf =
  ## The second argument for the parent (base-object) hook call. For the
  ## two-location hooks (`=copy`/`=sink`/`=dup`) the second parameter is also a
  ## `T`, so it gets the same base-object conversion as the first. For `=trace`
  ## the second parameter is the environment *pointer* and must be passed
  ## through unchanged (wrapping it in `(baseobj ...)` would emit a `.Q` field
  ## access on a `void*`); `=destroy`/`=wasMoved` ignore it.
  if c.op in {attachedCopy, attachedSink, attachedDup}:
    result = baseobjOf(c, parent, paramB, paramPos = 1)
  else:
    result = createTokenBuf(paramB.len)
    copyTree result, paramB

proc unravelObj(c: var LiftingCtx; n: Cursor; paramA, paramB: TokenBuf; depth: int) =
  var n = n
  if n.typeKind in {RefT, PtrT}:
    inc n
  assert n.typeKind == ObjectT
  inc n
  # recurse for the inherited object type, if any:
  let parent = inheritedObjectType(n)
  let hasParent = n.kind != DotToken

  if hasParent and c.op != attachedDestroy:
    let fn = lift(c, parent)
    if fn == NoSymId:
      # field by field: this ensures we don't touch the RTTI field and overwrite it
      # with the wrong v-table pointer! (`=wasMoved` and `=dup` set it last,
      # `unravelDispatch`)
      unravelObj c, toTypeImpl(parent), paramA, paramB, depth+1
    else:
      # Use static dispatch for parent calls to avoid infinite recursion with vtable dispatch
      maybeCallHook c, fn, baseobjOf(c, parent, paramA), parentParamB(c, parent, paramB), forceStatic = true

  skip n # inheritance is gone
  unravelObjFields c, n, paramA, paramB, depth

  if hasParent and c.op == attachedDestroy:
    # For destruction, destroy derived fields first, then the base class.
    let fn = lift(c, parent)
    maybeCallHook c, fn, baseobjOf(c, parent, paramA), parentParamB(c, parent, paramB), forceStatic = true

proc unravelTuple(c: var LiftingCtx;
                  n: Cursor; paramA, paramB: TokenBuf) =
  assert n.typeKind in TupleTypes
  let isClosureTup = n.typeKind == ClosureTupleT
  var n = n
  n = sub(n)  # throwaway copy; bounds the walk under vpr
  var idx = 0
  while n.hasMore:
    let fieldType = getTupleFieldType(n)
    skip n

    if isClosureTup and idx == 0:
      # The fn slot is a bare pointer. Its proctype still carries the
      # `closure` pragma, which `isTrivial` reads as "an (fn, env) pair" —
      # true of the tuple, not of this slot — so don't recurse into it.
      case c.op
      of attachedCopy, attachedSink, attachedDup:
        genTrivialOp c, accessTupField(c, paramA, idx, 0), accessTupField(c, paramB, idx, 1)
      of attachedDestroy, attachedTrace, attachedWasMoved:
        discard
      inc idx
      continue

    case c.op
    of attachedDestroy, attachedTrace, attachedWasMoved:
      let a = accessTupField(c, paramA, idx)
      unravel c, fieldType, a, paramB
    of attachedCopy, attachedSink, attachedDup:
      let a = accessTupField(c, paramA, idx, 0)
      let b = accessTupField(c, paramB, idx, 1)
      unravel c, fieldType, a, b
    inc idx

proc accessArrayAt(c: var LiftingCtx; arr: TokenBuf; indexVar: SymId; paramPos = 0): TokenBuf =
  result = createTokenBuf(4)
  let nd = needsDeref(c, arr, paramPos)
  copyIntoKind result, ArratX, c.info:
    if nd:
      result.addParLe HderefX, c.info
    copyTree result, arr
    if nd:
      result.addParRi()
    copyIntoSymUse result, indexVar, c.info

proc indexVarLowerThanArrayLen(c: var LiftingCtx; indexVar: SymId; arrayLen: xint) =
  copyIntoKind c.dest, LtX, c.info:
    copyIntoKind c.dest, IntT, c.info:
      c.dest.addIntLit(-1, c.info)
    copyIntoSymUse c.dest, indexVar, c.info
    var err = false
    let alen = asSigned(arrayLen, err)
    if not err:
      c.dest.addIntLit(alen, c.info)
    else:
      err = false
      let ualen = asUnsigned(arrayLen, err)
      assert(not err)
      c.dest.addUIntLit(ualen, c.info)

proc addIntType(c: var LiftingCtx) =
  copyIntoKind c.dest, IntT, c.info:
    c.dest.addIntLit(-1, c.info)

proc incIndexVar(c: var LiftingCtx; indexVar: SymId) =
  copyIntoKind c.dest, AsgnS, c.info:
    copyIntoSymUse c.dest, indexVar, c.info
    copyIntoKind c.dest, AddX, c.info:
      addIntType c
      copyIntoSymUse c.dest, indexVar, c.info
      c.dest.addIntLit(+1, c.info)

proc declareIndexVar(c: var LiftingCtx; indexVar: SymId) =
  copyIntoKind c.dest, VarY, c.info:
    addSymDef c.dest, indexVar, c.info
    c.dest.addEmpty2 c.info # not exported, no pragmas
    addIntType c
    c.dest.addIntLit(0, c.info)

proc unravelArray(c: var LiftingCtx;
                  n: Cursor; paramA, paramB: TokenBuf) =
  assert n.typeKind == ArrayT
  let arrayLen = getArrayLen(n)
  var n = n
  inc n
  let baseType = n

  let indexVar = pool.symId("idx.0")
  declareIndexVar c, indexVar

  copyIntoKind c.dest, WhileS, c.info:
    indexVarLowerThanArrayLen c, indexVar, arrayLen
    copyIntoKind c.dest, StmtsS, c.info:
      case c.op
      of attachedDestroy, attachedTrace, attachedWasMoved:
        let a = accessArrayAt(c, paramA, indexVar)
        # `paramB` is `=trace`'s environment; the other two ignore it
        unravel c, baseType, a, paramB
      of attachedCopy, attachedDup, attachedSink:
        let a = accessArrayAt(c, paramA, indexVar, 0)
        let b = accessArrayAt(c, paramB, indexVar, 1)
        unravel c, baseType, a, b

      incIndexVar c, indexVar

proc derefInner(c: var LiftingCtx; x: TokenBuf): TokenBuf =
  result = createTokenBuf(10)
  copyIntoKind result, DotX, c.info:
    copyIntoKind result, DerefX, c.info:
      copyTree result, x
    copyIntoSymUse result, pool.symId(DataField), c.info
    result.addIntLit(0, c.info)

proc refcountOf(c: var LiftingCtx; x: TokenBuf) =
  copyIntoKind c.dest, AddrX, c.info:
    copyIntoKind c.dest, DotX, c.info:
      copyIntoKind c.dest, DerefX, c.info:
        copyTree c.dest, x
      copyIntoSymUse c.dest, pool.symId(RcField), c.info
      c.dest.addIntLit(0, c.info)

proc cellOpFor(c: var LiftingCtx; refType: TypeCursor): SymId =
  ## `--mm:orc`: the cell operation of `refType`, `proc (cell, env: pointer)`.
  ## Traces the payload into `env`, or with `env == nil` destroys the payload
  ## and frees the cell. It is the type descriptor the collector keeps with
  ## every root and every traced edge (see `lib/std/system/orc.nim`).
  let key = mangle(refType, Frontend, c.bits)
  result = c.cellOps.getOrDefault(key)
  if result == SymId(0):
    result = pool.symId(generateHookName(c, "=cellop", key))
    if tryLoadSym(result).status != LacksNothing:
      c.requests.add GenHookRequest(sym: result, typ: refType, op: attachedDestroy, cellOp: true)
    c.cellOps[key] = result

proc castToPointer(c: var LiftingCtx; x: TokenBuf) =
  copyIntoKind c.dest, CastX, c.info:
    copyIntoKind c.dest, PointerT, c.info: discard
    copyTree c.dest, x

proc emitCyclicRefDestructor(c: var LiftingCtx; paramA: TokenBuf; refType: TypeCursor) =
  # if x != nil and nimDecRefCyclic(x, cellop | nil): cellop(x, nil)
  let op = cellOpFor(c, refType)
  let cyclic = canFormCycle(c, refType)
  c.dest.addParLe IfS, c.info
  c.dest.addParLe ElifU, c.info
  copyTree c.dest, paramA
  copyIntoKinds c.dest, [StmtsS, IfS], c.info:
    copyIntoKind c.dest, ElifU, c.info:
      copyIntoKind c.dest, CallX, c.info:
        copyIntoSymUse c.dest, getCompilerProc(c, "nimDecRefCyclic"), c.info
        castToPointer c, paramA
        if cyclic:
          copyIntoSymUse c.dest, op, c.info
        else:
          # cannot form a cycle, but a cell of a class may have been registered
          # through a static type that can: only unregister it when freed
          copyIntoKind c.dest, NilX, c.info: discard
      copyIntoKind c.dest, StmtsS, c.info:
        copyIntoKind c.dest, CallS, c.info:
          copyIntoSymUse c.dest, op, c.info
          castToPointer c, paramA
          copyIntoKind c.dest, NilX, c.info: discard
  c.dest.addParRi()
  c.dest.addParRi()

proc emitRefDestructor(c: var LiftingCtx; paramA: TokenBuf; baseType: TypeCursor;
                       ownedEdge = false) =
  ## `ownedEdge`: releases the owning edge of an `owned ref T`, see
  ## `system/ownedrefs.arcDecOwned`.
  c.dest.addParLe IfS, c.info
  c.dest.addParLe ElifU, c.info

  copyTree c.dest, paramA
  copyIntoKinds c.dest, [StmtsS, IfS], c.info:
    # here we know that `x` is not nil:
    copyIntoKind c.dest, ElifU, c.info:
      copyIntoKind c.dest, CallS, c.info:
        copyIntoSymUse c.dest, getCompilerProc(c, if ownedEdge: "arcDecOwned" else: "arcDec"), c.info
        refcountOf(c, paramA)

      copyIntoKind c.dest, StmtsS, c.info:
        let oldOp = c.op
        c.op = attachedDestroy
        unravel c, baseType, c.derefInner(paramA), paramA
        c.op = oldOp
        copyIntoKind c.dest, CallS, c.info:
          copyIntoSymUse c.dest, getCompilerProc(c, "deallocFixed"), c.info
          copyTree c.dest, paramA

  c.dest.addParRi()
  c.dest.addParRi()

proc emitIncRef(c: var LiftingCtx; x: TokenBuf) =
  c.dest.addParLe IfS, c.info
  c.dest.copyIntoKind ElifU, c.info:
    copyTree c.dest, x
    copyIntoKind c.dest, StmtsS, c.info:
      copyIntoKind c.dest, CallS, c.info:
        copyIntoSymUse c.dest, getCompilerProc(c, "arcInc"), c.info
        refcountOf(c, x)
  c.dest.addParRi()

proc unravelRef(c: var LiftingCtx; n: Cursor; paramA, paramB: TokenBuf; ownedEdge = false) =
  assert n.typeKind == RefT
  let baseType = n.childCursor
  case c.op
  of attachedDestroy:
    if isCyclicCell(c, n):
      emitCyclicRefDestructor c, paramA, n
    else:
      emitRefDestructor c, paramA, baseType, ownedEdge
  of attachedTrace:
    # only lifted for a ref type that `canFormCycle` (see `needsTrace`):
    # hand the field to the collector together with its cell operation
    let op = cellOpFor(c, n)
    copyIntoKind c.dest, CallS, c.info:
      copyIntoSymUse c.dest, getCompilerProc(c, "nimTraceRef"), c.info
      copyIntoKind c.dest, CastX, c.info:
        copyIntoKind c.dest, PointerT, c.info: discard
        copyIntoKind c.dest, HaddrX, c.info:
          copyIntoKind c.dest, HderefX, c.info:
            copyTree c.dest, paramA
      copyIntoSymUse c.dest, op, c.info
      copyTree c.dest, paramB
  of attachedWasMoved:
    copyIntoKind c.dest, AsgnS, c.info:
      copyIntoKind c.dest, DerefX, c.info:
        copyTree c.dest, paramA
      copyIntoKind c.dest, NilX, c.info: discard
  of attachedDup:
    emitIncRef c, paramB
    copyIntoKind c.dest, AsgnS, c.info:
      copyTree c.dest, paramA
      copyTree c.dest, paramB
  of attachedCopy, attachedSink:
    if c.op == attachedCopy:
      emitIncRef c, paramB
    var destValue = createTokenBuf(paramA.len + 2)
    copyIntoKind destValue, HderefX, c.info:
      copyTree destValue, paramA
    let oldOp = c.op
    c.op = attachedDestroy
    let fn = lift(c, n)
    maybeCallHook c, fn, destValue, destValue
    c.op = oldOp
    copyIntoKind c.dest, AsgnS, c.info:
      copyTree c.dest, destValue
      copyTree c.dest, paramB

proc unravel(c: var LiftingCtx; typ: TypeCursor; paramA, paramB: TokenBuf) =
  # `unravel`'s job is to "expand" the object fields in contrast to `lift`.
  if isTrivial(c, typ):
    genTrivialOp c, paramA, paramB
  else:
    let fn = lift(c, typ)
    maybeCallHook c, fn, paramA, paramB

proc depth(s: SymId): int =
  result = 0
  var root = s
  for r in inheritanceChain(s):
    root = r
    inc result

proc setupVTableField(c: var LiftingCtx; param: TokenBuf; cls: SymId; deref = true) =
  copyIntoKind c.dest, AsgnS, c.info:
    copyIntoKind c.dest, DotX, c.info:
      if deref:
        copyIntoKind c.dest, DerefX, c.info:
          copyTree c.dest, param
      else:
        copyTree c.dest, param
      copyIntoSymUse c.dest, pool.symId(VTableField), c.info
      c.dest.addIntLit(depth(cls), c.info)
    copyIntoKind c.dest, CallX, c.info:
      copyIntoSymUse c.dest, getCompilerProc(c, "getRtti"), c.info
      copyTree c.dest, param

proc unravelDispatch(c: var LiftingCtx; orig: TypeCursor; paramA, paramB: TokenBuf) =
  #if isTrivial(c, typ):
  #  genTrivialOp c, paramA, paramB
  #  return
  let typ = toTypeImpl orig
  case typ.typeKind
  of ObjectT:
    let isRtti = orig.kind == Symbol and hasRtti(orig.symId)
    if isRtti and c.op in {attachedDestroy, attachedTrace}:
      c.routineKind = MethodY
    var hasCase = false # in the object or a base
    var o = typ
    while c.op in {attachedCopy, attachedSink} and not hasCase:
      inc o # object
      let parent = o
      skip o
      while o.hasMore:
        hasCase = hasCase or o.substructureKind == CaseU
        skip o
      if parent.kind == DotToken: break
      o = toTypeImpl(if parent.typeKind in {RefT, PtrT}: parent.childCursor else: parent)
      if o.typeKind in {RefT, PtrT}: inc o
    if hasCase or (c.op == attachedSink and orig.kind == Symbol and
        isWrittenHook(lookupHookSym(c, attachedDestroy, orig.symId))):
      # The branch can change, so the fields cannot be lifted one by one; nor
      # can they when a written `=destroy` frees what the fields only refer to
      # (`seq`, `string`): the `=sink` not provided is its `copyMem`.
      # `=copy` is `=dup` into the moved-from destination (`=wasMoved(dest);
      # =copy(dest, src)`), `=sink` is `copyMem`; the old value is destroyed
      # last, as the source may be (part of) it.
      let old = pool.symId("old.0")
      var oldTree = createTokenBuf(2)
      copyIntoSymUse oldTree, old, c.info
      var a = createTokenBuf(4)
      copyIntoKind a, HderefX, c.info:
        copyTree a, paramA
      copyIntoKind c.dest, VarS, c.info:
        addSymDef c.dest, old, c.info
        c.dest.addEmpty2 c.info # not exported, no pragmas
        copyTree c.dest, orig
        copyTree c.dest, a
      let op = c.op
      c.op = attachedDup
      if op == attachedCopy: maybeCallHook c, lift(c, orig), a, paramB
      else: genTrivialOp c, a, paramB
      if isRtti:
        # the destination keeps its RTTI field
        let vt = depth(orig.symId)
        copyIntoKind c.dest, AsgnS, c.info:
          for side in 0..1:
            copyIntoKind c.dest, DotX, c.info:
              if side == 0: copyTree c.dest, a
              else: copyTree c.dest, oldTree
              copyIntoSymUse c.dest, pool.symId(VTableField), c.info
              c.dest.addIntLit(vt, c.info)
      c.op = attachedDestroy
      maybeCallHook c, lift(c, orig), oldTree, paramB, forceStatic = true
      c.op = op
    else:
      unravelObj c, typ, paramA, paramB, 0
    if isRtti and c.op in {attachedWasMoved, attachedDup}:
      # The RTTI field is the class's vtable; nothing above leaves it there
      # (the parent's `=wasMoved` sets the parent's).
      setupVTableField c, paramA, orig.symId, deref = c.op == attachedWasMoved
  of DistinctT:
    # A `distinct T` shares `T`'s representation, so its hook is `T`'s hook.
    # Use `unravel` (not a recursive `unravelDispatch`) so that a base type
    # with a hand-written hook — e.g. `distinct string`, whose resources live
    # in `string`'s custom `=destroy`/`=dup` and not in any reachable field —
    # actually calls that hook. The plain field-recursion produced an empty
    # body for such types and silently moved the buffer.
    # The base hook of an RTTI class is a method: a distinct is no class of
    # that hierarchy, so the call is static.
    if isTrivial(c, typ.childCursor):
      genTrivialOp c, paramA, paramB
    else:
      maybeCallHook c, lift(c, typ.childCursor), paramA, paramB, forceStatic = true
  of TupleT, ClosureTupleT:
    unravelTuple c, typ, paramA, paramB
  of ArrayT:
    unravelArray c, typ, paramA, paramB
  of ProctypeT:
    if isClosureProcType(typ):
      unravelTuple c, loweredOf(c, typ), paramA, paramB
  of OwnedT:
    if c.op in {attachedCopy, attachedDup}:
      c.calledErrorHook = c.info
      c.calledErrorHookSet = true
    elif c.op == attachedDestroy and isOwnedAcyclicRef(c, typ):
      unravelRef(c, toTypeImpl(typ.childCursor), paramA, paramB, ownedEdge = true)
    else:
      unravel(c, typ.childCursor, paramA, paramB)
  else:
    discard "nothing to do"
    #let fn = lift(c, typ)
    #maybeCallHook c, fn, paramA, paramB

proc copyTypeSansNil(dest: var TokenBuf; typ: TypeCursor) =
  ## `typ` without its nilability annotation: one hook serves both `ref T` and
  ## `nil ref T`, and inside it the value is known to be there.
  var n = typ
  if n.isAtom:
    copyTree dest, typ
  else:
    # `n.into` bounds the child walk: `typ` is a cursor into an enclosing
    # decl, so an unbounded `hasMore` loop would run past the type's
    # (elided) close and copy the decl's remaining children too.
    dest.addParLe(n.cursorTagId, n.info)
    n.into:
      while n.hasMore:
        if isNilAnnotation(n):
          skip n
        else:
          takeTree dest, n
    dest.addParRi()

proc addParamType(c: var LiftingCtx; typ: TypeCursor) =
  copyTypeSansNil c.dest, typ

proc addParamWithModifier(c: var LiftingCtx; param: SymId; typ: TypeCursor; modifier: TypeKind) =
  copyIntoKind(c.dest, ParamY, c.info):
    addSymDef c.dest, param, c.info
    c.dest.addEmpty2 c.info # export marker, pragmas
    copyIntoKind(c.dest, modifier, c.info):
      addParamType c, typ
    c.dest.addEmpty c.info # value

proc addParam(c: var LiftingCtx; param: SymId; typ: TypeCursor) =
  copyIntoKind(c.dest, ParamY, c.info):
    addSymDef c.dest, param, c.info
    c.dest.addEmpty2 c.info # export marker, pragmas
    addParamType c, typ
    c.dest.addEmpty c.info # value

proc maybeAddResultDecl(c: var LiftingCtx; res: SymId; typ: TypeCursor) =
  if c.op == attachedDup:
    copyIntoKind(c.dest, ResultS, c.info):
      addSymDef c.dest, res, c.info
      c.dest.addEmpty c.info # export marker
      # pragmas
      copyIntoKind c.dest, PragmasS, c.info:
        copyIntoKind c.dest, NoinitP, c.info: discard
      addParamType c, typ
      c.dest.addEmpty c.info # value

proc maybeAddReturn(c: var LiftingCtx; res: SymId) =
  if c.op == attachedDup:
    copyIntoKind(c.dest, RetS, c.info):
      copyIntoSymUse c.dest, res, c.info

proc publishProc(sym: SymId; dest: TokenBuf; procStart: int) =
  var buf = createTokenBuf(100)
  # verbatim copy of a (possibly still-open) span: keep seals, no open-tag churn
  for i in procStart ..< dest.len: buf.add dest[i]
  programs.publish(sym, buf)

proc writtenCopyHook(c: var LiftingCtx; typ: TypeCursor): SymId =
  ## The type's written `=copy`, or `NoSymId`.
  result = NoSymId
  if typ.isSymbol or typ.isSymbolDef:
    result = lookupHookSym(c, attachedCopy, typ.symId)
    if not isWrittenHook(result): result = NoSymId

proc genDupFromWrittenCopy(c: var LiftingCtx; typ: TypeCursor; userCopy: SymId;
                           paramTreeA, paramTreeB: TokenBuf) =
  ## The body of the derived `=dup` (`attachedDup`) of a type with a written
  ## `=copy` and no written `=dup`. Every other copy of such a type (its use as a
  ## field, element, parameter, ...) goes through this `=dup`.
  # `=dup(x)` is `wasMoved(result); =copy(result, x)` (language.md),
  # `wasMoved` as the zeroed bytes a `not nil` field may not be typed as:
  copyIntoKind c.dest, CallS, c.info:
    copyIntoSymUse c.dest, getCompilerProc(c, "zeroMem"), c.info
    copyIntoKind c.dest, CastX, c.info:
      copyIntoKind c.dest, PointerT, c.info: discard
      copyIntoKind c.dest, HaddrX, c.info:
        copyTree c.dest, paramTreeA
    copyIntoKind c.dest, SizeofX, c.info:
      c.addParamType typ
  if (typ.isSymbol or typ.isSymbolDef) and hasRtti(typ.symId):
    # `wasMoved` also sets the RTTI field, and the `=copy` may dispatch
    # through it (`=destroy(dest)`):
    setupVTableField c, paramTreeA, typ.symId, deref = false
  # The `=copy` sees `result` as its old value, so it must be the empty
  # state: the written `=wasMoved`, or the derived one when only a field's
  # type has a written hook (`lift` answers `NoSymId` when it is trivial).
  c.op = attachedWasMoved
  let wasMoved = lift(c, typ)
  c.op = attachedDup
  if wasMoved != NoSymId:
    copyIntoKind c.dest, CallS, c.info:
      copyIntoSymUse c.dest, wasMoved, c.info
      copyIntoKind c.dest, HaddrX, c.info:
        copyTree c.dest, paramTreeA
  copyIntoKind c.dest, CallX, c.info:
    copyIntoSymUse c.dest, userCopy, c.info
    copyIntoKind c.dest, HaddrX, c.info: # `result` is no `var` parameter
      copyTree c.dest, paramTreeA
    copyTree c.dest, paramTreeB

proc genProcDecl(c: var LiftingCtx; sym: SymId; typ: TypeCursor) =
  if c.op == attachedCopy:
    let (isErr, info) = siblingHookError(c, typ, attachedDup)
    if isErr:
      c.calledErrorHook = info
      c.calledErrorHookSet = true
  elif c.op == attachedDup:
    let (isErr, info) = siblingHookError(c, typ, attachedCopy)
    if isErr:
      c.calledErrorHook = info
      c.calledErrorHookSet = true

  let paramA = pool.symId("dest.0")
  var paramTreeA = createTokenBuf(4)
  copyIntoSymUse paramTreeA, paramA, c.info

  var paramB = SymId(0)
  var paramTreeB = createTokenBuf(4)

  case c.op
  of attachedDestroy, attachedWasMoved: discard
  of attachedCopy, attachedSink, attachedTrace, attachedDup:
    paramB = pool.symId("src.0")
    copyIntoSymUse paramTreeB, paramB, c.info

  let procStart = c.dest.len
  copyIntoKind(c.dest, ProcS, c.info):
    addSymDef c.dest, sym, c.info
    c.dest.addEmpty3 c.info # export marker, pattern, generics

    c.dest.addParLe ParamsU, c.info
    case c.op
    of attachedDestroy:
      addParam c, paramA, typ
      c.dest.addParRi()
      c.dest.addEmpty() # void return type
    of attachedWasMoved:
      addParamWithModifier c, paramA, typ, MutT
      c.dest.addParRi()
      c.dest.addEmpty() # void return type
    of attachedDup:
      addParam c, paramB, typ
      c.dest.addParRi()
      c.addParamType typ
    of attachedCopy, attachedSink:
      addParamWithModifier c, paramA, typ, MutT
      addParam c, paramB, typ
      c.dest.addParRi()
      c.dest.addEmpty() # void return type
    of attachedTrace:
      addParamWithModifier c, paramA, typ, MutT
      copyIntoKind(c.dest, ParamY, c.info):
        addSymDef c.dest, paramB, c.info
        c.dest.addEmpty2 c.info # export marker, pragmas
        # the collector's `GcEnv`, never nil: what a hand-written `=trace`
        # in a strict module demands of its `env: pointer`
        copyIntoKind(c.dest, PointerT, c.info):
          copyIntoKind(c.dest, NotnilU, c.info): discard
        c.dest.addEmpty c.info # value

      c.dest.addParRi()
      c.dest.addEmpty() # void return type

    let pragmasStart = c.dest.len
    copyIntoKind c.dest, PragmasS, c.info:
      copyIntoKind c.dest, NodestroyP, c.info: discard
      copyIntoKind c.dest, LiftedP, c.info: discard
      let pragmasPos = c.dest.len

    c.dest.addEmpty c.info # exc

    let a = toTypeImpl typ
    let bodyStart = c.dest.len
    copyIntoKind(c.dest, StmtsS, c.info):
      maybeAddResultDecl c, paramA, typ
      let beforeUnravel = c.dest.len
      let userCopy = if c.op == attachedDup: writtenCopyHook(c, typ) else: NoSymId
      if userCopy != NoSymId:
        genDupFromWrittenCopy c, typ, userCopy, paramTreeA, paramTreeB
      elif a.typeKind == RefT:
        unravelRef(c, a, paramTreeA, paramTreeB)
      else:
        unravelDispatch(c, typ, paramTreeA, paramTreeB)
        if c.dest.len == beforeUnravel:
          var t = typ
          if (t.isSymbol or t.isSymbolDef) and hasRtti(t.symId):
            discard "empty hooks are valid for RTTI'ed types"
          elif c.calledErrorHookSet:
            discard "the `.error` hook of an `owned` type"
          elif c.op in {attachedDestroy, attachedSink} and t.isSymbol and hasUserCopyHook(c, t.symId):
            discard "the destructor (and so the `=sink`) of a type with only copy hooks"
          else:
            assert false, "empty hook created for " & toString(typ, false)
      maybeAddReturn c, paramA

    # If this hook ended up calling a `.error.` hook, the synthesized routine
    # itself becomes `.error.` (see pragma insertion below) and is therefore
    # unreachable. Drop the body we just built so later passes don't see the
    # inner calls — those calls would otherwise be flagged against user line
    # info even though no reachable code path can execute them.
    if c.calledErrorHookSet:
      c.dest.shrink bodyStart
      copyIntoKind(c.dest, StmtsS, c.info): discard
  # tell vtables.nim we need dynamic binding here:
  if c.routineKind == MethodY:
    # `setTag`, not a `parLeToken` overwrite: the decl is sealed by now and
    # its jump must be preserved
    var mtok = c.dest[procStart]
    setTag(mtok, TagId(MethodS))
    c.dest[procStart] = mtok
  if c.calledErrorHookSet:
    let before = c.dest.len
    var errBuf = createTokenBuf(2)
    errBuf.addParLe(cast[TagId](uint32(ord(ErrorP))), c.calledErrorHook)
    errBuf.addParRi()
    c.dest.insert(errBuf, pragmasPos)
    # The insert lands inside two already-sealed scopes; widen their jumps
    # (no-op in classic mode):
    let growth = c.dest.len - before
    widenSealed c.dest, pragmasStart, growth
    widenSealed c.dest, procStart, growth

  publishProc(sym, c.dest, procStart)

proc genCellOpDecl(c: var LiftingCtx; sym: SymId; refType: TypeCursor) =
  ## `proc =cellop_<key>(dest, src: pointer)`, see `cellOpFor`: exactly
  ## `system/orc.CellOp`, the collector keeps it as that type.
  let paramA = pool.symId("dest.0")
  var paramTreeA = createTokenBuf(4)
  copyIntoSymUse paramTreeA, paramA, c.info
  var cell = createTokenBuf(8) # `dest` as the `ref T` it is
  copyIntoKind cell, CastX, c.info:
    copyTypeSansNil cell, refType
    copyIntoSymUse cell, paramA, c.info
  let paramB = pool.symId("src.0")
  var paramTreeB = createTokenBuf(4)
  copyIntoSymUse paramTreeB, paramB, c.info
  let baseType = toTypeImpl(refType).childCursor

  let procStart = c.dest.len
  copyIntoKind(c.dest, ProcS, c.info):
    addSymDef c.dest, sym, c.info
    c.dest.addEmpty3 c.info # export marker, pattern, generics
    copyIntoKind c.dest, ParamsU, c.info:
      for param in [paramA, paramB]:
        copyIntoKind(c.dest, ParamY, c.info):
          addSymDef c.dest, param, c.info
          c.dest.addEmpty2 c.info # export marker, pragmas
          copyIntoKind(c.dest, PointerT, c.info): discard
          c.dest.addEmpty c.info # value
    c.dest.addEmpty() # void return type
    copyIntoKind c.dest, PragmasS, c.info:
      copyIntoKind c.dest, NodestroyP, c.info: discard
    c.dest.addEmpty c.info # exc
    copyIntoKind(c.dest, StmtsS, c.info):
      copyIntoKind c.dest, IfS, c.info:
        copyIntoKind c.dest, ElifU, c.info:
          copyTree c.dest, paramTreeB
          copyIntoKind c.dest, StmtsS, c.info:
            c.op = attachedTrace
            unravel c, baseType, c.derefInner(cell), paramTreeB
        copyIntoKind c.dest, ElseU, c.info:
          copyIntoKind c.dest, StmtsS, c.info:
            c.op = attachedDestroy
            unravel c, baseType, c.derefInner(cell), cell
            copyIntoKind c.dest, CallS, c.info:
              copyIntoSymUse c.dest, getCompilerProc(c, "deallocFixed"), c.info
              copyTree c.dest, paramTreeA
  publishProc(sym, c.dest, procStart)

proc genMissingHooks*(c: var LiftingCtx) =
  # remember that genProcDecl does mutate c.requests so be robust against that:
  while c.requests.len > 0:
    let reqs = move(c.requests)
    for i in 0 ..< reqs.len:
      c.op = reqs[i].op
      c.calledErrorHook = NoLineInfo
      c.calledErrorHookSet = false
      if reqs[i].cellOp:
        c.routineKind = ProcY
        genCellOpDecl(c, reqs[i].sym, reqs[i].typ)
        continue
      # For RTTI types (inheritable objects), hooks need to be methods for vtable dispatch
      let t = reqs[i].typ
      if (t.isSymbol or t.isSymbolDef) and hasRtti(t.symId) and reqs[i].op in {attachedDestroy, attachedTrace}:
        c.routineKind = MethodY
      else:
        c.routineKind = ProcY
      genProcDecl(c, reqs[i].sym, reqs[i].typ)

proc genMissingHooks*(c: var LiftingCtx; dest: var TokenBuf) =
  genMissingHooks(c)
  if c.dest.len > 0:
    dest.add c.dest

proc destroyWrites(c: var LiftingCtx; typ: TypeCursor; seen: var seq[SymId]): bool

proc destroyWritesFields(c: var LiftingCtx; body: Cursor; seen: var seq[SymId]): bool =
  var n = body
  n = sub(n) # skip `(object` token; bound the walk, `n` is a copy
  result = false
  if n.kind != DotToken and destroyWrites(c, n, seen): result = true
  skip n # basetype
  if not result and n.hasMore and n.kind != DotToken:
    var iter = initObjFieldIter()
    while nextField(iter, n):
      let field = takeLocal(n, SkipFinalParRi)
      if field.kind in {FldY, GfldY}:
        if not hasPragma(field.pragmas, CursorP) and destroyWrites(c, field.typ, seen):
          return true
      else:
        skip n

proc destroyWrites(c: var LiftingCtx; typ: TypeCursor; seen: var seq[SymId]): bool =
  if typ.kind == Symbol:
    let s = typ.symId
    if s in seen: return false
    seen.add s
    let res = tryLoadSym(s)
    if res.status != LacksNothing: return true
    let saved = c.op
    c.op = attachedDestroy
    let hook = loadHook(c, attachedDestroy, s)
    c.op = saved
    if hook != SymId(0):
      let h = tryLoadSym(hook)
      if h.status != LacksNothing: return true
      let r = asRoutine(h.decl)
      if whichEffect(h.decl.stmtKind, r.pragmas) == HasSideEffect: return true
    let r = asTypeDecl(res.decl)
    if r.isGeneric: return true
    case r.body.typeKind
    of ObjectT:
      result = hasRtti(r.pragmas) or destroyWritesFields(c, r.body, seen)
    of RefT, PtrT:
      var b = r.body
      inc b
      if b.typeKind == ObjectT:
        result = hasRtti(r.pragmas) or destroyWritesFields(c, b, seen)
      else:
        result = destroyWrites(c, b, seen)
    of ProctypeT:
      result = isClosureProcType(r.body)
    else:
      result = destroyWrites(c, r.body, seen)
  else:
    case typ.typeKind
    of RefT, PtrT, UarrayT, SinkT, ArrayT, OwnedT, DistinctT, LentT, MutT, OutT:
      result = destroyWrites(c, typ.childCursor, seen)
    of ObjectT:
      result = destroyWritesFields(c, typ, seen)
    of TupleT, ClosureTupleT:
      var tup = typ
      tup = sub(tup)
      result = false
      while tup.hasMore:
        if destroyWrites(c, getTupleFieldType(tup), seen): return true
        skip tup
    of RoutineTypes:
      result = isClosureProcType(typ)
    of IntT, UIntT, FloatT, BoolT, CharT, SetT, EnumT, HoleyEnumT, AnumT, VoidT,
       CstringT, PointerT, RangetypeT, NiltT:
      result = false
    else:
      result = true

proc destroyHasSideEffect*(c: var LiftingCtx; typ: TypeCursor): bool =
  ## Can the `=destroy` of a `typ` write a location that is not part of the
  ## value destroyed? It can when a `=destroy` that runs for it is no `func`
  ## (doc/language.md, "Func"): one of `typ` itself, of a field, or of what a
  ## pointer in it leads to, which a container's own hook destroys. A method
  ## and a closure's environment are not known here and count as well.
  ## Generous: `true` for whatever is not understood.
  var seen: seq[SymId] = @[]
  result = hasDestroyHook(c, typ) and destroyWrites(c, typ, seen)

proc ownsContents(c: var LiftingCtx; typ: TypeCursor; hooked: bool; seen: var seq[(SymId, bool)]): bool

proc ownsContentsFields(c: var LiftingCtx; body: Cursor; hooked: bool; seen: var seq[(SymId, bool)]): bool =
  var n = body
  n = sub(n) # skip `(object` token; bound the walk, `n` is a copy
  result = n.kind == DotToken or ownsContents(c, n, hooked, seen)
  skip n # basetype
  if result and n.hasMore and n.kind != DotToken:
    var iter = initObjFieldIter()
    while result and nextField(iter, n):
      let field = takeLocal(n, SkipFinalParRi)
      if field.kind in {FldY, GfldY}:
        result = not hasPragma(field.pragmas, CursorP) and
          ownsContents(c, field.typ, hooked, seen)
      else:
        skip n

proc ownsContents(c: var LiftingCtx; typ: TypeCursor; hooked: bool; seen: var seq[(SymId, bool)]): bool =
  ## `hooked`: `typ` is part of a type with a written `=destroy`, which is then
  ## what accounts for a `ptr` in it.
  if typ.kind == Symbol:
    let s = typ.symId
    let res = tryLoadSym(s)
    if res.status != LacksNothing or res.decl.symKind != TypeY: return false
    let r = asTypeDecl(res.decl)
    # an object of an inheritable type can be a derived one with more fields
    if r.isGeneric or hasRtti(r.pragmas): return false
    # never inherited through a `ref`: its target is a value of its own
    let hooked = hooked or isWrittenHook(lookupHookSym(c, attachedDestroy, s))
    if (s, hooked) in seen: return true
    seen.add (s, hooked)
    result = ownsContents(c, r.body, hooked, seen)
  else:
    case typ.typeKind
    of IntT, UIntT, FloatT, BoolT, CharT, SetT, EnumT, HoleyEnumT, AnumT,
       RangetypeT:
      result = true
    of RefT:
      let target = typ.childCursor
      result = if target.typeKind == ObjectT and target.kind != Symbol:
                 ownsContentsFields(c, target, false, seen)
               else:
                 ownsContents(c, target, false, seen)
    of PtrT:
      result = hooked and ownsContents(c, typ.childCursor, false, seen)
    of UarrayT, SinkT, ArrayT, OwnedT, DistinctT:
      result = ownsContents(c, typ.childCursor, hooked, seen)
    of ObjectT:
      result = ownsContentsFields(c, typ, hooked, seen)
    of TupleT:
      var tup = typ
      tup = sub(tup)
      result = true
      while result and tup.hasMore:
        result = ownsContents(c, getTupleFieldType(tup), hooked, seen)
        skip tup
    else:
      result = false

proc ownsAllItReaches*(c: var LiftingCtx; typ: TypeCursor): bool =
  ## Does a value of type `typ` own, alone or by a reference count, all the
  ## memory that can be reached from it? A `ptr`, a view, a `{.cursor.}` field
  ## and a closure can lead to the memory of somebody else; a `ptr` in a type
  ## with a written `=destroy` is taken to be owned.
  ## Strict: `false` for whatever is not understood.
  var seen: seq[(SymId, bool)] = @[]
  result = ownsContents(c, typ, false, seen)

proc createLiftingCtx*(thisModuleSuffix: string, bits: int; frontendHooks: ref Table[SymId, HooksPerType] = nil;
                       cycles = false): ref LiftingCtx =
  (ref LiftingCtx)(dest: initTokenBuf(), op: attachedDestroy, info: NoLineInfo,
                   thisModuleSuffix: thisModuleSuffix, bits: bits, routineKind: ProcY,
                   frontendHooks: frontendHooks, cycles: cycles)

proc getHook*(c: var LiftingCtx; op: AttachedOp; typ: TypeCursor; info: NifLineInfo): SymId =
  c.op = op
  c.calledErrorHook = NoLineInfo
  c.info = info
  let t = if typ.typeKind == SinkT: typ.childCursor else: typ
  # For RTTI types (inheritable objects), hooks need to be methods for vtable dispatch
  if (t.isSymbol or t.isSymbolDef) and hasRtti(t.symId) and op in {attachedDestroy, attachedTrace}:
    c.routineKind = MethodY
  else:
    c.routineKind = ProcY
  result = lift(c, t)

proc getDestructor*(c: var LiftingCtx; typ: TypeCursor; info: NifLineInfo): SymId =
  getHook(c, attachedDestroy, typ, info)

when isMainModule:
  import std/os
  try:
    setupProgramForTesting getCurrentDir() / "nimcache", "test.nim", ".nif"
  except:
    quit 1
  let res = tryLoadHook(attachedDestroy, pool.symId(StringName))
  if res != SymId(0):
    echo pool.symString(res)
  else:
    echo "no hook"
