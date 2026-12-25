#       Nimony
# (c) Copyright 2025 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

##[
Contract analysis over the **Final IR** (`doc/final_ir.md`).

Tries to prove or disprove `.requires` and `.ensures` annotations and to
verify initialization and not-nil properties.

Where the older `contracts_njvl.nim` eliminated jumps and tracked "did we
already leave" with materialized control-flow flags (`mflag`/`jtrue`) and an
`Implications` lattice, this analysis runs directly on the structured Final IR:

- `(ite cond then else)` for branching
- `(loop body)` — infinite loop; the body ends in `(continue .)` and every
  forward exit is a `(jmp loopExit)`
- `(lab L)` / `(jmp L)` — the structured multi-exit
- `(try body (except ...)* (fin ...)?)`, `(ret ...)`, `(raise ...)`
- `(asgn dest value)` for assignments

"Did we already leave" is now positional: the `Tracker` (`finalir/tracker.nim`)
carries fall-through reachability and the per-target exit summaries, and a
`(lab)` multi-join resolves them in one forward pass. Per the chosen design the
state is *hybrid*: `inferle` facts stay imperative (`save`/`restore` at branch
points, snapshotted per-exit for the multi-join), while the **Tracker** owns
init-tracking and fall-through.

A `.requires` is discharged at the **call site**: the contract is read with each
parameter standing for the argument written there, and handed to the same
`inferle` fact base every other obligation uses. Three answers are possible and
only the middle one is silent — proven, undecided (the run-time guard `hexer`
emits into the callee stays), and violated, which is an error. See
`checkRequires` for why undecided is not an error by default and for the two
module pragmas that move that line.

The verdicts are kept: a routine with a `.requires` is split into a guarded
wrapper and a guard-free body, and a proven call goes to the body; a proven
array index loses its bounds. The backend then emits a check only where one is
still owed (`applyVerdicts`, `splitsOnRequires`).

Compile `nimsem` with `-d:contractStats` to get one
`CONTRACT <verdict> <line> <contract>` line per call site on stderr, and one
`INDEX discharged|checked <line> <index>` line per array index; that is how the
prover's coverage is measured. Adding `-d:contractLeaves` breaks each call site
down per conjunct.
]##

import std / [assertions, tables, hashes, sets, strutils, syncio]

include ".." / lib / nifprelude
include ".." / lib / compat2

import ".." / models / tags
import ".." / lib / symparser
import ".." / finalir / [finalir_model, finalir]
import flowtracker
import ".." / hexer / passes
import nimony_model, programs, decls, typenav, sembasics, reporters,
  renderer, typeprops, inferle, xints, builtintypes, features, expreval, sizeof,
  aliasing
import ".." / hexer / lifter

type
  BorrowableCheck = enum
    IsBorrowable       ## rooted at a local or a parameter
    IsBorrowableFromConst
    IsBorrowableFromGlobal
    HasAddr            ## an explicit `addr` on the way — unsafe escape hatch
    NotBorrowable      ## rooted at nothing a borrow can be tracked on

  IvKind = enum
    ivUnknown      ## an arbitrary write: nothing known about it survives a loop
    ivIncreasing   ## every write in the loop moves it up (or leaves it alone)
    ivDecreasing   ## every write in the loop moves it down
    ivNonNegative  ## not monotone, but every write keeps it `>= 0`: `y = y shr 1`
                   ## and `y = y and mask` are the halving/masking steps a
                   ## bit-walking loop is made of, and `0 <= y` is exactly the
                   ## invariant such a loop needs and no more

  StepInfo = object
    ## A routine whose whole body is `x = x ± k` for its first, `var`,
    ## parameter — `inc` and `dec` are the ones that matter.
    param: SymId
    isSub: bool
    stepSym: SymId   ## the step is this second parameter …
    stepLit: xint    ## … or, when `stepSym` is `NoSymId`, this literal
    opType: Cursor   ## the type the `±` is carried out in

  RangeBounds = object
    lo, hi: xint

  AccessorInfo = object
    ## A *transparent accessor*: a one-parameter routine whose whole body is
    ## `result = <expr>`. `value` is that expression, written in terms of
    ## `param`, and is what a call to the routine is keyed as.
    param: SymId
    value: Cursor
    temps: seq[(SymId, Cursor)]
      ## The `{.inline.}` temps `value` refers to, with what they stand for.
      ## Like `param` they are the accessor's own symbols, so reading `value`
      ## expands them (`accessorValue`).

  Reading = object
    ## How a proposition is read where it is judged or assumed. At a call site
    ## the callee's parameters stand for the arguments (`args`), its `result`
    ## for the location the call is bound to (`results`), and `old(e)` for the
    ## slot that snapshot `e` before the call (`olds`). All three are empty for
    ## a proposition that already names what it is about, except that `old(e)`
    ## in a routine's own `.ensures`, `{.assert}` or `{.assume}` means the
    ## snapshot taken on entry.
    args: Table[SymId, Cursor]
    results: Table[SymId, VarId]
    olds: Table[string, VarId]
    own: bool
      ## The proposition is about the scope being analysed (no callee's
      ## parameter in it), so the facts here describe its locations.

  CallContext = object
    ## What the calls of one statement established about the locations they
    ## wrote. The lowering puts an `(unknown x)` after that statement for every
    ## argument passed by address, and those statements read this rather than
    ## forgetting everything about `x`.
    stepped: VarId
      ## `inc i` moved `i` by an amount the call stated exactly: its facts were
      ## shifted, not lost.
    ensured: seq[SymId]
      ## Roots whose facts a callee's `.ensures` re-established after the call.
    views: seq[SymId]
      ## `var openArray` arguments: their elements are unknown now, never their
      ## length (`isVarOpenArray`).
    olds: Table[string, VarId]
      ## The `old(e)` snapshots of the last call, which a store or a local that
      ## binds its result reads the callee's `.ensures` with.

  ProofKind = enum
    ProvenIndex, ProvenCall

  LoopWrites = object
    kinds: Table[VarId, IvKind]
    nonNeg: HashSet[VarId]
      ## Locals the body declares with a non-negative `range` type. `o = o + k`
      ## is monotone whenever `k` is one of them, and the temp holding a
      ## `Positive`-returning call is exactly that — declared inside the body,
      ## so no fact about it exists yet when this scan runs.
    opaque: bool          ## a write we could not attribute to any location
    barriers: int         ## how many barriers the body has (`forgetShared`) ...
    namedBy: Table[SymId, int] ## ... and how many of them write each variable
                          ## by name; one that all of them name keeps its facts
    preserved: seq[VarId] ## derived locations the call just scanned promises
                          ## to leave alone (`s.len == old(s.len)`); holds
                          ## for the `(unknown …)` that follows it too
    assumed: HashSet[VarId] ## stepped by a wrapping step taken as monotone
    pendingStep: VarId    ## the `(unknown v)` a step call emits right after
                          ## itself is that call's own doing, not a second,
                          ## unclassified write

  ProcCon = object
    ## What is known inside the routine being analysed. `traverseProc` swaps
    ## in a fresh one and restores the enclosing routine's on the way out; the
    ## module's own statements have one of their own.
    flow: FlowState                    # the journaled analysis state: the
                                       # definite-assignment init-set and the
                                       # `inferle` facts, mutated in place.
    tr: FlowTracker                    # control flow: fall-through liveness +
                                       # per-exit state accumulation (journaled).
    procCanRaise: bool
    inHook: bool                       # inside a `=destroy`/`=wasMoved`/… body:
                                       # hooks operate on raw, possibly
                                       # moved-from memory, so a `notnil` field
                                       # may legitimately be set to `nil` there.
    inlineVars: Table[SymId, Cursor] # var -> to its init expression
    lentTemps: seq[SymId]              # inline `lent` temps not read yet: their
                                       # call still borrows its first argument
    boundTemp: SymId                   # the one the preceding statement declared:
                                       # what that call wrote, it wrote before
                                       # the temp borrowed anything
    staleTemps: Table[SymId, NifLineInfo] # those whose storage was written since,
                                       # and where
    aliased: HashSet[SymId]            # locals of the routine whose address is
                                       # taken or that a nested routine names:
                                       # shared (`collectAliased`)
    aliasInits: Table[SymId, Cursor]   # the routine's inline temps, known
                                       # before the traversal declares them
    borrowedParams: HashSet[SymId]     # its `var`, `out` and `lent`
                                       # parameters: shared
    destroysAtExit: bool               # a local whose `=destroy` is a barrier
                                       # was declared: `return` runs it
    fins: seq[LoopWrites]              # what the `fin`s a `return` here
                                       # leaves through may write
    ownEnsures: Cursor
      ## The `.ensures` of the routine being analysed, proven at every exit
      ## (`verifyEnsures`); nil when it has none.
    ownOlds: Table[string, VarId]
      ## `old(e)` of `ownEnsures`: the snapshots taken on entry.
    resultSym: SymId                   # symId of the `result` local for the current proc, or NoSymId
    yieldType: Cursor                  # an iterator's return type, which each
                                       # `yield` stores into; nil otherwise
    laterParams: HashSet[SymId]        # the current proc's params after the first;
                                       # see `checkResultBorrow`
    currentProcStart: Cursor           # cursor at the start of the proc whose
                                       # body we are currently analysing (used
                                       # for the --verbose dump)
    stmtContext: NifLineInfo           ## The statement currently under
                                       ## traversal, but only while it belongs
                                       ## to the same file as its enclosing
                                       ## routine (the whole module, at top
                                       ## level). Expanded code fails that test
                                       ## and leaves the last statement written
                                       ## here standing -- which is the place an
                                       ## error inside the expansion is about.

  FirContext = object
    p: ProcCon                         # the routine under analysis
    typeCache: TypeCache
    errors: TokenBuf
    features: set[Feature]
    moduleSuffix: string
    nestedProcs: int
    forBinders: HashSet[SymId]         # `for` loop variables: see `declareForVars`
    derivedIds: Table[string, VarId]   # canonical location key -> derived VarId
                                       # (see "Derived locations" below)
    derivedKeys: seq[string]           # parallel to `derivedRoots`: the location key
    derivedRoots: seq[SymId]           # derived VarId -> the variable it hangs
                                       # off, which is what a write invalidates
    accessors: Table[SymId, AccessorInfo] # routines that are just `result = path`
    lifter: ref LiftingCtx             # asks a type for its `=destroy`
    rereading: bool                    # a store reads facts off a value that
                                       # was analysed already (`storeValue`):
                                       # its barriers have run and its errors
                                       # are reported
    obligationOpen: bool               # a range obligation is being judged;
                                       # cleared when it is not discharged
    root: Cursor                       # the lowered module, for token positions
    dischargedIndexes: HashSet[int]    # positions of proven `(arrat …)` nodes
    provenCalls: HashSet[int]          # positions of callees whose `.requires`
                                       # was proven
    splitRoutines: HashSet[SymId]      # see `splitsOnRequires`
    notSplit: HashSet[SymId]           # negative cache for the lookup above
    notAccessors: HashSet[SymId]       # negative cache for the lookup above
    constDepth: int
    moduleConsts: Table[SymId, Cursor] # `const`s declared in this module: their
                                       # values, which `tryEvalOrdinal` cannot
                                       # load before the module is written
    moduleTypes: Table[SymId, Cursor]  # `type`s declared in this module, which
                                       # `tryLoadSym` cannot load yet either
    moduleRoutines: Table[SymId, Cursor] # routines declared in this module, for
                                       # the same reason
    resultPaths: Table[SymId, seq[string]] # see `resultPathsOf`
    moduleFuncs: HashSet[SymId]        # `func`s declared in this module, generic
                                       # instances included (see `collectAccessors`)
    steps: Table[SymId, StepInfo]      # routines that are just `x = x ± k`
    notSteps: HashSet[SymId]           # negative cache for the lookup above
    assumedSteps: HashSet[VarId]
      ## Locations the enclosing loops' pre-scans took as monotone although
      ## their step is in a type that wraps, and on which a fact kept across
      ## the back-edge depends. The pre-scan has no facts of the iteration to
      ## rule the wrap out, so the traversal judges every such step
      ## (`analyseLoopBody` explains the whole scheme).
    brokenSteps: HashSet[VarId]
      ## The `assumedSteps` whose step the traversal could not keep inside
      ## their type: the assumption was wrong.
    loopInvariants: seq[Cursor]
      ## The `(invariant cond)` statements of the innermost loop being
      ## analysed: assumed at its head, proven at every `(continue)`.
    loopDepth: int
    proofLog: seq[(ProofKind, int)]
      ## The positions added to `dischargedIndexes` or `provenCalls` while an
      ## assumption was in force, so that a second analysis of the loop can
      ## take them back.
    prescanning: bool
      ## True while `scanLoopWrites` walks a loop body ahead of its traversal.
      ## The body's own locals are not registered with the type cache yet, so
      ## nothing may ask for a type during it.
    declaredRange: Table[VarId, RangeBounds]
      ## The bounds a location's `range` type states. Unlike a flow fact this
      ## can never go stale — every write to the location owes the range in
      ## turn — so it answers questions the flow facts have been widened away
      ## from, which is what a `Natural` field advanced inside a loop needs.
    typeRange: Table[VarId, RangeBounds]
      ## The bounds a location's integer type states (`noteTypeRange`), asked
      ## only to rule out a wrap.
    assumeSync: bool                   # inside `{.cast(assumeSync).}:`; see
                                       # "Shared globals" below
    syncArgs: HashSet[int]             # positions of global symbols passed to a
                                       # `.sync` routine's `var`/`ptr` parameter
    verbose: bool                      # --verbose: dump final IR on init/contract
                                       # failures for easier debugging
    bits: int                          # target `int` width for compile-time folding

# `c.facts` reads/writes the fact set inside the journaled `FlowState`; the bulk
# of the pass mutates facts through this alias, so it stays spelled `c.facts`.
template facts(c: FirContext): untyped = c.p.flow.facts

func markInit(c: var FirContext; symId: SymId) {.inline.} =
  c.p.flow.inits.incl symId

func isInitialized(c: FirContext; symId: SymId): bool {.inline.} =
  symId in c.p.flow.inits

proc dumpCurrentProc(c: var FirContext; info: NifLineInfo; msg: string) =
  ## Dump the Final IR of the proc currently under analysis to stderr. Used
  ## by `--verbose` so the user can see the lowered form that caused
  ## a contract/init failure. Gated on `c.verbose` — callers still invoke
  ## it unconditionally; this proc is the single decision point.
  if not c.verbose: return
  if cursorIsNil(c.p.currentProcStart): return
  stderr.writeLine "--- Final IR (--verbose) for: " & msg
  stderr.writeLine "--- at " & infoToStr(info) & ":"
  stderr.writeLine toString(c.p.currentProcStart, false)
  stderr.writeLine "--- end Final IR dump ---"

proc buildErr(c: var FirContext; rawInfo: NifLineInfo; msg: string) =
  # A value read again for its facts was judged when it was analysed, before
  # the barriers it contains: judging it again after them is no news.
  if c.rereading: return
  # This pass runs on the final IR, where the node an error is pinned to is
  # often one the compiler synthesized -- the epilogue's `(ret result)` is what
  # an uninitialized `result` is reported at -- and those carry no line info.
  # Printed, such an error is a bare `???`; worse, `reporters` deduplicates by
  # line info, so the second and every later one in a module is swallowed and
  # the user fixes them one recompile at a time. Fall back to the enclosing
  # proc's declaration, which is where the reader has to look anyway.
  #
  # The node may also come from code expanded here rather than written here: a
  # template body carries its own file's line info, and `subsGenericProc` gives
  # an instantiated routine the call site as its head info while its body keeps
  # the generic's. Reporting `lib/std/system/defaults.nim` at a user who wrote
  # `default(array[8, Foo])` names the wrong file entirely, so an error whose
  # file differs from its enclosing context's is moved to that context -- the
  # instantiating call, or the module-level statement -- and states where the
  # code it is about actually sits. A different file is the whole test, which
  # is why the comparison is against the context and not against the module:
  # an `include`d file is the module's own source and reports in its own name.
  let procCtx = if not cursorIsNil(c.p.currentProcStart): c.p.currentProcStart.info
                else: c.p.stmtContext
  let expandedFrom = rawInfo.isValid and procCtx.isValid and
                     procCtx.file != rawInfo.file
  let info =
    if not rawInfo.isValid: procCtx
    elif not expandedFrom: rawInfo
    elif c.p.stmtContext.isValid and c.p.stmtContext.file != rawInfo.file:
      c.p.stmtContext # the statement the expansion sits in: the closest place
    else: procCtx   # a template expanded into the signature, say
  when defined(debug):
    writeStackTrace()
    echo infoToStr(info) & " Error: " & msg
    quit msg
  dumpCurrentProc(c, info, msg)
  var hintedMsg = msg
  if expandedFrom:
    hintedMsg.add " [in code expanded from " & infoToStr(rawInfo) & "]"
  if not c.verbose:
    hintedMsg.add " [pass --verbose for the Final IR]"
  c.errors.buildTree ErrT, info:
    c.errors.addDotToken()
    c.errors.addStrLit(hintedMsg, info)

# Forward declarations
proc traverseStmt(c: var FirContext; n: var Cursor; call: var CallContext)
proc traverseExpr(c: var FirContext; pc: var Cursor; call: var CallContext)
proc analyseCall(c: var FirContext; n: var Cursor; call: var CallContext)
proc stepFits(c: var FirContext; typ, base: Cursor; k: xint): bool
proc noWrap(c: var FirContext; n: Cursor): bool

proc assumableCompare(c: var FirContext; n: Cursor; rd: Reading): bool

func freshCall(): CallContext {.inline.} =
  CallContext(stepped: InvalidVarId, olds: initTable[string, VarId]())

func plainReading(): Reading {.inline.} =
  ## A proposition that names what it is about.
  Reading(args: initTable[SymId, Cursor](), results: initTable[SymId, VarId](),
          olds: initTable[string, VarId](), own: true)

func ownReading(c: FirContext): Reading {.inline.} =
  ## A proposition of the routine being analysed: `old(e)` is the snapshot
  ## taken on entry.
  Reading(args: initTable[SymId, Cursor](), results: initTable[SymId, VarId](),
          olds: c.p.ownOlds, own: true)

proc extractSymId(n: Cursor): SymId {.inline.} =
  var n = n
  if n.exprKind in {HaddrX, HderefX}: inc n

  if n.isSymbol:
    result = n.symId
  elif n.isTagLit and n.tagEnum == VTagId:
    result = n.childCursor.symId
  else:
    result = NoSymId

proc extractSymIdForStore(n: Cursor): SymId =
  # idea both (etupat result.0 +0) and (etupat result.0 +1) create
  # a full store to `result.0`.
  var n = n
  if n.finalIrKind == EtupatV:
    inc n
  result = extractSymId(n)

proc keepsValue(c: var FirContext; conv: Cursor; facts: bool): bool

proc skipSymbol(c: var FirContext; r: var Cursor): SymId =
  ## Consume a bare Symbol or (v sym version) node, under conversions that keep
  ## its value, and return its SymId.
  ## Returns NoSymId (without advancing) if r is neither.
  var n = r
  while n.exprKind == BaseobjX or
      (n.exprKind in {HconvX, ConvX} and keepsValue(c, n, facts = true)):
    inc n
    skip n # type
  result = extractSymId(n)
  if result != NoSymId:
    skip r

# --- Borrow checking ---

proc establishesBorrow(c: var FirContext; n: Cursor): bool =
  ## True if `n` is a call to a routine marked `.establishesBorrow.`, i.e. one
  ## whose result keeps aliasing its first argument after the call returns.
  ##
  ## Nothing in the callee's body can tell us this: a view constructor such as
  ## `toOpenArray` stores a raw pointer into the result, and the raw pointer is
  ## exactly where the path we could follow ends. So the annotation on the
  ## declaration is what carries the borrow across the call boundary.
  if not n.isTagLit or n.exprKind notin CallKinds: return false
  var fn = n
  inc fn # the callee
  var fnType = skipProcTypeToParams(getType(c.typeCache, fn))
  if not fnType.isParamsTag: return false
  skip fnType # params
  skip fnType # return type
  result = hasPragma(fnType, EstablishesBorrowP)

proc canCarryBorrow(c: var FirContext; n: Cursor): bool =
  ## Only a reference-like value can carry a borrow past the expression that
  ## produced it. `for x in s: return x` reads through an iteration borrow but
  ## hands back a copy, and a case-of temp holding a plain field value is no
  ## different — in both the borrow ends at the load, so the type is what
  ## decides, not the path.
  let t = getType(c.typeCache, n)
  result = t.typeKind in {MutT, LentT, OutT} or isViewType(t)

proc isFreshCall(c: var FirContext; n: Cursor): bool =
  ## A call whose result is a new value owned by the caller: not `var`/`lent`,
  ## not a view and not `.establishesBorrow.`, so it aliases none of its
  ## arguments.
  result = n.isTagLit and n.exprKind in CallKinds and
    not canCarryBorrow(c, n) and not establishesBorrow(c, n)

# A location is the expression the lowered module writes for it: `(dot (at s
# i) f)` already says everything a borrow or a write needs — the variable it
# is rooted at, every field and index on the way, every pointer it goes
# through. The helpers below read that off the tree instead of keeping a copy.
# `follow` decides whether an inline temp is a location of its own or stands
# for the expression it was hoisted from (see `followsInto`).

proc followsInto(c: var FirContext; n: Cursor; follow: bool): bool =
  ## Does the inline temp `n` stand for the expression it was hoisted from?
  ## A `.establishesBorrow.` call must be looked through even when `follow` is
  ## off: `f(toOpenArray(s), s)` reaches us as `f(tmp, (haddr s))` and the
  ## alias is invisible unless we look through `tmp`. The type of such a temp
  ## is the view, not `var`/`out`/`lent`, so the modifier test does not catch
  ## it.
  ##
  ## A temp holding a fresh call result is the opposite case: it owns the
  ## value, so it is the root itself. Its `kill` sits at the end of the scope
  ## that evaluated it, which is exactly where the value dies, so a view of it
  ## escaping that scope or the proc is caught like any other local's.
  let s = n.symId
  if s notin c.p.inlineVars: return false
  let init = c.p.inlineVars.getOrQuit(s)
  result = not isFreshCall(c, init) and
    (follow or getType(c.typeCache, n).typeKind in {MutT, OutT, LentT} or
     establishesBorrow(c, init))

proc locInner(c: var FirContext; n: Cursor; follow: bool): Cursor =
  ## One step from the location `n` towards its root: the operand a selector,
  ## a dereference or a conversion applies to, or the expression a followed
  ## inline temp stands for. Nil when `n` is the root.
  result = default(Cursor)
  if n.isSymbol:
    if followsInto(c, n, follow):
      result = c.p.inlineVars.getOrQuit(n.symId)
  elif n.isTagLit:
    case n.exprKind
    of DotX, DdotX, AddrX, DerefX, HaddrX, HderefX, TupatX, ArratX, AtX, PatX:
      result = n.childCursor
    of ConvKinds:
      result = n.childCursor
      skip result # type
    of BaseobjX:
      result = n.childCursor
      skip result # type
      skip result # intlit
    of CallKinds:
      # A `var`/`lent`/view result is derived from the first argument (the
      # `var T` borrowing rule), and so is an `.establishesBorrow.` one. Any
      # other result is a fresh value the caller owns: `for e in
      # g.rules.getOrDefault(k)` iterates a temporary and borrows nothing of
      # `g`.
      if not isFreshCall(c, n):
        result = n.childCursor
        skip result # fn
    else:
      if n.finalIrKind in {EtupatV, VV}:
        result = n.childCursor

proc locRoot(c: var FirContext; n: Cursor; follow: bool): Cursor =
  ## The expression the location `n` is rooted at: a variable, a constant, a
  ## fresh value, or something no location can be read off.
  result = n
  var guard = 0
  while not cursorIsNil(result) and guard < 64:
    let inner = locInner(c, result, follow)
    if cursorIsNil(inner): break
    result = inner
    inc guard

proc locRootSym(c: var FirContext; n: Cursor; follow = true): SymId =
  ## The variable the location `n` is rooted at, or `NoSymId`.
  if cursorIsNil(n): return NoSymId
  let r = locRoot(c, n, follow)
  result = if r.isSymbol: r.symId else: NoSymId

func isConstantValue(n: Cursor): bool =
  result = n.isIntLit or n.isUIntLit or n.isCharLit or n.isFloatLit or
    n.isStringLit or
    (n.isTagLit and n.exprKind in {AconstrX, SetconstrX, TupconstrX, OconstrX,
                                   NilX, TrueX, FalseX})

proc borrowMode(c: var FirContext; n: Cursor; follow = true): BorrowableCheck =
  ## Whether a borrow of the location `n` can be tracked. An explicit `addr`
  ## anywhere on the way is the unchecked escape hatch.
  if cursorIsNil(n): return NotBorrowable
  var hasAddr = false
  var r = n
  var guard = 0
  while guard < 64:
    if r.isTagLit and r.exprKind == AddrX: hasAddr = true
    let inner = locInner(c, r, follow)
    if cursorIsNil(inner): break
    r = inner
    inc guard
  if isConstantValue(r):
    result = IsBorrowableFromConst
  elif hasAddr:
    result = HasAddr
  elif r.isTagLit and r.exprKind in CallKinds:
    # Nothing aliases a fresh value. One a view is taken of is hoisted into an
    # inline temp first and rooted there; only a transient use such as a `for`
    # loop iterating it gets here.
    result = IsBorrowableFromConst
  elif r.isSymbol:
    result = IsBorrowable
    let res = tryLoadSym(r.symId)
    if res.status == LacksNothing:
      let local = asLocal(res.decl)
      if local.kind in {GvarY, TvarY}:
        result = IsBorrowableFromGlobal
  else:
    result = NotBorrowable

func isTracked(m: BorrowableCheck): bool {.inline.} =
  m in {IsBorrowable, IsBorrowableFromGlobal}

proc derefsPointer(c: var FirContext; n: Cursor; kinds: set[TypeKind]): bool =
  ## Does `n` itself dereference a pointer of one of `kinds`?
  case n.exprKind
  of DerefX, DdotX:
    result = getType(c.typeCache, n.childCursor).typeKind in kinds
  of PatX:
    result = PtrT in kinds
  else:
    result = false

proc throughPointer(c: var FirContext; n: Cursor; kinds: set[TypeKind]): bool =
  ## Does the location `n` lie behind a pointer of one of `kinds`?
  result = false
  var r = n
  var guard = 0
  while not cursorIsNil(r) and guard < 64:
    if r.isTagLit and derefsPointer(c, r, kinds): return true
    r = locInner(c, r, true)
    inc guard

proc storageRoot(c: var FirContext; n: Cursor): SymId =
  ## The variable whose own storage holds the location `n`, or `NoSymId`.
  ## Behind a pointer there is none: writing `p[]` leaves `p` itself unchanged.
  if throughPointer(c, n, {PtrT, RefT}): NoSymId
  else: locRootSym(c, n)

proc writtenRoot(c: var FirContext; n: Cursor): SymId =
  ## The variable a write to the location `n` is attributed to, for
  ## invalidating what is derived from it: the walk `locInner` takes, up to the
  ## first symbol. An inline temp is a root of its own here, as it is for the
  ## locations derived from it — following `x.36` in `move(x.36)`, a temp for
  ## `x[j+1]`, would forget `x.len`. Behind a dereference there is no root, and
  ## the target of a call result is `varResultRoot`'s to find. Asks no type, so
  ## it serves the loop pre-scan too, which runs before the body's locals are
  ## declared.
  var r = n
  var guard = 0
  while not r.isSymbol and guard < 64:
    if r.isTagLit and r.exprKind in {DerefX, DdotX, PatX} + CallKinds: return NoSymId
    r = locInner(c, r, true)
    if cursorIsNil(r): return NoSymId
    inc guard
  result = if r.isSymbol: r.symId else: NoSymId

func isSelector(n: Cursor): bool {.inline.} =
  n.isTagLit and n.exprKind in {DotX, DdotX, TupatX, ArratX, AtX, PatX}

proc locSteps(c: var FirContext; n: Cursor; follow: bool): seq[Cursor] =
  ## The selections and the calls that lead from the root of the location `n` to
  ## `n`, in this order.
  result = @[]
  var r = n
  var guard = 0
  while guard < 64:
    let inner = locInner(c, r, follow)
    if cursorIsNil(inner): break
    if isSelector(r) or r.isTagLit and r.exprKind in CallKinds: result.add r
    r = inner
    inc guard
  for i in 0 ..< result.len div 2:
    swap result[i], result[result.len-1-i]

proc sameOrApart(c: var FirContext; a, b: Cursor): bool

proc sameSelection(a, b: Cursor): bool =
  ## Do the field selections `a` and `b` name the same field?
  var x = a.childCursor
  var y = b.childCursor
  skip x # the value selected from
  skip y
  result = x.isSymbol and y.isSymbol and x.symId == y.symId or
           x.isIntLit and y.isIntLit and x.intVal == y.intVal

proc endsBranchOf(c: var FirContext; objType: Cursor; disc, field: SymId): bool

proc selectorsDisjoint(c: var FirContext; a, b: Cursor): bool =
  ## Do the two selections of one value certainly pick different parts? The
  ## discriminator of a `case` section is no part of its own next to a field of
  ## the section: storing to it ends the branch the field lives in.
  var x = a.childCursor
  var y = b.childCursor
  skip x # the value selected from
  skip y
  if a.exprKind in {DotX, DdotX} and b.exprKind in {DotX, DdotX}:
    result = x.isSymbol and y.isSymbol and x.symId != y.symId
    if result:
      let objType = getType(c.typeCache, a.childCursor)
      result = not endsBranchOf(c, objType, x.symId, y.symId) and
               not endsBranchOf(c, objType, y.symId, x.symId)
  elif a.exprKind notin {DotX, DdotX} and b.exprKind notin {DotX, DdotX}:
    result = x.isIntLit and y.isIntLit and x.intVal != y.intVal
  else:
    result = false

proc overlaps(c: var FirContext; a: Cursor; followA: bool;
              b: Cursor; followB: bool): bool =
  ## Can the locations `a` and `b` share storage? Rooted at the same variable,
  ## one lies within the other unless a field or index selection on the way
  ## tells them apart: `a.b` and `a.c` do not overlap, `s[0]` and `s[1]` do not
  ## either, `s[i]` and `s[j]` may.
  let ra = locRootSym(c, a, followA)
  if ra == NoSymId or ra != locRootSym(c, b, followB): return false
  let x = locSteps(c, a, followA)
  let y = locSteps(c, b, followB)
  for i in 0 ..< min(x.len, y.len):
    if isSelector(x[i]) and isSelector(y[i]):
      if selectorsDisjoint(c, x[i], y[i]): return false
    elif not sameOrApart(c, x[i], y[i]):
      # what a routine returned may lie anywhere: `find(t).kids` in `t.root`
      return true
  result = true

proc withinOrApart(c: var FirContext; a, b: Cursor): bool =
  ## Is the location `a` a part of `b`, `b` itself, or apart from it? Like
  ## `s[i].x` and `s[j]`, whatever `i` and `j` are.
  let x = locSteps(c, a, true)
  let y = locSteps(c, b, true)
  result = x.len >= y.len
  var i = 0
  while result and i < y.len:
    if x[i].exprKind in {DotX, DdotX, TupatX} and x[i].exprKind == y[i].exprKind:
      result = sameSelection(x[i], y[i])
    elif not (isSelector(x[i]) and isSelector(y[i])):
      result = sameOrApart(c, x[i], y[i])
    inc i

proc readsInlineTemp(c: var FirContext; n: Cursor): bool =
  ## Is the location `n` read through a hoisted call's temp? Sinking it copies.
  result = false
  var r = n
  while not cursorIsNil(r):
    if r.isSymbol and r.symId in c.p.inlineVars: return true
    r = locInner(c, r, false)

proc checkBorrowConflict(c: var FirContext; mut: Cursor; info: NifLineInfo;
                         action = "mutated"; lentTemps: openArray[SymId] = [];
                         held = true) =
  ## `held`: also the borrows `flow.borrows` holds; a read that may move `mut`
  ## (`held = false`) conflicts only with the `lentTemps`.
  var conflict = false
  if held:
    for b in c.p.flow.borrows:
      if overlaps(c, mut, true, b.loc, true):
        conflict = true
        break
  if not readsInlineTemp(c, mut):
    for t in lentTemps:
      let init = c.p.inlineVars.getOrQuit(t)
      if overlaps(c, mut, true, init, true):
        conflict = true
        break
  if conflict:
    buildErr c, info, "'" & asNimCode(locRootSym(c, mut)) & "' is borrowed and cannot be " & action

proc noteStaleTemps(c: var FirContext; mut: Cursor; info: NifLineInfo) =
  ## `mut` is written while the temps in `lentTemps` wait for the call that
  ## reads them: `take(s[0], clearAll(s))`. One that lies in `mut` may refer to
  ## freed storage from now on (`checkStaleTemp`). A write to the location itself
  ## or to a part of it leaves it where it is.
  if c.p.lentTemps.len == 0 or not borrowMode(c, mut).isTracked: return
  let waiting = c.p.lentTemps
  for t in waiting:
    if t != c.p.boundTemp and t notin c.p.staleTemps:
      let init = c.p.inlineVars.getOrQuit(t)
      if overlaps(c, mut, true, init, true) and not withinOrApart(c, mut, init):
        c.p.staleTemps[t] = info

proc checkStaleTemp(c: var FirContext; n: Cursor) =
  ## `n` is read through a pointer, or copied together with what it owns, by the
  ## call that a hoisted temp was made for: the temp must still be good.
  if c.p.staleTemps.len == 0: return
  var r = n
  var guard = 0
  while not cursorIsNil(r) and guard < 64:
    if r.isSymbol and r.symId in c.p.staleTemps:
      buildErr c, c.p.staleTemps.getOrQuit(r.symId), "'" & asNimCode(locRootSym(c, r)) &
        "' is borrowed and cannot be mutated"
      c.p.staleTemps.del r.symId
      break
    r = locInner(c, r, true)
    inc guard

proc localInfoOf(c: var FirContext; s: SymId): LocalInfo =
  ## `getLocalInfo` only knows the locals of the proc under analysis; a global
  ## carries a module suffix and has to be loaded from disk.
  result = getLocalInfo(c.typeCache, s)
  if result.kind == NoSym:
    let res = tryLoadSym(s)
    if res.status == LacksNothing:
      let l = asLocal(res.decl)
      result = LocalInfo(kind: l.kind, typ: l.typ, val: l.val)

proc diesWithProc(c: var FirContext; s: SymId): bool =
  ## Locals are gone once the proc returns; params, globals and consts are not.
  result = localInfoOf(c, s).kind in {VarY, LetY, CursorY}

proc outlivesProc(c: var FirContext; s: SymId): bool =
  ## Storing here makes the value observable after the proc has returned:
  ## `result` flows out through the return, a global simply stays, and a
  ## `var`/`out` param writes through to a location the caller owns.
  if s == c.p.resultSym: return true
  let x = localInfoOf(c, s)
  result = x.kind in {GvarY, TvarY, GletY, TletY} or
           (isParamLike(x.kind) and x.typ.typeKind in {MutT, OutT})

proc derivesView(c: var FirContext; n: Cursor): bool =
  ## A call whose result is a view, or holds one, made from its first
  ## argument: `half(s)`, `reader(s)`. Like a `var T` result it borrows from
  ## that argument ("Var return type" in the spec), and `locInner` follows the
  ## call into it. A view of what a pointer points to borrows nothing the
  ## pointer variable owns: `toOpenArray(p, 0, 3)` for a `ptr UncheckedArray`.
  ## Only `.establishesBorrow` says otherwise.
  result = false
  if n.isTagLit and n.exprKind in CallKinds:
    if establishesBorrow(c, n):
      result = true
    elif isViewType(getType(c.typeCache, n)):
      var arg = n.childCursor
      skip arg # fn
      result = arg.hasMore and toTypeImpl(getType(c.typeCache, arg)).typeKind notin
        {PtrT, RefT, PointerT, CstringT}

proc borrowsCarriedBy(c: var FirContext; value: Cursor;
                      dest: var seq[BorrowInfo]) =
  ## The borrows `value` carries: the ones already held by the symbol
  ## (`let v = toOpenArray(a)` … `g = v`), one the expression establishes on
  ## the spot (`g = toOpenArray(a)`, `g = reader(a)`), the ones held by the
  ## inline temp the value was hoisted into (`return toOpenArray(a)` becomes
  ## `(let `x …) (ret `x)`), and those of the views a constructor or a
  ## conversion stores (`Reader(data: toOpenArray(a))`, `D(toOpenArray(a))`).
  let s = extractSymId(value)
  if s != NoSymId:
    for b in c.p.flow.borrows:
      if b.borrower == s:
        dest.add b
    if s in c.p.inlineVars:
      let init = c.p.inlineVars.getOrQuit(s)
      borrowsCarriedBy(c, init, dest)
  elif derivesView(c, value):
    dest.add BorrowInfo(loc: value, info: value.info)
  elif value.isTagLit:
    # a borrow a part of the value carries is reported at the whole value,
    # like any other
    let first = dest.len
    case value.exprKind
    of HconvX, ConvX, DconvX:
      var n = value.childCursor
      skip n # type
      borrowsCarriedBy(c, n, dest)
    of OconstrX, TupconstrX, AconstrX:
      var n = value.childCursor
      skip n # type
      while n.hasMore:
        var v = n
        if v.substructureKind == KvU:
          v = v.childCursor
          skip v # the field
        if canCarryBorrow(c, v):
          borrowsCarriedBy(c, v, dest)
        skip n
    else:
      discard
    for i in first ..< dest.len: dest[i].info = value.info

proc borrowsCarriedBy(c: var FirContext; value: Cursor): seq[BorrowInfo] =
  result = @[]
  borrowsCarriedBy(c, value, result)

proc borrowedName(c: var FirContext; root: SymId): string =
  ## What a borrow is *of*, for a message: a hoisted temp has no name the user
  ## ever wrote.
  if root in c.p.inlineVars: "a temporary"
  else: "'" & asNimCode(root) & "'"

proc checkBorrowOutlivesProc(c: var FirContext; value: Cursor) =
  ## A borrow must not outlive what it borrows from. `g = toOpenArray(a)` for a
  ## local `a` leaves `g` pointing into a dead frame, which no amount of
  ## mutation checking downstream can catch — by then the owner is gone.
  if not canCarryBorrow(c, value): return
  for b in borrowsCarriedBy(c, value):
    let root = locRootSym(c, b.loc)
    if borrowMode(c, b.loc) == IsBorrowable and diesWithProc(c, root):
      buildErr c, value.info, "borrow of " & borrowedName(c, root) &
        " escapes the proc; it does not live long enough"
      break

proc checkResultBorrow(c: var FirContext; value: Cursor) =
  ## A view the routine returns may only borrow from its first parameter — the
  ## rule `var T` results follow, and the one parameter the calling convention
  ## guarantees to be the caller's own storage (`firstParamPassedByRef`). Any
  ## other parameter can be a copy that dies with the call: a short `string`
  ## keeps its characters inline (#2837).
  if canCarryBorrow(c, value):
    for b in borrowsCarriedBy(c, value):
      let root = locRootSym(c, b.loc)
      if root in c.p.laterParams and borrowMode(c, b.loc) == IsBorrowable:
        buildErr c, value.info, "borrow of " & borrowedName(c, root) &
          " escapes the proc; a returned view can only borrow from the first parameter"
        break

proc checkEscapingBorrow(c: var FirContext; value: Cursor; destRoot: SymId) =
  if destRoot != NoSymId and outlivesProc(c, destRoot):
    checkBorrowOutlivesProc(c, value)
    if destRoot == c.p.resultSym: checkResultBorrow(c, value)

func endBorrow(c: var FirContext; sym: SymId) =
  c.p.flow.borrows.endBorrowsOf sym

template getVarId(c: var FirContext; symId: SymId): VarId = VarId(symId)

proc assumeEnsures(c: var FirContext; call: Cursor; resultVar: VarId;
                   olds: Table[string, VarId]; resultSym = NoSymId)
proc operandRange(c: var FirContext; n: Cursor; lo, hi: var xint)

proc analyseIfDerived(c: var FirContext; n: Cursor; call: var CallContext) =
  ## A guard operand that turns out to be a *derived* location (`s.len`, and so
  ## a call) is consumed by the fact machinery rather than by `traverseExpr`, so
  ## it would otherwise escape analysis entirely — including its own contract.
  ## A bare symbol is deliberately not traversed: that is what the code this
  ## replaced did, and traversing one would re-open init questions the guard has
  ## nothing to do with.
  if extractSymId(n) == NoSymId:
    var probe = n
    traverseExpr c, probe, call

proc staticRangeBounds(typ: Cursor; lo, hi: var xint): bool =
  ## Extract the statically-known integer bounds of a `range[lo..hi]` type,
  ## resolving a named range type (a `Symbol`) to its definition. Returns false
  ## for non-range or non-static ranges (which the caller leaves untouched).
  var t = typ
  var guard = 0
  while t.isSymbol and guard < 8:
    let s = tryLoadSym(t.symId)
    if s.status != LacksNothing or s.decl.symKind != TypeY: return false
    t = asTypeDecl(s.decl).body
    inc guard
  if t.typeKind != RangetypeT: return false
  var r = t
  inc r        # skip rangetype tag
  skip r       # skip base type
  case r.kind
  of IntLit: lo = createXint(r.intVal)
  of UIntLit: lo = createXint(r.uintVal)
  else: return false
  inc r
  case r.kind
  of IntLit: hi = createXint(r.intVal)
  of UIntLit: hi = createXint(r.uintVal)
  else: return false
  result = lo <= hi

proc integerTypeBounds(bits: int; typ: Cursor; lo, hi: var xint): bool =
  ## The bounds a builtin integer type's *width* states: `(u 8)` holds `0..255`,
  ## `(i 16)` holds `-32768..32767`, `char` is 8 bits. A value of such a type
  ## cannot be anything else, so `byte(x shr a)` indexes a 256-element table
  ## without a single fact about `x`.
  result = false
  var t = typ
  var guard = 0
  var resolved = true
  while t.isSymbol and guard < 8 and resolved:
    let s = tryLoadSym(t.symId)
    if s.status == LacksNothing and s.decl.symKind == TypeY:
      t = asTypeDecl(s.decl).body
    else:
      resolved = false
    inc guard
  let k = t.typeKind
  if resolved and k in {IntT, UIntT, CharT}:
    var width = 8
    if k != CharT:
      var w = t
      inc w
      width = if w.kind == IntLit and w.intVal > 0: int(w.intVal) else: bits
    if width >= 1 and width <= 64:
      if k == IntT:
        hi = (createXint(1'i64) shl (width - 1)) - createXint(1'i64)
        lo = -hi - createXint(1'i64)
      else:
        lo = zero()
        hi = if width == 64: createXint(high(uint64)) else: (createXint(1'i64) shl width) - createXint(1'i64)
      result = not lo.isNaN and not hi.isNaN

proc arithType(typ: Cursor): Cursor =
  ## The builtin type an operation of type `typ` is carried out in: an alias,
  ## a `range` and a `distinct` compute in their base type.
  result = typ
  var guard = 0
  while guard < 8:
    inc guard
    if result.isSymbol:
      let s = tryLoadSym(result.symId)
      if s.status != LacksNothing or s.decl.symKind != TypeY: break
      result = asTypeDecl(s.decl).body
    elif result.typeKind in {RangetypeT, DistinctT}:
      result = sub(result)
    else:
      break

proc typeWraps(typ: Cursor): bool =
  ## Does `+`, `-`, `*` or `shl` of type `typ` turn a result outside the type
  ## into a *different value* of it? That is what unsigned arithmetic does, at
  ## every width: "Unsigned operations all wrap around; they cannot lead to
  ## over- or underflow errors" (doc/language.md). Such an operation is not the
  ## mathematical one the difference rules read it as until its operands are
  ## known to keep it in range: `if i + 1 < 2` says nothing about `i` when `i`
  ## may be `high(uint64)`. Signed arithmetic wraps too (#2840): C is compiled
  ## with `-fwrapv`.
  result = arithType(typ).typeKind in {IntT, UIntT}

proc foldWraps(bits: int; n: Cursor): bool =
  ## Does a wrapping operation inside the constant `n` fold to a
  ## value outside its type? `tryEvalOrdinal` folds over 64 bits only, so
  ## `255'u8 + 1` comes back as 256 where the program computes 0.
  result = false
  if not n.isTagLit: return false
  if n.exprKind in {AddX, SubX, MulX, NegX, ShlX}:
    var t = n
    t = sub(t)
    if typeWraps(t):
      let v = tryEvalOrdinal(bits, n)
      var tLo = zero()
      var tHi = zero()
      if not v.isNaN and (not integerTypeBounds(bits, arithType(t), tLo, tHi) or
          v < tLo or tHi < v):
        return true
  var r = n
  r = sub(r)
  while r.hasMore and not result:
    result = foldWraps(bits, r)
    skip r

proc foldOrdinal(bits: int; n: Cursor): xint =
  ## `tryEvalOrdinal`, but NaN for a constant whose folded value is not the one
  ## the program computes (`foldWraps`).
  result = tryEvalOrdinal(bits, n)
  if not result.isNaN and foldWraps(bits, n): result = createNaN()

const
  ArithmeticExprs = {AddX, SubX, MulX, DivX, ModX, NegX, ShlX, ShrX, AshrX,
                     BitandX, BitorX, BitxorX, BitnotX}

proc valueBounds(c: var FirContext; n: Cursor; lo, hi: var xint; depth = 0;
                 keepWrap = false): bool =
  ## The interval `n` lies in by its *shape* alone — no flow facts: a constant,
  ## `a and k` (`0..k` for a constant `k >= 0`, whatever `a` is), `a shr k` of a
  ## non-negative bounded `a`, a conversion whose target type holds the
  ## operand's interval, and at least the type of any integer operation, which
  ## wraps. What bit-twiddling code computes an index from —
  ## `HexChars[(n and 0xF0) shr 4]`, `bits[u shr IntShift]` — is exactly this,
  ## and none of it is expressible as `a <= b + c`.
  result = false
  if depth <= 8:
    let folded = foldOrdinal(c.bits, n)
    if not folded.isNaN:
      lo = folded
      hi = folded
      result = true
    else:
      case n.exprKind
      of BitandX:
        var d = n
        d = sub(d)
        skip d # the type operand
        var aLo = zero()
        var aHi = zero()
        let leftBounded = valueBounds(c, d, aLo, aHi, depth+1)
        skip d
        var bLo = zero()
        var bHi = zero()
        if valueBounds(c, d, bLo, bHi, depth+1) and bLo == bHi and zero() <= bLo:
          lo = zero()
          hi = if leftBounded and zero() <= aLo: min(aHi, bHi) else: bHi
          result = true
      of BitorX, BitxorX:
        # Of two non-negative operands, `a or b` and `a xor b` set no bit above
        # the higher one's top bit: `0 .. 2^bitlen(max(aHi, bHi)) - 1`. And
        # `or` clears none, so it is at least the larger low bound. What the
        # UTF-8 encoders hand `chr`: `chr((i shr 6) or 0b110_00000)`.
        let isOr = n.exprKind == BitorX
        var d = n
        d = sub(d)
        skip d # the type operand
        var aLo = zero()
        var aHi = zero()
        if valueBounds(c, d, aLo, aHi, depth+1) and zero() <= aLo:
          skip d
          var bLo = zero()
          var bHi = zero()
          if valueBounds(c, d, bLo, bHi, depth+1) and zero() <= bLo:
            let top = max(aHi, bHi)
            var p = createXint(1'i64)
            while p <= top and p < createXint(high(int64)) div createXint(2'i64):
              p = p * createXint(2'i64)
            if top < p:
              lo = if isOr: max(aLo, bLo) else: zero()
              hi = p - createXint(1'i64)
              result = true
      of ShrX, AshrX:
        var d = n
        d = sub(d)
        skip d # the type operand
        var aLo = zero()
        var aHi = zero()
        if valueBounds(c, d, aLo, aHi, depth+1) and zero() <= aLo:
          skip d
          var err = false
          let k = asSigned((foldOrdinal(c.bits, d)), err)
          if not err and k >= 0 and k < 64:
            lo = aLo shr int(k)
            hi = aHi shr int(k)
            result = not lo.isNaN and not hi.isNaN
      of HconvX, ConvX:
        var d = n
        d = sub(d)
        let target = d
        skip d
        var tLo = zero()
        var tHi = zero()
        if integerTypeBounds(c.bits, target, tLo, tHi):
          if valueBounds(c, d, lo, hi, depth+1) and tLo <= lo and hi <= tHi:
            result = true
          else:
            # Whatever the operand, the converted value is one of the target
            # type's: `byte(x shr a)` is `0..255`.
            lo = tLo
            hi = tHi
            result = true
      of AddX, SubX:
        let isSub = n.exprKind == SubX
        var d = n
        d = sub(d)
        skip d # the type operand
        var aLo = zero()
        var aHi = zero()
        if valueBounds(c, d, aLo, aHi, depth+1):
          skip d
          var bLo = zero()
          var bHi = zero()
          if valueBounds(c, d, bLo, bHi, depth+1):
            lo = if isSub: aLo - bHi else: aLo + bLo
            hi = if isSub: aHi - bLo else: aHi + bHi
            result = not lo.isNaN and not hi.isNaN
      of SizeofX:
        # `sizeof(T)` of a type whose layout is not up to the backend (`strict`
        # gives up on objects): what `toHex[T](x)` hands its `len: Positive`
        let s = getSize(n.childCursor, c.bits div 8, strict = true)
        if not s.isNaN and zero() < s:
          lo = s
          hi = s
          result = true
      of SufX:
        # `15'u8` is `(suf 15u "u8")`
        var d = n
        d = sub(d)
        result = valueBounds(c, d, lo, hi, depth+1)
      of MulX:
        var d = n
        d = sub(d)
        skip d # the type operand
        var aLo = zero()
        var aHi = zero()
        if valueBounds(c, d, aLo, aHi, depth+1):
          skip d
          var bLo = zero()
          var bHi = zero()
          if valueBounds(c, d, bLo, bHi, depth+1):
            # the extremes of a product of intervals are among its corners
            let p1 = aLo * bLo
            let p2 = aLo * bHi
            let p3 = aHi * bLo
            let p4 = aHi * bHi
            lo = min(min(p1, p2), min(p3, p4))
            hi = max(max(p1, p2), max(p3, p4))
            result = not (p1.isNaN or p2.isNaN or p3.isNaN or p4.isNaN)
      of ModX, DivX, ShlX:
        # by a positive constant only; `mod` keeps the sign of the dividend
        let k = n.exprKind
        var d = n
        d = sub(d)
        skip d # the type operand
        var aLo = zero()
        var aHi = zero()
        if valueBounds(c, d, aLo, aHi, depth+1):
          skip d
          var bLo = zero()
          var bHi = zero()
          if valueBounds(c, d, bLo, bHi, depth+1) and bLo == bHi and zero() < bLo:
            case k
            of ModX:
              let top = bLo - createXint(1'i64)
              if zero() <= aLo:
                lo = zero()
                hi = min(aHi, top)
              else:
                lo = -top
                hi = if aHi < zero(): zero() else: top
              result = true
            of DivX:
              if zero() <= aLo:
                lo = aLo div bLo
                hi = aHi div bLo
                result = not lo.isNaN and not hi.isNaN
            else:
              if zero() <= aLo and bLo < createXint(63'i64):
                var err = false
                let shift = asSigned(bLo, err)
                if not err:
                  lo = aLo shl int(shift)
                  hi = aHi shl int(shift)
                  result = not lo.isNaN and not hi.isNaN
      else:
        discard
      if not keepWrap and n.exprKind in ArithmeticExprs:
        # The interval above is the *mathematical* one. An operation on an
        # integer type `T` yields a value of `T` whatever its operands, since
        # it wraps (doc/language.md). So where the interval leaves `T`, or the
        # operands gave none (`x * 3'u64` of an unbounded `x`, or one past
        # what `xint` holds), the value is merely some value of `T`.
        var t = n
        t = sub(t)
        if typeWraps(t):
          var tLo = zero()
          var tHi = zero()
          if not integerTypeBounds(c.bits, arithType(t), tLo, tHi):
            if n.exprKind in {AddX, SubX, MulX, ShlX}: result = false
          elif not result or lo < tLo or tHi < hi:
            lo = tLo
            hi = tHi
            result = true
      if not result and (n.isSymbol or
          n.exprKind in {DotX, DdotX, TupatX, HderefX, DerefX, ArratX, AtX, PatX}):
        # a location lies in whatever the flow facts bound it to
        var fLo = createNaN()
        var fHi = createNaN()
        operandRange(c, n, fLo, fHi)
        if not fLo.isNaN and not fHi.isNaN:
          lo = fLo
          hi = fHi
          result = true
        elif not c.prescanning:
          # ... and in whatever its type holds: a `uint8` is `0..255`, and so
          # is a `lent uint8` a loop variable is bound as
          var t = getType(c.typeCache, n)
          while t.typeKind in {LentT, SinkT, MutT, OutT, OwnedT}:
            t = sub(t)
          result = integerTypeBounds(c.bits, t, lo, hi) or staticRangeBounds(t, lo, hi)
          # ... narrowed by the one end the facts do know: `digits <= 99` for
          # a `uint32` is `0..99`
          if result and not fLo.isNaN and lo < fLo: lo = fLo
          if result and not fHi.isNaN and fHi < hi: hi = fHi
          if result and hi < lo: result = false
      if not result and n.exprKind in {DotX, DdotX}:
        # A field of a `range` type is in that range whatever path it is read
        # by — through a pointer, too, where no flow fact may be kept because of
        # aliasing: every write to such a field owes the range.
        result = staticRangeBounds(getType(c.typeCache, n), lo, hi)

# --- Derived locations: `s.len`, `x.f.g`, `len(s)` ---
#
# `inferle` reasons about `VarId`s, and until now a `VarId` was always a plain
# variable (`VarId(symId)`, with `VarId(0)` the constant zero). That made the
# most important contract in the language unprovable: `seq`/`string` indexing is
# written as `.requires: i < s.len and i >= 0`, and `s.len` is neither a literal
# nor a local.
#
# So a *derived location* — a field path, or a call to a side-effect-free unary
# routine — gets a `VarId` of its own, allocated from the negative range
# (`InvalidVarId` is -1, derived ids start at -2) where it can never collide
# with a `SymId`. Two spellings of the same location must land on the same id,
# which is what "canonical key" means here:
#
#   s.len  written by the caller   ->  (call len s)
#   s.len  written inside seqimpl  ->  (dot s len)
#
# are the same location, and they converge because a call whose body is nothing
# but `result = <path over the parameter>` is *looked through*. Where the body
# is not that simple (`string.len`), the call itself is the key — sound because
# a `func` in Nimony "does not access global or thread-local variables and does
# not call any routine that has side effects" (doc/language.md), so its value is
# a function of its argument alone, and the argument's root is what a write
# invalidates.

const
  FirstDerivedVarId = -2
  MaxLocationDepth = 6   ## bounds accessor look-through and path nesting

proc keepsValue(c: var FirContext; conv: Cursor; facts: bool): bool =
  ## Does the conversion `conv` hand on its operand's value unchanged? A
  ## conversion to an integer type does only where that type holds every value
  ## of the operand's: `int64(a)` of an `int32` is `a`, but `uint32(a)` is not
  ## (`-1` becomes `high(uint32)`), and neither is `uint8(i)` of an `int` —
  ## unless, with `facts`, the flow facts keep the operand inside it: `uint(m)`
  ## under `0 <= m`. Only for an operand of the scope being analysed: a
  ## callee's parameter can share a symbol with a local here.
  var n = conv
  n = sub(n)
  var tLo = zero()
  var tHi = zero()
  if not integerTypeBounds(c.bits, arithType(n), tLo, tHi): return true
  skip n # the target type
  var src = default(Cursor)
  if n.isSymbol:
    if facts: src = lookupSymbol(c.typeCache, n.symId)
  elif n.kind in {IntLit, UIntLit}:
    let v = if n.kind == IntLit: createXint(n.intVal) else: createXint(n.uintVal)
    return tLo <= v and v <= tHi
  elif n.isTagLit and n.exprKind in ArithmeticExprs + {ConvX, HconvX, CastX}:
    src = sub(n) # the type operand
  elif facts and not c.prescanning:
    # an operand of the scope being analysed has a type the cache knows
    src = getType(c.typeCache, n)
  if cursorIsNil(src): return false
  while src.typeKind in {LentT, SinkT, MutT, OutT, OwnedT}:
    src = sub(src)
  src = arithType(src)
  if src.typeKind == BoolT: return true
  var sLo = zero()
  var sHi = zero()
  if src.typeKind in {EnumT, OnumT, AnumT}:
    # an enum is judged by the ordinals it declares: `eNeg = -1` does not
    # survive `uint32`, nor `eb = 200` an `int8`
    let b = enumBounds(src)
    if b.lo.isNaN or b.hi.isNaN: return false
    sLo = b.lo
    sHi = b.hi
  elif not integerTypeBounds(c.bits, src, sLo, sHi): return false
  if facts and not (tLo <= sLo and sHi <= tHi):
    var fLo = createNaN()
    var fHi = createNaN()
    operandRange(c, n, fLo, fHi)
    if not fLo.isNaN and sLo < fLo: sLo = fLo
    if not fHi.isNaN and fHi < sHi: sHi = fHi
  result = tLo <= sLo and sHi <= tHi

proc peelExpr(c: var FirContext; n: Cursor; facts = false): Cursor =
  ## Look through the wrappers a value picks up on its way into a parameter or
  ## out of a location: conversions that keep its value (`keepsValue`), the
  ## hidden address of a `var` argument, a literal's type suffix.
  result = n
  var guard = 0
  while guard < MaxLocationDepth:
    inc guard
    case result.exprKind
    of HconvX, ConvX:
      if not keepsValue(c, result, facts): break
      inc result
      skip result # the target type
    of HaddrX, HderefX, ParX, SufX:
      inc result
    else: break

proc argOf(c: var FirContext; n: Cursor; subst: Table[SymId, Cursor];
           own = false): Cursor =
  ## `n` with a substituted symbol replaced by the expression it stands for: a
  ## callee's parameter by the argument written at the call site, or an
  ## accessor's parameter by the expression it was applied to. `subst` is empty
  ## wherever the symbols already are the ones to reason about.
  result = peelExpr(c, n, facts = own or subst.len == 0)
  if result.isSymbol and subst.hasKey(result.symId):
    result = peelExpr(c, subst.getOrQuit(result.symId), facts = true)

proc addSubstituted(dest: var TokenBuf; n: Cursor; subst: Table[SymId, Cursor];
                     sameRoutine = false) =
  ## `n` with every substituted symbol replaced by the expression it stands for.
  ## An argument is an expression of the caller and is copied as it is; with
  ## `sameRoutine` the replacements belong to the routine `n` is from (an
  ## accessor's temps) and are substituted in turn.
  var n = n
  case n.kind
  of Symbol:
    if subst.hasKey(n.symId):
      if sameRoutine:
        addSubstituted(dest, subst.getOrQuit(n.symId), subst, sameRoutine)
      else:
        dest.addSubtree subst.getOrQuit(n.symId)
    else:
      dest.addSubtree n
  of TagLit:
    # A field shares its symbol with a parameter of the same name, not its
    # identity: the selector of a `dot`/`ddot` and the key of a `kv` stay.
    let isSel = n.exprKind in {DotX, DdotX}
    let isKey = n.substructureKind == KvU
    dest.addParLe(n.cursorTagId, n.info)
    n.into:
      if (isSel or isKey) and n.hasMore:
        if isSel: addSubstituted(dest, n, subst, sameRoutine) # the object
        else: dest.addSubtree n # the field name
        skip n
      while n.hasMore:
        if isSel: dest.addSubtree n # field selector, depth, access token
        else: addSubstituted(dest, n, subst, sameRoutine)
        skip n
      dest.addParRi(n.endInfo)
  else:
    dest.addSubtree n

proc substitutes(c: var FirContext; n: Cursor; subst: Table[SymId, Cursor]): bool =
  ## Whether `argOf(n, subst)` replaces `n`. The replacement is an expression of
  ## the caller: it must be read with no substitution, because a caller's local
  ## can carry the same symbol id as a callee's parameter.
  let p = peelExpr(c, n)
  result = p.isSymbol and subst.hasKey(p.symId)

func derivedIdOf(c: var FirContext; key: string; root: SymId): VarId =
  if c.derivedIds.hasKey(key):
    result = c.derivedIds.getOrDefault(key)
  else:
    c.derivedRoots.add root
    c.derivedKeys.add key
    result = VarId(FirstDerivedVarId - (c.derivedRoots.len - 1))
    c.derivedIds[key] = result

proc invalidateDerivedFrom(c: var FirContext; root: SymId) =
  ## Everything derived from `root` is stale once `root` — or anything inside
  ## it — is written. Coarse on purpose: writing `d.head` also drops `d.count`.
  ## Projected, not dropped, like `invalidateWrittenPath`: after `best = h`,
  ## `best.thing == h.thing` and `h.thing < 3`, a new `h` must leave
  ## `best.thing < 3` behind. Every location of `root` goes, so what remains
  ## mentions none of them.
  for i in 0 ..< c.derivedRoots.len:
    if c.derivedRoots[i] == root:
      projectOut(c.facts, VarId(FirstDerivedVarId - i))

func isElementWrite(n: Cursor): bool {.inline.} =
  ## A write to one element of an array or of a pointer's target: it changes
  ## that element and nothing else. No derived location is keyed through an
  ## element, so none can be its target.
  n.exprKind in {ArratX, PatX, AtX}

func keyUnder(derived, written: string): bool =
  ## Is the location keyed `derived` reached through the one keyed `written`?
  ## Either it lies below it (`written` is a prefix, ending at a component
  ## boundary), or it is a call over some part of the root — an opaque function
  ## of the whole value, which any write may change.
  if derived.startsWith(written):
    result = derived.len == written.len or derived[written.len] in {'.', '-'}
  elif derived.len > 0 and derived[0] == 'c':
    # `c<fn>(<arg>)` is a function of the location `arg` alone: stale when the
    # write reaches into `arg` or lands on something `arg` lies within, not
    # when it hits a sibling — `p.kind = k` leaves `len(p.current)` alone.
    let open = derived.find('(')
    if open < 0 or derived[derived.len-1] != ')':
      result = true
    else:
      let arg = derived.substr(open+1, derived.len-2)
      result = keyUnder(arg, written) or keyUnder(written, arg)
  else:
    result = false

proc typeBody(c: var FirContext; typ: Cursor; t: var Cursor): bool =
  ## Follows the type names in `typ` to the body they stand for, into `t`.
  ## False if a declaration cannot be loaded or is a union: either way nothing
  ## is known about how its fields are laid out.
  t = typ
  var guard = 0
  result = true
  while result and t.isSymbol and guard < 8:
    var declCursor = default(Cursor)
    if c.moduleTypes.hasKey(t.symId):
      declCursor = c.moduleTypes.getOrQuit(t.symId)
    else:
      let decl = tryLoadSym(t.symId)
      if decl.status != LacksNothing or decl.decl.symKind != TypeY:
        result = false
      else:
        declCursor = decl.decl
    if result:
      let td = asTypeDecl(declCursor)
      if hasPragma(td.pragmas, UnionP):
        result = false
      else:
        t = td.body
        inc guard

proc hasOverlappingFields(c: var FirContext; objType: Cursor): bool =
  ## A variant object or a union: writing one field may change another.
  var t = default(Cursor)
  if not typeBody(c, objType, t): return true
  result = false
  if t.typeKind in {PtrT, RefT, MutT}:
    t = sub(t)
    return hasOverlappingFields(c, t)
  if t.typeKind != ObjectT: return true
  var f = t
  f = sub(f)
  skip f # the inheritance slot
  while f.hasMore:
    if f.substructureKind == CaseU: return true
    skip f

proc sharesStorage(c: var FirContext; objType: Cursor; field: SymId): bool =
  ## May a write to this field change another one? So for a field of a union and
  ## for one of a `case` section: whatever is not found as a plain field of the
  ## object or of one it inherits from.
  var t = default(Cursor)
  if not typeBody(c, skipModifier(objType), t) or t.typeKind != ObjectT: return true
  var f = sub(t)
  let parent = f
  skip f
  while f.hasMore:
    if f.substructureKind in {FldU, GfldU} and f.childCursor.symId == field: return false
    skip f
  result = parent.isDotToken or sharesStorage(c, parent, field)

proc sectionEnds(n: Cursor; disc, field: SymId; inside: bool): bool =
  ## Does the part `n` of an object body declare `field` in a `case` section of
  ## `disc`? `inside`: `n` lies in such a section already.
  result = false
  case n.substructureKind
  of FldU, GfldU:
    result = inside and n.childCursor.symId == field
  of CaseU:
    var r = n.childCursor # the discriminator
    result = sectionEnds(r, disc, field, inside)
    let ended = inside or r.childCursor.symId == disc
    skip r
    while r.hasMore and not result:
      result = sectionEnds(r, disc, field, ended)
      skip r
  of OfU:
    var r = n.childCursor
    skip r # the labels
    result = sectionEnds(r, disc, field, inside)
  of ElseU, StmtsU:
    var r = n.childCursor
    while r.hasMore and not result:
      result = sectionEnds(r, disc, field, inside)
      skip r
  else:
    discard

proc endsBranchOf(c: var FirContext; objType: Cursor; disc, field: SymId): bool =
  ## Is `disc` the discriminator of a `case` section that holds `field`, in the
  ## object or in one it inherits from?
  var t = default(Cursor)
  if not typeBody(c, skipModifier(objType), t): return false
  if t.typeKind in {PtrT, RefT}: return endsBranchOf(c, t.childCursor, disc, field)
  if t.typeKind != ObjectT: return false
  var f = sub(t)
  let parent = f
  skip f
  while f.hasMore:
    if sectionEnds(f, disc, field, false): return true
    skip f
  result = not parent.isDotToken and endsBranchOf(c, parent, disc, field)

proc storedLocation(c: var FirContext; dest: Cursor): Cursor =
  ## The smallest location that holds everything a store to `dest` can change:
  ## for a field that shares its storage, the object it is a field of. No
  ## location is keyed through an element, so for a part of one, `s.a[i].v`, it
  ## is the array `s.a`.
  result = dest
  var r = dest
  while r.exprKind in {DotX, TupatX, ArratX, AtX}:
    let part = r
    r = sub(r)
    if part.exprKind in {ArratX, AtX}: result = r
    elif part.exprKind == DotX:
      var field = r
      skip field
      if sharesStorage(c, getType(c.typeCache, r), field.symId): result = r

proc invalidateAllDerived(c: var FirContext) =
  ## A write we cannot attribute to a root (through a pointer, say) may have hit
  ## any derived location. A slot without a root is the analysis's own
  ## (`#boundvalue`, an `old(…)` snapshot) and names no location a write
  ## reaches.
  for i in 0 ..< c.derivedRoots.len:
    if c.derivedRoots[i] != NoSymId:
      invalidateFactsAbout(c.facts, VarId(FirstDerivedVarId - i))

# --- Aliasing: barriers end what is known about shared variables ---
#
# See `aliasing.nim` for which variables are shared and what is a barrier.

proc isShared(c: var FirContext; s: SymId): bool =
  s in c.p.aliased or s in c.p.borrowedParams or
    localInfoOf(c, s).kind in {GvarY, TvarY}

proc forgetShared(c: var FirContext; spared: openArray[SymId] = []) =
  ## A barrier: what is known about every shared variable, and about what is
  ## derived from it, goes; what the facts connected through it stays
  ## (`projectOut`). The `spared` variables are the ones the barrier writes by
  ## name, which is accounted for where the write is made.
  var vars = initHashSet[VarId]() # collected first: `projectOut` edits the facts
  for i in 0 ..< c.facts.len:
    for v in [c.facts[i].a, c.facts[i].b]:
      if int(v) > 0 or int(v) <= FirstDerivedVarId: vars.incl v
  for n in c.facts.nilFacts:
    let v = if n.a == NilVarId: n.b else: n.a
    if int(v) > 0 or int(v) <= FirstDerivedVarId: vars.incl v
  for n in c.facts.neFacts:
    for v in [n.a, n.b]:
      if int(v) > 0 or int(v) <= FirstDerivedVarId: vars.incl v
  for v in vars:
    let root = if int(v) > 0: SymId(int(v))
               else: c.derivedRoots[FirstDerivedVarId - int(v)]
    if root != NoSymId and root notin spared and isShared(c, root):
      projectOut(c.facts, v)

proc destroyIsBarrier(c: var FirContext; kind: SymKind; typ: Cursor): bool {.inline.} =
  kind in {VarY, LetY} and destroyHasSideEffect(c.lifter[], typ)

proc killIsBarrier(c: var FirContext; kill: Cursor): bool =
  ## Does a local the `(kill …)` ends die by a `=destroy` that is a barrier?
  result = false
  var r = kill
  r.into:
    while r.hasMore:
      let s = extractSymId(r)
      if s != NoSymId:
        let li = getLocalInfo(c.typeCache, s)
        if destroyIsBarrier(c, li.kind, li.typ): result = true
      skip r

proc isKeyableCall(fnSym: SymId): bool =
  ## May a call to `fnSym` stand for a location of its own?
  ##
  ## Two conditions. It must be side-effect free, which in Nimony means it
  ## "does not access global or thread-local variables and does not call any
  ## routine that has side effects" (doc/language.md) — that is what makes its
  ## value a function of its argument alone, so that invalidating the argument's
  ## root invalidates the call. And it must return an integer, which keeps this
  ## escape hatch to the arithmetic facts it exists for (`len`) instead of
  ## quietly asserting that two calls returning fresh objects are the same
  ## object.
  let s = tryLoadSym(fnSym)
  if s.status != LacksNothing: return false
  if not isRoutine(s.decl.symKind): return false
  let r = asRoutine(s.decl)
  if cursorIsNil(r.pragmas) or cursorIsNil(r.retType): return false
  if r.retType.typeKind notin {IT, UT}: return false
  if hasPragma(r.pragmas, SideEffectP): return false
  if hasPragma(r.pragmas, NoSideEffectP): return true
  result = r.kind in {FuncY, ConverterY}

proc bodyOfRequires*(s: SymId): SymId =
  ## The guard-free body of a routine split on its `.requires`. A fixed naming
  ## rule, so a call to an imported routine can name it without a lookup.
  let sp = splitSymName(pool.symString(s))
  var r = derivedName(sp.name, "body")
  if sp.module.len > 0:
    r.add '.'
    r.add sp.module
  result = pool.symId(r)

proc splitsOnRequires*(decl: Cursor): bool =
  ## Is this routine split into a wrapper that checks its `.requires` and
  ## forwards to `bodyOfRequires`, which does not? Proven calls go to the body;
  ## everything else (proc values, vtable slots, callbacks) names the routine
  ## and so gets the guard. Methods, iterators, hooks, generics and routines
  ## without a body are not split.
  result = false
  if decl.stmtKind in {ProcS, FuncS, ConverterS}:
    let r = asRoutine(decl, SkipInclBody)
    result = r.name.kind == SymbolDef and not r.isGeneric and
      not pool.symString(r.name.symId).startsWith("=") and
      r.body.stmtKind in {StmtsS, ScopeS} and
      hasPragma(r.pragmas, RequiresP) and
      not (hasPragma(r.pragmas, AssemblerP) or hasPragma(r.pragmas, ImportcP) or
           hasPragma(r.pragmas, ImportcppP) or hasPragma(r.pragmas, ImportjsP))

proc collectSplitRoutines(n: var Cursor; splits: var HashSet[SymId]) =
  ## The module's own top-level split routines, generic instances included
  ## (`tryLoadSym` cannot find those yet). Nested routines are not split.
  if n.isTagLit and n.stmtKind in {StmtsS, ScopeS}:
    n.into:
      while n.hasMore:
        collectSplitRoutines(n, splits)
  else:
    if n.isTagLit and n.symKind in RoutineKinds and splitsOnRequires(n):
      splits.incl asRoutine(n).name.symId
    skip n

proc routineSplits(c: var FirContext; s: SymId): bool =
  ## This module's split routines are exactly `collectSplitRoutines`' (a
  ## nested routine is not split); only an imported one is looked up.
  if s in c.splitRoutines:
    result = true
  elif s in c.notSplit or pool.symModule(s) == c.moduleSuffix:
    result = false
  else:
    let res = tryLoadSym(s)
    result = res.status == LacksNothing and splitsOnRequires(res.decl)
    if result: c.splitRoutines.incl s
    else: c.notSplit.incl s

proc matchAccessor(decl: Cursor; param: var SymId; value: var Cursor;
                   temps: var seq[(SymId, Cursor)]): bool =
  ## Recognize a *transparent accessor*: a one-parameter routine whose body is
  ## nothing but `result = <expr>`, which is exactly what sem produces for
  ## `func len[T](s: seq[T]): int = s.len`. The same `(asgn dest value)` shape
  ## is read from the Final IR and, for an imported routine, from the module's
  ## interface.
  result = false
  if not isRoutine(decl.symKind): return false
  let r = asRoutine(decl, SkipInclBody)
  if cursorIsNil(r.params) or not r.params.isParamsTag: return false
  var p = r.params
  p = sub(p)
  if not p.hasMore: return false
  let first = takeLocal(p, SkipFinalParRi)
  if p.hasMore: return false          # more than one parameter
  if first.typ.typeKind in {OutT, MutT}: return false
  if cursorIsNil(r.body) or r.body.stmtKind != StmtsS: return false
  var resultSym = NoSymId
  var val = default(Cursor)
  var b = r.body
  b = sub(b)
  while b.hasMore:
    if b.symKind == ResultY:
      var l = b
      l = sub(l)
      resultSym = l.symId
      skip b
    elif b.stmtKind == AsgnS:
      if not cursorIsNil(val) or resultSym == NoSymId: return false
      var a = b
      a = sub(a)
      if extractSymId(a) != resultSym: return false
      skip a
      val = a
      skip b
    elif b.symKind in {LetY, CursorY} and hasPragma(asLocal(b).pragmas, InlineP):
      # `let \`x.N {.inline.} = len(s)`: a temp that stands for its call, so
      # the body is still `result = <expr>`, spelled in two statements.
      let l = asLocal(b)
      if l.name.kind != SymbolDef or cursorIsNil(l.val) or l.val.kind == DotToken:
        return false
      temps.add (l.name.symId, l.val)
      skip b
    elif b.stmtKind in {RetS, AssumeS, AssertS, InvariantS} or
        b.finalIrKind in {AssumeV, AssertV, InvariantV}:
      # a proposition changes nothing at run time: `len` states its own
      # non-negativity next to the path it returns
      skip b
    else:
      return false
  if cursorIsNil(val): return false
  param = first.name.symId
  value = val
  result = true

proc accessorValue(a: AccessorInfo; buf: var TokenBuf): Cursor =
  ## `a.value` in terms of `a.param` alone: every temp it names, and every temp
  ## those name, replaced by what it stands for. A caller that applies the
  ## accessor substitutes `a.param` only.
  if a.temps.len == 0: return a.value
  var temps = initTable[SymId, Cursor]()
  for it in a.temps:
    temps[it[0]] = it[1]
  addSubstituted(buf, a.value, temps, sameRoutine = true)
  result = cursorAt(buf, 0)

proc callerArg(c: var FirContext; arg: Cursor; subst: Table[SymId, Cursor];
               buf: var TokenBuf): Cursor =
  ## `arg`, written where `subst` applies, in the terms of the scope being
  ## analysed: what an accessor applied to `arg` reads its parameter as.
  if subst.len == 0 or substitutes(c, arg, subst):
    result = argOf(c, arg, subst)
  else:
    addSubstituted(buf, arg, subst)
    result = cursorAt(buf, 0)

proc accessorOf(c: var FirContext; fnSym: SymId; a: var AccessorInfo): bool =
  ## `c.accessors` is filled by a pre-pass over the module being analysed, which
  ## is what makes a *generic instance* such as `len.3.Ixyz` — created in this
  ## module and therefore not in `programs` yet — look-through-able. An imported
  ## routine is read from its interface instead.
  if c.accessors.hasKey(fnSym):
    a = c.accessors.getOrQuit(fnSym)
    return true
  if fnSym in c.notAccessors: return false
  let s = tryLoadSym(fnSym)
  var param = NoSymId
  var value = default(Cursor)
  var temps: seq[(SymId, Cursor)] = @[]
  if s.status == LacksNothing and matchAccessor(s.decl, param, value, temps):
    a = AccessorInfo(param: param, value: value, temps: ensureMove temps)
    c.accessors[fnSym] = a
    return true
  c.notAccessors.incl fnSym
  result = false

proc locationKey(c: var FirContext; n: Cursor; subst: Table[SymId, Cursor];
                 root: var SymId; key: var string; steps: var int;
                 depth: int): bool =
  ## Canonical key of a pure location. `steps == 0` means the location *is* the
  ## plain variable `root`; anything else is derived.
  if depth > MaxLocationDepth: return false
  if substitutes(c, n, subst):
    # an argument, an expression of the caller: none of its symbols is one
    # `subst` stands for
    let noSubst = initTable[SymId, Cursor]()
    return locationKey(c, argOf(c, n, subst), noSubst, root, key, steps, depth)
  let m = argOf(c, n, subst)
  let s = extractSymId(m)
  if s != NoSymId:
    root = s
    key = "v" & $uint32(s)
    return true
  case m.exprKind
  of DotX:
    # `a.f`. A field reached through a pointer or a `ref` is no location: any
    # alias may write it, and nothing here tracks aliases.
    var r = m
    r = sub(r)
    if not locationKey(c, r, subst, root, key, steps, depth+1): return false
    skip r # the object
    if not r.isSymbol: return false
    key.add "."
    key.add $uint32(r.symId)
    inc steps
    result = true
  of TupatX:
    # `t[0]` of a tuple: a field like any other, named by its position
    var r = m
    r = sub(r)
    if not locationKey(c, r, subst, root, key, steps, depth+1): return false
    skip r # the tuple
    if not r.isIntLit: return false
    key.add ".#" & $r.intVal
    inc steps
    result = true
  of CallKinds:
    var r = m
    r = sub(r)
    let fnSym = extractSymId(r)
    if fnSym == NoSymId: return false
    skip r # the callee
    if not r.hasMore: return false
    let arg = r
    skip r
    if r.hasMore: return false # more than one argument
    var acc = default(AccessorInfo)
    if accessorOf(c, fnSym, acc):
      # Key the *path the accessor returns*, so that `len(s)` and the `s.len`
      # written inside the defining module are one and the same location.
      # The accessor's parameter stands for the argument in the caller's
      # terms: in a callee's `.requires`, `len(a)` and `len(b.data)` name the
      # callee's parameters, which the substitution in flight replaces first.
      var vbuf = createTokenBuf(16)
      var abuf = createTokenBuf(16)
      var inner = initTable[SymId, Cursor]()
      inner[acc.param] = callerArg(c, arg, subst, abuf)
      return locationKey(c, accessorValue(acc, vbuf), inner, root, key, steps, depth+1)
    if not isKeyableCall(fnSym): return false
    if not locationKey(c, arg, subst, root, key, steps, depth+1): return false
    key = "c" & $uint32(fnSym) & "(" & key & ")"
    inc steps
    result = true
  of ConvX, HconvX:
    # whether a callee's `int64(s)` keeps its value is a question about the
    # arguments: read it with them in place, as `pureOperand` does
    if subst.len == 0: return false
    var buf = createTokenBuf(16)
    addSubstituted(buf, m, subst)
    let noSubst = initTable[SymId, Cursor]()
    result = locationKey(c, cursorAt(buf, 0), noSubst, root, key, steps, depth+1)
  else:
    result = false

proc invalidateWrittenPath(c: var FirContext; dest: Cursor; root: SymId) =
  ## A write to the location `dest`, rooted at `root`: what lies under it goes
  ## stale, its siblings do not — `a.trunc = true` says nothing about `a.nd`.
  var r = NoSymId
  var key = ""
  var steps = 0
  let noSubst = initTable[SymId, Cursor]()
  if locationKey(c, storedLocation(c, dest), noSubst, r, key, steps, 0) and
      r == root and steps > 0:
    for i in 0 ..< c.derivedRoots.len:
      if c.derivedRoots[i] == root and keyUnder(c.derivedKeys[i], key):
        # projected, not dropped: `let L = s.len - 1; s.len = L` must still
        # relate `L` to what `s.len` was
        projectOut(c.facts, VarId(FirstDerivedVarId - i))
  else:
    invalidateDerivedFrom(c, root)

proc noteDeclaredRange(c: var FirContext; v: VarId; typ: Cursor) =
  if v == InvalidVarId or v == VarId(0) or c.declaredRange.hasKey(v): return
  var lo = zero()
  var hi = zero()
  if staticRangeBounds(typ, lo, hi):
    c.declaredRange[v] = RangeBounds(lo: lo, hi: hi)

proc noteTypeRange(c: var FirContext; v: VarId; n: Cursor) =
  ## The bounds the integer type of the location `n` gives it. Like a declared
  ## `range` they never go stale, and they are what rules a wrap out: `i < s.len`
  ## keeps `i + 1` inside `int` only because `s.len` is an `int` itself.
  if v == InvalidVarId or v == VarId(0) or c.typeRange.hasKey(v): return
  var t = getType(c.typeCache, n)
  while t.typeKind in {LentT, SinkT, MutT, OutT, OwnedT}:
    t = sub(t)
  var lo = zero()
  var hi = zero()
  if staticRangeBounds(t, lo, hi) or integerTypeBounds(c.bits, arithType(t), lo, hi):
    c.typeRange[v] = RangeBounds(lo: lo, hi: hi)

proc resultBound(c: var FirContext; r: Cursor; resultSyms: seq[SymId]; lo, hi: var xint) =
  ## Narrow `lo..hi` by one conjunct of an `.ensures` that compares `result`
  ## with an integer constant (`high(int)` among them); any other conjunct
  ## says nothing here.
  case r.exprKind
  of AndX:
    var x = r
    x = sub(x)
    resultBound(c, x, resultSyms, lo, hi)
    skip x
    resultBound(c, x, resultSyms, lo, hi)
  of LeX, LtX:
    let strict = if r.exprKind == LtX: createXint(1'i64) else: zero()
    var x = r
    x = sub(x)
    skip x # the type operand
    let a = peelExpr(c, x)
    skip x
    let b = peelExpr(c, x)
    if b.isSymbol and b.symId in resultSyms:
      let k = tryEvalOrdinal(c.bits, a)
      if not k.isNaN: lo = max(lo, k + strict)
    elif a.isSymbol and a.symId in resultSyms:
      let k = tryEvalOrdinal(c.bits, b)
      if not k.isNaN: hi = min(hi, k - strict)
  else: discard

proc ensuredResultRange(c: var FirContext; call: Cursor; lo, hi: var xint): bool =
  ## The bounds a callee's `.ensures` puts on `result` alone — `0 <= result`
  ## for `len`. They hold whatever the arguments are, so they describe every
  ## value the call can have: a declared range in all but name, and one that no
  ## write to the arguments makes stale.
  result = false
  var fn = call
  fn = sub(fn)
  var fnType = skipProcTypeToParams(getType(c.typeCache, fn))
  if not fnType.isParamsTag: return
  skip fnType # params
  skip fnType # return type
  let ens = extractPragma(fnType, EnsuresP)
  if cursorIsNil(ens) or ens.exprKind != ExprX: return
  var resultSyms: seq[SymId] = @[]
  var cond = ens
  while cond.exprKind == ExprX:
    var inner = cond
    inner = sub(inner)
    if not inner.hasMore: break
    if inner.symKind == ResultY:
      resultSyms.add asLocal(inner).name.symId
    while inner.hasMore and not isLastSon(inner): skip inner
    cond = inner
  if resultSyms.len == 0: return
  lo = createXint(low(int64))
  hi = createXint(high(int64))
  resultBound(c, cond, resultSyms, lo, hi)
  result = lo > createXint(low(int64)) or hi < createXint(high(int64))

proc locationVarId(c: var FirContext; n: Cursor; subst: Table[SymId, Cursor]): VarId =
  ## The `VarId` standing for the location `n` denotes, or `InvalidVarId`.
  if substitutes(c, n, subst):
    # an argument is read in the caller's scope, with no substitution
    let noSubst = initTable[SymId, Cursor]()
    return locationVarId(c, argOf(c, n, subst), noSubst)
  var root = NoSymId
  var key = ""
  var steps = 0
  if locationKey(c, n, subst, root, key, steps, 0) and root != NoSymId:
    result = if steps == 0: getVarId(c, root) else: derivedIdOf(c, key, root)
    if steps > 0 and not c.prescanning and not c.declaredRange.hasKey(result):
      let m = argOf(c, n, subst)
      var lo = zero()
      var hi = zero()
      if m.exprKind in CallKinds and ensuredResultRange(c, m, lo, hi):
        c.declaredRange[result] = RangeBounds(lo: lo, hi: hi)
      elif subst.len == 0:
        noteDeclaredRange(c, result, getType(c.typeCache, m))
      else:
        # `m` is the callee's view, `m.value` of a parameter `m`: only the
        # caller's argument can be typed here (#2643)
        var buf = createTokenBuf(16)
        addSubstituted(buf, m, subst)
        noteDeclaredRange(c, result, getType(c.typeCache, cursorAt(buf, 0)))
    if not c.prescanning and subst.len == 0:
      noteTypeRange(c, result, n)
  else:
    result = InvalidVarId

proc plainLocationVarId(c: var FirContext; n: Cursor): VarId =
  ## `locationVarId` for an expression written in the scope being analysed, so
  ## no parameter substitution is in flight.
  let noSubst = initTable[SymId, Cursor]()
  result = locationVarId(c, n, noSubst)

proc offsetAccessor(c: var FirContext; n: Cursor; subst: Table[SymId, Cursor];
                    v: var VarId; k: var xint): bool =
  ## `high(s)`: a transparent accessor whose body is a location plus a
  ## constant (`s.len - 1`), read as that location and that constant.
  result = false
  let m = argOf(c, n, subst)
  if m.exprKind in CallKinds:
    var r = m
    r = sub(r)
    let fnSym = extractSymId(r)
    skip r # the callee
    var acc = default(AccessorInfo)
    if fnSym != NoSymId and r.hasMore and accessorOf(c, fnSym, acc):
      # a call of a transparent accessor, its parameter standing for `arg`
      let arg = r
      skip r
      var vbuf = createTokenBuf(16)
      let body = peelExpr(c, accessorValue(acc, vbuf))
      if not r.hasMore and body.exprKind in {AddX, SubX}:
        # ... with exactly that one argument, and a body `path ± k`
        var b = body
        b = sub(b)
        var abuf = createTokenBuf(16)
        var inner = initTable[SymId, Cursor]()
        inner[acc.param] = callerArg(c, arg, subst, abuf)
        if typeWraps(b):
          # the body is in terms of the accessor's parameter: the facts rule
          # out a wrap of it with the argument in its place
          var buf = createTokenBuf(16)
          addSubstituted(buf, body, inner)
          if not noWrap(c, cursorAt(buf, 0)): return false
        skip b # the type operand
        # `locationVarId`, so that a call path gets the range its `.ensures`
        # states, as it does when written out: `len(s)` in `high(s)` is at
        # most `MaxContainerLen`
        let loc = locationVarId(c, b, inner)
        if loc != InvalidVarId:
          # `path` is a location of the argument
          skip b
          let off = foldOrdinal(c.bits, b)
          if not off.isNaN:
            # ... and `k` a constant
            v = loc
            k = if body.exprKind == SubX: -off else: off
            result = true

proc matchStep(c: var FirContext; decl: Cursor; info: var StepInfo): bool =
  ## Recognize a *step routine*: one whose whole body moves its first, `var`,
  ## parameter by a fixed amount. `inc`/`dec` are exactly that after sem:
  ##
  ##   func inc*[T: Ordinal](x: var T) {.inline.} = x = succ(x)
  ##   ⇒ (stmts (asgn (hderef x) (add T (hderef x) 1)))
  ##
  ## Matching the *shape* rather than the name means a hand-written stepper is
  ## understood too, and that nothing here has to trust a magic.
  result = false
  if not isRoutine(decl.symKind): return false
  let r = asRoutine(decl, SkipInclBody)
  if cursorIsNil(r.params) or not r.params.isParamsTag: return false
  var p = r.params
  p = sub(p)
  if not p.hasMore: return false
  let first = takeLocal(p, SkipFinalParRi)
  if first.typ.typeKind notin {MutT, OutT}: return false
  var second = NoSymId
  if p.hasMore:
    let s = takeLocal(p, SkipFinalParRi)
    second = s.name.symId
    if p.hasMore: return false        # more than two parameters
  if cursorIsNil(r.body) or r.body.stmtKind != StmtsS: return false

  var b = r.body
  b = sub(b)
  if not b.hasMore: return false
  if b.stmtKind != AsgnS: return false
  var a = b
  a = sub(a)
  let dest = a
  skip a
  let value = a
  if extractSymId(dest) != first.name.symId: return false
  skip b
  if b.hasMore: return false          # a second statement: not a plain step

  let v = peelExpr(c, value)
  if v.exprKind notin {AddX, SubX}: return false
  var e = v
  e = sub(e)
  skip e # the type operand
  if extractSymId(e) != first.name.symId: return false
  skip e
  info = StepInfo(param: first.name.symId, isSub: v.exprKind == SubX,
                  stepSym: NoSymId, stepLit: createXint(0'i32), opType: sub(v))
  let sid = extractSymId(e)
  if sid != NoSymId and sid == second:
    info.stepSym = second
    return true
  # `inc` on a `Natural` steps by `(conv (rangetype …) 1)`
  let lit = peelExpr(c, e)
  case lit.kind
  of IntLit: info.stepLit = createXint(lit.intVal)
  of UIntLit: info.stepLit = createXint(lit.uintVal)
  else:
    info.stepLit = foldOrdinal(0, e)   # `bits` is irrelevant for a literal
    if info.stepLit.isNaN: return false
  result = true

proc stepOf(c: var FirContext; fnSym: SymId; info: var StepInfo): bool =
  if c.steps.hasKey(fnSym):
    info = c.steps.getOrQuit(fnSym)
    return true
  if fnSym in c.notSteps: return false
  let s = tryLoadSym(fnSym)
  if s.status == LacksNothing and matchStep(c, s.decl, info):
    c.steps[fnSym] = info
    return true
  c.notSteps.incl fnSym
  result = false

func directionOf(isSub: bool; step: xint): IvKind =
  if step.isNaN: return ivUnknown
  if step < createXint(0'i32):
    result = if isSub: ivIncreasing else: ivDecreasing
  else:
    result = if isSub: ivDecreasing else: ivIncreasing

func directionOfDelta(delta: xint): IvKind =
  if delta.isNaN: ivUnknown
  elif delta < createXint(0'i32): ivDecreasing
  else: ivIncreasing

proc declaredStepFits(c: FirContext; t: Cursor; loc: VarId; k: xint): bool =
  ## Does `loc + k` stay inside the type `t` for every value of `loc`'s
  ## declared `range`? That range holds in every iteration, so the loop
  ## pre-scan may ask it: `offset - 4` of a `Natural` cannot wrap.
  result = false
  if not c.declaredRange.hasKey(loc): return false
  var tLo = zero()
  var tHi = zero()
  if not integerTypeBounds(c.bits, arithType(t), tLo, tHi): return false
  let r = c.declaredRange.getOrQuit(loc)
  result = tLo <= r.lo + k and r.hi + k <= tHi

proc stepCallAt(c: var FirContext; callee: Cursor; loc: var VarId;
                delta: var xint; stepArg: var Cursor; mayWrap: var bool): bool =
  ## Is this a call to a step routine? Answers with the location it moves and by
  ## how much, signed. `inc(i, k)` with a `k` whose value is not known here is a
  ## write like any other — `inc` on an ordinal accepts a negative step.
  ## `callee` points at the callee, with the arguments as its siblings.
  result = false
  loc = InvalidVarId
  delta = createNaN()
  var r = callee
  let fnSym = extractSymId(r)
  if fnSym == NoSymId: return false
  var info = default(StepInfo)
  if not stepOf(c, fnSym, info): return false
  skip r # the callee
  if not r.hasMore: return false
  let target = r
  loc = plainLocationVarId(c, r)
  if loc == InvalidVarId: return false
  skip r
  var step = info.stepLit
  if info.stepSym != NoSymId:
    # the step is the second parameter: read it from this call site
    if not r.hasMore: return false
    let arg = peelExpr(c, r, facts = true)
    case arg.kind
    of IntLit: step = createXint(arg.intVal)
    of UIntLit: step = createXint(arg.uintVal)
    else: step = foldOrdinal(c.bits, arg)
    if step.isNaN: stepArg = arg
    skip r
  if r.hasMore: return false
  if typeWraps(info.opType):
    # `inc` of a `uint8` at 255 makes it 0, not 256: the step only moves what
    # is known where the facts keep it inside the type. The loop pre-scan has
    # no facts of the iteration to ask, only the location's declared range;
    # short of that the step is *assumed* to fit (`assumedSteps`).
    let moved = if info.isSub: -step else: step
    if step.isNaN:
      loc = InvalidVarId
      stepArg = default(Cursor)
      return false
    if c.prescanning:
      if not declaredStepFits(c, info.opType, loc, moved): mayWrap = true
    elif not stepFits(c, info.opType, peelExpr(c, target, facts = true), moved):
      if loc in c.assumedSteps: c.brokenSteps.incl loc
      loc = InvalidVarId
      stepArg = default(Cursor)
      return false
  if step.isNaN: return false
  delta = if info.isSub: -step else: step
  result = true

proc stepCall(c: var FirContext; n: Cursor; loc: var VarId; delta: var xint;
              mayWrap: var bool): bool =
  ## `stepCallAt` for a cursor sitting on the whole `(call …)` node.
  if not n.isTagLit: return false
  var callee = n
  callee = sub(callee)
  var stepArg = default(Cursor)
  result = stepCallAt(c, callee, loc, delta, stepArg, mayWrap)

proc isVarOpenArray(c: var FirContext; t: Cursor): bool =
  ## `var openArray[T]`: a view whose elements may be written but which itself
  ## is never replaced — nothing done through it changes its length. `openArray`
  ## is the `{.view.}` type.
  result = false
  if t.typeKind == MutT:
    var e = t
    e = sub(e)
    if e.isSymbol:
      var decl = default(Cursor)
      if c.moduleTypes.hasKey(e.symId):
        decl = c.moduleTypes.getOrQuit(e.symId)
      else:
        let sym = tryLoadSym(e.symId)
        if sym.status == LacksNothing and sym.decl.symKind == TypeY: decl = sym.decl
      if not cursorIsNil(decl):
        result = hasPragma(asTypeDecl(decl).pragmas, ViewP)

proc isViewLen(c: FirContext; i: int; root: SymId): bool =
  ## Is derived location `i` the length field of the view `root` itself?
  result = false
  if c.derivedRoots[i] == root:
    let key = c.derivedKeys[i]
    let prefix = "v" & $uint32(root) & "."
    if key.startsWith(prefix):
      let rest = key.substr(prefix.len)
      if rest.len > 0 and rest.len <= 10:
        var id = 0'u64
        var allDigits = true
        for ch in rest:
          if ch in {'0'..'9'}: id = id * 10'u64 + uint64(ord(ch) - ord('0'))
          else: allDigits = false
        if allDigits and id <= uint64(high(uint32)):
          result = pool.symBasename(SymId(uint32(id))) == "len"

proc invalidateViewElements(c: var FirContext; root: SymId) =
  ## A `var openArray` handed to a call: its elements are anyone's guess
  ## afterwards, its length is not.
  invalidateFactsAbout(c.facts, getVarId(c, root))
  for i in 0 ..< c.derivedRoots.len:
    if c.derivedRoots[i] == root and not isViewLen(c, i, root):
      invalidateFactsAbout(c.facts, VarId(FirstDerivedVarId - i))

proc varResultRoot(c: var FirContext; dest: Cursor): SymId =
  ## `data[i].key = v`: a path over the `var T` a call returns. By the language
  ## rule such a result is derived from the call's first parameter (or points
  ## to the heap, where no location lies), so the write reaches into the first
  ## argument: its root, or `NoSymId` for no such path.
  var d = dest
  while d.exprKind in {HaddrX, AddrX}:
    d = sub(d)
  while d.exprKind in {DotX, TupatX, ArratX}:
    d = sub(d)
  result = NoSymId
  if d.exprKind == HderefX:
    d = sub(d)
    if d.isSymbol and c.p.inlineVars.hasKey(d.symId):
      # `var x = data[i]` bound as an `(inline)` temp
      d = c.p.inlineVars.getOrQuit(d.symId)
    if d.exprKind in CallKinds:
      var arg = d
      arg = sub(arg)
      skip arg # the callee
      if arg.hasMore:
        result = writtenRoot(c, arg)

proc collectAccessors(c: var FirContext; n: var Cursor) =
  ## Pre-pass: index every transparent accessor declared in this module, at any
  ## nesting level, before the traversal needs one. A *generic instance* such as
  ## `len.3.Ixyz` is created here rather than imported, so `tryLoadSym` cannot
  ## find it; without this pre-pass `s.len` written by a caller and the `s.len`
  ## written inside `seqimpl` would stay two unrelated locations.
  if not n.isTagLit:
    skip n
    return
  if n.symKind == TypeY:
    var name = n
    name = sub(name)
    if name.kind == SymbolDef: c.moduleTypes[name.symId] = n
  if n.symKind == ConstY:
    let local = asLocal(n)
    if local.name.kind == SymbolDef and not cursorIsNil(local.val):
      c.moduleConsts[local.name.symId] = local.val
  if n.symKind in RoutineKinds:
    let fname = sub(n)
    if fname.kind == SymbolDef:
      c.moduleRoutines[fname.symId] = n
      if n.symKind == FuncY: c.moduleFuncs.incl fname.symId
    var param = NoSymId
    var value = default(Cursor)
    var temps: seq[(SymId, Cursor)] = @[]
    if matchAccessor(n, param, value, temps):
      var name = n
      name = sub(name)
      if name.kind == SymbolDef:
        c.accessors[name.symId] = AccessorInfo(param: param, value: value,
                                               temps: ensureMove temps)
  n.into:
    while n.hasMore:
      collectAccessors(c, n)

proc baseTypeBounds(typ: Cursor; bits: int; lo, hi: var xint): bool =
  ## The full range of the ordinal a `range[…]` is carved out of.
  ##
  ## An obligation against a bound that *is* the base type's own bound is
  ## vacuous — every value of the type satisfies it — and skipping it is what
  ## makes `Natural = range[0 .. high(int)]` cheap: only `0 <= x` is ever asked,
  ## never `x <= high(int)`, which is not derivable for an arbitrary `int` and
  ## would have made every `Natural` binding unprovable.
  var t = typ
  var guard = 0
  while t.isSymbol and guard < 8:
    let s = tryLoadSym(t.symId)
    if s.status != LacksNothing or s.decl.symKind != TypeY: return false
    t = asTypeDecl(s.decl).body
    inc guard
  if t.typeKind != RangetypeT: return false
  var b = t
  inc b # past the rangetype tag, at the base type
  let k = b.typeKind
  if k notin {IT, UT, CT}: return false
  var size = bits
  var sz = b
  inc sz
  if sz.kind == IntLit and sz.intVal > 0: size = int(sz.intVal)
  elif k == CT: size = 8
  if size <= 0 or size > 64: return false
  if k == IT:
    if size == 64:
      lo = createXint(low(int64))
      hi = createXint(high(int64))
    else:
      lo = -createXint(1'i64 shl (size - 1))
      hi = createXint((1'i64 shl (size - 1)) - 1)
  else:
    lo = createXint(0'i32)
    if size == 64:
      hi = createXint(high(uint64))
    else:
      hi = createXint((1'i64 shl size) - 1)
  result = true

proc impliesHere(c: var FirContext; fact: LeXplusC): bool =
  ## The flow facts, plus what the locations' own `range` types state.
  if implies(c.facts, fact): return true
  if fact.a == VarId(0) and c.declaredRange.hasKey(fact.b):
    # `0 <= b + k` holds when the declared `lo` is at least `-k`.
    return c.declaredRange.getOrQuit(fact.b).lo >= -fact.c
  if fact.b == VarId(0) and c.declaredRange.hasKey(fact.a):
    # `a <= 0 + k` holds when the declared `hi` is at most `k`.
    if c.declaredRange.getOrQuit(fact.a).hi <= fact.c: return true
  # Through a chain: `i <= d.count - 1` with `count: range[0..30]` bounds `i`,
  # but only once the declared range takes part in the closure as facts.
  result = false
  if c.declaredRange.len > 0:
    var extended = c.facts
    for v, r in c.declaredRange:
      extended.add query(VarId(0), v, -r.lo)
      extended.add query(v, VarId(0), r.hi)
    result = implies(extended, fact)

proc impliesNoWrap(c: var FirContext; fact: LeXplusC): bool =
  ## `impliesHere`, with the bounds the locations' integer types state as well:
  ## the chain `i <= s.len - 1`, `s.len <= high(int)` is what keeps `i + 1`
  ## from wrapping. Only the types of locations the facts mention can take part.
  if impliesHere(c, fact): return true
  var extended = c.facts
  for v, r in c.declaredRange:
    extended.add query(VarId(0), v, -r.lo)
    extended.add query(v, VarId(0), r.hi)
  var seen = initHashSet[VarId]()
  for v in [fact.a, fact.b]:
    if c.typeRange.hasKey(v): seen.incl v
  for i in 0 ..< c.facts.len:
    for v in [c.facts[i].a, c.facts[i].b]:
      if c.typeRange.hasKey(v): seen.incl v
  for v in seen:
    let r = c.typeRange.getOrQuit(v)
    extended.add query(VarId(0), v, -r.lo)
    extended.add query(v, VarId(0), r.hi)
  result = implies(extended, fact)

proc locFits(c: var FirContext; typ: Cursor; v: VarId; k: xint): bool =
  ## Is `v + k` inside the type `typ`, for the location `v` (`VarId(0)`: the
  ## constant `k`)? `v` itself is a value of the type.
  var tLo = zero()
  var tHi = zero()
  if k.isNaN or not integerTypeBounds(c.bits, arithType(typ), tLo, tHi): return false
  if v == VarId(0): return tLo <= k and k <= tHi
  if k == zero(): return true
  if zero() < k:
    result = impliesNoWrap(c, query(v, VarId(0), tHi - k))   # v <= tHi - k
  else:
    result = impliesNoWrap(c, query(VarId(0), v, k - tLo))   # tLo - k <= v

proc stepFits(c: var FirContext; typ, base: Cursor; k: xint): bool =
  ## Does `base + k` stay inside the type `typ` computes in? By the operand's
  ## bounds, or, for a location, by the facts: `i <= high(T) - k` is what an
  ## `i < s.len` before an `inc i` states.
  var tLo = zero()
  var tHi = zero()
  if k.isNaN or not integerTypeBounds(c.bits, arithType(typ), tLo, tHi): return false
  if k == zero(): return true
  var lo = zero()
  var hi = zero()
  if valueBounds(c, base, lo, hi) and tLo <= lo + k and hi + k <= tHi: return true
  let v = plainLocationVarId(c, base)
  if v == InvalidVarId or v == VarId(0): return false
  # `base` is a value of the type, so only the end `k` moves it towards matters
  if zero() < k:
    result = impliesNoWrap(c, query(v, VarId(0), tHi - k))   # base <= tHi - k
  else:
    result = impliesNoWrap(c, query(VarId(0), v, k - tLo))   # tLo - k <= base

proc noWrap(c: var FirContext; n: Cursor): bool =
  ## `n` is `(add T a b)`, `(sub T a b)` or `(mul T a b)`: is its value the
  ## mathematical one? Only where the operands' bounds keep the result inside
  ## `T` (it wraps otherwise), or, for a location plus a
  ## constant, where the facts do.
  var t = n
  t = sub(t)
  if not typeWraps(t): return true
  var tLo = zero()
  var tHi = zero()
  var lo = zero()
  var hi = zero()
  if integerTypeBounds(c.bits, arithType(t), tLo, tHi) and
      valueBounds(c, n, lo, hi, keepWrap = true) and tLo <= lo and hi <= tHi:
    return true
  result = false
  if n.exprKind in {AddX, SubX}:
    let isSub = n.exprKind == SubX
    var d = t
    skip d # the type operand
    let a = d
    skip d
    let k = foldOrdinal(c.bits, d)
    if not k.isNaN:
      result = stepFits(c, t, a, if isSub: -k else: k)
    elif not isSub:
      # `k + a`
      result = stepFits(c, t, d, foldOrdinal(c.bits, a))
    else:
      # `a - b` of two locations stays in `T` where `a <= b + high(T)` and
      # `b <= a - low(T)`: what `size - off` under `0 <= off < size` is
      let va = plainLocationVarId(c, a)
      let vb = plainLocationVarId(c, d)
      result = va != InvalidVarId and vb != InvalidVarId and
               integerTypeBounds(c.bits, arithType(t), tLo, tHi) and
               impliesNoWrap(c, query(va, vb, tHi)) and
               impliesNoWrap(c, query(vb, va, -tLo))
    if not result:
      # `a ± e` with `e` known to lie in `eLo..eHi`, `o + runeLenAt(s, o)`:
      # both ends of the step have to fit
      var eLo = zero()
      var eHi = zero()
      if valueBounds(c, d, eLo, eHi):
        result = if isSub: stepFits(c, t, a, -eHi) and stepFits(c, t, a, -eLo)
                 else: stepFits(c, t, a, eHi) and stepFits(c, t, a, eLo)
      elif not isSub and valueBounds(c, a, eLo, eHi):
        result = stepFits(c, t, d, eHi) and stepFits(c, t, d, eLo)
    if not result and integerTypeBounds(c.bits, arithType(t), tLo, tHi):
      # Both operands bounded by the facts, each against a constant: `j + n`
      # for `j < s.len` and `n == sub.len` fits because every length is at
      # most `MaxContainerLen` (half of `high(int)`) — interval arithmetic,
      # where the difference facts cannot relate three locations.
      var aLo = zero()
      var aHi = zero()
      var bLo = zero()
      var bHi = zero()
      operandRange(c, a, aLo, aHi)
      operandRange(c, d, bLo, bHi)
      if not (aLo.isNaN or aHi.isNaN or bLo.isNaN or bHi.isNaN):
        if isSub:
          result = tLo <= aLo - bHi and aHi - bLo <= tHi
        else:
          result = tLo <= aLo + bLo and aHi + bHi <= tHi

proc cannotProve(c: var FirContext; info: NifLineInfo; report: bool; msg: string) =
  ## The "cannot prove" half of a range obligation, which not every caller
  ## wants to hear. An array index outside `staticContracts` states nothing the
  ## programmer must discharge — the bound check simply stays — so it asks for
  ## silence here. A *disproof* (a literal outside the range) is not routed
  ## through this and is always reported.
  c.obligationOpen = false
  if report: buildErr c, info, msg

proc normalizedArith(c: var FirContext; n: Cursor): Cursor

proc checkInRange(c: var FirContext; value: Cursor; lo, hi: xint;
                  needLo, needHi: bool; reportUnprovable = true) =
  ## Discharge `lo <= value <= hi` from what is known here. The obligation's
  ## bounds are parameters rather than a type, because the two things that carry
  ## one are not both types: an assignment takes them from the target's
  ## `range[lo..hi]` (`checkRangeAssign`), an array index from the index range
  ## the `(arrat …)` node carries (`analyseArrAt`). Everything below — the
  ## structural answers for `a + k`, `a - b`, `a shr k`, `a and k`, a call's
  ## `.ensures`, a literal — is the same question either way.
  if value.exprKind in {SuccX, PredX}:
    # A `succ` that owed its type's range has met it already (`checkSuccPred`);
    # where that type is not the target's (a template's `inc(i)` resolved
    # against an `int` parameter, stepping a `Natural`), the step is judged
    # in its arithmetic form.
    var sLo = zero()
    var sHi = zero()
    if staticRangeBounds(getType(c.typeCache, value), sLo, sHi) and lo <= sLo and sHi <= hi:
      return
    checkInRange c, normalizedArith(c, value), lo, hi, needLo, needHi, reportUnprovable
    return
  # 1. The value's own *declared type* may already be a `range` that fits: a
  #    subset `range[aLo..aHi]` with `lo <= aLo` and `aHi <= hi` is provably in
  #    range. This is the type acting as its own proof (proper subtyping such as
  #    `range[2..5]` -> `range[0..10]`), and it is robust across control-flow
  #    joins where flow-derived facts would be intersected away.
  var aLo = zero()
  var aHi = zero()
  let valueType = getType(c.typeCache, value)
  if valueType.typeKind == ErrT: return # an erroneous value: its `(err)` is reported after proving
  # Not for arithmetic: `succ`/`pred` on a range type compute in that type,
  # and their result is typed as the range without having been checked
  # against it (nim-lang/nimony#2855). Only a location, a conversion or a call
  # result of the range type has met the range already.
  if value.exprKind notin ArithmeticExprs and
      staticRangeBounds(valueType, aLo, aHi) and lo <= aLo and aHi <= hi: return
  if integerTypeBounds(c.bits, valueType, aLo, aHi) and lo <= aLo and aHi <= hi: return
  if valueBounds(c, value, aLo, aHi) and lo <= aLo and aHi <= hi: return

  # 2. Otherwise, discharge `lo <= value <= hi` from the facts known on this
  #    path (e.g. a preceding `if a >= 0 ... a <= 10` guard, or a `range`-typed
  #    parameter whose bounds were seeded on entry).
  var v = VarId(0)
  var off = zero()
  var isLit = false
  var r = value
  let sym = skipSymbol(c, r)
  # The rules below read `+`, `-` and `*` mathematically, which a wrapping one
  # (`typeWraps`) only is once its operands keep it inside its type.
  let mathValue = value.exprKind notin {AddX, SubX, MulX} or noWrap(c, value)

  # `v + k` / `v - k`, the shape every "one past the last state" assignment
  # takes. The obligation below is already stated as `lo <= v + off <= hi`, so
  # a stepped value only has to fill in `off`; without this a guarded
  # `if s < High: t = s + 1` proved nothing about `t` and the conversion had to
  # be spelled as a `cast`.
  if sym == NoSymId and mathValue and value.exprKind in {AddX, SubX}:
    let isSub = value.exprKind == SubX
    var a = value
    a = sub(a)
    skip a # the type operand
    let baseStart = a
    var baseSym = skipSymbol(c, a)
    var baseLoc = if baseSym != NoSymId: getVarId(c, baseSym) else: InvalidVarId
    if baseSym == NoSymId:
      # a derived location as the base: `a.d[a.nd - 1]`
      baseLoc = plainLocationVarId(c, baseStart)
      if baseLoc != InvalidVarId:
        skip a
    if baseLoc != InvalidVarId:
      var k = createNaN()
      case a.kind
      of IntLit: k = createXint(a.intVal)
      of UIntLit: k = createXint(a.uintVal)
      else: k = foldOrdinal(c.bits, a)
      if not k.isNaN:
        v = baseLoc
        off = if isSub: -k else: k
        let lower0 = query(VarId(0), v, off - lo)
        let upper0 = query(v, VarId(0), hi - off)
        if (not needLo or impliesHere(c, lower0)) and
           (not needHi or impliesHere(c, upper0)):
          return
        cannotProve c, value.info, reportUnprovable, "cannot prove '" & asNimCode(baseStart) &
          "' stays in range " & $lo & ".." & $hi
        return
      let other = if isSub and k.isNaN: plainLocationVarId(c, a) else: InvalidVarId
      if other != InvalidVarId and other != VarId(0):
        # `a - b` of two locations is a difference the facts state directly:
        # `lo <= a - b` is `b <= a - lo`, `a - b <= hi` is `a <= b + hi` —
        # what a block copy `buf[p - start]` owes
        if (not needLo or impliesHere(c, query(other, baseLoc, -lo))) and
           (not needHi or impliesHere(c, query(baseLoc, other, hi))):
          return

  # A call binding straight to its destination — the Final IR's normal form —
  # can only be judged by what the callee promises. Its `.ensures` is read into
  # an anonymous slot: phrasing it on the *destination* instead would make the
  # check vacuous, since a `Natural` destination's own declared range already
  # answers its own range question.
  if sym == NoSymId and value.isTagLit and value.exprKind in CallKinds:
    let slot = derivedIdOf(c, "#boundvalue", NoSymId)
    invalidateFactsAbout(c.facts, slot)
    assumeEnsures(c, value, slot, initTable[string, VarId]())
    let lowerE = query(VarId(0), slot, -lo)
    let upperE = query(slot, VarId(0), hi)
    let ok = (not needLo or implies(c.facts, lowerE)) and
             (not needHi or implies(c.facts, upperE))
    invalidateFactsAbout(c.facts, slot)
    if ok: return

  # `m * a + o` for constants `m > 0` and `o`: `lo <= m*a + o <= hi` holds
  # exactly when `ceil((lo - o) / m) <= a <= floor((hi - o) / m)`. What a digit
  # table indexed by `2 * digits + 1` owes.
  if sym == NoSymId:
    var lin = value
    var linLo = zero()
    var linHi = zero()
    while lin.exprKind in {HconvX, ConvX}:
      var d = lin
      d = sub(d)
      if integerTypeBounds(c.bits, d, linLo, linHi) and linLo <= lo and hi <= linHi:
        skip d
        lin = d
      else:
        break
    var offset = zero()
    if lin.exprKind == AddX and noWrap(c, lin):
      var d = lin
      d = sub(d)
      skip d # the type operand
      let first = d
      skip d
      let k = foldOrdinal(c.bits, d)
      if not k.isNaN:
        offset = k
        lin = first
    if lin.exprKind == MulX and noWrap(c, lin):
      var d = lin
      d = sub(d)
      skip d # the type operand
      var factor = foldOrdinal(c.bits, d)
      skip d
      var operand = d
      if factor.isNaN:
        factor = foldOrdinal(c.bits, d)
        operand = lin
        operand = sub(operand)
        skip operand # the type operand
      let loc = plainLocationVarId(c, operand)
      if loc != InvalidVarId and not factor.isNaN and zero() < factor:
        let one = createXint(1'i64)
        # floor division for the upper bound, ceiling division for the lower one
        let upper = hi - offset
        let maxA = if upper < zero(): -((-upper + factor - one) div factor) else: upper div factor
        let lower = lo - offset
        let minA = if lower <= zero(): -((-lower) div factor) else: (lower + factor - one) div factor
        var aLo = zero()
        var aHi = zero()
        # the type-given lower bound only counts once the upper one rules out a wrap
        let typeLow = needHi and
          integerTypeBounds(c.bits, getType(c.typeCache, operand), aLo, aHi) and minA <= aLo
        if (not needLo or typeLow or impliesHere(c, query(VarId(0), loc, -minA))) and
           (not needHi or impliesHere(c, query(loc, VarId(0), maxA))):
          return

  # `-a`: `lo <= -a <= hi` is `-hi <= a <= -lo`, which is what binds
  # `NegTen[int(-x)]` under `if x < 0: if x > -10:`.
  var negValue = value
  block:
    var tLo = zero()
    var tHi = zero()
    if negValue.exprKind in {HconvX, ConvX}:
      var d = negValue
      d = sub(d)
      if integerTypeBounds(c.bits, d, tLo, tHi) and tLo <= lo and hi <= tHi:
        skip d
        negValue = d
  if sym == NoSymId and negValue.exprKind == NegX:
    var d = negValue
    d = sub(d)
    var negFits = true
    if typeWraps(d):
      # `-a` of an unsigned `a > 0` wraps: the rule needs `-a` to stay inside
      # the type
      var tLo = zero()
      var tHi = zero()
      var aLo = zero()
      var aHi = zero()
      var o = d
      skip o
      negFits = integerTypeBounds(c.bits, arithType(d), tLo, tHi) and
                valueBounds(c, o, aLo, aHi) and tLo <= -aHi and -aLo <= tHi
    skip d # the type operand
    let operand = plainLocationVarId(c, d)
    if negFits and operand != InvalidVarId and
       (not needLo or impliesHere(c, query(operand, VarId(0), -lo))) and
       (not needHi or impliesHere(c, query(VarId(0), operand, hi))):
      return

  # `a shr k` (arithmetic or logical) and `a and k`, answered structurally:
  # neither is expressible as `a <= b + c`. This is what binds the halving step
  # `y = y shr 1` and a masked index `x and 63` to a `Natural`.
  # `a div k` and `a mod k` for a constant `k > 0` and a non-negative `a`: the
  # quotient stays non-negative and below `(hi + 1) * k`, the remainder lies in
  # `0 .. k-1`. What a digit loop `x = x div 10` owes a `Natural`.
  if sym == NoSymId and value.exprKind in {DivX, ModX}:
    var d = value
    d = sub(d)
    skip d # the type operand
    let leftLoc = plainLocationVarId(c, d)
    skip d
    let k = foldOrdinal(c.bits, d)
    if leftLoc != InvalidVarId and not k.isNaN and zero() < k and
       impliesHere(c, query(VarId(0), leftLoc, zero())):
      let one = createXint(1'i64)
      let ok =
        if value.exprKind == ModX:
          (not needLo or lo <= zero()) and (not needHi or k - one <= hi)
        else:
          (not needLo or lo <= zero()) and
            (not needHi or (zero() <= hi and
              impliesHere(c, query(leftLoc, VarId(0), (hi + one) * k - one))))
      if ok: return

  if sym == NoSymId and value.exprKind in {ShrX, AshrX, BitandX}:
    let isShift = value.exprKind in {ShrX, AshrX}
    var d = value
    d = sub(d)
    skip d # the type operand
    let leftLoc = plainLocationVarId(c, d)
    skip d
    var k = createNaN()
    case d.kind
    of IntLit: k = createXint(d.intVal)
    of UIntLit: k = createXint(d.uintVal)
    else: k = foldOrdinal(c.bits, d)
    if not k.isNaN and zero() <= k:
      var ok = false
      if not isShift:
        # `a and k` keeps only bits of `k`: for `k >= 0` it lies in `0..k`,
        # whatever `a` is.
        ok = (not needLo or lo <= zero()) and (not needHi or k <= hi)
      elif leftLoc != InvalidVarId and impliesHere(c, query(VarId(0), leftLoc, zero())):
        # A non-negative `a` shifts to a non-negative value, and `a shr k <= hi`
        # holds exactly when `a <= ((hi + 1) shl k) - 1`.
        var err = false
        let shift = asSigned(k, err)
        let bound = if err or shift > 62 or hi < zero(): createNaN()
                    else: ((hi + createXint(1'i64)) shl int(shift)) - createXint(1'i64)
        ok = (not needLo or lo <= zero()) and
             (not needHi or (not bound.isNaN and
                             impliesHere(c, query(leftLoc, VarId(0), bound))))
      if ok: return
      cannotProve c, value.info, reportUnprovable, "cannot prove '" & asNimCode(value) &
        "' is in range " & $lo & ".." & $hi
      return

  # `a + b` between two locations. The sum itself is outside what `a <= b + c`
  # can say, but a *lower* bound on it follows from lower bounds on the parts:
  # `0 <= a` and `lo <= b` give `lo <= a + b`. That is what binds
  # `o = o + runeLenAt(s, o)` to a `Natural`, once `runeLenAt` says it returns a
  # `Positive`. An upper bound on a sum stays out of reach, so this only applies
  # where the target's upper bound is the base type's own.
  if sym == NoSymId and mathValue and value.exprKind == AddX and not needHi:
    var d = value
    d = sub(d)
    skip d # the type operand
    let left = plainLocationVarId(c, d)
    skip d
    let right = plainLocationVarId(c, d)
    if left != InvalidVarId and right != InvalidVarId:
      let zeroLeft = query(VarId(0), left, zero())
      let loRight = query(VarId(0), right, -lo)
      let zeroRight = query(VarId(0), right, zero())
      let loLeft = query(VarId(0), left, -lo)
      if not needLo or
         (impliesHere(c, zeroLeft) and impliesHere(c, loRight)) or
         (impliesHere(c, zeroRight) and impliesHere(c, loLeft)):
        return
      cannotProve c, value.info, reportUnprovable, "cannot prove '" & asNimCode(value) &
        "' is in range " & $lo & ".." & $hi
      return

  # `a - b` between two locations. A sum of two variables is outside what
  # `a <= b + c` can say, but a *difference* is exactly inside it:
  # `lo <= a - b` is `b <= a - lo`, and `a - b <= hi` is `a <= b + hi`. That is
  # what lets a `Natural` computed as a difference — `result = j - i` with
  # `i <= j` known — be bound without a cast.
  if sym == NoSymId and mathValue and value.exprKind == SubX:
    var d = value
    d = sub(d)
    skip d # the type operand
    let left = plainLocationVarId(c, d)
    skip d
    let right = plainLocationVarId(c, d)
    if left != InvalidVarId and right != InvalidVarId:
      let lower = query(right, left, -lo)
      let upper = query(left, right, hi)
      if (not needLo or impliesHere(c, lower)) and
         (not needHi or impliesHere(c, upper)):
        return
      cannotProve c, value.info, reportUnprovable, "cannot prove '" & asNimCode(value) &
        "' is in range " & $lo & ".." & $hi
      return

  case value.kind
  of IntLit: off = createXint(value.intVal); isLit = true
  of UIntLit: off = createXint(value.uintVal); isLit = true
  else:
    # Folding is tried before the symbol path: a `const` is a `Symbol` here
    # like any local, and treating it as an opaque variable left `Label(High)`
    # with `const High = 255` unprovable — the literal spelling of the same
    # value proved instantly. `tryEvalOrdinal` returns NaN for anything that is
    # not compile-time constant, so a genuine variable still takes the path
    # below.
    let folded = foldOrdinal(c.bits, value)
    if not folded.isNaN:
      off = folded
      isLit = true
    elif sym != NoSymId:
      v = getVarId(c, sym)
    elif (let loc = plainLocationVarId(c, value); loc != InvalidVarId):
      # a derived location — `a.dp`, `s.len` — is judged exactly like a variable
      v = loc
    else:
      # A value we cannot model cannot be proven in range, so we reject it.
      cannotProve c, value.info, reportUnprovable, "cannot prove value is in range " & $lo & ".." & $hi
      return

  # lo <= v + off   <=>   0 <= v + (off - lo)
  let lower = query(VarId(0), v, off - lo)
  # v + off <= hi   <=>   v <= 0 + (hi - off)
  let upper = query(v, VarId(0), hi - off)
  let upperOk = not needHi or impliesHere(c, upper)
  # A symbol of an unsigned type is non-negative by its type, which no flow fact
  # states: `if x < 10: NegTen[int x]` with `x: uint64`. Through a conversion
  # that only holds once the upper bound is proven too — `int(x)` of a huge
  # `x` wraps — which is what the `needHi` requirement buys.
  var typeLowerOk = false
  if needLo and sym != NoSymId and not isLit:
    var sc = value
    while sc.exprKind in {HconvX, ConvX, BaseobjX}:
      inc sc
      skip sc
    let converted = value.exprKind in {HconvX, ConvX, BaseobjX}
    var symLo = zero()
    var symHi = zero()
    typeLowerOk = integerTypeBounds(c.bits, getType(c.typeCache, sc), symLo, symHi) and
      lo <= symLo + off and (not converted or (needHi and upperOk))
  if not ((not needLo or typeLowerOk or impliesHere(c, lower)) and upperOk):
    if isLit:
      c.obligationOpen = false
      buildErr c, value.info, "value out of range: " & $off & " notin " & $lo & ".." & $hi
    elif sym != NoSymId:
      cannotProve c, value.info, reportUnprovable, "cannot prove '" & asNimCode(sym) &
        "' is in range " & $lo & ".." & $hi
    else:
      cannotProve c, value.info, reportUnprovable, "cannot prove value is in range " & $lo & ".." & $hi

proc checkRangeAssign(c: var FirContext; targetType, value: Cursor) =
  ## Emit and discharge the `lo <= value <= hi` obligation for a value bound to a
  ## `range[lo..hi]`-typed target. A `cast` is the unchecked escape hatch.
  if value.exprKind in {CastX, BaseobjX}: return
  var lo = zero()
  var hi = zero()
  if not staticRangeBounds(targetType, lo, hi): return
  # A bound that coincides with the base type's own is nothing to prove.
  var baseLo = zero()
  var baseHi = zero()
  var needLo = true
  var needHi = true
  if baseTypeBounds(targetType, c.bits, baseLo, baseHi):
    needLo = lo > baseLo
    needHi = hi < baseHi
  if not needLo and not needHi: return
  if value.exprKind in {ConvX, HconvX}:
    # A conversion owes its own target's range at the conversion site (the
    # `ConvX`/`HconvX` case in `traverseExpr`); where that range lies within
    # this one, it is all there is to prove. Only there: `chr(int(i))` checked
    # `i` against `int` and nothing more.
    var t = value
    t = sub(t)
    var cLo = zero()
    var cHi = zero()
    if (staticRangeBounds(t, cLo, cHi) or integerTypeBounds(c.bits, t, cLo, cHi)) and
        (not needLo or lo <= cLo) and (not needHi or cHi <= hi):
      return
  checkInRange c, value, lo, hi, needLo, needHi

proc normalizedArith(c: var FirContext; n: Cursor): Cursor =
  ## `(succ T x y?)` as `(add T x y)` and `pred` as `sub`, a missing step as
  ## `1`: the shape every arithmetic rule here reads. Anything else is `n`
  ## itself. Only for reading facts: the copy is not part of the proc's tree.
  if n.exprKind notin {SuccX, PredX}: return n
  let info = n.info
  var buf = createTokenBuf(16)
  buf.addParLe((if n.exprKind == SuccX: AddX else: SubX), info)
  var r = n
  r = sub(r)
  # In the base type, like a hand-written `i + 1`: the wrap and interval rules
  # read integer types, and the range is `checkSuccPred`'s business.
  var t = r
  var guard = 0
  while t.isSymbol and guard < 8:
    let s = tryLoadSym(t.symId)
    if s.status != LacksNothing or s.decl.symKind != TypeY: break
    t = asTypeDecl(s.decl).body
    inc guard
  if t.typeKind == RangetypeT: buf.addSubtree t.childCursor
  else: buf.addSubtree r
  skip r # the type
  buf.addSubtree r # the operand
  skip r
  if r.hasMore: buf.addSubtree r
  else: buf.addIntLit(1, info)
  buf.addParRi()
  result = cursorAt(buf, 0)

proc checkSuccPred(c: var FirContext; n: Cursor) =
  ## `succ`/`pred` of a `range` type owe the range: their result is a `T`
  ## (nim-lang/nimony#2855). Proven here, where the operation is written, a
  ## `succ` is in its range for whatever it is stored to afterwards.
  var t = n
  t = sub(t)
  var lo = zero()
  var hi = zero()
  if not staticRangeBounds(t, lo, hi): return
  var baseLo = zero()
  var baseHi = zero()
  var needLo = true
  var needHi = true
  if baseTypeBounds(t, c.bits, baseLo, baseHi):
    needLo = lo > baseLo
    needHi = hi < baseHi
  # the base type's own bounds are the wrap rules' business, not the range's
  if not needLo and not needHi: return
  checkInRange c, normalizedArith(c, n), lo, hi, needLo, needHi

proc seedRangeFacts(c: var FirContext; sym: SymId; typ: Cursor) =
  ## Record that a `range[lo..hi]`-typed parameter holds a value within its
  ## bounds on entry, so obligations that pass it on to an equal-or-wider range
  ## are provable from facts even when the value's static type is erased (e.g.
  ## after arithmetic). Range-to-range narrowing itself is proven structurally
  ## in `checkRangeAssign` and does not depend on this.
  var lo = zero()
  var hi = zero()
  if staticRangeBounds(typ, lo, hi):
    let v = getVarId(c, sym)
    c.facts.add query(VarId(0), v, -lo)  # lo <= v
    c.facts.add query(v, VarId(0), hi)   # v <= hi
    # Also as a *type* bound, which survives the widening a loop applies to the
    # flow facts.
    if not c.declaredRange.hasKey(v):
      c.declaredRange[v] = RangeBounds(lo: lo, hi: hi)

# --- Fact extraction from conditions ---

proc constOrdinal(c: var FirContext; n: Cursor; val: var xint): bool =
  ## True when `n` is a compile-time ordinal.
  ##
  ## A `const` survives into the Final IR as a plain `Symbol`, so a guard
  ## written against a named bound — `if i <= MaxLabel:` — used to record a
  ## fact about an opaque variable and proved nothing, while the very same
  ## guard spelled `if i <= 255:` proved instantly. Folding it here is what
  ## makes the named form work. `tryEvalOrdinal` answers NaN for anything that
  ## is not constant, so an ordinary variable still takes the symbol path.
  ##
  ## Not only a symbol: an arithmetic expression over constants is one too, and
  ## that is what an array's `len` is. Sem folds `a.len` to `(hi - lo) + 1` over
  ## the index range's own literals rather than to a single number, so the bound
  ## of `while i < a.len` arrives here as a three-node tree — and until it folds,
  ## the most ordinary array loop there is proves nothing about its index.
  result = false
  if n.isTagLit and n.exprKind in {ConvX, HconvX} and c.constDepth < 8:
    # `ord(high(E))` is `(conv (i 64) lastField)`
    inc c.constDepth
    var r = n
    r = sub(r)
    let target = r
    skip r # the target type
    result = constOrdinal(c, r, val)
    if result:
      # only a value the target holds unchanged: `uint8(300)` is not 300
      var tLo = zero()
      var tHi = zero()
      if integerTypeBounds(c.bits, target, tLo, tHi):
        result = tLo <= val and val <= tHi
    dec c.constDepth
    if result: return
  if n.isTagLit and n.exprKind in {NegX, AddX, SubX, MulX, SufX} and c.constDepth < 8:
    # arithmetic over constants, named ones included: `-Log2Pow10Len`
    inc c.constDepth
    var r = n
    r = sub(r)
    if n.exprKind == SufX:
      result = constOrdinal(c, r, val)
    else:
      let opType = r
      skip r # the type operand
      var a = zero()
      if constOrdinal(c, r, a):
        if n.exprKind == NegX:
          val = -a
          result = not val.isNaN
        else:
          skip r
          var b = zero()
          if constOrdinal(c, r, b):
            val = case n.exprKind
                  of AddX: a + b
                  of SubX: a - b
                  else: a * b
            result = not val.isNaN
      if result and typeWraps(opType):
        # `255'u8 + 1` is 0, not 256, and `127'i8 + 1'i8` is -128: only a
        # result inside the type is the value the program computes
        var tLo = zero()
        var tHi = zero()
        result = integerTypeBounds(c.bits, arithType(opType), tLo, tHi) and
                 tLo <= val and val <= tHi
    dec c.constDepth
    if result: return
  if n.kind == Symbol and c.moduleConsts.hasKey(n.symId) and c.constDepth < 8:
    # declared in this module: fold its own value (bounded — a `const` defined
    # through another one nests); the evaluator below still gets its turn
    inc c.constDepth
    let value = c.moduleConsts.getOrQuit(n.symId)
    result = constOrdinal(c, value, val)
    dec c.constDepth
    if result: return
  val = foldOrdinal(c.bits, n)
  result = not val.isNaN

proc operandRange(c: var FirContext; n: Cursor; lo, hi: var xint) =
  ## The tightest bounds the facts give an integer operand — a literal, a
  ## constant or a location — NaN for an end nothing bounds.
  lo = createNaN()
  hi = createNaN()
  var k = zero()
  if constOrdinal(c, n, k):
    lo = k
    hi = k
    return
  let v = plainLocationVarId(c, n)
  if v == InvalidVarId or v == VarId(0): return
  var known = snapshotFacts(c.facts)
  if c.declaredRange.hasKey(v):
    let r = c.declaredRange.getOrQuit(v)
    known.add query(VarId(0), v, -r.lo)
    known.add query(v, VarId(0), r.hi)
  let up = boundsFrom(known, v)                 # v <= 0 + d
  if up.hasKey(VarId(0)): hi = up.getOrQuit(VarId(0))
  let down = boundsFrom(known, v, reverse = true) # 0 <= v + d
  if down.hasKey(VarId(0)): lo = -down.getOrQuit(VarId(0))

proc rightHandSide(c: var FirContext; pc: var Cursor; fact: var LeXplusC;
                   call: var CallContext): bool =
  result = false
  var cval = createXint(0'i32)
  if constOrdinal(c, pc, cval):
    fact.b = VarId(0)
    fact.c = fact.c + cval
    result = true
    skip pc
  elif pc.exprKind in {AddX, SubX} and noWrap(c, pc):
    # The sign matters: `i <= s.len - 2` recorded as `i <= s.len + 2` is a
    # different fact, and once `s.len` became a location the engine can name
    # (rather than an opaque call it ignored) the difference started deciding
    # real contracts — `if i <= s.len - 2: use(s[i+1])` among them.
    let isSub = pc.exprKind == SubX
    pc.into:
      skip pc # type
      let loc2 = plainLocationVarId(c, pc)
      if loc2 != InvalidVarId:
        analyseIfDerived(c, pc, call)
        skip pc
        fact.b = loc2
        var k = createNaN()
        if not constOrdinal(c, pc, k): k = createNaN()
        if not k.isNaN:
          fact.c = fact.c + (if isSub: -k else: k)
          result = true
          skip pc
        else:
          traverseExpr c, pc, call
      else:
        # `k + loc`, the constant first: `absExponent <= 22 + slop`
        var k = createNaN()
        let constFirst = not isSub and constOrdinal(c, pc, k)
        if constFirst:
          skip pc
          let loc3 = plainLocationVarId(c, pc)
          if loc3 != InvalidVarId:
            analyseIfDerived(c, pc, call)
            fact.b = loc3
            fact.c = fact.c + k
            result = true
            skip pc
          else:
            traverseExpr c, pc, call
        else:
          traverseExpr c, pc, call
          traverseExpr c, pc, call
  elif (let loc = plainLocationVarId(c, pc); loc != InvalidVarId):
    fact.b = loc
    analyseIfDerived(c, pc, call)
    skip pc
    result = true
  elif (var ov = VarId(0); var ok = zero(); offsetAccessor(c, pc, initTable[SymId, Cursor](), ov, ok)):
    fact.b = ov
    fact.c = fact.c + ok
    skip pc
    result = true
  elif pc.isIntLit:
    fact.b = VarId(0)
    fact.c = fact.c + createXint(pc.intVal)
    result = true
    inc pc
  elif pc.kind == UIntLit:
    fact.b = VarId(0)
    fact.c = fact.c + createXint(pc.uintVal)
    result = true
    inc pc
  elif pc.exprKind == NilX:
    fact.b = NilVarId
    result = true
    skip pc
  else:
    traverseExpr c, pc, call

proc leftHandStep(c: var FirContext; n: Cursor; fact: var LeXplusC;
                  call: var CallContext): bool =
  ## `v ± k` as the left operand of a comparison: `v + k <= b + c` is
  ## `v <= b + (c - k)`, so the constant moves across with its sign flipped.
  let isSub = n.exprKind == SubX
  var r = n
  r = sub(r)
  skip r # the type operand
  let v = plainLocationVarId(c, r)
  if v == InvalidVarId: return false
  analyseIfDerived(c, r, call)
  skip r
  var k = createNaN()
  case r.kind
  of IntLit: k = createXint(r.intVal)
  of UIntLit: k = createXint(r.uintVal)
  else: k = foldOrdinal(c.bits, r)
  if k.isNaN: return false
  fact.a = v
  fact.c = fact.c + (if isSub: k else: -k)
  result = true

type
  CondKind = enum
    ckPlain       ## an ordinary `<=`/`<` comparison, or a truthy not-nil test
    ckEquality    ## `a == b`: true means *both* `a <= b` and `a >= b`
    ckDisequality ## `a != b`: `a <= b + c` cannot express it at all. Reading it
                  ## as the negation of one direction is not merely imprecise,
                  ## it is wrong — `if x != 3` used to yield `x >= 4`, which
                  ## "proved" `x > 3` on a path where `x` may well be 1.
    ckImplied     ## a consequence of the comparison, not the comparison: an
                  ## operand was replaced by its interval (`d - 1 > (s and 1)`
                  ## gives `d - 1 > 0`), so the false path learns nothing
    ckImpliedOnFalse ## `ckImplied` under an odd number of `not`s: the fact is
                     ## a consequence of the *false* path, and negating it would
                     ## not be one of the true path

proc translateCond(c: var FirContext; pc: var Cursor; kind: var CondKind;
                   call: var CallContext): LeXplusC =
  var r = pc
  result = LeXplusC(a: InvalidVarId, b: VarId(0), c: createXint(0'i32))

  var negations = 0
  var notScopes: seq[Cursor] = @[]
  while r.exprKind == NotX:
    inc negations
    notScopes.add r
    r = sub(r)

  template unwindNegations() =
    while negations > 0:
      negateFact(result)
      dec negations
      let h = notScopes.pop(); r = h; skip r

  let xk = r.exprKind
  var cmpStart = default(Cursor)
  if xk in {LeX, LtX}:
    cmpStart = r; r = sub(r)
    skip r # skip type
  elif xk == EqX:
    # An odd number of `not`s turns the equality into a disequality; the fact
    # built below is then the *equality*, which holds on the false path.
    kind = if (negations and 1) == 0: ckEquality else: ckDisequality
    cmpStart = r; r = sub(r)
    skip r # skip type
  elif xk == InstanceofX:
    # `(instanceof x T)` truthy: x is not nil (and is at least T at runtime).
    # We don't model the type-narrowing here, just the not-nil consequence.
    var probe = r
    inc probe
    let sa = extractSymId(probe)
    if sa != NoSymId:
      result = isNotNil(getVarId(c, sa))
    else:
      traverseExpr c, pc, call
      return result
    skip r
    unwindNegations()
    pc = r
    return result
  else:
    # Check for a bare symbol/hderef/haddr (truthy ref check: `if x:` means `x != nil`)
    let sa = extractSymId(r)
    if sa != NoSymId:
      result = isNotNil(getVarId(c, sa))
      skip r
      unwindNegations()
      pc = r
    else:
      traverseExpr c, pc, call
    return result

  if r.isIntLit:
    result.a = VarId(0)
    result.c = -createXint(r.intVal)
    inc r
  elif r.kind == UIntLit:
    result.a = VarId(0)
    result.c = -createXint(r.uintVal)
    inc r
  elif (var lval = createXint(0'i32); constOrdinal(c, r, lval)):
    result.a = VarId(0)
    result.c = -lval
    skip r
  elif (let la = plainLocationVarId(c, r); la != InvalidVarId):
    result.a = la
    analyseIfDerived(c, r, call)
    skip r
  elif (var ov = VarId(0); var ok = zero(); offsetAccessor(c, r, initTable[SymId, Cursor](), ov, ok)):
    # `high(s) <= b + c` is `s.len <= b + c + 1`
    result.a = ov
    result.c = result.c - ok
    skip r
  elif r.exprKind in {AddX, SubX} and noWrap(c, r) and
      leftHandStep(c, r, result, call):
    # `i + 3 <= n` is `i <= n - 3`. Only the *right* side of a comparison used
    # to be read arithmetically, so the loop `while i + 3 <= n:` — which is how
    # a chunked walk states its bound, `base64.encode` among them — proved
    # nothing at all about `i`.
    skip r
  elif r.exprKind == NilX:
    result.a = NilVarId
    skip r
  elif xk in {LeX, LtX} and r.exprKind in {BitandX, ShrX, AshrX} and
      (var leftLo = zero(); var leftHi = zero(); valueBounds(c, r, leftLo, leftHi)):
    # `e <= b + c` with `lo <= e` implies `lo <= b + c`
    result.a = VarId(0)
    result.c = -leftLo
    kind = ckImplied
    skip r
  else:
    traverseExpr c, pc, call
    return result
  if r.exprKind == NilX and kind != ckImplied:
    kind = ckPlain
  if xk in {LeX, LtX} and kind != ckImplied and r.exprKind in {BitandX, ShrX, AshrX} and
      (var rightLo = zero(); var rightHi = zero(); valueBounds(c, r, rightLo, rightHi)):
    # `a <= e` with `e <= hi` implies `a <= hi`
    result.b = VarId(0)
    result.c = result.c + rightHi
    kind = ckImplied
    skip r
  elif (let cBefore = result.c; not rightHandSide(c, r, result, call)):
    var tLo = zero()
    var tHi = zero()
    if xk == LtX and kind != ckImplied and not cursorIsNil(cmpStart) and
        integerTypeBounds(c.bits, arithType(sub(cmpStart)), tLo, tHi):
      # `a < e` for an `e` nothing is known about, a wrapping `x - y` among
      # them: `e` is still a value of the type, so `a < high(T)`. That is what
      # keeps the `inc a` of `while a < e` from wrapping.
      result.b = VarId(0)
      result.c = cBefore + tHi
      kind = ckImplied
    else:
      result.a = InvalidVarId
  if xk == EqX and result.a == NilVarId and kind != ckImplied:
    result = result.geXplusC  # `nil == p` is `p == nil`
    kind = ckPlain
  # a < b  --> a <= b - 1:
  if xk == LtX:
    result.c = result.c - createXint(1'i32)
  if xk in {LeX, LtX, EqX}: r = cmpStart; skip r

  if kind in {ckDisequality, ckImplied}:
    # Hand back the *equality* un-negated; `analyseCondition` knows to assume it
    # on the false path and to assume nothing on the true one. An implied fact
    # stays un-negated too, and moves to the false path under an odd count.
    if kind == ckImplied and (negations and 1) == 1: kind = ckImpliedOnFalse
    while negations > 0:
      dec negations
      let h = notScopes.pop(); r = h; skip r
  else:
    unwindNegations()

  pc = r

proc strictDisequality(c: var FirContext; eq: LeXplusC): LeXplusC =
  ## `a != b + c` where `a >= b + c` is known is `a >= b + c + 1`, and where
  ## `a <= b + c` is known, `a <= b + c - 1`: `s.len != 0` beside `0 <= s.len`.
  ## Invalid when neither direction is known. The location's type is a bound
  ## too: `b != 0'u` is `b >= 1'u`.
  result = LeXplusC(a: InvalidVarId, b: InvalidVarId, c: zero())
  if impliesNoWrap(c, eq.geXplusC):
    result = eq
    negateFact(result)
  elif impliesNoWrap(c, eq):
    result = eq.geXplusC
    negateFact(result)

proc assumeDisequality(c: var FirContext; eq: LeXplusC) =
  ## `eq`, an equality, is false: a fact of its own, and strict in a direction
  ## a bound is already known in.
  let strict = strictDisequality(c, eq)
  if strict.isValid: c.facts.add strict
  c.facts.addNe eq

proc analyseCondition(c: var FirContext; pc: var Cursor;
                      elseFacts, elseNe: var seq[LeXplusC]; call: var CallContext): int =
  ## Returns number of facts added
  if pc.exprKind == AndX:
    # `a and b`: on the true path both conjuncts hold, so both are facts.
    # `translateCond` only understands a single comparison, so a conjunction
    # used to contribute none at all and the everyday guard
    # `if i >= 0 and i <= High: …` proved nothing inside its own branch.
    # The else-path stays correct because `traverseIte` assumes the negation
    # only when exactly one fact came out — never for a conjunction, whose
    # negation is not the conjunction of the negations.
    let start = pc
    var r = sub(pc)
    result = analyseCondition(c, r, elseFacts, elseNe, call)
    result = result + analyseCondition(c, r, elseFacts, elseNe, call)
    # The negation of a conjunction is not the conjunction of the negations, so
    # the false path of an `and` learns nothing.
    elseFacts.setLen 0
    elseNe.setLen 0
    pc = start
    skip pc
    return result
  var kind = ckPlain
  let fact = translateCond(c, pc, kind, call)
  if not fact.isValid:
    return 0
  case kind
  of ckPlain:
    c.facts.add fact
    var negated = fact
    negateFact(negated)
    elseFacts.add negated
    result = 1
  of ckImplied:
    c.facts.add fact
    result = 1
  of ckImpliedOnFalse:
    elseFacts.add fact
    result = 0
  of ckEquality:
    # `not (a == b)` is a disequality, which states nothing by itself — but
    # next to a bound already known in one direction it is strict in that one.
    # Judged before the equality becomes a fact: afterwards both directions are
    # "known" and the false path would be handed a contradiction.
    let strict = strictDisequality(c, fact)
    if strict.isValid: elseFacts.add strict
    elseNe.add fact
    c.facts.add fact
    c.facts.add fact.geXplusC
    result = 2
  of ckDisequality:
    # On the false path the equality holds in both directions; the true path
    # learns only what `strictDisequality` can make of it.
    elseFacts.add fact
    elseFacts.add fact.geXplusC
    let before = c.facts.len
    assumeDisequality(c, fact)
    result = c.facts.len - before

# --- Not-nil checking ---

func markedAs(t: Cursor; mark: NimonyOther): bool =
  # Look through value-passing wrappers like `sink`/`mut`/`lent`/`out`:
  # they don't change a value's nilability, only how it's passed. Without
  # this, a `sink (ref T notnil)` parameter looked nilable, and NJ asked
  # for a non-nil proof on a value the type system already guarantees.
  var t = t
  while t.typeKind in {SinkT, MutT, LentT, OutT, OwnedT}:
    inc t
  result = false
  case t.typeKind
  of PtrT, RefT:
    var e = t.childCursor
    skip e # base type
    if e.hasMore and e.substructureKind == mark:
      result = true
  of CstringT, PointerT:
    let e = t.childCursor
    # no base type
    if e.hasMore and e.substructureKind == mark:
      result = true
  of ProctypeT, ItertypeT:
    # `(proctype <NilTag> (params) RetType <Pragmas>)`. The nilability marker is
    # at slot 0, and `(itertype ...)` mirrors that shape exactly (doc/tags.md):
    # a first-class closure-iterator value is a pointer pair like any other
    # closure, so it is not-nil by default the same way.
    let e = t.childCursor
    if e.substructureKind == mark:
      result = true
  else:
    discard

proc typeDeclBody(c: var FirContext; s: SymId): Cursor =
  ## The body of the `type` section `s` names, or a nil cursor when it cannot
  ## be reached. A type declared in the module under analysis is not written
  ## out yet, so `tryLoadSym` cannot see it -- `collectAccessors` put it in
  ## `c.moduleTypes` for exactly this reason.
  if c.moduleTypes.hasKey(s):
    result = asTypeDecl(c.moduleTypes.getOrQuit(s)).body
  else:
    let decl = tryLoadSym(s)
    if decl.status == LacksNothing and decl.decl.symKind == TypeY:
      result = asTypeDecl(decl.decl).body
    else:
      result = default(Cursor)

func isEmptyArrayRange(idx: Cursor): bool =
  ## `array[0, T]` holds no element, so it has a default value whatever `T`
  ## says -- its index range is written `lo .. lo-1`, the one range with no
  ## members. Only literal bounds are read: a range that has to be folded is
  ## not worth an answer here, and answering "not empty" only ever keeps the
  ## caller asking about the element type.
  var r = idx
  if r.typeKind != RangetypeT: return false
  r = sub(r)
  skip r # the base type
  if not r.isIntLit: return false
  let lo = r.intVal
  skip r
  if not r.isIntLit: return false
  result = r.intVal < lo

type
  ZeroedStorage = enum
    ## What zeroed storage of a type reads as.
    IsAValue       ## a value of the type
    IsNil          ## `nil` in a not-nil pointer
    IsOutOfRange   ## 0 in a `range` that excludes it
    IsNoEnumValue  ## an ordinal 0 that no field of the enum has

func enumHasZero(body: Cursor): bool =
  let edecl = asEnumDecl(body)
  var field = edecl.body
  result = false
  field.into:
    skip field # base type
    if edecl.kind == AnumT:
      skip field # owner type sym
    while field.hasMore:
      if field.substructureKind == EfldU:
        var val = asLocal(field).val
        inc val # skip tuple tag
        if (val.kind == IntLit and val.intVal == 0) or
           (val.kind == UIntLit and val.uintVal == 0'u64):
          return true
      skip field

proc zeroedStorage(c: var FirContext; typ: Cursor; depth = 0): ZeroedStorage =
  ## Does zeroed memory spell a value of `typ`? A not-nil pointer reads as
  ## `nil`, a `range[1..3]` as 0, an enum whose fields start at 1 as an
  ## ordinal no field has: each is a value its type rules out, and the engine
  ## trusts the type (a value of `range[1..3]` indexes `a[x - 1]` unchecked).
  ## Everything built out of one inherits the answer -- an array element, a
  ## tuple slot, an object field -- so `array[8, NotNilRef]` states eight
  ## non-nil refs and zeroed storage gives eight nils.
  ##
  ## Unreachable and over-deep types answer `IsAValue`: the question is asked
  ## to report a violation, and a type we could not read is not evidence of one.
  result = IsAValue
  if depth > 20: return
  var t = typ
  while t.typeKind in {MutT, LentT, SinkT, OutT, OwnedT}:
    inc t
  var guard = 0
  while t.isSymbol and guard < 8:
    let body = typeDeclBody(c, t.symId)
    if cursorIsNil(body): return
    t = body
    inc guard
  case t.typeKind
  of RefT, PtrT, CstringT, PointerT, ProctypeT, ItertypeT:
    # The pointee is not walked: what the storage holds is the pointer, and
    # `nil` is a fine default for one that is allowed to be nil. (`markedAs`
    # does not read an `itertype`'s marker yet, so an iterator value answers
    # "has a default" here whatever it says; listing the tag keeps the two in
    # step for when it does.)
    if markedAs(t, NotnilU): result = IsNil
  of RangetypeT:
    var lo = zero()
    var hi = zero()
    if staticRangeBounds(t, lo, hi) and (zero() < lo or hi < zero()):
      result = IsOutOfRange
  of EnumT, HoleyEnumT, AnumT:
    if not enumHasZero(t): result = IsNoEnumValue
  of ArrayT:
    # `(array T IndexT)`.
    var e = t
    e = sub(e)
    var idx = e
    skip idx
    if isEmptyArrayRange(idx): return
    result = zeroedStorage(c, e, depth+1)
  of DistinctT:
    var e = t
    e = sub(e)
    result = zeroedStorage(c, e, depth+1)
  of TupleT:
    var f = t
    f = sub(f)
    while f.hasMore:
      result = zeroedStorage(c, getTupleFieldType(f), depth+1)
      if result != IsAValue: return
      skip f
  of ObjectT:
    var f = t
    f = sub(f)
    var base = f
    if base.typeKind in {RefT, PtrT}: inc base
    skip f # the inheritance slot
    if base.kind != DotToken:
      result = zeroedStorage(c, base, depth+1)
      if result != IsAValue: return
    var iter = initObjFieldIter()
    while nextField(iter, f):
      let field = takeLocal(f, SkipFinalParRi)
      if field.kind in {FldY, GfldY}:
        # A field's declared default (`x: R = 2`) does not count: a global
        # without an initializer is zeroed, field defaults included. A variant
        # object is walked branch by branch, which over-reports rather than
        # under-reports -- the branch that is not taken still occupies the
        # storage.
        result = zeroedStorage(c, field.typ, depth+1)
        if result != IsAValue: return
      else:
        skip f
  else:
    discard

proc analysableRoot(c: var FirContext; n: Cursor): SymId =
  var n = n
  while true:
    case n.exprKind
    of DotX, TupatX, ArratX, HderefX:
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
  let s = extractSymId(n)
  if s != NoSymId:
    result = s
    let x = getLocalInfo(c.typeCache, result)
    if x.kind == GvarY:
      # assume sharing of global variables between threads
      result = NoSymId
  else:
    result = NoSymId

proc isNonNilExpr(c: var FirContext; n: Cursor): bool =
  ## Check if an expression is trivially non-nil without needing dataflow analysis.
  case n.exprKind
  of AddrX, HaddrX:
    # `(haddr …)` is the synthesised hidden-address form (e.g. emitted
    # for `var V` return lowering); semantically identical to `addr`.
    result = true
  of ConvKinds:
    # e.g. cstring("abc") — a conversion from a non-nil value is non-nil
    var inner = n
    inc inner
    skip inner # skip type part
    result = isNonNilExpr(c, inner)
  of BaseobjX:
    # A base-object upcast (e.g. a derived `ref Dog` widened to `ref Animal`)
    # of a non-nil value is itself non-nil. The operand's static type still
    # carries the `notnil` marker even though the widened result type drops it,
    # so consult the operand's type as well as recursing structurally.
    var inner = n
    inc inner
    skip inner # skip type part
    skip inner # skip inheritance-depth intlit
    result = markedAs(getType(c.typeCache, inner), NotnilU) or isNonNilExpr(c, inner)
  of SufX:
    # a suffixed string literal, e.g. (suf "abc" "R"); `0'i32` is a number
    result = sub(n).isStringLit
  else:
    if n.isStringLit:
      result = true
    else:
      let s = extractSymId(n)
      if s != NoSymId:
        let sk = fetchSymKind(c.typeCache, s)
        result = isRoutine(sk)
      else:
        result = false

const
  NilLaunderingConvs = ConvKinds - {CastX}
    ## `ConvKinds` minus `cast`: a conversion claims the target type honestly
    ## and must not launder a `nil` into it, while a `cast` is the programmer
    ## saying "this representation, on my head" -- the same standing `addr` has
    ## in `wantNotNil`. `cast[pointer](nil)` is how a NULL is handed to C
    ## (`io_uring.prep_rw`), and taking that away would leave no way to write it.

func isConvertedNil(n: Cursor): bool =
  ## `T(nil)` -- a conversion whose operand is the nil literal. Its type is the
  ## not-nil `T`, so the `markedAs` shortcut below would take the conversion's
  ## word for it and wave through the one value `T` forbids. This is how
  ## `system/defaults` spells the default of a pointer (`template default[T: nil
  ## (ref)](x: typedesc[T]): T = T(nil)`), so without this check `default(T)`
  ## for a not-nil `T` produced a nil silently -- and so did everything built
  ## on it, `default(array[8, T])` included.
  var n = n
  while n.exprKind in NilLaunderingConvs:
    inc n
    skip n # the target type
  result = n.exprKind == NilX

proc wantNotNil(c: var FirContext; n: Cursor) =
  case n.exprKind
  of NilX:
    buildErr(c, n.info, "expected non-nil value")
  of AddrX, HaddrX:
    discard "fine, addresses (incl. hidden-addr from var-return lowering) are not nil"
  else:
    let t = getType(c.typeCache, n)
    if isConvertedNil(n):
      buildErr(c, n.info, "expected non-nil value, got a conversion of nil: " &
        asNimCode(n))
    elif markedAs(t, NotnilU):
      discard "fine, per type we know it is not nil"
    elif t.typeKind == ErrT:
      discard "an erroneous value: its `(err)` is reported after proving"
    elif isNonNilExpr(c, n):
      discard "fine, expression is trivially not nil"
    elif t.typeKind in RoutineTypes and not markedAs(t, NilU):
      discard "fine, proc values are not nil unless explicitly marked nil"
    else:
      let r = analysableRoot(c, n)
      if r == NoSymId:
        # account for the fact that NJ already introduced tuples for the error handling:
        var n = n
        if n.exprKind == TupconstrX:
          inc n
          skip n # skip type
          if n.isSymbol and pool.symString(n.symId) == ("Success.0." & SystemModuleSuffix):
            inc n
        if n.exprKind == NewobjX and c.p.procCanRaise:
          discard "fine, nil value is mapped to OOM by the compiler"
        else:
          buildErr c, n.info, "cannot analyze expression is not nil: " & asNimCode(n)
      else:
        let fact = inferle.isNotNil(VarId r)
        if implies(c.facts, fact):
          discard "fine, did prove access correct"
        else:
          buildErr c, n.info, "cannot prove expression is not nil: " & asNimCode(n)

proc checkNilMatch(c: var FirContext; n: Cursor; expected: Cursor) =
  if markedAs(expected, NotnilU):
    wantNotNil c, n

proc wantNotNilDeref(c: var FirContext; n: Cursor) =
  let e = getType(c.typeCache, n)
  if markedAs(e, NilU):
    wantNotNil c, n

# --- .requires checking ---

type
  ProofRes = enum
    Unprovable, Disproven, Proven

func `and`(a, b: ProofRes): ProofRes =
  if a == Proven and b == Proven:
    Proven
  elif a == Disproven or b == Disproven:
    Disproven
  else:
    Unprovable

func `or`(a, b: ProofRes): ProofRes =
  if a == Proven or b == Proven:
    Proven
  elif a == Disproven and b == Disproven:
    Disproven
  else:
    Unprovable

func `not`(a: ProofRes): ProofRes =
  if a == Unprovable:
    Unprovable
  elif a == Proven:
    Disproven
  else:
    Proven

# `.requires` is discharged at the *call site*: the formal contract is read with
# every parameter standing for the argument the caller actually wrote, and the
# result is handed to the same `inferle` fact base every other obligation uses.
#
# The substitution is done by *lookup while reading* (`argOf`) rather than by
# building a rewritten copy of the contract: the contract and the arguments live
# in the same buffer, so a `Table[SymId, Cursor]` from parameter to argument is
# all a reader needs, and nothing has to be re-interned.
#
# Everything below is deliberately *pure*: unlike `translateCond`, which falls
# back to `traverseExpr` for operands it cannot model, these routines must not
# analyse what they walk — the arguments have already been analysed by the
# caller's own traversal, and doing it twice would double-report their errors.
# An operand that is not understood therefore yields "no fact", never an error.

proc oldArg(n: Cursor; arg: var Cursor): bool =
  ## Is `n` a call of `system.old`, the pre-call value of a location inside an
  ## `.ensures`? Recognized by its `semantics` pragma, not by its name.
  result = false
  if n.exprKind in CallKinds:
    var r = n
    r = sub(r)
    let fnSym = extractSymId(r)
    if fnSym != NoSymId and pool.symBasename(fnSym) == "old":
      skip r # the callee
      if r.hasMore:
        arg = r
        skip r
        if not r.hasMore:
          let sym = tryLoadSym(fnSym)
          result = sym.status == LacksNothing and isRoutine(sym.decl.symKind) and
            hasPragmaOfValue(asRoutine(sym.decl).pragmas, SemanticsP, "old")

proc constStringLen(c: var FirContext; n: Cursor; rd: Reading;
                    length: var xint): bool =
  ## `len(s)` of a `const` string: a number, not a location. `HexChars[i]` with
  ## `const HexChars = "0123456789ABCDEF"` owes `i < len(HexChars)`, and only
  ## the literal's length discharges that.
  result = false
  if n.exprKind in CallKinds:
    var r = n
    r = sub(r)
    let fnSym = extractSymId(r)
    if fnSym != NoSymId and pool.symBasename(fnSym) == "len":
      skip r # the callee
      if r.hasMore:
        let strSym = extractSymId(argOf(c, r, rd.args, rd.own))
        skip r
        if strSym != NoSymId and not r.hasMore:
          var value = default(Cursor)
          if c.moduleConsts.hasKey(strSym):
            # declared in this module, which `tryLoadSym` cannot load yet
            value = c.moduleConsts.getOrQuit(strSym)
          else:
            let sym = tryLoadSym(strSym)
            if sym.status == LacksNothing and sym.decl.symKind == ConstY:
              value = asLocal(sym.decl).val
          if not cursorIsNil(value) and value.kind == StrLit:
            length = createXint(int64(pool.strings[value.strId].len))
            result = true

proc pureOperand(c: var FirContext; n: Cursor; rd: Reading;
                 v: var VarId; cnst: var xint): bool =
  ## One side of a comparison as `v + cnst`: an integer literal, a compile-time
  ## constant, `nil`, a symbol, or `sym +/- k`. `v` is `VarId(0)` for a pure
  ## constant — the engine's convention is that variable zero *is* the number
  ## zero — and `NilVarId` for `nil`.
  v = VarId(0)
  cnst = createXint(0'i32)
  if rd.results.len > 0:
    let rs = extractSymId(peelExpr(c, n, facts = rd.own))
    if rs != NoSymId and rd.results.hasKey(rs):
      v = rd.results.getOrQuit(rs)
      return true
  if substitutes(c, n, rd.args):
    return pureOperand(c, rd.args.getOrQuit(peelExpr(c, n).symId), plainReading(), v, cnst)
  let m = peelExpr(c, n, facts = rd.own)
  if m.exprKind in {ConvX, HconvX} and not rd.own and rd.args.len > 0 and
      rd.results.len == 0 and rd.olds.len == 0:
    # whether `uint(s.len)` of a callee keeps its value is a question about
    # the arguments: read it with them in place
    var buf = createTokenBuf(16)
    addSubstituted(buf, m, rd.args)
    return pureOperand(c, cursorAt(buf, 0), plainReading(), v, cnst)
  case m.kind
  of IntLit:
    cnst = createXint(m.intVal)
    return true
  of UIntLit:
    cnst = createXint(m.uintVal)
    return true
  else: discard
  if m.exprKind == NilX:
    v = NilVarId
    return true
  var folded = createXint(0'i32)
  if constOrdinal(c, m, folded):
    # A named `const` is a plain `Symbol` here; fold it before treating it as an
    # opaque variable, exactly as `checkRangeAssign` does.
    cnst = folded
    return true
  if m.exprKind in {AddX, SubX}:
    let isSub = m.exprKind == SubX
    var r = m
    r = sub(r)
    let wraps = typeWraps(r)
    let opType = r
    skip r # the type operand
    # the base is an operand of its own: a location, `old(e)`, `high(s)`, or a
    # literal a parameter stands for at this call site (`i + 2` with `i = 0`)
    var base = VarId(0)
    var baseConst = zero()
    if not pureOperand(c, r, rd, base, baseConst): return false
    skip r
    let k = argOf(c, r, rd.args, rd.own)
    var off = createXint(0'i32)
    case k.kind
    of IntLit: off = createXint(k.intVal)
    of UIntLit: off = createXint(k.uintVal)
    else:
      off = foldOrdinal(c.bits, k)
      if off.isNaN: return false
    v = base
    cnst = baseConst + (if isSub: -off else: off)
    # ... once the facts about what the operands resolved to keep `v + cnst`
    # inside the type: `old(s.len) - 1` under `old(s.len) > 0`
    if not wraps: return true
    # Only the facts here can rule out a wrap, and never the ones about a
    # `result` a call site has not computed yet
    for _, rv in rd.results:
      if rv == v: return false
    if locFits(c, opType, v, cnst): return true
    # ... or the operands' own bounds do: a `len(s)` is non-negative
    if rd.args.len == 0: return noWrap(c, m)
    var buf = createTokenBuf(16)
    addSubstituted(buf, m, rd.args)
    result = noWrap(c, cursorAt(buf, 0))
    return result
  var oldOf = default(Cursor)
  if oldArg(m, oldOf):
    # The snapshot `snapshotOlds` took before the call's mutations.
    var root = NoSymId
    var key = ""
    var steps = 0
    if locationKey(c, oldOf, rd.args, root, key, steps, 0) and rd.olds.hasKey(key):
      v = rd.olds.getOrQuit(key)
      return true
    return false
  if constStringLen(c, m, rd, cnst):
    return true
  if offsetAccessor(c, m, rd.args, v, cnst):
    return true
  let loc = locationVarId(c, m, rd.args)
  if loc != InvalidVarId:
    v = loc
    return true
  result = false

proc pureCompare(c: var FirContext; n: Cursor; rd: Reading;
                 wasEquality: var bool): LeXplusC =
  ## Translate one comparison of the contract into `a <= b + c`. An invalid
  ## result means "not modelled", never "false".
  result = LeXplusC(a: InvalidVarId, b: VarId(0), c: createXint(0'i32))
  let xk = n.exprKind
  if xk notin {LeX, LtX, EqX}:
    # A bare truthy operand: `requires: p` on a `ref`/`ptr` means `p != nil`.
    var v = VarId(0)
    var k = createXint(0'i32)
    if pureOperand(c, n, rd, v, k) and v != VarId(0) and k == createXint(0'i32):
      result = isNotNil(v)
    return result
  wasEquality = xk == EqX
  var r = n
  r = sub(r)
  skip r # the type operand
  var va = VarId(0)
  var ka = createXint(0'i32)
  if not pureOperand(c, r, rd, va, ka): return result
  skip r
  var vb = VarId(0)
  var kb = createXint(0'i32)
  if not pureOperand(c, r, rd, vb, kb): return result
  # `va + ka <= vb + kb`  <->  `va <= vb + (kb - ka)`
  result = LeXplusC(a: va, b: vb, c: kb - ka)
  if xk == LtX:
    result.c = result.c - createXint(1'i32)

proc proveFact(c: var FirContext; fact: LeXplusC): ProofRes =
  ## Three-valued and *precise*: `Disproven` is reserved for a fact whose
  ## negation the known facts imply. Conflating "we failed to prove it" with
  ## "it is false" would make `not` unsound and would turn every contract the
  ## engine merely cannot model into a reported violation.
  if not fact.isValid: return Unprovable
  if impliesHere(c, fact): return Proven
  var neg = fact
  negateFact(neg)
  if impliesHere(c, neg): return Disproven
  result = Unprovable

proc operandInterval(c: var FirContext; n: Cursor; rd: Reading;
                     lo, hi: var xint): bool =
  ## The interval a comparison operand lies in without any flow fact: a constant
  ## (`pureOperand` with no variable part) or a bounded shape (`valueBounds`).
  var v = VarId(0)
  var k = zero()
  if pureOperand(c, n, rd, v, k) and v == VarId(0):
    lo = k
    hi = k
    result = true
  elif rd.args.len == 0 or substitutes(c, n, rd.args):
    result = valueBounds(c, argOf(c, n, rd.args, rd.own), lo, hi)
  else:
    # `m.value` of a callee's parameter `m`: `valueBounds` reads the caller's
    # scope, so it has to see the argument in place of `m` (#2643)
    var buf = createTokenBuf(16)
    addSubstituted(buf, n, rd.args)
    result = valueBounds(c, cursorAt(buf, 0), lo, hi)


proc assumableSide(c: var FirContext; e: Cursor; rd: Reading): bool =
  ## May a comparison be *assumed* with its operand `e` read mathematically?
  ## A wrapped value is not ordered with the mathematical one at all, so a
  ## wrapping `e` must be known to stay inside its type.
  let m = peelExpr(c, e, facts = rd.own)
  result = m.exprKind notin {AddX, SubX, MulX, NegX} or not typeWraps(sub(m)) or
           (rd.args.len == 0 and rd.results.len == 0 and noWrap(c, m))

proc assumableCompare(c: var FirContext; n: Cursor; rd: Reading): bool =
  ## `assumableSide` for both operands of the comparison `n`.
  let xk = n.exprKind
  if xk notin {LeX, LtX, EqX}: return true
  var r = n
  r = sub(r)
  skip r # the type operand
  let lhs = r
  skip r
  let rhs = r
  result = assumableSide(c, lhs, rd) and assumableSide(c, rhs, rd)

proc proveByIntervals(c: var FirContext; n: Cursor; rd: Reading): ProofRes =
  ## A comparison `pureCompare` cannot state as `a <= b + c`, decided by the
  ## intervals of its operands: `(n and 0xF0) shr 4 < len(HexChars)` is
  ## `0..15 < 16`.
  result = Unprovable
  let k = n.exprKind
  if k in {LeX, LtX, EqX}:
    var r = n
    r = sub(r)
    skip r # the type operand
    var aLo = zero()
    var aHi = zero()
    var bLo = zero()
    var bHi = zero()
    if operandInterval(c, r, rd, aLo, aHi):
      skip r
      if operandInterval(c, r, rd, bLo, bHi):
        case k
        of LeX:
          if aHi <= bLo: result = Proven
          elif bHi < aLo: result = Disproven
        of LtX:
          if aHi < bLo: result = Proven
          elif bHi <= aLo: result = Disproven
        else:
          if aLo == aHi and bLo == bHi and aLo == bLo: result = Proven
          elif aHi < bLo or bHi < aLo: result = Disproven

proc proveMasked(c: var FirContext; n: Cursor; rd: Reading): ProofRes =
  ## `x and m <= b` / `x and m < b` / `k <= x and m` for a mask `m` known not
  ## to be negative: `x and m` lies in `0 .. m`, so the upper question is asked
  ## about `m` and the lower one about `0`. A ring buffer indexes by
  ## `s.data[s.tail and (s.data.len - 1)]`.
  result = Unprovable
  let k = n.exprKind
  if k notin {LeX, LtX}: return
  var r = n
  r = sub(r)
  skip r # the type operand
  let leftRd = if substitutes(c, r, rd.args): plainReading() else: rd
  let left = argOf(c, r, rd.args, rd.own)
  skip r
  let rightRd = if substitutes(c, r, rd.args): plainReading() else: rd
  let right = argOf(c, r, rd.args, rd.own)
  let strict = if k == LtX: createXint(1'i64) else: zero()
  if left.exprKind == BitandX:
    var rv = VarId(0)
    var rk = zero()
    if not pureOperand(c, right, rightRd, rv, rk): return
    var d = left
    d = sub(d)
    skip d # the type operand
    for _ in 0 ..< 2:
      var mv = VarId(0)
      var mk = zero()
      if pureOperand(c, d, leftRd, mv, mk) and
          impliesHere(c, query(VarId(0), mv, mk)):
        # `m <= b - strict` is `mv + mk <= rv + rk - strict`
        if impliesHere(c, query(mv, rv, rk - mk - strict)): return Proven
      skip d
  elif right.exprKind == BitandX:
    var lv = VarId(0)
    var lk = zero()
    if not pureOperand(c, left, leftRd, lv, lk) or lv != VarId(0): return
    # `k <= x and m` holds for `k <= 0` once `m` is not negative
    if lk + strict <= zero():
      var d = right
      d = sub(d)
      skip d # the type operand
      for _ in 0 ..< 2:
        var mv = VarId(0)
        var mk = zero()
        if pureOperand(c, d, rightRd, mv, mk) and
            impliesHere(c, query(VarId(0), mv, mk)):
          return Proven
        skip d

func isLocation(v: VarId): bool {.inline.} =
  v != VarId(0) and v != InvalidVarId

proc proveIntervalVsLocation(c: var FirContext; n: Cursor; rd: Reading): ProofRes =
  ## A comparison with a bounded shape on one side and a location on the other:
  ## `i * 4 + 3 < len(b)` for `i` in `0 ..< 8` and `len(b) == 32`. Neither half
  ## of the engine sees it alone — `pureCompare` cannot state a product, and
  ## `proveByIntervals` gives a location no interval, since what bounds it is a
  ## flow fact. So the interval's far end is put to the fact engine as a
  ## question about the location: `[lo, hi] < v + k` holds iff `hi < v + k`.
  result = Unprovable
  let xk = n.exprKind
  if xk notin {LeX, LtX}: return
  let strict = if xk == LtX: createXint(1'i64) else: zero()
  var r = n
  r = sub(r)
  skip r # the type operand
  let lhs = r
  skip r
  let rhs = r
  var v = VarId(0)
  var k = zero()
  var lo = zero()
  var hi = zero()
  if pureOperand(c, rhs, rd, v, k) and v.isLocation and
      operandInterval(c, lhs, rd, lo, hi):
    # `hi <= v + k - strict`; an unbounded end makes the question NaN
    let q = query(VarId(0), v, k - hi - strict)
    if q.isValid and impliesHere(c, q): result = Proven
  elif pureOperand(c, lhs, rd, v, k) and v.isLocation and
      operandInterval(c, rhs, rd, lo, hi):
    # `v + k <= lo - strict`
    let q = query(v, VarId(0), lo - k - strict)
    if q.isValid and impliesHere(c, q): result = Proven

proc proveCond(c: var FirContext; n: Cursor; rd: Reading): ProofRes =
  case n.exprKind
  of AndX:
    var r = sub(n)
    let a = proveCond(c, r, rd)
    skip r
    result = a and proveCond(c, r, rd)
  of OrX:
    var r = sub(n)
    let a = proveCond(c, r, rd)
    skip r
    result = a or proveCond(c, r, rd)
  of NotX:
    var r = sub(n)
    if r.exprKind == NotX: return proveCond(c, sub(r), rd) # `not not x` is `x`
    result = not proveCond(c, r, rd)
    if result == Unprovable:
      # a disequality fact discharges `not (a == b)`; it never refutes `a == b`
      var wasEquality = false
      let eq = pureCompare(c, r, rd, wasEquality)
      if wasEquality and impliesNe(c.facts, eq): result = Proven
  of TrueX:
    result = Proven
  of FalseX:
    result = Disproven
  of ExprX:
    var r = n
    while r.exprKind == ExprX:
      r = sub(r) # throwaway copy; bounds the walk under vpr
      while r.hasMore and not isLastSon(r): skip r
    result = proveCond(c, r, rd)
  else:
    var wasEquality = false
    let fact = pureCompare(c, n, rd, wasEquality)
    if fact.isValid:
      result = proveFact(c, fact)
      if wasEquality and result == Proven:
        result = proveFact(c, fact.geXplusC)
    else:
      result = proveMasked(c, n, rd)
      if result == Unprovable:
        result = proveByIntervals(c, n, rd)
      if result == Unprovable:
        result = proveIntervalVsLocation(c, n, rd)
    when defined(contractLeaves):
      # `-d:contractLeaves` adds the per-conjunct verdict to `-d:contractStats`,
      # which is what tells "the index has no proven lower bound" apart from
      # "no proven upper bound" — a distinction that decides whether a site
      # wants a non-negative index *type* or a guard.
      stderr.writeLine "   LEAF " & $result & " " & asNimCode(n)

proc assumeCond(c: var FirContext; n: Cursor; rd: Reading) =
  ## Record a proposition as fact. Two callers: a routine's own `.requires` on
  ## entry to its body — every call site had to discharge it, so the body may
  ## assume it, which is what lets a precondition be passed on to an inner call
  ## that demands the same thing — and a callee's `.ensures` at the call site.
  ## `rd` says what its parameters, `result` and `old(e)` stand for here. Whatever is not modelled contributes no fact.
  case n.exprKind
  of AndX:
    var r = sub(n)
    assumeCond(c, r, rd)
    skip r
    assumeCond(c, r, rd)
  of NotX:
    var r = sub(n)
    var wasEquality = false
    var fact = pureCompare(c, r, rd, wasEquality)
    if fact.isValid and assumableCompare(c, r, rd):
      if wasEquality:
        assumeDisequality(c, fact)
      else:
        negateFact(fact)
        c.facts.add fact
  of ExprX:
    var r = n
    while r.exprKind == ExprX:
      r = sub(r)
      while r.hasMore and not isLastSon(r): skip r
    assumeCond(c, r, rd)
  else:
    var wasEquality = false
    let assumable = assumableCompare(c, n, rd)
    let fact = pureCompare(c, n, rd, wasEquality)
    if not assumable:
      discard "a wrapping operand: the comparison says nothing about its value"
    elif fact.isValid:
      c.facts.add fact
      if wasEquality:
        c.facts.add fact.geXplusC
    elif n.exprKind in {LeX, LtX}:
      # One side is not a location but has a known interval: the comparison
      # still bounds the other side. `i <= d.count - 1` with a `range`-typed
      # `count` behind a pointer says `i <= high(count) - 1`.
      let strict = if n.exprKind == LtX: createXint(1'i64) else: zero()
      var r = n
      r = sub(r)
      skip r # the type operand
      let lhs = r
      skip r
      let rhs = r
      var v = VarId(0)
      var k = zero()
      var lo = zero()
      var hi = zero()
      if pureOperand(c, lhs, rd, v, k) and v != VarId(0) and
         operandInterval(c, rhs, rd, lo, hi):
        # `v + k <= rhs <= hi`
        c.facts.add query(v, VarId(0), hi - k - strict)
      elif pureOperand(c, rhs, rd, v, k) and v != VarId(0) and
           operandInterval(c, lhs, rd, lo, hi):
        # `lo <= lhs <= v + k`
        c.facts.add query(VarId(0), v, k - lo - strict)

proc bindResultPaths(c: var FirContext; rd: var Reading;
                     resultSyms: openArray[SymId]; dest: SymId) =
  ## `len(result)` and `result.f` in an `.ensures` are paths under `result`,
  ## so they name locations under whatever `result` is bound to: the local a
  ## call's value lands in, or the routine's own `result` when its body is
  ## judged. `rd.results` maps only the bare symbol — a path keyed from the
  ## proposition's own `result` would match no location anywhere.
  if dest == NoSymId or resultSyms.len == 0: return
  var buf = createTokenBuf(1)
  buf.addSymUse dest, NoLineInfo
  let cur = cursorAt(buf, 0)
  for rs in resultSyms:
    rd.args[rs] = cur

proc verifyEnsures(c: var FirContext; resultVar: VarId; info: NifLineInfo;
                   resultSym = NoSymId) =
  ## Prove the routine's own `.ensures` where control leaves it: `result` stands
  ## for `resultVar`, `old(e)` for what `e` held on entry. A postcondition is
  ## the routine's promise to every caller, who takes it without looking; left
  ## unproven it would be a `{.assume.}` in disguise.
  if not cursorIsNil(c.p.ownEnsures) and c.p.tr.live:
    var rd = ownReading(c)
    var cond = c.p.ownEnsures
    while cond.exprKind == ExprX:
      var inner = cond
      inner = sub(inner)
      if not inner.hasMore: break
      if inner.symKind == ResultY and resultVar != InvalidVarId:
        let rs = asLocal(inner).name.symId
        rd.results[rs] = resultVar
        bindResultPaths(c, rd, [rs], resultSym)
      while inner.hasMore and not isLastSon(inner): skip inner
      cond = inner
    let res = proveCond(c, cond, rd)
    case res
    of Proven: discard
    of Disproven:
      buildErr c, info, "postcondition violated: " & asNimCode(cond)
    of Unprovable:
      # Unlike an undecided `.requires`, which keeps the run-time guard the
      # callee carries, nothing checks a postcondition at run time: every
      # caller simply assumes it. Undecided is therefore an error whatever the
      # module's contract features, exactly as for `{.assert}`.
      if ExternalProofsFeature notin c.features:
        buildErr c, info, "cannot prove postcondition: " & asNimCode(cond)

proc assumeOwnContract(c: var FirContext; n: Cursor) =
  assumeCond(c, n, plainReading())

proc assumeEnsures(c: var FirContext; call: Cursor; resultVar: VarId;
                   olds: Table[string, VarId]; resultSym = NoSymId) =
  ## A callee's `.ensures`, read at the call site with its parameters standing
  ## for the arguments and `result` for the location the call was bound to.
  ##
  ## This is how `len` states `0 <= result` without its *type* saying so —
  ## `Natural` as a return type would change what `var x = len(s)` infers, which
  ## is not a price worth paying for a fact a pragma can state directly.
  ##
  ## Only propositions the fact engine models contribute, and only what the
  ## callee actually promises: an `.ensures` is the callee's word, so it is
  ## taken at face value exactly as a `.requires` is at the other end.
  if resultVar == InvalidVarId: return
  if not call.isTagLit or call.exprKind notin CallKinds: return
  var fn = call
  fn = sub(fn)
  var fnType = skipProcTypeToParams(getType(c.typeCache, fn))
  if not fnType.isParamsTag: return

  # the proposition names the callee's parameters; bind them to the arguments
  var subst = initTable[SymId, Cursor]()
  let paramsStart = fnType
  var p = fnType
  p = sub(p)
  var arg = fn
  skip arg # past the callee
  while p.hasMore and arg.hasMore:
    let param = takeLocal(p, SkipFinalParRi)
    subst[param.name.symId] = arg
    skip arg

  fnType = paramsStart
  skip fnType # params
  skip fnType # return type
  let ens = extractPragma(fnType, EnsuresP)
  if cursorIsNil(ens) or ens.exprKind != ExprX: return

  # `(expr (result :r . . T .) <cond>)`, and the wrapper nests once per
  # sem-check of the declaration — see `finalir.forRangeAssumes`.
  var resultSyms: seq[SymId] = @[]
  var cond = ens
  while cond.exprKind == ExprX:
    var inner = cond
    inner = sub(inner)
    if not inner.hasMore: break
    if inner.symKind == ResultY:
      resultSyms.add asLocal(inner).name.symId
    while inner.hasMore and not isLastSon(inner): skip inner
    cond = inner
  if resultSyms.len == 0: return

  var rd = Reading(args: subst, results: initTable[SymId, VarId](), olds: olds)
  for rs in resultSyms:
    rd.results[rs] = resultVar
  bindResultPaths(c, rd, resultSyms, resultSym)
  assumeCond(c, cond, rd)

proc snapshotOlds(c: var FirContext; n: Cursor; rd: var Reading) =
  ## Every `old(e)` the callee's `.ensures` mentions gets a slot holding the
  ## facts `e` has *now*, before the call's mutations drop them: a copy of each
  ## fact about `e`, restated about the slot.
  var arg = default(Cursor)
  if oldArg(n, arg):
    var root = NoSymId
    var key = ""
    var steps = 0
    if locationKey(c, arg, rd.args, root, key, steps, 0) and not rd.olds.hasKey(key):
      let loc = locationVarId(c, arg, rd.args)
      let slot = derivedIdOf(c, "#old:" & key, NoSymId)
      # The slot is reused by every call: what the previous one left there may
      # be the only link between `e` and its bounds (`e == slot`, `i < slot`),
      # so it is projected out rather than dropped.
      projectOut(c.facts, slot)
      rd.olds[key] = slot
      if loc != InvalidVarId:
        let known = c.facts.len
        for i in 0 ..< known:
          let f = c.facts[i]
          if f.a == loc or f.b == loc:
            c.facts.add LeXplusC(a: (if f.a == loc: slot else: f.a),
                                 b: (if f.b == loc: slot else: f.b), c: f.c)
        # ... and that the slot *is* `e` for now, which a later join can keep
        # when the copies have taken different shapes on its two sides
        c.facts.add query(slot, loc)
        c.facts.add query(loc, slot)
  elif n.kind == TagLit:
    var r = n
    r = sub(r)
    while r.hasMore:
      snapshotOlds(c, r, rd)
      skip r

func ensuresProposition(ens: Cursor): Cursor =
  ## `(expr (result :r . . T .) <cond>)`, nested once per sem-check of the
  ## declaration: the condition inside all the wrappers.
  result = ens
  var peeling = true
  while peeling and result.exprKind == ExprX:
    var inner = result
    inner = sub(inner)
    if inner.hasMore:
      while inner.hasMore and not isLastSon(inner): skip inner
      result = inner
    else:
      peeling = false

proc checkRequires(c: var FirContext; req: Cursor; rd: Reading;
                   info: NifLineInfo): bool =
  ## Discharge the callee's `.requires` at this call site.
  ##
  ## Returns whether the contract was proven, so the call can skip the guard.
  ##
  ## By default a contract whose *negation* follows from what is known here is
  ## an error, and one the engine cannot decide is left to the runtime guard
  ## hexer emits into the callee. The asymmetry is deliberate: `seq`/`string`
  ## indexing *is* a `.requires`, and the prover carries no loop induction yet,
  ## so `var i = 0; while i < s.len: use(s[i])` cannot be proven — demanding
  ## proof everywhere would reject most ordinary code, the standard library
  ## included.
  ##
  ## `{.feature: "staticContracts".}` demands the proof, module by module, and
  ## is where the language is headed; `{.feature: "runtimeContracts".}` opts out
  ## of the static judgement entirely and wins if both are given.
  result = false
  if RuntimeContractsFeature in c.features: return
  # An obligation on a path control cannot reach is vacuous, and the facts there
  # are not merely weak but meaningless — a join on a dead path keeps *both*
  # arms of the preceding `if`, so contradictory facts hold at once and anything
  # at all can be "disproved". (A `for` falls through where its iterator runs
  # out, so a loop does not make its own continuation look dead; what is left
  # here is genuinely unreachable code.)
  if not c.p.tr.live: return
  let res = proveCond(c, req, rd)
  when defined(contractStats):
    stderr.writeLine "CONTRACT " & $res & " " & infoToStr(info) & " " & asNimCode(req)
  case res
  of Proven:
    result = true
  of Disproven:
    buildErr c, info, "contract violated: " & asNimCode(req)
  of Unprovable:
    if StaticContractsFeature in c.features:
      buildErr c, info, "cannot prove contract: " & asNimCode(req)

# --- Expression analysis ---

proc ownsNoHeap(c: var FirContext; t: Cursor; depth: int): bool

proc checkStaleElement(c: var FirContext; value: Cursor) =
  ## An element of a constructor is copied into it.
  if c.p.staleTemps.len > 0 and not ownsNoHeap(c, getType(c.typeCache, value), 0):
    checkStaleTemp c, value

proc analyseOconstr(c: var FirContext; n: var Cursor) =
  n.into:
    let objType = n
    skip n # type
    while n.hasMore:
      assert n.substructureKind == KvU
      n.into:
        assert n.isSymbol
        let expected = lookupField(c.typeCache, objType, n.symId)
        assert not cursorIsNil(expected), "could not lookup type for " & pool.symString(n.symId)
        skip n # field name
        checkNilMatch c, n, expected
        checkStaleElement c, n
        skip n # value
        if n.hasMore:
          # optional inheritance
          skip n

proc analyseArrayConstr(c: var FirContext; n: var Cursor) =
  n.into:
    let expected = n.childCursor # element type of the array
    skip n # type
    while n.hasMore:
      checkNilMatch c, n, expected
      checkStaleElement c, n
      skip n

proc analyseTupConstr(c: var FirContext; n: var Cursor) =
  n.into:
    var expected = n.childCursor # type of the first field
    skip n # type
    while n.hasMore:
      assert expected.hasMore
      let fieldType = getTupleFieldType(expected)
      var val = n
      if val.substructureKind == KvU:
        inc val # skip kv tag
        skip val # skip field name
      checkNilMatch c, val, fieldType
      checkStaleElement c, val
      skip n
      skip expected # type of the next field

proc arrayBound(c: var FirContext; n: Cursor; res: var xint): bool =
  ## A bound operand of `(arrat …)`: an integer literal, or anything the const
  ## evaluator folds — a generic array's `N` arrives here as a `const`, and an
  ## ordinal index range (`array['a'..'z', int]`) as a char.
  case n.kind
  of IntLit:
    res = createXint(n.intVal)
    result = true
  of UIntLit:
    res = createXint(n.uintVal)
    result = true
  else:
    res = foldOrdinal(c.bits, n)
    result = not res.isNaN

proc checkIndexInBounds(c: var FirContext; idx, bounds: Cursor) =
  ## `bounds` points at the `hi [lo]` operands of an `(arrat …)`.
  ##
  ## Split out of `analyseArrAt` because the two are different jobs — the walk
  ## reads the node, this judges what it read — and originally for a second
  ## reason that no longer applies: `checkInRange` takes two `xint`s and a
  ## `Cursor` by value, and marshalling three aggregates at a call that also had
  ## the walk's own cursors live was more than arkham's x64 allocator could place
  ## ("out of registers for a clobber-exposed aggregate call argument", nativenif
  ## `takeParked`). Keeping them in separate frames is still the clearer shape.
  var hi = zero()
  if not arrayBound(c, bounds, hi): return
  var lo = zero()
  var r = bounds
  skip r
  if r.hasMore and not arrayBound(c, r, lo): return
  c.obligationOpen = true
  checkInRange c, idx, lo, hi, needLo = true, needHi = true,
               reportUnprovable = StaticContractsFeature in c.features

proc analyseArrAt(c: var FirContext; pc: var Cursor; call: var CallContext) =
  ## `(arrat arr idx [hi [lo]])`. The bounds sem attached are the obligation:
  ## they are exactly what `hexer/desugar.trArrAt` turns into the
  ## `nimIcheckAB(i, lo, hi)` call, so discharging one here is discharging that
  ## call. A node carrying none indexes something unchecked (an
  ## `UncheckedArray`, a pointer) and states nothing to prove.
  ##
  ## An index that cannot be proven is not an error by itself — the bound check
  ## stays and catches it at run time — so only `{.feature: "staticContracts".}`
  ## demands the proof. An index that is *disproven* (a literal outside the
  ## range) is an error either way. That is the same three-way answer
  ## `checkRequires` gives a `.requires`, and `runtimeContracts` (which `v2`
  ## implies) opts out of the judgement here for the same reason it does there.
  ## A discharged obligation is removed from the node (`copyArrat`), so the
  ## backend emits a bound check only where one is still owed, even after
  ## inlining.
  let nodePos = cursorToPosition(c.root, pc)
  pc.into:
    # The array may have been hoisted, and the index may write what it lies in:
    # `s[0][clear(s)]` for a `seq` of arrays.
    checkStaleTemp c, pc
    traverseExpr c, pc, call            # the array operand
    let idx = pc
    traverseExpr c, pc, call            # the index
    # On a path control cannot reach the facts are not merely weak but
    # contradictory, and an obligation judged against them could report a
    # correct index as a violation. `checkRequires` bails for the same reason.
    if pc.hasMore and c.p.tr.live and RuntimeContractsFeature notin c.features:
      c.obligationOpen = false
      checkIndexInBounds c, idx, pc
      when defined(contractStats):
        stderr.writeLine "INDEX " & (if c.obligationOpen: "discharged" else: "checked") &
          " " & infoToStr(idx.info) & " " & asNimCode(idx)
      if c.obligationOpen and not c.dischargedIndexes.containsOrIncl(nodePos) and
          c.assumedSteps.len > 0:
        c.proofLog.add (ProvenIndex, nodePos)
    while pc.hasMore: skip pc

proc analyseDivMod(c: var FirContext; pc: var Cursor; call: var CallContext) =
  ## `(div T a d)` / `(mod T a d)` of an integer `T` owes `d != 0`, judged like
  ## an index (`analyseArrAt`): proven, the node gets a trailing `.`
  ## (`copyWithVerdicts`) and `hexer/desugar.trDivMod` emits no check;
  ## disproven is an error; undecided keeps the run-time check.
  let nodePos = cursorToPosition(c.root, pc)
  pc.into:
    let isInt = pc.typeKind in {IntT, UIntT}
    skip pc # the type
    traverseExpr c, pc, call
    let d = pc
    traverseExpr c, pc, call
    var v = VarId(0)
    var k = zero()
    var lo = zero()
    var hi = zero()
    let pure = pureOperand(c, d, plainReading(), v, k) and v != NilVarId
    if not isInt or not c.p.tr.live or RuntimeContractsFeature in c.features:
      discard "nothing to judge"
    elif valueBounds(c, d, lo, hi) and (zero() < lo or hi < zero()) or
        # whatever the backend's layout, a type with any size is not empty
        d.exprKind == SizeofX and zero() < getSize(d.childCursor, c.bits div 8) or
        # `d` is `v + k`, and a disequality fact says `v != -k`
        pure and v != VarId(0) and impliesNe(c.facts, query(v, VarId(0), -k)):
      if not c.dischargedIndexes.containsOrIncl(nodePos) and c.assumedSteps.len > 0:
        c.proofLog.add (ProvenIndex, nodePos)
    elif pure and v == VarId(0) and k == zero():
      buildErr c, d.info, "division by zero: '" & asNimCode(d) & "' is 0"
    elif StaticContractsFeature in c.features:
      buildErr c, d.info, "cannot prove that the divisor '" & asNimCode(d) & "' is not 0"
    while pc.hasMore: skip pc

# --- Shared globals ---
#
# A mutable global (a `gvar`; a `threadvar` is per-thread and a global `let` is
# immutable) is shared between threads, so a routine may touch it only in ways
# that cannot race: by passing it, or a field or element of it, to a `var`/`ptr`
# parameter of a `.sync` routine. That is what the atomic operations and the
# lock operations are; a `Lock` is safe to share precisely because it exports
# nothing but such operations. `.sync` itself is trusted, not checked: a lock
# implementation touches its own fields non-atomically under the very lock it
# implements. Module-level statements are exempt as module initialization is
# single threaded; `{.cast(assumeSync).}:` and `{.feature: "assumeSync".}`
# switch the check off for a block or a whole module.

proc isTrustedGlobal(c: var FirContext; s: SymId): bool =
  ## A global of a `{.feature: "assumeSync".}` module carries `(assumeSync)`.
  let local = getLocalInfo(c.typeCache, s)
  if local.kind != NoSym:
    # declared in this module: its features are `c.features`
    result = false
  else:
    let res = tryLoadSym(s)
    result = res.status == LacksNothing and
      hasPragma(asLocal(res.decl).pragmas, AssumeSyncP)

proc checkSharedAccess(c: var FirContext; pc: Cursor) =
  if c.nestedProcs > 0 and not c.assumeSync and
      AssumeSyncFeature notin c.features and
      fetchSymKind(c.typeCache, pc.symId) == GvarY and
      cursorToPosition(c.root, pc) notin c.syncArgs and
      not isTrustedGlobal(c, pc.symId):
    buildErr c, pc.info, "unsynchronized access to global variable '" &
      asNimCode(pc) & "'; pass it to a `.sync` routine or use " &
      "`{.cast(assumeSync).}`"

func sharedRootPos(c: var FirContext; arg: Cursor): int =
  ## The position of the global symbol `arg` designates as a location (`g`,
  ## `g.f`, `g[i]`, `addr g`), or -1. A deref leaves the global: `p[]` reads
  ## the pointer `p` before it reaches the shared storage.
  result = -1
  var n = arg
  while n.kind == TagLit and n.exprKind in {HaddrX, AddrX, DotX, ArratX, TupatX}:
    inc n
  if n.kind == Symbol:
    result = cursorToPosition(c.root, n)

proc hasCastAssumeSync(pragmas: Cursor): bool =
  ## Does the `(pragmas …)` of a pragma block hold `cast(assumeSync)`?
  result = false
  if not pragmas.isTagLit: return
  var n = pragmas
  n = sub(n)
  while n.hasMore:
    if n.pragmaKind == CastP:
      var inner = n
      inner = sub(inner) # past `cast`
      if inner.substructureKind == PragmasU:
        inner = sub(inner)
        while inner.hasMore:
          if inner.pragmaKind == AssumeSyncP: return true
          skip inner
    skip n

proc readTemps(c: var FirContext; n: Cursor) =
  ## `n` was analysed: the `lent` temps it names have been read, also where the
  ## analysis skips a subtree (constructor elements, `incl`).
  if n.isSymbol:
    let i = c.p.lentTemps.find(n.symId)
    if i >= 0: c.p.lentTemps.del i
  elif n.isTagLit:
    var r = sub(n)
    while r.hasMore:
      readTemps c, r
      skip r

proc traverseExpr(c: var FirContext; pc: var Cursor; call: var CallContext) =
  let start = pc
  case pc.kind
  of Symbol:
    checkSharedAccess c, pc
    let symId = pc.symId
    let x = getLocalInfo(c.typeCache, symId)
    if x.kind in {VarY, LetY, CursorY, PatternvarY, ResultY}:
      if c.p.tr.live and not isInitialized(c, symId):
        buildErr(c, pc.info, "cannot prove that " & asNimCode(pc) & " has been initialized")
        # don't report the same symbol twice from later references
        markInit(c, symId)
    inc pc
  of SymbolDef:
    # SymbolDef can appear inside type expressions embedded in expressions
    # (e.g., `proc(x: int)` within `seq[proc(x: int)]` in `@[]`). The NJVL
    # converter passes them through; simply skip them here.
    inc pc
  of UnknownToken, EofToken, ParLe, ParRi, ExtendedSuffix, LineInfoLit, DotToken, Ident, StrLit, CharLit, IntLit, UIntLit, FloatLit:
    inc pc
  of TagLit:
    case pc.exprKind
    of CallKinds:
      analyseCall c, pc, call
    of DotX:
      pc.into:
        traverseExpr c, pc, call # object
        skip pc # field name
        if pc.hasMore: skip pc # inheritance depth
        if pc.hasMore: skip pc # optional access-token string lit
    of DdotX:
      pc.into:
        wantNotNilDeref c, pc
        traverseExpr c, pc, call # object
        skip pc # field name
        if pc.hasMore: skip pc # inheritance depth
        if pc.hasMore: skip pc # optional access-token string lit
    of DerefX:
      pc.into:
        wantNotNilDeref c, pc
        traverseExpr c, pc, call
    of ArratX:
      analyseArrAt c, pc, call
    of DivX, ModX:
      analyseDivMod c, pc, call
    of OconstrX, NewobjX:
      analyseOconstr c, pc
    of AconstrX:
      analyseArrayConstr c, pc
    of TupconstrX:
      analyseTupConstr c, pc
    of CastX, ConvX, HconvX:
      let isCast = pc.exprKind == CastX
      pc.into:
        let convType = pc
        skip pc # skips type
        # A checked conversion to a `range[lo..hi]` carries the same obligation
        # as an assignment. `cast` is an unchecked escape hatch and is exempt.
        if not isCast:
          checkRangeAssign c, convType, pc
        traverseExpr c, pc, call
    of AddX, SubX, MulX, NegX:
      pc.loopInto:
        traverseExpr c, pc, call
    of SuccX, PredX:
      let op = pc
      pc.loopInto:
        traverseExpr c, pc, call
      checkSuccPred c, op
    of NilX:
      # `(nil)` / `(nil <Type>)` / `(nil <Type> <arg>)` — nil literal,
      # possibly carrying its formal type subtree (which for itertype /
      # closure-proctype contains raw param SymbolDefs that the generic
      # expression walk would mis-classify). Nothing in here can hold
      # free variables we'd want to track, so skip the whole subtree.
      skip pc
    else:
      pc.loopInto:
        traverseExpr c, pc, call
  else:
    inc pc  # ParRi/close (classic) or stray suffix (nifcore)
  if c.p.lentTemps.len > 0: readTemps c, start

type
  ArgMode = enum
    amByValue       ## a copy: it cannot alias anything the callee mutates
    amByPointer     ## immutable, but the callee reads it through a pointer
    amForwardedMut  ## a `var` parameter or a `var T` result passed on to a
                    ## `var`/`out` formal

proc isResultTemp(c: FirContext; n: Cursor): bool {.inline.} =
  n.isSymbol and n.symId in c.p.inlineVars

proc hoistedFrom(c: var FirContext; n: Cursor): Cursor =
  ## The expression the location `n` was hoisted from, without the hidden
  ## addresses and dereferences around it.
  result = n
  var guard = 0
  while guard < 64:
    if result.isSymbol and result.symId in c.p.inlineVars:
      result = c.p.inlineVars.getOrQuit(result.symId)
    elif result.isTagLit and result.exprKind in {HaddrX, HderefX}:
      result = result.childCursor
    else:
      break
    inc guard

proc holdsType(c: var FirContext; t, target: Cursor; owned, atPointer: bool;
               seen: var HashSet[SymId]): bool

proc partsHoldType(c: var FirContext; t, target: Cursor; owned, atPointer: bool;
                   seen: var HashSet[SymId]): bool =
  ## `holdsType` for what a value of type `t` is made of.
  result = false
  if t.isSymbol:
    if seen.containsOrIncl(t.symId): return false
    var decl = default(Cursor)
    if c.moduleTypes.hasKey(t.symId):
      decl = c.moduleTypes.getOrQuit(t.symId)
    else:
      let sym = tryLoadSym(t.symId)
      if sym.status != LacksNothing or sym.decl.symKind != TypeY: return true
      decl = sym.decl
    let td = asTypeDecl(decl)
    var hasDestroy = owned
    var p = td.pragmas
    if p.isTagLit:
      p = sub(p)
      while p.hasMore:
        if p.isTagLit and p.cursorTagId == TagId(DestroyH): hasDestroy = true
        skip p
    result = holdsType(c, td.body, target, hasDestroy, atPointer, seen)
  elif t.isTagLit:
    case t.typeKind
    of RefT:
      result = holdsType(c, t.childCursor, target, false, true, seen)
    of PtrT:
      result = owned and holdsType(c, t.childCursor, target, owned, true, seen)
    of ArrayT, UarrayT, DistinctT, SinkT, LentT, MutT, OutT:
      result = holdsType(c, t.childCursor, target, owned, false, seen)
    of TupleT:
      var f = sub(t)
      while f.hasMore and not result:
        result = holdsType(c, getTupleFieldType(f), target, owned, false, seen)
        skip f
    of ObjectT:
      var f = sub(t)
      if f.kind != DotToken:
        result = atPointer or holdsType(c, f, target, owned, false, seen)
      skip f
      while f.hasMore and not result:
        result = partsHoldType(c, f, target, owned, false, seen)
        skip f
    else:
      if isLocal(t.symKind):
        result = holdsType(c, asLocal(t).typ, target, owned, false, seen)
      elif t.substructureKind in {CaseU, OfU, ElseU, StmtsU}:
        # a section of a variant object
        var f = sub(t)
        if t.substructureKind == OfU: skip f # the labels
        while f.hasMore and not result:
          result = partsHoldType(c, f, target, owned, false, seen)
          skip f

proc holdsType(c: var FirContext; t, target: Cursor; owned, atPointer: bool;
               seen: var HashSet[SymId]): bool =
  ## Can a value of type `t` hold one of type `target`, in its own storage or in
  ## a heap block it owns? A `ptr` owns its block inside a type with a
  ## `=destroy` (`owned`), like the buffer of a `seq`. `atPointer`: `t` is what a
  ## pointer refers to, so it may be a derived object that holds more.
  ## Conservative: a type that does not load can.
  result = sameTrees(t, target) or
    partsHoldType(c, t, target, owned, atPointer, seen)

proc canNest(c: var FirContext; loc: Cursor): bool =
  ## Can the location `loc` lie within another one of its type, like a node of a
  ## tree within its parent?
  let t = skipModifier(getType(c.typeCache, loc))
  var seen = initHashSet[SymId]()
  result = partsHoldType(c, t, t, false, false, seen)

proc resultPathsOf(c: var FirContext; fnSym: SymId): seq[string]

proc pathsTo(c: var FirContext; n: Cursor; param: SymId;
             temps: Table[SymId, Cursor]; depth: int): seq[string] =
  ## The selections that lead from the parameter `param` to the location `n`, one
  ## string for each way a call on the path may go. An index is not told apart
  ## from another. Empty if `n` is not such a location, or not understood.
  result = @[]
  if depth > 32: return
  var step = ""
  var inner = default(Cursor)
  if n.isSymbol:
    if n.symId == param: return @[""]
    if not temps.hasKey(n.symId): return
    inner = temps.getOrQuit(n.symId)
  elif n.isTagLit:
    inner = n.childCursor
    case n.exprKind
    of HaddrX, HderefX: discard "adds nothing"
    of ConvKinds: skip inner # type
    of BaseobjX:
      skip inner # type
      skip inner # intlit
    of DotX, DdotX, TupatX:
      var field = inner
      skip field
      if n.exprKind == DdotX: step = "^;"
      if field.isSymbol: step.add pool.symString(field.symId)
      elif field.isIntLit: step.add $field.intVal
      else: return
      step.add ';'
    of ArratX, AtX: step = "[];"
    of PatX: step = "^;[];"
    of DerefX: step = "^;"
    of CallKinds:
      if not inner.isSymbol: return
      let callee = inner.symId
      skip inner
      if not inner.hasMore: return
      let own = resultPathsOf(c, callee)
      if own.len == 0: return
      for p in pathsTo(c, inner, param, temps, depth+1):
        for q in own: result.add p & q
      return
    else: return
  else: return
  for p in pathsTo(c, inner, param, temps, depth+1): result.add p & step

proc collectResults(n: Cursor; resultSym: var SymId; temps: var Table[SymId, Cursor];
                    values: var seq[Cursor]) =
  ## What the routine body `n` returns, and the temps these expressions may name.
  if not n.isTagLit: return
  if n.symKind == ResultY:
    resultSym = sub(n).symId
  elif n.stmtKind == AsgnS:
    let dest = n.childCursor
    if dest.isSymbol and dest.symId == resultSym:
      var val = dest
      skip val
      values.add val
  elif n.stmtKind == RetS:
    let val = n.childCursor
    if not (val.isSymbol and val.symId == resultSym): values.add val
  else:
    if n.symKind in {LetY, VarY, CursorY}:
      let l = asLocal(n)
      if hasPragma(l.pragmas, InlineP): temps[l.name.symId] = l.val
    var r = sub(n)
    while r.hasMore:
      collectResults(r, resultSym, temps, values)
      skip r

proc resultPathsOf(c: var FirContext; fnSym: SymId): seq[string] =
  ## The places within its first argument that a call to `fnSym` may return,
  ## read off the body: `@["data;^;[];"]` for `seq.[]`. Empty if they are not
  ## known, which includes a routine that calls itself and one that moves a
  ## pointer along.
  const MaxPaths = 32
  if c.resultPaths.hasKey(fnSym): return c.resultPaths.getOrQuit(fnSym)
  c.resultPaths[fnSym] = @[] # for a call to itself
  result = @[]
  var decl = default(Cursor)
  if c.moduleRoutines.hasKey(fnSym):
    decl = c.moduleRoutines.getOrQuit(fnSym)
  else:
    let s = tryLoadSym(fnSym)
    if s.status != LacksNothing or not isRoutine(s.decl.symKind): return
    decl = s.decl
  if decl.symKind notin {ProcY, FuncY, ConverterY}: return
  let r = asRoutine(decl, SkipInclBody)
  if cursorIsNil(r.params) or not r.params.isParamsTag: return
  var p = sub(r.params)
  if not p.hasMore or cursorIsNil(r.body): return
  let first = takeLocal(p, SkipFinalParRi)
  if first.typ.typeKind == SinkT: return # may be assigned to
  var resultSym = NoSymId
  var temps = initTable[SymId, Cursor]()
  var values: seq[Cursor] = @[]
  collectResults r.body, resultSym, temps, values
  for v in values:
    let paths = pathsTo(c, v, first.name.symId, temps, 0)
    if paths.len == 0: return @[]
    for q in paths:
      if q notin result: result.add q
    if result.len > MaxPaths: return @[]
  c.resultPaths[fnSym] = result

proc resultsAreApart(c: var FirContext; fnSym: SymId): bool =
  ## Do two calls of `fnSym` with the same first argument return the same place or
  ## two that do not contain each other? `s[i]` does. A search that descends into
  ## a tree may return a node and its parent.
  let paths = resultPathsOf(c, fnSym)
  result = paths.len > 0
  for i in 0 ..< paths.len:
    for j in 0 ..< paths.len:
      if i != j and paths[j].startsWith(paths[i]): return false

proc sameOrApart(c: var FirContext; a, b: Cursor): bool =
  ## Are the locations `a` and `b`, reached from the same place, either one and
  ## the same or without common storage? So it is for two values of one type that
  ## cannot hold itself: `s[i]` and `s[j]`.
  if not sameTrees(skipModifier(getType(c.typeCache, a)),
                   skipModifier(getType(c.typeCache, b))):
    result = false
  elif not canNest(c, a):
    result = true
  elif a.isTagLit and b.isTagLit and a.exprKind in CallKinds and b.exprKind in CallKinds:
    let f = a.childCursor
    let g = b.childCursor
    result = f.isSymbol and g.isSymbol and f.symId == g.symId and
             resultsAreApart(c, f.symId)
  else:
    result = false

proc samePart(c: var FirContext; a, b: Cursor; nests: bool): bool =
  ## Do `a` and `b` select the same part of a value, up to an index, like `s[i]`
  ## and `s[j]`? Then neither lies within the other, and a write to one leaves
  ## the storage of the other in place: `swap(s[i], s[j])` is fine. `nests`: the
  ## type of the location can hold itself, so it takes more than the name of a
  ## routine to tell that two of its results are such parts.
  let x = hoistedFrom(c, a)
  let y = hoistedFrom(c, b)
  if x.isSymbol or y.isSymbol:
    result = x.isSymbol and y.isSymbol and x.symId == y.symId
  elif not x.isTagLit or not y.isTagLit or x.exprKind != y.exprKind:
    result = false
  else:
    var p = x.childCursor
    var q = y.childCursor
    case x.exprKind
    of CallKinds:
      result = p.isSymbol and q.isSymbol and p.symId == q.symId and
               (not nests or resultsAreApart(c, p.symId))
      skip p # fn
      skip q
      result = result and p.hasMore and q.hasMore and samePart(c, p, q, nests)
    of DotX, DdotX, TupatX:
      result = samePart(c, p, q, nests)
      skip p
      skip q
      result = result and sameSelection(x, y)
    of ArratX, AtX, PatX, DerefX:
      result = samePart(c, p, q, nests)
    else:
      result = false

proc sameElement(c: var FirContext; a, b: Cursor): bool =
  ## Are `a` and `b` certainly one location, like `s[0]` and `s[0]`?
  let x = hoistedFrom(c, a)
  let y = hoistedFrom(c, b)
  if not x.isTagLit or not y.isTagLit:
    result = sameTrees(x, y)
  elif x.exprKind != y.exprKind:
    result = false
  else:
    var p = x.childCursor
    var q = y.childCursor
    case x.exprKind
    of CallKinds:
      result = p.isSymbol and q.isSymbol and p.symId == q.symId
      skip p # fn
      skip q
      result = result and p.hasMore and q.hasMore and sameElement(c, p, q)
      skip p
      skip q
      # an index that is computed may come out different the second time
      while result and p.hasMore and q.hasMore:
        let i = hoistedFrom(c, p)
        result = not i.isTagLit and sameTrees(i, hoistedFrom(c, q))
        skip p
        skip q
      result = result and p.hasMore == q.hasMore
    of DotX, DdotX, TupatX:
      result = sameElement(c, p, q) and sameSelection(x, y)
    of DerefX:
      result = sameElement(c, p, q)
    else:
      result = false

proc nextToEachOther(c: var FirContext; a, b: Cursor): bool =
  ## Are the arguments `a` and `b` taken for two parts side by side, like
  ## `s[i]` and `s[j]`?
  result = isResultTemp(c, a) and samePart(c, a, b, canNest(c, a)) and
           not sameElement(c, a, b)

proc borrowCheckForCall(c: var FirContext; args: Cursor; modes: seq[ArgMode]) =
  ## `modes[i]` is how argument `i` is passed. A forwarded `var` parameter is
  ## already a location and so carries no `(haddr …)`: it is just as mutable
  ## as one that does. An argument past the formals counts as by pointer.
  var muts: seq[Cursor] = @[]
  var imms: seq[Cursor] = @[]
  var n = args
  var i = 0
  while n.hasMore:
    let isMut = n.exprKind == HaddrX
    # Validate borrowable path for haddr arguments (call-scoped borrows)
    let mode = if i < modes.len: modes[i] else: amByPointer
    if mode == amForwardedMut:
      if borrowMode(c, n).isTracked:
        muts.add n
    elif isMut:
      let inner = n.childCursor
      if borrowMode(c, inner) == NotBorrowable:
        buildErr c, n.info, "cannot borrow from '" & asNimCode(inner) &
          "': path is not borrowable; use 'addr' to override or a temporary move"
      else:
        muts.add inner
    elif mode == amByPointer:
      # An inline temp passed by value is the callee's own copy, not the
      # location it was hoisted from.
      if borrowMode(c, n, follow = false).isTracked:
        imms.add n

    skip n
    inc i
  # Check aliasing: a mutable argument must not overlap with any other argument:
  for i in 0 ..< muts.len:
    for j in 0 ..< imms.len:
      if overlaps(c, muts[i], true, imms[j], false) and
          not nextToEachOther(c, muts[i], imms[j]):
        buildErr c, muts[i].info, "mutable argument aliases with immutable parameter"
        break
  # Mutable argument must not overlap with any other mutable argument:
  for i in 0 ..< muts.len:
    for j in 0 ..< muts.len:
      if i != j and overlaps(c, muts[i], true, muts[j], true) and
          not nextToEachOther(c, muts[i], muts[j]):
        buildErr c, muts[i].info, "mutable argument aliases with mutable parameter"
        break

proc ownsNoHeap(c: var FirContext; t: Cursor; depth: int): bool =
  ## Is a bitwise copy of `t` independent of the original? A `string` or a
  ## `ref` passed by value is still a view of the caller's heap block, which a
  ## mutation of the original may free. Conservative: anything not understood
  ## owns heap.
  result = false
  if depth > 8: return false
  if t.isSymbol:
    var decl = default(Cursor)
    if c.moduleTypes.hasKey(t.symId):
      decl = c.moduleTypes.getOrQuit(t.symId)
    else:
      let sym = tryLoadSym(t.symId)
      if sym.status == LacksNothing and sym.decl.symKind == TypeY: decl = sym.decl
    if not cursorIsNil(decl):
      let td = asTypeDecl(decl)
      var hasDestroy = false
      var p = td.pragmas
      if p.isTagLit:
        p = sub(p)
        while p.hasMore:
          if p.isTagLit and p.cursorTagId == TagId(DestroyH): hasDestroy = true
          skip p
      result = not hasDestroy and ownsNoHeap(c, td.body, depth+1)
    return
  case t.typeKind
  of IntT, UIntT, FloatT, BoolT, CharT, EnumT, HoleyEnumT, RangetypeT,
     PtrT, PointerT, CstringT, SetT:
    result = true
  of DistinctT:
    result = ownsNoHeap(c, t.childCursor, depth+1)
  of ArrayT:
    result = ownsNoHeap(c, t.childCursor, depth+1)
  of TupleT:
    var f = t
    f = sub(f)
    result = true
    while result and f.hasMore:
      result = ownsNoHeap(c, getTupleFieldType(f), depth+1)
      skip f
  of ObjectT:
    var f = t
    f = sub(f)
    if f.kind != DotToken: return false # inheritance: a derived value may own more
    skip f
    result = true
    while result and f.hasMore:
      if isLocal(f.symKind):
        let fld = takeLocal(f, SkipFinalParRi)
        result = ownsNoHeap(c, fld.typ, depth+1)
      else:
        result = false # `case` of a variant object and the like
  else:
    result = false

proc passedByPointer(c: var FirContext; param: Local; forced: bool): bool =
  ## Can the callee's view of this immutable parameter be changed by a
  ## mutation through another argument? Yes when it reads the caller's storage
  ## through a pointer, and also for a copy that shares the caller's heap
  ## block. A plain-data copy cannot alias anything.
  let t = param.typ
  # a `sink` parameter receives a copy or the moved value: its own either way
  result = forced or t.typeKind != SinkT and
           (t.typeKind in {LentT, VarargsT} or isViewType(t) or
            passByConstRef(t, param.pragmas, c.bits div 8) or
            not ownsNoHeap(c, t, 0))

proc checkMovedOut(c: var FirContext; value: Cursor; action: string;
                   temps: seq[SymId]; held: bool) =
  ## Storing `value` or passing it to a `sink` parameter may move the locations
  ## it is built from: `comb(takeLent(x), (if c: q else: x))` while a hoisted
  ## call still borrows `x` (`temps`), or under a borrow `flow.borrows` holds
  ## (`held`). A constructor's elements are checked only against `temps`: the
  ## duplifier sees later reads of a held borrow and copies an element (#3051),
  ## but not reads through a hoisted temp.
  if temps.len == 0 and not held:
    discard "nothing is borrowed by a hoisted call"
  elif value.exprKind in {OconstrX, NewobjX, NewrefX, AconstrX, TupconstrX}:
    var e = value.childCursor
    skip e # the type
    while e.hasMore:
      if e.substructureKind == KvU:
        var v = e.childCursor
        skip v # the field
        checkMovedOut c, v, action, temps, false
      else:
        checkMovedOut c, e, action, temps, false
      skip e
  elif value.exprKind in {DotX, TupatX, ArratX} and value.childCursor.exprKind in
      {OconstrX, NewobjX, NewrefX, AconstrX, TupconstrX}: # `W(r: x).r`
    checkMovedOut c, value.childCursor, action, temps, false
  elif borrowMode(c, value).isTracked:
    let typ = getType(c.typeCache, value)
    if not isTrivial(c.lifter[], typ): # a bitwise copy moves nothing
      checkBorrowConflict(c, value, value.info, action, temps, held)

proc analyseCallArgs(c: var FirContext; n: var Cursor; call: var CallContext) =
  let callCursor = n
  let tt = getType(c.typeCache, n)
  var fnType = skipProcTypeToParams(tt)
  if not fnType.isParamsTag:
    # No signature to analyse against: the callee is an `(err ...)` a previous
    # phase left behind (`derefs` replaces a rejected call with one), so its
    # "type" has no params/pragmas slots to walk. The error is already
    # reported; walk the subtree and leave the rest to it. Same guard
    # `analyseCall` above already applies before reading `noreturn`.
    traverseExpr c, n, call # the `fn` itself
    while n.hasMore: traverseExpr c, n, call
    return
  var fnPragmas = fnType
  skip fnPragmas # params
  skip fnPragmas # return type
  let isSync = hasPragma(fnPragmas, SyncP)
  traverseExpr c, n, call # the `fn` itself
  let paramsStart = fnType
  var byRefFirst = firstParamPassedByRef(fnType)
  fnType = sub(fnType)
  var paramMap = initTable[SymId, Cursor]()
  # Collect argument paths for aliasing check
  let args = n
  var needsBorrowCheck = false
  var modes: seq[ArgMode] = @[]
  var mutatedRoots: seq[SymId] = @[]
  var viewRoots: seq[SymId] = @[]
  var mutatesUnknown = false
  var heldTemps: seq[SymId] = @[] # `lent` temps an earlier argument passes on
  var forwarded: seq[Cursor] = @[] # `var` parameters passed on to a `var` one
  while n.hasMore:
    if not fnType.hasMore:
      # All formal params consumed but args remain (e.g. varargs that were
      # consumed without a matching VarargsT param, or similar edge cases).
      # Traverse remaining args for their side effects.
      while n.hasMore:
        traverseExpr c, n, call
      break
    let previousFormalParam = fnType
    let param = takeLocal(fnType, SkipFinalParRi)
    # The argument *tree*, not its position: the contract is discharged by
    # substituting it for the parameter below. Saved before `traverseExpr`
    # advances `n`; the input buffer is never rewritten, so the cursor stays
    # valid for the rest of the call.
    paramMap[param.name.symId] = n
    modes.add(if passedByPointer(c, param, byRefFirst): amByPointer else: amByValue)
    byRefFirst = false
    let pk = param.typ.typeKind
    # A copy (a `sink` or plain-data parameter) does not keep the borrow.
    if modes[^1] == amByPointer and extractSymId(n) in c.p.lentTemps:
      heldTemps.add extractSymId(n)
    # Save arg info before traverseExpr advances n
    let isMut = n.exprKind == HaddrX
    # Validate borrowable path for haddr arguments (call-scoped borrows)
    if isMut:
      var inner = n
      inc inner # skip haddr tag
      needsBorrowCheck = true
    if pk == OutT:
      let s = extractSymId(n)
      if s != NoSymId:
        markInit(c, s)
    elif pk == VarargsT:
      fnType = previousFormalParam
    # An argument bound to a `var`/`out` parameter may come back changed. The
    # Final IR marks that with an `(unknown …)` after the call, but only for an
    # argument that had to take its address here: a `var` parameter *forwarded*
    # to another one already is a location and picks up no `(haddr …)`, so
    # `proc f(s: var string) = s.setLen(n); s[0] = 'x'` went on believing
    # whatever was known about `s`. The formal parameter is right here, so
    # judge by it rather than by the shape of the argument.
    if pk in {MutT, OutT}:
      let root = writtenRoot(c, n)
      let argSym = extractSymId(n)
      if argSym != NoSymId:
        let argInfo = getLocalInfo(c.typeCache, argSym)
        if isParamLike(argInfo.kind) and isVarOpenArray(c, argInfo.typ) and
            not isVarOpenArray(c, param.typ):
          buildErr c, n.info, "`" & pool.symString(argSym).split('.')[0] &
            "` is a `var openArray` parameter: only its elements may change, " &
            "and a `var` of another type could replace it"
      # The `(unknown …)` that would check this mutation against the active
      # borrows is missing for a forwarded location too, so check it here. A
      # `var openArray` formal is exempt: only its elements can change, and
      # those never move the storage a view points into.
      if not isMut and not isVarOpenArray(c, param.typ):
        let tracked = borrowMode(c, n).isTracked
        if tracked:
          checkBorrowConflict(c, n, n.info)
        # ... and against the other arguments of this call: a forwarded
        # parameter or the temp that holds a `var T` result (`s[i]`).
        if n.kind == Symbol and tracked and
            (n.symId in c.p.inlineVars or
             isParamLike(getLocalInfo(c.typeCache, n.symId).kind)):
          needsBorrowCheck = true
          modes[modes.len-1] = amForwardedMut
          forwarded.add n
      if root != NoSymId and isVarOpenArray(c, param.typ) and
          plainLocationVarId(c, n) == getVarId(c, root):
        # a view passed as a view: its length stays
        viewRoots.add root
      elif root != NoSymId:
        mutatedRoots.add root
      elif (let viaResult = varResultRoot(c, n); viaResult != NoSymId):
        mutatedRoots.add viaResult
      else:
        mutatesUnknown = true
    elif pk == SinkT:
      # The callee may free what it is given, like an assignment to `n` would,
      # under a borrow or a `lent` temp not read yet or passed on before.
      checkMovedOut c, n, "passed to a 'sink' parameter", heldTemps & c.p.lentTemps, true
    if pk in {MutT, OutT} or modes[^1] in {amByPointer, amForwardedMut} or
        pk == SinkT and not ownsNoHeap(c, param.typ.childCursor, 0):
      checkStaleTemp c, n
    checkNilMatch c, n, param.typ
    # Binding an argument to a `range[lo..hi]` parameter is the same narrowing
    # as an assignment to one; the callee is proven from the declared type, so
    # the obligation is the caller's (#2856). Sigmatch only matched the base type.
    if pk notin {MutT, OutT, VarargsT}:
      checkRangeAssign c, param.typ, n
    let syncRoot = if isSync and pk in {MutT, OutT, PtrT, PointerT}: sharedRootPos(c, n)
                   else: -1
    if syncRoot >= 0: c.syncArgs.incl syncRoot
    traverseExpr c, n, call
    if syncRoot >= 0: c.syncArgs.excl syncRoot
  # What an outer call still reads through a hoisted temp may change here.
  # The temps this call reads itself are gone from `lentTemps` by now, and a
  # location with a `(haddr …)` is judged at the `(unknown …)` that follows.
  for f in forwarded: noteStaleTemps c, f, f.info
  if needsBorrowCheck and not c.features.contains(LenientAliasingFeature):
    borrowCheckForCall c, args, modes
  while fnType.hasMore: skip fnType
  fnType = paramsStart; skip fnType
  skip fnType # skip return type
  # now we have the pragmas:
  let req = extractPragma(fnType, RequiresP)
  var rd = Reading(args: paramMap, results: initTable[SymId, VarId](),
                   olds: initTable[string, VarId]())
  if not cursorIsNil(req):
    # A precondition is judged on the state at *entry*, so this must run before
    # the mutation below invalidates it.
    if checkRequires(c, req, rd, callCursor.info) and callCursor.kind == Symbol and
        routineSplits(c, callCursor.symId):
      let pos = cursorToPosition(c.root, callCursor)
      if not c.provenCalls.containsOrIncl(pos) and c.assumedSteps.len > 0:
        c.proofLog.add (ProvenCall, pos)
  # So is every `old(e)` of the postcondition.
  let ens = extractPragma(fnType, EnsuresP)
  if not cursorIsNil(ens):
    snapshotOlds c, ens, rd
  # `inc i` *shifts* what is known about `i`; it does not erase it. Without
  # this every `inc` in a loop threw away the bounds the guard had just
  # established, which is most of what makes hand-written index code
  # unprovable.
  var stepLoc = InvalidVarId
  var delta = createNaN()
  var stepArg = default(Cursor)
  var mayWrap = false
  var isStep = stepCallAt(c, callCursor, stepLoc, delta, stepArg, mayWrap) and
               not delta.isNaN
  if isStep:
    variableChangedByDiff(c.facts, stepLoc, delta)
    call.stepped = stepLoc
  elif stepLoc != InvalidVarId and not cursorIsNil(stepArg):
    # `inc(i, L)` with an `L` the facts bound: `i` moves within that range
    var lo = createNaN()
    var hi = createNaN()
    operandRange(c, stepArg, lo, hi)
    if not lo.isNaN or not hi.isNaN:
      var info = default(StepInfo)
      discard stepOf(c, extractSymId(callCursor), info)
      if info.isSub:
        swap lo, hi
        lo = -lo
        hi = -hi
      variableMovedWithin(c.facts, stepLoc, lo, hi)
      call.stepped = stepLoc
      isStep = true
  for root in mutatedRoots:
    if isStep and getVarId(c, root) == stepLoc:
      # the step above described this write exactly
      invalidateDerivedFrom(c, root)
    else:
      invalidateFactsAbout(c.facts, getVarId(c, root))
      invalidateDerivedFrom(c, root)
  if mutatesUnknown:
    invalidateAllDerived(c)
  for root in viewRoots:
    invalidateViewElements(c, root)
  for root in viewRoots: call.views.add root
  # A routine without a result states its postcondition about its `var`
  # parameters alone, and nothing binds the call to a location for
  # `assumeEnsures` to read it at: it is taken here, after the mutations it
  # describes. `[]=` promising `s.len == old(s.len)` is what keeps a write loop
  # provable.
  if not cursorIsNil(ens):
    var retType = paramsStart
    skip retType
    if retType.isDotToken or retType.typeKind == VoidT:
      assumeCond c, ensuresProposition(ens), rd
      for root in mutatedRoots: call.ensured.add root
  call.olds = rd.olds

proc analyseCall(c: var FirContext; n: var Cursor; call: var CallContext) =
  # A `{.noreturn.}` callee (e.g. `quit`, an out-of-range raiser) does not fall
  # through. Mark the path dead after it, so a sibling branch that assigns
  # `result` is correctly seen as the only way out (matches nj.nim, which emits
  # a leave after noreturn calls). The init-set on this dead path contributes to
  # no exit, exactly as a `raise`/`return` would.
  var isNoReturn = false
  var named: seq[SymId] = @[]
  let barrier = isBarrierCall(c.typeCache, n, c.p.aliasInits, named)
  n.into: # call instruction
    block:
      var pragmas = skipProcTypeToParams(getType(c.typeCache, n))
      if pragmas.isParamsTag:
        skip pragmas # params
        skip pragmas # return type
        isNoReturn = hasPragma(pragmas, NoreturnP)
    analyseCallArgs(c, n, call)
  if barrier and not c.rereading: forgetShared(c, named)
  if isNoReturn:
    c.p.tr.live = false

# --- Assignment fact tracking ---

proc addAsgnFact(c: var FirContext; fact: LeXplusC) =
  if fact.isValid:
    c.facts.add fact
    c.facts.add fact.geXplusC
    # `x = y`: `x` is as nil as `y`
    if fact.c != zero(): discard "not a copy"
    elif implies(c.facts, isNotNil(fact.b)): c.facts.add isNotNil(fact.a)
    elif implies(c.facts, isNil(fact.b)): c.facts.add isNil(fact.a)
    if c.declaredRange.hasKey(fact.b):
      # `var n = c.bufLen` of a `range[0..63]` field: `n` starts out in that
      # range, as a flow fact of its own that a join can keep
      let r = c.declaredRange.getOrQuit(fact.b)
      c.facts.add query(VarId(0), fact.a, -(r.lo + fact.c))
      c.facts.add query(fact.a, VarId(0), r.hi + fact.c)

proc addBoundFacts(c: var FirContext; dest: VarId; value: Cursor) =
  ## A value `rightHandSide` cannot state as `b + c` may still have a known
  ## interval (`valueBounds`); the location it is stored in then lies in it.
  var lo = zero()
  var hi = zero()
  if valueBounds(c, value, lo, hi):
    c.facts.add query(VarId(0), dest, -lo)
    c.facts.add query(dest, VarId(0), hi)
  # a mask can bound it more tightly than the interval of a conversion around
  # it does: `int(h and mask)`
  var v = peelExpr(c, value, facts = true)
  var top = createNaN()
  if v.exprKind in {ConvX, HconvX}:
    # ... where the mask fits the conversion's type, which then keeps the value
    var d = v
    d = sub(d)
    var tLo = zero()
    if integerTypeBounds(c.bits, arithType(d), tLo, top):
      skip d
      v = peelExpr(c, d, facts = true)
  if v.exprKind == BitandX:
    # `x and m` lies in `0..m` for a mask `m` known not to be negative: the
    # `hash and high(data)` every hash table starts its probe with.
    let rd = plainReading()
    var r = v
    r = sub(r)
    skip r # the type operand
    for _ in 0 ..< 2:
      var mv = VarId(0)
      var mk = zero()
      if pureOperand(c, r, rd, mv, mk) and mv != VarId(0) and
          impliesHere(c, query(VarId(0), mv, mk)) and
          (top.isNaN or impliesHere(c, query(mv, VarId(0), top - mk))):
        # every such operand bounds it: `a.len and high(b)` is below both
        c.facts.add query(VarId(0), dest, zero())
        c.facts.add query(dest, mv, mk)
      skip r

proc cannotBeNil(c: var FirContext; n: Cursor): bool {.inline.} =
  let t = getType(c.typeCache, n)
  result = markedAs(t, NotnilU) or isNonNilExpr(c, n)

proc storeTargetType(c: var FirContext, n: Cursor): Cursor {.inline.} =
  var target = n
  if target.exprKind in {AddrX, HaddrX}:
    inc target
  result = getType(c.typeCache, target)

const HookPrefixes = ["=destroy", "=wasMoved", "=trace", "=copy", "=sink", "=dup", "=cellop"]

proc isHookProc(symId: SymId): bool =
  ## A type-bound hook, hand-written (`=wasMoved.0.m`) or synthesized by the
  ## lifter (`=dup_SFoo0m.0.m`). Their bodies run on memory that is not in a
  ## valid state: `=wasMoved` *produces* the moved-from state, `=destroy` and
  ## `=trace` *observe* it, and the lifter drops the nilability annotation from
  ## a hook's own signature (see `lifter.addParamType`) so that one hook serves
  ## both `ref T` and `ref T notnil`. Nil-checking a store inside such a body
  ## asks the impossible of it.
  let name = pool.symBasename(symId)
  if name.len == 0 or name[0] != '=': return false
  for p in HookPrefixes:
    if name.startsWith(p): return true
  result = false

proc checkStoreNilMatch(c: var FirContext; value: Cursor; expected: Cursor) {.inline.} =
  if not c.p.inHook:
    checkNilMatch c, value, expected

# --- Final-IR-specific traversal ---

proc sumWithBoundedTerm(c: var FirContext; value: Cursor; dest: VarId): bool =
  ## `x = y + d` or `x = y - d` for a location `y` and a `d` the facts bound
  ## (either end may be open). With `y` being `x` itself that moves what is
  ## known about `x` rather than erasing it (`variableMovedWithin`); otherwise
  ## `x` lies within `d` of `y`. `x = d + y` is the same sum: both orientations
  ## of a `+` contribute, so the facts do not depend on the operands' order.
  result = false
  let v = peelExpr(c, value)
  if v.exprKind notin {AddX, SubX}: return
  if not noWrap(c, v): return
  var r = v
  r = sub(r)
  skip r # the type operand
  let first = r
  skip r
  let second = r
  var ys: array[2, VarId] = [InvalidVarId, InvalidVarId]
  var los: array[2, xint] = [createNaN(), createNaN()]
  var his: array[2, xint] = [createNaN(), createNaN()]
  let orientations = if v.exprKind == AddX: 2 else: 1
  for i in 0 ..< orientations:
    let y = plainLocationVarId(c, if i == 0: first else: second)
    if y == InvalidVarId or y == VarId(0): continue
    var lo = createNaN()
    var hi = createNaN()
    operandRange(c, if i == 0: second else: first, lo, hi)
    if lo.isNaN and hi.isNaN: continue
    if v.exprKind == SubX:
      swap lo, hi
      lo = -lo
      hi = -hi
    if y == dest:
      variableMovedWithin(c.facts, dest, lo, hi)
      return true
    ys[i] = y
    los[i] = lo
    his[i] = hi
    result = true
  if result:
    projectOut(c.facts, dest)
    for i in 0 ..< orientations:
      if ys[i] != InvalidVarId:
        if not los[i].isNaN: c.facts.add query(ys[i], dest, -los[i])  # y + lo <= x
        if not his[i].isNaN: c.facts.add query(dest, ys[i], his[i])   # x <= y + hi

proc locationIsComputed(c: var FirContext; n: Cursor): bool =
  ## Whether the address of the location `n` is read from memory rather than
  ## fixed by its root: `s[i]` goes through the seq's data pointer, `r.f`
  ## through the ref. xelim hoists such a destination (`(var x (inline) (mut T)
  ## ([] s i))`) before the right-hand side runs, so the address is taken first.
  result = false
  if n.isSymbol:
    let s = n.symId
    if s in c.p.inlineVars:
      let init = c.p.inlineVars.getOrQuit(s)
      result = locationIsComputed(c, init)
  elif n.isTagLit:
    case n.exprKind
    of DerefX, DdotX, PatX, AtX, CallKinds:
      result = true
    of DotX, TupatX, ArratX, HaddrX, HderefX:
      result = locationIsComputed(c, n.childCursor)
    of ConvKinds, BaseobjX:
      var r = n
      inc r
      skip r # type
      result = locationIsComputed(c, r)
    else:
      discard

proc collectMutatedArgs(c: var FirContext; n: Cursor; dest: var seq[Cursor]) =
  ## The paths `n` may mutate through a `var`/`out` argument of a call it
  ## contains, looking through the inline temps the calls were hoisted into.
  if n.isSymbol:
    let s = n.symId
    if s in c.p.inlineVars:
      let init = c.p.inlineVars.getOrQuit(s)
      collectMutatedArgs(c, init, dest)
  elif n.isTagLit and n.exprKind in CallKinds:
    var arg = n.childCursor
    var fnType = skipProcTypeToParams(getType(c.typeCache, arg))
    collectMutatedArgs(c, arg, dest)
    skip arg # fn
    if fnType.isParamsTag:
      fnType = sub(fnType)
    while arg.hasMore:
      var pk = NoType
      if fnType.isTagLit and fnType.hasMore:
        let previousFormalParam = fnType
        let param = takeLocal(fnType, SkipFinalParRi)
        pk = param.typ.typeKind
        if pk == VarargsT: fnType = previousFormalParam
      if arg.exprKind == HaddrX:
        dest.add arg.childCursor
      elif pk in {MutT, OutT}:
        dest.add arg
      collectMutatedArgs(c, arg, dest)
      skip arg
  elif n.isTagLit:
    var r = n.childCursor
    while r.hasMore:
      collectMutatedArgs(c, r, dest)
      skip r

proc stateValue(c: var FirContext; loc: VarId; value: Cursor) =
  ## What `loc` holds once it is given the pure `value`: `loc == v + k` for
  ## `v + k`, else whatever interval the value is known to lie in.
  var src = VarId(0)
  var k = zero()
  if pureOperand(c, value, plainReading(), src, k):
    if src != loc: addAsgnFact c, query(loc, src, k)
  elif not sumWithBoundedTerm(c, value, loc):
    addBoundFacts c, loc, value

proc isValueObject(c: var FirContext; typ: Cursor): bool =
  ## An object or tuple held by value, without overlapping fields: a copy of
  ## it is a copy of each field, and no alias writes those behind our back.
  var t = default(Cursor)
  result = typeBody(c, typ, t) and t.typeKind in {ObjectT, TupleT} and
    not hasOverlappingFields(c, typ)

proc readsSym(n: Cursor; s: SymId): bool =
  ## Does the subtree `n` mention the symbol `s` anywhere?
  if n.kind == Symbol:
    result = n.symId == s
  elif n.kind == TagLit:
    result = false
    var it = n
    it.into:
      while it.hasMore and not result:
        result = readsSym(it, s)
        skip it
      while it.hasMore: skip it
  else:
    result = false

proc keyFieldLocations(c: var FirContext; root: SymId; key: string; typ: Cursor;
                       depth: int) =
  ## Gives the integral fields of the value object of type `typ` keyed `key`
  ## locations of their own, nested value objects included. A parameter's
  ## fields are otherwise keyed only once something reads them, so a copy
  ## `result = o` would have no field of `o` to carry over.
  if depth > MaxLocationDepth or not isValueObject(c, typ): return
  var t = default(Cursor)
  discard typeBody(c, typ, t)
  var f = t
  f = sub(f)
  skip f # the inheritance slot
  var iter = initObjFieldIter()
  while nextField(iter, f):
    let field = takeLocal(f, SkipFinalParRi)
    if field.kind in {FldY, GfldY}:
      let fieldKey = key & "." & $uint32(field.name.symId)
      if arithType(field.typ).typeKind in {IT, UT, CT, BoolT, EnumT, OnumT, AnumT}:
        discard derivedIdOf(c, fieldKey, root)
      else:
        keyFieldLocations(c, root, fieldKey, field.typ, depth+1)
    else:
      skip f

proc addFieldFacts(c: var FirContext; root: SymId; key: string; value: Cursor;
                   depth = 0) =
  ## What storing `value` into the location keyed `key` says about the fields
  ## under it, as derived locations of `root`: `x = T(f: v)` gives
  ## `x.f == v`, and `x = y` gives `x.p == y.p` for every field path `p` of
  ## `y` known so far. The caller has invalidated what was derived from `root`.
  if depth > MaxLocationDepth: return
  let v = peelExpr(c, value)
  if v.exprKind == OconstrX:
    var n = v
    n.into:
      if isValueObject(c, n):
        skip n # the type
        while n.hasMore:
          if n.substructureKind == KvU:
            var kv = n
            kv.into:
              if kv.isSymbol:
                let fieldKey = key & "." & $uint32(kv.symId)
                skip kv # the field
                let loc = derivedIdOf(c, fieldKey, root)
                stateValue c, loc, kv
                addFieldFacts c, root, fieldKey, kv, depth+1
              while kv.hasMore: skip kv
          skip n
      else:
        while n.hasMore: skip n
  else:
    let src = extractSymId(v)
    if src != NoSymId and src != root and isValueObject(c, getType(c.typeCache, v)):
      let srcKey = "v" & $uint32(src)
      keyFieldLocations(c, src, srcKey, getType(c.typeCache, v), depth)
      let known = c.derivedRoots.len # the loop adds `root`'s own paths
      for i in 0 ..< known:
        let k = c.derivedKeys[i]
        if c.derivedRoots[i] == src and k.len > srcKey.len and
            k[srcKey.len] == '.' and k.startsWith(srcKey):
          let loc = derivedIdOf(c, key & k.substr(srcKey.len), root)
          addAsgnFact c, query(loc, VarId(FirstDerivedVarId - i), zero())

proc storeFieldFacts(c: var FirContext; root: SymId; value: Cursor) =
  ## The fields of a value stored into the plain variable `root`, as locations
  ## of their own. A value that reads `root` is left alone: in `x = T(a: x.b)`
  ## the `x.b` of the value is the old one, and the location of that name
  ## already stands for the new one.
  if not readsSym(value, root):
    addFieldFacts c, root, "v" & $uint32(root), value

proc checkDestAliasesValue(c: var FirContext; dest: Cursor; value: Cursor) =
  ## `s[0].x = grow(s)`: the address of `s[0]` is taken before `grow` runs, so
  ## when `grow` reallocates `s` the store goes to freed memory.
  if borrowMode(c, dest) != HasAddr and locRootSym(c, dest) != NoSymId and
      locationIsComputed(c, dest):
    var mutated: seq[Cursor] = @[]
    collectMutatedArgs(c, value, mutated)
    for m in mutated:
      if overlaps(c, dest, true, m, true):
        buildErr c, dest.info, "the right-hand side may mutate '" & asNimCode(locRootSym(c, m)) &
          "', which the destination's address was taken from; " &
          "assign the right-hand side to a temporary first"
        break

proc invalidateStoreTo(c: var FirContext; n: Cursor) =
  ## A write to `d.count` (or through a pointer) must drop what is known about
  ## the derived locations it can reach. Attributing it to a root is the common
  ## case; when we cannot, every derived location is suspect. A tuple
  ## destination `(x, o.f) = v` writes each of its elements.
  if n.exprKind == TupconstrX:
    var e = n.childCursor
    skip e # the tuple type
    while e.hasMore:
      invalidateStoreTo(c, e)
      skip e
    return
  let destRoot = writtenRoot(c, n)
  let viaResult = varResultRoot(c, n)
  if viaResult != NoSymId:
    invalidateFactsAbout(c.facts, getVarId(c, viaResult))
    invalidateDerivedFrom(c, viaResult)
  elif isElementWrite(n):
    discard
  elif destRoot != NoSymId:
    invalidateFactsAbout(c.facts, getVarId(c, destRoot))
    invalidateWrittenPath(c, n, destRoot)
  else:
    invalidateAllDerived(c)

proc checkLetStore(c: var FirContext; symId: SymId; info: NifLineInfo) =
  ## A `let` is assigned once. A `for` binder is marked initialized at the
  ## `for`, so its binding (tuple unpacking, a closure iterator's resume) is
  ## not a reassignment. Sem already rejected a source-level `x = …` on it.
  if getLocalInfo(c.typeCache, symId).kind in {LetY, GletY, TletY} and
      symId notin c.forBinders and isInitialized(c, symId):
    c.buildErr info, "invalid reassignment to `let` variable"

proc markTupleDestInit(c: var FirContext; n: Cursor) =
  ## A tuple destination `(x, (y, o.f)) = v` assigns each of its elements: a
  ## variable named there is initialized from now on.
  if n.exprKind != TupconstrX: return
  var e = n.childCursor
  skip e # the tuple type
  while e.hasMore:
    let s = extractSymIdForStore(e)
    if s != NoSymId:
      checkLetStore(c, s, e.info)
      markInit(c, s)
    else: markTupleDestInit(c, e)
    skip e

proc storeValue(c: var FirContext; n: var Cursor; valueStart, valueFacts, rhs: Cursor;
                call: var CallContext) =
  ## The store half of an assignment, after its value has been analysed: `n`
  ## is the destination and is left past it. `valueFacts` is the value as the
  ## fact rules read it (`normalizedArith`), `valueStart` as everything else
  ## does. Shared by `(asgn …)` and by `inc`/`dec`, which store `succ`/`pred`.
  ## `rhs` is what runs after the destination's address is taken: the value of
  ## an `asgn`, the step of an `inc`/`dec` (nil without one). The destination
  ## copy inside `succ`/`pred` is the destination itself, not a right-hand side.
  if c.assumedSteps.len > 0:
    # `i = i ± k`, a step the loop's pre-scan may have assumed not to wrap
    let destLoc = plainLocationVarId(c, n)
    if destLoc in c.assumedSteps:
      let v = peelExpr(c, valueFacts)
      if v.exprKind in {AddX, SubX} and not noWrap(c, v): c.brokenSteps.incl destLoc

  # Check borrow conflicts for the destination
  if borrowMode(c, n).isTracked:
    checkBorrowConflict(c, n, n.info)
    noteStaleTemps c, n, n.info
  if not cursorIsNil(rhs) and not c.features.contains(LenientAliasingFeature):
    checkDestAliasesValue(c, n, rhs)
  checkEscapingBorrow(c, valueStart, locRootSym(c, n))
  # A write to a shared variable or through a pointer is a barrier, once the
  # destination itself is accounted for.
  let written = writtenRootOf(c.typeCache, n, c.p.aliasInits)

  # Now handle the destination (a Symbol; the NJVL `(v symId version)` form
  # is no longer produced, see the `VV` branch of `traverseStmt`)
  let destSymId = extractSymIdForStore(n)
  # `outer = toOpenArray(a)` rebinds what `outer` aliases, exactly as the
  # `let outer = toOpenArray(a)` form does in `traverseLocal`. `result` is
  # included: it is never `kill`ed, so the scope-exit check below cannot judge
  # it (`checkEscapingBorrow` above has the final say on that), but the borrow
  # it holds lasts until the proc returns, and `result = toOpenArray(s); s.add x`
  # would hand the caller a view into reallocated storage. Globals and `var`
  # parameters stay out: a global is shared storage this analysis does not
  # follow, and a `var openArray` parameter cannot be replaced at all.
  if destSymId != NoSymId and
     (destSymId == c.p.resultSym or not outlivesProc(c, destSymId)) and
     canCarryBorrow(c, valueStart):
    # What the value carries is asked *before* the destination's own borrow
    # ends: `a = toOpenArray(a, 1, 2)` is derived from `a` itself, so `a` keeps
    # what it borrowed instead of ending up borrowing from itself.
    let carried = borrowsCarriedBy(c, valueStart)
    var fromItself = false
    for b in carried:
      if locRootSym(c, b.loc) == destSymId: fromItself = true
    if not fromItself:
      endBorrow(c, destSymId)
      for b in carried:
        if borrowMode(c, b.loc).isTracked:
          var b = b
          b.borrower = destSymId
          c.p.flow.borrows.incl b
  if destSymId != NoSymId:
    let symId = destSymId
    if n.kind == Symbol: checkSharedAccess c, n
    checkLetStore(c, symId, n.info)
    let x = getLocalInfo(c.typeCache, symId)
    if isParamLike(x.kind) and isVarOpenArray(c, x.typ):
      c.buildErr n.info, "a `var openArray` parameter cannot be replaced; only its elements can change"

    var fact = query(getVarId(c, symId), InvalidVarId, createXint(0'i32))
    markInit(c, symId)
    # Overwriting the variable invalidates every location derived from it:
    # after `s = other`, nothing is known about `s.len` any more.
    invalidateDerivedFrom(c, symId)

    # Check for not-nil type match
    let expected = storeTargetType(c, n)
    checkStoreNilMatch c, valueStart, expected
    checkRangeAssign c, expected, valueStart

    # Try to extract facts from the value
    var valueForFact = valueFacts
    c.rereading = true
    let hasRhs = rightHandSide(c, valueForFact, fact, call)
    c.rereading = false
    if hasRhs:
      if fact.a == fact.b:
        variableChangedByDiff(c.facts, fact.a, fact.c)
      else:
        projectOut(c.facts, fact.a)
        addAsgnFact c, fact
    elif not sumWithBoundedTerm(c, valueFacts, fact.a):
      projectOut(c.facts, fact.a)
      addBoundFacts c, fact.a, valueFacts

    # Check if the rhs is known to be not nil
    if (valueStart.exprKind == NewobjX and c.p.procCanRaise) or cannotBeNil(c, valueStart):
      c.facts.add isNotNil(fact.a)
    else:
      # Also check: the destination type might have notnil (e.g. proctype)
      if markedAs(expected, NotnilU):
        # The nil-match check already passed, so the value is non-nil
        c.facts.add isNotNil(fact.a)

    # The (re)assigned location again holds an in-range value; the fact
    # bookkeeping above may have invalidated its range facts, so restore them.
    seedRangeFacts c, symId, expected
    # The fields of a constructed or copied value, as locations of their own.
    storeFieldFacts c, symId, valueStart
    # ... and whatever the callee promised about what it just returned.
    assumeEnsures c, valueStart, getVarId(c, symId), call.olds, symId
    if written.barrier: forgetShared(c, [written.sym])

    skip n
  else:
    let expected = storeTargetType(c, n)
    checkStoreNilMatch c, valueStart, expected
    checkRangeAssign c, expected, valueStart
    let destLoc = plainLocationVarId(c, n)
    invalidateStoreTo(c, n)
    if destLoc != InvalidVarId:
      # ... and then record what the write established, so that
      # `d.count = n` proves `d.count == n` for the guard that follows.
      var fact = query(destLoc, InvalidVarId, createXint(0'i32))
      var valueForFact = valueFacts
      c.rereading = true
      let hasRhs = rightHandSide(c, valueForFact, fact, call)
      c.rereading = false
      if hasRhs and fact.a != fact.b:
        addAsgnFact c, fact
    markTupleDestInit c, n
    traverseExpr c, n, call
    if written.barrier: forgetShared(c, [written.sym])

proc traverseAsgn(c: var FirContext; n: var Cursor; call: var CallContext) =
  ## Handle `(asgn dest value)`. The value is the second operand but the first
  ## thing that runs, so it is analysed first; `n` stays on the destination.
  let asgnStart = n
  n = sub(n)
  var value = n
  skip value
  let valueStart = value
  traverseExpr c, value, call
  let temps = c.p.lentTemps
  checkMovedOut c, valueStart, "moved", temps, false
  storeValue c, n, valueStart, normalizedArith(c, valueStart), valueStart, call
  n = asgnStart; skip n

proc traverseIncDec(c: var FirContext; n: var Cursor; call: var CallContext) =
  ## `(inc T x y?)` is `x = succ(x, y)`, `dec` is `pred`: the `succ` owes `T`'s
  ## range where the `inc` is written, and the store shifts what is known about
  ## `x` by the step. `x` is analysed once, as the destination.
  let start = n
  var r = n
  r = sub(r)
  let typ = r
  skip r
  let dest = r
  skip r
  let hasStep = r.hasMore
  let step = r
  if dest.kind == Symbol:
    # `inc x` reads `x`; a non-symbol destination is read by `storeValue`
    var d = dest
    traverseExpr c, d, call
  if hasStep:
    var st = step
    traverseExpr c, st, call
  var buf = createTokenBuf(16)
  buf.addParLe((if start.stmtKind == IncS: SuccX else: PredX), start.info)
  buf.addSubtree typ
  buf.addSubtree dest
  if hasStep: buf.addSubtree step
  buf.addParRi()
  let value = cursorAt(buf, 0)
  checkSuccPred c, value
  var d = dest
  storeValue c, d, value, normalizedArith(c, value),
             (if hasStep: step else: default(Cursor)), call
  n = start; skip n

# --- Exit-summary plumbing (drives the journaled FlowTracker over c.p.flow) ---
#
# Every leave/bind/branch operation now goes through the `FlowTracker`, which
# journals the whole `FlowState` (init-set + facts) in place: a leave snapshots
# the state at its exit key, a bind joins the accumulated exit state back into
# fall-through, and an `ite`/`case`/`try` checkpoints once and rolls back rather
# than copying the state per branch.

proc collectLoopInvariants(n: Cursor; dest: var seq[Cursor]) =
  ## The `(invariant cond)` statements of the loop whose body is `n`, not those
  ## of a loop nested in it. Sem allows them only at the start of a loop body.
  if n.finalIrKind == InvariantV:
    dest.add n
  elif n.isTagLit and n.finalIrKind != LoopV and n.stmtKind != ForS and
      not isRoutine(n.symKind):
    var it = n
    it.into:
      while it.hasMore:
        collectLoopInvariants(it, dest)
        skip it

proc judgeInvariant(c: var FirContext; inv: Cursor; where: string) =
  ## Proves the condition of `(invariant cond)` here: on entry to its loop or
  ## at a back-edge. On a path control cannot reach the claim is vacuous.
  if c.p.tr.live:
    var cond = inv
    cond = sub(cond)
    let res = proveCond(c, cond, ownReading(c))
    case res
    of Proven: discard
    of Disproven:
      buildErr c, inv.info, "loop invariant violated " & where & ": " & asNimCode(cond)
    of Unprovable:
      if ExternalProofsFeature notin c.features:
        buildErr c, inv.info, "cannot prove loop invariant " & where & ": " & asNimCode(cond)

proc assumeInvariants(c: var FirContext) =
  ## The induction hypothesis: at the head of the loop every invariant holds,
  ## because it held on entry and every back-edge re-established it.
  # moved out for the loop: `assumeCond` takes all of `c`
  var invariants = move c.loopInvariants
  for inv in invariants:
    var cond = inv
    cond = sub(cond)
    assumeCond(c, cond, ownReading(c))
  c.loopInvariants = move invariants

proc leaveToLabel(c: var FirContext; label: SymId) = gotoLabel(c.p.tr, c.p.flow, label)
proc leaveToReturn(c: var FirContext) = gotoReturn(c.p.tr, c.p.flow)
proc leaveToRaise(c: var FirContext) = gotoRaise(c.p.tr, c.p.flow)
proc leaveToContinue(c: var FirContext) =
  # the back-edge: every invariant of the loop has to hold again here
  var invariants = move c.loopInvariants # `judgeInvariant` takes all of `c`
  for inv in invariants: judgeInvariant(c, inv, "at the end of an iteration")
  c.loopInvariants = move invariants
  gotoContinue(c.p.tr, c.p.flow)

proc traverseIte(c: var FirContext; n: var Cursor) =
  ## `(ite cond then else)`. Each arm is analyzed under the condition's polarity;
  ## the tracker merges the fall-through state (inits + facts) by liveness — a
  ## branch that always leaves drops out, unifying guard-clause and if-else
  ## style. The state is journaled, so a branch costs O(writes), not a copy.
  var call = freshCall()
  let iteStart = n # skip ite/itec tag
  n = sub(n)

  # Split before the condition facts so they belong to the then-branch's delta
  # (the then-branch runs under `assume(cond)`); `commitThen` rolls them back.
  # `assert false` and `when`-style constants reach here as a literal condition.
  # Without judging it, the arm that cannot run is analysed as reachable, and
  # `assert false` at the end of a proc stops looking like the dead end it is.
  var constCond = -1   # -1 unknown, 0 always false, 1 always true
  block:
    var probe = n
    var negations = 0
    while probe.exprKind == NotX:
      inc negations
      probe = sub(probe)
    if probe.exprKind == TrueX: constCond = 1
    elif probe.exprKind == FalseX: constCond = 0
    if constCond >= 0 and (negations and 1) == 1:
      constCond = 1 - constCond

  var b = splitBranch(c.p.tr, c.p.flow)
  # `analyseCondition` states what the *true* path knows and hands back what the
  # false path knows; only it can tell the two apart (`a != b` is the case where
  # all the knowledge sits on the false path).
  var condFactsList: seq[LeXplusC] = @[]
  var condNe: seq[LeXplusC] = @[]
  let cond = n
  discard analyseCondition(c, n, condFactsList, condNe, call)
  if c.p.lentTemps.len > 0: readTemps c, cond

  # then-branch (under assume(c)):
  let liveBeforeThen = c.p.tr.live
  if constCond == 0: c.p.tr.live = false
  traverseStmt c, n, call
  # `commitThen` captures the then-branch (its init delta, facts, and exits) and
  # rolls `c.p.flow` back to the split baseline — which drops the condition facts,
  # since the split was taken before them.
  commitThen(c.p.tr, c.p.flow, b)

  # else-branch (under assume(¬c)):
  if constCond == 1: c.p.tr.live = false
  elif constCond == 0: c.p.tr.live = liveBeforeThen
  for f in condFactsList:
    c.facts.add f
  for f in condNe:
    c.facts.addNe f
  if n.isDotToken:
    inc n
  else:
    traverseStmt c, n, call
  # `mergeBranches` joins the then-branch (in `b`) with the current else-branch,
  # merging both the init-set and the facts; a leaving arm drops out.
  mergeBranches(c.p.tr, c.p.flow, b)

  n = iteStart; skip n

# --- Loop induction ---
#
# A loop body is walked once but runs many times, so a fact established ahead of
# the loop holds only on the first iteration. Dropping all of them is sound and
# was what this used to do — but it also threw away the one thing the everyday
# counting loop depends on:
#
#   var i = 0
#   while i < s.len:      # `i < s.len` comes from the guard
#     use(s[i])           # `0 <= i` has to come from somewhere
#     inc i
#
# `0 <= i` *is* a loop invariant, because every write to `i` in the body moves
# it up. So instead of forgetting everything the body writes, classify each
# written location as increasing / decreasing / unknown and keep exactly the
# facts that no such movement can break: in `a <= b + c`, `a` may only go down
# and `b` may only go up. That is the whole rule, and it is what makes strict
# contract checking usable on hand-written loops.

func initLoopWrites(): LoopWrites =
  LoopWrites(kinds: initTable[VarId, IvKind](), nonNeg: initHashSet[VarId](),
             namedBy: initTable[SymId, int](), assumed: initHashSet[VarId](),
             pendingStep: InvalidVarId)

func joinIv(a, b: IvKind): IvKind =
  ## What two writes in the same body jointly guarantee. Raising a non-negative
  ## value keeps it non-negative, so `inc` and `shr` in one loop still leave
  ## `0 <= v` standing; nothing else survives a disagreement.
  if a == b: a
  elif a in {ivIncreasing, ivNonNegative} and b in {ivIncreasing, ivNonNegative}:
    ivNonNegative
  else: ivUnknown

func noteWrite(w: var LoopWrites; v: VarId; kind: IvKind) =
  if v == InvalidVarId or v == VarId(0): return
  if w.kinds.hasKey(v):
    w.kinds[v] = joinIv(w.kinds.getOrDefault(v), kind)
  else:
    w.kinds[v] = kind

func noteDerivedOf(c: var FirContext; w: var LoopWrites; root: SymId; keep: VarId) =
  ## Writing a location disturbs everything derived from the same root: after
  ## `s = other`, `s.len` is anyone's guess — unless the write is a call whose
  ## `.ensures` says otherwise (`w.preserved`).
  for i in 0 ..< c.derivedRoots.len:
    if c.derivedRoots[i] == root:
      let v = VarId(FirstDerivedVarId - i)
      if v != keep and v notin w.preserved: noteWrite(w, v, ivUnknown)

proc preservedLocations(c: var FirContext; cond: Cursor; subst: Table[SymId, Cursor];
                        res: var seq[VarId]) =
  ## The locations the conjuncts of `cond` shaped `e == old(e)` state unchanged.
  case cond.exprKind
  of AndX:
    var r = cond
    r = sub(r)
    preservedLocations(c, r, subst, res)
    skip r
    preservedLocations(c, r, subst, res)
  of EqX:
    var r = cond
    r = sub(r)
    skip r # the type operand
    let lhs = r
    skip r
    var oldOf = default(Cursor)
    var plain = lhs
    if oldArg(argOf(c, lhs, subst), oldOf): plain = r
    elif not oldArg(argOf(c, r, subst), oldOf): plain = default(Cursor)
    if not cursorIsNil(plain):
      let a = locationVarId(c, plain, subst)
      if a != InvalidVarId and a == locationVarId(c, oldOf, subst):
        res.add a
  else:
    discard

proc preservedByEnsures(c: var FirContext; call: Cursor): seq[VarId] =
  ## The locations a call's `.ensures` states unchanged: every conjunct shaped
  ## `e == old(e)`, with the parameters standing for the arguments.
  result = @[]
  var fn = call
  fn = sub(fn)
  # A declared routine, read from its declaration: this runs as the loop is
  # pre-scanned, before the locals of the body are known to the type cache, and
  # only a declared routine carries an `.ensures` anyway.
  var fnType = default(Cursor)
  let fnSym = extractSymId(fn)
  if fnSym != NoSymId:
    let routine = tryLoadSym(fnSym)
    if routine.status == LacksNothing and isRoutine(routine.decl.symKind):
      fnType = asRoutine(routine.decl).params
  if not cursorIsNil(fnType) and fnType.isParamsTag:
    var subst = initTable[SymId, Cursor]()
    var p = fnType
    p = sub(p)
    var arg = fn
    skip arg # past the callee
    while p.hasMore and arg.hasMore:
      let param = takeLocal(p, SkipFinalParRi)
      subst[param.name.symId] = arg
      skip arg
    skip fnType # params
    skip fnType # return type
    let ens = extractPragma(fnType, EnsuresP)
    if not cursorIsNil(ens):
      preservedLocations(c, ensuresProposition(ens), subst, result)

proc stepOfValue(c: var FirContext; w: LoopWrites; destLoc: VarId;
                 value: Cursor; mayWrap: var bool): IvKind =
  ## `dest = dest ± k` written out, the form a loop that does not go through
  ## `inc` takes.
  result = ivUnknown
  if cursorIsNil(value): return
  let v = peelExpr(c, value)
  if v.exprKind in {ShrX, AshrX, BitandX}:
    # `v = v shr k` keeps `v >= 0` (given it held), and `v = v and k` makes it
    # so outright for a non-negative mask. Neither is monotone.
    var b = v
    b = sub(b)
    skip b # the type operand
    if plainLocationVarId(c, b) != destLoc: return
    skip b
    var k = createNaN()
    case b.kind
    of IntLit: k = createXint(b.intVal)
    of UIntLit: k = createXint(b.uintVal)
    else: k = foldOrdinal(c.bits, b)
    if not k.isNaN and k >= zero(): result = ivNonNegative
    return
  if v.exprKind notin {AddX, SubX}: return
  var r = v
  r = sub(r)
  # a wrapping `+` is monotone only if it does not wrap, and the pre-scan has
  # no facts of the iteration to rule that out: short of the destination's
  # declared range, it is assumed (`assumedSteps`)
  let opType = r
  let wraps = typeWraps(r)
  skip r # the type operand
  var operand = r
  skip r
  var konst = r
  if plainLocationVarId(c, operand) != destLoc:
    if v.exprKind == SubX: return
    # `dest = k + dest` is the same step written the other way round
    swap operand, konst
    if plainLocationVarId(c, operand) != destLoc: return
  var k = createNaN()
  case konst.kind
  of IntLit: k = createXint(konst.intVal)
  of UIntLit: k = createXint(konst.uintVal)
  else: k = foldOrdinal(c.bits, konst)
  if k.isNaN:
    # Not a constant, but a value the body declared as non-negative moves the
    # destination just as monotonically.
    let kv = plainLocationVarId(c, konst)
    if not wraps and kv != InvalidVarId and kv in w.nonNeg:
      return if v.exprKind == SubX: ivDecreasing else: ivIncreasing
    return ivUnknown
  if wraps and not declaredStepFits(c, opType, destLoc,
                                    if v.exprKind == SubX: -k else: k):
    mayWrap = true
  result = directionOf(v.exprKind == SubX, k)

proc noteWriteTo(c: var FirContext; w: var LoopWrites; dest: Cursor; value: Cursor) {.nimcall.} =
  if dest.exprKind == TupconstrX:
    # `(x, y) = v`: each element gets a value nothing here follows
    var e = dest.childCursor
    skip e # the tuple type
    while e.hasMore:
      noteWriteTo(c, w, e, default(Cursor))
      skip e
    return
  if isElementWrite(dest): return
  let root = writtenRoot(c, dest)
  if root == NoSymId:
    w.opaque = true
    return
  let loc = plainLocationVarId(c, dest)
  # The pre-scan runs before the body's locals are registered: the type of a
  # path rooted at one of them cannot be asked for yet, so such a write stays
  # coarse.
  if loc != InvalidVarId and dest.exprKind == DotX and
     getLocalInfo(c.typeCache, root).kind != NoSym and
     storedLocation(c, dest) == dest:
    # the `invalidateWrittenPath` rule: what lies under the field, not its siblings
    let destKey = c.derivedKeys[FirstDerivedVarId - int(loc)]
    for i in 0 ..< c.derivedRoots.len:
      let v = VarId(FirstDerivedVarId - i)
      if c.derivedRoots[i] == root and v != loc and v notin w.preserved and
         keyUnder(c.derivedKeys[i], destKey):
        noteWrite(w, v, ivUnknown)
  else:
    noteDerivedOf(c, w, root, loc)
  if loc == InvalidVarId:
    noteWrite(w, getVarId(c, root), ivUnknown)
    return
  var mayWrap = false
  let kind = stepOfValue(c, w, loc, value, mayWrap)
  noteWrite(w, loc, kind)
  if mayWrap: w.assumed.incl loc
  if loc != getVarId(c, root):
    # Writing `d.count` says nothing about `d` itself, but nil-ness and the
    # like are keyed on the root, so stay conservative there.
    noteWrite(w, getVarId(c, root), ivUnknown)

func noteBarrier(w: var LoopWrites; named: openArray[SymId]) =
  inc w.barriers
  var seen: seq[SymId] = @[]
  for s in named:
    if s != NoSymId and s notin seen:
      seen.add s
      w.namedBy.mgetOrPut(s, 0) += 1

proc noteStoreBarrier(c: var FirContext; w: var LoopWrites; dest: Cursor) =
  let written = writtenRootOf(c.typeCache, dest, c.p.aliasInits)
  if written.barrier: noteBarrier(w, [written.sym])

proc scanLoopWrites(c: var FirContext; n: var Cursor; w: var LoopWrites) =
  if not n.isTagLit:
    skip n
    return
  if n.finalIrKind == KillV:
    if killIsBarrier(c, n): noteBarrier(w, [])
    skip n
    return
  if n.stmtKind == YldS: noteBarrier(w, []) # runs the caller's loop body
  if n.stmtKind in {IncS, DecS}:
    # `inc x, y` writes `x = x + y`: a step whose direction the value tells
    let start = n
    var r = n
    r = sub(r)
    let typ = r
    skip r
    let dest = r
    skip r
    var buf = createTokenBuf(16)
    buf.addParLe((if start.stmtKind == IncS: AddX else: SubX), start.info)
    buf.addSubtree typ
    buf.addSubtree dest
    if r.hasMore: buf.addSubtree r
    else: buf.addIntLit(1, start.info)
    buf.addParRi()
    # the destination and the step are evaluated before the store: a call in
    # either writes what a call statement does
    var ops = dest
    while ops.hasMore: scanLoopWrites(c, ops, w)
    w.preserved.setLen 0
    noteStoreBarrier(c, w, dest)
    noteWriteTo(c, w, dest, cursorAt(buf, 0))
    w.pendingStep = InvalidVarId
    n = start; skip n
    return
  if n.stmtKind == AsgnS:
    var r = n
    r = sub(r)
    let dest = r
    skip r
    let value = r
    # the destination and the value are evaluated before the store: a call in
    # either writes what a call statement does
    n.into:
      while n.hasMore: scanLoopWrites(c, n, w)
    w.preserved.setLen 0
    noteStoreBarrier(c, w, dest)
    noteWriteTo(c, w, dest, value)
    w.pendingStep = InvalidVarId
    return
  if n.finalIrKind == UnknownV:
    var r = n
    r = sub(r)
    if w.pendingStep != InvalidVarId and plainLocationVarId(c, r) == w.pendingStep:
      discard "the step call right before it already said which way this moves"
    else:
      noteWriteTo(c, w, r, default(Cursor))
    w.pendingStep = InvalidVarId
    w.preserved.setLen 0
    skip n
    return
  if n.exprKind in CallKinds:
    w.preserved.setLen 0
    block:
      var named: seq[SymId] = @[]
      if isBarrierCall(c.typeCache, n, c.p.aliasInits, named): noteBarrier(w, named)
    var stepLoc = InvalidVarId
    var delta = createNaN()
    var mayWrap = false
    if stepCall(c, n, stepLoc, delta, mayWrap):
      noteWrite(w, stepLoc, directionOfDelta(delta))
      if mayWrap: w.assumed.incl stepLoc
      w.pendingStep = stepLoc
      skip n
      return
    w.preserved = preservedByEnsures(c, n)
    var fnOf = n
    fnOf = sub(fnOf)
    var params = default(Cursor)
    let fnSym = extractSymId(fnOf)
    if fnSym != NoSymId:
      let routine = tryLoadSym(fnSym)
      if routine.status == LacksNothing and isRoutine(routine.decl.symKind):
        params = asRoutine(routine.decl).params
    # A `var`/`out` argument that is already a location takes no `(haddr …)`
    # and so gets no `(unknown …)` — see `analyseCallArgs`. Judged by the
    # formal parameter where the callee is known: a `var openArray` passed on
    # to a plain `openArray` is a bare symbol too, and writes nothing.
    var r = n
    r = sub(r)
    skip r # the callee
    var formal = default(Cursor)
    if not cursorIsNil(params) and params.isParamsTag:
      formal = params
      formal = sub(formal)
    while r.hasMore:
      var writes = true
      var viewFormal = false
      if not cursorIsNil(formal):
        if formal.hasMore:
          let param = takeLocal(formal, SkipFinalParRi)
          writes = param.typ.typeKind in {MutT, OutT}
          viewFormal = isVarOpenArray(c, param.typ)
      let sym = if r.isSymbol: r.symId else: NoSymId
      if viewFormal:
        # a view passed as a view keeps its length, through the `(unknown …)`
        # that follows the call too
        let viewRoot = extractSymId(r)
        if viewRoot != NoSymId:
          for i in 0 ..< c.derivedRoots.len:
            if isViewLen(c, i, viewRoot): w.preserved.add VarId(FirstDerivedVarId - i)
      if writes and sym != NoSymId:
        let info = getLocalInfo(c.typeCache, sym)
        if not cursorIsNil(info.typ) and info.typ.typeKind in {MutT, OutT}:
          noteWrite(w, getVarId(c, sym), ivUnknown)
          noteDerivedOf(c, w, sym, InvalidVarId)
      skip r
  elif isLocal(n.symKind):
    # A local declared inside the body is rebound every iteration.
    w.preserved.setLen 0
    let local = asLocal(n)
    # Its `kill` is in the body too, but the scan does not know the local's
    # type there: the declaration says whether it dies by a barrier.
    if destroyIsBarrier(c, n.symKind, local.typ): noteBarrier(w, [])
    if local.name.kind == SymbolDef:
      var lo = zero()
      var hi = zero()
      if staticRangeBounds(local.typ, lo, hi) and lo >= zero():
        w.nonNeg.incl getVarId(c, local.name.symId)
      noteWrite(w, getVarId(c, local.name.symId), ivUnknown)
      noteDerivedOf(c, w, local.name.symId, InvalidVarId)
  w.pendingStep = InvalidVarId
  n.into:
    while n.hasMore:
      scanLoopWrites(c, n, w)

func isLoopInvariant(c: FirContext; w: LoopWrites; f: LeXplusC): bool =
  ## `a <= b + c` survives the loop when nothing the body does can break it:
  ## `a` may only move down and `b` may only move up.
  if w.opaque and (int(f.a) <= FirstDerivedVarId or int(f.b) <= FirstDerivedVarId):
    # An unattributable write may have hit any derived location.
    return false
  let aMoves = w.kinds.hasKey(f.a)
  let bMoves = w.kinds.hasKey(f.b)
  if not aMoves and not bMoves: return true
  if aMoves and w.kinds.getOrDefault(f.a) != ivDecreasing: return false
  if bMoves:
    case w.kinds.getOrDefault(f.b)
    of ivIncreasing: discard "a lower bound on a rising value still holds"
    of ivNonNegative:
      # Only `0 <= b` itself survives, not a bound above zero.
      if not (f.a == VarId(0) and f.c >= zero()): return false
    else: return false
  result = true

proc restrictFactsToLoopInvariants(c: var FirContext; w: LoopWrites) =
  # Strengthen before widening. `0 <= b` may only be *derivable* on entry — from
  # `0 <= y` and `y <= b` after `var b = y` — and the chain it hangs on is not
  # itself an invariant (`b = b shr 1` breaks `y <= b`). So ask the question
  # while the answer is still there, and record it as a fact of its own.
  # Likewise a nil fact on a location the body moves holds for its equals.
  spreadNils(c.facts)
  var keepNonNeg: seq[VarId] = @[]
  for v, kind in w.kinds:
    if kind == ivNonNegative and implies(c.facts, query(VarId(0), v, zero())):
      keepNonNeg.add v
  # A bound between two locations the body leaves alone may exist only as a
  # chain through one it writes — `let s = i` under `i < n`, then a loop that
  # moves `i`, still has `s < n`. Keep the chain before the link goes.
  var bypasses: seq[LeXplusC] = @[]
  for v, kind in w.kinds:
    for ch in chainsThrough(c.facts, v):
      if isLoopInvariant(c, w, ch): bypasses.add ch
  var i = 0
  while i < c.facts.len:
    if isLoopInvariant(c, w, c.facts[i]):
      inc i
    else:
      removeFactAt(c.facts, i)   # journaled; the swapped-in slot is rechecked
  var gone: seq[LeXplusC] = @[]
  for n in c.facts.nilFacts:
    if not isLoopInvariant(c, w, n): gone.add n
  for n in gone: dropNilFact(c.facts, n)
  # `a != b + c` survives only if neither side moves: both orientations hold.
  gone.setLen 0
  for n in c.facts.neFacts:
    if not (isLoopInvariant(c, w, n) and isLoopInvariant(c, w, n.geXplusC)): gone.add n
  for n in gone:
    for v in [n.a, n.b]:
      if w.kinds.hasKey(v) or w.opaque: dropNeAbout(c.facts, v)
  for v in keepNonNeg:
    c.facts.add query(VarId(0), v, zero())
  for ch in bypasses:
    c.facts.add ch

proc forgetWrites(c: var FirContext; w: LoopWrites) =
  ## Drops the facts the writes and barriers `w` records may break: the
  ## shared ones at a barrier, unless every barrier names the variable, and
  ## those about a written location that its writes do not keep.
  if w.barriers > 0:
    var spared: seq[SymId] = @[]
    for s, k in w.namedBy:
      if k == w.barriers: spared.add s
    forgetShared(c, spared)
  restrictFactsToLoopInvariants(c, w)

func factsMention(c: FirContext; v: VarId): bool =
  result = false
  for i in 0 ..< c.facts.len:
    if c.facts[i].a == v or c.facts[i].b == v: return true

func revokeProofs(c: var FirContext; mark: int) =
  ## Takes back what was proven since `mark` of `proofLog`.
  for i in mark ..< c.proofLog.len:
    let (kind, pos) = c.proofLog[i]
    case kind
    of ProvenIndex: c.dischargedIndexes.excl pos
    of ProvenCall: c.provenCalls.excl pos
  c.proofLog.setLen mark

proc analyseLoopBody(c: var FirContext; n: var Cursor; iterBarrier = false;
                     iterNamed: seq[SymId] = @[]) =
  ## The body of a `(loop …)` or `(for …)`: it ends in `(continue .)`, exits
  ## via `(jmp loopExit)` and never falls through. `iterBarrier`: the
  ## iterator of a `for` is a barrier, which runs before every iteration;
  ## `iterNamed` is what it writes by name.
  ##
  ## **Why the body may be analysed more than once.** Before the body is
  ## traversed, `scanLoopWrites` decides which facts survive the back-edge
  ## (`restrictFactsToLoopInvariants`): `0 <= i` survives a loop whose only
  ## write to `i` is `inc i`, since `i` only moves up. But signed and
  ## unsigned arithmetic wrap (#2840): `inc i` at `high(int)` makes `i`
  ## negative, so `i` only moves up if the step does not wrap. Whether it
  ## does depends on the facts *at the step* — the loop guard `i < n` rules
  ## it out — and those exist only once the body is traversed. The pre-scan
  ## cannot know them.
  ##
  ## So the pre-scan *assumes* the step fits (`assumedSteps`) unless the
  ## location's declared `range` already says so (`declaredStepFits`), and
  ## the traversal judges every assumed step where it happens (`stepCallAt`,
  ## `traverseAsgn`). If one cannot be shown to fit (`brokenSteps`), the
  ## facts the traversal ran on were too strong: everything it concluded is
  ## void. The body is then analysed again from the same entry state, with
  ## the broken locations demoted to "unknown" writes, which keeps none of
  ## their facts. That rollback covers the errors reported, the flow state,
  ## the recorded loop exits and the positions proven along the way
  ## (`proofLog`).
  ##
  ## **Termination.** Each round either confirms all of its assumptions or
  ## demotes at least one location; demoted locations are never assumed
  ## again. So the body is traversed at most once more than the number of
  ## assumed locations, and in practice once: a guarded `while i < n: inc i`
  ## proves its step on the first round. Nested loops each run their own
  ## rounds, which multiplies in the worst case; a re-analysis happens only
  ## for a step nothing bounds, which is rare.
  ##
  ## **Borrows** are the other thing only the traversal can tell. What the body
  ## leaves borrowed is borrowed at the head of the next iteration, thus also
  ## where the guard leaves the loop: `while i < n: v = toOpenArray(s); inc i`
  ## ends with `v` borrowing `s`. If the back-edge holds a borrow that the head
  ## did not, the body is analysed again with it. A round adds at least one of
  ## the borrows that the body writes down, so this ends, too.
  ##
  ## Only an assumption some fact kept across the back-edge rests on is made
  ## at all (`factsMention`): without such a fact, the monotonicity of the
  ## location changes nothing and its step need not be judged.
  var call = freshCall()
  let bodyStart = n
  # `{.invariant.}`: proven here, on entry, and judged again at every
  # back-edge; in between it is assumed at the head. Proven before `errMark`:
  # a round that is analysed again keeps what was said about the entry.
  var invariants: seq[Cursor] = @[]
  collectLoopInvariants(n, invariants)
  for inv in invariants: judgeInvariant(c, inv, "on entry")
  var outerInvariants = move c.loopInvariants
  c.loopInvariants = invariants
  inc c.loopDepth
  let errMark = c.errors.len
  let proofMark = c.proofLog.len
  let exitsMark = exitsCheckpoint(c.p.tr)
  let wasLive = c.p.tr.live
  let base = c.p.flow.checkpoint()
  # The enclosing loops' broken steps, set aside: `brokenSteps` then holds
  # only what this body breaks, and they are merged back at the end. A
  # `move` rather than a copy of the set.
  var outerBroken = move c.brokenSteps
  c.brokenSteps = initHashSet[VarId]()
  var demoted = initHashSet[VarId]()
  var added: seq[VarId] = @[]   # this loop's own `assumedSteps`, undone after
  var headBorrows: seq[BorrowInfo] = @[] # what earlier rounds left borrowed
  let pendingTemps = c.p.lentTemps
  while true:
    # Before the checkpoint, not after: the rollback below restores the state
    # the checkpoint captured, so an invalidation made after it would be undone
    # and the stale fact would be back in force *after* the loop — which is
    # where `var colon = -1; while …: colon = i; …; if colon >= 0:` went wrong.
    block:
      var w = initLoopWrites()
      var scan = n
      c.prescanning = true
      scanLoopWrites(c, scan, w)
      c.prescanning = false
      for v in demoted:
        if w.kinds.hasKey(v): w.kinds[v] = ivUnknown
      # a barrier in the body is one before every iteration too
      if iterBarrier: noteBarrier(w, iterNamed)
      forgetWrites(c, w)
      assumeInvariants(c)
      for v in w.assumed:
        if v notin demoted and v notin c.assumedSteps and
            w.kinds.getOrDefault(v, ivUnknown) in {ivIncreasing, ivDecreasing} and
            factsMention(c, v):
          added.add v
    for v in added: c.assumedSteps.incl v
    c.p.flow.inclBorrows headBorrows
    let cp = c.p.flow.checkpoint()
    traverseStmt c, n, call        # the body `(stmts ...)`; ends by leaving
    for v in added: c.assumedSteps.excl v
    var broken = false
    for v in added:
      if v in c.brokenSteps:
        demoted.incl v
        broken = true
    added.setLen 0
    # The body never falls through; reset the working state to the loop's head.
    # A following `(lab loopExit)` joins the states its exits jumped with like
    # any other label: the body was analysed only under the facts no iteration
    # can break (`restrictFactsToLoopInvariants`), so what holds where a `break`
    # or the guard jumps out holds on *every* iteration's exit, the guard's
    # negation included.
    let backEdge = backEdgeBorrows(c.p.tr)
    c.p.flow.rollbackTo cp
    let late = c.p.flow.notHeld(backEdge)
    if not broken and late.len == 0: break
    # A step an assumption rests on may wrap, or the head holds more borrows:
    # undo the round, try again.
    for b in late: headBorrows.add b
    c.p.lentTemps = pendingTemps
    c.brokenSteps.clear()
    c.errors.shrink errMark
    revokeProofs(c, proofMark)
    rollbackExits(c.p.tr, exitsMark)
    c.p.tr.live = wasLive
    c.p.flow.rollbackTo base
    call = freshCall()
    n = bodyStart
  # What this body broke of the enclosing loops' assumptions is theirs to judge.
  for v in outerBroken: c.brokenSteps.incl v
  c.loopInvariants = move outerInvariants
  dec c.loopDepth
  # Outside every loop no assumption can be taken back any more.
  if c.assumedSteps.len == 0: c.proofLog.setLen proofMark
  dropContinue(c.p.tr)       # the loop header consumes the back-edge

proc traverseLoop(c: var FirContext; n: var Cursor) =
  ## `(loop body)` — infinite; the body ends in `(continue .)` and exits
  ## forward via `(jmp loopExit)`. The while-condition is the leading guard
  ## `(ite (not cond) (jmp loopExit) .)` *inside* the body, so it needs no
  ## special handling here. Iteration-gained facts/inits flow only to the
  ## break sites (captured) and to the back-edge (discarded); the loop never
  ## falls through. The `(lab loopExit)` that follows joins the break states.
  n.into: # loop tag
    analyseLoopBody c, n

proc forIterFirstArg(c: var FirContext; iter: Cursor): Cursor =
  ## The container a borrowing `for` borrows from: the iterator call's first
  ## argument. The call may have been hoisted into an inline temp.
  result = default(Cursor)
  var it = iter
  if it.isTagLit and it.exprKind in {HderefX, HaddrX}:
    inc it
  if it.isSymbol and c.p.inlineVars.hasKey(it.symId):
    it = c.p.inlineVars.getOrQuit(it.symId)
  if it.isTagLit and it.exprKind in CallKinds:
    var r = it
    r = sub(r)
    skip r # the callee
    if r.hasMore: result = r

proc declareForVars(c: var FirContext; vars: Cursor; firstArg: Cursor;
                    binders: var seq[SymId]) =
  ## Nothing in the Final IR assigns a `for`'s loop variables (the iterator is
  ## inlined later), so they are declared and initialized here. A `var T` or
  ## `lent T` binder borrows from the iterator's first argument.
  var vars = vars
  if vars.substructureKind in {UnpackflatU, UnpacktupU}:
    vars = sub(vars) # peek only, never left
    while vars.hasMore:
      declareForVars c, vars, firstArg, binders
      skip vars
  elif isLocal(vars.symKind):
    let local = asLocal(vars)
    let name = local.name.symId
    c.typeCache.registerLocal(name, vars.symKind, local.typ)
    markInit c, name
    c.forBinders.incl name
    binders.add name
    if local.typ.typeKind in {MutT, LentT} and not cursorIsNil(firstArg):
      let mode = borrowMode(c, firstArg)
      if mode != HasAddr and throughPointer(c, firstArg, {RefT}):
        # The borrow would be keyed to this location, but an alias of the `ref`
        # mutates it under another one that does not overlap it:
        # `for x in r.s: r2.s.add x` reallocates what the loop reads from.
        buildErr c, firstArg.info, "cannot iterate over a location reached " &
          "through a `ref`: an alias of the `ref` could mutate it during the " &
          "loop; iterate by index, or over `uncheckedBorrow(...)` to take that risk"
      elif mode.isTracked:
        c.p.flow.borrows.incl BorrowInfo(borrower: name, loc: firstArg, info: firstArg.info)

proc traverseFor(c: var FirContext; n: var Cursor) =
  ## `(for iterCall vars body)`. The iterator's `.ensures` about the loop
  ## variables arrives as `(assume …)` at the head of the body
  ## (`finalir.forRangeAssumes`); the call itself is analysed like any other.
  var call = freshCall()
  n.into: # for tag
    let firstArg = forIterFirstArg(c, n)
    # the iterator resumes before every iteration
    var iterNamed: seq[SymId] = @[]
    var iter = n
    while iter.exprKind in {HderefX, HaddrX}: inc iter
    if iter.isSymbol and c.p.aliasInits.hasKey(iter.symId):
      iter = c.p.aliasInits.getOrQuit(iter.symId)
    let iterBarrier = iter.exprKind notin CallKinds or
      isBarrierCall(c.typeCache, iter, c.p.aliasInits, iterNamed)
    traverseExpr c, n, call
    var binders: seq[SymId] = @[]
    declareForVars c, n, firstArg, binders
    skip n # the loop variables
    let liveBefore = c.p.tr.live
    analyseLoopBody c, n, iterBarrier, iterNamed
    # The iterator running out is an exit no `jmp` stands for: it falls through
    # with the state at the loop's head, which `analyseLoopBody` leaves in
    # place, before the first iteration as after any other. The `(lab)` that
    # follows joins it with every `break`.
    c.p.tr.live = liveBefore
    # No `kill` stands for that exit either: the loop variables die with the
    # loop, and their borrows with them.
    for b in binders: endBorrow c, b

proc traverseLabel(c: var FirContext; n: var Cursor) =
  ## `(lab L)` — the multi-join. Every forward `jmp L` has already been seen.
  var label = NoSymId
  n.into:
    label = n.symId
    inc n # symdef
  bindLabel(c.p.tr, c.p.flow, label)

proc traverseJmp(c: var FirContext; n: var Cursor) =
  ## `(jmp L)` — a forward structural transfer (loop-`break` included).
  var label = NoSymId
  n.into:
    label = n.symId
    inc n # symuse
  leaveToLabel(c, label)

proc verifyEnsuresPastFins(c: var FirContext; resultVar: VarId; info: NifLineInfo;
                           resultSym: SymId) =
  ## A `return` runs the `fin`s it leaves through before the routine is left:
  ## its `.ensures` is judged without what they may write.
  let here = c.p.flow.checkpoint()
  for i in 0 ..< c.p.fins.len:
    let w = c.p.fins[i]
    forgetWrites(c, w)
  verifyEnsures c, resultVar, info, resultSym
  c.p.flow.rollbackTo here

proc traverseRet(c: var FirContext; n: var Cursor; call: var CallContext) =
  ## `(ret .X)` — primitive return, bound by the proc root. A `return value`
  ## with a non-`result` operand *provides* the result directly (the NJVL path
  ## rewrote this to `result = value`), so it initializes `result` on this exit.
  let info = n.info
  # the locals still alive are destroyed on the way out, which no `kill` shows
  if c.p.destroysAtExit: forgetShared(c)
  n.into:
    if n.isDotToken:
      verifyEnsuresPastFins c, (if c.p.resultSym != NoSymId: getVarId(c, c.p.resultSym) else: InvalidVarId), info, c.p.resultSym
      inc n
    else:
      let res = c.p.resultSym
      let providesResult = res != NoSymId and
        not (n.isSymbol and n.symId == res)
      var retLoc = plainLocationVarId(c, n)
      var retSym = if n.isSymbol: n.symId else: NoSymId
      if retLoc == InvalidVarId and (c.p.fins.len > 0 or not cursorIsNil(c.p.ownEnsures)):
        if res != NoSymId and peelExpr(c, n).exprKind == OconstrX:
          # `return T(f: v)` stores into `result`, whose paths the `.ensures`
          # names; the path ends here, so nothing else sees the facts.
          retLoc = getVarId(c, res)
          retSym = res
          invalidateFactsAbout(c.facts, retLoc)
          invalidateDerivedFrom(c, res)
          storeFieldFacts c, res, n
        else:
          # `return i - 1`: the value gets a slot of its own to be judged in
          retLoc = derivedIdOf(c, "#ret", NoSymId)
          invalidateFactsAbout(c.facts, retLoc)
          stateValue c, retLoc, n
      if c.p.fins.len > 0 and providesResult and retLoc != InvalidVarId and
          retSym != res:
        # the value is `result`'s, which a `fin` may change; `projectOut`
        # keeps what `return result + 1` said about the old `result`
        let resVar = getVarId(c, res)
        projectOut(c.facts, resVar)
        addAsgnFact c, query(resVar, retLoc, zero())
        retLoc = resVar
      verifyEnsuresPastFins c, retLoc, info, retSym
      if providesResult:
        # `return toOpenArray(a)` returns the value directly rather than storing
        # it into `result` first, so `traverseAsgn`'s escape check never sees it.
        checkBorrowOutlivesProc(c, n)
        checkResultBorrow(c, n)
      let value = n
      traverseExpr c, n, call
      if providesResult:
        # ... nor its nil check: `return e` is `result = e; return result`.
        # Not for a `var`/`lent` result: `e` is then the borrowed location,
        # which the check cannot analyse (`return localOnly` from a `lent Box`
        # proc got a false "cannot analyze" next to its borrow error).
        let resType = getLocalInfo(c.typeCache, res).typ
        if resType.typeKind notin {MutT, LentT}:
          checkStoreNilMatch c, value, resType
        markInit(c, c.p.resultSym)
  leaveToReturn(c)

proc traverseRaise(c: var FirContext; n: var Cursor; call: var CallContext) =
  ## `(raise .X)` — primitive raise, bound by the nearest enclosing `except`.
  n.into:
    if n.isDotToken:
      inc n # bare re-raise
    else:
      traverseExpr c, n, call
  leaveToRaise(c)

func addCaseFacts(c: var FirContext; selSym: SymId; ranges: Cursor) =
  ## Inside an `of` branch the selector is known to lie in `ranges`. When the
  ## branch lists exactly one value/range and the selector is a plain variable,
  ## add the corresponding bound facts (`sel == v`, or `lo <= sel <= hi`).
  if selSym == NoSymId or ranges.substructureKind != RangesU: return
  var r = ranges
  r = sub(r) # into 'ranges'; peek only, never left
  var cnt = 0
  var first = r
  while r.hasMore:
    inc cnt
    skip r
  if cnt != 1: return # a disjunction of values yields no single bound fact
  let a = getVarId(c, selSym)
  r = first
  if r.substructureKind == RangeU:
    inc r
    if r.isIntLit:
      var lo = query(a, VarId(0), createXint(r.intVal))
      c.facts.add lo.geXplusC # sel >= lo
    skip r
    if r.isIntLit:
      c.facts.add query(a, VarId(0), createXint(r.intVal)) # sel <= hi
  elif r.isIntLit:
    var f = query(a, VarId(0), createXint(r.intVal))
    c.facts.add f            # sel <= v
    c.facts.add f.geXplusC   # sel >= v

proc traverseCase(c: var FirContext; n: var Cursor) =
  ## `(case selector (of (ranges...) body)+ (else body)?)`. An N-way merge:
  ## every branch starts from the pre-case state, plus the bound facts implied
  ## by its `ranges`; the post-case fall-through is the intersection of the
  ## init-sets (and a fact-join) over the arms that fall through.
  var call = freshCall()
  let caseStart = n # skip 'case'
  n = sub(n)
  let selCursor = n
  let selSym = extractSymId(selCursor)
  traverseExpr c, n, call # selector (init-checked)

  # Collect (ranges, body) per branch, walking past the whole case.
  var branches: seq[tuple[ranges, body: Cursor]] = @[]
  while n.substructureKind == OfU:
    n.into: # 'of'
      let ranges = n
      skip n         # ranges
      branches.add (ranges, n)
      skip n         # body
  if n.substructureKind == ElseU:
    n.into:
      branches.add (default(Cursor), n)
      skip n
  n = caseStart; skip n # close 'case'

  let cp = c.p.flow.checkpoint()
  let baseLive = c.p.tr.live

  var merged = default(FlowSnap)   # join of the fall-through arms (see joinSnap)
  var haveMerged = false

  for br in branches:
    # Each branch resumes from the pre-case state (the selector chose this arm).
    c.p.flow.rollbackTo cp
    c.p.tr.live = baseLive
    if not cursorIsNil(br.ranges):
      addCaseFacts(c, selSym, br.ranges)
    var bc = br.body
    traverseStmt c, bc, call
    if c.p.tr.live:
      merged = if haveMerged: joinSnap(merged, snapshot(c.p.flow)) else: snapshot(c.p.flow)
      haveMerged = true

  # A case with no `else` is exhaustive (sem guarantees this), so the selector
  # always matches some branch — there is no implicit fall-through to add.
  if haveMerged:
    c.p.tr.live = true
    setTo(c.p.flow, cp, merged)
  else:
    c.p.tr.live = false
    c.p.flow.rollbackTo cp

proc scanWrites(c: var FirContext; n: Cursor; w: var LoopWrites) =
  ## Adds what `n` may write to `w`, as `scanLoopWrites` finds it for a loop
  ## body, but without a direction: a point in the middle of `n` has seen only
  ## part of a step.
  var scan = n
  let wasPrescanning = c.prescanning
  c.prescanning = true
  scanLoopWrites(c, scan, w)
  c.prescanning = wasPrescanning
  var written: seq[VarId] = @[]
  for v in w.kinds.keys: written.add v
  for v in written: w.kinds[v] = ivUnknown

proc enterAfterRaise(c: var FirContext; cp: FlowCp; live: bool; w: LoopWrites;
                     borrows: seq[BorrowInfo]) =
  ## The state a raise in a `try` hands its `except` or `fin`. A raise can
  ## leave at any point of the code before the handler, at a call to a
  ## `.raises` routine as much as at a `raise`, and no edge of the Final IR
  ## stands for the call. So what is known there is the pre-`try` state
  ## without what that code may change (`w`, its writes and barriers), the
  ## pre-`try` inits (the code only adds to them), and the borrows it may hold.
  c.p.flow.rollbackTo cp
  c.p.tr.live = live
  forgetWrites(c, w)
  c.p.flow.inclBorrows borrows

proc traverseTry(c: var FirContext; n: var Cursor) =
  ## `(try body (except ...)* (fin ...)?)`. A handler is entered as
  ## `enterAfterRaise` says. A `fin` runs on every way out of the `try`, so it
  ## is reached whenever the `try` is, and it is entered as a raise from the
  ## body or a handler leaves it. Its inits are the join of the fall-through
  ## and of every recorded exit (`ret`, `jmp`, a `raise` statement) leaving
  ## through it; a call to a `.raises` routine records no exit, so a raise
  ## there is not part of that join. The fall-through past the `fin` has its
  ## own inits back, and the exits lose the facts about what the `fin` may
  ## write. The `fin`'s inits are not propagated onto exit paths (sound, since
  ## that only withholds knowledge).
  var call = freshCall()
  let tryStart = n # skip 'try'
  n = sub(n)
  let cp = c.p.flow.checkpoint()
  let outerExits = stashExits(c.p.tr)
  let baseLive = c.p.tr.live
  var w = initLoopWrites()
  scanWrites(c, n, w)
  var fin = n
  skip fin
  while fin.substructureKind == ExceptU: skip fin
  if fin.substructureKind == FinU:
    var wFin = initLoopWrites()
    scanWrites(c, fin, wFin)
    c.p.fins.add wFin

  traverseStmt c, n, call # try body
  # A handler may run after any point of the body, so it starts with what was
  # borrowed before the `try` or is borrowed where the body ended.
  var bodyBorrows: seq[BorrowInfo] = @[]
  for b in c.p.flow.borrows: bodyBorrows.add b

  var merged = default(FlowSnap)   # join of the fall-through of body + handlers
  var haveMerged = false
  if c.p.tr.live:
    merged = snapshot(c.p.flow); haveMerged = true

  if n.substructureKind == ExceptU:
    # The excepts catch the body's raises.
    discard takeRaise(c.p.tr)

  var wAll = w   # what the body and the handlers write, for the `fin`
  while n.substructureKind == ExceptU:
    n.into: # 'except'
      var boundExc = NoSymId
      while n.hasMore and n.stmtKind notin {StmtsS, ScopeS}:
        if isLocal(n.symKind):
          let local = asLocal(n)
          c.typeCache.registerLocal(local.name.symId, n.symKind, local.typ)
          boundExc = local.name.symId
        skip n
      enterAfterRaise(c, cp, baseLive, w, bodyBorrows)
      # The bound exception value is initialized *in the handler* — mark it after
      # resetting to the pre-try state, which would otherwise discard the init.
      if boundExc != NoSymId:
        markInit(c, boundExc)
      if n.stmtKind in {StmtsS, ScopeS}:
        scanWrites(c, n, wAll)
        traverseStmt c, n, call
      if c.p.tr.live:
        merged = if haveMerged: joinSnap(merged, snapshot(c.p.flow)) else: snapshot(c.p.flow)
        haveMerged = true

  if n.substructureKind == FinU:
    let wFin = c.p.fins.pop()
    var entry = merged
    var haveEntry = haveMerged
    # The exits the `try` took run the `fin` on the way out.
    var taken = stashExits(c.p.tr)
    for e in taken.mitems:
      entry = if haveEntry: joinSnap(entry, e[1]) else: e[1]
      haveEntry = true
      let here = c.p.flow.checkpoint()
      setTo(c.p.flow, here, e[1])
      forgetWrites(c, wFin)
      e[1] = snapshot(c.p.flow)
      c.p.flow.rollbackTo here
    restoreExits(c.p.tr, taken)
    enterAfterRaise(c, cp, baseLive, wAll, bodyBorrows)
    if haveEntry: c.p.flow.inclInits entry
    # An exit's borrows end with the scopes it leaves.
    if haveMerged: c.p.flow.inclBorrows borrowsOf(merged)
    n.into:
      traverseStmt c, n, call # finally body
    if not haveMerged: c.p.tr.live = false
    elif c.p.tr.live:
      # Past the `fin` only the fall-through goes on, with its own inits.
      c.p.flow.inclInits merged
  elif haveMerged:
    c.p.tr.live = true
    setTo(c.p.flow, cp, merged)
  else:
    c.p.tr.live = false
    c.p.flow.rollbackTo cp
  restoreExits(c.p.tr, outerExits)
  n = tryStart; skip n # close 'try'

proc traverseLocal(c: var FirContext; n: var Cursor; call: var CallContext) =
  let kind = n.symKind
  let localStart = n
  let errMark = c.errors.len
  n = sub(n)
  let name = n.symId
  skip n # name
  skip n # export marker
  let skipInitCheck = hasPragma(n, NoinitP)
  # An `importc`'d global is a binding to storage C already defines and
  # initializes (`posix_environ` names the `nimEnviron` the generated `main`
  # fills in); Nimony neither zeroes it nor owes it a value, so the
  # default-value question below is not its to answer.
  let isForeignStorage = hasPragma(n, ImportcP) or hasPragma(n, ImportcppP)
  let isInline = hasPragma(n, InlineP)
  skip n # pragmas
  c.typeCache.registerLocal(name, kind, n)
  let localType = n
  if destroyIsBarrier(c, kind, localType): c.p.destroysAtExit = true
  skip n # type
  let initStart = n
  if not n.isDotToken or skipInitCheck:
    markInit(c, name)
  elif kind in {GvarY, GletY, TvarY, TletY} and not isForeignStorage:
    # A global carries no initialization proof: `traverseExpr` checks `inits`
    # for locals only, because a global is readable from another module and
    # (per `analysableRoot`) from another thread, so its storage is simply
    # zeroed. When zeroed storage is not a value of the type, such a global
    # owes an explicit initial value. A local owes nothing here: the flow
    # analysis lets `var r: NotNilRef` stand as long as a write reaches it
    # before any read, which is strictly more permissive and strictly as safe.
    let zeroed = zeroedStorage(c, localType)
    if zeroed != IsAValue:
      let why = case zeroed
        of IsNil: "it contains a not-nil pointer"
        of IsOutOfRange: "it contains a range that excludes 0"
        of IsNoEnumValue: "it contains an enum without a field of ordinal 0"
        of IsAValue: ""
      buildErr c, localStart.info, "'" & asNimCode(name) & "' is of type '" &
        typeToString(localType) & "', which has no default value (" & why &
        "): give it an initial value"
  if kind == ResultY:
    c.p.resultSym = name
  if isInline:
    c.p.inlineVars[name] = n
    # `comb(takeLent(x), keep(x))`: the hoisted `lent` or `var` call borrows
    # `x` until its temp is read, after `keep` took `x`.
    if localType.typeKind in {LentT, MutT} and borrowMode(c, n).isTracked:
      c.p.lentTemps.add name
      c.p.boundTemp = name
      c.p.staleTemps.del name # analysed again
  # Detect borrow: (haddr X) as init expression starts a borrow.
  # Validate that the path is borrowable (no deref in the middle, no calls).
  # Explicit `addr` in the path is an escape hatch ("unchecked").
  if n.isTagLit and n.exprKind == HaddrX:
    let inner = n.childCursor
    let mode = borrowMode(c, inner)
    if mode.isTracked:
      c.p.flow.borrows.incl BorrowInfo(borrower: name, loc: inner, info: inner.info)
    elif mode == NotBorrowable:
      buildErr c, n.info, "cannot borrow from '" & asNimCode(inner) &
        "': path is not borrowable; use 'addr' to override or a temporary move"
  elif not isInline and derivesView(c, n):
    # `let v = toOpenArray(s)`: `v` keeps aliasing `s` until `v` is killed, so
    # `s` must not be mutated in between. Unlike the `(haddr X)` case a path we
    # cannot follow is not an error here — the argument may legitimately be a
    # raw pointer or a temporary that the callee only reads.
    #
    # Inline temps are deliberately excluded. `if x notin s: s.add x` hoists the
    # view built for `contains` into one, and every hoisted temp is `kill`ed
    # together at the end of the proc — registering a borrow there would keep it
    # alive far past the statement that needed it. Their aliasing is covered
    # precisely, and only for the duration of the call, by the inline-var
    # look-through in `locInner`.
    if borrowMode(c, n).isTracked:
      c.p.flow.borrows.incl BorrowInfo(borrower: name, loc: n, info: n.info)
  elif not isInline and canCarryBorrow(c, n):
    # `let a = b` for a view `b`: `a` aliases whatever `b` does, so it takes over
    # `b`'s borrow. Otherwise `b = toOpenArray(r)` would release the only borrow
    # on `b`'s old source while `a` still points into it. A constructor or a
    # conversion carries the borrows of the views it stores.
    for b in borrowsCarriedBy(c, n):
      if borrowMode(c, b.loc).isTracked:
        var b = b
        b.borrower = name
        c.p.flow.borrows.incl b
  if not n.isDotToken and localType.typeKind in {PtrT, RefT, CstringT, PointerT, ProctypeT, ItertypeT}:
    checkNilMatch c, n, localType
  if not n.isDotToken:
    checkRangeAssign c, localType, n
  traverseExpr c, n, call
  if not initStart.isDotToken:
    let temps = c.p.lentTemps
    checkMovedOut c, initStart, "moved", temps, false
  # `let last = x - 1` is a *fact*, and the Final IR states the bound of every
  # `for i in 0 ..< s.len` in exactly that shape: an `(inline)` temp equal to
  # `s.len`, and only as long as the facts say so — a loop body that shrinks `s`
  # drops `t <= s.len` like any other non-invariant (#2765). Only shapes the pure operand
  # reader understands contribute one; unlike `traverseAsgn` this deliberately
  # does not go through `rightHandSide`, whose fallback would analyse the
  # initializer a second time and report its contracts twice.
  # A *rejected* initializer must seed nothing. `var a: range[0..10] = 20`
  # would otherwise contribute `a == 20` next to `seedRangeFacts`' `0 <= a <= 10`
  # — a contradiction, and from a contradiction the engine proves anything, so
  # the next bad assignment in the same module went unreported.
  let initAccepted = c.errors.len == errMark
  if initAccepted and not initStart.isDotToken:
    var v = VarId(0)
    var k = createXint(0'i32)
    if pureOperand(c, initStart, plainReading(), v, k):
      let a = getVarId(c, name)
      if a != v:
        addAsgnFact c, query(a, v, k)
    elif not sumWithBoundedTerm(c, initStart, getVarId(c, name)):
      addBoundFacts c, getVarId(c, name), initStart
  n = localStart; skip n
  # The local now holds a value proven to be within its range (if any), so
  # record that for downstream obligations that reference this symbol.
  if initAccepted:
    seedRangeFacts c, name, localType
    if not initStart.isDotToken:
      # a local declared in a loop body is a new value on every iteration
      invalidateDerivedFrom(c, name)
      storeFieldFacts c, name, initStart
    assumeEnsures c, initStart, getVarId(c, name), call.olds, name

proc traverseAssume(c: var FirContext; n: var Cursor) =
  ## `{.assume: cond.}`: the programmer's word, taken. The one statement that
  ## makes something a fact without proof, and the override for what the prover
  ## cannot discharge — a false assumption is undefined behaviour, and the line
  ## that says so is where to look. `finalir.nim` also states the range of a
  ## `for` loop variable this way (`forRangeAssumes`), taken from the
  ## iterator's `.ensures`. A conjunct the engine cannot model contributes no
  ## fact: there is nothing to report when we fail to understand a statement of
  ## what is true.
  # `old(e)` in a statement of the body means what `e` held on entry.
  let rd = ownReading(c)
  n.into:
    assumeCond(c, n, rd)
    skip n

proc traverseAssert(c: var FirContext; n: var Cursor) =
  ## `{.assert: cond.}`: a claim discharged at compile time and only there.
  ## Nothing is emitted for it at run time, so an assertion the prover does not
  ## prove is an error — undecided as much as violated, and whatever the module's
  ## contract features say. Afterwards `cond` is a fact: it has just been proven,
  ## or an error was reported and assuming it keeps one mistake from cascading.
  ## What cannot be proven has to be stated with `{.assume.}` instead.
  ##
  ## The `(report)` and `(error)` prefixes are the hooks of the contract IR
  ## tests: the first prints the verdict, the second expects the assertion to
  ## be unprovable.
  let info = n.info
  let rd = ownReading(c)
  n.into:
    var report = false
    var expectUnprovable = false
    if n.pragmaKind == ReportP:
      report = true
      skip n
    if n.pragmaKind == ErrorP:
      expectUnprovable = true
      skip n
    let cond = n
    skip n
    # On a path control cannot reach every claim is vacuous (see `checkRequires`).
    if c.p.tr.live:
      let res = proveCond(c, cond, rd)
      if expectUnprovable:
        if res == Proven:
          buildErr c, info, "assertion unexpectedly proven: " & asNimCode(cond)
        elif report:
          echo "OK (could indeed not prove) ", asNimCode(cond)
      else:
        case res
        of Proven:
          if report: echo "OK ", asNimCode(cond)
        of Disproven:
          buildErr c, info, "assertion violated: " & asNimCode(cond)
        of Unprovable:
          if ExternalProofsFeature notin c.features:
            buildErr c, info, "cannot prove assertion: " & asNimCode(cond)
        assumeCond(c, cond, rd)

proc traverseProc(c: var FirContext; n: var Cursor; nested: bool) =
  var call = freshCall()
  let decl = n
  # A fresh, journaling flow state (init-set + facts) for this routine. The
  # statement context starts at its own head, so an error in expanded code
  # cannot inherit a statement from whatever came before it.
  var p = ProcCon(flow: initFlowState(), tr: initFlowTracker(),
                  currentProcStart: decl, stmtContext: decl.info,
                  ownOlds: initTable[string, VarId]())
  # Seed with the enclosing init-set only for genuinely nested procs (closures),
  # so a captured outer local stays initialized inside the closure body. A
  # top-level proc must not inherit the whole module-level init-set: those syms
  # are globals/consts that are never init-checked. `nested` means "inside a
  # statement": another proc's body, or a top-level statement such as a
  # `block` whose locals an inline iterator may use (#2555). A nested routine
  # also keeps what the enclosing one shares: it reaches it too.
  if nested:
    inheritInits(p.flow, c.p.flow)
    p.aliased = c.p.aliased
    p.aliasInits = c.p.aliasInits
  var outer = move c.p
  c.p = ensureMove p
  let procStart = n
  n = sub(n)
  let symId = n.symId
  c.p.inHook = isHookProc(symId)
  var isGeneric = false
  var isExternProc = false
  var isAsm = false
  var isNoReturn = false
  var ownContract = default(Cursor)
  var ownEnsures = default(Cursor)
  var outParams: seq[SymId] = @[]
  for i in 0 ..< BodyPos:
    if i == ProcPragmasPos:
      c.p.procCanRaise = hasPragma(n, RaisesP)
      isExternProc = hasPragma(n, ImportcP) or hasPragma(n, ImportcppP) or
                     hasPragma(n, ImportjsP)
      isAsm = hasPragma(n, AssemblerP)
      isNoReturn = hasPragma(n, NoreturnP)
      ownContract = extractPragma(n, RequiresP)
      # An iterator's `.ensures` is about what it yields, not about an exit.
      if decl.symKind != IteratorY:
        ownEnsures = extractPragma(n, EnsuresP)
    elif i == TypevarsPos:
      isGeneric = n.substructureKind == TypevarsU
    elif i == ReturnTypePos and decl.symKind == IteratorY:
      c.p.yieldType = n
    elif i == ParamsPos:
      if n.isTagLit:
        var p = n
        p = sub(p) # peek only, never left
        var isFirst = true
        while p.hasMore:
          let r = takeLocal(p, SkipFinalParRi)
          if not isFirst: c.p.laterParams.incl r.name.symId
          isFirst = false
          # a parameter that names the caller's storage is shared; a view
          # (`var openArray`) is the routine's own value, whose length is all
          # a fact can be about
          if (r.typ.typeKind in {MutT, OutT} and not isVarOpenArray(c, r.typ)) or
              r.typ.typeKind == LentT:
            c.p.borrowedParams.incl r.name.symId
          c.typeCache.registerLocal(r.name.symId, ParamY, r.typ)
          if r.typ.typeKind == OutT and not hasPragma(r.pragmas, NoinitP):
            outParams.add r.name.symId
          # A `range[lo..hi]`-typed parameter is known to be within bounds.
          seedRangeFacts c, r.name.symId, r.typ
      c.typeCache.registerLocal(symId, ProcY, decl)
    skip n

  # The body may *assume* its own `.requires`: every call site had to discharge
  # it (or is in a `runtimeContracts` module, where the guard hexer emits at the
  # top of this very body establishes it dynamically). Without this a contract
  # could not be passed on to an inner call with the same precondition.
  if not cursorIsNil(ownContract):
    assumeOwnContract c, ownContract
  # ... and has to deliver its own `.ensures`, measured against the state it
  # was entered with.
  c.p.ownEnsures = ownEnsures
  if not cursorIsNil(ownEnsures):
    var entry = plainReading()
    snapshotOlds c, ownEnsures, entry
    c.p.ownOlds = entry.olds

  # Analyze body. Generic procs are only checked once instantiated. Extern
  # (importc/importcpp) procs satisfy their contract at the C level and have no
  # meaningful Nim body — and the lowered body of an extern func with a doc /
  # `runnableExamples` body still ends in an implicit `(ret result)` that reads
  # the never-initialized `result`, so we must skip the *traversal*, not merely
  # the final init check. An `{.assembler.}` body is machine code, kept
  # verbatim by `finalir` for the backend; there is nothing to analyse. A
  # forward declaration has no body (`.`): its implementation is checked where
  # it is defined.
  if not isGeneric and not isExternProc and not isAsm and not n.isDotToken:
    block:
      var scan = n
      collectAliased(c.typeCache, scan, c.p.aliasInits, c.p.aliased)
    traverseStmt c, n, call
    # Falling off the end is an exit too.
    verifyEnsures c, (if c.p.resultSym != NoSymId: getVarId(c, c.p.resultSym) else: InvalidVarId), decl.info, c.p.resultSym
    # Join every `return` into the natural fall-through: the result init-set at
    # proc exit is the intersection over all exit paths. The init-check below
    # then reads `c.p.flow.inits` — `result`/out-params must be init on every path
    # that leaves the proc.
    bindReturn(c.p.tr, c.p.flow)
    let info = decl.info
    # Only when control can actually leave the proc *normally* (fall-through or a
    # `return`) must `result`/out-params be initialized. A proc whose every path
    # raises or otherwise never returns (`c.p.tr.live == false` here) has no normal
    # exit, so the init obligation is vacuous — e.g. `proc f: string = raise X`.
    if c.p.tr.live and isNoReturn:
      # Every call site trusts the pragma: `analyseCall` ends the path after
      # the call, so a guard `if i >= a.len: fail()` proves `a[i]`. A body
      # that can return breaks that proof (nim-lang/nimony#2858).
      buildErr c, info, asNimCode(symId) & " is marked .noreturn but can return"
    elif c.p.tr.live:
      if c.p.resultSym != NoSymId and not isInitialized(c, c.p.resultSym):
        buildErr c, info, "cannot prove that " & asNimCode(c.p.resultSym) & " has been initialized"
      for sym in outParams:
        if not isInitialized(c, sym):
          buildErr c, info, "cannot prove that " & asNimCode(sym) & " has been initialized"
  else:
    skip n
  n = procStart; skip n
  c.p = ensureMove outer

proc traversePragmaBlock(c: var FirContext; n: var Cursor; call: var CallContext) =
  let oldAssumeSync = c.assumeSync
  n.into:
    if hasCastAssumeSync(n): c.assumeSync = true
    skip n # pragmas
    while n.hasMore:
      traverseStmt c, n, call
  c.assumeSync = oldAssumeSync

proc traverseStmt(c: var FirContext; n: var Cursor; call: var CallContext) =
  ## `call` holds what the calls of the preceding statement established; an
  ## `(unknown …)` reads it and leaves it for the next one, every other
  ## statement starts it afresh.
  if n.finalIrKind != UnknownV:
    call = freshCall()
    c.p.boundTemp = NoSymId
  let start = n
  # See `stmtContext`: a statement from another file is expanded code, and
  # naming it would send the reader to a template body in the stdlib.
  if n.info.isValid and (cursorIsNil(c.p.currentProcStart) or
                         n.info.file == c.p.currentProcStart.info.file):
    c.p.stmtContext = n.info
  case n.finalIrKind
  of IteV:
    traverseIte c, n
  of LoopV:
    traverseLoop c, n
  of AssumeV:
    traverseAssume c, n
  of AssertV:
    traverseAssert c, n
  of InvariantV:
    if c.loopDepth > 0:
      skip n # the loop's head assumed it, its entry and back-edges prove it
    else:
      # no loop is left around it: a claim about this point, like `assert`
      judgeInvariant(c, n, "here")
      var cond = n
      cond = sub(cond)
      assumeCond(c, cond, ownReading(c))
      skip n
  of LabV:
    traverseLabel c, n
  of JmpV:
    traverseJmp c, n
  of MflagV, VflagV, JtrueV:
    # NJVL control-flow flags and their `jtrue` setter. `xelim` used to
    # materialise short-circuit conditions into these for `nj.nim`; that
    # lowering went out with the pass, so nothing produces one any more. The
    # tags stay in the NIF spec (doc/tags.md) for the historical form, so the
    # branch has to exist.
    bug "cfvar in Final IR"
  of KillV:
    # Variables going out of scope. NJ emits one `kill` per scope, which is what
    # makes this the place to catch a borrow whose source dies under it.
    let killStart = n
    n.into:
      # The whole list has to be read before judging any single entry: a
      # borrower dying alongside its source is precisely what should happen.
      var dying: seq[SymId] = @[]
      var m = n
      while m.hasMore:
        let s = extractSymId(m)
        if s != NoSymId: dying.add s
        skip m
      var escaping: seq[BorrowInfo] = @[]
      for b in c.p.flow.borrows:
        if b.borrower notin dying and locRootSym(c, b.loc) in dying:
          escaping.add b
      for b in escaping:
        buildErr c, b.info, "borrow of " & borrowedName(c, locRootSym(c, b.loc)) &
          " escapes its scope; it does not live long enough"
      # A dying local whose `=destroy` is no `func` dies by a barrier.
      if killIsBarrier(c, killStart): forgetShared(c)
      # ... then the borrows held *by* the dying variables end here.
      while n.hasMore:
        let s = extractSymId(n)
        if s != NoSymId:
          endBorrow(c, s)
          let i = c.p.lentTemps.find(s)
          if i >= 0: c.p.lentTemps.del i
          c.p.staleTemps.del s
        skip n
  of UnknownV:
    # Unknown instruction - variable's contents become unknown after a call.
    # Check borrow conflicts: passing a borrowed path to a var param is a mutation.
    n.into:
      if borrowMode(c, n).isTracked:
        checkBorrowConflict(c, n, n.info)
      noteStaleTemps c, n, n.info
      # The location's contents are now unknown: every fact we knew about it is
      # stale. Dropping them is what makes e.g. `move(a)` correctly forget the
      # `a != nil` proof — `a` was passed by `haddr` and reset to a moved-from
      # (nil) state, so a later `a.x` must be re-proven, not silently accepted.
      # Facts are keyed per root variable (see `analysableRoot`), so we invalidate
      # by the variable whose storage holds the location.
      let root = storageRoot(c, n)
      if root != NoSymId and root in call.views:
        invalidateViewElements(c, root)
      elif root != NoSymId and root in call.ensured:
        # The call before this already dropped everything its mutation could
        # reach and restated what its `.ensures` promises.
        discard
      elif root != NoSymId:
        let v = getVarId(c, root)
        if v != call.stepped:
          invalidateFactsAbout(c.facts, v)
        invalidateDerivedFrom(c, root)
      else:
        # No variable holds the location (it lies behind a pointer, or in a
        # temporary): anything derived may have changed underneath us. A
        # pointer on the way is not written, so `touch(p[])` keeps `p != nil`.
        invalidateAllDerived(c)
      skip n # the unknown location
  of ContinueV:
    # The loop back-edge.
    skip n
    leaveToContinue(c)
  of VV:
    # Versioned variable reference - should not appear as statement
    skip n
  of EtupatV:
    traverseExpr c, n, call
  of NoVTag:
    case n.stmtKind
    of StmtsS, ScopeS, BlockS:
      n.into:
        while n.hasMore:
          traverseStmt c, n, call
    of AsgnS:
      traverseAsgn c, n, call
    of ForS:
      traverseFor c, n
    of CaseS:
      traverseCase c, n
    of TryS:
      traverseTry c, n
    of RetS:
      traverseRet c, n, call
    of RaiseS:
      traverseRaise c, n, call
    of LocalDecls:
      traverseLocal c, n, call
    of ProcS, FuncS, IteratorS, ConverterS, MethodS:
      # Nested routine - analyze and advance past it
      c.typeCache.openScope()
      inc c.nestedProcs
      traverseProc c, n, true
      dec c.nestedProcs
      c.typeCache.closeScope()
    of MacroS, TemplateS, TypeS, CommentS, PragmasS:
      skip n
    of CallKindsS:
      analyseCall c, n, call
    of DiscardS, YldS:
      let isYield = n.stmtKind == YldS
      n.into:
        let value = n
        traverseExpr c, n, call
        let yieldType = c.p.yieldType
        if isYield and not cursorIsNil(yieldType):
          checkStoreNilMatch c, value, yieldType
      # The caller's loop body runs here and may write any shared variable.
      if isYield: forgetShared(c)
    of EmitS, InclS, ExclS:
      skip n
    of IncS, DecS:
      traverseIncDec c, n, call
    of PragmaxS:
      traversePragmaBlock c, n, call
    of NoStmt:
      if n.exprKind in CallKinds:
        analyseCall c, n, call
      elif n.exprKind == PragmaxX:
        traversePragmaBlock c, n, call
      elif n.exprKind in {DestroyX, CopyX, WasmovedX, SinkhX, TraceX}:
        n.into:
          traverseExpr c, n, call
          while n.hasMore:
            traverseExpr c, n, call
      else:
        traverseExpr c, n, call
    else:
      # Unknown statement - skip it wholesale
      skip n
  if c.p.lentTemps.len > 0: readTemps c, start

proc traverseToplevel(c: var FirContext; n: var Cursor) =
  var call = freshCall()
  # Remember where at module level we are, so `buildErr` has somewhere to pin an
  # error that a template expanded into this statement from another file.
  if n.info.isValid: c.p.stmtContext = n.info
  if n.finalIrKind != UnknownV: c.p.boundTemp = NoSymId
  case n.stmtKind
  of StmtsS:
    n.into:
      while n.hasMore:
        traverseToplevel c, n
  of PragmaxS:
    n.into:
      skip n # pragmas
      # A pragma block (e.g. `{.cast(uncheckedAccess).}:`) carries a whole body,
      # not a single statement — traverse every child before closing, as the
      # non-toplevel `traverseStmt` already does.
      while n.hasMore:
        traverseToplevel c, n
  of ProcS, FuncS, IteratorS, ConverterS, MethodS:
    inc c.nestedProcs
    traverseProc c, n, false
    dec c.nestedProcs
  of MacroS, TemplateS, TypeS, CommentS, PragmasS,
     ImportasS, ExportexceptS, BindS, MixinS, UsingS,
     ExportS,
     IncludeS, ImportS, FromimportS, ImportexceptS:
    skip n
  else:
    # Toplevel statements - analyze them
    traverseStmt c, n, call

type
  Verdicts = object
    ## What the analysis decided, keyed by token position in the lowered module.
    base: Cursor
    dischargedIndexes: HashSet[int]
    provenCalls: HashSet[int]

proc freshBodyName(s: SymId): SymId =
  ## A fresh name for a parameter (or `result`) of the guard-free body. The
  ## wrapper keeps the original names: its panic message renders the guard.
  let sp = splitSymName(pool.symString(s))
  var r = derivedName(sp.name, "b")
  if sp.module.len > 0:
    r.add '.'
    r.add sp.module
  result = pool.symId(r)

proc collectHeaderDefs(n: Cursor; ren: var Table[SymId, SymId]) =
  var n = n
  if n.kind == SymbolDef:
    ren[n.symId] = freshBodyName(n.symId)
  elif n.isTagLit:
    n = sub(n)
    while n.hasMore:
      collectHeaderDefs(n, ren)
      skip n

proc copyWithVerdicts(dest: var TokenBuf; n: var Cursor; v: Verdicts;
                      ren: Table[SymId, SymId])

proc copyArrat(dest: var TokenBuf; n: var Cursor; v: Verdicts;
               ren: Table[SymId, SymId]) =
  ## A discharged index drops its `hi` bound: `(arrat arr idx)`, or
  ## `(arrat arr idx . lo)` when the array does not start at zero.
  let info = n.info
  dest.addParLe ArratX, info
  n.into:
    copyWithVerdicts dest, n, v, ren             # the array
    copyWithVerdicts dest, n, v, ren             # the index
    if n.hasMore:
      skip n                                     # hi: nothing to check
      if n.hasMore:
        dest.addDotToken()
        copyWithVerdicts dest, n, v, ren         # lo
    while n.hasMore: skip n
  dest.addParRi()

proc copyWithVerdicts(dest: var TokenBuf; n: var Cursor; v: Verdicts;
                      ren: Table[SymId, SymId]) =
  case n.kind
  of Symbol:
    var sym = n.symId
    if cursorToPosition(v.base, n) in v.provenCalls:
      sym = bodyOfRequires(sym)
    elif ren.hasKey(sym):
      sym = ren.getOrQuit(sym)
    dest.addSymUse sym, n.info
    inc n
  of SymbolDef:
    let sym = n.symId
    dest.addSymDef (if ren.hasKey(sym): ren.getOrQuit(sym) else: sym), n.info
    inc n
  of TagLit:
    if n.exprKind == ArratX and cursorToPosition(v.base, n) in v.dischargedIndexes:
      copyArrat dest, n, v, ren
    elif n.exprKind in {DivX, ModX} and cursorToPosition(v.base, n) in v.dischargedIndexes:
      copyInto dest, n:
        while n.hasMore:
          copyWithVerdicts dest, n, v, ren
        dest.addDotToken() # the divisor is proven non-zero
    elif n.exprKind in {DotX, DdotX}:
      # a field shares its name with a parameter, not its identity:
      copyInto dest, n:
        copyWithVerdicts dest, n, v, ren # object expression
        while n.hasMore:
          dest.takeTree n # field selector + optional depth/access token
    elif n.substructureKind == KvU:
      copyInto dest, n:
        dest.takeTree n # field name
        while n.hasMore:
          copyWithVerdicts dest, n, v, ren
    elif n.stmtKind == TypeS:
      dest.takeTree n
    else:
      copyInto dest, n:
        while n.hasMore:
          copyWithVerdicts dest, n, v, ren
  else:
    dest.takeTree n

proc emitRequiresBody(dest: var TokenBuf; decl: Cursor; v: Verdicts) =
  ## The routine as written, named `bodyOfRequires` and with its `.requires`
  ## turned into `(assume …)` so `desugar` emits no guard. Always a plain
  ## `proc`, never `exportc`: C knows the routine by the wrapper's name. Not
  ## exported either: no user can name it, a proven call names its symbol.
  var ren = initTable[SymId, SymId]()
  var n = decl
  let kind = if n.stmtKind == ConverterS: ProcS else: n.stmtKind
  n = sub(n)
  var h = n
  for i in 0 ..< BodyPos:
    if i >= ParamsPos: collectHeaderDefs(h, ren)
    skip h
  dest.addParLe kind, decl.info
  dest.addSymDef bodyOfRequires(n.symId), n.info
  inc n
  var i = 1
  while n.hasMore:
    if i == 1:
      dest.addDotToken() # export marker
      skip n
    elif i == ProcPragmasPos and n.substructureKind == PragmasU:
      dest.addParLe(n.cursorTagId, n.info)
      n.into:
        while n.hasMore:
          case n.pragmaKind
          of RequiresP:
            dest.addParLe AssumeP, n.info
            n.into:
              while n.hasMore:
                copyWithVerdicts dest, n, v, ren
            dest.addParRi()
          of ExportcP:
            skip n
          else:
            copyWithVerdicts dest, n, v, ren
      dest.addParRi()
    else:
      copyWithVerdicts dest, n, v, ren
    inc i
  dest.addParRi()

proc emitRequiresWrapper(dest: var TokenBuf; decl: Cursor; v: Verdicts) =
  ## The routine's own header (with the `.requires` that `desugar` turns into
  ## the guard) and a body that forwards every parameter to `bodyOfRequires`:
  ##
  ##   (result :r T .) (asgn r (call body p1 … pn)) (ret r)
  ##
  ## the same shape sem produces for a one-call body.
  var noRen = initTable[SymId, SymId]()
  var n = decl
  let r = asRoutine(decl, SkipInclBody)
  let name = r.name.symId
  let info = n.info
  n = sub(n)
  dest.addParLe(decl.cursorTagId, info)
  dest.takeTree n            # the name, a def: the wrapper is the routine
  for i in 1 ..< BodyPos:
    copyWithVerdicts dest, n, v, noRen
  # the forwarding body; its `result` is named apart from the routine's own
  let hasResult = r.retType.kind != DotToken
  let res = pool.symId("result`wres.0")
  dest.addParLe StmtsS, info
  if hasResult:
    dest.addParLe ResultS, info
    dest.addSymDef res, info
    dest.addDotToken()       # not exported
    dest.addDotToken()       # no pragmas
    var t = r.retType
    copyWithVerdicts dest, t, v, noRen
    dest.addDotToken()       # no value
    dest.addParRi()
    dest.addParLe AsgnS, info
    dest.addSymUse res, info
  dest.addParLe CallS, info
  dest.addSymUse bodyOfRequires(name), info
  var p = r.params
  if p.isTagLit:
    p = sub(p)
    while p.hasMore:
      dest.addSymUse asLocal(p).name.symId, info
      skip p
  dest.addParRi()            # call
  if hasResult:
    dest.addParRi()          # asgn
    dest.addParLe RetS, info
    dest.addSymUse res, info
    dest.addParRi()
  dest.addParRi()            # stmts
  dest.addParRi()            # the routine

proc applyVerdictsTopLevel(dest: var TokenBuf; n: var Cursor; v: Verdicts;
                           splits: HashSet[SymId]) =
  ## Top-level statements: a split routine is emitted twice, guarded and
  ## guard-free; everything below a routine is copied with the verdicts.
  if n.isTagLit and n.stmtKind in {StmtsS, ScopeS}:
    dest.addParLe(n.cursorTagId, n.info)
    n.into:
      while n.hasMore:
        applyVerdictsTopLevel dest, n, v, splits
    dest.addParRi()
  elif n.isTagLit and n.symKind in RoutineKinds and
      asRoutine(n).name.kind == SymbolDef and asRoutine(n).name.symId in splits:
    let decl = n
    emitRequiresBody dest, decl, v
    emitRequiresWrapper dest, decl, v
    skip n
  else:
    var noRen = initTable[SymId, SymId]()
    copyWithVerdicts dest, n, v, noRen

proc applyVerdicts(buf: var TokenBuf; dischargedIndexes, provenCalls: HashSet[int];
                   splits: HashSet[SymId]) =
  var res = createTokenBuf(buf.len)
  block:
    var n = beginRead(buf)
    let v = Verdicts(base: n, dischargedIndexes: dischargedIndexes,
                     provenCalls: provenCalls)
    while n.hasMore:
      applyVerdictsTopLevel res, n, v, splits
    endRead(n)
  swap buf, res

proc lowerToFinalIr*(input: var TokenBuf; moduleSuffix: string; bits: int): TokenBuf =
  ## Run the Final-IR lowering (`finalir.nim`, which itself runs xelim first).
  var n = beginRead(input)
  # this storage is reused for the Final IR, which is up to 1.5x its input
  var buf = createTokenBuf(input.len + input.len div 2)
  buf.addSubtree n
  var pass = initPass(move buf, moduleSuffix, "xelim_finalir", bits)
  toFinalIr(pass)
  result = ensureMove pass.dest

proc analyzeFinalIr*(finalBuf: var TokenBuf; moduleSuffix: string; features: set[Feature]; bits: int;
                     hooks: ref Table[SymId, HooksPerType]; verbose = false): TokenBuf =
  ## Analyze contracts on an already lowered module. When `verbose` is true,
  ## every contract/init failure dumps the enclosing proc's IR to stderr.
  ## `hooks` are the module's own type-bound hooks, which tell whether a
  ## local's `=destroy` is a barrier.
  let lifter = createLiftingCtx(moduleSuffix, bits, hooks)
  assert lifter != nil # `lifter` is a `lenientnils` module
  var c = FirContext(
    errors: initTokenBuf(),
    typeCache: createTypeCache(bits),
    moduleSuffix: moduleSuffix,
    p: ProcCon(tr: initFlowTracker(), flow: initFlowState(),
               ownOlds: initTable[string, VarId]()),
    forBinders: initHashSet[SymId](),
    declaredRange: initTable[VarId, RangeBounds](),
    typeRange: initTable[VarId, RangeBounds](),
    assumedSteps: initHashSet[VarId](),
    brokenSteps: initHashSet[VarId](),
    verbose: verbose,
    features: features,
    bits: bits,
    lifter: lifter
  )
  c.typeCache.openScope()
  var ownSplits = initHashSet[SymId]()
  block:
    # Index the module's transparent accessors before anything asks for one: a
    # generic instance such as `len.3.Ixyz` is declared *here*, not in
    # `programs`, so it cannot be found by `tryLoadSym`.
    var scan = beginRead(finalBuf)
    collectAccessors(c, scan)
    endRead(scan)
    var scan2 = beginRead(finalBuf)
    collectSplitRoutines(scan2, ownSplits)
    endRead(scan2)
    for s in ownSplits: c.splitRoutines.incl s
    var scan3 = beginRead(finalBuf)
    collectAliasedToplevel(c.typeCache, scan3, c.p.aliasInits, c.p.aliased)
    endRead(scan3)

  block:
    var fin = beginRead(finalBuf)
    c.root = fin
    traverseToplevel c, fin
    endRead(fin)

  c.typeCache.closeScope()
  # Only this module's routines are split here; imported ones were split by
  # their own module.
  if c.dischargedIndexes.len > 0 or c.provenCalls.len > 0 or ownSplits.len > 0:
    applyVerdicts(finalBuf, c.dischargedIndexes, c.provenCalls, ownSplits)
  result = ensureMove c.errors

proc analyzeContractsFinalIr*(input: var TokenBuf; moduleSuffix: string; features: set[Feature]; bits: int; verbose = false): TokenBuf =
  ## Lower `input` and analyze it. nimsem lowers once and calls
  ## `analyzeFinalIr` directly.
  var finalBuf = lowerToFinalIr(input, moduleSuffix, bits)
  result = analyzeFinalIr(finalBuf, moduleSuffix, features, bits,
                          (ref Table[SymId, HooksPerType])(), verbose)

when isMainModule:
  import std / [syncio, os]
  proc main(infile: string) =
    var input = parseFromFile(infile)
    # A standalone debug driver: no target, so the host's width is stated.
    discard analyzeContractsFinalIr(input, "main", {}, sizeof(int)*8)

  main(paramStr(1))
