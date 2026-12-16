#
#           Nimony Final-IR Flow Tracker
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this
#    distribution, for details about the copyright.
#

## A **journaled** exit-summary tracker for the Final-IR nil/init analysis.
##
## It supersedes the generic value-`Tracker` (`finalir/tracker.nim`) for this pass:
## the analysis state — the definite-assignment **init-set** and the `inferle`
## **facts** — is mutated *in place* under an undo journal, so a branch costs
## O(writes-since-checkpoint), never a whole-state copy. The old tracker copied
## the init-`HashSet` twice on *every* `ite` (the `baseState`/`thenState`
## snapshots), which is O(module) per branch on deep `if/elif` chains; here a
## guard clause (`if x == nil: return`) costs a cheap rollback and *no* copy,
## and a real two-armed merge copies only the small per-branch *delta* of the
## init-set (plus the — normally tiny — fact set).
##
## The three components travel together as one `FlowState`:
## - `inits` — journaled definite-assignment set (add/remove + undo).
## - `facts` — the `inferle.Facts` engine (already journaled).
## - `borrows` — the journaled set of borrows that may be active.
## - `ovf` — inside a `{.keepOverflowFlag.}` block, a call that may have run
##   since the last signed `+`, `-` or `*` (doc/language.md: `overflowFlag()`
##   may not be read then).
##
## Control flow maps to the same operations the generic tracker documented:
## `gotoLabel`/`gotoReturn`/`gotoRaise`/`gotoContinue` record the state at a
## leave and stop fall-through; `bindLabel`/`bindReturn`/`bindRaise` join the
## accumulated exit state back into fall-through; `splitBranch`/`commitThen`/
## `mergeBranches` drive an `ite`; `takeRaise`/`mapStates` serve `try`/`finally`.
## Facts are joined by intersection at every confluence (weakest common bound —
## `inferle.merge`), matching the init-set's intersection join. Borrows are the
## *may* components: a borrow held on any incoming path is held, so they are
## joined by union; so is `ovf`: a call on any incoming path may have run.

import std/[tables, hashes, sets]
include ".." / lib / nifprelude   # SymId (and its `==`/`hash`), like the rest of nimony/
include ".." / lib / compat2      # `Hashable` for the `ExitKey` hash below
import inferle, xints

# --------------------------------------------------------------- exit keys
# These used to live in the generic `Tracker[T, L]` of `finalir/tracker.nim`,
# which this module superseded; nothing ever instantiated the generic again,
# so its one surviving part moved here.

type
  ExitKind* = enum
    ekLabel      ## a forward `jmp L`, loop-`break` (`jmp loopExit`) included
    ekReturn     ## the primitive `return`, bound by the proc root
    ekRaise      ## the primitive `raise`, bound by the nearest `except`
    ekContinue   ## the loop back-edge, bound by its `loop` header

  ExitKey*[L] = object
    ## Every way control leaves a subtree. `continue` is *not* an acyclic
    ## forward exit, but we key it here too so the loop header can pull it.
    kind*: ExitKind
    label*: L      ## meaningful only when `kind == ekLabel`

func hash*[L: Hashable](k: ExitKey[L]): Hash =
  result = hash(ord(k.kind))
  if k.kind == ekLabel:
    result = result !& hash(k.label)
  result = !$result

# `==` is left to the structural object equality: a custom `[L]`-generic `==`
# is ambiguous with system's generic `==[T]` under Nimony, and the non-label
# keys always carry `default(L)` in `label`, so field-wise equality already
# matches the intended "same kind (and same label, when a label)" semantics.

proc labelKey*[L](label: L): ExitKey[L] {.inline.} =
  ExitKey[L](kind: ekLabel, label: label)

# --------------------------------------------------------------- init-set

type
  InitJOp = enum ijAdd, ijDel
  InitJEntry = object
    op: InitJOp
    sym: SymId

  Inits* = object
    ## Journaled definite-assignment set. `incl` (a local became initialized)
    ## and `excl` (a confluence removed it — init on one path only) are both
    ## logged so any branch/confluence can be rolled back without a set copy.
    s: HashSet[SymId]
    journal: seq[InitJEntry]
    journaling: bool

func initInits*(): Inits = Inits(s: initHashSet[SymId]())
func enableJournaling*(x: var Inits) {.inline.} = x.journaling = true

func contains*(x: Inits; sym: SymId): bool {.inline.} = sym in x.s

func incl*(x: var Inits; sym: SymId) =
  if sym notin x.s:
    x.s.incl sym
    if x.journaling: x.journal.add InitJEntry(op: ijAdd, sym: sym)

func excl*(x: var Inits; sym: SymId) =
  if sym in x.s:
    x.s.excl sym
    if x.journaling: x.journal.add InitJEntry(op: ijDel, sym: sym)

func checkpoint*(x: Inits): int {.inline.} = x.journal.len

func rollbackTo*(x: var Inits; cp: int) =
  var i = x.journal.len - 1
  while i >= cp:
    let e = x.journal[i]
    case e.op
    of ijAdd: x.s.excl e.sym
    of ijDel: x.s.incl e.sym
    dec i
  x.journal.setLen cp

func addedSince(x: Inits; cp: int): HashSet[SymId] =
  ## The net keys gained since `cp`: those added in the interval and still
  ## present now. Baseline keys are never removed (definite-assignment is
  ## monotone; nested confluences only ever drop keys they themselves added),
  ## so a currently-present key added since `cp` is exactly a delta key — even
  ## if a nested branch added, dropped, then re-added it. Returned as a set (its
  ## members are unique and every caller wants membership tests).
  result = initHashSet[SymId]()
  for i in cp ..< x.journal.len:
    let e = x.journal[i]
    if e.op == ijAdd and e.sym in x.s:
      result.incl e.sym

func snapshot(x: Inits): HashSet[SymId] = x.s   # a plain value copy

# --------------------------------------------------------------- borrows

type
  BorrowInfo* = object
    borrower*: SymId   ## variable holding the borrow; upon `(kill borrower)` the borrow ends
    loc*: Cursor       ## the borrowed location, as the lowered module writes
                       ## it; `contracts_fir` reads root, fields and indices
                       ## off the tree
    info*: NifLineInfo

  BorrowJEntry = object
    added: bool
    b: BorrowInfo

  Borrows* = object
    ## Journaled set of the borrows that may be active. Two entries are the
    ## same borrow when they agree on `borrower` and `path`.
    s: seq[BorrowInfo]
    journal: seq[BorrowJEntry]
    journaling: bool

func sameBorrow(a, b: BorrowInfo): bool {.inline.} =
  a.borrower == b.borrower and toUniqueId(a.loc) == toUniqueId(b.loc)

func find(s: seq[BorrowInfo]; b: BorrowInfo): int =
  result = -1
  for i in 0 ..< s.len:
    if sameBorrow(s[i], b): return i

iterator items*(x: Borrows): BorrowInfo =
  for b in x.s: yield b

func incl*(x: var Borrows; b: BorrowInfo) =
  if x.s.find(b) < 0:
    x.s.add b
    if x.journaling: x.journal.add BorrowJEntry(added: true, b: b)

func delAt(x: var Borrows; i: int) =
  if x.journaling: x.journal.add BorrowJEntry(added: false, b: x.s[i])
  x.s.del i    # order is irrelevant, so swap-delete is fine

func endBorrowsOf*(x: var Borrows; borrower: SymId) =
  ## The borrows held by `borrower` end: it died or was rebound.
  var i = 0
  while i < x.s.len:
    if x.s[i].borrower == borrower: x.delAt i
    else: inc i

func checkpoint*(x: Borrows): int {.inline.} = x.journal.len

func rollbackTo*(x: var Borrows; cp: int) =
  var i = x.journal.len - 1
  while i >= cp:
    let e = x.journal[i]
    if e.added:
      let k = x.s.find(e.b)
      if k >= 0: x.s.del k
    else:
      x.s.add e.b
    dec i
  x.journal.setLen cp

func snapshot(x: Borrows): seq[BorrowInfo] = x.s

func union(a, b: seq[BorrowInfo]): seq[BorrowInfo] =
  result = a
  for e in b:
    if result.find(e) < 0: result.add e

func setBorrowsTo(x: var Borrows; cp: int; target: seq[BorrowInfo]) =
  ## Journaled `x := target`, rolled back to `cp` first so the diff stays small.
  x.rollbackTo cp
  var i = 0
  while i < x.s.len:
    if target.find(x.s[i]) < 0: x.delAt i
    else: inc i
  for b in target: x.incl b

# --------------------------------------------------------------- overflow flag

type
  OvfFlag* = object
    ## The callee of a call that may have run since the last signed `+`, `-`
    ## or `*`, which may have left the overflow flag at its own verdict; ""
    ## when none did. Journaled: `journal` holds the values it replaced.
    callee: string
    journal: seq[string]

func callee*(x: OvfFlag): string {.inline.} = x.callee

func set*(x: var OvfFlag; callee: string) =
  if x.callee != callee:
    x.journal.add x.callee
    x.callee = callee

func checkpoint*(x: OvfFlag): int {.inline.} = x.journal.len

func rollbackTo*(x: var OvfFlag; cp: int) =
  while x.journal.len > cp:
    x.callee = x.journal.pop()

func joinOvf(a, b: string): string {.inline.} =
  if a.len > 0: a else: b

# --------------------------------------------------------------- facts helper

proc setFactsTo(f: var Facts; cp: int; target: Facts) =
  ## Make `f` equal `target` *journaled* — roll back to `cp`, then add/remove
  ## only the cells that differ, so an enclosing checkpoint stays valid.
  f.rollbackTo cp
  var want = initTable[(VarId, VarId), xint]()
  for k in 0 ..< target.len:
    let m = target[k]
    want[(m.a, m.b)] = m.c
  var i = 0
  while i < f.len:
    let cur = f[i]
    let key = (cur.a, cur.b)
    if key in want and want.getOrDefault(key) == cur.c:
      want.del key
      inc i
    else:
      removeFactAt(f, i)          # journaled removal; rechecks slot i
  for key, cc in want:
    f.add LeXplusC(a: key[0], b: key[1], c: cc)
  f.setNilsTo target

# --------------------------------------------------------------- flow state

type
  FlowState* = object
    ## The whole analysis state, journaled in place.
    inits*: Inits
    facts*: Facts
    borrows*: Borrows
    ovf*: OvfFlag

  FlowCp* = object
    initsCp: int
    factsCp: int
    borrowsCp: int
    ovfCp: int

  FlowSnap* = object
    ## A materialized state, stashed at a pending exit or held while the other
    ## arm of a genuine (both-fall-through) confluence is analyzed. Also the
    ## accumulator type the driver folds N-way (`case`/`try`) merges into.
    inits: HashSet[SymId]
    facts: Facts
    borrows: seq[BorrowInfo]
    ovf: string

func initFlowState*(): FlowState =
  result = FlowState(inits: initInits(), facts: createFacts())
  result.inits.enableJournaling()
  result.facts.enableJournaling()
  result.borrows.journaling = true

func checkpoint*(fs: FlowState): FlowCp {.inline.} =
  FlowCp(initsCp: fs.inits.checkpoint, factsCp: fs.facts.checkpoint,
         borrowsCp: fs.borrows.checkpoint, ovfCp: fs.ovf.checkpoint)

func rollbackTo*(fs: var FlowState; cp: FlowCp) {.inline.} =
  fs.inits.rollbackTo cp.initsCp
  fs.facts.rollbackTo cp.factsCp
  fs.borrows.rollbackTo cp.borrowsCp
  fs.ovf.rollbackTo cp.ovfCp

func snapshot*(fs: FlowState): FlowSnap =
  FlowSnap(inits: fs.inits.snapshot, facts: snapshotFacts(fs.facts),
           borrows: fs.borrows.snapshot, ovf: fs.ovf.callee)

func borrowsOf*(snap: FlowSnap): seq[BorrowInfo] {.inline.} = snap.borrows
func ovfOf*(snap: FlowSnap): string {.inline.} = snap.ovf

func inclInits*(fs: var FlowState; snap: FlowSnap) =
  ## Add `snap`'s inits to `fs` (journaled).
  for s in snap.inits: fs.inits.incl s

func inclBorrows*(fs: var FlowState; bs: seq[BorrowInfo]) =
  ## Add `bs` to the borrows that may be active (journaled): the may-join of
  ## the current state with a state that reaches the same point.
  for b in bs: fs.borrows.incl b

func inheritInits*(dst: var FlowState; src: FlowState) =
  ## Seed `dst`'s init-set with `src`'s — used at a *closure* boundary so a
  ## captured outer local stays proven-initialized inside the nested body.
  for s in src.inits.snapshot:
    dst.inits.incl s

proc joinSnap*(a, b: FlowSnap): FlowSnap =
  ## The lattice join (⊔): a var is initialized only if init on both sides, and
  ## a fact holds only if it holds on both (weakest common bound).
  var inits = initHashSet[SymId]()
  # iterate the smaller set (a HashSet never shrinks its slot array, so sizing
  # the result off `.len` matters for large procs)
  if a.inits.len <= b.inits.len:
    for x in a.inits:
      if x in b.inits: inits.incl x
  else:
    for x in b.inits:
      if x in a.inits: inits.incl x
  FlowSnap(inits: inits, facts: join(a.facts, b.facts),
           borrows: union(a.borrows, b.borrows), ovf: joinOvf(a.ovf, b.ovf))

proc setTo*(fs: var FlowState; cp: FlowCp; snap: FlowSnap) =
  ## Journaled `fs := snap`, rolled back to `cp` first so the diff stays small.
  fs.inits.rollbackTo cp.initsCp
  var toDel: seq[SymId] = @[]
  for k in fs.inits.snapshot:
    if k notin snap.inits: toDel.add k
  for k in toDel: fs.inits.excl k
  for k in snap.inits:
    fs.inits.incl k
  setFactsTo(fs.facts, cp.factsCp, snap.facts)
  setBorrowsTo(fs.borrows, cp.borrowsCp, snap.borrows)
  fs.ovf.rollbackTo cp.ovfCp
  fs.ovf.set snap.ovf

# --------------------------------------------------------------- the tracker

type
  ExitJEntry = object
    key: ExitKey[SymId]
    had: bool
    old: FlowSnap

  FlowTracker* = object
    live*: bool                       ## is fall-through reachable here?
    exits: Table[ExitKey[SymId], FlowSnap]
    journal: seq[ExitJEntry]          ## undo log for `exits` (an `ite` uses it)

  Branch* = object
    ## Snapshot carried from `splitBranch` to `mergeBranches`.
    baseLive: bool
    cp: FlowCp
    ejcp: int
    thenLive: bool
    thenInits: HashSet[SymId]         ## the then-branch's init *delta*
    thenFacts: Facts                  ## the then-branch's facts (if it lives)
    thenBorrows: seq[BorrowInfo]      ## the then-branch's borrows (if it lives)
    thenOvf: string                   ## the then-branch's `ovf` (if it lives)
    thenDelta: seq[ExitJEntry]        ## the then-branch's net exit contributions

func initFlowTracker*(): FlowTracker =
  FlowTracker(live: true, exits: initTable[ExitKey[SymId], FlowSnap]())

# ---- journaled `exits` access

func jPut(tr: var FlowTracker; key: ExitKey[SymId]; val: sink FlowSnap) =
  if key in tr.exits:
    tr.journal.add ExitJEntry(key: key, had: true, old: getOrDefault(tr.exits, key))
  else:
    tr.journal.add ExitJEntry(key: key, had: false)
  tr.exits[key] = val

func jDel(tr: var FlowTracker; key: ExitKey[SymId]) =
  if key in tr.exits:
    tr.journal.add ExitJEntry(key: key, had: true, old: getOrDefault(tr.exits, key))
    tr.exits.del key

# ---- leaving

proc joinExit(tr: var FlowTracker; key: ExitKey[SymId]; snap: sink FlowSnap) =
  if key in tr.exits:
    jPut(tr, key, joinSnap(getOrDefault(tr.exits, key), snap))
  else:
    jPut(tr, key, snap)

proc leaveVia(tr: var FlowTracker; fs: FlowState; key: ExitKey[SymId]) =
  ## Record the current state at `key` (joining with any earlier arrival) and
  ## stop falling through. A leave from a dead point is unreachable — ignored.
  if tr.live:
    joinExit(tr, key, snapshot(fs))
    tr.live = false

proc gotoLabel*(tr: var FlowTracker; fs: FlowState; label: SymId) {.inline.} =
  leaveVia(tr, fs, labelKey(label))
proc gotoReturn*(tr: var FlowTracker; fs: FlowState) {.inline.} =
  leaveVia(tr, fs, ExitKey[SymId](kind: ekReturn))
proc gotoRaise*(tr: var FlowTracker; fs: FlowState) {.inline.} =
  leaveVia(tr, fs, ExitKey[SymId](kind: ekRaise))
proc gotoContinue*(tr: var FlowTracker; fs: FlowState) {.inline.} =
  leaveVia(tr, fs, ExitKey[SymId](kind: ekContinue))

# ---- binding

proc bindKey(tr: var FlowTracker; fs: var FlowState; key: ExitKey[SymId]) =
  ## Consume `key`: join its accumulated state into fall-through and drop it.
  ## The journaled `setTo` diffs from the current state (a checkpoint taken here
  ## rolls back nothing), so an enclosing branch's checkpoint stays valid.
  if key in tr.exits:
    let landed = getOrDefault(tr.exits, key)
    jDel(tr, key)
    let here = fs.checkpoint
    if tr.live:
      setTo(fs, here, joinSnap(snapshot(fs), landed))
    else:
      setTo(fs, here, landed)
      tr.live = true

proc bindLabel*(tr: var FlowTracker; fs: var FlowState; label: SymId) {.inline.} =
  bindKey(tr, fs, labelKey(label))
proc bindReturn*(tr: var FlowTracker; fs: var FlowState) {.inline.} =
  bindKey(tr, fs, ExitKey[SymId](kind: ekReturn))
proc bindRaise*(tr: var FlowTracker; fs: var FlowState) {.inline.} =
  bindKey(tr, fs, ExitKey[SymId](kind: ekRaise))

func dropContinue*(tr: var FlowTracker) {.inline.} =
  ## The loop header consumes the back-edge; a one-pass forward analysis drops it.
  jDel(tr, ExitKey[SymId](kind: ekContinue))

func pending*(tr: FlowTracker; key: ExitKey[SymId]): bool {.inline.} =
  key in tr.exits

# ---- except / finally

func takeRaise*(tr: var FlowTracker): bool =
  ## Drop the accumulated `raise` state (an `except` handler resumes from the
  ## conservative pre-`try` state, so it needs only whether a raise was pending).
  let key = ExitKey[SymId](kind: ekRaise)
  result = key in tr.exits
  if result: jDel(tr, key)

# ---- branching

func exitsCheckpoint*(tr: FlowTracker): int {.inline.} = tr.journal.len

func stashExits*(tr: var FlowTracker): seq[(ExitKey[SymId], FlowSnap)] =
  ## Takes the pending exits out (journaled), so that the table then holds
  ## only the exits taken from here on. `restoreExits` joins them back in.
  result = @[]
  for key, snap in tr.exits: result.add (key, snap)
  for e in result: jDel(tr, e[0])

proc restoreExits*(tr: var FlowTracker; saved: seq[(ExitKey[SymId], FlowSnap)]) =
  for e in saved: joinExit(tr, e[0], e[1])

func rollbackExits*(tr: var FlowTracker; cp: int) =
  ## Undo every exit-table mutation since `exitsCheckpoint` returned `cp`.
  while tr.journal.len > cp:
    let e = tr.journal[tr.journal.len - 1]
    tr.journal.setLen(tr.journal.len - 1)
    if e.had: tr.exits[e.key] = e.old
    else: tr.exits.del e.key

func splitBranch*(tr: var FlowTracker; fs: FlowState): Branch =
  Branch(baseLive: tr.live, cp: fs.checkpoint, ejcp: tr.journal.len)

func commitThen*(tr: var FlowTracker; fs: var FlowState; b: var Branch) =
  ## After the then-branch: capture its delta (init keys, facts, exit
  ## contributions), then roll `fs` and `exits` back to the baseline so the
  ## else-branch starts clean. No whole-state copy — only the small delta.
  b.thenLive = tr.live
  if b.thenLive:
    b.thenInits = fs.inits.addedSince(b.cp.initsCp)
    b.thenFacts = snapshotFacts(fs.facts)
    b.thenBorrows = fs.borrows.snapshot
    b.thenOvf = fs.ovf.callee
  # distinct exit keys the then-branch touched, with their post-then values
  b.thenDelta = @[]
  var seen = initHashSet[ExitKey[SymId]]()
  var i = tr.journal.len - 1
  while i >= b.ejcp:
    let k = tr.journal[i].key
    if not containsOrIncl(seen, k):
      if k in tr.exits:
        b.thenDelta.add ExitJEntry(key: k, had: true, old: getOrDefault(tr.exits, k))
      else:
        b.thenDelta.add ExitJEntry(key: k, had: false)
    dec i
  rollbackExits(tr, b.ejcp)
  # roll the state back to the baseline the then-branch started from
  fs.rollbackTo b.cp
  tr.live = b.baseLive

proc mergeBranches*(tr: var FlowTracker; fs: var FlowState; b: Branch) =
  ## After the else-branch: join the then-branch (in `b`) with the current
  ## else-branch (in `fs`/`tr`). Fall-through survives iff *some* arm falls
  ## through; a leaving arm drops out (guard-clause style).
  for e in b.thenDelta:
    if e.had:
      if e.key in tr.exits:
        jPut(tr, e.key, joinSnap(getOrDefault(tr.exits, e.key), e.old))
      else:
        jPut(tr, e.key, e.old)
  let elseLive = tr.live
  if b.thenLive and elseLive:
    # merged init-set = baseline + (thenDelta ∩ elseDelta); merged facts = ⊔.
    let elseDelta = fs.inits.addedSince(b.cp.initsCp)
    let mergedFacts = join(b.thenFacts, fs.facts)
    fs.inits.rollbackTo b.cp.initsCp
    for k in elseDelta:
      if k in b.thenInits: fs.inits.incl k
    setFactsTo(fs.facts, b.cp.factsCp, mergedFacts)
    fs.inclBorrows b.thenBorrows   # `fs` holds the else-branch's borrows
    let mergedOvf = joinOvf(b.thenOvf, fs.ovf.callee)
    fs.ovf.rollbackTo b.cp.ovfCp
    fs.ovf.set mergedOvf
    tr.live = true
  elif b.thenLive:
    # else left; the post-`if` state is the then-branch's.
    fs.rollbackTo b.cp
    for k in b.thenInits: fs.inits.incl k
    setFactsTo(fs.facts, b.cp.factsCp, b.thenFacts)
    setBorrowsTo(fs.borrows, b.cp.borrowsCp, b.thenBorrows)
    fs.ovf.set b.thenOvf
    tr.live = true
  else:
    tr.live = elseLive   # `fs` already holds the else-branch state

func backEdgeBorrows*(tr: FlowTracker): seq[BorrowInfo] =
  ## The borrows that reach the loop's back-edge. The body is analyzed once,
  ## from the pre-loop state, but a loop may stop after any iteration: what
  ## the body leaves borrowed is also borrowed after the loop.
  let key = ExitKey[SymId](kind: ekContinue)
  if key in tr.exits: result = getOrDefault(tr.exits, key).borrows
  else: result = @[]

func backEdgeOvf*(tr: FlowTracker): string =
  ## The `ovf` that reaches the loop's back-edge: what the next iteration
  ## starts with, joined with the loop's entry.
  let key = ExitKey[SymId](kind: ekContinue)
  if key in tr.exits: result = getOrDefault(tr.exits, key).ovf
  else: result = ""
