## Very simple copy propagation and dead store elimination as it might be the
## result of inlining.
##
## ```
## var x = f()
## var y = x
## use y
## -->
## var x = f()
## use x
## ```
##
## We do this transformation only for local variables that have its address not
## been taken. We can also only do this if `x` is not changed after `y` was bound
## to it. But if `y` is changed and then `x` is used after the binding the
## optimization is not correct either!
##
## And finally should `x` be used after `y` has been killed that is fine. Only the
## statements between the binding and its `kill` instruction matter.
##
## Dead store elimination is simpler: Every assignment such as `local = f()` or
## binding `let local = f()` is dead code if `local` is not used afterward.
##
## Implementation (mirrors `cse.nim`: nifcore cursors + `patchsets` for the
## rewrite, `trackers` for the flow-sensitive state across `if`/`case`/loop/
## `jmp`/`lab`).
##
## The whole pass rests on one observation the docstring makes: we restrict both
## the copied variable `y` and its source `x` to **local** variables whose
## **address is never taken**. Such a local cannot be mutated by a call or a
## through-pointer store — only by a direct assignment to it. That removes all the
## aliasing reasoning: the copy `y = x` stays valid until something assigns to `x`
## or to `y`. The read-only addr-taken classification (`computeStableAT`) extends the
## club: an addr-taken local whose storage is provably never written — every escape
## of its address only feeds reads, per the callee function summaries — is just as
## safe, and a copy of such a frozen local may even be substituted on an `addr`
## spine, deleting the inliner's defensive by-value copies.
##
## * A flow-sensitive `copyOf: SymId -> SymId` (a branch-aware `Tracker`) records
##   that `y` currently holds the same value as `x`. At a value-use of `y` we
##   rewrite the token to `x`. The source is resolved to its *root* at bind time,
##   so chains (`z = y = x`) collapse to `z -> x` directly. Bindings come from
##   both `var y = x` **and** `y = x` (assignment-shaped copies are what inlining
##   actually produces).
## * A parallel `litOf` tracker snapshots leaf literals (`y = 5`, `y = (true)`).
##   A snapshot is a value, not an alias: it survives a later write to the
##   symbol that happened to hold those bits at bind time (`var x = 5; var y = x;
##   x = 6; use y` → `use 5`).
## * A parallel `exprOf` tracker snapshots a pure value expression
##   (`var t = (x & M)`) the same way `addrOf` snapshots a stable address:
##   a single-read local's initializer is spliced into its one read, so the
##   inliner's expression temps feed their consumer directly instead of
##   paying a materialize-and-move. The snapshot dies when any symbol it
##   reads is written (its `exprDeps`), exactly like an address snapshot.
## * An assignment to a local's **storage** invalidates that local as a copy
##   (its value changed) and every alias `k` with `copyOf[k] == s`. A
##   through-pointer store (`(*p).f = v`) writes the pointee, not `p` — `p` is
##   only read, so copies of `p` stay valid. Calls invalidate nothing — see above.
## * On an assignment LHS, the storage spine is not substituted (`&y` ≠ `&x`
##   even when `y == x`), but a `deref`/`pat` breaks that spine: `(*p2).f = v`
##   with `p2 = p` rewrites to `(*p).f = v`.
## * **Dead store elimination** of the now-useless `var y = x` / `y = x` (and of
##   any pure leaf-initialised local that ends up unused) falls out for free: a
##   local binding to a side-effect-free leaf is a deletion candidate, and we
##   delete it iff every *read* was rewritten away (`subst + pureWrites == uses`).
##   A surviving un-rewritten use — an impure reassignment, an `addr` operand,
##   or a read past an invalidation — keeps the decl. Deleted stmts become `.`.
## * **Overwritten field stores** (#3466): `x.f = v` followed by `x = rhs`
##   with no read of `x` in between is dead, whatever `x` is — addr-taken
##   local or global — because the walk only carries such a pending store
##   across straight-line code that provably cannot observe it: anything that
##   reads memory behind a name (`call`, `instr`, `deref`, `pat`) or any
##   control flow forgets every pending store, and a read of `x` itself
##   forgets `x`'s. The value `v` must be pure (deleting it loses no effect)
##   and `rhs` must write the field: an `oconstr` of a `union` names only
##   its active member, so the path is checked against the constructor.
##   A later store to the same field or an enclosing one (`x.f.g = v;
##   x.f = w`) is the same overwrite.

import std / [tables, sets, hashes, assertions]
import ".." / ".." / "lib" / nifcoreparse   # re-exports nifcore
import ".." / ".." / "lib" / nifcdecl        # stmtKind/exprKind/substructureKind
from ".." / ".." / "lib" / lengaa import lvalueRoot
import trackers, patchsets
import accesspaths                            # indexesVariably
import aliasing                               # pointerBearing
import cse                                    # FunctionSummary + SummaryResolver:
                                              # the read-only addr-taken
                                              # classification consults callee
                                              # summaries (see `scanStab`)
import ".." / nifmodules                      # MainModule (foreign summary lookup)
import ".." / typenav                         # navigateToObjectBody: is a pointee an aggregate?

# ---- nifcore helpers ------------------------------------------------------

func child0(c: Cursor): Cursor {.inline.} =
  result = c
  inc result

const LeafKinds = {Symbol, IntLit, UIntLit, FloatLit, CharLit, StrLit}
  ## Side-effect-free initializers a dead local binding may be deleted with.

proc isLeafLit*(n: Cursor): bool {.inline.} =
  ## A side-effect-free literal we can snapshot: atoms and `(true)`/`(false)`.
  ## `(suf 7 "i64")` is how hexer writes a typed integer literal after inlining;
  ## treating it as a non-leaf left `var size = 7i64; memcpy(..., size)` as a
  ## runtime memcpy of a register — the 7-byte string-prefix sync never unrolled.
  ## Not `(nil)`: substituting `nil` into a pointer use like `(deref p)` /
  ## `(dot (deref p) f)` drops p's pointee type, and arkham then sees a field
  ## access on `(void)`. Not a `Symbol` — that is a copy source.
  case n.kind
  of IntLit, UIntLit, FloatLit, CharLit, StrLit: true
  of TagLit:
    if n.exprKind in {TrueC, FalseC}: true
    elif n.exprKind == SufC:
      var t = n; inc t
      isLeafLit(t)
    else: false
  else: false

proc isStableAddrExpr(c: Cursor; deps: var seq[SymId]): bool =
  ## `(haddr L)` / `(addr L)` over a *stable spine*: a projection chain whose
  ## address is computed from slot values alone — symbols, field offsets,
  ## constant or symbol indices, a `deref`/`pat` step through a pointer held in
  ## a slot. A `deref`/`pat` whose *value* is needed (the pointer of an outer
  ## step, as in `addr p.next[]`, or an index) loads memory and is refused.
  ## Evaluating such an expression reads no memory beyond the named slots in
  ## `deps`, so the address stays valid exactly as long as none of `deps` is
  ## assigned — the invalidation copyprop already tracks. This is the compound
  ## sibling of the inliner's bare-symbol `isStableAddrArg`: `inc st.tags`
  ## splices as `(var :p (ptr T) (haddr (dot (deref st) tags)))` and the temp
  ## must be propagated here for the rewriter's `deref_addr` rule to fold it.
  if c.kind != TagLit or c.exprKind notin AddrKinds: return false
  proc spine(n: var Cursor; deps: var seq[SymId]; loaded: bool): bool =
    ## Consume exactly one node; false on any shape whose evaluation could read
    ## memory beyond a named slot or have effects. `loaded`: the node's value is
    ## read, not only its address.
    case n.kind
    of Symbol:
      deps.add symId(n)
      skip n
      result = true
    of IntLit, UIntLit:
      skip n
      result = true
    of TagLit:
      case n.exprKind
      of DotC:
        result = true
        n.into:
          if n.hasMore: result = spine(n, deps, loaded)   # base
          while n.hasMore: skip n                 # field selector, inheritance
      of DerefC:
        result = false
        n.into:
          if n.hasMore: result = spine(n, deps, true)   # the pointer value
          while n.hasMore:
            skip n
            result = false
        if loaded: result = false
      of AtC, PatC:
        let isPat = n.exprKind == PatC
        result = false
        n.into:
          if n.hasMore:                           # base: an array or a pointer
            result = spine(n, deps, loaded or isPat)
          if n.hasMore:                           # index is a value too
            if not spine(n, deps, true): result = false
          while n.hasMore:
            skip n
            result = false
        if isPat and loaded: result = false
      of ConvC, CastC:
        result = false
        n.into:
          if n.hasMore: skip n                    # the type
          if n.hasMore: result = spine(n, deps, loaded)
          while n.hasMore:
            skip n
            result = false
      of AddC, SubC, MulC:
        # `a[ai + j]`: an index computed from slot values by arithmetic that
        # cannot fault reads no memory either. `(op T a b)`.
        result = true
        n.into:
          if n.hasMore: skip n                    # the type
          while n.hasMore:
            if not spine(n, deps, true): result = false
      else:
        skip n
        result = false
    else:
      inc n
      result = false
  var op = child0(c)
  result = spine(op, deps, false)

proc isPureValueExpr(c: Cursor): bool =
  ## True for an expression whose evaluation has no effect and cannot fault:
  ## symbols, literals, field reads of named slots, conversions and non-trapping
  ## arithmetic. False for a call, a `deref`/index (may fault), `div`/`mod` (may
  ## trap), a constructor, an `ovf` — anything whose evaluation is itself an
  ## observable event.
  ##
  ## What it buys: a store of such an expression to a local that nothing reads
  ## can simply be deleted, and so can the local. That is ordinary dead-code
  ## elimination, and it is what the specialized copies of an unswitched loop
  ## need — the temp that fed the hoisted test is still computed once per
  ## iteration and read nowhere, which is most of the cost the unswitch set out
  ## to remove (`unswitch.nim`).
  proc walk(n: var Cursor): bool =
    case n.kind
    of Symbol, IntLit, UIntLit, FloatLit, CharLit, StrLit:
      skip n
      result = true
    of TagLit:
      case n.exprKind
      of TrueC, FalseC, SufC, NilC:
        skip n
        result = true
      of NotC, AndC, OrC, EqC, NeqC, LeC, LtC:
        result = true
        n.into:
          while n.hasMore:
            if not walk(n): result = false
      of AddC, SubC, MulC, NegC, ShlC, ShrC, BitandC, BitorC, BitxorC, BitnotC,
         ConvC, CastC:
        # all of these carry their result type as the first child
        result = true
        n.into:
          if n.hasMore: skip n
          while n.hasMore:
            if not walk(n): result = false
      of DotC:
        # `(dot BASE field depth)` — a field read of a named slot; the base
        # spine must be pure too, the selector and depth are metadata
        result = true
        n.into:
          if n.hasMore:
            if not walk(n): result = false
          while n.hasMore: skip n
      else:
        skip n
        result = false
    else:
      inc n
      result = false
  var n = c
  result = walk(n)

# ---- context --------------------------------------------------------------

type
  FieldStore = object
    ## A pending `(asgn (dot … (dot x f0) … fn) v)`: `path` is `f0 … fn`.
    pos: int
    path: seq[SymId]

  Context = object
    orig: ptr TokenBuf
    copyOf: Tracker[SymId, SymId]      ## y -> x: y currently aliases x
    litOf: Tracker[SymId, int]         ## y -> (litPos+1): y currently holds that leaf
    addrOf: Tracker[SymId, int]        ## p -> (addrPos+1): p holds that stable `(haddr …)`
    addrDeps: Table[int, seq[SymId]]   ## addrPos -> spine symbols the address depends on
    addrDepth: Table[int, int]         ## addrPos -> loop depth of its definition
    exprOf: Tracker[SymId, int]        ## t -> (exprPos+1): t holds that pure expression
    exprDeps: Table[int, seq[SymId]]   ## exprPos -> symbols the expression reads
    exprDepth: Table[int, int]         ## exprPos -> loop depth of its definition
    loopDepth: int                     ## loops enclosing the current position
    pinned: HashSet[SymId]             ## spine symbols a snapshot may splice: never delete
    addrTaken: HashSet[SymId]          ## syms whose address is taken anywhere
    stableAT: HashSet[SymId]           ## addr-taken syms proven read-only for the
                                       ## whole body (see `computeStableAT`): they
                                       ## participate in copy prop like any other
                                       ## local, and a copy of such a frozen local
                                       ## may even be substituted on an addr spine
    scalarHomed: HashSet[SymId]        ## locals declared with a register-sized
                                       ## type (int/float/char/bool/ptr): eliding
                                       ## their copy on an addr spine would move
                                       ## the addr-taken-ness onto the source and
                                       ## pin a register-homed value to the stack
                                       ## — a measured pessimization (bif's
                                       ## appendU64 varint writer, +8% wall), so
                                       ## the storage substitution skips them
    writtenEver: HashSet[SymId]        ## storage roots of every direct or
                                       ## deref-of-addr store in the body
    localDefs: HashSet[SymId]          ## syms declared by a local `(var …)`
    pointees: Table[SymId, Cursor]     ## local `(var :p . (ptr T) …)` → `T`
    m: ptr MainModule                  ## type context; nil ⇒ every pointee is opaque
    useCount: Table[SymId, int]        ## every `Symbol` token per sym,
                                       ## `asgn` targets included
    asgnTargets: Table[SymId, int]     ## of those, the plain `(asgn sym …)` targets
    substCount: Table[SymId, int]      ## uses we rewrote away per sym
    substPos: HashSet[int]             ## positions of the reads rewritten away
    nonFoldSplices: Table[SymId, seq[int]]  ## address binding -> the reads it was
                                       ## spliced into WITHOUT a `deref` to fold
                                       ## (`deleteDeadLocals` takes them back when
                                       ## the binding survives)
    addedReads: Table[SymId, int]      ## reads a rewrite introduced: `y` → `x` adds one to `x`
    writeSites: Table[SymId, seq[int]] ## pure (leaf/symbol RHS) write positions
    names: Table[SymId, string]        ## sym -> its textual name (for synthesis)
    delCandidates: Table[SymId, int]   ## deletable local binding -> its decl pos
    scopeDecls: seq[seq[SymId]]        ## locals declared at each open `(scope)`
    closedLocals: HashSet[SymId]       ## locals of every `(scope)` already left
    fieldStores: Table[SymId, seq[FieldStore]]
                                       ## x -> pure `(asgn (dot x …) v)` stores
                                       ## nothing has read yet (straight-line
                                       ## only, see `forgetFieldStores`)
    deadFieldStores: seq[int]          ## positions of the overwritten ones
    patchset: Patchset
    synth: seq[TokenBuf]

proc createContext(orig: ptr TokenBuf; m: ptr MainModule = nil): Context =
  result = Context(orig: orig, m: m,
          pointees: initTable[SymId, Cursor](),
          copyOf: initTracker[SymId, SymId](),
          litOf: initTracker[SymId, int](),
          addrOf: initTracker[SymId, int](),
          addrDeps: initTable[int, seq[SymId]](),
          addrDepth: initTable[int, int](),
          exprOf: initTracker[SymId, int](),
          exprDeps: initTable[int, seq[SymId]](),
          exprDepth: initTable[int, int](),
          pinned: initHashSet[SymId](),
          addrTaken: initHashSet[SymId](),
          stableAT: initHashSet[SymId](),
          scalarHomed: initHashSet[SymId](),
          writtenEver: initHashSet[SymId](),
          localDefs: initHashSet[SymId](),
          useCount: initTable[SymId, int](),
          asgnTargets: initTable[SymId, int](),
          substCount: initTable[SymId, int](),
          substPos: initHashSet[int](),
          nonFoldSplices: initTable[SymId, seq[int]](),
          addedReads: initTable[SymId, int](),
          writeSites: initTable[SymId, seq[int]](),
          names: initTable[SymId, string](),
          delCandidates: initTable[SymId, int](),
          scopeDecls: @[newSeq[SymId]()],
          closedLocals: initHashSet[SymId](),
          fieldStores: initTable[SymId, seq[FieldStore]](),
          deadFieldStores: @[],
          patchset: initPatchset(orig),
          synth: @[])

proc resolve(c: Context; s: SymId): SymId =
  ## Chase `s` to the root of its copy chain. Bindings are stored flat (resolved
  ## at bind time) so this is usually a single step; the loop only guards against
  ## a degenerate chain.
  result = s
  var guard = 0
  while true:
    let nxt = c.copyOf[result]
    if nxt == SymId(0): break
    result = nxt
    inc guard
    if guard > 1_000_000: break

# ---- invalidation ---------------------------------------------------------

proc invalidate(c: var Context; s: SymId) =
  ## `s` was written: it is no longer a copy of anything and no longer holds
  ## a snapshotted literal. Every alias whose source is `s` is now stale as a
  ## *symbol* copy; a literal snapshot on the alias is independent and stays.
  if s == SymId(0): return
  c.copyOf[s] = SymId(0)
  c.litOf[s] = 0
  c.addrOf[s] = 0
  c.exprOf[s] = 0
  var toClear: seq[SymId] = @[]
  for k, v in c.copyOf.pairs:
    if v == s: toClear.add k
  for k in toClear:
    c.copyOf[k] = SymId(0)
  # An address snapshot is a value computed from its spine symbols' slots;
  # a write to any of them recomputes to a different address, so unlike a
  # literal snapshot it does not survive.
  toClear.setLen 0
  for k, v in c.addrOf.pairs:
    if v != 0 and s in c.addrDeps.getOrDefault(v - 1): toClear.add k
  for k in toClear:
    c.addrOf[k] = 0
  # A snapshotted pure expression recomputes from its symbols' current
  # values, so a write to any of them kills the snapshot too.
  toClear.setLen 0
  for k, v in c.exprOf.pairs:
    if v != 0 and s in c.exprDeps.getOrDefault(v - 1): toClear.add k
  for k in toClear:
    c.exprOf[k] = 0

func isEligible(c: Context; s: SymId): bool {.inline.} =
  ## A local can participate in copy prop when nothing can mutate it behind the
  ## pass's back: either its address is never taken (only direct assignments —
  ## which `trAsgn` sees — change it), or it is `stableAT` — its address is
  ## taken but the whole-body classification proved it is never written at all.
  s != SymId(0) and s in c.localDefs and
    (s notin c.addrTaken or s in c.stableAT)

proc keepsScaledAddress(c: Context; dest: SymId; src: Cursor): bool =
  ## `var p = addr a[i].f` is worth keeping, not splicing back into its uses,
  ## when `p` points at an aggregate, is read more than once and the address
  ## scales a variable index: an aggregate's stride is rarely an addressing
  ## mode's scale (1, 2, 4, 8), so every spliced `(deref p)` would pay a
  ## multiply and an add for the address `p` holds — SROA's per-field loads
  ## of `var o = a[i]` are this, nine of them for one object. A single use or
  ## a scalar pointee folds as before: `inc a[i]` indexes for free.
  result = false
  if c.m == nil: return
  let reads = c.useCount.getOrDefault(dest) - c.asgnTargets.getOrDefault(dest)
  if reads < 2: return
  if dest notin c.pointees: return
  if not indexesVariably(child0(src)): return
  let t = navigateToObjectBody(c.m[], c.pointees.getOrDefault(dest))
  result = t.kind == TagLit and t.typeKind in {ObjectT, UnionT, ArrayT}

proc isAffineValue(c: Cursor; deps: var seq[SymId]): bool =
  ## `(add T x y)` / `(sub T x y)` / `(mul T x y)` over symbols and integer
  ## literals, nested: an index like `ai + j`. Its value depends on slot values
  ## alone and evaluating it cannot fault.
  proc walk(n: var Cursor; deps: var seq[SymId]): bool =
    case n.kind
    of Symbol:
      deps.add symId(n)
      skip n
      result = true
    of IntLit, UIntLit:
      skip n
      result = true
    of TagLit:
      if n.exprKind in {AddC, SubC, MulC}:
        result = true
        n.into:
          if n.hasMore: skip n                    # the type
          while n.hasMore:
            if not walk(n, deps): result = false
      else:
        skip n
        result = false
    else:
      inc n
      result = false
  if c.kind != TagLit: return false
  var n = c
  result = walk(n, deps)

proc pureExprDeps(c: Cursor; deps: var seq[SymId]) =
  ## The symbols a pure value expression reads — the walk of
  ## `isPureValueExpr` (which the caller has already accepted), collecting
  ## reads: a `(dot …)` contributes only its base, a typed op skips its
  ## result type, a `(suf v "ty")` only its value.
  proc walk(n: var Cursor; deps: var seq[SymId]) =
    case n.kind
    of Symbol:
      deps.add symId(n)
      skip n
    of TagLit:
      case n.exprKind
      of TrueC, FalseC, NilC:
        skip n
      of SufC:
        n.into:
          if n.hasMore: walk(n, deps)
          while n.hasMore: skip n
      of NotC, AndC, OrC, EqC, NeqC, LeC, LtC:
        n.into:
          while n.hasMore: walk(n, deps)
      of AddC, SubC, MulC, NegC, ShlC, ShrC, BitandC, BitorC, BitxorC, BitnotC,
         ConvC, CastC:
        n.into:
          if n.hasMore: skip n          # result type
          while n.hasMore: walk(n, deps)
      of DotC:
        n.into:
          if n.hasMore: walk(n, deps)   # base; field selector + depth are metadata
          while n.hasMore: skip n
      else:
        skip n
    else:
      inc n
  var n = c
  walk(n, deps)

proc bindCopy(c: var Context; dest: SymId; src: Cursor) =
  ## Record that `dest` now holds `src`'s value. A leaf literal is snapshotted
  ## (survives a later write to a symbol that happened to hold the same bits);
  ## a symbol copy lasts until either side is assigned.
  if not c.isEligible(dest): return
  c.addrOf[dest] = 0
  c.exprOf[dest] = 0
  if isLeafLit(src):
    c.litOf[dest] = cursorToPosition(c.orig[], src) + 1
    c.copyOf[dest] = SymId(0)
  elif src.kind == Symbol:
    let root = resolve(c, symId(src))
    let lp = c.litOf[root]
    if lp != 0:
      # Snapshot the literal; independent of the source from here on.
      c.litOf[dest] = lp
      c.copyOf[dest] = SymId(0)
    elif c.isEligible(root) and root != dest:
      c.copyOf[dest] = root
      c.litOf[dest] = 0
    else:
      c.copyOf[dest] = SymId(0)
      c.litOf[dest] = 0
  else:
    c.copyOf[dest] = SymId(0)
    c.litOf[dest] = 0
    # The inliner's by-address residue: `var p = (haddr LVAL)` for a compound
    # LVAL (`inc st.tags`). Snapshot the address expression when its spine is
    # stable (every spine symbol a non-addr-taken local/param): substituting it
    # into `(deref p)` re-forms `(deref (haddr LVAL))`, which the rewrite
    # engine's `deref_addr` rule then folds back to the plain lvalue.
    var deps: seq[SymId] = @[]
    if (isStableAddrExpr(src, deps) and not keepsScaledAddress(c, dest, src)) or
        (c.useCount.getOrDefault(dest) - c.asgnTargets.getOrDefault(dest) == 1 and
         isAffineValue(src, deps)):
      var ok = true
      for d in deps:
        # `p = addr p[1]` reads the old `p`: the address does not describe the
        # value `p` holds from here on.
        if d == dest or not c.isEligible(d):
          ok = false
          break
      if ok:
        let pos = cursorToPosition(c.orig[], src)
        c.addrOf[dest] = pos + 1
        c.addrDeps[pos] = deps
        c.addrDepth[pos] = c.loopDepth
        # The spliced copies keep reading the spine symbols, but `useCount`
        # was taken before splicing — never delete their decls.
        for d in deps: c.pinned.incl d
    # The value-expression sibling of the address snapshot above: a
    # single-read local bound to a pure expression (`var t = (x shr 2) and
    # M`, the inliner's expression temps) splices that expression into its
    # one read. Same discipline as `addrOf`: single use (splicing must not
    # duplicate the computation), every read symbol eligible (a write the
    # pass cannot see would stale the snapshot), never the dest itself.
    if c.addrOf[dest] == 0 and
       c.useCount.getOrDefault(dest) - c.asgnTargets.getOrDefault(dest) == 1 and
       isPureValueExpr(src):
      deps.setLen 0
      pureExprDeps(src, deps)
      var ok = deps.len > 0
      for d in deps:
        if d == dest or not c.isEligible(d):
          ok = false
          break
      if ok:
        let pos = cursorToPosition(c.orig[], src)
        c.exprOf[dest] = pos + 1
        c.exprDeps[pos] = deps
        c.exprDepth[pos] = c.loopDepth
        for d in deps: c.pinned.incl d

# ---- overwritten field stores ---------------------------------------------

proc forgetFieldStores(c: var Context) {.inline.} =
  ## Control flow, or a read that may reach any storage: every pending field
  ## store may be observed, so none of them may be deleted later.
  c.fieldStores.clear()

proc forgetFieldStoreReads(c: var Context; n: Cursor) =
  ## `n` is evaluated: a pending store to a symbol it names may be read by it.
  ## Field selectors are symbols too; forgetting on them is merely conservative.
  if c.fieldStores.len == 0: return
  case n.kind
  of Symbol:
    c.fieldStores.del symId(n)
  of TagLit:
    if n.exprKind in {CallC, InstrC, DerefC, PatC}:
      forgetFieldStores c
    else:
      var it = n
      it.loopInto:
        forgetFieldStoreReads(c, it)
        skip it
  else:
    discard

proc fieldStorePath(lhs: Cursor; root: var SymId; path: var seq[SymId]): bool =
  ## `(dot (dot x f0) f1)` → `x`, `@[f0, f1]`. Only a pure `dot` spine over a
  ## symbol: an index or a deref in the target is not a field of `x`'s own slot.
  var n = lhs
  path.setLen 0
  while n.kind == TagLit and n.exprKind == DotC:
    inc n
    var field = n
    skip field
    if field.kind != Symbol: return false
    path.add symId(field)
  if n.kind != Symbol or path.len == 0: return false
  root = symId(n)
  for i in 0 ..< path.len div 2:
    swap path[i], path[path.len - 1 - i]
  result = true

proc writesPath(rhs: Cursor; path: seq[SymId]; i: int): bool =
  ## Does storing `rhs` to the whole object write the field at `path[i..]`?
  ## A whole value does; an `oconstr` writes exactly the fields it names
  ## (total for an object, the active member only for a `union`).
  if i >= path.len: return true
  if rhs.kind != TagLit or rhs.exprKind != OconstrC: return true
  result = false
  var n = rhs
  n.into:
    if n.hasMore: skip n                 # type
    while n.hasMore:
      if not result and n.kind == TagLit and n.substructureKind == KvU:
        let field = child0(n)
        if field.kind == Symbol and symId(field) == path[i]:
          var value = field
          skip value
          result = writesPath(value, path, i + 1)
      skip n

func startsWith(path, prefix: seq[SymId]): bool =
  result = prefix.len <= path.len
  if result:
    for i in 0 ..< prefix.len:
      if path[i] != prefix[i]: return false

proc trackFieldStores(c: var Context; lhs, rhs: Cursor; asgnPos: int) =
  ## The `(asgn lhs rhs)` at `asgnPos`: `rhs` is read before `lhs` is written.
  forgetFieldStoreReads(c, rhs)
  var root = SymId(0)
  var path: seq[SymId] = @[]
  if lhs.kind == Symbol:
    let x = symId(lhs)
    let pending = c.fieldStores.getOrDefault(x)
    for st in pending:
      if writesPath(rhs, st.path, 0): c.deadFieldStores.add st.pos
    c.fieldStores.del x
  elif fieldStorePath(lhs, root, path):
    let pending = c.fieldStores.getOrDefault(root)
    if pending.len > 0:
      var kept: seq[FieldStore] = @[]
      for st in pending:
        if st.path.startsWith(path): c.deadFieldStores.add st.pos
        else: kept.add st
      c.fieldStores[root] = kept
    if isPureValueExpr(rhs):
      c.fieldStores.mgetOrPut(root, @[]).add FieldStore(pos: asgnPos, path: path)
  else:
    forgetFieldStoreReads(c, lhs)

# ---- branch-state forwarding (same surface as cse.nim) --------------------

# Pending field stores are not branch-aware: a store in one arm must never
# meet an overwrite in a sibling arm, so every branch edge forgets them all.
# `landLabel` does not: a join observes nothing (see `tr`).

proc openBranches(c: var Context) =
  forgetFieldStores c
  c.copyOf.openBranches(); c.litOf.openBranches(); c.addrOf.openBranches()
  c.exprOf.openBranches()
proc openBranch(c: var Context) =
  forgetFieldStores c
  c.copyOf.openBranch(); c.litOf.openBranch(); c.addrOf.openBranch()
  c.exprOf.openBranch()
proc openFinalBranch(c: var Context) =
  forgetFieldStores c
  c.copyOf.openFinalBranch(); c.litOf.openFinalBranch(); c.addrOf.openFinalBranch()
  c.exprOf.openFinalBranch()
proc closeBranch(c: var Context) =
  forgetFieldStores c
  c.copyOf.closeBranch(); c.litOf.closeBranch(); c.addrOf.closeBranch()
  c.exprOf.closeBranch()
proc closeBranches(c: var Context) =
  forgetFieldStores c
  c.copyOf.closeBranches(); c.litOf.closeBranches(); c.addrOf.closeBranches()
  c.exprOf.closeBranches()
proc gotoLabel(c: var Context; L: LabelId) =
  forgetFieldStores c
  c.copyOf.gotoLabel L; c.litOf.gotoLabel L; c.addrOf.gotoLabel L; c.exprOf.gotoLabel L
proc landLabel(c: var Context; L: LabelId) =
  c.copyOf.landLabel L; c.litOf.landLabel L; c.addrOf.landLabel L; c.exprOf.landLabel L
proc clearAll(c: var Context) =
  forgetFieldStores c
  c.copyOf.clearAll(); c.litOf.clearAll(); c.addrOf.clearAll(); c.exprOf.clearAll()

# ---- substitution synthesis -----------------------------------------------

proc substituteSym(c: var Context; n: Cursor; root: SymId) =
  ## Rewrite the `Symbol` token at `n` to a bare use of `root`.
  let pos = cursorToPosition(c.orig[], n)
  let idx = c.synth.len
  var buf = createTokenBuf(2, c.orig[].pool, c.orig[].tags)
  buf.addSymUse c.names.getOrDefault(root)
  c.synth.add ensureMove(buf)
  c.patchset.addSubst(pos, cursorAt(c.synth[idx], 0))
  c.substCount.mgetOrPut(symId(n), 0) += 1
  c.substPos.incl pos
  c.addedReads.mgetOrPut(root, 0) += 1

proc substituteLit(c: var Context; n: Cursor; litPos: int) =
  ## Rewrite the `Symbol` token at `n` to the snapshotted leaf at `litPos`.
  let pos = cursorToPosition(c.orig[], n)
  c.patchset.addSubst(pos, cursorAt(c.orig[], litPos))
  c.substCount.mgetOrPut(symId(n), 0) += 1
  c.substPos.incl pos

proc trySubstitute(c: var Context; n: Cursor; derefBase = false) =
  ## Prefer a snapshotted literal, then a snapshotted address, then a symbol copy.
  ## An address snapshot is spliced where it folds — as the operand of a `deref`
  ## (`derefBase`), which the rewriter's `deref_addr` rule turns back into the
  ## plain lvalue — or at the loop depth it was defined at. Into a deeper loop
  ## a non-folding splice (`(pat p j)`, a call argument) re-evaluates the
  ## address every iteration, which undoes the hoisting `induction_variables`
  ## did: `` `iv.q `` is exactly such a loop-invariant `(addr …)` binding.
  let s = symId(n)
  let root = resolve(c, s)
  var lp = c.litOf[s]
  if lp == 0: lp = c.litOf[root]
  var ap = c.addrOf[s]
  if ap == 0: ap = c.addrOf[root]
  var ep = c.exprOf[s]
  if ep == 0: ep = c.exprOf[root]
  if lp != 0:
    substituteLit(c, n, lp - 1)
  elif ap != 0:
    if derefBase or c.loopDepth <= c.addrDepth.getOrDefault(ap - 1):
      if not derefBase:
        let holder = if c.addrOf[s] != 0: s else: root
        c.nonFoldSplices.mgetOrPut(holder, @[]).add cursorToPosition(c.orig[], n)
      substituteLit(c, n, ap - 1)   # splices the whole `(haddr …)` subtree
    # Otherwise the use stays as it is. Falling through to the symbol copy
    # would rename it to the snapshot's own binding — a read `useCount` never
    # saw, of a decl the deletion pass then considers dead.
  elif ep != 0:
    # A snapshotted pure expression: splice it at its one read, at the loop
    # depth it was defined at (deeper would recompute it per iteration).
    # Recorded as a non-fold splice like the address case: it pays only
    # when it lets the binding go.
    if c.loopDepth <= c.exprDepth.getOrDefault(ep - 1):
      let holder = if c.exprOf[s] != 0: s else: root
      c.nonFoldSplices.mgetOrPut(holder, @[]).add cursorToPosition(c.orig[], n)
      substituteLit(c, n, ep - 1)   # splices the whole expression subtree
  elif root != s:
    substituteSym(c, n, root)

func enterScope(c: var Context) {.inline.} =
  c.scopeDecls.add @[]

proc leaveScope(c: var Context) =
  ## A `(scope)` is a real Leng lifetime. Substituting an inner local into a
  ## use after that scope closes extends the inner name past its kill — arkham
  ## then reuses the register. Drop every copy sourced from a local declared
  ## here; the outer destination keeps its own storage and later uses stay
  ## as that outer name. Literal snapshots are values, not names, and survive
  ## (`invalidate` does not clear an alias's `litOf`).
  let decls = c.scopeDecls.pop()
  for s in decls:
    invalidate(c, s)
    c.closedLocals.incl s

# ---- main traversal -------------------------------------------------------

proc tr(c: var Context; n: var Cursor)   # forward
proc trExpr(c: var Context; n: var Cursor)   # forward
proc trAddrOperand(c: var Context; n: var Cursor)   # forward

proc trExpr(c: var Context; n: var Cursor) =
  case n.kind
  of Symbol:
    trySubstitute(c, n)
    inc n
  of TagLit:
    case n.exprKind
    of AddrC, HaddrC:
      # `addr x`: the *address* of `x`, not its value. On the leftmost storage spine
      # `&y` and `&x` differ even when `y == x` (distinct storage), so the base local
      # is not substituted. But a `deref` breaks the spine: `&((*p).f)` addresses the
      # pointee — a location computed from p's value — so `p` (and anything below the
      # deref) is an ordinary value use and is substitutable. `trAddrOperand` walks the
      # spine with that distinction; this is what collapses an inlined pointer param
      # copy `p2 = p` whose only uses are `&((*p2)…)`.
      n.into:
        while n.hasMore: trAddrOperand(c, n)
    of DerefC:
      n.into:
        if n.hasMore:
          if n.kind == Symbol:
            trySubstitute(c, n, derefBase = true)
            inc n
          else:
            trExpr(c, n)
        while n.hasMore: trExpr(c, n)
    of CallC, InstrC:
      n.into:
        if n.hasMore: skip n             # callee
        while n.hasMore: trExpr(c, n)    # args
      # Neither a call nor an intrinsic can touch a non-addr-taken local, so
      # nothing to invalidate.
    of DotC:
      # `(dot OBJ FIELD inheritance)`: only OBJ is a value expression. FIELD is a
      # field-selector symbol — never a value read. A local var can share a field's
      # symbol name (e.g. a `f.0` temp alongside a `:f.0` object field), so blindly
      # substituting it would rewrite genuine field selectors and produce accesses
      # to a non-existent member.
      n.into:
        if n.hasMore: trExpr(c, n)       # object expression
        if n.hasMore: skip n             # field selector — leave untouched
        while n.hasMore: skip n          # inheritance depth (IntLit)
    else:
      if n.substructureKind == KvU:
        # `(kv FIELD VALUE)` inside an object constructor: FIELD is a field
        # selector (same hazard as in `dot`), only VALUE carries a value.
        n.into:
          if n.hasMore: skip n           # field selector — leave untouched
          while n.hasMore: trExpr(c, n)  # value(s)
      else:
        n.loopInto:
          trExpr(c, n)
  else:
    inc n

proc trAddrOperand(c: var Context; n: var Cursor) =
  ## Traverse the operand of `(addr …)` on the storage spine: the leftmost projection
  ## chain whose base local's address is being formed. A bare local here is the storage
  ## root and is not substituted (`&x.f` ≠ `&y.f` for a value-copy). A `deref`/`pat`
  ## breaks the spine — below it we address the pointee, so the pointer is a value use
  ## and normal substitution (`trExpr`) resumes. Array indices are values too.
  case n.kind
  of Symbol:
    # Storage root — normally never substituted (`&y` ≠ `&x`: distinct
    # storage). The one exception is the read-only copy: when this local is
    # `stableAT` (bytes frozen after init, its address only reaching provably
    # non-writing callees) and its copy source is likewise never written
    # anywhere in the body, both storages hold identical bytes at every point
    # the formed address can be read through, so handing out the source's
    # address instead is observationally equivalent. This is what deletes the
    # inliner's defensive by-value string copies
    # (`var s2 = s; … readRawData(haddr s2) …` → reads `s` directly).
    # `scalarHomed` copies are exempt: for them the copy is the optimization
    # (the source stays register-homed; see the field's doc).
    let s = symId(n)
    if s in c.stableAT and s notin c.scalarHomed:
      let root = resolve(c, s)
      if root != s and c.isEligible(root) and root notin c.writtenEver:
        substituteSym(c, n, root)
        c.pinned.incl root                 # its decl must survive the new uses
    skip n
  of TagLit:
    case n.exprKind
    of DerefC, PatC:
      # through-pointer: the pointer (and its index) are value reads → substitutable
      trExpr(c, n)
    of DotC:
      n.into:
        if n.hasMore: trAddrOperand(c, n)  # object base stays on the storage spine
        if n.hasMore: skip n               # field selector — leave untouched
        while n.hasMore: skip n            # inheritance depth
    of AtC:
      n.into:
        if n.hasMore: trAddrOperand(c, n)  # array base stays on the storage spine
        while n.hasMore: trExpr(c, n)      # index is a value
    of ConvC, CastC:
      n.into:
        if n.hasMore: skip n               # target type
        if n.hasMore: trAddrOperand(c, n)  # operand stays on the storage spine
        while n.hasMore: skip n
    else:
      skip n                               # unmodelled spine: conservative, no subst
  else:
    inc n

proc trVar(c: var Context; n: var Cursor) =
  let isLocal = n.stmtKind == VarS
  let defPos = cursorToPosition(c.orig[], n)
  var nameSym = SymId(0)
  n.into:
    if n.hasMore:
      if n.kind == SymbolDef:
        nameSym = symId(n)
        if isLocal: c.scopeDecls[^1].add nameSym
      skip n                             # name
    if n.hasMore: skip n                 # pragmas
    if n.hasMore: skip n                 # type
    if n.hasMore:
      let initStart = n
      let initKind = initStart.kind
      trExpr(c, n)                       # propagate inside the initializer
      if isLocal and c.isEligible(nameSym):
        bindCopy(c, nameSym, initStart)
        # Deletable if its initializer is a side-effect-free leaf or empty:
        # dead once all its reads are rewritten away (copy) or it was never
        # used (pure store). A snapshotted stable address is pure too.
        if initKind in LeafKinds or initKind == DotToken or
           isLeafLit(initStart) or c.addrOf[nameSym] != 0 or
           isPureValueExpr(initStart):
          c.delCandidates[nameSym] = defPos
    while n.hasMore: skip n

proc trAsgn(c: var Context; n: var Cursor) =
  let asgnPos = cursorToPosition(c.orig[], n)
  # `asgn` is `(asgn dest src)`.
  var lhs, rhs = default(Cursor)
  var haveLhs, haveRhs = false
  n.into:
    if n.hasMore:
      lhs = n; haveLhs = true; skip n
    if n.hasMore:
      rhs = n; haveRhs = true; skip n
    while n.hasMore: skip n
  if haveLhs and haveRhs:
    trackFieldStores(c, lhs, rhs, asgnPos)
  else:
    forgetFieldStores c
  if haveRhs:
    var r = rhs
    trExpr(c, r)                         # propagate inside the value
  if haveLhs and haveRhs and lhs.kind == Symbol and rhs.kind == Symbol and
      resolve(c, symId(rhs)) == symId(lhs):
    # `x = y` where `y` already aliases `x` (#2689): the store rewrites to
    # `x = x` and changes nothing. Running it through `invalidate` would drop
    # `y -> x`, and `bindCopy` would then record the reverse `x -> y`: later
    # reads of `x` become reads of `y`, whose decl is deleted once its last
    # use was substituted away.
    c.writeSites.mgetOrPut(symId(lhs), @[]).add asgnPos
    return
  if haveLhs:
    var l = lhs
    # Storage spine is not substituted (`y = …` still writes `y`); a deref
    # breaks the spine, so `(*p2).f = v` with `p2 = p` rewrites `p2` → `p`.
    trAddrOperand(c, l)
    invalidate(c, lvalueRoot(lhs))
    if lhs.kind == Symbol:
      let dest = symId(lhs)
      if haveRhs:
        var depsIgnored: seq[SymId] = @[]
        if isLeafLit(rhs) or rhs.kind == Symbol or
           isStableAddrExpr(rhs, depsIgnored) or isPureValueExpr(rhs):
          c.writeSites.mgetOrPut(dest, @[]).add asgnPos
        bindCopy(c, dest, rhs)

proc trCallStmt(c: var Context; n: var Cursor) =
  n.into:
    if n.hasMore: skip n                 # callee
    while n.hasMore: trExpr(c, n)
  # No invalidation: a call cannot mutate a non-addr-taken local.

proc trIf(c: var Context; n: var Cursor) =
  openBranches c
  n.loopInto:
    case n.substructureKind
    of ElifU:
      n.into:
        if n.hasMore: trExpr(c, n)       # condition
        openBranch c
        if n.hasMore: tr(c, n)           # body
        while n.hasMore: skip n
        closeBranch c
    of ElseU:
      n.into:
        openFinalBranch c
        if n.hasMore: tr(c, n)
        while n.hasMore: skip n
        closeBranch c
    else:
      skip n
  closeBranches c

proc trIte(c: var Context; n: var Cursor) =
  ## `(ite C T E|.)`: `trIf`'s two-branch case. With no else-branch the
  ## fall-through state is the implicit second branch `closeBranches` keeps.
  openBranches c
  n.into:
    if n.hasMore: trExpr(c, n)           # condition
    if n.hasMore:
      openBranch c
      tr(c, n)                           # then
      closeBranch c
    if n.hasMore and n.kind != DotToken:
      openFinalBranch c
      tr(c, n)                           # else
      closeBranch c
    while n.hasMore: skip n
  closeBranches c

proc trCase(c: var Context; n: var Cursor) =
  n.into:
    if n.hasMore: trExpr(c, n)           # selector
    openBranches c
    while n.hasMore:
      case n.substructureKind
      of OfU:
        n.into:
          if n.hasMore: skip n           # ranges
          openBranch c
          if n.hasMore: tr(c, n)
          while n.hasMore: skip n
          closeBranch c
      of ElseU:
        n.into:
          openFinalBranch c
          if n.hasMore: tr(c, n)
          while n.hasMore: skip n
          closeBranch c
      else:
        skip n
    closeBranches c

proc collectWrites(start: Cursor; writes: var HashSet[SymId]) =
  ## Storage root of every `asgn` target in the subtree at `start`.
  ## Through-pointer stores do not count as writes to the pointer.
  if not start.hasMore or start.kind != TagLit: return
  if start.stmtKind == AsgnS:
    let root = lvalueRoot(child0(start))
    if root != SymId(0): writes.incl root
  var n = start
  n.loopInto:
    collectWrites(n, writes)
    skip n

proc trLoopBody(c: var Context; n: var Cursor) =
  case n.stmtKind
  of WhileS:
    n.into:
      if n.hasMore: trExpr(c, n)         # condition
      if n.hasMore: tr(c, n)             # body
      while n.hasMore: skip n
  of LoopS:
    n.into:
      if n.hasMore: tr(c, n)             # body; a `(continue X)` ends it, read there
      while n.hasMore: skip n
  else:
    skip n

proc trLoop(c: var Context; n: var Cursor) =
  # The body may run any number of times. Model it as a 2-sibling group
  # (no-iteration + body); a copy of a symbol written in the body cannot be
  # carried across the back-edge, so invalidate every such write before walking.
  var writes = initHashSet[SymId]()
  collectWrites(n, writes)
  openBranches c
  openBranch c
  closeBranch c
  openBranch c
  for s in writes: invalidate(c, s)
  inc c.loopDepth
  trLoopBody(c, n)
  dec c.loopDepth
  closeBranch c
  closeBranches c

proc trJmp(c: var Context; n: var Cursor) =
  let probe = child0(n)
  if probe.kind == Symbol:
    gotoLabel(c, LabelId(uint32(symId(probe))))
  skip n

proc trLab(c: var Context; n: var Cursor) =
  let probe = child0(n)
  if probe.kind == SymbolDef:
    landLabel(c, LabelId(uint32(symId(probe))))
    # A `jmp` out of a `(scope)` snapshotted its state before `leaveScope` ran,
    # so a copy sourced from that scope's local arrives here intact. The
    # eraiser's `e = canRaise; jmp exlab` from a void call's own block is the
    # shape: `e` must not turn into `canRaise` in the handler (#2675).
    var stale: seq[SymId] = @[]
    for k, v in c.copyOf.pairs:
      if v in c.closedLocals: stale.add k
    for k in stale:
      c.copyOf[k] = SymId(0)
    # So does an address or value snapshot that reads one.
    stale.setLen 0
    for k, v in c.addrOf.pairs:
      for d in c.addrDeps.getOrDefault(v - 1):
        if d in c.closedLocals: stale.add k
    for k in stale:
      c.addrOf[k] = 0
    stale.setLen 0
    for k, v in c.exprOf.pairs:
      for d in c.exprDeps.getOrDefault(v - 1):
        if d in c.closedLocals: stale.add k
    for k in stale:
      c.exprOf[k] = 0
  skip n

proc trBreakOrRet(c: var Context; n: var Cursor) =
  ## `(ret x)` / `(raise x)` carry a value, and it is read like any other — an
  ## inlined body's result temp is very often returned straight back, so skipping
  ## the operand left the pass blind to exactly the shape inlining produces.
  ## `(break L)` carries a label, which must never be substituted.
  if n.stmtKind in {RetS, RaiseS}:
    n.into:
      if n.hasMore and n.kind != DotToken: trExpr(c, n)
      while n.hasMore: skip n
  else:
    skip n
  # Nothing after the transfer is reachable from here; the state is dead.
  clearAll c

proc tr(c: var Context; n: var Cursor) =
  if not n.hasMore: return
  case n.kind
  of TagLit:
    # Pending field stores only cross straight-line `var`/`asgn` code. A `lab`
    # is a join, not a branch: every path from the store still runs on to
    # whatever follows it, so landing on one observes nothing.
    let straight = n.stmtKind in {VarS, GvarS, TvarS, ConstS, AsgnS, StmtsS,
                                  ScopeS, LabS}
    if not straight: forgetFieldStores c
    case n.stmtKind
    of VarS, GvarS, TvarS, ConstS:
      forgetFieldStoreReads(c, n)
      trVar(c, n)
    of AsgnS:                      trAsgn(c, n)
    of CallS:                      trCallStmt(c, n)
    of IfS:                        trIf(c, n)
    of IteS:                       trIte(c, n)
    of CaseS:                      trCase(c, n)
    of WhileS, LoopS:              trLoop(c, n)
    of JmpS:                       trJmp(c, n)
    of LabS:                       trLab(c, n)
    of BreakS, RetS, RaiseS:       trBreakOrRet(c, n)
    of ScopeS:
      enterScope c
      n.loopInto:
        tr(c, n)
      leaveScope c
    of StmtsS:
      n.loopInto:
        tr(c, n)
    else:
      trExpr(c, n)
    if not straight: forgetFieldStores c
  else:
    inc n

# ---- pre-pass: addr-taken, local decls, use counts, names -----------------

proc preScan(c: var Context; n: Cursor) =
  case n.kind
  of Symbol:
    let s = symId(n)
    c.names[s] = symName(n)
    c.useCount.mgetOrPut(s, 0) += 1
  of SymbolDef:
    c.names[symId(n)] = symName(n)
  of TagLit:
    if n.stmtKind == AsgnS:
      let target = child0(n)
      if target.kind == Symbol:
        c.asgnTargets.mgetOrPut(symId(target), 0) += 1
    if n.stmtKind == VarS:
      let nameCur = child0(n)
      if nameCur.kind == SymbolDef:
        c.localDefs.incl symId(nameCur)
        var t = nameCur
        skip t                             # name
        skip t                             # pragmas
        if t.kind == TagLit and
           t.typeKind in {IT, UT, FT, CT, BoolT, PtrT, AptrT}:
          c.scalarHomed.incl symId(nameCur)
        if t.kind == TagLit and t.typeKind == PtrT:
          c.pointees[symId(nameCur)] = child0(t)
    if n.exprKind in AddrKinds:
      # Only a local whose own storage is addressed is excluded from copy prop. An
      # `addr((*p).f)` addresses the pointee (computed from p's value), so `p` stays
      # propagatable — `lvalueRoot` stops at the `deref`/`pat` and returns SymId(0).
      let s = lvalueRoot(child0(n))
      if s != SymId(0): c.addrTaken.incl s
    var m = n
    m.loopInto:
      preScan(c, m)
      skip m
  else:
    discard

# ---- read-only addr-taken classification ----------------------------------
# An addr-taken local is normally poisoned for copy prop: a call or a
# through-pointer store could rewrite it invisibly. But the hot shapes the
# inliner leaves behind — `var s2 = s; … readRawData(haddr s2) …` — take the
# address only to read through it. When we can prove the local's storage is
# never written after its initializer, its bytes are frozen for the whole body
# and it is as safe as a never-addressed local ("reads of addr-taken read-only
# locals are stable").
#
# The proof is fully static, no flow needed, because it accounts for every
# pointer that could reach the local:
#  * The local is never the storage root of an `asgn`/`store` — including a
#    `(deref (haddr s))`-shaped LHS.
#  * Every `(addr/haddr s…)` occurrence is a direct argument of a call whose
#    summary says that param is not written (`paramMayWrite`), and `addrFate`
#    finds that the address is gone after the call, or that only a pointer
#    result can still hold it. If that result is bound directly to a local `p`,
#    `p` is recorded as a derived pointer.
#  * A derived pointer must only ever be consumed as the base of a load
#    (`deref`/`pat`/`at`/`dot`): appearing inside a store LHS, escaping as a
#    bare value (assignment RHS, unknown call arg, `ret`, arithmetic, cast) or
#    having its own address taken disqualifies the origin.
# Any shape the scan does not model taints conservatively. `(instr …)` blocks
# disable the classification for the body. Note self-pointers cannot sneak
# through: creating one requires an addr-taking event, and every such event is
# judged above.

type
  StabScan = object
    r: SummaryResolver
    hasInstr: bool
    addrTainted: HashSet[SymId]     ## addr escaped into an unmodelled context
    storeLhsSyms: HashSet[SymId]    ## every Symbol inside a compound store LHS
    valueEscaped: HashSet[SymId]    ## bare-symbol value uses outside a load
                                    ## base / benign call arg (only ever
                                    ## consulted for derived pointers)
    derived: Table[SymId, seq[SymId]] ## local p -> addr-taken syms whose
                                      ## storage p may point into

proc flagSyms(sc: var StabScan; sub: Cursor) =
  ## Conservatively mark every Symbol in the subtree as value-escaped — and
  ## taint the root of every nested `(addr/haddr …)`: an address formed inside
  ## an opaque subtree (`(conv (ptr (void)) (addr v))`, a cast, an unmodelled
  ## call operand) can travel anywhere.
  var n = sub
  case n.kind
  of Symbol:
    sc.valueEscaped.incl symId(n)
  of TagLit:
    if n.exprKind in AddrKinds:
      let root = lvalueRoot(child0(n))
      if root != SymId(0): sc.addrTainted.incl root
    n.loopInto:
      flagSyms(sc, n)
      skip n
  else: discard

proc collectLhsDeep(c: var Context; sc: var StabScan; sub: Cursor) =
  ## Compound store LHS: every Symbol goes to `storeLhsSyms` (a derived pointer
  ## there means a write through it); a nested `(haddr s)` means the store
  ## writes s's own storage (`(asgn (deref (haddr s)) v)`).
  var n = sub
  case n.kind
  of Symbol:
    sc.storeLhsSyms.incl symId(n)
  of TagLit:
    if n.exprKind in AddrKinds:
      let root = lvalueRoot(child0(n))
      if root != SymId(0): c.writtenEver.incl root
    n.loopInto:
      collectLhsDeep(c, sc, n)
      skip n
  else: discard

proc scanStabExpr(c: var Context; sc: var StabScan; n: var Cursor)  # forward

proc pointerCompRoots(c: var Context; sc: var StabScan; n: Cursor;
                      roots: var seq[SymId]): bool =
  ## True when `n` is a pure pointer computation: `addr`/`haddr` leaves glued
  ## together by `conv`/`cast`/`add`/`sub` with value operands — the inlined
  ## `readRawData` computes `cast[aptr](cast[u64](addr s.bytes) + 1)`. A cast
  ## or an offset only re-types/moves the pointer; the derived-pointer use
  ## judgment still provides the safety, so a binding position treats the
  ## whole computation like a bare addr. `roots` collects every local whose
  ## own storage the result may point into (an addr over a `deref`-crossing
  ## spine points into a pointee and contributes none). Bare symbols are
  ## value-escaped — a derived pointer fed back into such a computation must
  ## taint its origins (derived-of-derived is not tracked). Loads inside are
  ## ordinary reads. False ⇒ the caller falls back to the conservative path
  ## (any flags already set only over-approximate).
  case n.kind
  of Symbol:
    sc.valueEscaped.incl symId(n)
    result = true
  of IntLit, UIntLit, CharLit:
    result = true
  of TagLit:
    case n.exprKind
    of AddrC, HaddrC:
      let root = lvalueRoot(child0(n))
      if root != SymId(0):
        roots.add root
      else:
        # The spine crosses a `deref`/`pat`: the result points into the
        # pointee, so it is computed from the base pointer's value, which now
        # has a second name. A derived pointer used here is no longer a mere
        # load base (`(haddr (dot (deref p) f))` then a store through the new
        # pointer writes p's origin), so it must taint its origins like any
        # other value escape.
        flagSyms(sc, child0(n))
      result = true
    of ConvC, CastC:
      var m = child0(n)               # the type
      skip m                          # -> the operand
      result = pointerCompRoots(c, sc, m, roots)
    of AddC, SubC:
      result = true
      var m = n
      var first = true
      m.into:
        while m.hasMore:
          if first:
            skip m                    # the type child
            first = false
          else:
            if not pointerCompRoots(c, sc, m, roots): result = false
            skip m
    of DotC, DerefC, PatC, AtC:
      var t = n
      scanStabExpr(c, sc, t)          # a load: a pure value, normal flagging
      result = true
    of SufC, TrueC, FalseC:
      result = true
    else:
      result = false
  else:
    result = false

type
  AddrFate = enum
    ## Who can still hold an address after the call it was passed to.
    afDropped              ## nobody
    afResult               ## only the call's result, which is the address itself
    afLost                 ## anybody, or the callee writes through it

proc addrFate(c: var Context; call: Cursor; smry: FunctionSummary; idx: int;
              resultDropped: bool): AddrFate =
  ## What happens to the address passed as argument `idx`. The callee can keep it
  ## in a global, in an object it writes through another parameter, or in its
  ## result. The summary's `escapes` covers only the first of these, and its
  ## classes relate only bare copies (`return p`, not `return Box(p: p)`), so any
  ## place the callee writes that could hold a pointer counts as holding it.
  ##
  ## A `(constref)` parameter stands for a by-value one, so its address does not
  ## outlive the call, except in a `lent`/`var` result or where `escapes` says so.
  if paramMayWrite(smry, idx) or smry.resultEscapes: return afLost
  let p = smry.params[idx]
  if (smry.writesGlobal or smry.callsUnknown) and (p.escapes or not p.constRef):
    return afLost
  if not p.constRef:
    for i in 0 ..< smry.params.len:
      if i != idx and (smry.params[i].writes or smry.params[i].slotWritten):
        return afLost
  if resultDropped: return afDropped
  if c.m == nil or smry.resultCls == p.cls: return afResult
  let t = getType(c.m[], call)
  if t.typeKind in {PtrT, AptrT}: result = afResult
  elif pointerBearing(c.m, t): result = afLost   # a load from it yields the address
  else: result = afDropped

proc scanStabCall(c: var Context; sc: var StabScan; n: var Cursor;
                  resultDest: SymId; resultDropped: bool) =
  ## `(call F args…)` in any position. `resultDest` is the local the result is
  ## bound to when the call is a direct `var p = (call …)` / `p = (call …)`
  ## initializer; `resultDropped` marks a statement-position call whose result
  ## vanishes. Everything else must treat an escaping address as a taint.
  let call = n
  var smry = FunctionSummary()
  var known = false
  n.into:
    if n.hasMore:
      if n.kind == Symbol:
        known = resolveCallee(sc.r, symId(n), smry)
        skip n
      else:
        flagSyms(sc, n)                   # indirect callee expression
        skip n
    var idx = 0
    while n.hasMore:
      let fate = if known: addrFate(c, call, smry, idx, resultDropped) else: afLost
      var roots: seq[SymId] = @[]
      if n.kind == Symbol:
        # Derived-of-derived is not tracked: a derived pointer that anybody can
        # still hold after the call must taint its origins.
        if fate != afDropped: sc.valueEscaped.incl symId(n)
        skip n
      elif n.kind == TagLit and n.exprKind notin {CallC, InstrC} and
           pointerCompRoots(c, sc, n, roots):
        for root in roots:
          if fate == afResult and resultDest != SymId(0):
            sc.derived.mgetOrPut(resultDest, @[]).add root
          elif fate != afDropped:
            sc.addrTainted.incl root          # lost, or in a bigger expression
        skip n
      else:
        scanStabExpr(c, sc, n)
      inc idx

proc scanStabExpr(c: var Context; sc: var StabScan; n: var Cursor) =
  ## Value-position expression walk. A bare Symbol consumed as the base of a
  ## load (`deref`/`pat`/`at`/`dot`) is a plain read; every other bare-Symbol
  ## use lets the value escape to another name (only relevant for derived
  ## pointers, so over-flagging integers is free).
  case n.kind
  of Symbol:
    sc.valueEscaped.incl symId(n)
    inc n
  of TagLit:
    case n.exprKind
    of DerefC, PatC, AtC:
      n.into:
        if n.hasMore:
          if n.kind == Symbol: skip n     # load base: a read, not an escape
          else: scanStabExpr(c, sc, n)
        while n.hasMore: scanStabExpr(c, sc, n)   # indices are value uses
    of DotC:
      n.into:
        if n.hasMore:
          if n.kind == Symbol: skip n     # slot read of the base
          else: scanStabExpr(c, sc, n)
        while n.hasMore: skip n           # field selector, inheritance depth
    of AddrC, HaddrC:
      let root = lvalueRoot(child0(n))
      if root != SymId(0): sc.addrTainted.incl root
      flagSyms(sc, n)
      skip n
    of CallC, InstrC:
      # An intrinsic that writes through a pointer operand is as much a reason to
      # stop propagating a copy as a call is; one that does not costs only the
      # propagation it would have allowed.
      scanStabCall(c, sc, n, SymId(0), resultDropped = false)
    of ConvC, CastC:
      flagSyms(sc, n)                     # pointer laundering — conservative
      skip n
    else:
      n.loopInto:
        scanStabExpr(c, sc, n)
  else:
    inc n

proc scanStab(c: var Context; sc: var StabScan; n: var Cursor) =
  if not n.hasMore: return
  case n.kind
  of TagLit:
    case n.stmtKind
    of VarS, GvarS, TvarS, ConstS:
      let isLocal = n.stmtKind == VarS
      var nameSym = SymId(0)
      n.into:
        if n.hasMore:
          if n.kind == SymbolDef: nameSym = symId(n)
          skip n                           # name
        if n.hasMore: skip n               # pragmas
        if n.hasMore: skip n               # type
        if n.hasMore:                      # initializer
          var roots: seq[SymId] = @[]
          if n.kind == TagLit and n.exprKind == CallC:
            let dest = if isLocal: nameSym else: SymId(0)
            scanStabCall(c, sc, n, dest, resultDropped = false)
          elif n.kind == TagLit and pointerCompRoots(c, sc, n, roots):
            for root in roots:
              if isLocal and nameSym != SymId(0):
                sc.derived.mgetOrPut(nameSym, @[]).add root
              else:
                sc.addrTainted.incl root   # a global now holds the address
            skip n
          else:
            scanStabExpr(c, sc, n)
        while n.hasMore: skip n
    of AsgnS:
      var lhs, rhs = default(Cursor)
      var haveLhs, haveRhs = false
      n.into:
        if n.hasMore:
          lhs = n; haveLhs = true; skip n
        if n.hasMore:
          rhs = n; haveRhs = true; skip n
        while n.hasMore: skip n
      var destSym = SymId(0)
      if haveLhs:
        if lhs.kind == Symbol:
          destSym = symId(lhs)
          c.writtenEver.incl destSym
        else:
          let root = lvalueRoot(lhs)
          if root != SymId(0): c.writtenEver.incl root
          collectLhsDeep(c, sc, lhs)
      if haveRhs:
        var r = rhs
        var roots: seq[SymId] = @[]
        if r.kind == Symbol:
          sc.valueEscaped.incl symId(r)   # `q = p`: p's value now has 2 names
        elif r.kind == TagLit and r.exprKind == CallC:
          let dest = if destSym != SymId(0) and destSym in c.localDefs: destSym
                     else: SymId(0)
          scanStabCall(c, sc, r, dest, resultDropped = false)
        elif r.kind == TagLit and pointerCompRoots(c, sc, r, roots):
          for root in roots:
            if destSym != SymId(0) and destSym in c.localDefs:
              sc.derived.mgetOrPut(destSym, @[]).add root
            else:
              sc.addrTainted.incl root
        else:
          scanStabExpr(c, sc, r)
    of CallS:
      scanStabCall(c, sc, n, SymId(0), resultDropped = true)
    of RetS, RaiseS:
      n.into:
        while n.hasMore:
          if n.kind == Symbol:
            sc.valueEscaped.incl symId(n)   # a returned derived pointer escapes
            skip n
          elif n.kind == TagLit and n.exprKind in AddrKinds:
            let root = lvalueRoot(child0(n))
            if root != SymId(0): sc.addrTainted.incl root
            flagSyms(sc, n)
            skip n
          elif n.kind == DotToken:
            inc n
          else:
            scanStabExpr(c, sc, n)
    of InstrS:
      sc.hasInstr = true
      skip n
    of JmpS, LabS, BreakS:
      skip n
    of IfS, CaseS, WhileS, LoopS, IteS, ContinueS, ScopeS, StmtsS:
      n.loopInto:
        scanStab(c, sc, n)
    else:
      if n.substructureKind in {ElifU, ElseU, OfU}:
        n.loopInto:
          scanStab(c, sc, n)
      else:
        scanStabExpr(c, sc, n)              # a condition / bare expression
  else:
    inc n

func computeStableAT(c: var Context; sc: StabScan) =
  if sc.hasInstr: return
  for s in c.addrTaken:
    if s notin c.localDefs: continue
    when defined(stabDbg):
      var why = ""
      if s in c.writtenEver: why.add " writtenEver"
      if s in sc.addrTainted: why.add " addrTainted"
      for p, origins in sc.derived:
        if s in origins:
          if p in sc.storeLhsSyms: why.add " derived-storeLhs:" & c.names.getOrDefault(p)
          if p in sc.valueEscaped: why.add " derived-valEsc:" & c.names.getOrDefault(p)
          if p in c.addrTaken: why.add " derived-addrTaken:" & c.names.getOrDefault(p)
      debugEcho "stabDbg ", c.names.getOrDefault(s), (if why.len == 0: " STABLE" else: why)
    if s in c.writtenEver or s in sc.addrTainted: continue
    var ok = true
    for p, origins in sc.derived:
      if s in origins:
        # every pointer that may aim at s must stay a pure read base
        if p in sc.storeLhsSyms or p in sc.valueEscaped or p in c.addrTaken:
          ok = false
          break
    if ok: c.stableAT.incl s

# ---- public entry ---------------------------------------------------------

proc registerParams(c: var Context; params: Cursor) =
  ## Mark the proc's parameters as eligible copy *sources*. copyprop only sees the
  ## proc *body* (the params live in the enclosing decl the driver strips off), so
  ## without this a `var y = param` copy is never propagated. A param is as safe a
  ## source as an address-not-taken local: a by-value param only changes by a direct
  ## assignment to it (caught by `trAsgn` → `invalidate`), and a `var`/`out` param
  ## is a pointer whose bare-symbol use is the pointer value (a through-`deref` store
  ## invalidates nothing). This is what lets SROA's `T(x: a, …)` → `sroa = a`
  ## parameter copies collapse away. The `addrTaken` pre-scan of the body still
  ## excludes any param whose address is taken.
  if not params.hasMore or params.kind != TagLit: return
  var p = params
  p.loopInto:
    if p.kind == TagLit and p.substructureKind == ParamU:
      let nameCur = child0(p)
      if nameCur.kind == SymbolDef:
        let s = symId(nameCur)
        c.localDefs.incl s
        c.names[s] = symName(nameCur)
        c.scopeDecls[0].add s
    skip p

proc dropValueReads(c: var Context; stmtPos: int; removed: var Table[SymId, int];
                    work: var seq[SymId]) =
  ## `stmtPos` is a `(var …)` or `(asgn …)` that is being deleted: the reads its
  ## value makes go with it. A read already rewritten away is in `substCount`;
  ## every other one is a use its symbol no longer has, which can leave that
  ## symbol dead too.
  var n = cursorAt(c.orig[], stmtPos)
  let isDecl = n.stmtKind == VarS
  inc n
  skip n                               # name / target
  if isDecl:
    skip n                             # pragmas
    skip n                             # type
  if n.kind == ParRi: return           # no value
  let first = cursorToPosition(c.orig[], n)
  skip n
  let last = cursorToPosition(c.orig[], n)
  for pos in first ..< last:
    let t = cursorAt(c.orig[], pos)
    if t.kind == Symbol and pos notin c.substPos:
      let s = symId(t)
      removed.mgetOrPut(s, 0) += 1
      if s in c.delCandidates: work.add s

proc deleteDeadLocals(c: var Context) =
  ## Delete every candidate decl whose every read was rewritten away (or which
  ## had no reads) and which has no impure writes left. Pure `y = x` / `y = 5`
  ## assignments to a now-dead local go with it. Deleting them removes their
  ## values' reads, so a dead-store chain (`x = bytes and 255` over
  ## `bytes = b.bytes`) goes in one run, not one link per run: that is what
  ## makes the pass idempotent.
  var removed = initTable[SymId, int]()
  var deleted = initHashSet[SymId]()
  var work: seq[SymId] = @[]
  for s in c.delCandidates.keys: work.add s
  let deadStores = move c.deadFieldStores
  for pos in deadStores:
    c.patchset.addDelete(pos)
    dropValueReads(c, pos, removed, work)
  while work.len > 0:
    let s = work.pop()
    if s in deleted or s in c.pinned: continue   # pinned: an address snapshot's spliced copies read it
    let sites = c.writeSites.getOrDefault(s)
    # The rewritten reads of other symbols that now read `s` keep it alive
    # however many of its own reads went away.
    if c.addedReads.getOrDefault(s) > 0 or
       c.substCount.getOrDefault(s) + sites.len + removed.getOrDefault(s) !=
       c.useCount.getOrDefault(s):
      continue
    deleted.incl s
    let defPos = c.delCandidates.getOrDefault(s)   # every worklist entry is a candidate
    c.patchset.addDelete(defPos)
    dropValueReads(c, defPos, removed, work)
    for pos in sites:
      c.patchset.addDelete(pos)
      dropValueReads(c, pos, removed, work)
  # A splice that does not fold re-evaluates the address where the binding
  # was a register read. It pays only when it lets the binding go: one that
  # survives keeps its register AND recomputes the address at every spliced
  # read. The vectorizer's running pointers are such bindings — the overlap
  # test reads them before the loop bumps them — and splicing there turned a
  # pointer compare back into four address computations per loop entry.
  # The reads of the address's own operands the splice added stay counted
  # (`addedReads`), which can only keep a symbol alive that is now unread —
  # never delete one that is read.
  let splices = move c.nonFoldSplices
  for holder, positions in splices.pairs:
    if holder notin deleted:
      for pos in positions:
        c.patchset.dropSubst(pos)
        # A read of a copy of `holder` becomes a read of `holder`: the copy's
        # decl may be deleted already, on the count of its rewritten reads.
        let use = cursorAt(c.orig[], pos)
        if symId(use) != holder: substituteSym(c, use, holder)
        else: c.substPos.excl pos

proc runCopyProp*(buf: var TokenBuf; params: Cursor = default(Cursor);
                  summaries: ptr FunctionSummaryTable = nil;
                  m: ptr MainModule = nil): bool {.discardable.} =
  ## In-place copy propagation + dead-binding elimination for a single proc body.
  ## `params` is the enclosing proc's `(params …)` node (empty for a bare body);
  ## its parameters become eligible copy sources (see `registerParams`).
  ## `summaries`/`m` feed the read-only addr-taken classification (nil ⇒ every
  ## call taking an address taints conservatively, the pre-extension behavior).
  ## Returns whether it changed `buf`.
  result = false
  var ctx = createContext(addr buf, m)
  registerParams(ctx, params)
  block:
    let pn = beginRead(buf)
    preScan(ctx, pn)
  block:
    var sc = StabScan(r: initSummaryResolver(summaries, m),
                      addrTainted: initHashSet[SymId](),
                      storeLhsSyms: initHashSet[SymId](),
                      valueEscaped: initHashSet[SymId](),
                      derived: initTable[SymId, seq[SymId]]())
    var sn = beginRead(buf)
    scanStab(ctx, sc, sn)
    computeStableAT(ctx, sc)
  var n = beginRead(buf)
  tr(ctx, n)
  deleteDeadLocals(ctx)
  if not ctx.patchset.isEmpty:
    var newBuf = ctx.patchset.apply()
    buf = ensureMove(newBuf)
    result = true

# ---- self-tests -----------------------------------------------------------

when isMainModule:
  proc parse(src: string): TokenBuf =
    parseFromBuffer(src, "M", 100, sharedTags = createLengTagPool())

  proc canon(src: string): string =
    var b = parse(src)
    toString(b)

  template chk(input, expected: string) =
    var buf = parse(input)
    runCopyProp buf
    let got = toString(buf)
    let want = canon(expected)
    doAssert got == want, "MISMATCH\n  got:  " & got & "\n  want: " & want

  template assertUnchanged(input: string) =
    var buf = parse(input)
    let before = toString(buf)
    runCopyProp buf
    doAssert toString(buf) == before, "expected unchanged:\n  " & input

  block headline_copy_then_dead_binding:
    # var x = f(); var y = x; use y  -->  var x = f(); use x
    chk(
      "(stmts (var :x.0.M . . (call f.0.M)) " &
      "(var :y.0.M . . x.0.M) " &
      "(call use.0.M y.0.M))",
      "(stmts (var :x.0.M . . (call f.0.M)) " &
      "(call use.0.M x.0.M))")

  block chained_copy:
    # var x = f(); var y = x; var z = y; use z  -->  ...; use x  (y, z deleted)
    chk(
      "(stmts (var :x.0.M . . (call f.0.M)) " &
      "(var :y.0.M . . x.0.M) (var :z.0.M . . y.0.M) " &
      "(call use.0.M z.0.M))",
      "(stmts (var :x.0.M . . (call f.0.M)) " &
      "(call use.0.M x.0.M))")

  block dead_store_chain_in_one_run:
    # `x` is never read, so its store goes; that store was `b`'s only read,
    # so `b` goes in the same run rather than on the next one.
    chk(
      "(stmts (var :b.0.M . (u 64) (bitand (u 64) a.0.M 15u)) " &
      "(var :x.0.M . (u 64) (bitand (u 64) b.0.M 255u)) " &
      "(call side.0.M))",
      "(stmts (call side.0.M))")

  block copy_root_survives_its_copys_deletion:
    # `y` is a copy of `r` and goes; deleting it drops a read of `r`, but the
    # rewritten `use y` now reads `r`, which must stay.
    chk(
      "(stmts (var :r.0.M . (u 64) (bitand (u 64) a.0.M 15u)) " &
      "(var :y.0.M . (u 64) r.0.M) " &
      "(call use.0.M y.0.M))",
      "(stmts (var :r.0.M . (u 64) (bitand (u 64) a.0.M 15u)) " &
      "(call use.0.M r.0.M))")

  block store_back_through_alias:
    # #2689: `y = x; x = y` is `x = x`; it must not turn `x` into a copy of
    # the (deleted) `y`.
    chk(
      "(stmts (var :x.0.M . . (call f.0.M)) " &
      "(var :y.0.M . . x.0.M) (asgn x.0.M y.0.M) " &
      "(ret x.0.M))",
      "(stmts (var :x.0.M . . (call f.0.M)) " &
      "(asgn x.0.M x.0.M) (ret x.0.M))")

  block source_reassigned_blocks:
    # `x` changes after the copy, so `y` may not be propagated past it.
    assertUnchanged(
      "(stmts (var :x.0.M . . (call f.0.M)) " &
      "(var :y.0.M . . x.0.M) (asgn x.0.M (call g.0.M)) " &
      "(call use.0.M y.0.M))")

  block copy_reassigned_blocks:
    # `y` itself is reassigned, so the original copy can't be propagated.
    assertUnchanged(
      "(stmts (var :x.0.M . . (call f.0.M)) " &
      "(var :y.0.M . . x.0.M) (asgn y.0.M (call g.0.M)) " &
      "(call use.0.M y.0.M))")

  block addr_taken_blocks:
    # `addr y` is taken → y is excluded from copy propagation entirely.
    assertUnchanged(
      "(stmts (var :x.0.M . . (call f.0.M)) " &
      "(var :y.0.M . . x.0.M) (call sink.0.M (addr y.0.M)) " &
      "(call use.0.M y.0.M))")

  block call_does_not_kill_copy:
    # A call cannot touch a non-addr-taken local, so the copy survives it.
    chk(
      "(stmts (var :x.0.M . . (call f.0.M)) " &
      "(var :y.0.M . . x.0.M) (call side.0.M) " &
      "(call use.0.M y.0.M))",
      "(stmts (var :x.0.M . . (call f.0.M)) " &
      "(call side.0.M) (call use.0.M x.0.M))")

  block field_store_overwritten_by_whole_object:
    # #3466: `x.a = 5; x = Obj(a: 40, b: 2)` — the field store is dead even
    # for a global/addr-taken `x`; the read through `addr x` comes after.
    chk(
      "(stmts (asgn (dot x.0.M a.0.M 0) (conv (u 64) 0)) " &
      "(asgn x.0.M (oconstr Obj.0.M (kv a.0.M 40) (kv b.0.M 2))) " &
      "(call use.0.M (haddr x.0.M)))",
      "(stmts " &
      "(asgn x.0.M (oconstr Obj.0.M (kv a.0.M 40) (kv b.0.M 2))) " &
      "(call use.0.M (haddr x.0.M)))")

  block field_store_overwritten_by_same_field:
    chk(
      "(stmts (asgn (dot (dot x.0.M a.0.M 0) c.0.M 0) 1) " &
      "(asgn (dot x.0.M a.0.M 0) y.0.M) (call use.0.M (haddr x.0.M)))",
      "(stmts (asgn (dot x.0.M a.0.M 0) y.0.M) (call use.0.M (haddr x.0.M)))")

  block field_store_across_label:
    # The inliner's `returnLabel` sits between the two stores (`$int`).
    chk(
      "(stmts (scope (asgn (dot x.0.M a.0.M 0) 5) (lab :L.0.M)) " &
      "(asgn x.0.M (oconstr Obj.0.M (kv a.0.M 40) (kv b.0.M 2))))",
      "(stmts (scope (lab :L.0.M)) " &
      "(asgn x.0.M (oconstr Obj.0.M (kv a.0.M 40) (kv b.0.M 2))))")

  block field_store_read_before_overwrite:
    # The new value reads the stored field.
    assertUnchanged(
      "(stmts (asgn (dot x.0.M a.0.M 0) 5) " &
      "(asgn x.0.M (oconstr Obj.0.M (kv a.0.M (dot x.0.M a.0.M 0)) (kv b.0.M 2))))")

  block field_store_call_in_between:
    # A call may read a global/addr-taken `x`.
    assertUnchanged(
      "(stmts (asgn (dot x.0.M a.0.M 0) 5) (call side.0.M) " &
      "(asgn x.0.M (oconstr Obj.0.M (kv a.0.M 40) (kv b.0.M 2))))")

  block field_store_deref_in_between:
    assertUnchanged(
      "(stmts (asgn (dot x.0.M a.0.M 0) 5) " &
      "(asgn y.0.M (deref p.0.M)) " &
      "(asgn x.0.M (oconstr Obj.0.M (kv a.0.M 40) (kv b.0.M 2))))")

  block field_store_across_control_flow:
    assertUnchanged(
      "(stmts (asgn (dot x.0.M a.0.M 0) 5) " &
      "(if (elif c.0.M (stmts (asgn y.0.M 1)))) " &
      "(asgn x.0.M (oconstr Obj.0.M (kv a.0.M 40) (kv b.0.M 2))))")

  block field_store_in_sibling_arm:
    # The then-arm's store never meets the else-arm's overwrite.
    assertUnchanged(
      "(stmts (ite c.0.M (stmts (asgn (dot x.0.M a.0.M 0) 5)) " &
      "(stmts (asgn x.0.M (oconstr Obj.0.M (kv a.0.M 40) (kv b.0.M 2))))) " &
      "(call use.0.M (haddr x.0.M)))")

  block field_store_in_sibling_case_arm:
    assertUnchanged(
      "(stmts (case c.0.M (of (ranges 1) (stmts (asgn (dot x.0.M a.0.M 0) 5))) " &
      "(else (stmts (asgn x.0.M (oconstr Obj.0.M (kv a.0.M 40) (kv b.0.M 2)))))) " &
      "(call use.0.M (haddr x.0.M)))")

  block field_store_union_member_not_written:
    # A union constructor writes only its active member: `a` survives.
    assertUnchanged(
      "(stmts (asgn (dot x.0.M a.0.M 0) 5) " &
      "(asgn x.0.M (oconstr U.0.M (kv b.0.M 2))))")

  block field_store_impure_value_kept:
    assertUnchanged(
      "(stmts (asgn (dot x.0.M a.0.M 0) (call f.0.M)) " &
      "(asgn x.0.M (oconstr Obj.0.M (kv a.0.M 40) (kv b.0.M 2))))")

  block dead_store_unused_pure_binding:
    # var t = 5 with t never used → dead store, deleted.
    chk(
      "(stmts (var :t.0.M . . 5) (call side.0.M))",
      "(stmts (call side.0.M))")

  block dead_store_pure_expression_deleted:
    # `var t; t = (x and 255)` with `t` never read: the shape a loop unswitch
    # leaves behind once the test it fed was hoisted. Decl and store both go.
    chk(
      "(stmts (var :t.0.M . (u 64) .) " &
      "(asgn t.0.M (bitand (u 64) x.0.M 255u)) (call side.0.M))",
      "(stmts (call side.0.M))")

  block dead_decl_pure_field_read_deleted:
    # the same for a field read of a named slot, which is what the temp's own
    # initializer is (`(dot b bytes 0)`)
    chk(
      "(stmts (var :t.0.M . (u 64) (dot b.0.M bytes.0.M 0)) (call side.0.M))",
      "(stmts (call side.0.M))")

  block dead_store_keeps_faulting_expression:
    # a `deref` can fault, so evaluating it is observable: not dead code
    assertUnchanged(
      "(stmts (var :t.0.M . (u 64) .) (asgn t.0.M (deref p.0.M)) " &
      "(call side.0.M))")

  block dead_store_keeps_impure_binding:
    # var t = f() unused: the call's side effect must run, so it is kept.
    assertUnchanged(
      "(stmts (var :t.0.M . . (call f.0.M)) (call side.0.M))")

  block propagate_into_both_branches:
    chk(
      "(stmts (var :x.0.M . . (call f.0.M)) (var :y.0.M . . x.0.M) " &
      "(if (elif c.0.M (call a.0.M y.0.M)) (else (call b.0.M y.0.M))))",
      "(stmts (var :x.0.M . . (call f.0.M)) " &
      "(if (elif c.0.M (call a.0.M x.0.M)) (else (call b.0.M x.0.M))))")

  block loop_preserves_unwritten_copy:
    # `x` is not written in the loop → its copy `y` survives, inside and after.
    chk(
      "(stmts (var :x.0.M . . (call f.0.M)) (var :y.0.M . . x.0.M) " &
      "(while c.0.M (stmts (call use.0.M y.0.M))) " &
      "(call use2.0.M y.0.M))",
      "(stmts (var :x.0.M . . (call f.0.M)) " &
      "(while c.0.M (stmts (call use.0.M x.0.M))) " &
      "(call use2.0.M x.0.M))")

  block loop_writing_source_blocks:
    # `x` is reassigned in the loop → the copy can't be carried across it.
    assertUnchanged(
      "(stmts (var :x.0.M . . (call f.0.M)) (var :y.0.M . . x.0.M) " &
      "(while c.0.M (stmts (asgn x.0.M (call g.0.M)))) " &
      "(call use.0.M y.0.M))")

  block asgn_shaped_copy:
    # Inlining leaves `var y; y = x; use y`, not `var y = x`.
    chk(
      "(stmts (var :x.0.M . . (call f.0.M)) (var :y.0.M . . .) " &
      "(asgn y.0.M x.0.M) (call use.0.M y.0.M))",
      "(stmts (var :x.0.M . . (call f.0.M)) (call use.0.M x.0.M))")

  block literal_copy:
    # var y = 5; use y  →  use 5  (decl deleted)
    chk(
      "(stmts (var :y.0.M . . 5) (call use.0.M y.0.M))",
      "(stmts (call use.0.M 5))")

  block suffixed_int_literal_copy:
    # hexer's typed `7i64` is `(suf 7 "i64")`, not a bare IntLit. Inlining
    # `copyMem(..., AlwaysAvail)` produces `var size = (suf 7 "i64")` and the
    # memcpy size must become the suf node so arkham can unroll.
    chk(
      "(stmts (var :y.0.M . . (suf 7 \"i64\")) (call memcpy.0.M d.0.M s.0.M y.0.M))",
      "(stmts (call memcpy.0.M d.0.M s.0.M (suf 7 \"i64\")))")

  block literal_snapshot_survives_source_write:
    # y captures 5 at bind time; a later write to x must not poison y.
    # x itself then has no remaining reads, so its decl and the dead `x = 6`
    # store are deleted too.
    chk(
      "(stmts (var :x.0.M . . 5) (var :y.0.M . . x.0.M) " &
      "(asgn x.0.M 6) (call use.0.M y.0.M))",
      "(stmts (call use.0.M 5))")

  block through_ptr_store_keeps_pointer_copy:
    # `(*p).f = v` writes the pointee, not p. A copy of p stays valid, and
    # the LHS pointer is itself a value use — substitute it.
    chk(
      "(stmts (var :p.0.M . . (call f.0.M)) (var :q.0.M . . p.0.M) " &
      "(asgn (dot (deref q.0.M) fld.0.M) v.0.M) " &
      "(call use.0.M q.0.M))",
      "(stmts (var :p.0.M . . (call f.0.M)) " &
      "(asgn (dot (deref p.0.M) fld.0.M) v.0.M) " &
      "(call use.0.M p.0.M))")

  block loop_through_ptr_store_keeps_pointer_copy:
    # Storing through p inside a loop is not a write to p.
    chk(
      "(stmts (var :p.0.M . . (call f.0.M)) (var :q.0.M . . p.0.M) " &
      "(while c.0.M (stmts (asgn (deref q.0.M) v.0.M))) " &
      "(call use.0.M q.0.M))",
      "(stmts (var :p.0.M . . (call f.0.M)) " &
      "(while c.0.M (stmts (asgn (deref p.0.M) v.0.M))) " &
      "(call use.0.M p.0.M))")

  block scope_does_not_leak_inner_name:
    # Outer `y = inner x` is a valid copy inside the scope, but substituting
    # the inner name into a use after the `(scope)` closes would outlive x's
    # lifetime (arkham then reuses the register). Keep the outer name.
    chk(
      "(stmts (var :y.0.M . . .) " &
      "(scope (stmts (var :x.0.M . . (call f.0.M)) " &
      "(asgn y.0.M x.0.M) (call inner.0.M y.0.M))) " &
      "(call outer.0.M y.0.M))",
      "(stmts (var :y.0.M . . .) " &
      "(scope (stmts (var :x.0.M . . (call f.0.M)) " &
      "(asgn y.0.M x.0.M) (call inner.0.M x.0.M))) " &
      "(call outer.0.M y.0.M))")

  block addr_snapshot_inlined_inc:
    # The inliner's by-address residue for a compound lvalue: `inc st.tags`
    # splices as a pointer temp. Substitute the address into both derefs
    # (the rewriter later folds `(deref (haddr …))`) and delete the temp.
    chk(
      "(stmts (var :st.0.M . . (call f.0.M)) " &
      "(var :p.0.M . (ptr (i 64)) (haddr (dot (deref st.0.M) tags.0.M 0))) " &
      "(asgn (deref p.0.M) (add (i 64) (deref p.0.M) 1)))",
      "(stmts (var :st.0.M . . (call f.0.M)) " &
      "(asgn (deref (haddr (dot (deref st.0.M) tags.0.M 0))) " &
      "(add (i 64) (deref (haddr (dot (deref st.0.M) tags.0.M 0))) 1)))")

  block addr_snapshot_kept_out_of_loop:
    # An invariant address used as a plain value inside a loop (what
    # `induction_variables` hoists) is not spliced back into it — neither
    # directly nor through a copy, which must not be renamed to `p` either:
    # `p`'s decl is only deletable while its reads are all spliced away.
    # `y`'s initializer sits at `p`'s own depth, but `p` survives (the loop
    # reads it), so splicing the address there would compute it twice: the
    # splice is taken back and `y` stays a copy of `p`.
    assertUnchanged(
      "(stmts (var :st.0.M . . (call f.0.M)) " &
      "(var :p.0.M . (ptr (i 64)) (haddr (dot (deref st.0.M) tags.0.M 0))) " &
      "(var :y.0.M . (ptr (i 64)) p.0.M) " &
      "(loop (stmts (call use.0.M y.0.M) (call use.0.M p.0.M)) " &
      "(continue c.0.M)))")

  block addr_snapshot_spine_write_blocks:
    # The spine symbol is reassigned between binding and use: the address
    # would differ, so the use may not be substituted (and the decl stays).
    assertUnchanged(
      "(stmts (var :st.0.M . . (call f.0.M)) " &
      "(var :p.0.M . (ptr (i 64)) (haddr (dot (deref st.0.M) tags.0.M 0))) " &
      "(asgn st.0.M (call g.0.M)) " &
      "(asgn (deref p.0.M) 1))")

  block addr_snapshot_loop_spine_write_blocks:
    # Same across a loop back-edge: st is written in the body, so the
    # snapshot cannot be carried into it.
    assertUnchanged(
      "(stmts (var :st.0.M . . (call f.0.M)) " &
      "(while c.0.M (stmts " &
      "(var :p.0.M . (ptr (i 64)) (haddr (dot (deref st.0.M) tags.0.M 0))) " &
      "(asgn st.0.M (call g.0.M)) " &
      "(asgn (deref p.0.M) 1))))")

  block addr_snapshot_of_itself_blocks:
    # A pointer stepped from itself: splicing the address into the read would
    # step it a second time.
    assertUnchanged(
      "(stmts (var :p.0.M . (ptr (i 64)) (call f.0.M)) " &
      "(asgn p.0.M (addr (pat p.0.M 1))) " &
      "(asgn (deref p.0.M) 1))")

  block addr_snapshot_pins_spine_local:
    # q's only counted read sits inside the snapshot; splicing duplicates it,
    # so q's decl must survive even though that read is "rewritten away".
    chk(
      "(stmts (var :q.0.M . . (call f.0.M)) " &
      "(var :p.0.M . (ptr (i 64)) (haddr (deref q.0.M))) " &
      "(asgn (deref p.0.M) 1))",
      "(stmts (var :q.0.M . . (call f.0.M)) " &
      "(asgn (deref (haddr (deref q.0.M))) 1))")

  block addr_snapshot_affine_index:
    # `a[ai + j]` through the inlined accessor: an index computed from slot
    # values by `add` is as stable as a bare symbol, so the pointer temp folds.
    chk(
      "(stmts (var :a.0.M . . (call f.0.M)) " &
      "(var :ai.0.M . (i 64) (call g.0.M)) (var :j.0.M . (i 64) (call g.0.M)) " &
      "(var :p.0.M . (ptr (f 64)) " &
      "(haddr (pat (dot a.0.M data.0.M 0) (add (i 64) ai.0.M j.0.M)))) " &
      "(call use.0.M (deref p.0.M)))",
      "(stmts (var :a.0.M . . (call f.0.M)) " &
      "(var :ai.0.M . (i 64) (call g.0.M)) (var :j.0.M . (i 64) (call g.0.M)) " &
      "(call use.0.M (deref " &
      "(haddr (pat (dot a.0.M data.0.M 0) (add (i 64) ai.0.M j.0.M))))))")

  block affine_value_single_use_forwarded:
    # The index parameter of an inlined `[]=`: bound to a temp because the
    # body writes through a pointer, read once. Forwarding it is what lets
    # `induction_variables` see `ai + j` on the store as well as on the load.
    chk(
      "(stmts (var :ai.0.M . (i 64) (call f.0.M)) (var :j.0.M . (i 64) (call g.0.M)) " &
      "(var :i.0.M . (i 64) (add (i 64) ai.0.M j.0.M)) " &
      "(asgn (pat p.0.M i.0.M) 1))",
      "(stmts (var :ai.0.M . (i 64) (call f.0.M)) (var :j.0.M . (i 64) (call g.0.M)) " &
      "(asgn (pat p.0.M (add (i 64) ai.0.M j.0.M)) 1))")

  block affine_value_two_uses_kept:
    # Read twice: forwarding would compute the sum twice.
    assertUnchanged(
      "(stmts (var :ai.0.M . (i 64) (call f.0.M)) (var :j.0.M . (i 64) (call g.0.M)) " &
      "(var :i.0.M . (i 64) (add (i 64) ai.0.M j.0.M)) " &
      "(asgn (pat p.0.M i.0.M) 1) (asgn (pat q.0.M i.0.M) 2))")

  block pure_expr_single_use_spliced:
    # The inliner's expression temps: bound to pure non-affine expressions
    # and read once, so each folds into its consumer instead of paying a
    # materialize-and-move.
    chk(
      "(stmts (var :x.0.M . (i 64) (call f.0.M)) " &
      "(var :a.0.M . (i 64) (bitand (i 64) x.0.M 255)) " &
      "(var :b.0.M . (i 64) (bitand (i 64) (shr (i 64) x.0.M 2) 255)) " &
      "(call use.0.M (add (i 64) a.0.M b.0.M)))",
      "(stmts (var :x.0.M . (i 64) (call f.0.M)) " &
      "(call use.0.M (add (i 64) (bitand (i 64) x.0.M 255) " &
      "(bitand (i 64) (shr (i 64) x.0.M 2) 255))))")

  block pure_expr_dep_write_blocks:
    # A dependency rewritten between binding and use recomputes to a
    # different value: the snapshot dies with the write.
    assertUnchanged(
      "(stmts (var :x.0.M . (i 64) (call f.0.M)) " &
      "(var :a.0.M . (i 64) (bitand (i 64) x.0.M 255)) " &
      "(asgn x.0.M (call g.0.M)) " &
      "(call use.0.M a.0.M))")

  block pure_expr_two_uses_kept:
    # Read twice: splicing would compute the expression twice.
    assertUnchanged(
      "(stmts (var :x.0.M . (i 64) (call f.0.M)) " &
      "(var :a.0.M . (i 64) (bitand (i 64) x.0.M 255)) " &
      "(call use.0.M a.0.M) (call use.0.M a.0.M))")

  block pure_expr_impure_init_kept:
    # A deref may fault: not a pure value expression, never spliced.
    assertUnchanged(
      "(stmts (var :a.0.M . (i 64) (deref p.0.M)) " &
      "(call use.0.M a.0.M))")

  block value_of_closed_scope_does_not_cross_label:
    assertUnchanged(
      "(stmts (var :e.0.M . (i 64) .) " &
      "(scope (var :a.0.M . (i 64) (call f.0.M)) " &
      "(asgn e.0.M (add (i 64) a.0.M 1)) (jmp L.0.M)) " &
      "(lab :L.0.M) (call use.0.M e.0.M))")

  block dropped_splice_reads_the_holder:
    # `x` survives (the last `use` reads it), so it is not spliced into the
    # branch; `b` is deleted, so the branch must read `x`.
    chk(
      "(stmts (var :a.0.M . (i 64) (call f.0.M)) " &
      "(var :x.0.M . (i 64) (add (i 64) a.0.M 1)) " &
      "(var :b.0.M . (i 64) x.0.M) " &
      "(ite c.0.M (stmts (call use.0.M b.0.M) (asgn a.0.M (call g.0.M))) .) " &
      "(call use.0.M b.0.M))",
      "(stmts (var :a.0.M . (i 64) (call f.0.M)) " &
      "(var :x.0.M . (i 64) (add (i 64) a.0.M 1)) " &
      "(ite c.0.M (stmts (call use.0.M x.0.M) (asgn a.0.M (call g.0.M))) .) " &
      "(call use.0.M x.0.M))")

  block affine_value_operand_write_blocks:
    # An operand changes between the binding and the use.
    assertUnchanged(
      "(stmts (var :ai.0.M . (i 64) (call f.0.M)) (var :j.0.M . (i 64) (call g.0.M)) " &
      "(var :i.0.M . (i 64) (add (i 64) ai.0.M j.0.M)) " &
      "(asgn j.0.M (call g.0.M)) " &
      "(asgn (pat p.0.M i.0.M) 1))")

  block inlined_callee_with_early_returns:
    # This is the miscompile the literal snapshots were disabled for. An inlined callee
    # with early `return`s lowers to `… (jmp ret) … (lab ret) …` *inside* one
    # branch; the `lab` revives that branch. `(asgn r x)` after it is a branch
    # write like any other and must not survive the join with the else arm's
    # `(asgn r (false))` — substituting `(false)` into the following `if` was
    # `multiReplace` silently replacing nothing.
    assertUnchanged(
      "(stmts (var :r.0.M . . .) (var :v.0.M . . (call f.0.M)) " &
      "(if (elif c.0.M (stmts " &
      "(jmp ret.0.M) (lab :ret.0.M) (asgn r.0.M v.0.M))) " &
      "(else (stmts (asgn r.0.M (false))))) " &
      "(if (elif r.0.M (call use.0.M))))")

  block jump_out_of_branch_still_isolated:
    # Same machinery, but the branch really leaves: the `lab` is *after* the
    # `if`, so the else arm's `(false)` still may not escape the join.
    assertUnchanged(
      "(stmts (var :r.0.M . . .) " &
      "(if (elif c.0.M (stmts (asgn r.0.M (true)) (jmp ret.0.M))) " &
      "(else (stmts (asgn r.0.M (false))))) " &
      "(lab :ret.0.M) " &
      "(if (elif r.0.M (call use.0.M))))")

  # ---- read-only addr-taken extension -------------------------------------
  # These need callee summaries: parse a module carrying `(smry …)` pragma
  # procs sharing the body buffer's pool/tags so SymIds line up, then collect.

  proc summariesFor(buf: var TokenBuf; modSrc: string): FunctionSummaryTable =
    var mb = parseFromBuffer(modSrc, "M", 100, sharedPool = buf.pool,
                             sharedTags = buf.tags)
    collectFunctionSummaries(mb)

  const
    RoDecl =                       # reads through param 0, keeps nothing
      "(stmts (proc :ro.0.M (params (param p.0.M (ptr (i 64)))) . " &
      "(pragmas (smry (param 0 0 reads))) (stmts)))"
    EscDecl =                      # reads through param 0, pointer into it
                                   # leaves via the result (no global store)
      "(stmts (proc :esc.0.M (params (param p.0.M (ptr (i 64)))) (ptr (c 8)) " &
      "(pragmas (smry (param 0 0 reads escapes))) (stmts)))"
    WrDecl =                       # writes through param 0
      "(stmts (proc :wr.0.M (params (param p.0.M (ptr (i 64)))) . " &
      "(pragmas (smry (param 0 0 reads writes))) (stmts)))"

  template chkS(input, decls, expected: string) =
    var buf = parse(input)
    var smt = summariesFor(buf, decls)
    runCopyProp(buf, default(Cursor), addr smt, nil)
    let got = toString(buf)
    let want = canon(expected)
    doAssert got == want, "MISMATCH\n  got:  " & got & "\n  want: " & want

  template assertUnchangedS(input, decls: string) =
    var buf = parse(input)
    var smt = summariesFor(buf, decls)
    let before = toString(buf)
    runCopyProp(buf, default(Cursor), addr smt, nil)
    doAssert toString(buf) == before, "expected unchanged:\n  " & input

  block readonly_addr_taken_copy_elided:
    # The target shape itself: an inliner's defensive copy whose address only feeds a
    # non-writing, non-escaping callee. The copy folds away entirely — even
    # the `(haddr y)` storage use is redirected to the source.
    chkS(
      "(stmts (var :x.0.M . . (call f.0.M)) " &
      "(var :y.0.M . . x.0.M) " &
      "(call ro.0.M (haddr y.0.M)) " &
      "(call use.0.M y.0.M))",
      RoDecl,
      "(stmts (var :x.0.M . . (call f.0.M)) " &
      "(call ro.0.M (haddr x.0.M)) " &
      "(call use.0.M x.0.M))")

  block escape_to_result_derived_read_ok:
    # `readRawData` shape: the address escapes, but only into the result,
    # and the derived pointer is only ever a load base.
    chkS(
      "(stmts (var :x.0.M . . (call f.0.M)) " &
      "(var :y.0.M . . x.0.M) " &
      "(var :p.0.M . . (call esc.0.M (haddr y.0.M))) " &
      "(call use.0.M (pat p.0.M 0)))",
      EscDecl,
      "(stmts (var :x.0.M . . (call f.0.M)) " &
      "(var :p.0.M . . (call esc.0.M (haddr x.0.M))) " &
      "(call use.0.M (pat p.0.M 0)))")

  block escape_result_discarded_ok:
    # Escaping param, but the call result is dropped: nothing survives.
    chkS(
      "(stmts (var :x.0.M . . (call f.0.M)) " &
      "(var :y.0.M . . x.0.M) " &
      "(call esc.0.M (haddr y.0.M)) " &
      "(call use.0.M y.0.M))",
      EscDecl,
      "(stmts (var :x.0.M . . (call f.0.M)) " &
      "(call esc.0.M (haddr x.0.M)) " &
      "(call use.0.M x.0.M))")

  block returned_parameter_written_blocks:
    # `return p`: no `escapes`, only the result's class names the parameter.
    assertUnchangedS(
      "(stmts (var :x.0.M . . (call f.0.M)) " &
      "(var :y.0.M . . x.0.M) " &
      "(var :p.0.M . . (call same.0.M (haddr y.0.M))) " &
      "(asgn (deref p.0.M) 1) " &
      "(call use.0.M y.0.M))",
      "(stmts (proc :same.0.M (params (param p.0.M (ptr (i 64)))) (ptr (i 64)) " &
      "(pragmas (smry (param 0 0 reads) result 0)) (stmts)))")

  block address_in_written_argument_blocks:
    # The callee may have stored the address in the object it writes.
    assertUnchangedS(
      "(stmts (var :x.0.M . . (call f.0.M)) " &
      "(var :y.0.M . . x.0.M) " &
      "(call put.0.M b.0.M (haddr y.0.M)) " &
      "(call use.0.M y.0.M))",
      "(stmts (proc :put.0.M (params (param b.0.M (ptr (ptr (i 64)))) " &
      "(param p.0.M (ptr (i 64)))) . " &
      "(pragmas (smry (param 0 0 writes) (param 1 1 reads))) (stmts)))")

  block address_in_global_blocks:
    assertUnchangedS(
      "(stmts (var :x.0.M . . (call f.0.M)) " &
      "(var :y.0.M . . x.0.M) " &
      "(call save.0.M (haddr y.0.M)) " &
      "(call use.0.M y.0.M))",
      "(stmts (proc :save.0.M (params (param p.0.M (ptr (i 64)))) . " &
      "(pragmas (smry writeGlobal (param 0 0 reads))) (stmts)))")

  block constref_beside_written_argument_ok:
    # `add(dest, s)` with a by-value `s`: its address dies with the call.
    chkS(
      "(stmts (var :x.0.M . . (call f.0.M)) " &
      "(var :y.0.M . . x.0.M) " &
      "(call app.0.M b.0.M (haddr y.0.M)) " &
      "(call use.0.M y.0.M))",
      "(stmts (proc :app.0.M (params (param b.0.M (ptr (i 64))) " &
      "(param s.0.M (ptr (i 64)))) . " &
      "(pragmas (smry writeGlobal (param 0 0 writes) (param 1 1 reads constref))) (stmts)))",
      "(stmts (var :x.0.M . . (call f.0.M)) " &
      "(call app.0.M b.0.M (haddr x.0.M)) " &
      "(call use.0.M x.0.M))")

  block derived_pointer_written_blocks:
    # A store through the derived pointer writes y's storage: no folding.
    assertUnchangedS(
      "(stmts (var :x.0.M . . (call f.0.M)) " &
      "(var :y.0.M . . x.0.M) " &
      "(var :p.0.M . . (call esc.0.M (haddr y.0.M))) " &
      "(asgn (pat p.0.M 0) 1) " &
      "(call use.0.M y.0.M))",
      EscDecl)

  block derived_pointer_escapes_blocks:
    # The derived pointer is handed to an unknown callee: no folding.
    assertUnchangedS(
      "(stmts (var :x.0.M . . (call f.0.M)) " &
      "(var :y.0.M . . x.0.M) " &
      "(var :p.0.M . . (call esc.0.M (haddr y.0.M))) " &
      "(call sink.0.M p.0.M) " &
      "(call use.0.M y.0.M))",
      EscDecl)

  block writing_callee_blocks:
    assertUnchangedS(
      "(stmts (var :x.0.M . . (call f.0.M)) " &
      "(var :y.0.M . . x.0.M) " &
      "(call wr.0.M (haddr y.0.M)) " &
      "(call use.0.M y.0.M))",
      WrDecl)

  block escape_into_nested_expr_blocks:
    # The escaping call's result flows into a bigger expression: untrackable.
    assertUnchangedS(
      "(stmts (var :x.0.M . . (call f.0.M)) " &
      "(var :y.0.M . . x.0.M) " &
      "(var :q.0.M . . (add (i 64) (call esc.0.M (haddr y.0.M)) 1)) " &
      "(call use.0.M y.0.M))",
      EscDecl)

  block deref_haddr_store_blocks:
    # `(asgn (deref (haddr y)) 1)` writes y's own storage.
    assertUnchangedS(
      "(stmts (var :x.0.M . . (call f.0.M)) " &
      "(var :y.0.M . . x.0.M) " &
      "(call ro.0.M (haddr y.0.M)) " &
      "(asgn (deref (haddr y.0.M)) 1) " &
      "(call use.0.M y.0.M))",
      RoDecl)

  block rederived_pointer_store_blocks:
    # The inlined `=wasMoved` of a `sink` param's nested field: `d` points into
    # x, `d2` is formed from d's value, and the store through d2 writes x. x is
    # not read-only, so the copy taken before the store must stay (substituting
    # x for y moved the cleared field into `use` — std/tables' `rawPut` stored
    # nil refs under `--opt:speed`).
    # (`d2` itself is a stable address and folds into the store; `y` stays.)
    chkS(
      "(stmts (var :x.0.M . . (call f.0.M)) " &
      "(var :y.0.M . . x.0.M) " &
      "(var :d.0.M . . (haddr (dot x.0.M b.0.M 0))) " &
      "(var :d2.0.M . . (haddr (dot (deref d.0.M) p.0.M 0))) " &
      "(asgn (deref d2.0.M) 1) " &
      "(call use.0.M y.0.M))",
      RoDecl,
      "(stmts (var :x.0.M . . (call f.0.M)) " &
      "(var :y.0.M . . x.0.M) " &
      "(var :d.0.M . . (haddr (dot x.0.M b.0.M 0))) " &
      "(asgn (deref (haddr (dot (deref d.0.M) p.0.M 0))) 1) " &
      "(call use.0.M y.0.M))")

  block rederived_pointer_to_writing_callee_blocks:
    # The same re-derived address handed to a callee that writes through it.
    assertUnchangedS(
      "(stmts (var :x.0.M . . (call f.0.M)) " &
      "(var :y.0.M . . x.0.M) " &
      "(var :d.0.M . . (haddr (dot x.0.M b.0.M 0))) " &
      "(call wr.0.M (haddr (dot (deref d.0.M) p.0.M 0))) " &
      "(call use.0.M y.0.M))",
      WrDecl)

  block cast_addr_binding_tracked:
    # The inlined `readRawData` short branch: a cast only re-types the pointer,
    # so `var p = (conv (aptr (c 8)) (haddr y))` is a tracked derived binding;
    # with p read-only-used the copy still folds.
    chkS(
      "(stmts (var :x.0.M . . (call f.0.M)) " &
      "(var :y.0.M . . x.0.M) " &
      "(var :p.0.M . . (conv (aptr (c 8)) (haddr y.0.M))) " &
      "(call ro.0.M p.0.M) " &
      "(call use.0.M (pat p.0.M 0)))",
      RoDecl,
      "(stmts (var :x.0.M . . (call f.0.M)) " &
      "(var :p.0.M . . (conv (aptr (c 8)) (haddr x.0.M))) " &
      "(call ro.0.M p.0.M) " &
      "(call use.0.M (pat p.0.M 0)))")

  block addr_in_arithmetic_blocks:
    # An address disappearing into integer arithmetic can travel anywhere —
    # the bif `appendU64` hazard class must still taint.
    assertUnchangedS(
      "(stmts (var :x.0.M . . (call f.0.M)) " &
      "(var :y.0.M . . x.0.M) " &
      "(var :q.0.M . . (add (i 64) (cast (i 64) (haddr y.0.M)) 1)) " &
      "(call use.0.M y.0.M q.0.M))",
      RoDecl)

  block scalar_copy_keeps_storage:
    # A register-sized copy is stable, but rewriting its `(haddr y)` would pin
    # the source to the stack — value uses substitute, the storage use stays.
    chkS(
      "(stmts (var :x.0.M . . (call f.0.M)) " &
      "(var :y.0.M . (u 64) x.0.M) " &
      "(call ro.0.M (haddr y.0.M)) " &
      "(call use.0.M y.0.M))",
      RoDecl,
      "(stmts (var :x.0.M . . (call f.0.M)) " &
      "(var :y.0.M . (u 64) x.0.M) " &
      "(call ro.0.M (haddr y.0.M)) " &
      "(call use.0.M x.0.M))")

  block written_source_keeps_haddr:
    # y is frozen, but its source x is reassigned later: the storage
    # substitution must not happen (the derived reads would see the new x bytes).
    assertUnchangedS(
      "(stmts (var :x.0.M . . (call f.0.M)) " &
      "(var :y.0.M . . x.0.M) " &
      "(call ro.0.M (haddr y.0.M)) " &
      "(asgn x.0.M (call g.0.M)))",
      RoDecl)

  echo "copyprop.nim: all self-tests passed"
