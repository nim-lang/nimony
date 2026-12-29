#
#
#           NIFC Loop Unswitching (nifcore)
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this
#    distribution, for details about the copyright.
#

## Hoists a loop-invariant `if` condition out of a `while` by duplicating the
## loop — classic loop unswitching. The motivating shape is an inlined string
## accessor inside a per-char loop:
##
##   (while (lt i len)
##     … (if (elif (le SSO-TEST 14) (stmts SHORT)) (else LONG)) …)
##
## `s[i]`'s "is this string short?" test is re-evaluated every iteration — in
## nifbuilder's `addSymbol` the same test runs four times per character — while
## gcc -O3 evaluates it once and splits the whole path. After unswitching:
##
##   (if (elif SSO-TEST≤14 (stmts (while … SHORT-only …)))
##       (else       (stmts (while … LONG-only …))))
##
## and *every* `if` inside the copies whose condition is structurally identical
## to the hoisted one collapses to the known branch — the four tests become one,
## executed once before the loop.
##
## Soundness gates:
##  * the condition is a pure, trap-free expression: symbols, literals, field
##    reads of named slots, conversions, comparisons and non-trapping arithmetic
##    — no calls, no deref/indexing, no div/mod (it is evaluated unconditionally
##    now, even when the loop body would never have reached it);
##  * every symbol the condition reads is invariant across the loop: never
##    assigned inside it, and — when the symbol is address-taken anywhere in the
##    proc, or is a global — the loop body must additionally contain no call and
##    no store the scan cannot attribute to a named local slot (nothing can
##    write memory behind the scan's back);
##  * the loop is small enough to duplicate (`MaxUnswitchSpan` tokens).
##
## The second copy's declarations (labels and locals) are freshened
## (`` `us.<n> ``, locals of the body being duplicated).
##
## `vectorizer.runLoopOpts` drives this module. It splits an innermost loop
## with `splitGuardedLoop` when that lets a copy vectorize, and runs
## `runUnswitch` where hoisting the test pays for itself. That is a fixpoint:
## one loop per round; iterated rounds hoist a condition out of nested loops
## level by level (the inner unswitch leaves `(if C (while…)…)` directly in the
## outer body, which the next round can hoist again).

import std / [assertions, tables, sets]
import ".." / ".." / "lib" / nifcoreparse   # re-exports nifcore
import ".." / ".." / "lib" / nifcdecl        # stmtKind/exprKind/substructureKind
import ".." / ".." / "models" / tags         # tag ids for synthesis
import patchsets

const
  MaxUnswitchSpan* = 600   ## max tokens of a `while` we are willing to duplicate
  MaxRounds = 16
  MaxSubstDepth = 8       ## how deep the loop-local temp chase goes
  SingleTestMinCost = 2   ## what a condition tested once must cost to qualify:
                          ## a comparison over arithmetic (`jj + 3 < jMax`,
                          ## the vectorizer's run test), not a bare flag or
                          ## `a < b`. At 2 the tiled matmul kernels hoist the
                          ## vector-path test out of their k loop (-4% Ir);
                          ## nifbench is unchanged (+18 of 1.8G Ir) and native
                          ## nimsem grows 0.09%.

  ControlStmts = {IfS, CaseS, WhileS, TryS, IteS, LoopS, OnerrS}
    ## statements a definition can hide inside: a def under one of these does
    ## not necessarily run before the test does, so it is not chased.

type
  Candidate = object
    whilePos: int               ## the loop to duplicate (orig position)
    condPos: int                ## the invariant condition (orig position)
    opaque: bool                ## what `scanEffects` said about the loop

  Unswitcher* = object
    orig*: ptr TokenBuf         ## the buffer the loops under consideration live in
    counter*: int               ## of the `` `us `` names minted so far
    procAddrTaken*: HashSet[SymId]
    defs: Table[SymId, int]
      ## the loop currently under consideration: every loop-local symbol with
      ## exactly one straight-line definition, mapped to the position of the
      ## defining expression. See `scanLoopDefs`.

func child0(c: Cursor): Cursor {.inline.} =
  result = c
  inc result

func isLocalSym(c: Unswitcher; s: SymId): bool {.inline.} =
  c.orig[].pool.symIsLocal(s)

func writableByOpaque(c: Unswitcher; s: SymId): bool {.inline.} =
  ## Could a call or a through-pointer store of an `opaque` loop write `s`?
  s in c.procAddrTaken or not isLocalSym(c, s)

# ── structural equality ──────────────────────────────────────────────────────

proc sameTree(a, b: Cursor): bool =
  ## Token-wise structural equality of two subtrees (line info ignored).
  if a.kind != b.kind: return false
  case a.kind
  of TagLit:
    if a.cursorTagId != b.cursorTagId: return false
    var x = a
    var y = b
    result = true
    x.into:
      y.into:
        while x.hasMore and y.hasMore:
          if result and not sameTree(x, y): result = false
          skip x
          skip y
        if x.hasMore or y.hasMore: result = false
        while x.hasMore: skip x
        while y.hasMore: skip y
  of Symbol, SymbolDef: result = a.symId == b.symId
  of IntLit: result = intVal(a) == intVal(b)
  of UIntLit: result = uintVal(a) == uintVal(b)
  of CharLit: result = charLit(a) == charLit(b)
  of StrLit, Ident: result = strVal(a) == strVal(b)
  of FloatLit: result = floatVal(a) == floatVal(b)
  of DotToken: result = true
  else: result = false

# ── condition purity + symbol collection ─────────────────────────────────────

proc pureCondImpl(n: var Cursor; syms: var seq[SymId]): bool =
  ## Advances `n` past the subtree; true iff it is safe to evaluate the
  ## expression unconditionally and its value depends only on `syms`.
  case n.kind
  of Symbol:
    syms.add n.symId
    inc n
    result = true
  of IntLit, UIntLit, CharLit, FloatLit:
    inc n
    result = true
  of TagLit:
    case n.exprKind
    of TrueC, FalseC:
      skip n
      result = true
    of SufC:
      # (suf LIT "suffix")
      skip n
      result = true
    of NotC, AndC, OrC, EqC, NeqC, LeC, LtC:
      result = true
      n.into:
        while n.hasMore:
          if not pureCondImpl(n, syms): result = false
    of AddC, SubC, MulC, NegC, ShlC, ShrC, BitandC, BitorC, BitxorC, BitnotC:
      # arithmetic carries its result type as the first operand — `(bitand
      # (u 64) x 255u)` — and a type subtree is metadata, not a value. Walking
      # it as one made every inlined accessor's mask look impure, which is why
      # the SSO shape never reached the invariance test at all.
      result = true
      n.into:
        if n.hasMore: skip n                  # the result type
        while n.hasMore:
          if not pureCondImpl(n, syms): result = false
    of ConvC, CastC:
      # (conv TYPE X) — the type subtree carries type symbols, not values.
      result = true
      n.into:
        if n.hasMore: skip n                  # the target type
        while n.hasMore:
          if not pureCondImpl(n, syms): result = false
    of DotC:
      # (dot BASE field depth) — a field read of a named slot. The BASE spine
      # must itself be pure (a symbol / nested dot / conv); the field symbol
      # and depth are metadata, not values.
      result = true
      n.into:
        if n.hasMore:
          if not pureCondImpl(n, syms): result = false
        while n.hasMore: skip n
    else:
      # calls, deref/pat/at (may trap or read mutable memory behind a pointer),
      # div/mod (trap), addr, constructors, `ovf`, …: not hoistable.
      skip n
      result = false
  else:
    inc n
    result = false

proc pureCond(c: Cursor; syms: var seq[SymId]): bool =
  var n = c
  result = pureCondImpl(n, syms)

# ── loop-body effect scan ────────────────────────────────────────────────────

proc slotRoot(c: Cursor): SymId =
  ## The named slot an lvalue writes, or SymId(0) for a through-pointer or
  ## unmodelled destination (the deref-aware root, mirroring the inliner's
  ## `slotRootOf`).
  result = SymId(0)
  var n = c
  while true:
    case n.kind
    of Symbol: return n.symId
    of TagLit:
      case n.exprKind
      of DerefC, PatC: return SymId(0)
      of DotC, AtC: inc n
      of ConvC, CastC:
        inc n; skip n                          # past the type
      else: return SymId(0)
    else: return SymId(0)

proc scanEffects(c: Cursor; assigned: var HashSet[SymId];
                 opaque: var bool) =
  ## Collect the symbols the subtree assigns; set `opaque` when it could write
  ## memory the scan cannot attribute to a named slot (through-pointer store,
  ## any call/instr) — `jtrue` writes its listed flags, so those count as
  ## assignments, not as opaque.
  if c.kind != TagLit: return
  case c.stmtKind
  of AsgnS:
    let s = slotRoot(child0(c))
    if s == SymId(0): opaque = true
    else: assigned.incl s
  of VarS, ConstS, GvarS, TvarS, MflagS, VflagS:
    # A declaration inside the loop re-initializes its symbol every iteration —
    # a loop-local existence is per-iteration by construction, so its value can
    # never be loop-invariant. (Missing this hoisted an enum-range check whose
    # `ii` was the loop body's own conversion temp: the hoisted condition read
    # a variable that did not exist yet.)
    let d = child0(c)
    if d.kind == SymbolDef: assigned.incl d.symId
  of JtrueS:
    var n = c
    n.loopInto:
      if n.kind == Symbol: assigned.incl n.symId
      skip n
    return
  else: discard
  if c.exprKind in {CallC, InstrC} or c.stmtKind in {CallS, InstrS}:
    opaque = true
  var n = c
  n.loopInto:
    scanEffects(n, assigned, opaque)
    skip n

proc collectAddrTaken*(c: Cursor; acc: var HashSet[SymId]) =
  if c.kind != TagLit: return
  if c.exprKind in AddrKinds:
    let s = slotRoot(child0(c))
    if s != SymId(0): acc.incl s
  var n = c
  n.loopInto:
    collectAddrTaken(n, acc)
    skip n

# ── loop-local definition chasing ────────────────────────────────────────────

proc scanLoopDefs(orig: ptr TokenBuf; n: Cursor; straight: bool;
                  defs: var Table[SymId, int]; multi: var HashSet[SymId];
                  blocked: var bool) =
  ## The inlined-accessor shape does not test a symbol the caller can see; it
  ## tests a temp the loop body computes for itself:
  ##
  ##   (var :bytes`h … (dot b bytes 0))
  ##   (asgn `x (conv (i 64) (bitand (u 64) bytes`h 255u)))
  ##   (if (elif (lt 14 `x) …))
  ##
  ## `x` is written every iteration, so the plain "never assigned in the loop"
  ## test rejects it although its value is loop-invariant. This collects the
  ## temps whose definition may be substituted back into the condition: exactly
  ## one definition, on the loop's straight-line path — not under an `if`, a
  ## `case` or an inner `while` — so the value the test reads is always that
  ## expression, evaluated from that expression's symbols.
  if n.kind != TagLit: return
  case n.stmtKind
  of JmpS:
    # a jump can skip a definition, so "textually before" stops implying "ran"
    blocked = true
  of VarS, ConstS:
    var s = SymId(0)
    var pos = -1
    var it = n
    it.into:
      if it.hasMore:
        if it.kind == SymbolDef: s = symId(it)
        skip it                                  # name
      if it.hasMore: skip it                     # pragmas
      if it.hasMore: skip it                     # type
      if it.hasMore:
        if it.kind != DotToken: pos = cursorToPosition(orig[], it)
        skip it                                  # initializer
      while it.hasMore: skip it
    if s != SymId(0):
      if pos < 0:
        # `(var :x . T .)` — a slot declaration with no initializer. It is not
        # a definition, so it neither provides nor destroys one: the `asgn` that
        # follows is what defines `x`. (The inliner emits exactly this pair for
        # every inlined result.)
        discard
      elif straight and not defs.hasKey(s): defs[s] = pos
      else: multi.incl s
  of AsgnS:
    let dst = child0(n)
    var val = dst
    skip val
    if dst.kind == Symbol:
      let s = symId(dst)
      if straight and not defs.hasKey(s): defs[s] = cursorToPosition(orig[], val)
      else: multi.incl s
    else:
      let s = slotRoot(dst)
      if s != SymId(0): multi.incl s
  else: discard
  let inner = straight and n.stmtKind notin ControlStmts
  var it = n
  it.loopInto:
    scanLoopDefs(orig, it, inner, defs, multi, blocked)
    skip it

proc collectLoopDefs(c: var Unswitcher; whileCur: Cursor; opaque: bool) =
  ## Fill `c.defs` for one loop. A symbol defined twice, or defined anywhere but
  ## the straight-line path, is dropped: only a single unconditional definition
  ## lets the condition be rewritten in terms of the definition's own symbols.
  ## The same goes for a symbol that a call or a through-pointer store of an
  ## `opaque` loop (`scanEffects`) could write: its definition is then not its
  ## only one.
  c.defs = initTable[SymId, int]()
  var multi = initHashSet[SymId]()
  var blocked = false
  var body = whileCur
  body.into:
    # `(while COND BODY)` leads with its condition; `(loop BODY (continue
    # COND))` leads with the body, which is exactly what must be scanned.
    if whileCur.stmtKind == WhileS and body.hasMore: skip body
    while body.hasMore:
      scanLoopDefs(c.orig, body, true, c.defs, multi, blocked)
      skip body
  if blocked:
    c.defs.clear()
  else:
    for s in multi: c.defs.del s
    if opaque:
      var writable: seq[SymId] = @[]
      for s in c.defs.keys:
        if writableByOpaque(c, s): writable.add s
      for s in writable: c.defs.del s

proc expandCond(c: Unswitcher; dest: var TokenBuf; n: Cursor; bound: int;
                depth: int) =
  ## Copy the expression at `n` into `dest`, replacing every chaseable symbol by
  ## its defining expression, so the result speaks only of symbols that exist
  ## outside the loop. `bound` is the position of the condition being
  ## canonicalized: a definition that comes after it did not produce the value
  ## the test reads, so it is not substituted. A definition's own symbols are
  ## read where it stands, so its position is the bound for them.
  case n.kind
  of Symbol:
    let s = symId(n)
    let dp = c.defs.getOrDefault(s, -1)
    if dp >= 0 and dp < bound and depth < MaxSubstDepth:
      let d = cursorAt(c.orig[], dp)
      expandCond(c, dest, d, dp, depth + 1)
    else:
      dest.addSubtree n
  of TagLit:
    let li = rawLineInfo(n)
    dest.openTag n.cursorTagId
    if li.isValid: dest.appendLineInfo li
    # the selector of a `dot` and the key of a `kv` are field names, not temps
    let named = n.exprKind == DotC or n.substructureKind == KvU
    let isSel = n.exprKind == DotC
    var it = n
    var idx = 0
    it.loopInto:
      if not named or (idx == 0) == isSel:
        expandCond(c, dest, it, bound, depth)
      else:
        dest.addSubtree it
      inc idx
      skip it
    dest.closeTag()
  else:
    dest.addSubtree n

proc canonCond(c: Unswitcher; condPos: int): TokenBuf =
  ## The condition at `condPos` with every chaseable temp substituted away.
  ## This is what gets hoisted, and what conditions are compared by: two tests
  ## reading two different inlined copies of the same accessor are the same
  ## test, and only the canonical form says so.
  result = createTokenBuf(32, c.orig[].pool, c.orig[].tags)
  let cur = cursorAt(c.orig[], condPos)
  expandCond(c, result, cur, condPos, 0)

proc canonAt(c: Unswitcher; cond: Cursor): TokenBuf {.inline.} =
  canonCond(c, cursorToPosition(c.orig[], cond))

proc condCost(n: Cursor): int =
  ## What the test costs per iteration, roughly: a memory read 2, an arithmetic
  ## or compare operation 1, a conversion or literal 0. A bare `(elif flag …)`
  ## therefore costs 0 — hoisting it would trade a `cmp` for a duplicated loop.
  if n.kind != TagLit: return 0
  var skipFirst = false
  case n.exprKind
  of DotC, DerefC, PatC, AtC: result = 2
  of ConvC, CastC:
    result = 0                                # the first child is the type
    skipFirst = true
  of AddC, SubC, MulC, NegC, ShlC, ShrC, BitandC, BitorC, BitxorC, BitnotC:
    result = 1                                # ditto: `(bitand (u 64) x 255u)`
    skipFirst = true
  of SufC:
    return 0
  else: result = 1
  var it = n
  var first = true
  it.loopInto:
    if first and skipFirst: first = false
    else: result += condCost(it)
    skip it

# ── candidate discovery ──────────────────────────────────────────────────────

func subtreeSpan*(orig: ptr TokenBuf; n: Cursor): int =
  let a = cursorToPosition(orig[], n)
  var e = n
  skip e
  cursorToPosition(orig[], e) - a

proc considerCond(c: var Unswitcher; cond: Cursor; assigned: HashSet[SymId];
                  opaque: bool; conds: var seq[int]) =
  ## Record `cond` (an `elif`'s or an `ite`'s) when it is pure and invariant.
  if cond.kind == TagLit and cond.exprKind in {TrueC, FalseC}: return
  # Purity and invariance are asked of the canonical condition — the one with
  # the loop's own temps substituted away — because that is the expression that
  # will be evaluated before the loop.
  var canon = canonAt(c, cond)
  var syms: seq[SymId] = @[]
  if pureCond(cursorAt(canon, 0), syms) and syms.len > 0:
    var ok = true
    for s in syms:
      if s in assigned: ok = false
      elif opaque and writableByOpaque(c, s): ok = false
    if ok:
      conds.add cursorToPosition(c.orig[], cond)

proc invariantConds(c: var Unswitcher; n: Cursor;
                    assigned: HashSet[SymId]; opaque: bool;
                    conds: var seq[int]) =
  ## Every elif/ite condition under `n` (not descending into nested loops) that
  ## is pure and invariant w.r.t. the enclosing loop, as orig positions.
  if n.kind != TagLit: return
  if n.stmtKind in {WhileS, LoopS}: return     # inner loop: its own candidate
  if n.stmtKind == IteS:
    considerCond(c, child0(n), assigned, opaque, conds)
  elif n.stmtKind == IfS:
    var it = n
    it.loopInto:
      if it.substructureKind == ElifU:
        considerCond(c, child0(it), assigned, opaque, conds)
        # a nested if inside this elif's body is caught by the recursion below
      skip it
  var it = n
  it.loopInto:
    invariantConds(c, it, assigned, opaque, conds)
    skip it

proc loopConds(c: var Unswitcher; loop: Cursor; opaque: var bool): seq[int] =
  ## The positions of every invariant condition `loop` tests. Leaves `c.defs`
  ## on `loop`, which `canonCond` needs. `opaque` is `scanEffects`' verdict.
  result = @[]
  var assigned = initHashSet[SymId]()
  opaque = false
  scanEffects(loop, assigned, opaque)
  collectLoopDefs(c, loop, opaque)
  var body = loop
  body.into:
    if loop.stmtKind == WhileS and body.hasMore: skip body   # the loop condition
    while body.hasMore:
      invariantConds(c, body, assigned, opaque, result)
      skip body

proc distinctTests*(c: var Unswitcher; loop: Cursor): seq[int] =
  ## Every invariant condition of `loop`, once per canonical form, without
  ## judging whether hoisting it pays: that is the caller's question.
  result = @[]
  var canons: seq[TokenBuf] = @[]
  var opaque = false
  for pos in loopConds(c, loop, opaque):
    var canon = canonCond(c, pos)
    var known = false
    for i in 0 ..< canons.len:
      if sameTree(cursorAt(canons[i], 0), cursorAt(canon, 0)): known = true
    if not known:
      result.add pos
      canons.add ensureMove(canon)

proc scanWhiles(c: var Unswitcher; n: Cursor; cands: var seq[Candidate]) =
  ## Find every unswitchable loop (innermost matches first — a nested while is
  ## scanned by the generic recursion below and its ifs are invisible to the
  ## enclosing loop's `invariantConds`).
  if n.kind != TagLit: return
  if n.stmtKind in {WhileS, LoopS} and subtreeSpan(c.orig, n) <= MaxUnswitchSpan:
    var opaque = false
    let conds = loopConds(c, n, opaque)
    # Profitability. Two ways to qualify, and both are about what the loop pays
    # per iteration for the test itself:
    #  * tested at least twice — unswitching deletes every repeat (the SSO test
    #    runs four times per character in nifbuilder's `addSymbol`);
    #  * tested once but expensive — a load plus arithmetic plus the branch,
    #    which is what an inlined `s[i]` costs (`SingleTestMinCost`). A bare
    #    `(elif flag …)` costs 0 by `condCost` and is left alone: hoisting it
    #    would trade one `cmp` for a duplicated loop, and doing that
    #    indiscriminately tripled `addSymbol`'s loop count when the pass was
    #    first written.
    # Conditions are grouped by their canonical form, so two tests reading two
    # different inlined copies of the same accessor count as the same test.
    var canons: seq[TokenBuf] = @[]
    for pos in conds: canons.add canonCond(c, pos)
    var bestPos = -1
    var bestCount = 0
    var bestCost = 0
    for i in 0 ..< conds.len:
      let ci = cursorAt(canons[i], 0)
      var cnt = 1
      for j in i + 1 ..< conds.len:
        if sameTree(ci, cursorAt(canons[j], 0)): inc cnt
      let cost = condCost(ci)
      if (cnt >= 2 or cost >= SingleTestMinCost) and
         (cnt > bestCount or (cnt == bestCount and cost > bestCost)):
        bestCount = cnt
        bestCost = cost
        bestPos = conds[i]
    if bestPos >= 0:
      cands.add Candidate(whilePos: cursorToPosition(c.orig[], n),
                          condPos: bestPos, opaque: opaque)
  var it = n
  it.loopInto:
    scanWhiles(c, it, cands)
    skip it

# ── specialized duplication ──────────────────────────────────────────────────

proc collectDefs(n: Cursor; c: var Unswitcher; rename: var Table[SymId, string]) =
  ## Mint a fresh symbol name for every SymbolDef in the subtree (labels +
  ## locals of the second copy must not collide with the first); the name is
  ## interned by `addSymDef`/`addSymUse` at emission.
  var it = n
  case it.kind
  of SymbolDef:
    if not rename.hasKey(it.symId):
      inc c.counter
      rename[it.symId] = "`us." & $c.counter
  of TagLit:
    it.loopInto:
      collectDefs(it, c, rename)
      skip it
  else: discard

proc emitSpec(c: var Unswitcher; dest: var TokenBuf; n: Cursor; cond: Cursor;
              condTrue: bool; rename: Table[SymId, string])

proc emitSpecChildren(c: var Unswitcher; dest: var TokenBuf; n: Cursor;
                      cond: Cursor; condTrue: bool;
                      rename: Table[SymId, string]) =
  var it = n
  it.loopInto:
    emitSpec(c, dest, it, cond, condTrue, rename)
    skip it

proc emitSpec(c: var Unswitcher; dest: var TokenBuf; n: Cursor; cond: Cursor;
              condTrue: bool; rename: Table[SymId, string]) =
  ## Copy subtree `n`, renaming defs/uses per `rename` and folding every `if`
  ## one of whose elif conditions canonicalizes to `cond` to the `condTrue`
  ## branch shape.
  case n.kind
  of TagLit:
    if n.stmtKind == IteS:
      var cc = canonAt(c, child0(n))
      if sameTree(cursorAt(cc, 0), cond):
        # the known arm replaces the `ite`; a missing else-branch leaves nothing
        var it = n
        it.into:
          skip it                              # the condition
          if not condTrue: skip it             # the then-branch
          if condTrue or (it.hasMore and it.kind != DotToken):
            emitSpec(c, dest, it, cond, condTrue, rename)
          else:
            dest.openTag TagId(ord(StmtsTagId))
            dest.closeTag()
          while it.hasMore: skip it
        return
    if n.stmtKind == IfS:
      # does any elif carry the hoisted condition?
      var matchIdx = -1
      block probeElifs:
        var idx = 0
        var it = n
        it.loopInto:
          if it.substructureKind == ElifU and matchIdx < 0:
            # `cond` is the canonical (substituted) hoisted condition, so every
            # elif is canonicalized too before the comparison: the copies of an
            # inlined accessor each test their own temp, and only the canonical
            # form makes those the same test.
            var cc = canonAt(c, child0(it))
            if sameTree(cursorAt(cc, 0), cond): matchIdx = idx
          inc idx
          skip it
      if matchIdx < 0:
        let li = rawLineInfo(n)
        dest.openTag n.cursorTagId
        if li.isValid: dest.appendLineInfo li
        emitSpecChildren(c, dest, n, cond, condTrue, rename)
        dest.closeTag()
        return
      # rebuild the if with the matched elif resolved
      if condTrue:
        # earlier elifs keep guarding; the matched elif becomes the final else;
        # everything after it is unreachable. With no earlier elif the branch
        # body splices directly.
        var branchBody = createTokenBuf(32, dest.pool, dest.tags)
        block takeBody:
          var idx = 0
          var it = n
          it.loopInto:
            if idx == matchIdx:
              var b = it
              b.into:
                if b.hasMore: skip b           # the condition
                while b.hasMore:
                  emitSpec(c, branchBody, b, cond, condTrue, rename)
                  skip b
            inc idx
            skip it
        if matchIdx == 0:
          # the whole if reduces to the branch body (already one (stmts …)
          # per elif shape; several children still splice legally)
          dest.addBufferSamePool branchBody
        else:
          dest.openTag n.cursorTagId
          var idx = 0
          var it = n
          it.loopInto:
            if idx < matchIdx and it.substructureKind == ElifU:
              emitSpec(c, dest, it, cond, condTrue, rename)
            inc idx
            skip it
          dest.openTag TagId(ord(ElseTagId))
          dest.addBufferSamePool branchBody
          dest.closeTag()
          dest.closeTag()
      else:
        # drop the matched elif; keep everything else in order
        var kept = 0
        var emitted = createTokenBuf(64, dest.pool, dest.tags)
        block keepOthers:
          var idx = 0
          var it = n
          it.loopInto:
            if idx != matchIdx:
              if it.substructureKind == ElifU: inc kept
              emitSpec(c, emitted, it, cond, condTrue, rename)
            inc idx
            skip it
        if kept > 0:
          let li = rawLineInfo(n)
          dest.openTag n.cursorTagId
          if li.isValid: dest.appendLineInfo li
          dest.addBufferSamePool emitted
          dest.closeTag()
        else:
          # no guards left: splice the else bodies (if an else exists)
          var it = n
          it.loopInto:
            if it.substructureKind == ElseU:
              var b = it
              b.into:
                while b.hasMore:
                  emitSpec(c, dest, b, cond, condTrue, rename)
                  skip b
            skip it
      return
    let li = rawLineInfo(n)
    dest.openTag n.cursorTagId
    if li.isValid: dest.appendLineInfo li
    if n.exprKind == DotC or n.substructureKind == KvU:
      # a field shares its symbol with a local of the same name, not its
      # identity: only the object of a `dot` and the value of a `kv` are
      # renamed; the selector, depth and key stay
      let isSel = n.exprKind == DotC
      var it = n
      var idx = 0
      it.loopInto:
        if (idx == 0) == isSel: emitSpec(c, dest, it, cond, condTrue, rename)
        else: dest.addSubtree it
        inc idx
        skip it
    else:
      emitSpecChildren(c, dest, n, cond, condTrue, rename)
    dest.closeTag()
  of Symbol:
    if rename.hasKey(n.symId): dest.addSymUse rename.getOrDefault(n.symId)
    else: dest.addSubtree n
  of SymbolDef:
    if rename.hasKey(n.symId): dest.addSymDef rename.getOrDefault(n.symId)
    else: dest.addSubtree n
  else:
    dest.addSubtree n                          # any literal/dot leaf

proc countReads(n: Cursor; reads: var CountTable[SymId]) =
  ## Every mention of a symbol other than its declaration and the target of a
  ## plain assignment. Taking its address counts.
  if n.kind == Symbol:
    reads.inc n.symId
  elif n.kind == TagLit:
    var it = n.childCursor
    if n.stmtKind == AsgnS and it.kind == Symbol: skip it
    while it.hasMore:
      countReads(it, reads)
      skip it

proc collectLocals(n: Cursor; locals: var HashSet[SymId]) =
  if n.kind == TagLit:
    if n.stmtKind == VarS: locals.incl n.childCursor.symId
    var it = n.childCursor
    while it.hasMore:
      collectLocals(it, locals)
      skip it

proc isDeadStore(n: Cursor; dead: HashSet[SymId]): bool =
  ## A declaration of, or an assignment to, a local nobody reads, whose value
  ## can be dropped along with it.
  result = false
  if n.stmtKind in {VarS, AsgnS}:
    var it = n.childCursor
    if it.kind in {Symbol, SymbolDef} and it.symId in dead:
      skip it
      if n.stmtKind == VarS:
        skip it                                # pragmas
        skip it                                # type
      var syms: seq[SymId] = @[]
      result = it.kind == DotToken or pureCond(it, syms)

proc keepImpureStores(n: Cursor; dead: var HashSet[SymId]) =
  ## Remove from `dead` every local with a store that `isDeadStore` rejects.
  if n.kind == TagLit:
    if n.stmtKind in {VarS, AsgnS}:
      let target = n.childCursor
      if target.kind in {Symbol, SymbolDef} and target.symId in dead and
         not isDeadStore(n, dead):
        dead.excl target.symId
    var it = n.childCursor
    while it.hasMore:
      keepImpureStores(it, dead)
      skip it

proc copyLive(dest: var TokenBuf; n: Cursor; dead: HashSet[SymId]; dropped: var bool) =
  if n.kind != TagLit:
    dest.addSubtree n
  elif isDeadStore(n, dead):
    dest.openTag TagId(ord(StmtsTagId))
    dest.closeTag()
    dropped = true
  else:
    let li = rawLineInfo(n)
    dest.openTag n.cursorTagId
    if li.isValid: dest.appendLineInfo li
    var it = n.childCursor
    while it.hasMore:
      copyLive(dest, it, dead, dropped)
      skip it
    dest.closeTag()

proc dropDeadTemps(loop: var TokenBuf) =
  ## Specializing a loop leaves the temps its test was computed from without a
  ## reader. They are locals of the loop body, so nothing after it reads them
  ## either. A temp is kept as a whole when one of its stores must stay.
  var progress = true
  while progress:
    progress = false
    var reads = initCountTable[SymId]()
    var locals = initHashSet[SymId]()
    var dead = initHashSet[SymId]()
    let root = cursorAt(loop, 0)
    countReads(root, reads)
    collectLocals(root, locals)
    for s in locals:
      if reads.getOrDefault(s) == 0: dead.incl s
    keepImpureStores(root, dead)
    if dead.len > 0:
      var live = createTokenBuf(loop.len, loop.pool, loop.tags)
      copyLive(live, root, dead, progress)
      loop = ensureMove(live)

proc splitGuardedLoop*(c: var Unswitcher; guard, loop: Cursor; condPos: int): TokenBuf =
  ## `(ite GUARD (stmts LOOP) .)` split on the invariant condition at `condPos`:
  ##
  ##   (ite COND (stmts (ite GUARD (stmts LOOP1) .)) (stmts (ite GUARD (stmts LOOP2) .)))
  ##
  ## Each copy sits under its own entry guard, so it is a canonical guarded
  ## loop again. That moves COND in front of GUARD, which is fine as COND is
  ## pure and cannot trap.
  ##
  ## `condPos` is from `distinctTests(c, loop)`, which must be the last thing
  ## `c` was asked: it left `c.defs` on this loop.
  var canon = canonCond(c, condPos)
  let cond = cursorAt(canon, 0)
  result = createTokenBuf(256, c.orig[].pool, c.orig[].tags)
  result.openTag TagId(ord(IteTagId))
  result.addSubtree cond
  for condTrue in [true, false]:
    var rename = initTable[SymId, string]()
    if not condTrue: collectDefs(loop, c, rename)
    var copy = createTokenBuf(256, c.orig[].pool, c.orig[].tags)
    emitSpec(c, copy, loop, cond, condTrue, rename)
    dropDeadTemps(copy)
    result.openTag TagId(ord(StmtsTagId))
    result.openTag TagId(ord(IteTagId))
    result.addSubtree child0(guard)
    result.openTag TagId(ord(StmtsTagId))
    result.addBufferSamePool copy
    result.closeTag()
    result.addDotToken()
    result.closeTag()
    result.closeTag()
  result.closeTag()

proc applyCandidate(c: var Unswitcher; cand: Candidate): TokenBuf =
  let whileCur = cursorAt(c.orig[], cand.whilePos)
  # The hoisted test is the canonical condition: the loop's own temps do not
  # exist in front of the loop, so what is emitted there is the expression they
  # were computed from. `collectLoopDefs` re-establishes this loop's def map —
  # `scanWhiles` left `c.defs` on whatever loop it looked at last.
  collectLoopDefs(c, whileCur, cand.opaque)
  var canon = canonCond(c, cand.condPos)
  let cond = cursorAt(canon, 0)
  var repl = createTokenBuf(256, c.orig[].pool, c.orig[].tags)
  # A `(loop)` is the new form, and so is the `ite` that dispatches its copies.
  let asIte = whileCur.stmtKind == LoopS
  repl.openTag TagId(ord(if asIte: IteTagId else: IfTagId))
  block trueArm:
    if not asIte: repl.openTag TagId(ord(ElifTagId))
    repl.addSubtree cond
    repl.openTag TagId(ord(StmtsTagId))
    let empty = initTable[SymId, string]()
    emitSpec(c, repl, whileCur, cond, condTrue = true, empty)
    repl.closeTag()
    if not asIte: repl.closeTag()
  block falseArm:
    if not asIte: repl.openTag TagId(ord(ElseTagId))
    repl.openTag TagId(ord(StmtsTagId))
    var rename = initTable[SymId, string]()
    collectDefs(whileCur, c, rename)
    emitSpec(c, repl, whileCur, cond, condTrue = false, rename)
    repl.closeTag()
    if not asIte: repl.closeTag()
  repl.closeTag()
  var ps = initPatchset(c.orig)
  ps.addSubst(cand.whilePos, cursorAt(repl, 0))
  result = ps.apply()

# ── public entry ─────────────────────────────────────────────────────────────

proc runUnswitch*(buf: var TokenBuf; minted: var int): int {.discardable.} =
  ## Fixpoint: unswitch one loop per round (the innermost candidate), rebuild,
  ## rescan. Returns the number of loops unswitched. `minted` is the body's
  ## `` `us `` counter, kept across pipeline rounds.
  result = 0
  var rounds = 0
  while rounds < MaxRounds:
    inc rounds
    var c = Unswitcher(orig: addr buf, counter: minted,
                    procAddrTaken: initHashSet[SymId]())
    block:
      let root = beginRead(buf)
      collectAddrTaken(root, c.procAddrTaken)
    var cands: seq[Candidate] = @[]
    block:
      let root = beginRead(buf)
      scanWhiles(c, root, cands)
    if cands.len == 0:
      break
    var newBuf = applyCandidate(c, cands[0])
    minted = c.counter
    buf = ensureMove(newBuf)
    inc result

proc runUnswitch*(buf: var TokenBuf): int {.discardable.} =
  var minted = 0
  result = runUnswitch(buf, minted)

# ── self-tests ───────────────────────────────────────────────────────────────

when isMainModule:
  import std / strutils

  proc parse(src: string): TokenBuf =
    parseFromBuffer(src, "M", 100, sharedTags = createLengTagPool())

  proc unswitched(src: string): string =
    var b = parse(src)
    discard runUnswitch(b)
    toString(b)

  proc canon(src: string): string =
    var b = parse(src)
    toString(b)

  block invariant_if_hoisted:
    # `flag.0.M` is never assigned in the loop and tested twice: the if must be
    # hoisted and the test must appear exactly once afterwards (both copies fold
    # every matching inner if away).
    let got = unswitched(
      "(stmts (while (lt i.0.M n.0.M) (stmts " &
      "(if (elif flag.0.M (stmts (asgn a.0.M 1))) (else (stmts (asgn a.0.M 2)))) " &
      "(if (elif flag.0.M (stmts (asgn b.0.M 1))) (else (stmts (asgn b.0.M 2)))) " &
      "(asgn i.0.M (add (i 64) i.0.M 1)))))")
    doAssert got.count("flag.0.M") == 1, got
    doAssert got.count("(while") == 2, got

  block single_occurrence_left_alone:
    # invariant but tested only once: doubling the loop deletes no repeated
    # test, so the profitability gate declines
    let src =
      "(stmts (while (lt i.0.M n.0.M) (stmts " &
      "(if (elif flag.0.M (stmts (asgn a.0.M 1))) (else (stmts (asgn a.0.M 2)))) " &
      "(asgn i.0.M (add (i 64) i.0.M 1)))))"
    doAssert unswitched(src) == canon(src)

  block variant_condition_left_alone:
    # the condition's symbol is assigned inside the loop
    let src =
      "(stmts (while (lt i.0.M n.0.M) (stmts " &
      "(if (elif flag.0.M (stmts (asgn flag.0.M (false))))) " &
      "(asgn i.0.M (add (i 64) i.0.M 1)))))"
    doAssert unswitched(src) == canon(src)

  block call_in_loop_blocks_addr_taken_sym:
    # `flag` is address-taken in the proc and the loop contains a call: the
    # callee could rewrite it through the captured pointer.
    let src =
      "(stmts (var :p.0.M . (ptr (bool)) (haddr flag.0.M)) " &
      "(while (lt i.0.M n.0.M) (stmts " &
      "(if (elif flag.0.M (stmts (asgn a.0.M 1))) (else (stmts (asgn a.0.M 2)))) " &
      "(if (elif flag.0.M (stmts (asgn b.0.M 1))) (else (stmts (asgn b.0.M 2)))) " &
      "(call f.0.M) " &
      "(asgn i.0.M (add (i 64) i.0.M 1)))))"
    doAssert unswitched(src) == canon(src)

  block call_in_loop_ok_for_plain_local:
    # same loop, but the condition symbol is a local (single-dot name) whose
    # address is never taken: a call cannot touch it, so the unswitch is legal.
    let got = unswitched(
      "(stmts (while (lt i.0 n.0) (stmts " &
      "(if (elif flag.0 (stmts (asgn a.0 1))) (else (stmts (asgn a.0 2)))) " &
      "(if (elif flag.0 (stmts (asgn b.0 1))) (else (stmts (asgn b.0 2)))) " &
      "(call f.0.M) " &
      "(asgn i.0 (add (i 64) i.0 1)))))")
    doAssert got.count("flag.0 ") + got.count("flag.0\n") >= 1
    doAssert got.count("(while") == 2, got

  block call_in_loop_blocks_global_cond:
    # a global condition symbol (module-suffixed name) with a call in the loop:
    # the callee may assign the global directly, so decline.
    let src =
      "(stmts (while (lt i.0.M n.0.M) (stmts " &
      "(if (elif flag.0.M (stmts (asgn a.0.M 1))) (else (stmts (asgn a.0.M 2)))) " &
      "(if (elif flag.0.M (stmts (asgn b.0.M 1))) (else (stmts (asgn b.0.M 2)))) " &
      "(call f.0.M) " &
      "(asgn i.0.M (add (i 64) i.0.M 1)))))"
    doAssert unswitched(src) == canon(src)

  block duplicate_defs_renamed:
    # a local declared inside the loop must not collide between the two copies
    let got = unswitched(
      "(stmts (while (lt i.0.M n.0.M) (stmts " &
      "(var :t.1.M . (i 64) 0) " &
      "(if (elif flag.0.M (stmts (asgn t.1.M 1))) (else (stmts (asgn t.1.M 2)))) " &
      "(if (elif flag.0.M (stmts (asgn u.1.M 1))) (else (stmts (asgn u.1.M 2)))) " &
      "(asgn i.0.M (add (i 64) i.0.M t.1.M)))))")
    doAssert got.count(":t.1.M") == 1, got
    doAssert "`us" in got, got

  block loop_local_condition_left_alone:
    # the condition reads a symbol declared inside the loop (per-iteration
    # existence): never invariant, even though nothing `asgn`s it
    let src =
      "(stmts (while (lt i.0 n.0) (stmts " &
      "(var :t.1 . (i 64) (add (i 64) i.0 1)) " &
      "(if (elif (le t.1 14) (stmts (asgn a.0 1))) (else (stmts (asgn a.0 2)))) " &
      "(if (elif (le t.1 14) (stmts (asgn b.0 1))) (else (stmts (asgn b.0 2)))) " &
      "(asgn i.0 (add (i 64) i.0 1)))))"
    doAssert unswitched(src) == canon(src)

  block repeated_condition_deduped:
    # the same test twice in the body: unswitching once removes both
    let got = unswitched(
      "(stmts (while (lt i.0.M n.0.M) (stmts " &
      "(if (elif (le k.0.M 14) (stmts (asgn a.0.M 1))) (else (stmts (asgn a.0.M 2)))) " &
      "(if (elif (le k.0.M 14) (stmts (asgn b.0.M 1))) (else (stmts (asgn b.0.M 2)))) " &
      "(asgn i.0.M (add (i 64) i.0.M 1)))))")
    doAssert got.count("(le k.0.M 14)") == 1, got

  block chased_temp_hoisted:
    # The motivating shape, as `nimony c`/`n` actually produce it: the test does
    # not read an outer symbol, it reads a temp the loop computes from one —
    # an inlined `s[i]`'s "is this string short?" test. Tested once, but a load
    # plus a mask plus a compare, so the cost rule qualifies it.
    let got = unswitched(
      "(stmts (while (lt i.0 n.0) (stmts " &
      "(var :bytes.1 . (u 64) (dot b.0.M bytes.0.M 0)) " &
      "(var :x.1 . (i 64) (conv (i 64) (bitand (u 64) bytes.1 255u))) " &
      "(if (elif (lt 14 x.1) (stmts (asgn a.0 1))) (else (stmts (asgn a.0 2)))) " &
      "(asgn i.0 (add (i 64) i.0 1)))))")
    doAssert got.count("(while") == 2, got
    doAssert got.count("(elif") == 1, got      # the hoisted one; both ifs folded
    doAssert "(dot b.0.M" in got, got          # hoisted in terms of `b`, not `x.1`

  block chased_temp_hoisted_loop_form:
    # The same shape in the rotated `(loop BODY (continue COND))` form, whose
    # first child is the body, not a condition: the temps are defined there.
    let got = unswitched(
      "(stmts (loop (stmts " &
      "(var :bytes.1 . (u 64) (dot b.0.M bytes.0.M 0)) " &
      "(var :x.1 . (i 64) (conv (i 64) (bitand (u 64) bytes.1 255u))) " &
      "(ite (lt 14 x.1) (stmts (asgn a.0 1)) (stmts (asgn a.0 2))) " &
      "(asgn i.0 (add (i 64) i.0 1))) (continue (lt i.0 n.0))))")
    doAssert got.count("(loop") == 2, got
    doAssert "(dot b.0.M" in got, got          # hoisted in terms of `b`, not `x.1`

  block chased_temps_dedup_across_copies:
    # two tests reading two different temps with the same defining expression:
    # the same test, and only the canonical form says so
    let got = unswitched(
      "(stmts (while (lt i.0 n.0) (stmts " &
      "(var :u.1 . (u 64) (dot b.0.M bytes.0.M 0)) " &
      "(if (elif (lt 14u u.1) (stmts (asgn a.0 1))) (else (stmts (asgn a.0 2)))) " &
      "(var :v.1 . (u 64) (dot b.0.M bytes.0.M 0)) " &
      "(if (elif (lt 14u v.1) (stmts (asgn c.0 1))) (else (stmts (asgn c.0 2)))) " &
      "(asgn i.0 (add (i 64) i.0 1)))))")
    doAssert got.count("(while") == 2, got
    doAssert got.count("(elif") == 1, got

  block conditional_def_not_chased:
    # `x.1` is written under an `if`: the value the test reads is not always
    # that expression, so the temp is not chased and the loop is left alone
    let src =
      "(stmts (while (lt i.0 n.0) (stmts " &
      "(var :x.1 . (i 64) 0) " &
      "(if (elif (lt 0 i.0) (stmts (asgn x.1 (conv (i 64) " &
      "(bitand (u 64) (dot b.0.M bytes.0.M 0) 255u)))))) " &
      "(if (elif (lt 14 x.1) (stmts (asgn a.0 1))) (else (stmts (asgn a.0 2)))) " &
      "(asgn i.0 (add (i 64) i.0 1)))))"
    doAssert unswitched(src) == canon(src)

  block jump_in_loop_blocks_chasing:
    # a `jmp` can skip the definition, so "textually before the test" stops
    # implying "ran before the test"
    let src =
      "(stmts (while (lt i.0 n.0) (stmts " &
      "(var :bytes.1 . (u 64) (dot b.0.M bytes.0.M 0)) " &
      "(jmp L.0) " &
      "(if (elif (lt 14u bytes.1) (stmts (asgn a.0 1))) (else (stmts (asgn a.0 2)))) " &
      "(lab :L.0) " &
      "(asgn i.0 (add (i 64) i.0 1)))))"
    doAssert unswitched(src) == canon(src)

  block chased_temp_of_variant_expression_left_alone:
    # the temp's defining expression reads the induction variable: hoisting it
    # would evaluate a different value than the loop sees
    let src =
      "(stmts (while (lt i.0 n.0) (stmts " &
      "(var :x.1 . (i 64) (add (i 64) i.0 1)) " &
      "(if (elif (lt 14 x.1) (stmts (asgn a.0 1))) (else (stmts (asgn a.0 2)))) " &
      "(asgn i.0 (add (i 64) i.0 1)))))"
    doAssert unswitched(src) == canon(src)

  block chased_temp_operand_reassigned_after_definition:
    let src =
      "(stmts (while (lt i.0 n.0) (stmts " &
      "(asgn b.0 (mul (i 64) a.0 3)) " &
      "(asgn a.0 (sub (i 64) y.0 x.0)) " &
      "(if (elif (lt b.0 50) (stmts (asgn r.0 1)))) " &
      "(asgn i.0 (add (i 64) i.0 1)))))"
    doAssert unswitched(src) == canon(src)

  echo "unswitch.nim: all self-tests passed"
