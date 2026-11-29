#       Nimony
# (c) Copyright 2024 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

## Infer `le` ("less or equal") properties for compile-time array index checking
## and also for "not nil" checking.

import std/[assertions, tables, hashes]
import xints

type
  VarId* = distinct int32  # convention: VarId(0) is always the constant 0!

func `==`*(a, b: VarId): bool {.borrow.}
func hash*(x: VarId): Hash {.borrow.}

type
  LeXplusC* = object    # semantics: a <= b + c
    a*, b*: VarId
    c*: xint

  JOp = enum jAdd, jMod, jDel
  JEntry = object
    op: JOp
    nils: bool          ## the entry is about `Facts.nils`
    idx: int            ## slot index (jMod/jDel)
    val: LeXplusC       ## previous value at `idx` (jMod) / removed value (jDel)

  Facts* = object
    x: seq[LeXplusC]
    nils: seq[LeXplusC]    ## nilability, apart from the integers: `isNotNil`/`isNil`
    journal: seq[JEntry]   ## append-only undo log; populated only when `journaling`
    journaling: bool       ## opt-in: enables O(writes) checkpoint/rollback

  RestorePoint* = object
    snapshot: seq[LeXplusC]

const
  InvalidVarId* = VarId(-1)
  NilVarId* = VarId(high(int32))
    ## `nil` as a comparison operand. A fact that mentions it is about
    ## nilability and is kept in `Facts.nils`, never among the integer facts:
    ## there a not-nil fact landing on a number (`x = 0'i32`) contradicted its
    ## range facts and "proved" every index.

# --- Journaled checkpoint / rollback (an undo log, not a whole-state copy) ---
#
# A `Tracker`-style journal (cf. `lengc/shoggoth/trackers.nim`): every mutation
# logs how to undo it, so saving/restoring across a branch is O(writes-since)
# instead of copying the whole fact set. This is what keeps a deeply-nested
# `if/elif` chain from costing O(depth * facts) memory.

proc enableJournaling*(f: var Facts) {.inline.} =
  f.journaling = true

proc checkpoint*(f: Facts): int {.inline.} =
  ## A token for `rollbackTo`. Cheap (just the log length).
  f.journal.len

proc snapshotFacts*(f: Facts): Facts =
  ## A plain (non-journaling) copy of the fact set — used only where two branch
  ## states must coexist (the `merge` at a real confluence), never per frame.
  Facts(x: f.x, nils: f.nils)

# --- Signed variables ---
#
# A fact `a <= b + c` relates two *differences*. Sums are out of its reach:
# `0 <= rank + axis` is no `a <= b + c` of two locations. The classic remedy
# (the octagon domain, UTVPI constraints) is to give every location `x` a twin
# `¬x` that stands for `-x`: the sum is then the difference `¬rank <= axis`.
# Every fact `a <= b + c` also states its *mirror* `¬b <= ¬a + c` (multiply
# by -1), so the closure walks both; only one of the two is stored
# (`canonical`), which keeps a fact and its mirror from being two facts to the
# join and the deduplication. `¬0` is `0`, and `¬¬x` is `x`.
#
# The twin is `x` with `NegBit` flipped. A location's id is a `SymId` (well
# below 2^30) or a derived id counting down from -2, so the flipped bit cannot
# collide with another location's.

const
  NegBit = 1'i32 shl 30

proc isNeg*(v: VarId): bool {.inline.} =
  ## Is `v` the twin `¬x` of a location `x`?
  let i = int32(v)
  if v == VarId(0) or v == InvalidVarId or v == NilVarId: false
  elif i >= 0'i32: (i and NegBit) != 0'i32
  else: (i and NegBit) == 0'i32

proc neg*(v: VarId): VarId {.inline.} =
  ## `-v`: the twin of a location, or the location of a twin.
  assert v != InvalidVarId and v != NilVarId
  result = if v == VarId(0): v else: VarId(int32(v) xor NegBit)

proc baseVar*(v: VarId): VarId {.inline.} =
  ## The location `v` is about: `x` for both `x` and `¬x`.
  result = if isNeg(v): neg(v) else: v

proc mirror*(f: LeXplusC): LeXplusC {.inline.} =
  ## `a <= b + c` read with every side negated: `¬b <= ¬a + c`.
  LeXplusC(a: neg(f.b), b: neg(f.a), c: f.c)

proc hasNeg*(f: LeXplusC): bool {.inline.} = isNeg(f.a) or isNeg(f.b)

proc canonical*(f: LeXplusC): LeXplusC =
  ## The one of `f` and its mirror that is stored: the one with fewer twins in
  ## it, so `¬x <= ¬y + c` is kept as `y <= x + c` and a plain fact as itself.
  ## A tie (`¬x <= y + c` against `¬y <= x + c`) goes to the smaller ids.
  result = f
  if f.a != NilVarId and f.b != NilVarId and f.a != InvalidVarId and
      f.b != InvalidVarId and hasNeg(f):
    let m = mirror(f)
    let nf = ord(isNeg(f.a)) + ord(isNeg(f.b))
    let nm = ord(isNeg(m.a)) + ord(isNeg(m.b))
    if nm < nf or (nm == nf and (int32(m.a) < int32(f.a) or
        (m.a == f.a and int32(m.b) < int32(f.b)))):
      result = m

proc isValid*(x: LeXplusC): bool {.inline.} =
  result = x.a != InvalidVarId and x.b != InvalidVarId and not isNaN(x.c)

proc len*(f: Facts): int {.inline.} = f.x.len
proc `[]`*(f: Facts; i: int): lent LeXplusC {.inline.} = f.x[i]

proc `$`*(v: VarId): string =
  result = if v == VarId(0): "0"
           elif isNeg(v): "-v" & $int(neg(v))
           else: "v" & $int(v)

proc `$`*(f: LeXplusC): string =
  let a = $f.a
  let b = $f.b
  result = a & " <= " & b & " + " & $f.c

proc shrink*(f: var Facts; newLen: int) {.inline.} =
  f.x.shrink newLen

proc jAppend(f: var Facts; v: LeXplusC; nils = false) {.inline.} =
  if f.journaling: f.journal.add JEntry(op: jAdd, nils: nils)
  if nils: f.nils.add v
  else: f.x.add v

proc jSet(f: var Facts; i: int; v: LeXplusC) {.inline.} =
  if f.journaling: f.journal.add JEntry(op: jMod, idx: i, val: f.x[i])
  f.x[i] = v

proc swapRemove(s: var seq[LeXplusC]; i: int) =
  let last = s.len - 1
  if i != last:
    let lastVal = s[last]   # copy out before the in-place overwrite (borrow-clean)
    s[i] = lastVal
  s.setLen last

proc unremove(s: var seq[LeXplusC]; i: int; v: LeXplusC) =
  if i < s.len:
    let swapped = s[i] # copy out before growing `s` (borrow-clean)
    s.add swapped      # move the swapped-in element back to the end
    s[i] = v           # ... and restore the removed value
  else:
    s.add v            # idx had been the last slot; nothing was moved

proc jSwapRemove(f: var Facts; i: int; nils = false) =
  ## Order-independent removal (facts are a set): move the last element into
  ## the hole. Reversible from the logged `(idx, removed)` alone.
  let removed = if nils: f.nils[i] else: f.x[i]
  if f.journaling: f.journal.add JEntry(op: jDel, idx: i, val: removed, nils: nils)
  if nils: swapRemove(f.nils, i)
  else: swapRemove(f.x, i)

proc rollbackTo*(f: var Facts; cp: int) =
  ## Undo every mutation logged since `cp` (a `checkpoint`). O(writes-since).
  var i = f.journal.len - 1
  while i >= cp:
    let e = f.journal[i]
    case e.op
    of jAdd:
      if e.nils: f.nils.setLen(f.nils.len - 1)
      else: f.x.setLen(f.x.len - 1)
    of jMod: f.x[e.idx] = e.val
    of jDel:
      if e.nils: unremove(f.nils, e.idx, e.val)
      else: unremove(f.x, e.idx, e.val)
    dec i
  f.journal.setLen cp

proc removeFactAt*(f: var Facts; i: int) {.inline.} =
  ## Journaled, order-independent removal of slot `i` (the element swapped into
  ## `i` must be re-examined by the caller).
  f.jSwapRemove i

proc clearJournaled*(f: var Facts) =
  ## Drop all facts except the `v0 <= v0` anchor — "know nothing" — journaled,
  ## so it is undoable inside an enclosing branch.
  var i = 0
  while i < f.x.len:
    if f.x[i].a == VarId(0) and f.x[i].b == VarId(0):
      inc i
    else:
      f.jSwapRemove(i)          # element swapped into `i` still needs checking

proc isNotNil*(a: VarId): LeXplusC =
  LeXplusC(a: NilVarId, b: a, c: createXint(-1'i64)) # nil < a

proc isNil*(a: VarId): LeXplusC =
  LeXplusC(a: a, b: NilVarId, c: createXint(0'i64)) # a <= nil

proc nilFact(v: LeXplusC): LeXplusC =
  ## `v`, a comparison with `nil`, as `isNotNil`/`isNil`, or invalid when it
  ## says neither.
  result = LeXplusC(a: InvalidVarId, b: InvalidVarId, c: createXint(0'i64))
  if v.a == NilVarId and v.b notin [NilVarId, VarId(0)] and v.c < createXint(0'i64):
    result = isNotNil(v.b)
  elif v.b == NilVarId and v.a notin [NilVarId, VarId(0)] and v.c == createXint(0'i64):
    result = isNil(v.a)

proc nilFactAt(f: Facts; v: LeXplusC): int =
  result = f.nils.len - 1
  while result >= 0 and not (f.nils[result].a == v.a and f.nils[result].b == v.b):
    dec result

proc add*(f: var Facts; elem: LeXplusC) =
  if elem.a != NilVarId and elem.b != NilVarId:
    f.jAppend canonical(elem)
  else:
    let n = nilFact(elem)
    if n.isValid and nilFactAt(f, n) < 0: f.jAppend(n, nils = true)

proc dropNilFact*(f: var Facts; v: LeXplusC) =
  let i = nilFactAt(f, v)
  if i >= 0: f.jSwapRemove(i, nils = true)

iterator nilFacts*(f: Facts): LeXplusC =
  for n in f.nils: yield n

proc setNilsTo*(f: var Facts; target: Facts) =
  ## Journaled `f.nils := target.nils`.
  var i = 0
  while i < f.nils.len:
    if nilFactAt(target, f.nils[i]) < 0: f.jSwapRemove(i, nils = true)
    else: inc i
  for n in target.nils: f.add n

proc save*(f: Facts): RestorePoint = RestorePoint(snapshot: f.x)

proc restore*(f: var Facts; r: RestorePoint) =
  f.x = r.snapshot

proc addLeFact*(f: var Facts; a, b: VarId; c: xint = createXint(0'i64)) =
  # add to the knowledge base that `a <= b + c`.
  f.jAppend canonical(LeXplusC(a: a, b: b, c: c))

proc query*(a, b: VarId; c: xint = createXint(0'i64)): LeXplusC =
  result = LeXplusC(a: a, b: b, c: c)

proc createFacts*(): Facts =
  result = Facts()
  # VarId(0) is always mapped to zero so we know that `v0 <= v0 + 0`:
  result.x.add LeXplusC(a: VarId(0), b: VarId(0), c: createXint(0'i64))

proc geXplusC*(f: LeXplusC): LeXplusC =
  # a >= b + c  --> b + c <= a  --> b <= a - c
  result = LeXplusC(a: f.b, b: f.a, c: -f.c)

proc ltXplusC*(f: LeXplusC): LeXplusC =
  # a < b + c  --> a <= b + c - 1
  result = LeXplusC(a: f.a, b: f.b, c: f.c - createXint(1'i64))

proc negateFact*(f: var LeXplusC) =
  # not (a <= b + c)
  # -->
  # a > b + c
  # a >= b + c + 1
  # a - c - 1 >= b
  # b <= a - c - 1
  f.c = -f.c - createXint(1'i64)
  swap f.a, f.b

proc negateFacts*(f: var Facts; start: int) =
  for i in start ..< f.x.len:
    var v = f.x[i]
    negateFact(v)
    f.jSet i, v

proc variableChangedByDiff*(f: var Facts; x: VarId; diff: xint) =
  ## After `x += diff` (a known constant) every bound on `x` shifts by it:
  ## `x <= b + c` becomes `x <= b + c + diff`, `a <= x + c` becomes
  ## `a <= x + c - diff`, and the twin `¬x` moves by `-diff`. A shift that
  ## overflows `xint` (NaN) bounds nothing any more and the fact is dropped —
  ## as `variableMovedWithin` does for an unknown end — rather than stored
  ## invalid, where the next `join`/`implies` would assert on it. Seen with
  ## `result = by - ay; result = result - 1` after a guard: the subtraction
  ## leaves a vacuous `0 <= result + high(xint)`, and `high + 1` is NaN (#2535).
  let nx = neg(x)
  template shift(v: VarId): xint =
    (if v == x: diff elif v == nx: -diff else: zero())
  var i = 0
  while i < f.x.len:
    let v = f.x[i]
    if v.a == v.b or baseVar(v.a) != x and baseVar(v.b) != x:
      inc i  # x <= x + c <-> x+1 <= x+1 + c
    else:
      var w = v
      # `a + sa <= b + sb + c` for the new values is `a <= b + c + sa - sb`
      w.c = v.c + shift(v.a) - shift(v.b)
      if w.c.isNaN: f.jSwapRemove i
      else:
        f.jSet i, w
        inc i

proc variableMovedWithin*(f: var Facts; x: VarId; lo, hi: xint) =
  ## After `x += d` with `lo <= d <= hi` (either end may be unknown, NaN):
  ## an upper bound on `x` loosens by `hi`, a lower bound by `lo`, and a bound
  ## whose end is unknown is gone. The twin `¬x` moves by `-hi .. -lo`. So is
  ## one whose shifted constant overflows `xint` (NaN), as in
  ## `variableChangedByDiff` (#2672).
  let nx = neg(x)
  template most(v: VarId): xint =
    (if v == x: hi elif v == nx: -lo else: zero())
  template least(v: VarId): xint =
    (if v == x: lo elif v == nx: -hi else: zero())
  var i = 0
  while i < f.x.len:
    let v = f.x[i]
    if v.a == v.b or baseVar(v.a) != x and baseVar(v.b) != x:
      inc i
    else:
      var w = v
      w.c = v.c + most(v.a) - least(v.b)
      if w.c.isNaN: f.jSwapRemove i
      else:
        f.jSet i, w
        inc i

proc spreadNils*(f: var Facts; about = InvalidVarId)

proc invalidateFactsAbout*(f: var Facts; x: VarId) =
  spreadNils(f, x)  # what was known about `x`'s value stays true of its equals
  var i = 0
  while i < f.x.len:
    if baseVar(f.x[i].a) == x or baseVar(f.x[i].b) == x:
      f.jSwapRemove i        # order-independent; element swapped into i rechecked
    else:
      inc i
  i = 0
  while i < f.nils.len:
    if f.nils[i].a == x or f.nils[i].b == x: f.jSwapRemove(i, nils = true)
    else: inc i

proc simpleImplies(facts: Facts; v: LeXplusC): bool =
  let v = canonical(v)
  for f in facts.x:
    if f.a == v.a and f.b == v.b:
      # if we know that  a <= b + 3 we can infer that a <= b + 4
      if f.c <= v.c: return true
  return false

#[
  Inference rule: a <= b + c1,  b <= d + c2  -->  a <= d + (c1+c2)
  We need: is there a path from v.a to v.b with total weight <= v.c?
  Use Bellman-Ford for shortest path (handles negative weights).
]#

proc anyNeg(facts: Facts): bool =
  result = false
  for f in facts.x:
    if hasNeg(f): return true

proc boundsFrom*(facts: Facts; v: VarId; reverse = false;
                 mirrored = false): Table[VarId, xint] =
  ## For every `x` a chain of facts connects `v` to, the tightest `c` found
  ## with `v <= x + c` (with `reverse`: `x <= v + c`). Each entry is the weight
  ## of an actual chain, so it is implied even where the search stops before it
  ## converges — contradictory facts form a negative cycle.
  ##
  ## Every fact is walked as itself and as its mirror once a twin is in play:
  ## in a fact, at `v` or wherever `mirrored` says the caller is going. Without
  ## one the mirror edges only retrace the plain ones backwards.
  result = initTable[VarId, xint]()
  result[v] = createXint(0'i64)
  let both = mirrored or isNeg(v) or anyNeg(facts)
  let edges = if both: 2 else: 1
  let maxIter = max(facts.x.len * edges, 1) * 2  # enough for longest path
  for _ in 0 ..< maxIter:
    var changed = false
    for f0 in facts.x:
      for e in 0 ..< edges:
        let f = if e == 0: f0 else: mirror(f0)
        let src = if reverse: f.b else: f.a
        let dst = if reverse: f.a else: f.b
        if src in result:
          let newDist = result.getOrDefault(src) + f.c
          # A sum past `xint`'s range bounds nothing. Recording it anyway would
          # be worse than useless: NaN compares false against everything, so a
          # real, tighter chain found later could never replace it — and which
          # chain is found first depends on the order of the facts.
          if newDist.isNaN: continue
          if dst notin result or newDist < result.getOrDefault(dst):
            result[dst] = newDist
            changed = true
    if not changed: break

proc complexImplies(facts: Facts; v: LeXplusC): bool =
  let dist = boundsFrom(facts, v.a, mirrored = hasNeg(v))
  result = v.b in dist and dist.getOrDefault(v.b) <= v.c

proc intImplies(facts: Facts; v: LeXplusC): bool =
  simpleImplies(facts, v) or complexImplies(facts, v)

proc nilLoc(n: LeXplusC): VarId = (if n.a == NilVarId: n.b else: n.a)
proc nilOn(n: LeXplusC; y: VarId): LeXplusC = (if n.a == NilVarId: isNotNil(y) else: isNil(y))

proc equated(f: Facts; x: VarId): seq[VarId] =
  ## The locations the integer facts prove equal to `x`.
  result = @[]
  let up = boundsFrom(f, x)
  let down = boundsFrom(f, x, reverse = true)
  for y, c in up:
    if y notin [x, VarId(0)] and c <= createXint(0'i64) and y in down and
        down.getOrDefault(y) <= createXint(0'i64):
      result.add y

proc spreadNils*(f: var Facts; about = InvalidVarId) =
  ## Files each nil fact (about `about` only, if given) for every location the
  ## integer facts equate with its own: after `var q = p; if q == nil: return`
  ## that is `p`, which keeps it when `q` moves on. Integer facts are never
  ## derived from nil facts.
  var spread: seq[LeXplusC] = @[]
  for n in f.nils:
    if about == InvalidVarId or nilLoc(n) == about:
      for y in equated(f, nilLoc(n)): spread.add nilOn(n, y)
  for n in spread: f.add n

proc implies*(facts: Facts; v: LeXplusC): bool =
  assert v.isValid
  if v.a == NilVarId or v.b == NilVarId:
    # held for `v` itself or for a location the integer facts equate with it,
    # or read off its integer bounds (`b == true`)
    let n = nilFact(v)
    result = n.isValid and nilFactAt(facts, n) >= 0
    if n.isValid and not result:
      let x = nilLoc(n)
      let eq = equated(facts, x)
      for m in facts.nils:
        if (m.a == NilVarId) == (n.a == NilVarId) and nilLoc(m) in eq: result = true
      if not result:
        result = if n.a == NilVarId: intImplies(facts, query(VarId(0), x, createXint(-1'i64)))
                 else: intImplies(facts, query(x, VarId(0)))
  else:
    result = intImplies(facts, v)

proc chainsThrough*(f: Facts; x: VarId): seq[LeXplusC] =
  ## The one-step chains `a <= x + c1`, `x <= b + c2` give past `x`:
  ## `a <= b + (c1 + c2)`, for `a` and `b` other than `x`. A fact about the
  ## twin `¬x` is read as its mirror, which is about `x`.
  result = @[]
  var ins: seq[LeXplusC] = @[]
  var outs: seq[LeXplusC] = @[]
  let nx = neg(x)
  for v0 in f.x:
    let v = if v0.a == nx or v0.b == nx: mirror(v0) else: v0
    if v.a == nx or v.b == nx: discard "about `x` and `-x` at once"
    elif v.a == x and v.b != x: outs.add v
    elif v.b == x and v.a != x: ins.add v
  if ins.len * outs.len <= 64:
    for i in ins:
      for o in outs:
        let sum = i.c + o.c
        if i.a != o.b and not sum.isNaN:   # a sum past `xint`'s range bounds nothing
          result.add canonical(LeXplusC(a: i.a, b: o.b, c: sum))

proc projectOut*(f: var Facts; x: VarId) =
  ## Forget `x` but keep what it connected: `a <= x + c1` and `x <= b + c2`
  ## leave `a <= b + (c1 + c2)` behind. This is what an assignment to `x` must
  ## do — `0 <= i`, `i <= j`, then `i = j`, still knows `0 <= j`.
  let chained = chainsThrough(f, x)
  invalidateFactsAbout(f, x)
  for ch in chained:
    if not simpleImplies(f, ch): f.jAppend ch

proc consider(best: var Table[(VarId, VarId), xint]; a, b: VarId; c: xint) =
  let key = (a, b)
  # Keep the *weakest* bound seen for a given (a,b): a larger `c` in `a <= b + c`
  # is the weaker constraint, and a join can only assert what holds on every
  # predecessor.
  if key notin best or c > best.getOrDefault(key):
    best[key] = c

proc merge*(x: Facts; xstart: int; y: Facts; negate: bool): Facts =
  # At a join we know facts that hold in both branches. For `a <= b + c` a
  # branch that guarantees `a <= b + c1` and one that guarantees `a <= b + c2`
  # jointly guarantee only the *weaker* `a <= b + max(c1,c2)` (each branch's own,
  # tighter bound implies the weaker one, so it holds on both). Using min would
  # claim a bound tighter than one branch actually proves — unsound.
  # Deduplicate: at most one fact per (a,b).
  var best = initTable[(VarId, VarId), xint]()

  for i in 0 ..< xstart:
    for j in 0..<y.len:
      let ya = y[j]
      if x[i].a == ya.a and x[i].b == ya.b:
        consider(best, x[i].a, x[i].b, max(x[i].c, ya.c))

  if negate and x.len - xstart > 1:
    discard "negation of (a and b) would be (not a or not b) so we cannot model that"
  else:
    for i in xstart ..< x.len:
      for j in 0..<y.len:
        var ya = y[j]
        if negate:
          ya.negateFact()
          ya = canonical(ya)
        if x[i].a == ya.a and x[i].b == ya.b:
          consider(best, x[i].a, x[i].b, max(x[i].c, ya.c))

  result = Facts()
  for key, c in best:
    result.x.add LeXplusC(a: key[0], b: key[1], c: c)
  if not negate:
    var cx = x
    var cy = y
    spreadNils(cx)
    spreadNils(cy)
    for n in cx.nils:
      if nilFactAt(cy, n) >= 0: result.nils.add n

proc tightest(f: Facts): Table[(VarId, VarId), xint] =
  result = initTable[(VarId, VarId), xint]()
  for x in f.x:
    let key = (x.a, x.b)
    if key notin result or x.c < result.getOrDefault(key):
      result[key] = x.c

proc derivedBound(f: Facts; chains: var Table[VarId, Table[VarId, xint]];
                  a, b: VarId; mirrored: bool): xint =
  ## The tightest `c` a chain of `f` gives for `a <= b + c`, NaN if none does.
  ## `chains` caches `boundsFrom` per start: a join asks about the same `a`
  ## (the constant 0 above all) many times.
  if a notin chains: chains[a] = boundsFrom(f, a, mirrored = mirrored)
  let dist = chains.getOrDefault(a)
  result = if b in dist: dist.getOrDefault(b) else: createNaN()

proc join*(x, y: Facts): Facts =
  ## The facts that hold after a confluence of `x` and `y`: every bound one side
  ## states that the other implies, at the weaker of the two constants. Each
  ## side contributes its *tightest* bound per pair — a redundant weaker fact
  ## next to a tighter one must not weaken the result — and a bound only one
  ## side states outright survives when the other derives it through a chain,
  ## at the weaker of the stated and the derived constant: `r = 0` in one arm
  ## and `r = x` under `x <= 2` in the other still leave `r <= 2`.
  result = Facts()
  var cx = x
  var cy = y
  spreadNils(cx) # each side's nil facts as its integer equalities spread them
  spreadNils(cy)
  for n in cx.nils:
    if nilFactAt(cy, n) >= 0: result.nils.add n
  let bx = tightest(x)
  let by = tightest(y)
  # a twin on either side may be what a chain of the other one reaches
  let mirrored = anyNeg(x) or anyNeg(y)
  var chainsX = initTable[VarId, Table[VarId, xint]]()
  var chainsY = initTable[VarId, Table[VarId, xint]]()
  for key, c in bx:
    if key in by:
      result.x.add LeXplusC(a: key[0], b: key[1], c: max(c, by.getOrDefault(key)))
    else:
      let d = derivedBound(y, chainsY, key[0], key[1], mirrored)
      if not d.isNaN:
        result.x.add LeXplusC(a: key[0], b: key[1], c: max(c, d))
  for key, c in by:
    if key notin bx:
      let d = derivedBound(x, chainsX, key[0], key[1], mirrored)
      if not d.isNaN:
        result.x.add LeXplusC(a: key[0], b: key[1], c: max(c, d))

when isMainModule:
  import std/syncio
  proc main =
    let a = VarId(1)
    let b = VarId(2)
    let d = VarId(3)
    let z = VarId(4)

    let facts = Facts(x: @[
      LeXplusC(a: a, b: b, c: createXint 0'i64),  # a <= b + 0
      LeXplusC(a: b, b: d, c: createXint 13'i64), # b <= d + 13
      LeXplusC(a: d, b: z, c: createXint 34'i64)  # d <= z + 24
      ])

    echo facts.implies LeXplusC(a: a, b: z, c: createXint 443'i64) # a <= z + 443 ?

  main()

  proc betterTest() =
    let a = VarId(1)
    let b = VarId(2)
    let d = VarId(3)
    let b2 = VarId(4)
    let z = VarId(0)

    var f = createFacts()
    # a is zero:
    f.addLeFact(a, z) # a <= 0
    f.addLeFact(z, a) # 0 <= a

    f.addLeFact(b, a) # b <= a
    f.addLeFact b2, b
    # d <= b2 <= b <= a

    f.addLeFact(d, b2) # d <= b2

    echo f.implies LeXplusC(a: d, b: b) # d <= b?

    # a <= 4?
    echo f.implies LeXplusC(a: a, b: z, c: createXint 4'i64)

    let p = VarId(9)
    f.add isNotNil(p)
    echo f.implies isNotNil(p) # true
    echo f.implies isNil(p) # false

  betterTest()
