#
#
#       NIFC Loop Vectorizer (nifcore)
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this
#    distribution, for details about the copyright.
#

## Vectorizes canonical counted map-loops into 128-bit AdvSIMD `(instr …)`
## applications (the structured-assembler route: `doc/final_ir.md`, "Final IR as
## a structured assembler"). Target-gated: only the native AArch64 backend
## lowers the emitted rows, so `optdriver` runs this pass only for that target.
##
## ## What is matched
##
## The innermost-loop shape hexer + the earlier shoggoth passes produce for
## `for j in jj ..< n: a[base+j] = pure-lane-wise-expr`:
##
## * `(while (lt iv n) body)` — `iv` an `(i 64)` local, `n` invariant;
## * index locals `(var :I (i 64) iv | (add T inv iv) | (add T iv inv))`;
## * bounds guards `(if (elif (not (lt I len)) (stmts (call panic …))))` and
##   `(if (elif (not (le 0 I)) …))`;
## * pointer temps `(var :P (ptr (f W)) .)` bound once by
##   `(asgn P (addr|haddr (pat BASE I)))`, or declared with that initializer
##   directly; `BASE` an invariant lvalue path;
## * value locals `(var :E (f W) rhs)` with `rhs` a pure tree over
##   `(deref P)`, direct `(pat BASE I)` loads, invariant scalars and
##   literals with `add`/`sub`/`mul`; integer lanes (8 to 64 bits) have `add`
##   only, and with the 256-bit rows they are only copied;
## * exactly one store `(asgn (pat BASE I) src)` or `(asgn (deref P) src)`,
##   and/or accumulator updates
##   `(asgn S (add [T] S tree))` — S a scalar float local of the enclosing proc
##   (declared by a `(var …)` in this body, its address never taken, verified
##   by a whole-body scan) and `tree` a pure lane tree not mentioning S;
## * the increment `(asgn iv (add T iv 1))` as the final statement.
##
## Lane widths are unified from float literals, explicit arithmetic type nodes,
## loop-local pointer/value declarations, and — when `optdriver` supplies the
## module type context — typenav's resolved type for scalar and access leaves.
##
## ## What is emitted — loop versioning, no semantic assumptions
##
## ```
## vecok = false
## if iv + (VF-1) < n:            # at least one full vector iteration
##   if <every bounds guard, evaluated at its worst-case iteration>:
##     if <every load range disjoint from the store range, at runtime>:
##       vecok = true
## if vecok:
##   <pointer inits, broadcasts>
##   while iv + (VF-1) < n:  <vector body>;  iv += VF
## <the original loop, untouched>
## ```
##
## The scalar original serves as both the remainder loop and the fallback, so
## semantics — including which bounds check panics, and with what message —
## are preserved exactly: every index is `iv + const` with a unit step, so each
## guard is monotone in `iv` and its worst case sits at one end of the range;
## and an aliased store (`mmIkj(s, s, s)`-style calls) simply fails the
## disjointness test and runs the scalar loop.
##
## Emitted vector values have type `(f 128)`: an opaque SIMD-register bag of
## bits whose lane meaning lives in the opcode's trailing lane-bits literal —
## see `lib/intrinsics.nim`. `vfmla` accumulates in place (`tie: 0`), so it is
## only fused onto an iteration-fresh accumulator and spelled
## `(asgn acc (instr vfmla acc a b bits))`.
##
## An accumulator update gets an `(f 128)` partial-sum local per unroll slot,
## started at all-zero lanes; the scalar S is untouched by the vector loop and
## receives the lane sums once at its end, via `vaddv` (horizontal add):
## `S = S + vaddv(acc)`. This is the one deliberate semantic deviation of the
## pass: lane-splitting a float sum reorders its additions, so the rounding
## can differ from the scalar loop's left-to-right order. The remainder still
## runs the original loop, in the original order.

import std / [tables, sets, assertions]
import ".." / ".." / "lib" / nifcoreparse   # re-exports nifcore
import ".." / ".." / "lib" / nifcdecl        # stmtKind/exprKind, tag enums
import ".." / ".." / "models" / tags          # *TagId ordinals for synthesis
import ".." / nifmodules                      # MainModule (type context)
import ".." / typenav                         # getType — typed symbol widths
import patchsets
import unswitch                              # splitGuardedLoop, runUnswitch
import countedloops                           # detectGuardedLoop
import loopfacts                              # Facts, invariantValue/invariantLoc

include ".." / ".." / "lib" / compat2   # getOrQuit (host Nim)

type
  VecIndex = object
    sym: SymId              ## the index local
    invSym: SymId           ## SymId(0) → literal displacement
    invLit: int64           ## used when invSym == SymId(0); plain `iv` → 0
    invCur: Cursor          ## the `invSym` operand, for `invariantsHold`

  AccessKind = enum
    akPtrTemp               ## access through a bound pointer temp
    akDirectPat             ## direct `(pat BASE I)` access in a lane tree

  VecAccess = object
    kind: AccessKind
    ptrSym: SymId           ## akPtrTemp: the pointer temp
    baseCur: Cursor         ## the invariant BASE lvalue path
    idx: int                ## index into `indexes`
    patKey: int             ## akDirectPat: `toUniqueId` of the access node
    isInt: bool             ## the element is not a float (set for direct accesses
                            ## and the store)
    isAt: bool              ## indexed with `at` (an array lvalue), not `pat`

  GuardKind = enum
    gLtLen                  ## `(lt I len)` — worst case at the last iteration
    gLeZero                 ## `(le 0 I)` — worst case at the first iteration
    gHeadroom               ## an integer sum's lanes cannot overflow

  VecGuard = object
    kind: GuardKind
    idx: int                ## which index local the guard tests
    lenCur: Cursor          ## gLtLen: the invariant length expression

  ElemKind = enum
    ekFloat, ekInt

  VecValue = object
    sym: SymId              ## the scalar value local
    rhsCur: Cursor          ## its pure defining tree
    patKey: int             ## the load access's node key when it defines it
    isInt: bool             ## integer lanes

  VecReduction = object
    sym: SymId              ## the loop-carried scalar accumulator
    treeCur: Cursor         ## the pure lane tree added to it each iteration
    intSum: bool            ## integer sum over integer lanes
    widened: bool           ## intSum: lanes widen (`vpair8`/`vpadal16`)
    srcBits: int            ## intSum: the leaf's lane width
    accBits: int            ## intSum: the accumulator's scalar width
    afterStore: bool        ## the loop adds it after its store

  LoopPlan = object
    ivSym: SymId
    boundCur: Cursor        ## `n` — invariant symbol or int literal
    elemBits: int           ## 8/16/32/64; uniform across every access
    elemKind: ElemKind
    elemType: LengType      ## the element's scalar type kind
    hasStore: bool
    indexes: seq[VecIndex]
    accesses: seq[VecAccess]  ## bound pointer temps and direct (pat …) loads
    store: VecAccess
    storeSrc: Cursor
    storeValue: int         ## how many `values` precede the store
    guards: seq[VecGuard]
    values: seq[VecValue]
    reductions: seq[VecReduction]

  VecMode* = enum
    ## Which 128-bit target the emitted `(instr …)` rows are for. The rows are
    ## target-neutral and both modes currently emit exactly the same ones — the
    ## mode names the back end that will lower them, which is where the two will
    ## diverge (a wider AVX2 lane count has nothing to say to AdvSIMD).
    vecOff, vecNeon, vecSse,
    vecAvx2   ## 256-bit AVX2 + FMA3 rows (`fldry`, `vfmlay`, …), `--cpu:amd64 --cpuPreset:x86-64-v3`

  Context = object
    orig: ptr TokenBuf
    patchset: Patchset
    synth: seq[TokenBuf]
    tempCounter: int
    vecSuffix: string       ## suffix of the module-level intrinsic decls
    allowSub: bool          ## may a lane tree contain `sub`? False on the SSE
                            ## path: `vfsub` has no x86-64 lowering, because the
                            ## nifasm tag space is full and there was no id left
                            ## for `subpd`/`subps` (see `doc/instructions.md`).
                            ## A loop that needs one is left to the scalar code
                            ## rather than failing to compile.
    twoAddress: bool        ## the target's vector ISA is two-address (SSE):
                            ## an op writes one of its sources, and there is
                            ## no fused multiply-add. See `vecEval`.
    wide: bool              ## emit the 256-bit rows (`vecAvx2`)
    m: ptr MainModule       ## typenav context: this pass's scope is open,
                            ## the proc's params are in the enclosing one
    vectorized*: bool
    addrTaken: HashSet[SymId]  ## what `unswitch` must know about the whole body
    facts: Facts            ## the body's locals and escapes, for `invariantsHold`
    split: bool             ## may a loop be split on an invariant condition?
    minted: int             ## the body's `` `us `` counter

proc noteFloatBits(bits: var int; conflict: var bool; value: int) =
  ## Unify a declaration/literal-implied element width with `bits`.
  if value == 32 or value == 64:
    if bits == 0: bits = value
    elif bits != value: conflict = true

proc floatBitsOfType(t: Cursor): int =
  ## The lane width of a concrete `(f 32)` / `(f 64)` type node.
  result = 0
  if not cursorIsNil(t) and t.kind == TagLit and t.typeKind == FT:
    var b = t
    inc b
    if b.kind == IntLit:
      let v = int(intVal(b))
      if v == 32 or v == 64: result = v

proc scalarBitsOfType(t: Cursor; tk: var LengType): int =
  ## The width of a scalar `(f|i|u|c W)` type and its kind; 0 otherwise.
  result = 0
  var x = t
  if x.hasMore and x.kind == TagLit and x.typeKind in {FT, IT, UT, CT}:
    tk = x.typeKind
    var b = x
    inc b
    if b.kind == IntLit: result = int(intVal(b))

proc typedLeafBits(m: ptr MainModule; n: Cursor): int =
  ## Float width of a leaf/access expression via typenav: params, body locals
  ## registered by `tr`, globals and nominal aliases. A local typenav does not
  ## know (a loop-local, or an optimizer temp declared without a type) is
  ## typed `(err)`, which implies no width.
  result = floatBitsOfType(m[].getType(n))

proc createContext(orig: ptr TokenBuf; vecSuffix: string; m: ptr MainModule;
                   allowSub, twoAddress, wide: bool): Context =
  Context(orig: orig, patchset: initPatchset(orig), synth: @[],
          tempCounter: 0, vecSuffix: vecSuffix,
          allowSub: allowSub, twoAddress: twoAddress, wide: wide, m: m)

func vecTag(tag: string; wide: bool): string =
  ## The row name for `tag` at the chosen width: the 128-bit rows are the
  ## AdvSIMD-derived spellings (`fldrq`, `vfadd`, …); their 256-bit twins swap
  ## the `q` (quad) of the load/store for `y` (ymm) and suffix the rest.
  if not wide: tag
  elif tag == "fldrq": "fldry"
  elif tag == "fstrq": "fstry"
  else: tag & "y"

# ── small tree utilities ────────────────────────────────────────────────────

proc sameTree(a, b: Cursor): bool =
  ## Structural equality of two subtrees, ignoring line info. Recursive rather
  ## than a flat token walk: `inc` advances by a token's full width (line-info
  ## suffixes included) while `subtreeWidth` counts slots, so a flat walk
  ## overruns on real, line-info-carrying files.
  if a.kind != b.kind:
    result = false
  else:
    case a.kind
    of TagLit:
      if a.cursorTagId != b.cursorTagId:
        result = false
      else:
        var x = sub(a)
        var y = sub(b)
        result = true
        while result and x.hasMore and y.hasMore:
          result = sameTree(x, y)
          skip x
          skip y
        result = result and x.hasMore == y.hasMore
    of Symbol, SymbolDef:
      result = symId(a) == symId(b)
    of IntLit, UIntLit:
      result = intVal(a) == intVal(b)
    of FloatLit:
      result = floatVal(a) == floatVal(b)
    else:
      result = true

proc collectAssigned(n: Cursor; assigned: var HashSet[SymId]) =
  ## Every symbol the subtree writes: `asgn` targets and every `var`
  ## declaration. Anything in this set is not loop-invariant.
  if n.hasMore and n.kind == TagLit:
    if n.stmtKind == AsgnS:
      var lhs = n
      inc lhs
      if lhs.kind == Symbol: assigned.incl symId(lhs)
    elif n.stmtKind in {VarS, GvarS, TvarS, ConstS}:
      var d = n
      inc d
      if d.kind == SymbolDef: assigned.incl symId(d)
    var m = n
    m.loopInto:
      collectAssigned(m, assigned)
      skip m

# ── matching ────────────────────────────────────────────────────────────────

func skipOptType(c: var Cursor) =
  ## Comparisons/arithmetic may or may not carry a leading type child.
  if c.kind == TagLit and c.typeKind != NoType: skip c

proc sufFloatLit(n: Cursor): tuple[ok: bool; bits: int; inner: Cursor] =
  ## `(suf 0.0 "f32"/"f64")` → (true, 32/64, the literal); else ok=false.
  result = (false, 0, default(Cursor))
  if n.kind == TagLit and n.exprKind == SufC:
    var c = sub(n)
    if c.hasMore and c.kind == FloatLit:
      let inner = c
      skip c
      if c.hasMore and c.kind == StrLit:
        let suf = strVal(c)
        skip c
        if not c.hasMore and suf in ["f32", "f64"]:
          result = (true, (if suf == "f32": 32 else: 64), inner)

proc floatLeafBits(n: Cursor): int =
  ## The element width a literal leaf implies: 64 for a bare float literal,
  ## the suffix's width for a `(suf …)`; 0 for non-literals.
  if n.kind == FloatLit:
    result = 64
  else:
    let (ok, bits, _) = sufFloatLit(n)
    result = if ok: bits else: 0

type
  LocalKind = enum
    ## Every local the loop grammar admits plays exactly one role.
    lkNone            ## not a loop-body local
    lkPtrPending      ## `(var :P (ptr (f W)) .)` — declared, not yet bound
    lkPtrBound        ## … after its `(asgn P (addr|haddr (pat BASE I)))` bind
    lkIndex           ## `(var :I (i 64) idx-expr)`
    lkValuePending    ## `(var :E (i W) .)` — declared, not yet loaded
    lkValue           ## `(var :E (f W) lane-tree)`, or … after its load

  LocalInfo = object
    kind: LocalKind
    bits: int         ## ptr temps: the pointee's element width; values: the type's
    tk: LengType      ## the scalar type kind behind `bits`

  Matcher = object
    ## The loop matcher's shared state, threaded as `m` through the match
    ## procs below — the match-side sibling of `Emitter`. `locals` is the one
    ## sym → role map; `assigned` the body's write set (so absence from it
    ## means loop-invariant).
    plan: LoopPlan
    assigned: HashSet[SymId]
    locals: Table[SymId, LocalInfo]
    pendingPtrs: int  ## how many locals are still lkPtrPending
    sawStore: bool
    types: ptr MainModule  ## typenav context
    patBits: int      ## element width of the direct `(pat …)` accesses
    intRows: bool     ## the target has `vaddi`/`vdupi`; without them integer
                      ## elements can only be copied
    invLeaves: seq[Cursor]  ## the invariant scalar leaves of the lane trees

func roleOf(m: Matcher; s: SymId): LocalKind =
  getOrDefault(m.locals, s).kind              # absent → lkNone

proc stripConvs(n: Cursor): Cursor =
  ## `(conv T x)` → `x`, repeatedly; anything else is returned as is.
  result = n
  while result.kind == TagLit and result.exprKind == ConvC:
    var c = sub(result)
    if c.kind == TagLit and c.typeKind != NoType: skip c
    if not c.hasMore: break
    result = c

proc matchIndexExpr(m: Matcher; e0: Cursor; ix: var VecIndex): bool =
  ## `iv` | `(add T inv iv)` | `(add T iv inv)` — inv an invariant symbol or
  ## an int literal.
  var e = e0
  var tk = NoType
  # The index is converted to the platform int. A conversion between 64-bit
  # integers names the same element; any other can change the counter's value.
  while e.kind == TagLit and e.exprKind == ConvC and
        scalarBitsOfType(sub(e), tk) in [-1, 64] and tk in {IT, UT}:
    e = sub(e)
    skip e                                    # the type
  if e.kind == Symbol and symId(e) == m.plan.ivSym:
    ix.invSym = SymId(0)
    ix.invLit = 0
    result = true
  elif e.kind == TagLit and e.exprKind == AddC:
    var c = sub(e)
    skipOptType c
    var sawIv = false
    var sawInv = false
    var operandsOk = true
    for which in 0 ..< 2:
      if not (operandsOk and c.hasMore):
        operandsOk = false
      elif c.kind == Symbol and symId(c) == m.plan.ivSym and not sawIv:
        sawIv = true
        skip c
      elif c.kind == Symbol and symId(c) notin m.assigned and not sawInv:
        ix.invSym = symId(c)
        ix.invCur = c
        sawInv = true
        skip c
      elif c.kind == IntLit and not sawInv:
        ix.invSym = SymId(0)
        ix.invLit = intVal(c)
        sawInv = true
        skip c
      else:
        operandsOk = false
    result = operandsOk and sawIv and sawInv and not c.hasMore
  else:
    result = false

proc isBasePath(n: Cursor): bool =
  ## An lvalue path of symbols, field selections and derefs only (no calls, no
  ## indexing): the shape a base or a length may have. That it is also
  ## loop-invariant is `invariantsHold`'s to prove, once the whole loop is known.
  case n.kind
  of Symbol:
    result = true
  of TagLit:
    if n.exprKind in {DotC, DerefC}:
      result = true
      var c = sub(n)
      while result and c.hasMore:
        result = isBasePath(c)
        skip c
    else:
      result = false
  of IntLit, UIntLit:
    result = true                             # a `dot`'s inheritance depth
  else:
    result = false

func knownIndex(plan: LoopPlan; isym: SymId): int =
  ## `isym`'s slot in `plan.indexes`, or -1.
  result = -1
  for i in 0 ..< plan.indexes.len:
    if plan.indexes[i].sym == isym: result = i

proc indexSlot(m: var Matcher; n: Cursor): int =
  ## The `plan.indexes` slot of the index `n`: a known index local, or the
  ## same `iv` / `inv + iv` expression spelled inline, as it arrives when the
  ## index argument was substituted into an inlined accessor. -1 otherwise.
  if n.kind == Symbol:
    result = knownIndex(m.plan, symId(n))
  else:
    var ix = VecIndex(sym: SymId(0))
    if matchIndexExpr(m, n, ix):
      result = m.plan.indexes.len
      m.plan.indexes.add ix
    else:
      result = -1

proc matchPatLval(m: var Matcher; n: Cursor; acc: var VecAccess): bool =
  ## `(pat BASE I)` or `(at BASE I)` with invariant BASE and a known index I
  ## (`indexSlot`).
  result = false
  if n.kind == TagLit and n.exprKind in {PatC, AtC}:
    acc.isAt = n.exprKind == AtC
    var pc = sub(n)
    if pc.hasMore:
      acc.baseCur = pc
      if isBasePath(pc):
        skip pc
        if pc.hasMore:
          acc.idx = indexSlot(m, pc)
          skip pc
          result = acc.idx >= 0 and not pc.hasMore

proc derefPtr(n: Cursor): SymId =
  ## `(deref P)` → P; SymId(0) for anything else.
  result = SymId(0)
  if n.kind == TagLit and n.exprKind == DerefC:
    var c = sub(n)
    if c.hasMore and c.kind == Symbol:
      let p = symId(c)
      skip c
      if not c.hasMore: result = p

func ptrAccess(m: Matcher; p: SymId): VecAccess =
  ## The access point the bound pointer temp `p` names.
  result = VecAccess()
  for acc in m.plan.accesses:
    if acc.kind == akPtrTemp and acc.ptrSym == p: result = acc

proc matchDirectPat(m: var Matcher; n: Cursor; acc: var VecAccess): bool =
  ## An access with no pointer temp to declare its element type: the element
  ## must be a scalar, as wide as that of every other direct access.
  result = false
  if matchPatLval(m, n, acc):
    let t = m.types[].getType(n)
    var tk = t.typeKind
    # the vector targets are 64-bit
    let bits = if tk in {PtrT, AptrT, ProctypeT}: 64 else: scalarBitsOfType(t, tk)
    acc.isInt = tk != FT
    if m.patBits == 0: m.patBits = bits
    result = bits != 0 and bits == m.patBits

proc matchGuardCmp(m: var Matcher; nc: Cursor; g: var VecGuard): bool =
  ## `(lt I len)` (len an invariant path) or `(le 0 I)` over a known index I
  ## (`indexSlot`).
  result = false
  if nc.hasMore and nc.kind == TagLit and nc.exprKind in {LtC, LeC}:
    var cc = sub(nc)
    skipOptType cc
    if nc.exprKind == LtC:
      if cc.hasMore:
        let idx = indexSlot(m, cc)
        if idx >= 0 and cc.kind == TagLit and cc.exprKind == ConvC:
          # the source may compare unsigned, the vector path compares signed:
          # the two agree from 0 on
          m.plan.guards.add VecGuard(kind: gLeZero, idx: idx)
        skip cc
        if cc.hasMore:
          g = VecGuard(kind: gLtLen, idx: idx, lenCur: cc)
          let invariantLen = isBasePath(cc)
          skip cc
          result = invariantLen and g.idx >= 0 and not cc.hasMore
    elif cc.hasMore and cc.kind == IntLit and intVal(cc) == 0:
      skip cc
      if cc.hasMore:
        g = VecGuard(kind: gLeZero, idx: indexSlot(m, cc))
        skip cc
        result = g.idx >= 0 and not cc.hasMore

proc matchGuard(m: var Matcher; n: Cursor; g: var VecGuard): bool =
  ## `(ite (not COND) (stmts (call sym …)) .)` (or its `if`/`elif` spelling)
  ## where COND is `(lt I len)` or `(le 0 I)` over a known index. The
  ## action's contents are irrelevant: the vector path only runs when the
  ## condition is false for every iteration it covers, so the call can never
  ## fire there.
  result = false
  var e, act, elseArm = default(Cursor)
  if twoWayParts(n, e, act, elseArm) and not hasArm(elseArm) and
     e.kind == TagLit and e.exprKind == NotC:
    var nc = sub(e)
    if matchGuardCmp(m, nc, g):
      skip nc
      if not nc.hasMore and act.kind == TagLit and act.stmtKind == StmtsS:
        var a = sub(act)
        var nCalls = 0
        var onlyCalls = true
        while a.hasMore:
          if a.kind == TagLit and a.stmtKind == CallS: inc nCalls
          else: onlyCalls = false
          skip a
        result = onlyCalls and nCalls == 1
  when defined(vecDbg):
    if not result:
      var db = createTokenBuf(16, n.pool, n.tags)
      db.addSubtree n
      echo "  guard reject: ", toString(db)

proc laneInt(n: Cursor): tuple[ok: bool; value: int64] =
  ## Is the leaf `n` an integer literal? `5`, `(suf 5 "i32")`, or either one
  ## converted to the lane's type: a bare `5` stored to an `int32` arrives as
  ## `(conv (i 32) 5)`.
  var c = n
  if c.kind == TagLit and c.exprKind == ConvC:
    c = sub(c)
    skip c                                    # the type
  c = plainLit(c)
  case c.kind
  of IntLit: result = (true, intVal(c))
  of UIntLit: result = (true, cast[int64](uintVal(c)))
  of CharLit: result = (true, int64(ord(charLit(c))))
  else: result = (false, 0'i64)

proc pureLaneTree(m: var Matcher; n: Cursor; isInt: bool): bool =
  ## leaves: `(deref P)` (P a pointer temp), direct `(pat BASE I)` loads,
  ## invariant scalar symbols, value locals, literals; interior: binary
  ## `add`/`sub`/`mul`, for integer lanes `add` only.
  let hasRows = not isInt or m.intRows
  case n.kind
  of FloatLit: result = true
  of IntLit, UIntLit, CharLit: result = isInt and hasRows
  of Symbol:
    if m.roleOf(symId(n)) == lkValue:
      result = true
    elif hasRows and symId(n) notin m.assigned:
      m.invLeaves.add n
      result = true
    else:
      result = false
  of TagLit:
    if sufFloatLit(n).ok:
      result = true
    elif laneInt(n).ok:
      result = isInt and hasRows
    else:
      case n.exprKind
      of DerefC:
        result = m.roleOf(derefPtr(n)) in {lkPtrPending, lkPtrBound}
      of PatC, AtC:
        var acc = VecAccess(kind: akDirectPat)
        result = matchDirectPat(m, n, acc)
        if result:
          acc.patKey = toUniqueId(n)
          m.plan.accesses.add acc
      of AddC, SubC, MulC:
        var c = sub(n)
        var tk = FT
        discard scalarBitsOfType(c, tk)
        skipOptType c
        var arity = 0
        result = tk == FT or (m.intRows and n.exprKind == AddC)
        while c.hasMore:
          inc arity
          if not pureLaneTree(m, c, isInt): result = false
          skip c
        if arity != 2: result = false
      else: result = false
  else: result = false

proc scanLitBits(m: ptr MainModule; n: Cursor; bits: var int;
                 conflict: var bool) =
  ## Unify `bits` with the element width every literal, typed arithmetic node,
  ## typed leaf/access, or direct pat load of `n` implies. Leaf and access
  ## widths come from typenav (`m`).
  let lb = floatLeafBits(n)
  if lb != 0:
    noteFloatBits(bits, conflict, lb)
  elif n.kind == Symbol:
    let b = typedLeafBits(m, n)
    if b != 0: noteFloatBits(bits, conflict, b)
  elif n.kind == TagLit and n.exprKind in {PatC, AtC, DerefC}:
    let b = typedLeafBits(m, n)
    if b != 0: noteFloatBits(bits, conflict, b)
  elif n.kind == TagLit and n.exprKind in {AddC, SubC, MulC}:
    var cc = sub(n)
    if cc.kind == TagLit and cc.typeKind == FT:
      let v = floatBitsOfType(cc)
      if v != 0: noteFloatBits(bits, conflict, v)
    skipOptType cc
    while cc.hasMore:
      scanLitBits(m, cc, bits, conflict)
      skip cc

func isLaneWidth(bits: int): bool =
  ## A lane width the SIMD rows exist at. Written as comparisons: Nimony's
  ## sets have no 64-bit ordinal base, and `int` is 64-bit on the targets.
  bits == 8 or bits == 16 or bits == 32 or bits == 64

proc unifyElem(plan: var LoopPlan; bits: int; tk: LengType): bool =
  ## Record an element width/type. The integer kinds (i/u/c) of one width are
  ## interchangeable here -- they name the same 8/16/32/64-bit lanes; float
  ## and int never mix.
  result = false
  if not isLaneWidth(bits): return
  let kind = if tk == FT: ekFloat else: ekInt
  if plan.elemBits == 0:
    plan.elemBits = bits
    plan.elemKind = kind
    plan.elemType = tk
    result = true
  else:
    result = plan.elemBits == bits and plan.elemKind == kind
    if result and kind == ekFloat: plan.elemType = FT

proc matchValueVar(m: var Matcher; nm: SymId; initC: Cursor; bits: int;
                   tk: LengType; kind: ElemKind): bool =
  ## A value local of a scalar type: its init is `.` (a later load assignment
  ## defines it) or a pure lane tree.
  result = false
  if unifyElem(m.plan, bits, tk):
    if not initC.hasMore or initC.kind == DotToken:
      m.locals[nm] = LocalInfo(kind: lkValuePending, bits: bits)
      result = true
    elif pureLaneTree(m, initC, isInt = true):
      m.plan.values.add VecValue(sym: nm, rhsCur: initC, patKey: -1, isInt: true)
      m.locals[nm] = LocalInfo(kind: lkValue, bits: bits, tk: tk)
      result = true

proc matchVarStmt(m: var Matcher; n: Cursor): bool =
  ## One of the three local kinds the loop grammar allows: a pointer temp
  ## `(var :P (ptr T) .)` (or one initialized directly from
  ## `addr|haddr (pat BASE I)`), an index local `(var :I (i 64) idx-expr)` or
  ## a value local `(var :E T rhs)`. Records the local's role.
  result = false
  var d = sub(n)
  if d.hasMore and d.kind == SymbolDef:
    let nm = symId(d)
    inc d                                     # past the name
    skip d                                    # pragmas
    if d.hasMore:
      if d.kind == TagLit and d.typeKind == PtrT:
        # a pointer temp, bound later
        var ptk = FT
        let bits = scalarBitsOfType(sub(d), ptk)
        skip d                                # past the type
        if isLaneWidth(bits) and (not d.hasMore or d.kind == DotToken):
          m.locals[nm] = LocalInfo(kind: lkPtrPending, bits: bits, tk: ptk)
          inc m.pendingPtrs
          result = true
        elif isLaneWidth(bits) and d.kind == TagLit and
             d.exprKind in {HaddrC, AddrC}:
          # bound right here: `(var :P (ptr T) (addr (pat BASE I)))`
          var h = sub(d)
          var acc = VecAccess(kind: akPtrTemp, ptrSym: nm)
          let q = if h.hasMore: derefPtr(h) else: SymId(0)
          if m.roleOf(q) == lkPtrBound:
            # `x += y` names the element once more, as `(addr (deref Q))`
            acc = ptrAccess(m, q)
            acc.ptrSym = nm
            m.plan.accesses.add acc
            let info = m.locals.getOrQuit(q)
            m.locals[nm] = info
            result = true
          elif h.hasMore and matchPatLval(m, h, acc):
            skip h
            if not h.hasMore and unifyElem(m.plan, bits, ptk):
              m.locals[nm] = LocalInfo(kind: lkPtrBound, bits: bits, tk: ptk)
              m.plan.accesses.add acc
              result = true
      elif d.kind == TagLit and d.typeKind == IT:
        var b = d
        inc b
        let bits = if b.kind == IntLit: int(intVal(b)) else: 0
        skip d                                # past the type
        var ix = VecIndex(sym: nm)
        if d.hasMore and d.kind != DotToken and matchIndexExpr(m, d, ix):
          m.plan.indexes.add ix
          m.locals[nm] = LocalInfo(kind: lkIndex)
          result = true
        else:
          result = matchValueVar(m, nm, d, bits, IT, ekInt)
      elif d.kind == TagLit and d.typeKind in {UT, CT}:
        let tk = d.typeKind
        var b = d
        inc b
        let bits = if b.kind == IntLit: int(intVal(b)) else: 0
        skip d                                # past the type
        result = matchValueVar(m, nm, d, bits, tk, ekInt)
      elif d.kind == TagLit and d.typeKind == FT:
        let bits = floatBitsOfType(d)
        skip d                                # past the type
        if d.hasMore and d.kind != DotToken and pureLaneTree(m, d, isInt = false) and
           (m.plan.elemBits == 0 or bits == m.plan.elemBits) and
           m.plan.elemKind == ekFloat:
          m.plan.elemBits = bits
          m.plan.values.add VecValue(sym: nm, rhsCur: d, patKey: -1)
          m.locals[nm] = LocalInfo(kind: lkValue, bits: bits)
          result = true

proc matchPtrBind(m: var Matcher; a0: Cursor; p: SymId): bool =
  ## The rhs of `(asgn P (addr|haddr (pat BASE I)))` — bind the pointer temp.
  result = false
  var a = a0
  if a.hasMore and a.kind == TagLit and a.exprKind in {HaddrC, AddrC}:
    var h = sub(a)
    var acc = VecAccess(kind: akPtrTemp, ptrSym: p)
    if h.hasMore and matchPatLval(m, h, acc):
      skip h
      let bits = m.locals.getOrQuit(p).bits
      let ptk = m.locals.getOrQuit(p).tk
      if not h.hasMore and unifyElem(m.plan, bits, ptk):
        m.plan.accesses.add acc
        m.locals.getOrQuit(p).kind = lkPtrBound
        dec m.pendingPtrs
        result = true

proc matchStore(m: var Matcher; a0: Cursor): bool =
  ## `(asgn (pat BASE I) pure-lane-tree)` or `(asgn (deref P) pure-lane-tree)`
  ## — the single store. The second spelling is what an inlined `[]=` produces
  ## (`var p = addr x[i]; p[] = value`).
  result = false
  var a = a0
  var acc = VecAccess(kind: akDirectPat)
  var matchedLval = false
  if a.kind == TagLit and a.exprKind in {PatC, AtC}:
    matchedLval = matchDirectPat(m, a, acc)
  else:
    let p = derefPtr(a)
    if m.roleOf(p) == lkPtrBound:
      acc = ptrAccess(m, p)
      acc.isInt = m.locals.getOrQuit(p).tk != FT
      matchedLval = true
  if matchedLval:
    skip a                                    # past the lvalue
    if a.hasMore and pureLaneTree(m, a, acc.isInt):
      m.plan.store = acc
      m.plan.storeSrc = a
      m.plan.storeValue = m.plan.values.len
      skip a
      result = not a.hasMore

proc matchLoad(m: var Matcher; a: var Cursor): bool =
  ## `(asgn V (pat BASE I))` where V is a value local with no definition yet:
  ## the load that defines it. Recorded like a pointer-bound access, with the
  ## value remembering which one.
  let v = symId(a)
  skip a
  var acc = VecAccess(kind: akDirectPat)
  result = matchPatLval(m, a, acc)
  if result:
    acc.patKey = toUniqueId(a)
    m.plan.accesses.add acc
    m.plan.values.add VecValue(sym: v, rhsCur: a, patKey: acc.patKey, isInt: true)
    m.locals.getOrQuit(v).kind = lkValue

proc isUnsignedByte(m: Matcher; tree: Cursor): bool =
  ## Is `tree` a byte of the loop, zero-extended? That is what `vpair8` adds.
  ## Only integer conversions may surround the load, and the outermost 8-bit
  ## type, a conversion's or else the load's own, must be unsigned: wider types
  ## around it keep the value, and types inside it keep the byte.
  var n = tree
  var bits = 0
  var tk = NoType
  while n.kind == TagLit and n.exprKind == ConvC:
    n = sub(n)
    var convTk = NoType
    let convBits = scalarBitsOfType(n, convTk)
    if convTk notin {IT, UT, CT}: return false
    if bits != 8:
      bits = convBits
      tk = convTk
    skip n                                    # the type
  if n.kind == TagLit and n.exprKind == DerefC: n = sub(n)
  result = false
  if n.kind == Symbol:
    let li = m.locals.getOrDefault(symId(n))
    if li.kind in {lkValue, lkPtrBound} and li.bits == 8:
      if bits != 8: tk = li.tk
      result = tk != IT

proc matchReduction(m: var Matcher; a0: Cursor; s: SymId): bool =
  ## The rhs of `(asgn S rhs)` for an outer scalar S: `(add [T] S tree)` or
  ## `(add [T] tree S)` with `tree` a pure lane tree (float) or an unsigned
  ## byte load, widened (integer sum). Every other use of S in the loop rejects
  ## on its own: S is in `assigned`, so it is not an invariant leaf, not an
  ## index and not part of a base.
  result = false
  var a = a0
  if a.hasMore and a.kind == TagLit and a.exprKind == AddC:
    var c = sub(a)
    var isInt = false
    var accBits = 0
    if c.kind == TagLit and c.typeKind != NoType:
      let tk = c.typeKind
      var b = c
      inc b
      accBits = if b.kind == IntLit: int(intVal(b)) else: 0
      var bitsOk = true
      if tk == FT:
        if m.plan.elemBits == 0 and (accBits == 32 or accBits == 64):
          m.plan.elemBits = accBits
        bitsOk = accBits == m.plan.elemBits
      elif tk in {IT, UT}:
        # an integer sum: lanes widen into the accumulator's own width
        isInt = accBits == 32 or accBits == 64
        if not isInt: return false
      else:
        return false
      if not bitsOk: return false
      skip c
    if c.hasMore:
      let x = c
      skip c
      if c.hasMore:
        let y = c
        skip c
        if not c.hasMore:
          var tree = default(Cursor)
          var found = false
          if x.kind == Symbol and symId(x) == s:
            tree = y
            found = true
          elif y.kind == Symbol and symId(y) == s:
            tree = x
            found = true
          if found:
            if isInt:
              if m.plan.elemBits == 8 and isUnsignedByte(m, tree):
                m.plan.reductions.add VecReduction(sym: s, treeCur: tree,
                                                  intSum: true, widened: true,
                                                  srcBits: 8,
                                                  accBits: accBits)
                result = true
              elif accBits == 64 and pureLaneTree(m, tree, isInt = true) and
                   (m.plan.elemBits == 0 or m.plan.elemBits == accBits):
                # same-width integer tree: every lane op is at the
                # accumulator's width, so the lanes are 64-bit integer
                discard unifyElem(m.plan, accBits, IT)
                m.plan.reductions.add VecReduction(sym: s, treeCur: tree,
                                                  intSum: true,
                                                  srcBits: accBits,
                                                  accBits: accBits)
                result = true
            elif pureLaneTree(m, tree, isInt = false):
              m.plan.reductions.add VecReduction(sym: s, treeCur: tree)
              result = true

proc scanAccUses(n: Cursor; s: SymId; kind: ElemKind; bits: int;
                 declOk, addrTaken: var bool) =
  if n.hasMore and n.kind == TagLit:
    if n.stmtKind == VarS:
      var d = sub(n)
      if d.hasMore and d.kind == SymbolDef and symId(d) == s:
        inc d                                 # past the name
        skip d                                # pragmas
        if d.hasMore and d.kind == TagLit and
           ((kind == ekFloat and d.typeKind == FT) or
            (kind == ekInt and d.typeKind in {IT, UT})):
          var b = d
          inc b
          if b.kind == IntLit and int(intVal(b)) == bits: declOk = true
    elif n.exprKind in {HaddrC, AddrC}:
      var c = sub(n)
      if c.hasMore and c.kind == Symbol and symId(c) == s: addrTaken = true
    var m = n
    m.loopInto:
      scanAccUses(m, s, kind, bits, declOk, addrTaken)
      skip m

proc accSafeLocal(c: var Context; s: SymId; kind: ElemKind; bits: int): bool =
  ## The vector loop keeps a reduction's partial sums in registers and writes
  ## the scalar once, after — so nothing may observe or alias the scalar
  ## through memory mid-loop. Sufficient and checkable: S is declared by a
  ## `(var :S … (f bits) …)` in this body (a proc-local — not a param, not a
  ## global another module could point into) and no `(haddr S)`/`(addr S)`
  ## appears anywhere in it.
  var declOk = false
  var addrTaken = false
  scanAccUses(cursorAt(c.orig[], 0), s, kind, bits, declOk, addrTaken)
  result = declOk and not addrTaken

proc storedLeaves(c: Context; plan: LoopPlan; storeLval: Cursor): Leaves =
  ## What the loop's one store writes, as type-based aliasing sees it: the
  ## stored location's own type. When typenav does not know it, the lanes say
  ## its width but not its signedness, and a 64-bit integer lane may hold a
  ## pointer (`matchDirectPat` copies those as integers).
  if not plan.hasStore:
    result = {}
  else:
    result = leavesOf(c.m, getType(c.m[], storeLval))
    if lkUnknown in result:
      if plan.elemKind == ekFloat:
        result = if plan.elemBits == 32: {lkF32} else: {lkF64}
      else:
        case plan.elemBits
        of 8: result = {lkI8, lkU8, lkChar, lkBool}
        of 16: result = {lkI16, lkU16}
        of 32: result = {lkI32, lkU32}
        else: result = {lkI64, lkU64, lkPtr}

proc invariantTree(c: Context; v: Invariance; n: Cursor; isLoc = false): bool =
  ## `n` (a location when `isLoc`) is the same in every iteration.
  result = if isLoc: invariantLoc(c.facts, v, n) else: invariantValue(c.facts, v, n)
  when defined(vecDbg):
    if not result:
      var db = createTokenBuf(8, c.orig[].pool, c.orig[].tags)
      db.addSubtree n
      echo "  not invariant under a store of ", v.stored, ": ", toString(db)

proc invariantsHold(c: Context; m: var Matcher; storeLval: Cursor): bool =
  ## Everything the vector path evaluates once — before the loop or in its
  ## checks — while the scalar loop evaluated it in every iteration: the bound,
  ## the indexes' displacements, the access bases (an `at` base is a location,
  ## a `pat` base a pointer value), the guards' lengths and the broadcast
  ## scalars. The matcher only checked their shape; here they must be
  ## invariant in the sense of `loopfacts`: not written by the loop, and out of
  ## reach of its store by address or by type. The runtime disjointness test
  ## covers the ranges the loop accesses, not these.
  # the one store is always a scalar element: `(pat …)`/`(at …)`, or
  # `(deref P)` with P bound to one
  let v = Invariance(m: c.m, iv: m.plan.ivSym, assigned: addr m.assigned,
                     stored: storedLeaves(c, m.plan, storeLval), storeShape: ssElem,
                     storePunned: m.plan.hasStore and accessPunned(c.facts, storeLval))
  result = invariantTree(c, v, m.plan.boundCur)
  for ix in m.plan.indexes:
    if result and ix.invSym != SymId(0): result = invariantTree(c, v, ix.invCur)
  for acc in m.plan.accesses:
    if result: result = invariantTree(c, v, acc.baseCur, acc.isAt)
  if result and m.plan.hasStore:
    result = invariantTree(c, v, m.plan.store.baseCur, m.plan.store.isAt)
  for g in m.plan.guards:
    if result and g.kind == gLtLen: result = invariantTree(c, v, g.lenCur)
  for leaf in m.invLeaves:
    if result: result = invariantTree(c, v, leaf)

func isI64(t: Cursor): bool =
  t.kind == TagLit and t.typeKind == IT and t.childCursor.kind == IntLit and
    intVal(t.childCursor) == 64

func isBoundExpr(n: Cursor): bool =
  ## What a loop bound may be: an invariant symbol or an integer literal, also
  ## in its typed `(suf 64 \"i64\")` spelling. The bound is re-evaluated in every
  ## synthesized condition, so it stays this cheap by design.
  case n.kind
  of Symbol, IntLit: result = true
  of TagLit: result = plainLit(n).kind == IntLit
  else: result = false

proc matchLoop(c: var Context; d: DetectedLoop; plan: var LoopPlan): bool =
  ## Match the whole counted loop `d` (`countedloops`); fill `plan`. Any
  ## unexpected statement rejects — the pass must understand everything it
  ## vectorizes.
  when defined(vecDbg): echo "vectorizer: trying a loop"
  result = false
  var m = Matcher(types: c.m, intRows: not c.wide)
  if d.kind == CountUpExclusive and d.isUnitStep and isI64(d.typ) and
     isBoundExpr(d.stop):
    m.plan.ivSym = d.counterSym
    m.plan.boundCur = d.stop
    collectAssigned(d.loop, m.assigned)
    if not (d.stop.kind == Symbol and symId(d.stop) in m.assigned):
      let stmts = bodyStmts(d)                # all but the step and the test

      # the iv itself is a valid access index (`c[iv]` — the fill loops); its
      # displacement is zero
      m.plan.indexes.add VecIndex(sym: m.plan.ivSym, invSym: SymId(0),
                                  invLit: 0)

      var ok = true
      var storeLval = default(Cursor)
      var si = 0
      while ok and si < stmts.len:
        let n = stmts[si]
        if n.kind != TagLit:
          ok = false
        else:
          case n.stmtKind
          of VarS:
            ok = matchVarStmt(m, n)
          of AsgnS:
            var a = sub(n)
            if not a.hasMore:
              ok = false
            elif a.kind == Symbol and m.roleOf(symId(a)) == lkPtrPending:
              let p = symId(a)
              skip a
              ok = matchPtrBind(m, a, p)
            elif a.kind == TagLit and a.exprKind in {PatC, AtC, DerefC}:
              ok = not m.sawStore and matchStore(m, a)
              m.sawStore = ok
              storeLval = a
            elif a.kind == Symbol and m.roleOf(symId(a)) == lkValuePending:
              ok = matchLoad(m, a)
            elif a.kind == Symbol and m.roleOf(symId(a)) == lkNone:
              # an outer scalar: only a sum accumulation is admitted
              let s = symId(a)
              skip a
              ok = matchReduction(m, a, s)
              if ok: m.plan.reductions[^1].afterStore = m.sawStore
            else:
              ok = false
          of IfS, IteS:
            var g = VecGuard(idx: -1)
            ok = matchGuard(m, n, g)
            if ok: m.plan.guards.add g
          of LabS:
            discard   # inliner residue; jumps would appear as stmts and reject
          else:
            ok = false
        when defined(vecDbg):
          if not ok:
            var db = createTokenBuf(8, n.pool, n.tags)
            db.addSubtree n
            echo "vectorizer reject at stmt ", si, ": ", toString(db)
        inc si

      # literal leaves imply a width too (the zero-fill loop has only
      # literals); unify it with the access-implied one
      var litConflict = false
      for v in m.plan.values:
        scanLitBits(c.m, v.rhsCur, m.plan.elemBits, litConflict)
      if m.sawStore:
        # the stored element's own type: `dst[i] = v` has no other width
        noteFloatBits(m.plan.elemBits, litConflict,
                      typedLeafBits(c.m, storeLval))
        scanLitBits(c.m, m.plan.storeSrc, m.plan.elemBits, litConflict)
      for r in m.plan.reductions:
        scanLitBits(c.m, r.treeCur, m.plan.elemBits, litConflict)
      m.plan.hasStore = m.sawStore
      if m.plan.elemBits == 0:
        # only direct accesses: no pointer temp or value local gave the width
        discard unifyElem(m.plan, m.patBits, UT)
      let bitsOk =
        if m.plan.elemKind == ekFloat: m.plan.elemBits == 32 or m.plan.elemBits == 64
        else: isLaneWidth(m.plan.elemBits)
      result = ok and not litConflict and
               (m.sawStore or m.plan.reductions.len > 0) and
               bitsOk and (m.patBits == 0 or m.patBits == m.plan.elemBits) and
               m.pendingPtrs == 0
      # every accumulator must still be an outer scalar (no later `(var :S …)`
      # in the body claimed it a role) and provably register-private
      var ri = 0
      while result and ri < m.plan.reductions.len:
        let r = m.plan.reductions[ri]
        # the integer-sum rows are AArch64-only for now
        if r.intSum and (c.wide or c.twoAddress): result = false
        let (kind, bits) = if r.intSum: (ekInt, r.accBits)
                           else: (ekFloat, m.plan.elemBits)
        if result:
          result = m.roleOf(r.sym) == lkNone and accSafeLocal(c, r.sym, kind, bits)
        inc ri
      if result:
        var intR, floatR = false
        for r in m.plan.reductions:
          if r.intSum: intR = true else: floatR = true
        result = not (intR and floatR)
      if result:
        result = invariantsHold(c, m, storeLval)
        when defined(vecDbg):
          if not result: echo "vectorizer reject: not invariant under the loop's store"
      if result:
        swap(plan, m.plan)
      when defined(vecDbg):
        if ok and not result:
          echo "vectorizer reject: final (store=", m.sawStore, " reds=",
               m.plan.reductions.len, " bits=",
               m.plan.elemBits, " pending=", m.pendingPtrs, " litConflict=",
               litConflict, ")"
    else:
      when defined(vecDbg): echo "vectorizer reject: bound assigned in loop"
  else:
    when defined(vecDbg):
      echo "vectorizer reject: not a count-by-one `<` kind=", d.kind, " unit=", d.isUnitStep, " typ=", d.typ.kind, " stop=", d.stop.kind
      var db = createTokenBuf(16, d.loop.pool, d.loop.tags)
      db.addSubtree d.loop
      echo "  loop: ", toString(db)

# ── synthesis ───────────────────────────────────────────────────────────────

const
  HeadroomBytes = 1 shl 25
    ## Longest run of elements an integer byte sum may cover: its u32
    ## partial-sum lanes take 4 bytes per 16-byte iteration, so 2^25 bytes is
    ## still 100x below the 2^32 overflow. A longer buffer runs the scalar loop.

template tid(x: untyped): TagId = TagId(ord(x))

proc addI64(b: var TokenBuf) =
  b.openTag tid(ITagId)
  b.addIntLit 64
  b.closeTag()

proc addInt(b: var TokenBuf; tag: TagId; bits: int) =
  b.openTag tid(tag)
  b.addIntLit bits
  b.closeTag()

proc addElemType(b: var TokenBuf; plan: LoopPlan) =
  ## The element type as the loop spells it: the access local's own scalar type.
  case plan.elemType
  of IT: addInt(b, tid(ITagId), plan.elemBits)
  of CT: addInt(b, tid(CTagId), plan.elemBits)
  of FT: addInt(b, tid(FTagId), plan.elemBits)
  else: addInt(b, tid(UTagId), plan.elemBits)

proc addF(b: var TokenBuf; bits: int) =
  b.openTag tid(FTagId)
  b.addIntLit bits
  b.closeTag()

proc addBoolType(b: var TokenBuf) =
  b.openTag tid(BoolTagId)
  b.closeTag()

proc addBoolLit(b: var TokenBuf; v: bool) =
  b.openTag(if v: tid(TrueTagId) else: tid(FalseTagId))
  b.closeTag()

type
  IdxTail = enum
    ## The three iteration points an emitted index expression is evaluated at.
    ## An enum instead of a `tail: proc ()` parameter: every call site would
    ## otherwise allocate a closure per emitted expression.
    tailIv            ## `… + iv` — the current (first covered) iteration
    tailBound         ## `… + n` — one past the last covered iteration
    tailBoundMinus1   ## `… + (n - 1)` — the last covered iteration

proc addIvUse(b: var TokenBuf; plan: LoopPlan) =
  b.addSymUse plan.ivSym

proc addBoundUse(b: var TokenBuf; plan: LoopPlan) =
  b.addSubtree plan.boundCur

proc addIdxTail(b: var TokenBuf; plan: LoopPlan; tail: IdxTail) =
  case tail
  of tailIv: b.addIvUse plan
  of tailBound: b.addBoundUse plan
  of tailBoundMinus1:
    b.openTag tid(SubTagId)
    b.addI64()
    b.addBoundUse plan
    b.addIntLit 1
    b.closeTag()

proc addIdxExpr(b: var TokenBuf; ix: VecIndex; plan: LoopPlan; tail: IdxTail) =
  ## `inv + <tail>`, or plain `<tail>` when the displacement is zero.
  if ix.invSym == SymId(0) and ix.invLit == 0:
    b.addIdxTail(plan, tail)
  else:
    b.openTag tid(AddTagId)
    b.addI64()
    if ix.invSym != SymId(0): b.addSymUse ix.invSym
    else: b.addIntLit ix.invLit
    b.addIdxTail(plan, tail)
    b.closeTag()

proc addVarDeclHead(b: var TokenBuf; name: string) =
  ## Opens `(var :name .` — the caller adds the type and the initializer and
  ## closes the tag.
  b.openTag tid(VarTagId)
  b.addSymDef name
  b.addDotToken()

proc addRunCond(b: var TokenBuf; plan: LoopPlan; vf: int) =
  ## `(lt (add (i 64) iv VF-1) n)`
  b.openTag tid(LtTagId)
  b.openTag tid(AddTagId)
  b.addI64()
  b.addIvUse plan
  b.addIntLit int64(vf - 1)
  b.closeTag()
  b.addBoundUse plan
  b.closeTag()

proc addHaddrPatE(b: var TokenBuf; base: Cursor; ix: VecIndex; plan: LoopPlan;
                  tail: IdxTail; isAt = false) =
  ## `(haddr (pat BASE inv+<tail>))` (or `at` for an array base) — the index
  ## inlined as an expression, so no one-shot index local claims a register
  ## home (mmTiled64's six-deep nest ran the allocator dry on those).
  b.openTag tid(HaddrTagId)
  if isAt: b.openTag tid(AtTagId)
  else: b.openTag tid(PatTagId)
  b.addSubtree base
  b.addIdxExpr(ix, plan, tail)
  b.closeTag()
  b.closeTag()

type
  UniquePtr = object
    name: string            ## the running-pointer local of the vector loop
    baseCur: Cursor
    idx: VecIndex
    isAt: bool              ## the access was `(at BASE I)`, not `(pat …)`
    hasLoad: bool
    loadName: string        ## the slot's `(f 128)` load local; "" when the next
                            ## read has to load
    derefCount: int         ## total load occurrences over all trees

func sameIndexInfo(a, b: VecIndex): bool =
  a.invSym == b.invSym and (a.invSym != SymId(0) or a.invLit == b.invLit)

type
  Emitter = object
    ## Everything `emitReplacement` and the top-level emission procs below
    ## share. One flat object threaded as `e: var Emitter` instead of nested
    ## procs: closure environments would be heap-allocated per matched loop —
    ## and per emitted expression for callback-taking helpers.
    b: TokenBuf             ## the replacement tree under construction
    plan: LoopPlan
    vf, bits: int
    slotOff: int            ## byte offset of the slot being emitted
    tempCounter: int
    iFldrq, iFstrq, iVfadd, iVfsub, iVfmul, iVfmla, iVdup, iVaddv: string
    iVpair, iVpadal, iVaddv32, iVzero: string
    iVadd, iVhadd, iVdupi: string
    intLanes: bool          ## the current lane tree is integer (add-only)
    ptrs: seq[UniquePtr]    ## unique access points (loads + store)
    ptrOfAccess: Table[SymId, int]  ## ptr temp → ptrs index
    patPtr: Table[int, int] ## direct (pat …) load node key → ptrs index
    storePtr: int           ## -1 when the loop only reduces
    bcSyms: Table[SymId, string]    ## invariant scalar → broadcast local
    bcLits: Table[int64, string]    ## float bit pattern → broadcast local
    bcInts: Table[int64, string]    ## integer literal → broadcast local
    valueSet: HashSet[SymId]
    valueVec: Table[SymId, string]  ## value local → its `(f 128)` local
    accNames: seq[array[2, string]] ## per reduction: partial sum per slot
    unrolled: bool
    twoAddress: bool        ## copied from `Context.twoAddress`
    vecBits: int            ## 128 or 256: the width of every vector value
    iVzeroupper: string     ## "" unless 256-bit

func freshName(e: var Emitter; kind: string): string =
  ## A broadcast or accumulator slot is a local of the loop being vectorized,
  ## so its name is a local's: `<ident>.<disamb>`. (The module-level intrinsic
  ## decls are the ones that need a module suffix; `vecSuffix` names those.)
  inc e.tempCounter
  result = "vec." & kind & "." & $e.tempCounter

proc uniquePtr(e: var Emitter; acc: VecAccess): int =
  result = 0
  while result < e.ptrs.len and
        not (sameTree(e.ptrs[result].baseCur, acc.baseCur) and
             e.ptrs[result].isAt == acc.isAt and
             sameIndexInfo(e.ptrs[result].idx, e.plan.indexes[acc.idx])):
    inc result
  if result == e.ptrs.len:
    e.ptrs.add UniquePtr(name: e.freshName("p"), baseCur: acc.baseCur,
                         idx: e.plan.indexes[acc.idx], isAt: acc.isAt)

proc scanLoads(e: var Emitter; n: Cursor) =
  ## Mark every access point actually read as a load and count its occurrences
  ## (for the fmla in-place fusion rule). Handles both the pointer-temp shape
  ## `(deref P)` and direct `(pat BASE I)` loads.
  if n.kind == TagLit:
    if n.exprKind == DerefC:
      var x = sub(n)
      if x.hasMore and x.kind == Symbol:
        let s = symId(x)
        if s in e.ptrOfAccess:
          let k = e.ptrOfAccess.getOrQuit(s)
          e.ptrs[k].hasLoad = true
          inc e.ptrs[k].derefCount
    elif n.exprKind in {PatC, AtC}:
      let key = toUniqueId(n)
      if key in e.patPtr:
        let k = e.patPtr.getOrQuit(key)
        e.ptrs[k].hasLoad = true
        inc e.ptrs[k].derefCount
    else:
      var x = sub(n)
      while x.hasMore:
        scanLoads(e, x)
        skip x

proc addBroadcastDecl(e: var Emitter; leaf: Cursor): string =
  ## `(var :bc.N . (f 128) (instr vdup LEAF bits))`; returns the local's name.
  result = e.freshName("bc")
  e.b.addVarDeclHead result
  e.b.addF(e.vecBits)
  e.b.openTag tid(InstrTagId)
  if e.intLanes:
    e.b.addSymUse e.iVdupi                   # a GPR source
    if e.bits == 64:
      e.b.addSubtree leaf
    else:
      # the row broadcasts 64 bits: repeat the lane through them first, as
      # `u64(cast[uW](leaf)) * 0x…0101`
      e.b.openTag tid(MulTagId)
      e.b.addInt(tid(UTagId), 64)
      e.b.openTag tid(ConvTagId)
      e.b.addInt(tid(UTagId), 64)
      e.b.openTag tid(CastTagId)
      e.b.addInt(tid(UTagId), e.bits)
      e.b.addSubtree leaf
      e.b.closeTag()                          # cast
      e.b.closeTag()                          # conv
      e.b.addUIntLit high(uint64) div ((1'u64 shl e.bits) - 1'u64)
      e.b.closeTag()                          # mul
  else:
    e.b.addSymUse e.iVdup
    e.b.addSubtree leaf
    e.b.addIntLit int64(e.bits)
  e.b.closeTag()
  e.b.closeTag()                              # var

proc broadcastInt(e: var Emitter; lit: Cursor): string =
  ## The broadcast local of an integer literal leaf, declared at its first use.
  let value = laneInt(lit).value
  if value notin e.bcInts:
    let nm = addBroadcastDecl(e, lit)
    e.bcInts[value] = nm
  result = e.bcInts.getOrQuit(value)

proc collectBroadcasts(e: var Emitter; n: Cursor) =
  ## Broadcast declarations for the invariant scalar / literal leaves.
  case n.kind
  of Symbol:
    let s = symId(n)
    if s notin e.valueSet and s notin e.bcSyms:
      let nm = addBroadcastDecl(e, n)
      e.bcSyms[s] = nm
  of FloatLit:
    let key = cast[int64](floatVal(n))
    if key notin e.bcLits:
      let nm = addBroadcastDecl(e, n)
      e.bcLits[key] = nm
  of IntLit, UIntLit, CharLit:
    discard broadcastInt(e, n)
  of TagLit:
    let (isSuf, _, sinner) = sufFloatLit(n)
    if isSuf:
      let key = cast[int64](floatVal(sinner))
      if key notin e.bcLits:
        let nm = addBroadcastDecl(e, n)       # the whole (suf …), typed f32
        e.bcLits[key] = nm
    elif laneInt(n).ok:
      discard broadcastInt(e, n)
    elif n.exprKind in {AddC, SubC, MulC}:
      var cc = sub(n)
      skipOptType cc
      while cc.hasMore:
        collectBroadcasts(e, cc)
        skip cc
    # `(deref P)` contributes nothing
  else: discard

proc vecBin(e: var Emitter; op, aName, bName: string): string =
  result = e.freshName("t")
  e.b.addVarDeclHead result
  e.b.addF(e.vecBits)
  e.b.openTag tid(InstrTagId)
  e.b.addSymUse op
  e.b.addSymUse aName
  e.b.addSymUse bName
  e.b.addIntLit int64(e.bits)
  e.b.closeTag()
  e.b.closeTag()                              # var

func isMulTree(n: Cursor): bool =
  n.kind == TagLit and n.exprKind == MulC

proc countSymUses(n: Cursor; s: SymId; count: var int) =
  if n.kind == Symbol:
    if symId(n) == s: inc count
  elif n.kind == TagLit:
    var c = sub(n)
    while c.hasMore:
      countSymUses(c, s, count)
      skip c

proc addAccDecl(e: var Emitter; name: string; isInt: bool) =
  ## `(var :acc . (f 128) (instr vdup 0.0 bits))` — an all-zero-lane start;
  ## the scalar accumulator stays untouched until after the vector loop.
  ## An integer sum starts from `vzero` (no scalar operand to broadcast).
  e.b.addVarDeclHead name
  e.b.addF(e.vecBits)
  e.b.openTag tid(InstrTagId)
  if isInt:
    e.b.addSymUse e.iVzero
  else:
    e.b.addSymUse e.iVdup
    if e.bits == 32:
      e.b.openTag tid(SufTagId)
      e.b.addFloatLit 0.0
      e.b.addStrLit "f32"
      e.b.closeTag()
    else:
      e.b.addFloatLit 0.0
    e.b.addIntLit int64(e.bits)
  e.b.closeTag()
  e.b.closeTag()                              # var

proc accUpdate(e: var Emitter; accN, op: string; opnds: openArray[string];
               bits = 0) =
  ## `(asgn acc (instr OP acc opnds… bits))` — accumulate in place, the
  ## spelling both `vfmla`'s tie and `vfadd`'s in-place write accept.
  e.b.openTag tid(AsgnTagId)
  e.b.addSymUse accN
  e.b.openTag tid(InstrTagId)
  e.b.addSymUse op
  e.b.addSymUse accN
  for o in opnds: e.b.addSymUse o
  e.b.addIntLit int64(if bits == 0: e.bits else: bits)
  e.b.closeTag()
  e.b.closeTag()

proc loadedPtr(e: var Emitter; k: int): string =
  ## The local that holds access point `k`, loaded at its first read:
  ## `(var :l (f 128) (instr fldrq p slotOff))`.
  if e.ptrs[k].loadName.len == 0:
    let loadName = e.freshName("l")
    e.ptrs[k].loadName = loadName
    e.b.addVarDeclHead loadName
    e.b.addF(e.vecBits)
    e.b.openTag tid(InstrTagId)
    e.b.addSymUse e.iFldrq
    e.b.addSymUse e.ptrs[k].name
    e.b.addIntLit int64(e.slotOff)
    e.b.closeTag()
    e.b.closeTag()                            # var
  result = e.ptrs[k].loadName

proc vecEval(e: var Emitter; n: Cursor; fresh: var bool): string =
  ## Lane-wise evaluation; returns the name of the `(f 128)` local holding the
  ## value. `fresh` reports whether that local is iteration-fresh (mutable, so
  ## an enclosing fmla may accumulate into it in place).
  case n.kind
  of Symbol:
    fresh = false                              # a named value may be multi-use
    let s = symId(n)
    if s in e.valueVec:
      result = e.valueVec.getOrQuit(s)
    else:
      result = e.bcSyms.getOrQuit(s)
  of FloatLit:
    fresh = false
    result = e.bcLits.getOrQuit(cast[int64](floatVal(n)))
  of IntLit, UIntLit, CharLit:
    fresh = false
    result = broadcastInt(e, n)
  of TagLit:
    let (isSuf, _, sinner) = sufFloatLit(n)
    if isSuf:
      fresh = false
      result = e.bcLits.getOrQuit(cast[int64](floatVal(sinner)))
    elif laneInt(n).ok:
      fresh = false
      result = broadcastInt(e, n)
    else:
      case n.exprKind
      of DerefC:
        var cc = sub(n)
        let k = e.ptrOfAccess.getOrQuit(symId(cc))
        fresh = e.ptrs[k].derefCount == 1
        result = loadedPtr(e, k)
      of PatC, AtC:
        let k = e.patPtr.getOrQuit(toUniqueId(n))
        fresh = e.ptrs[k].derefCount == 1
        result = loadedPtr(e, k)
      of AddC, SubC, MulC:
        if e.intLanes:
          # integer lanes carry only add: there is no row for anything else
          if n.exprKind != AddC: raiseAssert "vectorizer: integer lane op beyond add"
          var cc = sub(n)
          skipOptType cc
          let lhs = cc
          skip cc
          let rhs = cc
          var fL, fR = false
          let lN = vecEval(e, lhs, fL)
          let rN = vecEval(e, rhs, fR)
          fresh = true
          let iVaddOp = e.iVadd   # not `e.iVadd` itself: it would alias `var e`
          result = vecBin(e, iVaddOp, lN, rN)
        else:
          let kind = n.exprKind
          var cc = sub(n)
          skipOptType cc
          let lhs = cc
          skip cc
          let rhs = cc
          fresh = true
          if kind == AddC and (isMulTree(lhs) or isMulTree(rhs)):
            # fused multiply-add: acc + a*b, when acc is iteration-fresh
            let mulSide = if isMulTree(rhs): rhs else: lhs
            let accSide = if isMulTree(rhs): lhs else: rhs
            var mc = sub(mulSide)
            skipOptType mc
            let ma = mc
            skip mc
            let mb = mc
            var fA, fB, fAcc = false
            let aN = vecEval(e, ma, fA)
            let bN = vecEval(e, mb, fB)
            let accN = vecEval(e, accSide, fAcc)
            if fAcc and e.twoAddress and (fA or fB):
              # No FMA on a two-address target: `vfmla` lowers to a multiply into
              # a scratch copy of `a`, then the add. Multiplying into whichever
              # factor is an iteration-fresh load instead needs no copy:
              #   (asgn p (instr vfmul p q bits)) (asgn acc (instr vfadd acc p bits))
              # Same two roundings, same value: IEEE multiplication commutes.
              let (pN, qN) = if fB: (bN, aN) else: (aN, bN)
              let iVfmulOp = e.iVfmul   # not `e.iVfmul` itself: it would alias `var e`
              e.accUpdate(pN, iVfmulOp, [qN])
              let iVfaddOp = e.iVfadd   # not `e.iVfadd` itself: it would alias `var e`
              e.accUpdate(accN, iVfaddOp, [pN])
              result = accN
            elif fAcc:
              # (asgn acc (instr vfmla acc a b bits)) — in place, no copy
              e.b.openTag tid(AsgnTagId)
              e.b.addSymUse accN
              e.b.openTag tid(InstrTagId)
              e.b.addSymUse e.iVfmla
              e.b.addSymUse accN
              e.b.addSymUse aN
              e.b.addSymUse bN
              e.b.addIntLit int64(e.bits)
              e.b.closeTag()
              e.b.closeTag()
              result = accN
            else:
              let mulOp = e.iVfmul
              let mN = vecBin(e, mulOp, aN, bN)
              let addOp = e.iVfadd
              result = vecBin(e, addOp, mN, accN)
          else:
            var fL, fR = false
            let lN = vecEval(e, lhs, fL)
            let rN = vecEval(e, rhs, fR)
            let op = case kind
                     of AddC: e.iVfadd
                     of SubC: e.iVfsub
                     else: e.iVfmul
            result = vecBin(e, op, lN, rN)
      else:
        raiseAssert "vectorizer: unexpected lane tree"
  else:
    raiseAssert "vectorizer: unexpected lane leaf"

proc emitValues(e: var Emitter; first, last: int) =
  ## The value locals `first ..< last` of the current slot.
  for vi in first ..< last:
    let v = e.plan.values[vi]
    if v.patKey >= 0:
      e.valueVec[v.sym] = loadedPtr(e, e.patPtr.getOrQuit(v.patKey))
    else:
      var fresh = false
      e.intLanes = v.isInt
      let nm = vecEval(e, v.rhsCur, fresh)
      e.valueVec[v.sym] = nm

proc emitReductions(e: var Emitter; afterStore: bool) =
  ## The accumulator updates on one side of the store: each slot owns its own
  ## partial-sum local, so the unrolled slots carry independent dependency
  ## chains.
  let slot = e.slotOff div (e.vecBits div 8)
  for ri in 0 ..< e.plan.reductions.len:
    let r = e.plan.reductions[ri]
    if r.afterStore != afterStore: continue
    let t = r.treeCur
    e.intLanes = r.intSum
    if r.intSum and not r.widened:
      # acc += tree: the lanes are already the accumulator's width
      var fT = false
      let tN = vecEval(e, t, fT)
      let acc = e.accNames[ri][slot]
      let iVaddOp = e.iVadd     # not `e.iVadd` itself: it would alias `var e`
      e.accUpdate(acc, iVaddOp, [tN])
    elif r.intSum:
      # acc32 += vpadal16(acc32, vpair8(load)): pairwise-widen the loaded
      # lanes, then accumulate them into the 32-bit partial sum
      let leaf = stripConvs(t)
      var fL = false
      let vN = vecEval(e, leaf, fL)
      let tN = e.freshName("t")
      e.b.addVarDeclHead tN
      e.b.addF(e.vecBits)
      e.b.openTag tid(InstrTagId)
      e.b.addSymUse e.iVpair
      e.b.addSymUse vN
      e.b.closeTag()
      e.b.closeTag()                          # var
      let acc = e.accNames[ri][slot]
      let iVpadalOp = e.iVpadal     # not `e.iVpadal` itself: it would alias `var e`
      e.accUpdate(acc, iVpadalOp, [tN], 16)
    elif isMulTree(t):
      # acc += a*b, fused: (asgn acc (instr vfmla acc a b bits))
      var mc = sub(t)
      skipOptType mc
      let ma = mc
      skip mc
      let mb = mc
      var fA, fB = false
      let aN = vecEval(e, ma, fA)
      let bN = vecEval(e, mb, fB)
      let acc = e.accNames[ri][slot]
      if e.twoAddress and (fA or fB):
        # see `vecEval`'s fused multiply-add: multiply into the fresh load
        let (pN, qN) = if fB: (bN, aN) else: (aN, bN)
        let iVfmulOp = e.iVfmul   # not `e.iVfmul` itself: it would alias `var e`
        e.accUpdate(pN, iVfmulOp, [qN])
        let iVfaddOp = e.iVfadd   # not `e.iVfadd` itself: it would alias `var e`
        e.accUpdate(acc, iVfaddOp, [pN])
      else:
        let iVfmlaOp = e.iVfmla   # not `e.iVfmla` itself: it would alias `var e`
        e.accUpdate(acc, iVfmlaOp, [aN, bN])
    else:
      var fT = false
      let tN = vecEval(e, t, fT)
      let acc = e.accNames[ri][slot]
      let op = e.iVfadd
      e.accUpdate(acc, op, [tN])

proc emitSlot(e: var Emitter; byteOff: int) =
  ## One vector-width strip of the loop body: the values, the accumulator
  ## updates and the store at `byteOff`, in source order around the store. An
  ## unrolled iteration emits the slots SEQUENTIALLY (slot 0's store precedes
  ## slot 1's loads): correct because the `vecok` disjointness/identity
  ## guarantees make every same-iteration store range distinct from every load
  ## range except the same-address case, which reads its own slot's offset — and
  ## the OOO core overlaps the independent slots on its own. A slot's vector
  ## temps (loads and op temps) are dead at its end, and the planer's early-free
  ## returns their SIMD registers before the next slot's declarations — only
  ## the partial-sum accumulators outlive a slot.
  e.slotOff = byteOff
  for k in 0 ..< e.ptrs.len: e.ptrs[k].loadName = ""
  e.valueVec.clear()
  let valuesLen = e.plan.values.len
  let storeValue = if e.plan.hasStore: e.plan.storeValue else: valuesLen
  emitValues(e, 0, storeValue)
  emitReductions(e, afterStore = false)
  if e.plan.hasStore:
    var srcFresh = false
    let storeSrc = e.plan.storeSrc
    e.intLanes = e.plan.store.isInt
    let srcName = vecEval(e, storeSrc, srcFresh)
    e.b.openTag tid(InstrTagId)
    e.b.addSymUse e.iFstrq
    e.b.addSymUse e.ptrs[e.storePtr].name
    e.b.addIntLit int64(e.slotOff)
    e.b.addSymUse srcName
    e.b.closeTag()
    e.ptrs[e.storePtr].loadName = ""      # a later read sees the new element
    emitValues(e, storeValue, valuesLen)
    emitReductions(e, afterStore = true)

proc emitRunningPtrs(e: var Emitter) =
  ## The vector loop's running pointers, at the first covered iteration —
  ## the entry index inlined as an expression.
  for k in 0 ..< e.ptrs.len:
    e.b.addVarDeclHead e.ptrs[k].name
    e.b.openTag tid(PtrTagId)
    e.b.addElemType e.plan
    e.b.closeTag()
    e.b.addHaddrPatE(e.ptrs[k].baseCur, e.ptrs[k].idx, e.plan, tailIv,
                     e.ptrs[k].isAt)
    e.b.closeTag()                            # var

proc addPtrsApart(e: var Emitter; lo, hi: string) =
  ## `(le (addr (pat lo (sub n iv))) hi)`: the range starting at `lo`, with
  ## the iterations still to come, ends at or below `hi`. Pointers compare
  ## unsigned, and the end address is one `lea` off a register — no integer
  ## casts, which would each copy the pointer out of its home first.
  e.b.openTag tid(LeTagId)
  e.b.openTag tid(AddrTagId)
  e.b.openTag tid(PatTagId)
  e.b.addSymUse lo
  e.b.openTag tid(SubTagId)
  e.b.addI64()
  e.b.addBoundUse e.plan
  e.b.addIvUse e.plan
  e.b.closeTag()                              # sub
  e.b.closeTag()                              # pat
  e.b.closeTag()                              # addr
  e.b.addSymUse hi
  e.b.closeTag()                              # le

proc addVecBumps(e: var Emitter; step: int) =
  ## Advance every running pointer and the induction variable by `step`
  ## elements.
  for k in 0 ..< e.ptrs.len:
    e.b.openTag tid(AsgnTagId)
    e.b.addSymUse e.ptrs[k].name
    e.b.openTag tid(AddrTagId)
    e.b.openTag tid(PatTagId)
    e.b.addSymUse e.ptrs[k].name
    e.b.addIntLit int64(step)
    e.b.closeTag()
    e.b.closeTag()
    e.b.closeTag()
  e.b.openTag tid(AsgnTagId)
  e.b.addSymUse e.plan.ivSym
  e.b.openTag tid(AddTagId)
  e.b.addI64()
  e.b.addIvUse e.plan
  e.b.addIntLit int64(step)
  e.b.closeTag()
  e.b.closeTag()

proc emitVecLoop(e: var Emitter; unrollCount: int; once = false) =
  ## `once`: the caller knows at most one iteration remains (the single-width
  ## step after a 2x-unrolled loop), so the loop is a plain
  ## `if iv + VF - 1 < n: <slot>; bump` — no limit local, no back edge.
  ## Otherwise:
  ## ```
  ## var lim = n - (unroll*VF - 1)
  ## if iv < lim:
  ##   loop: <slots>; bump pointers; iv += unroll*VF; continue iv < lim
  ## ```
  ## Bottom-tested against a hoisted limit: the back edge is `add; cmp; jl`.
  ## The `while` form tested at the top, recomputing `iv + unroll*VF - 1`
  ## into a scratch register every iteration, and jumped back unconditionally:
  ## five control instructions per iteration where this has three — a lot
  ## next to a body of a few vector ops that, in a tiled kernel, runs only a
  ## handful of iterations per entry.
  let step = unrollCount * e.vf
  if once:
    e.b.openTag tid(IfTagId)
    e.b.openTag tid(ElifTagId)
    e.b.addRunCond(e.plan, step)
    e.b.openTag tid(StmtsTagId)
    for u in 0 ..< unrollCount:
      emitSlot(e, u * (e.vecBits div 8))
    e.addVecBumps(step)
    e.b.closeTag()                            # stmts
    e.b.closeTag()                            # elif
    e.b.closeTag()                            # if
    return
  let lim = e.freshName("lim")
  e.b.addVarDeclHead lim
  e.b.addI64()
  e.b.openTag tid(SubTagId)
  e.b.addI64()
  e.b.addBoundUse e.plan
  e.b.addIntLit int64(step - 1)
  e.b.closeTag()
  e.b.closeTag()                              # var
  template ivBelowLim() =
    e.b.openTag tid(LtTagId)
    e.b.addIvUse e.plan
    e.b.addSymUse lim
    e.b.closeTag()
  e.b.openTag tid(IfTagId)
  e.b.openTag tid(ElifTagId)
  ivBelowLim()
  e.b.openTag tid(StmtsTagId)
  e.b.openTag tid(LoopTagId)
  e.b.openTag tid(StmtsTagId)
  for u in 0 ..< unrollCount:
    emitSlot(e, u * (e.vecBits div 8))
  e.addVecBumps(step)
  e.b.openTag tid(ContinueTagId)
  ivBelowLim()
  e.b.closeTag()                              # continue
  e.b.closeTag()                              # stmts (vector body)
  e.b.closeTag()                              # loop
  e.b.closeTag()                              # stmts
  e.b.closeTag()                              # elif
  e.b.closeTag()                              # if

proc emitReplacement(c: var Context; plan0: LoopPlan; d: DetectedLoop;
                      keepGuard = false): TokenBuf =
  ## Build the whole replacement `(stmts …)` tree for the guarded loop `d`.
  ## `keepGuard`: the entry guard is not provably the loop's trip check, so it
  ## stays wrapped around the result (the vector block must not run where the
  ## scalar loop could not).
  var plan = plan0

  # ── a single-use value local that is a reduction's whole tree is inlined ──
  # (the hexer materializes `s += a[i]*b[i]` as `e = a*b; s += e`; inlining
  # exposes the mul to the fmla fusion and keeps the dead `e` out of the slot)
  for ri in 0 ..< plan.reductions.len:
    let t = plan.reductions[ri].treeCur
    if t.kind == Symbol:
      let vs = symId(t)
      var vi = -1
      for i in 0 ..< plan.values.len:
        if plan.values[i].sym == vs: vi = i
      if vi >= 0:
        var uses = 0
        for v in plan.values: countSymUses(v.rhsCur, vs, uses)
        if plan.hasStore: countSymUses(plan.storeSrc, vs, uses)
        for r in plan.reductions: countSymUses(r.treeCur, vs, uses)
        if uses == 1:
          let rhs = plan.values[vi].rhsCur   # read before the write: same `plan`
          plan.reductions[ri].treeCur = rhs
          for j in vi ..< plan.values.len - 1:
            let next = plan.values[j+1]
            plan.values[j] = next
          plan.values.setLen plan.values.len - 1
          if vi < plan.storeValue:
            # the value's loads stay before the store, so the sum joins them:
            # nothing else in the loop reads its accumulator
            dec plan.storeValue
            plan.reductions[ri].afterStore = false

  let vecBits = if c.wide: 256 else: 128
  template row(tag: string): string = vecTag(tag, c.wide) & "." & c.vecSuffix
  var e = Emitter(plan: plan, vf: vecBits div plan.elemBits,
                  bits: plan.elemBits,
                  tempCounter: c.tempCounter, twoAddress: c.twoAddress,
                  vecBits: vecBits,
                  iVzeroupper: (if c.wide: "vzeroupper." & c.vecSuffix else: ""),
                  iFldrq: row("fldrq"), iFstrq: row("fstrq"),
                  iVfadd: row("vfadd"), iVfsub: row("vfsub"),
                  iVfmul: row("vfmul"), iVfmla: row("vfmla"),
                  iVdup: row("vdup"), iVaddv: row("vaddv"),
                  iVpair: row("vpair8"), iVpadal: row("vpadal16"),
                  iVaddv32: row("vaddv32"), iVzero: row("vzero"),
                  iVadd: row("vaddi"), iVhadd: row("vhadd64"),
                  iVdupi: row("vdupi"),
                  storePtr: -1,
                  ptrOfAccess: initTable[SymId, int](),
                  patPtr: initTable[int, int](),
                  bcSyms: initTable[SymId, string](),
                  bcLits: initTable[int64, string](),
                  bcInts: initTable[int64, string](),
                  valueSet: initHashSet[SymId](),
                  valueVec: initTable[SymId, string]())
  e.b = createTokenBuf(256, c.orig[].pool, c.orig[].tags)

  # ── unique access points; map every access (loads + store) onto one ──
  for ai in 0 ..< plan.accesses.len:
    let acc = plan.accesses[ai]
    let k = uniquePtr(e, acc)
    case acc.kind
    of akPtrTemp:
      e.ptrOfAccess[acc.ptrSym] = k
    of akDirectPat:
      e.patPtr[acc.patKey] = k
  if plan.hasStore:
    case plan.store.kind
    of akPtrTemp:
      e.storePtr = e.ptrOfAccess.getOrQuit(plan.store.ptrSym)
    of akDirectPat:
      e.storePtr = uniquePtr(e, plan.store)

  # load usage + deref counts, for emitSlot and fmla in-place fusion
  for v in plan.values:
    if v.patKey >= 0:
      # defined by its load, which no lane tree contains
      let k = e.patPtr.getOrQuit(v.patKey)
      e.ptrs[k].hasLoad = true
      inc e.ptrs[k].derefCount
    else:
      scanLoads(e, v.rhsCur)
  if plan.hasStore: scanLoads(e, plan.storeSrc)
  for r in plan.reductions: scanLoads(e, r.treeCur)


  if keepGuard:
    e.b.openTag tid(IteTagId)
    e.b.addSubtree d.guard.childCursor
    e.b.openTag tid(StmtsTagId)
  e.b.openTag tid(StmtsTagId)
  let info = rawLineInfo(d.guard)
  if info.isValid: e.b.appendLineInfo info

  # ── the versioning block ──
  # Everything inside lives in a `(scope …)`: the lo/hi/worst-case index
  # temps are one-shot, and without the scope their register homes stay
  # claimed for the whole proc — enough to run the allocator dry in a
  # six-deep loop nest (mmTiled64).
  e.b.openTag tid(IfTagId)
  e.b.openTag tid(ElifTagId)
  e.b.addRunCond(plan, e.vf)
  e.b.openTag tid(StmtsTagId)
  e.b.openTag tid(ScopeTagId)

  # the hoisted guards' worst-case conditions, one nested `if` per condition,
  # then the runtime disjointness of every loading access point vs the
  # store's — a pure reduction has no store, so nothing to check (its
  # accumulators live in registers; `accSafeLocal` proved memory cannot
  # observe them)
  type CondSpec = object
    isDj: bool
    kind: GuardKind
    djPtr: int              # the loading access point (isDj)
    gidx: int               # guard's index slot (not isDj)
    lenCur: Cursor
  var conds: seq[CondSpec] = @[]
  for g in plan.guards:
    conds.add CondSpec(isDj: false, kind: g.kind, gidx: g.idx, lenCur: g.lenCur)
  for r in plan.reductions:
    if r.intSum and r.srcBits == 8:
      conds.add CondSpec(isDj: false, kind: gHeadroom, gidx: -1)
  for k in 0 ..< e.ptrs.len:
    if e.storePtr >= 0 and k != e.storePtr and e.ptrs[k].hasLoad:
      conds.add CondSpec(isDj: true, djPtr: k)
  # The nested chain `if C1: if C2: … <vector code>`, entered only when every
  # condition holds — no flag: a `bool` local per check (and one for the
  # verdict) used to hold a register across the whole check, and in a deep
  # nest (mmTiled64) they were spilled and reloaded on every entry. Every
  # worst-case index is an inlined expression: `lt` guards peak at the last
  # covered iteration (index = inv + (n-1)), `le 0` guards at the first
  # (index = inv + iv).
  var ptrsDeclared = false
  for spec in conds:
    if spec.isDj and not ptrsDeclared:
      e.emitRunningPtrs()
      ptrsDeclared = true
    e.b.openTag tid(IfTagId)
    e.b.openTag tid(ElifTagId)
    if spec.isDj:
      # A[lo..hi) and S[lo..hi) are disjoint: pA + span <= pS or
      # pS + span <= pA, with the running pointers already at `lo` and
      # span = (n - iv) * elemSize. Phrased on the pointers the vector loop
      # needs anyway, the test costs two adds and two compares instead of
      # recomputing four addresses from their bases and indexes.
      let pk = e.ptrs[spec.djPtr].name
      let ps = e.ptrs[e.storePtr].name
      e.b.openTag tid(OrTagId)
      e.addPtrsApart(pk, ps)
      e.addPtrsApart(ps, pk)
      e.b.closeTag()
    elif spec.kind == gHeadroom:
      # `n <= iv + HeadroomBytes`: every byte the vector loop covers fits the
      # u32 partial-sum lanes (see `HeadroomBytes`)
      e.b.openTag tid(LeTagId)
      e.b.addBoundUse plan
      e.b.openTag tid(AddTagId)
      e.b.addI64()
      e.b.addIvUse plan
      e.b.addIntLit HeadroomBytes
      e.b.closeTag()
      e.b.closeTag()
    elif spec.kind == gLtLen:
      e.b.openTag tid(LtTagId)
      e.b.addIdxExpr(plan.indexes[spec.gidx], plan, tailBoundMinus1)
      e.b.addSubtree spec.lenCur
      e.b.closeTag()
    else:
      e.b.openTag tid(LeTagId)
      e.b.addIntLit 0
      e.b.addIdxExpr(plan.indexes[spec.gidx], plan, tailIv)
      e.b.closeTag()
    e.b.openTag tid(StmtsTagId)
  # ── every check passed: preamble + vector loop ──
  e.b.openTag tid(ScopeTagId)
  if not ptrsDeclared: e.emitRunningPtrs()

  # broadcasts for the invariant scalar / literal leaves
  for v in plan.values: e.valueSet.incl v.sym
  for v in plan.values:
    e.intLanes = v.isInt
    if v.patKey < 0: collectBroadcasts(e, v.rhsCur)
  e.intLanes = plan.store.isInt
  if plan.hasStore: collectBroadcasts(e, plan.storeSrc)
  for r in plan.reductions:
    e.intLanes = r.intSum
    collectBroadcasts(e, r.treeCur)

  # partial-sum names up front — the dry-run slot below references slot 0's
  for ri in 0 ..< plan.reductions.len:
    e.accNames.add [e.freshName("acc"), e.freshName("acc")]

  # ── unroll decision, from exact per-slot register pressure ──
  # Dry-run one slot into a throwaway buffer: every `(f 128)` local a slot
  # mints (loads and op temps alike) goes through `freshName`, so the counter
  # delta is the slot's vector-local count — no duplicate of the fusion logic
  # to keep in sync. Vector locals home in the callee-saved SIMD pool
  # (v8–v15, 8 wide); unroll only when two slots plus the broadcasts leave
  # headroom for the proc's scalar float locals, since a vec local that fails
  # to get a register home is a loud compile error by design.
  var perSlot = 0
  block:
    var scratch = createTokenBuf(64, c.orig[].pool, c.orig[].tags)
    swap(e.b, scratch)
    let before = e.tempCounter
    emitSlot(e, 0)
    perSlot = e.tempCounter - before
    swap(e.b, scratch)                        # scratch (and its decls) discarded

  # a partial-sum local is loop-live like a broadcast, one per slot in use
  # a widened integer partial sum has no lane-merge op yet (its lanes are
  # u32, not the loop's own); same-width integer sums merge with `vaddi`
  var anyWidened = false
  for r in plan.reductions: anyWidened = anyWidened or (r.intSum and r.widened)
  e.unrolled = 2 * perSlot + e.bcSyms.len + e.bcLits.len + e.bcInts.len +
               2 * plan.reductions.len <= 6 and not anyWidened
  for ri in 0 ..< plan.reductions.len:
    # Copy the names out of `e` first: passing `e.accNames[…]` alongside a
    # mutable `e` aliases the two.
    let acc0 = e.accNames[ri][0]
    let acc1 = e.accNames[ri][1]
    e.addAccDecl(acc0, plan.reductions[ri].intSum)
    if e.unrolled: e.addAccDecl(acc1, plan.reductions[ri].intSum)
  if e.unrolled:
    emitVecLoop(e, 2)
  # the single-width loop: the main loop when not unrolled, the ≤1-iteration
  # mid-remainder when unrolled
  emitVecLoop(e, 1, once = e.unrolled)

  # fold each reduction's lanes into its scalar, once:
  # `(asgn S (add (f W) S (instr vaddv acc bits)))`
  for ri in 0 ..< plan.reductions.len:
    let r = plan.reductions[ri]
    if e.unrolled:
      let acc0 = e.accNames[ri][0]
      let acc1 = e.accNames[ri][1]
      let op = if r.intSum: e.iVadd else: e.iVfadd
      e.accUpdate(acc0, op, [acc1])
    if r.intSum:
      # `(asgn S (add (i W) S (conv (i W) (instr vaddv32 acc))))`; at 32 bits
      # the addv already has the accumulator's width and no conv is needed
      e.b.openTag tid(AsgnTagId)
      e.b.addSymUse r.sym
      e.b.openTag tid(AddTagId)
      e.b.addInt(tid(ITagId), r.accBits)
      e.b.addSymUse r.sym
      if r.accBits != 32:
        e.b.openTag tid(ConvTagId)
        e.b.addInt(tid(ITagId), r.accBits)
      e.b.openTag tid(InstrTagId)
      e.b.addSymUse(if r.widened: e.iVaddv32 else: e.iVhadd)
      e.b.addSymUse e.accNames[ri][0]
      e.b.closeTag()                          # instr
      if r.accBits != 32:
        e.b.closeTag()                        # conv
      e.b.closeTag()                          # add
      e.b.closeTag()                          # asgn
    else:
      e.b.openTag tid(AsgnTagId)
      e.b.addSymUse plan.reductions[ri].sym
      e.b.openTag tid(AddTagId)
      e.b.addF(e.bits)
      e.b.addSymUse plan.reductions[ri].sym
      e.b.openTag tid(InstrTagId)
      e.b.addSymUse e.iVaddv
      e.b.addSymUse e.accNames[ri][0]
      e.b.addIntLit int64(e.bits)
      e.b.closeTag()                          # instr
      e.b.closeTag()                          # add
      e.b.closeTag()                          # asgn

  if e.iVzeroupper.len > 0:
    # Every 256-bit local is dead here (the lane sums above were the last
    # reads), so clearing the upper halves loses nothing — and the scalar
    # code after the loop runs legacy-SSE encodings, which pay a transition
    # penalty (or a false dependency) while any upper half is dirty.
    e.b.openTag tid(InstrTagId)
    e.b.addSymUse e.iVzeroupper
    e.b.closeTag()

  e.b.closeTag()                              # scope (vector code)
  for spec in conds:
    e.b.closeTag()                            # stmts
    e.b.closeTag()                            # elif
    e.b.closeTag()                            # if
  e.b.closeTag()                              # scope
  e.b.closeTag()                              # stmts (versioning block)
  e.b.closeTag()                              # elif
  e.b.closeTag()                              # if (runnable check)

  # the original loop: remainder + fallback, untouched. It tests at its end,
  # so it is guarded again, by its own back-edge test: the original guard may
  # read the counter's entry value instead (copy propagation substitutes it).
  e.b.openTag tid(IteTagId)
  e.b.addSubtree d.cond
  e.b.openTag tid(StmtsTagId)
  e.b.addSubtree d.loop
  e.b.closeTag()                              # stmts
  e.b.addDotToken()
  e.b.closeTag()                              # ite

  e.b.closeTag()                              # the replacement (stmts …)
  if keepGuard:
    e.b.closeTag()                            # stmts (guarded)
    e.b.addDotToken()
    e.b.closeTag()                            # ite
  c.tempCounter = e.tempCounter
  result = createTokenBuf(0, c.orig[].pool, c.orig[].tags)
  swap(result, e.b)

# ── main traversal ──────────────────────────────────────────────────────────

proc containsSub(n: Cursor): bool =
  ## Any `sub` anywhere in the loop. Checked before planning rather than inside
  ## the lane-tree predicates: a refusal has to leave the original loop exactly
  ## as it was, and the cheapest place to be sure of that is before a plan
  ## exists. Coarse on purpose — an index computation's `sub` also blocks the
  ## loop — which only costs a vectorization on the target that cannot lower it.
  if n.kind != TagLit: return false
  if n.exprKind == SubC: return true
  var it = n
  it.loopInto:
    if containsSub(it): return true
    skip it
  result = false

proc registerDecl(c: var Context; n: Cursor) =
  ## Record a body-local declaration in typenav's proc scope so symbols the
  ## vectorizer needs for width inference (`v` in `dst[i] = v`) resolve there.
  ## Body symbol ids are unique, so a flat registration needs no nested scopes.
  var probe = n.childCursor
  let name = probe
  skip probe                                 # name
  if not probe.hasMore: return
  skip probe                                 # pragmas
  if not probe.hasMore: return
  let typ = probe
  if name.kind == SymbolDef and typ.kind != DotToken:
    c.m[].registerLocal(name.symId, typ)

proc containsLoop(n: Cursor): bool =
  if n.kind != TagLit: return false
  if n.stmtKind in {LoopS, WhileS}: return true
  var it = n.childCursor
  while it.hasMore:
    if containsLoop(it): return true
    skip it
  result = false

const
  MaxSplitDepth = 2     ## conditions one loop is split on: at most 4 copies
  MaxSplitTests = 4     ## conditions tried per loop before giving up

proc vectorizeCopies(c: var Context; copies: var TokenBuf; depth: int): bool

proc vectorizeLoop(c: var Context; src: ptr TokenBuf; n: Cursor; depth: int;
                   dest: var TokenBuf): bool =
  ## Vectorize the guarded loop `n`, which lives in `src`, into `dest`. A loop
  ## that does not match is split on an invariant condition (unswitched) when
  ## that makes at least one of the copies vectorizable; the other copy stays
  ## scalar. Splitting pays then whatever the test costs, so
  ## `runUnswitch`'s cost rule is not asked.
  result = false
  var d = detectGuardedLoop(n)
  var keepGuard = false
  if d.kind == NoLoop:
    # an entry guard not provably the loop's own trip check: match the
    # loop anyway, and keep the guard around the result
    d = detectEntryLoop(n)
    keepGuard = d.kind != NoLoop
  if d.kind != NoLoop:
    var plan = LoopPlan()
    if (c.allowSub or not containsSub(d.loop)) and matchLoop(c, d, plan):
      dest = emitReplacement(c, plan, d, keepGuard)
      result = true
    elif c.split and depth < MaxSplitDepth and
         subtreeSpan(src, d.loop) <= MaxUnswitchSpan and
         not containsLoop(d.loop.childCursor):
      var u = Unswitcher(orig: src, counter: c.minted, procAddrTaken: c.addrTaken)
      let tests = distinctTests(u, d.loop)
      var t = 0
      while not result and t < min(tests.len, MaxSplitTests):
        var copies = splitGuardedLoop(u, n, d.loop, tests[t])
        c.minted = u.counter
        result = vectorizeCopies(c, copies, depth + 1)
        if result: dest = ensureMove(copies)
        u.counter = c.minted
        inc t

proc vectorizeCopies(c: var Context; copies: var TokenBuf; depth: int): bool =
  ## `copies` is what `splitGuardedLoop` built. Vectorize what matches; false
  ## (and `copies` unchanged) when neither does.
  var ps = initPatchset(addr copies)
  var first = createTokenBuf(0, copies.pool, copies.tags)
  var second = createTokenBuf(0, copies.pool, copies.tags)
  var arm = cursorAt(copies, 0).childCursor
  skip arm                                    # the condition
  let guard1 = arm.childCursor
  skip arm
  let guard2 = arm.childCursor
  let ok1 = vectorizeLoop(c, addr copies, guard1, depth, first)
  if ok1: ps.addSubst(cursorToPosition(copies, guard1), cursorAt(first, 0))
  let ok2 = vectorizeLoop(c, addr copies, guard2, depth, second)
  if ok2: ps.addSubst(cursorToPosition(copies, guard2), cursorAt(second, 0))
  result = ok1 or ok2
  if result:
    var patched = ps.apply()
    copies = ensureMove(patched)

proc tr(c: var Context; n: var Cursor) =
  if not n.hasMore: return
  if n.kind != TagLit:
    inc n
    return
  if n.stmtKind in {VarS, GvarS, TvarS, ConstS}:
    registerDecl(c, n)
  var matched = false
  if n.stmtKind == IteS:
    var nb = createTokenBuf(0, c.orig[].pool, c.orig[].tags)
    if vectorizeLoop(c, c.orig, n, 0, nb):
      let pos = cursorToPosition(c.orig[], n)
      let idx = c.synth.len
      c.synth.add ensureMove(nb)
      c.patchset.addSubst(pos, cursorAt(c.synth[idx], 0))
      c.vectorized = true
      skip n                              # matched: body has no inner loops
      matched = true
  if not matched:
    n.loopInto:
      tr(c, n)

# ── public entry ────────────────────────────────────────────────────────────

const VecIntrinsics* = [
  ("fldrq", 2), ("fstrq", 3), ("vfadd", 3), ("vfsub", 3), ("vfmul", 3),
  ("vfmla", 4), ("vdup", 2), ("vaddv", 2),
  # integer lanes: add and broadcast
  ("vaddi", 3), ("vdupi", 1),
  # integer sums (A64): pairwise widen, widen-accumulate, horizontal u32 add,
  # an all-zero lane start and a horizontal 64-bit add
  ("vpair8", 1), ("vpadal16", 2), ("vaddv32", 1), ("vzero", 0), ("vhadd64", 1)]

func hasWideRow(base: string): bool =
  ## The integer rows have no 256-bit twin.
  base notin ["vpair8", "vpadal16", "vaddv32", "vzero", "vaddi", "vhadd64", "vdupi"]

proc addVecIntrinsicDecls*(dest: var TokenBuf; vecSuffix: string; wide = false) =
  ## The `{.instruction.}` declarations the emitted `(instr …)` applications
  ## name: declaration-only (body `.`), appended once per module that
  ## vectorized anything. The names are `<tag>.<vecSuffix>`; the pragma string
  ## is the tag, which is what actually selects the row.
  let vbits = if wide: 256 else: 128
  for (base, arity) in VecIntrinsics:
    if wide and not hasWideRow(base): continue
    let tag = vecTag(base, wide)
    dest.openTag tid(ProcTagId)
    dest.addSymDef tag & "." & vecSuffix
    dest.openTag tid(ParamsTagId)
    for i in 0 ..< arity:
      dest.openTag tid(ParamTagId)
      dest.addSymDef "a" & $i & "." & tag & "." & vecSuffix
      dest.addDotToken()
      # parameter types: ptr for the address, (i 64) for offsets/lane-bits,
      # (f 128) for vector values, (f 64) for `vdup`'s scalar
      if (base == "fldrq" or base == "fstrq") and i == 0:
        dest.openTag tid(PtrTagId)
        dest.openTag tid(FTagId)
        dest.addIntLit 64
        dest.closeTag()
        dest.closeTag()
      elif base == "vdup" and i == 0:
        dest.openTag tid(FTagId)
        dest.addIntLit 64
        dest.closeTag()
      elif (base == "fstrq" and i == 2):
        dest.openTag tid(FTagId)
        dest.addIntLit vbits
        dest.closeTag()
      elif (base in ["vfadd", "vfsub", "vfmul", "vaddi"] and i < 2) or
           (base == "vfmla" and i < 3) or (base == "vaddv" and i == 0) or
           (base in ["vpair8", "vaddv32", "vhadd64"] and i == 0) or
           (base == "vpadal16" and i < 2):
        dest.openTag tid(FTagId)
        dest.addIntLit vbits
        dest.closeTag()
      else:
        dest.openTag tid(ITagId)
        dest.addIntLit 64
        dest.closeTag()
      dest.closeTag()                         # param
    dest.closeTag()                           # params
    if base == "fstrq":
      dest.addDotToken()                      # void result
    elif base == "vaddv32":
      dest.openTag tid(UTagId)
      dest.addIntLit 32
      dest.closeTag()
    elif base == "vhadd64":
      dest.openTag tid(UTagId)
      dest.addIntLit 64
      dest.closeTag()
    else:
      dest.openTag tid(FTagId)
      # `vaddv` is the one row that produces a scalar (the lane sum)
      dest.addIntLit (if base == "vaddv": 64 else: vbits)
      dest.closeTag()
    dest.openTag tid(PragmasTagId)
    dest.openTag tid(InstructionTagId)
    dest.addStrLit tag
    dest.closeTag()
    dest.closeTag()                           # pragmas
    dest.addDotToken()                        # no body
    dest.closeTag()                           # proc
  if wide:
    # `(proc :vzeroupper.S (params) . (pragmas (instruction "vzeroupper")) .)`
    dest.openTag tid(ProcTagId)
    dest.addSymDef "vzeroupper." & vecSuffix
    dest.openTag tid(ParamsTagId)
    dest.closeTag()
    dest.addDotToken()
    dest.openTag tid(PragmasTagId)
    dest.openTag tid(InstructionTagId)
    dest.addStrLit "vzeroupper"
    dest.closeTag()
    dest.closeTag()
    dest.addDotToken()
    dest.closeTag()

type
  LoopOpts* = object
    ## What `runLoopOpts` did, and the options it runs under.
    vecSuffix*: string      ## suffix of the module-level intrinsic decls
    vecMode*: VecMode       ## `vecOff`: only unswitch
    unswitch*: bool         ## `false`: neither split nor unswitch
    params*: Cursor         ## the proc's parameter list, `default(Cursor)` if unknown
    vectorized*: bool       ## out: the module needs `addVecIntrinsicDecls`

proc vectorizeInnermost(buf: var TokenBuf; m: var MainModule; o: var LoopOpts;
                        minted: var int) =
  ## `m` is the typenav context; the caller's current scope must already hold
  ## the proc's params. The body locals this registers point into `buf`, so
  ## they live in a scope of its own that is closed before `buf` is replaced.
  var ctx = createContext(addr buf, o.vecSuffix, addr m, allowSub = true,
                          twoAddress = o.vecMode == vecSse,
                          wide = o.vecMode == vecAvx2)
  ctx.split = o.unswitch
  ctx.facts = gatherFacts(buf, o.params, addr m)
  ctx.minted = minted
  if o.unswitch: collectAddrTaken(beginRead(buf), ctx.addrTaken)
  m.openScope()
  var n = beginRead(buf)
  tr(ctx, n)
  endRead n
  m.closeScope()
  minted = ctx.minted
  if not ctx.patchset.isEmpty:
    var newBuf = ctx.patchset.apply()
    buf = ensureMove(newBuf)
  o.vectorized = ctx.vectorized

proc runLoopOpts*(buf: var TokenBuf; m: ptr MainModule; o: var LoopOpts): bool =
  ## Vectorization and unswitching of one proc body, inside out:
  ##
  ## 1. Every innermost guarded loop is vectorized, split on an invariant
  ##    condition first when that is what it takes (`vectorizeLoop`).
  ## 2. Every other loop is unswitched when the test is worth hoisting on its
  ##    own (`runUnswitch`). It comes second because the conditions that guard
  ##    a vector loop are invariant in the loop around it more often than not.
  ##
  ## Returns whether the body changed. Vectorizing needs the type context `m`;
  ## without one only the second step runs.
  var minted = 0
  if m != nil and o.vecMode != vecOff:
    vectorizeInnermost(buf, m[], o, minted)
  result = o.vectorized
  if o.unswitch and runUnswitch(buf, minted) > 0: result = true

# ── self-tests ──────────────────────────────────────────────────────────────

when isMainModule:
  import std / strutils

  proc parse(src: string): TokenBuf =
    parseFromBuffer(src, "M", 100, sharedTags = createLengTagPool())

  proc collectFree(n: Cursor; defs, uses: var HashSet[SymId]) =
    case n.kind
    of SymbolDef: defs.incl symId(n)
    of Symbol: uses.incl symId(n)
    of TagLit:
      var c = n
      c.loopInto:
        collectFree(c, defs, uses)
        skip c
    else: discard

  proc freeSymsAsParams(buf: var TokenBuf): TokenBuf =
    ## A standalone test body mentions its inputs (`n.0`, `flag.0`, …) without
    ## declaring them: read them as the params of the proc the body belongs
    ## to, which is what they would be in real code.
    var defs, uses = initHashSet[SymId]()
    collectFree(beginRead(buf), defs, uses)
    result = createTokenBuf(16, buf.pool, buf.tags)
    result.openTag tid(ParamsTagId)
    for u in uses:
      if u notin defs:
        result.openTag tid(ParamTagId)
        result.addSymDef u
        result.addDotToken()                  # pragmas
        result.addDotToken()                  # type: the facts do not need one
        result.closeTag()
    result.closeTag()

  proc runSelfTest(buf: var TokenBuf; wide = false): bool =
    ## A standalone test has only the body buffer: give it an empty type
    ## context in the same pools; `tr` registers the body locals as usual.
    var m = MainModule(pool: buf.pool, tags: buf.tags,
                       builtinTypes: initTable[string, Cursor](),
                       current: TypeScope(locals: initTable[SymId, Cursor]()))
    var params = freeSymsAsParams(buf)
    var o = LoopOpts(vecSuffix: "vec.M", unswitch: true,
                     vecMode: if wide: vecAvx2 else: vecNeon,
                     params: beginRead(params))
    discard runLoopOpts(buf, addr m, o)
    result = o.vectorized

  proc splitLoop(cond, thenVal, elseVal: string; guard = "(lt i.0 n.0)"): string =
    ## `if COND: dst[i] = THENVAL else: dst[i] = ELSEVAL` over `dst`, `src`.
    "(stmts (var :k.0 . (f 64) 2.0) (var :dst.0 . (aptr (f 64)) .) " &
      "(var :src.0 . (aptr (f 64)) .) (var :i.0 . (i 64) 0) " &
      "(ite " & guard & " (stmts (loop (stmts " &
      "(ite " & cond & " (stmts (asgn (pat dst.0 i.0) " & thenVal & ")) " &
      "(stmts (asgn (pat dst.0 i.0) " & elseVal & "))) " &
      "(asgn i.0 (add (i 64) i.0 1)) (continue (lt i.0 n.0))))) .))"

  block split_on_cheap_flag:
    # A bare flag is not worth unswitching for its own sake, but both copies
    # vectorize.
    var b = parse(splitLoop("flag.0", "(mul (f 64) (pat src.0 i.0) k.0)",
                            "(add (f 64) (pat src.0 i.0) k.0)"))
    doAssert runSelfTest(b)
    let got = toString(b)
    doAssert "(instr vfmul.vec.M" in got and "(instr vfadd.vec.M" in got, got
    doAssert got.count("flag.0") == 1, got

  block split_leaves_the_other_copy_scalar:
    var b = parse(splitLoop("flag.0", "(mul (f 64) (pat src.0 i.0) k.0)",
                            "(div (f 64) (pat src.0 i.0) k.0)"))
    doAssert runSelfTest(b)
    let got = toString(b)
    doAssert "(instr vfmul.vec.M" in got and got.count("flag.0") == 1, got

  block no_split_when_nothing_vectorizes:
    let src = splitLoop("flag.0", "(div (f 64) (pat src.0 i.0) k.0)",
                        "(div (f 64) k.0 (pat src.0 i.0))")
    var b = parse(src)
    doAssert not runSelfTest(b)
    var orig = parse(src)
    doAssert toString(b) == toString(orig)

  block foreign_guard_kept:
    # the entry guard is not the loop's own test: its condition, not the whole
    # `ite`, wraps the result
    var b = parse(splitLoop("flag.0", "(mul (f 64) (pat src.0 i.0) k.0)",
                            "k.0", guard = "(lt 0 n.0)"))
    doAssert runSelfTest(b)
    let got = toString(b)
    let flat = got.splitWhitespace().join(" ")
    doAssert "(ite (lt 0 n.0)" in flat and "(ite (ite" notin flat, got

  block split_string_sum:
    # an inlined `s[i]`: the test reads a temp of the loop, and the temp must
    # not survive in the copies, where the matcher would trip over it
    var b = parse("(stmts (var :r.0 . (i 64) 0) (var :i.0 . (i 64) 0) " &
      "(ite (lt i.0 n.0) (stmts (loop (stmts (scope " &
      "(var :c.0 . (c 8) .) (var :x.0 . (i 64) .) " &
      "(asgn x.0 (conv (i 64) (bitand (u 64) (dot s.0 bytes.0 0) 255u))) " &
      "(ite (lt 14 x.0) " &
      "(stmts (asgn c.0 (pat (dot (deref (dot s.0 more.0 0)) data.0 0) i.0))) " &
      "(stmts (asgn c.0 (pat (cast (aptr (c 8)) (addr (dot s.0 bytes.0 0))) i.0)))) " &
      "(asgn r.0 (add (i 64) r.0 (conv (i 64) c.0)))) " &
      "(asgn i.0 (add (i 64) i.0 1)) (continue (lt i.0 n.0))))) .))")
    doAssert runSelfTest(b)
    let got = toString(b)
    doAssert got.count("(instr vpadal16.vec.M") == 1, got
    doAssert got.count("x.0") == 0, got

  block simple_axpy:
    # a[i] = a[i] + s * b[i] — the mmIkj inner-loop shape, distilled
    var buf = parse("""
(stmts
 (ite (lt i.0 n.0) (stmts (loop
  (stmts
   (var :p.0 . (ptr (f 64)) .)
   (var :ix.0 . (i 64) (add (i 64) k.0 i.0))
   (ite (not (lt ix.0 (dot b.0 len.0 0))) (stmts (call panic.0)) .)
   (ite (not (le 0 ix.0)) (stmts (call panic.0)) .)
   (asgn p.0 (haddr (pat (dot b.0 data.0 0) ix.0)))
   (var :q.0 . (ptr (f 64)) .)
   (var :ix.1 . (i 64) (add (i 64) j.0 i.0))
   (asgn q.0 (haddr (pat (dot (deref a.0) data.0 0) ix.1)))
   (var :e.0 . (f 64) (add (f 64) (deref q.0) (mul (f 64) s.0 (deref p.0))))
   (var :ix.2 . (i 64) (add (i 64) j.0 i.0))
   (asgn (pat (dot (deref a.0) data.0 0) ix.2) e.0)
   (asgn i.0 (add (i 64) i.0 1))
   (continue (lt i.0 n.0))))) .))""")
    doAssert runSelfTest(buf)
    let s = toString(buf)
    doAssert s.contains("(instr fldrq.vec.M"), s
    doAssert s.contains("(instr vfmla.vec.M") or s.contains("vfmla.vec.M"), s
    doAssert s.contains("(instr fstrq.vec.M"), s
    doAssert s.contains("(instr vdup.vec.M"), s
    # 2 vec locals per slot + 1 broadcast fits the pool → 2x-unrolled main
    # loop + single-width mid-remainder + the scalar original
    doAssert s.count("(while") == 0 and s.count("(loop") == 2,
      "unrolled loop + single-width loop + scalar remainder expected: " & s
    # unrolled: 2 slots x 2 loads + mid-loop 2 loads = 6; slot 1 loads at +16
    doAssert s.count("(instr fldrq.vec.M") == 6, s
    doAssert s.count("(instr fstrq.vec.M") == 3, s
    # the disjointness check exists (b vs a ranges)
    doAssert s.contains("(or"), s

  block array_at_access:
    # `a[i]` on an array lvalue is `(at (deref a) (conv (i -1) i))` - an `at`
    # access over an invariant base, with the index converted to the platform
    # int. A copy loop through it, as a whole-array assignment leaves it.
    var buf = parse("""
(stmts
 (ite (lt i.0 n.0) (stmts (loop
  (stmts
   (var :e.0 . (f 64) (at (deref a.0) (conv (i -1) i.0)))
   (asgn (at (deref b.0) (conv (i -1) i.0)) e.0)
   (asgn i.0 (add (i 64) i.0 1))
   (continue (lt i.0 n.0))))) .))""")
    doAssert runSelfTest(buf)
    let s = toString(buf)
    doAssert s.contains("(instr fldrq.vec.M"), s
    doAssert s.contains("(instr fstrq.vec.M"), s
    # the running pointers keep the array tag (`at`, not a synthesized `pat`)
    # and the index drops its conversion to the platform int
    let flat = s.replace(" ", "").replace("\n", "")
    doAssert flat.contains("(haddr(at(derefa.0)i.0))"), s
    doAssert flat.contains("(haddr(at(derefb.0)i.0))"), s

  block converted_index:
    # `a[int(uint8(i))]` is another element than `a[i]` once `i` leaves the
    # narrow type, so that loop stays scalar; `a[uint(i)]` is the same element.
    template sumOver(conv: string): string = """
(stmts
 (var :s.0 . (f 64) 0.0)
 (ite (lt i.0 n.0) (stmts (loop
  (stmts
   (asgn s.0 (add (f 64) s.0 (at (deref a.0) """ & conv & """)))
   (asgn i.0 (add (i 64) i.0 1))
   (continue (lt i.0 n.0))))) .))"""
    for narrow in ["(conv (u -1) (conv (u 8) i.0))",
                   "(conv (i -1) (conv (i 32) i.0))",
                   "(conv (i 64) (conv (f 64) i.0))",
                   "(conv (i -1) (conv (u 8) (add (i 64) i.0 1)))"]:
      var buf = parse(sumOver(narrow))
      doAssert not runSelfTest(buf), narrow
    for same in ["i.0", "(conv (u -1) (conv (u 64) i.0))",
                 "(conv (i -1) (add (i 64) i.0 1))"]:
      var buf = parse(sumOver(same))
      doAssert runSelfTest(buf), same

  block unsigned_guard:
    # `uint(i) < len` also fails for a negative `i`: the vector path, which
    # compares signed, needs the counter to start at 0 or later.
    var buf = parse("""
(stmts
 (var :s.0 . (f 64) 0.0)
 (ite (lt i.0 n.0) (stmts (loop
  (stmts
   (ite (not (lt (conv (u 64) i.0) len.0)) (stmts (call panic.0)) .)
   (asgn s.0 (add (f 64) s.0 (pat a.0 i.0)))
   (asgn i.0 (add (i 64) i.0 1))
   (continue (lt i.0 n.0))))) .))""")
    doAssert runSelfTest(buf)
    let s = toString(buf)
    doAssert s.replace(" ", "").replace("\n", "").contains("(le0i.0)"), s

  block axpy_avx2:
    # the same axpy on the 256-bit rows (`--cpu:amd64 --cpuPreset:x86-64-v3`): 4 doubles a vector,
    # slot 1 at +32, a real fused `vfmlay`, and `vzeroupper` closing the region
    var buf = parse("""
(stmts
 (ite (lt i.0 n.0) (stmts (loop
  (stmts
   (var :p.0 . (ptr (f 64)) .)
   (asgn p.0 (haddr (pat (dot b.0 data.0 0) (add (i 64) k.0 i.0))))
   (var :q.0 . (ptr (f 64)) .)
   (asgn q.0 (haddr (pat (dot (deref a.0) data.0 0) (add (i 64) j.0 i.0))))
   (var :e.0 . (f 64) (add (f 64) (deref q.0) (mul (f 64) s.0 (deref p.0))))
   (asgn (pat (dot (deref a.0) data.0 0) (add (i 64) j.0 i.0)) e.0)
   (asgn i.0 (add (i 64) i.0 1))
   (continue (lt i.0 n.0))))) .))""")
    doAssert runSelfTest(buf, wide = true)
    let s = toString(buf)
    doAssert s.contains("(instr vfmlay.vec.M"), s
    doAssert s.contains("(instr vdupy.vec.M"), s
    doAssert s.count("(instr fldry.vec.M") == 6, s
    doAssert s.count("(instr fstry.vec.M") == 3, s
    doAssert s.contains("(f 256)") and not s.contains("(f 128)"), s
    doAssert s.contains("fldry.vec.M vec.p.") and s.contains(" 32)"), s
    doAssert s.count("(instr vzeroupper.vec.M)") == 1, s
    doAssert not s.contains("fldrq") and not s.contains("vfmla.vec"), s
    # every declared row exists: an unknown `{.instruction.}` is a proc without
    # a body to the backend
    var decls = createTokenBuf(64, buf.pool, buf.tags)
    addVecIntrinsicDecls(decls, "vec.M", wide = true)
    let ds = toString(decls)
    doAssert ds.contains("vaddvy.vec.M") and not ds.contains("vpair8"), ds
    # iv + (4-1) < n gates the single-width loop: VF is 4 doubles now
    doAssert s.contains("(add (i 64) i.0 3)") or s.contains("(add\n"), s

  block inline_indexes:
    # the same loop as the inliner leaves it: the index arguments substituted
    # into the accessors, so no index locals — `(add (i 64) k.0 i.0)` inline
    var buf = parse("""
(stmts
 (ite (lt i.0 n.0) (stmts (loop
  (stmts
   (var :p.0 . (ptr (f 64)) .)
   (ite (not (lt (add (i 64) k.0 i.0) (dot b.0 len.0 0))) (stmts (call panic.0)) .)
   (asgn p.0 (haddr (pat (dot b.0 data.0 0) (add (i 64) k.0 i.0))))
   (var :q.0 . (ptr (f 64)) .)
   (asgn q.0 (haddr (pat (dot (deref a.0) data.0 0) (add (i 64) j.0 i.0))))
   (var :e.0 . (f 64) (add (f 64) (deref q.0) (mul (f 64) s.0 (deref p.0))))
   (asgn (pat (dot (deref a.0) data.0 0) (add (i 64) j.0 i.0)) e.0)
   (asgn i.0 (add (i 64) i.0 1))
   (continue (lt i.0 n.0))))) .))""")
    doAssert runSelfTest(buf)
    let s = toString(buf)
    doAssert s.contains("(instr vfmla.vec.M"), s
    doAssert s.contains("(or"), s

  block store_of_literal:
    # the zeroing loop: c[i] = 0.0
    var buf = parse("""
(stmts
 (ite (lt i.0 n.0) (stmts (loop
  (stmts
   (var :ix.0 . (i 64) i.0)
   (if (elif (not (lt ix.0 (dot (deref c.0) len.0 0))) (stmts (call panic.0))))
   (asgn (pat (dot (deref c.0) data.0 0) ix.0) 0.0)
   (asgn i.0 (add (i 64) i.0 1))
   (continue (lt i.0 n.0))))) .))""")
    doAssert runSelfTest(buf)
    let s = toString(buf)
    doAssert s.contains("(instr vdup.vec.M"), s
    doAssert s.contains("(instr fstrq.vec.M"), s
    doAssert not s.contains("fldrq"), "no loads expected: " & s
    # zero per-slot locals → unrolls: 2 stores in the main loop + 1 in the mid
    doAssert s.count("(instr fstrq.vec.M") == 3, s
    doAssert s.count("(while") == 0 and s.count("(loop") == 2, s

  block sum_reduction:
    # s = s + b[i] — a loop-carried scalar accumulator, no store
    var buf = parse("""
(stmts
 (var :s.0 . (f 64) 0.0)
 (ite (lt i.0 n.0) (stmts (loop
  (stmts
   (var :p.0 . (ptr (f 64)) .)
   (var :ix.0 . (i 64) i.0)
   (if (elif (not (lt ix.0 (dot b.0 len.0 0))) (stmts (call panic.0))))
   (asgn p.0 (haddr (pat (dot b.0 data.0 0) ix.0)))
   (asgn s.0 (add (f 64) s.0 (deref p.0)))
   (asgn i.0 (add (i 64) i.0 1))
   (continue (lt i.0 n.0))))) .))""")
    doAssert runSelfTest(buf)
    let s = toString(buf)
    doAssert s.contains("(instr vaddv.vec.M"), s
    doAssert s.contains("(instr vdup.vec.M"), "zero-lane start expected: " & s
    doAssert not s.contains("fstrq"), "no store expected: " & s
    doAssert not s.contains("(or"), "no disjointness check expected: " & s
    # 1 load per slot + 2 partial sums fits the pool → unrolled main loop +
    # single-width mid-remainder + the scalar original
    doAssert s.count("(while") == 0 and s.count("(loop") == 2, s
    doAssert s.count("(instr fldrq.vec.M") == 3, s
    # the lanes fold into the scalar exactly once
    doAssert s.count("(instr vaddv.vec.M") == 1, s

  block byte_sum_reduction:
    # s += int(txt[i]) as the pipeline leaves it: the load goes straight into a
    # `(c 8)` value local through a `(pat …)`, the reduction widens it to i64
    var buf = parse("""
(stmts
 (var :s.0 . (i 64) 0)
 (ite (lt i.0 n.0) (stmts (loop
  (stmts
   (stmts
    (scope
     (scope
      (var :v.0 . (c 8) .)
      (scope
       (asgn v.0 (pat (dot (deref c.2) data.0 0) i.0))))
     (asgn s.0 (add (i 64) s.0 (conv (i 64) v.0))))
    (asgn i.0 (add (i 64) i.0 1)))
   (continue (lt i.0 n.0))))) .))""")
    doAssert runSelfTest(buf)
    let s = toString(buf)
    doAssert s.contains("(instr vpair8.vec.M"), s
    doAssert s.contains("(instr vpadal16.vec.M"), s
    doAssert s.contains("(instr vaddv32.vec.M"), s
    doAssert s.contains("(instr vzero.vec.M"), s
    doAssert s.count("(instr vaddv32.vec.M") == 1, s
    # the headroom guard is part of the versioning chain
    doAssert s.contains("33554432"), "headroom guard expected: " & s

  block dot_reduction:
    # s += a[i]*b[i], the hexer shape: e = a*b; s = s + e — the single-use
    # value local must inline into the reduction and fuse to vfmla
    var buf = parse("""
(stmts
 (var :s.0 . (f 64) 0.0)
 (ite (lt i.0 n.0) (stmts (loop
  (stmts
   (var :p.0 . (ptr (f 64)) .)
   (var :ix.0 . (i 64) i.0)
   (asgn p.0 (haddr (pat (dot a.0 data.0 0) ix.0)))
   (var :q.0 . (ptr (f 64)) .)
   (var :ix.1 . (i 64) i.0)
   (asgn q.0 (haddr (pat (dot b.0 data.0 0) ix.1)))
   (var :e.0 . (f 64) (mul (f 64) (deref p.0) (deref q.0)))
   (asgn s.0 (add (f 64) s.0 e.0))
   (asgn i.0 (add (i 64) i.0 1))
   (continue (lt i.0 n.0))))) .))""")
    doAssert runSelfTest(buf)
    let s = toString(buf)
    doAssert s.contains("(instr vfmla.vec.M"), "fused multiply-add expected: " & s
    doAssert not s.contains("(instr vfmul.vec.M"),
      "the mul must fold into the fmla: " & s
    doAssert s.count("(instr vaddv.vec.M") == 1, s
    # 2 loads per slot + 2 partial sums → still unrolls
    doAssert s.count("(while") == 0 and s.count("(loop") == 2, s
    doAssert s.count("(instr fldrq.vec.M") == 6, s
    doAssert s.count("(instr vfmla.vec.M") == 3, s

  block indirect_store_through_ptr:
    # store through a bound pointer temp `(asgn (deref P) e)` instead of a
    # direct `(pat BASE I)` store
    var buf = parse("""
(stmts
 (ite (lt i.0 n.0) (stmts (loop
  (stmts
   (var :ld.0 . (ptr (f 64)) .)
   (asgn ld.0 (haddr (pat (dot (deref a.0) data.0 0) i.0)))
   (var :st.0 . (ptr (f 64)) .)
   (asgn st.0 (haddr (pat (dot (deref a.0) data.0 0) i.0)))
   (var :e.0 . (f 64) (add (f 64) (deref ld.0) 1.0))
   (asgn (deref st.0) e.0)
   (asgn i.0 (add (i 64) i.0 1))
   (continue (lt i.0 n.0))))) .))""")
    doAssert runSelfTest(buf)
    let s = toString(buf)
    doAssert s.contains("(instr fldrq.vec.M"), s
    doAssert s.contains("(instr fstrq.vec.M"), s
    doAssert s.contains("(instr vfadd.vec.M"), s

  block direct_pat_load_and_typed_bits:
    # pointer indexing produces direct `(pat x i)` loads; the arithmetic type
    # child supplies the lane width
    var buf = parse("""
(stmts
 (ite (lt i.0 n.0) (stmts (loop
  (stmts
   (asgn (pat a.0 i.0)
    (add (f 64) (pat a.0 i.0) (mul (f 64) s.0 (pat b.0 i.0))))
   (asgn i.0 (add (i 64) i.0 1))
   (continue (lt i.0 n.0))))) .))""")
    doAssert runSelfTest(buf)
    let s = toString(buf)
    doAssert s.contains("(instr fldrq.vec.M"), s
    doAssert s.contains("(instr fstrq.vec.M"), s
    doAssert s.contains("(instr vfmla.vec.M"), s

  block fill_typed_symbol_bits:
    # store-only fill from a scalar local: width inferred from the declaration,
    # not from a literal leaf
    var buf = parse("""
(stmts
 (var :v.0 . (f 64) 1.0)
 (ite (lt i.0 n.0) (stmts (loop
  (stmts
   (asgn (pat a.0 i.0) v.0)
   (asgn i.0 (add (i 64) i.0 1))
   (continue (lt i.0 n.0))))) .))""")
    doAssert runSelfTest(buf)
    let s = toString(buf)
    doAssert s.contains("(instr vdup.vec.M"), s
    doAssert s.contains("(instr fstrq.vec.M"), s
    doAssert not s.contains("fldrq"), "no loads expected: " & s
  block sum64_reduction:
    # s += a[i] + k, the shape the cleaned-up seq sum leaves: an inlined
    # `(pat …)` load, 64-bit integer lanes, an invariant scalar
    var buf = parse("""
(stmts
 (var :s.0 . (i 64) 0)
 (ite (lt i.0 n.0) (stmts (loop
  (stmts
   (asgn s.0 (add (i 64) s.0 (add (i 64) (pat (dot a.0 data.0 0) i.0) k.0)))
   (asgn i.0 (add (i 64) i.0 1))
   (continue (lt i.0 n.0))))) .))""")
    doAssert runSelfTest(buf)
    let s = toString(buf)
    doAssert s.contains("(instr vaddi.vec.M"), s
    doAssert s.contains("(instr vhadd64.vec.M"), s
    doAssert s.contains("(instr vdupi.vec.M"), s
    doAssert s.count("(instr vhadd64.vec.M") == 1, s
    doAssert not s.contains("33554432"), "64-bit lanes need no headroom guard: " & s

  block reject_undeclared_acc:
    # s = s + b[i] with no `(var :s.0 …)` in the body: a param or global —
    # not provably register-private, must not vectorize
    var buf = parse("""
(stmts
 (ite (lt i.0 n.0) (stmts (loop
  (stmts
   (var :p.0 . (ptr (f 64)) .)
   (var :ix.0 . (i 64) i.0)
   (asgn p.0 (haddr (pat (dot b.0 data.0 0) ix.0)))
   (asgn s.0 (add (f 64) s.0 (deref p.0)))
   (asgn i.0 (add (i 64) i.0 1))
   (continue (lt i.0 n.0))))) .))""")
    doAssert not runSelfTest(buf)

  block reject_addr_taken_acc:
    # the accumulator's address escapes — memory could observe it mid-loop
    var buf = parse("""
(stmts
 (var :s.0 . (f 64) 0.0)
 (call sink.0 (haddr s.0))
 (ite (lt i.0 n.0) (stmts (loop
  (stmts
   (var :p.0 . (ptr (f 64)) .)
   (var :ix.0 . (i 64) i.0)
   (asgn p.0 (haddr (pat (dot b.0 data.0 0) ix.0)))
   (asgn s.0 (add (f 64) s.0 (deref p.0)))
   (asgn i.0 (add (i 64) i.0 1))
   (continue (lt i.0 n.0))))) .))""")
    doAssert not runSelfTest(buf)

  block reject_product_reduction:
    # s = s * b[i] — not a sum; no lane-fold instruction carries it
    var buf = parse("""
(stmts
 (var :s.0 . (f 64) 1.0)
 (ite (lt i.0 n.0) (stmts (loop
  (stmts
   (var :p.0 . (ptr (f 64)) .)
   (var :ix.0 . (i 64) i.0)
   (asgn p.0 (haddr (pat (dot b.0 data.0 0) ix.0)))
   (asgn s.0 (mul (f 64) s.0 (deref p.0)))
   (asgn i.0 (add (i 64) i.0 1))
   (continue (lt i.0 n.0))))) .))""")
    doAssert not runSelfTest(buf)

  block reject_call:
    var buf = parse("""
(stmts
 (ite (lt i.0 n.0) (stmts (loop
  (stmts
   (call f.0 i.0)
   (asgn i.0 (add (i 64) i.0 1))
   (continue (lt i.0 n.0))))) .))""")
    doAssert not runSelfTest(buf)

  block reject_nonunit_iv:
    var buf = parse("""
(stmts
 (ite (lt i.0 n.0) (stmts (loop
  (stmts
   (var :ix.0 . (i 64) i.0)
   (asgn (pat (dot b.0 data.0 0) ix.0) 0.0)
   (asgn i.0 (add (i 64) i.0 2))
   (continue (lt i.0 n.0))))) .))""")
    doAssert not runSelfTest(buf)

  echo "vectorizer.nim: all self-tests passed"
