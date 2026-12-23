#
#           Arkham — native code generator for Leng
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#


## Statements: the walk over a proc body.
##
## `tryEmitCsel` folds a select diamond into a conditional select; it declines
## and leaves the ordinary path to it when the shape is not exactly right, which
## is what keeps the recogniser honest about what it does not handle.

import std / [assertions, tables, sets, envvars]
import nifcore, nifcdecl
import "../core" / [asmslots, machinedesc, planner, programs, asmbuf,
                    context, diag, typeutil, constdata, exprpred,
                    mirrors, select, casejmp, steal]
import machine_a64 as machine
from machine_cortexm import nil
import emit, mem, aggr, value, frame
import runtime
from cortexm import nil
from rv32 import nil

proc genVarDecl*(g: var CodeGen; c: Cursor) =
  var cc = c
  cc.into:
    let declPos = g.posOf(cc)
    let nm = cc.symId; inc cc
    skip cc                                                  # pragmas
    let declaredCur = cc; skip cc                            # type (`.` when shoggoth omitted it)
    let typeCur = g.declType(declaredCur, cc)                # infer from the initializer
    g.symType[nm] = typeCur
    let loc = g.plan.homeOfSym(nm)
    if typeCur.kind == TagLit and typeCur.typeKind == FT and
       typeBits(typeCur) == 128 and loc.kind != InFReg:
      # A 128-bit vector local (`(f 128)`) has no spill form: the scalar float
      # spill machinery moves 8 bytes and would silently truncate it. The
      # vectorizer keeps vector live ranges short precisely so this cannot
      # happen; failing loudly beats corrupting the upper lane.
      lengError c, "128-bit vector local `" & g.spelling(nm) & "` did not get a SIMD register home"
    let hasVal = cc.hasMore and cc.kind != DotToken
    case loc.kind
    of InReg: g.emRegLocalVar(nm, loc.r, typeCur)
    of InRegPair:
      raiseAssert "arkham a64n: InRegPair is a param home, not a local: " & g.spelling(nm)
    of InFReg: g.emFRegLocalVar(nm, loc.f, loc.typ.size * 8)
    of NamedStack:
      g.emTypedStackVar(nm, typeCur)                         # one route; dispatches on slot class
      if loc.typ.kind == AMem and typeCur.kind == Symbol:
        g.varType[nm] = typeCur.symId                     # aggregate field layout
    else: raiseAssert "arkham a64n: var home " & $loc.kind
    if hasVal: g.genStore(cc, loc)
    while cc.hasMore: skip cc

proc branchImmIf(g: var CodeGen; selReg: Reg; v: int64; branch: RiscInst; target: SymId) =
  ## Compare `selReg` with `v` and branch.
  if v >= 0 and v <= 0xFFFF:
    g.ab.tree CmpA64: (g.emReg selReg; g.ab.intLit v)
    g.emBr(branch, target)
  else:
    let step = g.enterStep(regLoc(selReg, ScalarSlot))   # read here: not to be borrowed
    let b = g.takeBridge(); g.movImm(b, v)
    g.ab.tree CmpA64: (g.emReg selReg; g.emReg b)
    var tag = branch
    g.releasingAfterCmp(tag, target): g.dropBridge b
    if tag != NoA64Inst: g.emBr(tag, target)
    g.leaveStep(step)

proc emitCaseTest*(g: var CodeGen; selReg: Reg; c: var Cursor; lBody: SymId; signed: bool) =
  if c.kind == TagLit and c.substructureKind == RangeU:
    c.into:
      let lo = branchImm(c)
      let hi = branchImm(c)
      let lSkip = g.freshLabel()
      g.branchImmIf(selReg, lo, (if signed: BltA64 else: BloA64), lSkip)
      g.branchImmIf(selReg, hi, (if signed: BgtA64 else: BhiA64), lSkip)
      g.emBr(BA64, lBody)
      g.emLab(lSkip)
  else:
    g.branchImmIf(selReg, branchImm(c), BeqA64, lBody)

proc cselTagFor(branchTag: RiscInst): RiscInst =
  ## The `csel<cc>` whose condition matches branch tag `branchTag` (which fires
  ## when the relation holds): `csel<cc> D, S1, S2` yields `D = cc ? S1 : S2`.
  case branchTag
  of BeqA64: CseleqA64
  of BneA64: CselneA64
  of BltA64: CselltA64
  of BleA64: CselleA64
  of BgtA64: CselgtA64
  of BgeA64: CselgeA64
  of BloA64: CselloA64
  of BlsA64: CsellsA64
  of BhiA64: CselhiA64
  of BhsA64: CselhsA64
  else: raiseAssert "arkham a64n: no csel for " & $branchTag

proc fcselTagFor(branchTag: RiscInst): RiscInst =
  ## The `fcsel<cc>` whose condition matches float branch tag `branchTag`.
  ## `emitFloatCmp` answers in the unsigned vocabulary (`lo` = lt, `ls` = le),
  ## which is exactly how `fcmp` orders: unordered is C=1 V=1 Z=0 N=0, so both
  ## read false for it (see `a64CondOf`).
  case branchTag
  of BeqA64: FcseleqA64
  of BneA64: FcselneA64
  of BloA64: FcselltA64
  of BlsA64: FcselleA64
  else: raiseAssert "arkham a64n: no fcsel for " & $branchTag

proc tryEmitCsel(g: var CodeGen; c: Cursor): bool =
  ## Lower a select diamond (see `matchSelectDiamond`) branchlessly to
  ## `cmp; csel<cc> DST, A, B` (or `fcmp; fcsel<cc>` for floats) — no forward
  ## jumps, no label. Returns false for anything that does not fit; the caller
  ## then falls back to branch lowering.
  var sd = default(SelectDiamond)
  if not g.matchSelectDiamond(c, sd): return false
  # ── emit: cmp (sets NZCV) → THEN→bridge → ELSE→DST → csel DST, bridge, DST ──
  # The cmp reads the condition operands at their ORIGINAL values (DST not yet
  # written). THEN is captured into a fresh bridge before ELSE overwrites DST, so
  # `if c: x = x …` style self-reads stay correct; both stores are mov/ldr-only, so
  # the flags survive to the csel.
  if g.isFloatExpr(sd.a):
    let bits = g.selectStagingSlot(sd).size * 8
    let ct = fcselTagFor(g.emitFloatCmp(sd.a, sd.b, sd.ek, whenTrue = true))
    let fT = g.takeFBridge(bits)
    g.genStore(sd.thenRhs, fregLoc(fT, sd.dst.typ))
    g.genStore(sd.elseRhs, sd.dst)
    g.ab.tree ct:
      g.emFReg(sd.dst.f, bits)
      g.emFReg(fT, bits)
      g.emFReg(sd.dst.f, bits)
    g.dropFBridge()
    return true
  let ct = cselTagFor(g.emitScalarCmp(sd.a, sd.b, sd.ek, whenTrue = true))
  let rT = g.takeBridge(g.selectStagingSlot(sd))
  g.genStore(sd.thenRhs, regLoc(rT, sd.dst.typ))
  g.genStore(sd.elseRhs, sd.dst)
  g.ab.tree ct: (g.emReg sd.dst.r; g.emReg rT; g.emReg sd.dst.r)
  g.dropBridge rT
  return true

proc emReturnHere(g: var CodeGen): bool =
  ## Return from HERE — `(popframe) (ret)` — instead of branching to the shared
  ## epilogue at the proc's tail. The x64 twin, and it answers to the same
  ## `mayReturnHere` policy: `(popframe)` exists on AArch64 and nowhere else in this
  ## backend's three targets, which is what the `TailCall` capability test says.
  ##
  ## `framePop`'s kills are NOT replayed here, and must not be: the shared epilogue is
  ## emitted LAST and may retire every binding, while whatever follows this site still
  ## reads its own names.
  if not g.mayReturnHere(): return false
  g.ab.keyword PopframeA64
  g.ab.keyword RetA64
  true

proc listFlags(flags: set[StmtFlag]; rest: Cursor): set[StmtFlag] =
  ## What one child of a straight-line `stmts`/`scope` inherits from the list itself;
  ## `rest` is the cursor just PAST that child. Only the last one inherits anything —
  ## control leaves every other child sideways — and "last" means "nothing after it
  ## emits an instruction", which is what a trailing empty `(stmts .)` needs.
  if restEmitsNoCode(rest): flags else: {}

proc armFlags(flags: set[StmtFlag]; rest: Cursor): set[StmtFlag] =
  ## What the last statement of an `if`/`case` ARM inherits from the compound itself.
  ## `TailStmt` deliberately does not travel here — a `ret` in an arm must still branch
  ## over the sibling arms — but `TailPos` does: a tail call never comes back, so the
  ## branch it would skip is dead either way.
  if TailPos in flags and restEmitsNoCode(rest): {TailPos} else: {}

let rotateDisabled = existsEnv("ARKHAM_NO_ROTATE")
  ## Bisection switch: every `(continue X)` leaves through a forward exit again.

proc tryEmitCaseJmp(g: var CodeGen; c: Cursor; flags: set[StmtFlag]): bool

proc genStmtImpl(g: var CodeGen; c: Cursor; flags: set[StmtFlag])

proc genStmt*(g: var CodeGen; c: Cursor; flags: set[StmtFlag] = {}) =
  if c.kind == DotToken: return
  let step = g.enterStep()
  g.genStmtImpl(c, flags)
  g.leaveStep(step)

proc genStmtImpl(g: var CodeGen; c: Cursor; flags: set[StmtFlag]) =
  if g.donateDone.len > 0: g.donateDone.clear()  # donation's "read already" is per statement
  # Tail position, as the x64 twin tracks it. `TailStmt` is "falls THROUGH to the
  # epilogue" and travels only to the last child of a straight-line `stmts`/`scope`;
  # `TailPos` is the weaker "control LEAVES the proc after this" and travels through
  # `if`/`case` arms as well, because a return or a tail call there never comes back.
  case c.stmtKind
  of StmtsS:
    var cc = c
    cc.into:
      while cc.hasMore:
        var nx = cc; skip nx
        g.genStmt(cc, listFlags(flags, nx)); skip cc
  of ScopeS:
    # Leng's scope forwarded as a nifasm `(scope …)` — a reclaimable slot arena,
    # so sibling scopes share frame bytes and the prologue reserves the peak.
    # See the x64 twin for what the boundary rests on.
    g.ab.tree ScopeA64:
      g.enterScope()
      var cc = c
      cc.into:
        while cc.hasMore:
          var nx = cc; skip nx
          g.genStmt(cc, listFlags(flags, nx)); skip cc
      g.exitScope()
  of VarS, GvarS, TvarS, ConstS: g.genVarDecl(c)
  of CallS:
    var d = dontCare                   # a statement call: result unused
    # A bare call at the END of a void proc is a tail call, and it is the shape the
    # `(ret (call …))` encoding cannot reach: a void proc has no `ret` for shoggoth's
    # fold to splice the call into. See the x64 twin for the census that found it and
    # for why `frameIsAddressable` has to gate it.
    g.emitCall(c, d, tail = TailPos in flags and g.retIsVoid and
                            not g.frameIsAddressable and
                            TailCall in g.md.caps)
    g.freeVal(d)
  of InstrS:
    var d = dontCare
    g.emitInstr(c, d)
    g.freeVal(d)
  of BreakS:
    assert g.loopEnds.len > 0, "arkham a64n: `break` outside a loop"
    g.emBr(BA64, g.loopEnds[^1])
  of AsgnS:
    var cc = c
    cc.into:
      let asgnPos = g.posOf(c)
      if cc.kind == Symbol:
        let lhsCur = cc
        var dst = g.plan.locationOfSym(cc.symId, cursorToPosition(g.buf[], cc)); skip cc
        if dst.kind == NoLoc:
          var lc = lhsCur
          dst = g.asLoc(lc)
        elif dst.kind == InReg and g.varType.hasKey(lhsCur.symId):
          # By-ref aggregate param, pointer register-homed: the destination is the
          # POINTEE — reclassify to the `Mem` lvalue form (see the x64 twin).
          dst = memLoc(lhsCur, g.exprSlot(lhsCur))
        g.genStore(cc, dst)
      else:
        let lhsCur = cc
        var rhsCur = cc; skip rhsCur
        g.genStore(rhsCur, memLoc(lhsCur, ScalarSlot))
      while cc.hasMore: skip cc
  of WhileS:
    let lEnd = g.freshLabel()
    g.loopEnds.add lEnd
    g.emitLoop:
      var cc = c
      cc.into:
        let condC = cc; skip cc
        g.emitCond(condC, lEnd, whenTrue = false)     # forward exit when cond is false
        while cc.hasMore: (g.genStmt(cc); skip cc)      # body
    g.emLab(lEnd)
    discard g.loopEnds.pop()
  of LoopS:
    # `(loop (stmts … (continue .X)))` — see the x64 twin, including the
    # BOTTOM-TESTED form for one relation (a float one too: `emitFloatCmp`): `cmp` ends the body and nifasm's
    # `(loop (stmts …) (b<cc>))` is the conditional back-edge. AArch64 only: the
    # RV32 and Cortex-M nifasm loops do not take the trailing condition.
    let lEnd = g.freshLabel()
    g.loopEnds.add lEnd
    var a, b = default(Cursor)
    var ek = EqC
    var bottom = false
    var isFloat = false
    var whenTrue = true
    block bottomTest:
      if g.md.arch != Arm64: break bottomTest
      var last = default(Cursor)
      var it = c.childCursor.childCursor
      while it.hasMore: (last = it; skip it)
      if cursorIsNil(last) or last.kind != TagLit or last.stmtKind != ContinueS: break bottomTest
      var x = last.childCursor
      while x.kind == TagLit and x.exprKind == NotC:
        whenTrue = not whenTrue
        x = x.childCursor
      if x.kind != TagLit or x.exprKind notin {EqC, NeqC, LtC, LeC}: break bottomTest
      var ops = x.childCursor
      a = ops; skip ops
      b = ops
      ek = x.exprKind
      isFloat = g.isFloatExpr(a)                     # one `b.cond` either way
      bottom = true
    if bottom and not rotateDisabled:
      g.killAllMirrors()                             # the head is a merge point
      var tag = BA64
      var zeroReg = NoReg
      g.ab.tree LoopA64:
        g.ab.tree StmtsA64:
          var cc = c.childCursor
          cc.into:
            while cc.hasMore:
              if cc.kind == TagLit and cc.stmtKind == ContinueS:
                # the flags the back-edge reads
                zeroReg = NoReg
                if not isFloat and ek in {EqC, NeqC} and a.kind == Symbol and
                   b.kind == IntLit and b.intVal == 0:
                  # `x == 0` / `x != 0`: the back edge can test the register
                  # itself (`cbz`/`cbnz`), no compare and no flags involved.
                  let h = g.plan.locationOfSym(a.symId, cursorToPosition(g.buf[], a))
                  if h.kind == InReg:
                    zeroReg = h.r
                    tag = (if (ek == NeqC) == whenTrue: CbnzA64 else: CbzA64)
                if zeroReg == NoReg:
                  tag = (if isFloat: g.emitFloatCmp(a, b, ek, whenTrue)
                         else: g.emitScalarCmp(a, b, ek, whenTrue))
              else:
                g.genStmt(cc)
              skip cc
        if zeroReg != NoReg:
          g.ab.tree tag: g.emReg zeroReg
        else:
          g.ab.tree tag: discard
    else:
      g.emitLoop:
        var cc = c
        cc.into:
          while cc.hasMore: (g.genStmt(cc); skip cc)
    g.emLab(lEnd)
    discard g.loopEnds.pop()
  of ContinueS:
    var cc = c
    cc.into:
      if cc.kind != DotToken:
        g.emitCond(cc, g.loopEnds[^1], whenTrue = false)   # repeat only while it holds
      while cc.hasMore: skip cc
  of IteS:
    # `(ite C T E|.)` — the `IfS` arm below with exactly one condition.
    var platArm = default(Cursor)
    if platformArm(c, g.prog.facts, platArm):
      # `(ite (defined "a" ...) T E)`: only the arm the platform facts pick is
      # code; the other may name what does not exist on this target.
      if platArm.kind != DotToken:
        var endC = c; skip endC
        g.genStmt(platArm, armFlags(flags, endC))
    else:
      if CondSelect notin g.md.caps or not g.tryEmitCsel(c):
        var condC, thenC, elseC = default(Cursor)
        discard twoWayParts(c, condC, thenC, elseC)
        var endC = c; skip endC                          # nothing follows the arms
        let tailFlags = armFlags(flags, endC)
        let jmpTarget = if hasArm(elseC): NoSymId else: jmpOnlyTarget(thenC)
        if jmpTarget != NoSymId:
          g.emitCond(condC, jmpTarget, whenTrue = true)  # `(ite C (jmp L) .)`
        else:
          let lElse = g.freshLabel()
          g.emitCond(condC, lElse, whenTrue = false)
          g.genStmt(thenC, tailFlags)
          if hasArm(elseC):
            let lEnd = g.freshLabel()
            if not (TailPos in flags and g.emReturnHere()): g.emBr(BA64, lEnd)
            g.emLab(lElse)
            g.genStmt(elseC, tailFlags)
            g.emLab(lEnd)
          else:
            g.emLab(lElse)
  of IfS:
    # `csel` is AArch64's. ARMv7-M has no conditional select at all — its
    # equivalent is an IT block, which is a different shape and not one this
    # emitter builds — so the target that lacks the instruction takes the branch
    # lowering below, which is what every other `if` on it already uses.
    if CondSelect notin g.md.caps or not g.tryEmitCsel(c):  # select diamond, else branch
      let lEnd = g.freshLabel()
      var cc = c
      cc.into:
        while cc.hasMore:
          case cc.substructureKind
          of ElifU:
            let lNext = g.freshLabel()
            var bc = cc
            bc.into:
              let condC = bc; skip bc
              g.emitCond(condC, lNext, whenTrue = false)
              while bc.hasMore:
                var nb = bc; skip nb
                # The arm's LAST statement inherits the `if`'s own tail position — see
                # `armFlags` for which half of it travels here.
                g.genStmt(bc, armFlags(flags, nb)); skip bc
              # When the `if` ITSELF is in tail position, `lEnd` is the epilogue —
              # nothing between them emits an instruction — so the arm can RETURN
              # instead of branching to a branch.
              if not (TailPos in flags and g.emReturnHere()): g.emBr(BA64, lEnd)
            g.emLab(lNext)
          of ElseU:
            var bc = cc
            bc.into:
              while bc.hasMore:
                var nb = bc; skip nb
                g.genStmt(bc, armFlags(flags, nb)); skip bc
          else: discard
          skip cc
      g.emLab(lEnd)
  of RetS:
    var cc = c
    cc.into:
      let hasVal = cc.hasMore and cc.kind != DotToken
      if g.isEntryProc and g.entryExits:
        if hasVal and g.isWideExpr(cc):
          # An entry that computes its exit code in 64 bits (`main` returns
          # `(i 32)`, the expression does not). The exit code is the LOW word —
          # the same truncation the ordinary narrowing return performs.
          g.wideArgTruncated(g.wideValueIntoTemp(cc), g.md.intRetReg)
        elif hasVal:
          var d = needsReg(g.valueSlot(cc))
          g.emitValue(cc, d)
          g.place(d, g.md.intRetReg)                             # exit code → x0 / r0
          g.freeVal(d)
        else: g.movImm(g.md.intRetReg, 0)
        if Freestanding in g.md.caps:
          g.ab.tree BlA64: g.ab.sym g.lengSym(EntryExitShim)
        else:
          g.movImm(R8, LinuxA64ExitNr.int64)
          g.ab.tree SvcA64: g.ab.intLit 0
      else:
        var tailed = false
        # An aggregate result travels by hidden pointer or in x0:x1; neither is a
        # shape the tail path marshals yet, so it keeps the ordinary route.
        # A target without `TailCall` never gets here through `emitCall`, so
        # taking the branch below would only cost it the `wideRet` path: a 64-bit
        # result there is r0:r1 read raw, not a `NeedsReg` location `place` can
        # settle.
        let canTail = g.retAggrSym == NoTypeSym and TailCall in g.md.caps
        if g.retAggrSym != NoTypeSym:
          var srcName = NoSymId
          if cc.kind == Symbol:
            srcName = cc.symId                          # a named local aggregate
          else:
            # An inline aggregate VALUE returned by value (`(ret (oconstr …))` /
            # memory lvalue): materialize into a synthetic temp via the general store
            # path (mirrors the aggregate call-argument marshalling), then marshal out.
            let pos = g.posOf(cc)
            srcName = g.lengSym(synth("rettmp") & $pos & ".0")
            var tcur = cc
            if cc.exprKind in {OconstrC, AconstrC}: inc tcur   # the constructed type
            else: tcur = g.getType(cc)
            g.emTypedStackVar(srcName, tcur)
            g.varType[srcName] = g.retAggrSym
            g.genStore(cc, namedStackLoc(srcName, slotOf(g.prog, tcur)))
          if g.retIndirect:
            g.copyStructThroughPtr(srcName, g.retAggrSym, g.indirectReg)
            g.movReg(g.md.intRetReg, g.indirectReg)
          else:
            g.structToRegs(srcName, g.retAggrSym, 0)
        elif hasVal and cc.kind == TagLit and cc.exprKind == CallC and
             not g.retIsFloat and canTail:
          # `(ret (call …))` — the tail-call encoding. Leng binds every call and
          # forbids nesting them, so a call sitting directly under a `ret` is not
          # an expression that happens to be there: it is the producer saying
          # "tail-call this". Hand it to `emitCall`, which marshals the arguments
          # exactly as for an ordinary call and then pops the frame and branches.
          #
          # It may still decline — an external target, an outgoing stack argument,
          # a by-reference result — in which case it emitted an ordinary call and
          # left the value in `d`, and we return through the epilogue as usual.
          var d = needsReg(g.valueSlot(cc))
          g.emitCall(cc, d, tail = true)
          if not g.tailCallEmitted:
            g.place(d, g.md.intRetReg)
            g.freeVal(d)
          tailed = g.tailCallEmitted
        elif hasVal:
          let retPos = g.posOf(cc)
          if g.retIsFloat:
            let fb = g.retFloatBits
            g.genStore(cc, fregLoc(g.md.floatRetReg, AsmSlot(cls: AFloat, size: fb div 8, align: fb div 8)))
          elif g.retIsWide or g.isWideExpr(cc):
            # 64-bit result: r0:r1, read raw. By the RESULT type: the literal of
            # `(ret 1)` says nothing about its width.
            g.wideRet(cc)
          else:
            g.genStore(cc, regLoc(g.md.intRetReg, ScalarSlot))
        # A tail call has left the proc for good: no branch to the epilogue, and
        # nothing after it is reachable. A TAIL `ret` falls straight through the
        # (zero-instruction) scope kills into the epilogue and needs neither a branch
        # nor a copy of it. Anything else returns here, or branches.
        if not tailed and TailStmt notin flags:
          if not g.emReturnHere():
            g.emBr(BA64, g.retLabel2); g.retLabelUsed2 = true
      while cc.hasMore: skip cc
  of CaseS:
    if g.tryEmitCaseJmp(c, flags): return
    let lEnd = g.freshLabel()
    var cc = c
    cc.into:
      let selC = cc
      let signed = not g.cmpOperandUnsigned(selC)
      var selLoc = needsReg(g.valueSlot(selC))           # held across ALL range tests
      g.emitValue(cc, selLoc); skip cc
      # Pool-dry etmp slot → a bridge for the (call-free) test chain; x15 stays
      # free for cmpImm's large-literal materialization.
      var selReg: Reg
      var selBridge = NoReg
      if selLoc.kind == InReg: selReg = selLoc.r
      else:
        selBridge = g.takeBridge(selLoc.typ, steal = false); g.place(selLoc, selBridge); selReg = selBridge
      var bodies: seq[(SymId, Cursor)] = @[]
      var elseBody = cc
      var hasElse = false
      while cc.hasMore:
        case cc.substructureKind
        of OfU:
          let lBody = g.freshLabel()
          var branch = cc
          skip cc
          branch.into:
            branch.into:
              while branch.hasMore: g.emitCaseTest(selReg, branch, lBody, signed)
            bodies.add (lBody, branch)
            skip branch
        of ElseU:
          elseBody = cc; hasElse = true; skip cc
        else: skip cc
      if selBridge != NoReg: g.dropBridge selBridge
      elif selLoc.isTemp: g.unbindTemp(selReg)
      # EMISSION ORDER MUST FOLLOW LENG ORDER — see the x64 twin. The `else` body is
      # Leng-LAST, so emitting it before the of-bodies retires every binding whose
      # last use lies inside an of-branch.
      let lElse = if hasElse: g.freshLabel() else: lEnd
      g.emBr(BA64, lElse)
      for (lBody, bc) in bodies:
        g.emLab(lBody)
        g.genStmt(bc, flags * {TailPos})                  # the arm inherits the case's own
        if not (TailPos in flags and g.emReturnHere()): g.emBr(BA64, lEnd)
      if hasElse:
        g.emLab(lElse)
        var e = elseBody
        e.into:
          while e.hasMore:
            var ne = e; skip ne
            g.genStmt(e, armFlags(flags, ne)); skip e
    g.emLab(lEnd)
  of LabS:
    var cc = c
    cc.into:
      g.emLab(cc.symId); skip cc
      while cc.hasMore: skip cc
  of JmpS:
    var cc = c
    cc.into:
      g.emBr(BA64, cc.symId); skip cc
      while cc.hasMore: skip cc
  of KeepovfS:
    # `(keepovf (op type a b) dest)` — overflow-checked arithmetic store. The nifasm
    # a64 vocabulary has no flag-setting arithmetic (`adds`/`subs`) and no V/C-flag
    # branches, so the overflow PREDICATE is computed into a staging bridge right
    # after the op, from snapshots of the operand values:
    #   signed add:   ovf ⟺ ((d ^ a) and (d ^ b)) < 0
    #   signed sub:   ovf ⟺ ((a ^ b) and (d ^ a)) < 0
    #   unsigned add: ovf ⟺ d <u a   (carry out)
    #   unsigned sub: ovf ⟺ a <u b   (borrow)
    # The bridge(s) stay bound across the `(ovf)` test that follows (only trivial
    # register moves may sit between — the Leng spec guarantees no call/bridge user),
    # and that test consumes and releases them (see emitCond2's OvfC).
    var cc = c
    cc.into:
      var opCur = cc                                        # the (op …) value
      let ek = opCur.exprKind
      block:
        var opTy = opCur; inc opTy                          # past the op tag → its result type
        g.ovfSigned = isSignedType(opTy)
        # Register values are kept canonically at the WORD width; a narrower
        # keepovf would need a narrow op for its predicate to be exact. Reject
        # loudly (as x64 does).
        if intTypeWidth(opTy) < wordBits():
          raiseAssert "arkham a64n: keepovf for sub-64-bit type not yet supported " &
                      "(width " & $intTypeWidth(opTy) & ")"
      if ek notin {AddC, SubC, MulC}:
        raiseAssert "arkham a64n: keepovf op not yet supported: " & $ek
      var aC, bC: Cursor
      block:
        var oc = opCur
        oc.into:
          skip oc                                           # result type
          aC = oc; skip oc
          bC = oc; skip oc
          while oc.hasMore: skip oc
      skip cc                                               # advance to dest
      if cc.kind != Symbol:
        raiseAssert "arkham a64n: keepovf into a complex lvalue not yet supported"
      var dst = g.plan.locationOfSym(cc.symId, cursorToPosition(g.buf[], cc))
      if dst.kind == NoLoc:
        var lc = cc
        dst = g.asLoc(lc)
      skip cc
      # The sequence below READS `d` back to derive the overflow predicate, so the
      # destination has to be a register. When the allocator gave it a stack home
      # (peak pressure under `-d:release`), compute into a transient and store the
      # result once the predicate has been built from it.
      var rD: Reg
      var spillDst = dontCare
      if dst.kind == InReg:
        rD = dst.r
      else:
        rD = g.pickUnboundReg()
        if rD == NoReg: rD = g.stealReg()
        if rD == NoReg:
          raiseAssert "arkham a64n: no register for the keepovf destination in proc " &
                      g.curProcName
        g.pickedRegs.incl rD
        g.bindTemp(rD, ScalarSlot)
        spillDst = dst
      # Operand values at their pre-allocated locations, then snapshots into the two
      # staging bridges — the op below may overwrite either operand's register (the
      # allocator dest-passes into `rD`, which can alias an operand home or temp).
      var aLoc = dontCare
      g.emitValue(aC, aLoc)
      var bLoc = dontCare
      g.emitValue(bC, bLoc)
      # Held until the `(ovf)` test, so not borrowed.
      let rA = g.takeBridge(steal = false)
      g.place(aLoc, rA)
      let rB = g.takeBridge(steal = false)
      g.place(bLoc, rB)
      if aLoc.kind == InReg and aLoc.isTemp: g.unbindTemp(aLoc.r)
      if bLoc.kind == InReg and bLoc.isTemp: g.unbindTemp(bLoc.r)
      if ek == MulC:
        # `d = a * b`; overflow is read straight off the 128-bit product's HIGH half
        # (`smulh`/`umulh` — the register-role equivalent of x86 `imul`→rdx), so there
        # is no division, no `INT64_MIN·-1` special case, and only the two bridges +
        # dest are ever live (no stack snapshot of `a`):
        #   unsigned: ovf ⟺ umulh(a,b) != 0
        #   signed:   ovf ⟺ smulh(a,b) != (d asr wordBits-1)   (the low result's sign extension)
        g.movReg(rD, rA)                                    # d := a
        g.binReg(MulA64, rD, rB)                            # d := a * b (low 64)
        if g.ovfSigned:
          g.binReg(SmulhA64, rA, rB)                        # rA := high(a*b); `a` now dead
          g.movReg(rB, rD)                                  # rB := d
          g.binImm(AsrA64, rB, wordBits() - 1)              # rB := the sign of d (expected high)
          g.binReg(EorA64, rA, rB)                          # rA := high ^ expected (0 ⟺ no ovf)
        else:
          g.binReg(UmulhA64, rA, rB)                        # rA := high(a*b) (0 ⟺ no ovf)
        g.dropBridge rB
        g.ovfMode = OvfNeqZero
        g.ovfReg = rA
        g.ovfBridges = @[rA]
      else:
        g.movReg(rD, rA)                                    # d := a
        g.binReg(if ek == AddC: AddA64 else: SubA64, rD, rB) # d := a op b
        if g.ovfSigned:
          if ek == AddC:
            g.binReg(EorA64, rA, rD)                        # rA = a ^ d
            g.binReg(EorA64, rB, rD)                        # rB = b ^ d
          else:
            g.binReg(EorA64, rB, rA)                        # rB = a ^ b (before rA is reused)
            g.binReg(EorA64, rA, rD)                        # rA = a ^ d
          g.binReg(AndA64, rA, rB)                          # rA sign bit = overflow
          g.dropBridge rB
          g.ovfMode = OvfSign
          g.ovfReg = rA
          g.ovfBridges = @[rA]
        elif ek == AddC and g.isStolen(rD):
          g.movReg(rB, rD)                                  # `rD` goes back below
          g.ovfMode = OvfCmpLo
          g.ovfReg = rB
          g.ovfReg2 = rA
          g.ovfBridges = @[rA, rB]
        elif ek == AddC:
          g.dropBridge rB
          g.ovfMode = OvfCmpLo                              # carry: d <u a
          g.ovfReg = rD
          g.ovfReg2 = rA
          g.ovfBridges = @[rA]
        else:
          g.ovfMode = OvfCmpLo                              # borrow: a <u b
          g.ovfReg = rA
          g.ovfReg2 = rB
          g.ovfBridges = @[rA, rB]
      if spillDst.kind != Undef:
        # After the predicate — which reads `rD` — and before the `(ovf)` test,
        # which may read it too (`OvfCmpLo`'s carry form compares `d <u a`). The
        # store does not touch `rD`, and the test's `ovfBridges` release frees it.
        g.storeReg(spillDst, rD)
        if g.isStolen(rD): g.unbindTemp rD
        else: g.ovfBridges.add rD
      while cc.hasMore: skip cc
  else: raiseAssert "arkham a64n: genStmt " & $c.stmtKind

const CaseJmpMinBranches = 5
  ## Below this the compare chain is at most 4 links, cheaper than the
  ## dispatch preamble (rebase+cmp+branch, then adr+movz+madd+br on A64,
  ## tbh on Thumb, la+li+mul+add+jalr on RV32).

proc emitCaseJmp[T: enum, U: enum](g: var CodeGen; c: Cursor;
    shape: CaseJmpShape; flags: set[StmtFlag]; caseTag: T; stmtsTag: U;
    withBase: bool) =
  ## Lower a dense `case` as `(casejmp idx [base] (stmts …)+)`. The dispatch
  ## destroys idx (and base), so both are reserved bridges, never a pool
  ## register or a local's home: the same answer as x64's sealed staging. The
  ## selector is emitted first, with no bridge held; idx then receives a copy
  ## of it, so a live local is never destroyed; base (A64, RV32; Thumb's `tbh`
  ## needs none) is taken only after the rebase and the bounds check, which may
  ## stage a wide immediate. Two at once at most: `bdTwoInRegs`.
  let lEnd = g.freshLabel()
  let lElse = if shape.hasElse: g.freshLabel() else: lEnd
  g.withBridges(bdTwoInRegs, "a dense-case dispatch"):
    var cc = c
    var idx = NoReg
    cc.into:
      var selLoc = needsReg(g.valueSlot(cc))
      g.emitValue(cc, selLoc); skip cc
      while cc.hasMore: skip cc               # bodies are emitted from `shape.vals`
      if selLoc.kind == InReg:
        idx = g.takeBridge(ScalarSlot, avoid = selLoc.r, steal = false)
        g.movReg(idx, selLoc.r)
        if selLoc.isTemp: g.unbindTemp(selLoc.r)
      else:
        idx = g.takeBridge(ScalarSlot, steal = false)
        g.place(selLoc, idx)
    if shape.lo != 0: g.binImm(SubA64, idx, shape.lo)
    # One UNSIGNED compare catches both sides: sel < lo wraps to a huge value.
    g.branchImmIf(idx, shape.hi - shape.lo, BhiA64, lElse)
    let base = if withBase: g.takeBridge(addrSlot(), steal = false) else: NoReg
    var released = false
    g.ab.tree caseTag:
      g.emReg idx
      if withBase: g.emReg base
      for (_, body) in shape.vals:
        g.ab.tree stmtsTag:
          if not released:
            # idx/base are dead once the indirect jump ran: release them as
            # slot 0's first (zero-byte) statements so the bodies can use them.
            g.dropBridge base
            g.dropBridge idx
            released = true
          g.genStmt(body, flags * {TailPos})
          if not (TailPos in flags and g.emReturnHere()): g.emBr(BA64, lEnd)
  if shape.hasElse:
    g.emLab(lElse)
    var e = shape.elseAt
    e.into:
      while e.hasMore:
        var ne = e; skip ne
        g.genStmt(e, armFlags(flags, ne)); skip e
  g.emLab(lEnd)

proc tryEmitCaseJmp(g: var CodeGen; c: Cursor; flags: set[StmtFlag]): bool =
  ## Lower a DENSE `case` as a computed goto (`(casejmp …)`, see nifasm): the
  ## dispatch is arithmetic over the branch bodies, not a compare chain. A
  ## non-match falls to else / the end. False only when the shape does not fit.
  var shape = CaseJmpShape()
  result = matchCaseJmp(c, CaseJmpMinBranches, shape)
  if result:
    case g.md.arch
    of Arm64: g.emitCaseJmp(c, shape, flags, CasejmpA64, StmtsA64, withBase = true)
    of ThumbM: g.emitCaseJmp(c, shape, flags, CasejmpM, StmtsM, withBase = false)
    of Rv32: g.emitCaseJmp(c, shape, flags, CasejmpRv, StmtsRv, withBase = true)
    else: result = false

proc recordVarType*(g: var CodeGen; c: Cursor) =
  var cc = c
  cc.into:
    if cc.kind == SymbolDef:
      let nm = cc.symId; inc cc
      skip cc
      let typeCur = cc; skip cc                  # type
      g.symType[nm] = g.declType(typeCur, cc)    # `.` ⇒ inferred from the initializer
    while cc.hasMore: skip cc

proc recordSymTypes*(g: var CodeGen; c: Cursor) =
  if c.kind != TagLit: return
  case c.stmtKind
  of VarS, GvarS, TvarS, ConstS: g.recordVarType(c)
  of ProcS, TypeS: discard
  else:
    var cc = c
    cc.into:
      while cc.hasMore:
        g.recordSymTypes(cc)
        skip cc

proc emitProcBody*(g: var CodeGen; info: ProcInfo; frameHasCall: bool) =
  ## Body-buffer model (the x64 stage-2 twin): the BODY is emitted into a side
  ## buffer first; the prologue — whose shape (callee-saved pairs, the `(s)`
  ## region `sub`) is only final once the body is known — is written after it,
  ## into the main buffer, and the body appended. This is what lets the merged
  ## value core mint spill slots and draw callee-saved temps INLINE during
  ## emission. The prologue text is written with POST-body RegBind state, so it
  ## uses only RAW register operands (see `emitStackParamLoads`).
  var side = g.ab.sideBuf()
  swap(g.ab, side)                        # emit into the side buffer; `side` holds main
  # One scope covers caller-save param bindings (`emRegLocalVar` in
  # emitParamMoves) and the body locals — `scopeLocals` must be non-empty
  # before those param binds, and param kills must outlive the body.
  g.enterScope()
  if g.retIndirect: g.movReg(g.indirectReg, g.indirectResultReg)
  g.emitParamMoves(info.decl)
  # A `PairFrame` addresses the caller's argument area through the frame pointer,
  # so these loads can sit at the top of the body. A `BlockFrame` re-derives the
  # base from SP (see `emIncomingArgBase`), which is only final once the prologue
  # has lowered it — so there they are emitted with the prologue instead.
  if g.md.frameStyle != BlockFrame:
    g.emitStackParamLoads(info.decl)          # via fp; the arg registers are free now
  # The planner's data-base register: nifasm folds every later global access into
  # `[gp, #off]` (see `Plan.gpReg`).
  # It is live for the whole body, so no emit-time picker may hand it out: the
  # `regHoldsHome` union carries it (`rebuildHomes`), and `rawHomeRegs` covers the
  # last-resort pickers that judge by live bindings (`takeHeld`, `pickUnboundReg`).
  if g.md.arch == Arm64 and g.plan.gpReg != NoReg:
    g.ab.tree GpbaseA64: g.emReg g.plan.gpReg
    g.rawHomeRegs.incl g.plan.gpReg
  g.retLabel2 = g.freshLabel()
  g.retLabelUsed2 = false
  var c = info.decl
  c.into:
    inc c; skip c; skip c; skip c
    # The whole body is in tail position: after it, control reaches the epilogue. The
    # entry proc that EXITS never returns, so it gets no flags at all.
    let bodyFlags: set[StmtFlag] =
      if info.isEntry and g.entryExits: {} else: {TailStmt, TailPos}
    if c.stmtKind == StmtsS:
      c.into:
        while c.hasMore:
          var nx = c; skip nx
          # Only the LAST statement inherits it — `listFlags` off the body's own flags,
          # not off a running one, or the first statement's `{}` sticks for the walk.
          g.genStmt(c, listFlags(bodyFlags, nx)); skip c
  g.exitScope()
  if g.retLabelUsed2: g.emLab(g.retLabel2)
  if info.isEntry and g.entryExits:              # the entry EXITS (no epilogue)
    g.movImm(g.md.intRetReg, 0)
    if Freestanding in g.md.caps:
      g.ab.tree BlA64: g.ab.sym g.lengSym(EntryExitShim)
    else:
      g.movImm(R8, LinuxA64ExitNr.int64)
      g.ab.tree SvcA64: g.ab.intLit 0
  swap(g.ab, side)                        # back to the main buffer; `side` holds the body
  # The body is emitted — `plan.usedCallee`/`usedCalleeF`/`hasStackVars` are final.
  # Finalize the frame and write the prologue, then splice the body after it.
  # `helperCalls` is only known now: the 64-bit divider is reached from an
  # expression the analyser sees as arithmetic, and its `bl` overwrites lr.
  g.computeFrame(frameHasCall or g.helperCalls)
  g.ab.tree ProcD:
    g.ab.symDef info.asmName
    g.emitSignature(info.decl)
    g.ab.tree StmtsA64:
      # Before anything else, including the prologue: the frame may already save
      # a callee-saved FPv4-SP register, and that store is itself a floating-point
      # instruction.
      # The prologue is emitted AFTER the body but runs BEFORE it, and at that
      # point r0–r3 still hold what the caller put there — the incoming register
      # parameters, which `emitParamMoves` (at the top of the body) has not moved
      # to their homes yet. The entry proc's startup code reads and writes them
      # raw as well. So they are claimed for the whole prologue: a scratch draw
      # here must not take one, and `stagedArgs` is how it is told.
      let outerStaged = g.stagedArgs
      for r in g.md.intArgRegs: g.stagedArgs.incl r
      if Freestanding in g.md.caps and info.isEntry:
        # Bare metal: the image owns the machine, so whatever the program expects
        # to find established has to be established HERE — before the frame,
        # because the prologue may save a callee-saved register into RAM this has
        # not made trustworthy yet.
        #
        # RV32 goes first with `sp` and the FPU, because unlike Cortex-M it is
        # handed neither, and the copy loop below is itself a stack-free but
        # register-using sequence that wants a valid `sp` for anything after it.
        if g.md.arch == Rv32: rv32.emitResetPath(g, g.rvStackTop)
        g.emStartupInit()
        if g.md.arch == ThumbM: cortexm.emitEnableFpu(g)
      if g.hasFrame: framePush(g)
      if g.plan.hasStackVars:
        g.ab.tree SubA64: g.ab.rawReg SP; g.ab.keyword SsizeX
      # The PLANNER's spill slots — the `csave` cells of caller-saved homes, and the
      # wide `etmp` of a 32-bit target. They belong here and not where they are
      # decided: a save slot must not sit inside the decl's scope, because arkham
      # emits by a textual walk and a sibling branch saves through the same slot
      # (see `planner.addSpillTemp`). The value core's own `etmp`/`eftmp`/`held` are
      # NOT in this list: those are declared where they are minted, which is a
      # statement position in every case.
      for i in 0 ..< g.plan.spillTemps.len:
        let st = g.plan.spillTemps[i]
        g.declSpillSlot(st.name, st.typ, st.isFloat)
      if g.md.frameStyle == BlockFrame:
        g.emitStackParamLoads(info.decl)          # SP is final only here
      g.stagedArgs = outerStaged                  # the prologue is over
      g.ab.append side                            # the body
      if not (info.isEntry and g.entryExits):
        if g.plan.hasStackVars:
          g.ab.tree AddA64: g.ab.rawReg SP; g.ab.keyword SsizeX
        if g.hasFrame: framePop(g)
        if g.isInterrupt: g.ab.keyword MretRv
        else: g.ab.keyword RetA64
