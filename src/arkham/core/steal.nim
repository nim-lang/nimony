#
#           Arkham — stealing a register at emit time
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this
#    distribution, for details about the copyright.
#

## The emitter's half of register stealing, for a step that finds no register free.
## `planner.trySteal` moves a colder local to the stack for good, which is possible only
## while locals are being placed. Here the local's uses may be emitted already, so its
## register is only BORROWED: the value waits in a slot until the step gives the register
## back, and the code around the step never notices. See design.md, "Running out of
## registers".
##
## This module decides WHICH register; the back ends save and restore it.

when defined(nimony):
  {.feature: "assumeSync".}  # single-threaded tool state

import std / [assertions, tables]
import nifcore, nifcdecl
import asmslots, machinedesc, planner, regbind, context, typeutil, programs, bridges

type
  StepMark* = object
    ## What `enterStep` has to put back.
    held, reads, reserved: set[Reg]

proc destRegs(dest: Location): set[Reg] {.inline.} =
  if dest.kind == InReg: {dest.r} else: {}

proc enterStep*(g: var CodeGen; dest = default(Location)): StepMark =
  ## A STEP computes one value and gives back every register it takes, except the one
  ## its result is in. So whatever is held when it starts belongs to somebody who does not
  ## look at it before the step is over.
  result = StepMark(held: g.stepHeld, reads: stepReads, reserved: g.stepReserved)
  g.stepReserved = {}
  for r in g.pickedRegs:
    if not g.rb.isBound(r): g.stepReserved.incl r
  if dest.kind in {Undef, NeedsReg, RegOrImm, InReg, InFReg, NamedStack, Imm}:
    g.stepHeld = g.rb.tempRegs
    stepReads = destRegs(dest)
  else:
    # The step stores through an address the caller computed: those registers are its
    # own too.
    stepReads = stepReads + g.rb.tempRegs
  inc g.stepDepth

proc leaveStep*(g: var CodeGen; m: StepMark; dest = default(Location)) =
  if g.stolen.len > 0 and g.stolen[^1].depth >= g.stepDepth:
    raiseAssert "arkham " & g.md.targetName & ": a step kept " & $g.stolen[^1].r &
      ", borrowed from " & g.spelling(g.stolen[^1].name) & ", in proc " & g.curProcName
  dec g.stepDepth
  g.stepHeld = m.held
  stepReads = m.reads
  g.stepReserved = m.reserved
  # A leaf comes back as the local's own register, for the caller to read.
  if dest.kind == InReg and not dest.isTemp: stepReads.incl dest.r

proc declOf*(g: CodeGen; name: SymId): SymId {.inline.} =
  ## The local a register's binding stands for: a parameter still in its argument
  ## register is bound under the signature's name for it.
  g.aliasToDecl.getOrDefault(name, name)

proc stealable*(g: var CodeGen; avoid: set[Reg]; calleeSaved: bool): Reg =
  ## A register whose value may wait in a slot until the current step is over: a local's
  ## home or a temporary of an enclosing step. Not one the step itself reads: a local it
  ## has looked up is in `stepReads`, and one it looks up from now on is found in the slot.
  let seen = stepReads
  let reads = seen + avoid
  # A callee-saved register first: no instruction claims one.
  var order = g.md.intCalleeSaved & g.md.intLocalTempRegs & g.md.intTempRegs &
              g.md.bridgeRegs
  if g.md.stagingBridgeReg != NoReg: order.add g.md.stagingBridgeReg
  if g.md.shiftCountReg != NoReg and not g.plan.shiftRegClobbered:
    order.add g.md.shiftCountReg
  if g.md.divRemReg != NoReg and not g.plan.divRegClobbered:
    order.add g.md.divRemReg
  var temp = NoReg
  for r in order:
    if r in reads or g.rb.isMirror(r) or g.rb.isAccum(r) or
       (calleeSaved and r notin g.md.intCalleeSavedSet):
      continue
    if not g.rb.isBound(r):
      if r in g.rawParamOf and not g.plan.isSealed(r) and r notin g.pickedRegs and
         r notin g.loaned:
        let home = g.plan.homeOfSym(g.rawParamOf.getOrDefault(r))
        if home.kind == InReg and home.r == r:
          stepReads = seen
          return r
      continue
    if g.rb.isBoundTemp(r):
      if temp == NoReg and r in g.stepHeld and
         not isNilSlot(g.tmpBindTyp.getOrDefault(r)):
        temp = r
    elif not g.plan.isSealed(r) and r notin g.pickedRegs and
         (r notin g.rawHomeRegs or r in g.rawParamOf):
      let nm = g.rb.boundName(r)
      let home = g.plan.homeOfSym(g.declOf(nm))
      if home.kind == InReg and home.r == r and g.nameBindTyp.hasKey(nm):
        stepReads = seen            # `homeOfSym` above was a question, not a read
        return r
  stepReads = seen
  result = temp

proc reservedPick*(g: CodeGen; avoid: set[Reg]; calleeSaved: bool): Reg =
  ## A register an enclosing step has reserved and put nothing into yet: as good as a
  ## free one until the current step is over.
  result = NoReg
  for r in g.stepReserved - stepReads - avoid - g.rawHomeRegs:
    if r in g.pickedRegs and not g.rb.isBound(r) and not g.plan.isSealed(r) and
       r notin g.loaned and (not calleeSaved or r in g.md.intCalleeSavedSet):
      return r

proc endLent*(g: var CodeGen; r: Reg): bool =
  ## If `r` came from `reservedPick`, it is back with the step that reserved it.
  var i = g.lentPicks.high
  while i >= 0 and g.lentPicks[i] != r: dec i
  result = i >= 0
  if result:
    g.lentPicks.delete i
    g.pickedRegs.incl r

proc emptyLoan*(g: CodeGen; avoid: Reg): Reg =
  ## A register an enclosing step has borrowed and put nothing into yet: the current step
  ## may use it, and gives it back before anything lands in it.
  result = NoReg
  for s in g.stolen:
    if s.depth < g.stepDepth and s.r != avoid and s.r notin stepReads and
       s.r notin g.pickedRegs and not g.rb.isBound(s.r) and not g.plan.isSealed(s.r):
      result = s.r

proc isOnLoan*(g: CodeGen; r: Reg): bool =
  result = false
  for s in g.stolen:
    if s.r == r: return true

proc isStolen*(g: CodeGen; r: Reg): bool {.inline.} =
  ## Has the CURRENT step borrowed `r`? (A nested step may use a register that is
  ## borrowed but has no value yet, and gives it back without ending the loan.)
  if g.stolen.len > 0:
    for s in g.stolen:
      if s.r == r and s.depth == g.stepDepth: return true
  result = false

proc isBorrowed*(g: CodeGen; r: Reg): bool {.inline.} =
  ## Does `r` go back to somebody else when it is released? Then it must not be released
  ## a second time.
  g.isStolen(r) or r in g.lentPicks

proc holdsLoan*(g: CodeGen): bool {.inline.} =
  ## Has the current step borrowed anything it still has?
  g.stolen.len > 0 and g.stolen[^1].depth >= g.stepDepth

proc openLoans(g: CodeGen): seq[SymId] =
  result = @[]
  for s in g.stolen: result.add s.slot

proc noteJump*(g: var CodeGen; label: SymId) {.inline.} =
  ## A register borrowed after the jump would be given back on a path that never saved it.
  when BridgeCheck:
    if label notin g.loansAtJump: g.loansAtJump[label] = g.openLoans()

proc noteLabel*(g: var CodeGen; label: SymId) {.inline.} =
  when BridgeCheck:
    if label in g.loansAtJump:
      if g.loansAtJump.getOrDefault(label) != g.openLoans():
        raiseAssert "arkham " & g.md.targetName & ": a register was borrowed or given " &
          "back between a jump and its label " & g.spelling(label) & ", in proc " &
          g.curProcName
      g.loansAtJump.del label
