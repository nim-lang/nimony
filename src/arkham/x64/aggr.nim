#
#           Arkham — native code generator for Leng
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#


## Aggregates, and the byte loops that move them.
##
## Struct <-> register marshalling for the SysV ABI (a small aggregate travels in
## up to two registers, a large one by reference), whole-struct copies, the
## inline `mem*` intrinsics — arkham emits its own loops rather than calling
## libc, because there is no libc — and the lock-prefixed atomic sequences.

import std / [assertions, sets]
import nifcore
import "../core" / [asmslots, machinedesc, planner, programs, asmbuf,
                    context, diag, typeutil, 
                    mirrors, regbind]
import machine as machine_x64
import emit, mem

proc transferAggrWords(g: var CodeGen; varName: SymId; typeSym: SymId;
                       regs: openArray[Reg]; toRegs: bool) =
  ## Move an aggregate between memory and the GPRs that carry it, one register per
  ## 8-byte ABI eightbyte (the by-value aggregate ABI). `toRegs` picks the direction
  ## — `regs[i] ← word i` (load) or `word i ← regs[i]` (store).
  ##
  ## EVERY eightbyte (full OR a trailing partial one) is moved as a RAW `(u 64)` word:
  ## the slot's address goes into the R11 staging bridge (a by-ref aggregate already has
  ## its pointer in a reg) and `emWordThroughPtr` reads/writes the whole 8 bytes. A raw
  ## word is what makes fields PACKED into one eightbyte (e.g. `{int32; int32}` or a
  ## partial `{int16; int16}`) all transfer — a field-TYPED per-field move would carry
  ## only the field at the eightbyte boundary and silently drop the rest. It also
  ## subsumes the old pointer-field `(cast (ptr T) reg)` dance.
  ##
  ## MODEL: proofs/aggr_marshal.tla, `Algo = "fullword"` — passes ONLY with `Padded = TRUE`.
  ## Reading/writing the WHOLE 8 bytes of a trailing partial eightbyte is sound because
  ## the aggregate's storage is always rounded up to a multiple of 8 (`alignedSize`): the
  ## bytes past the partial are this slot's own padding (the register side's extra high
  ## bytes are dead — only the aggregate's real bytes are ever consumed).
  let loc = g.plan.homeOfSym(varName)
  if loc.kind == InRegPair:
    # The aggregate IS the word registers — no memory round-trip.
    for i in 0 ..< aggrWordCount(g.prog, typeSym):
      let w = pairWord(loc, i)
      if toRegs:
        if regs[i] != w: g.movReg(regs[i], w)
      else:
        if w != regs[i]: g.movReg(w, regs[i])
    return
  var baseReg = NoReg
  var addrTmp = NoReg
  # A NAMED STACK SLOT needs no address at all: `(mem (rsp) name off)` folds the
  # offset into the slot's own rsp displacement. Materializing `&slot` into the R11
  # bridge first cost a `lea` per transfer AND held a register across it — and it
  # cost the READER too, since `(at (cast (aptr (u 64)) tmp) k)` and `(mem (rsp)
  # name off)` are two spellings of one address that no later pass can equate.
  # nifasm bounds-checks the slot-relative form against the slot; it cannot check
  # the pointer form at all.
  #
  # A SPILLED BY-REF POINTER (`StackPtr`) has a slot too, but it holds `&aggregate`,
  # not the aggregate — reading it slot-directly would transfer the pointer's own
  # bytes as if they were the struct. It takes the pointer path below.
  let slotDirect = loc.kind == NamedStack
  if loc.kind == InReg:
    baseReg = loc.r                                    # a by-ref aggregate's pointer
  elif not slotDirect:
    addrTmp = g.pickStaging("an aggregate reg<->slot address")  # R11 bridge ← &slot
    g.bindTemp(addrTmp, AddrSlot)                       # typed+tracked (giveBack unbinds)
    if loc.kind == StackPtr:
      g.ab.tree MovX64: (g.emReg addrTmp; g.emStackMem(loc.ptrName))  # LOAD the pointer
    else:
      # A module-level global / `const` / tvar: its address is RIP-relative or FS+off,
      # NEVER rsp-relative, so it has to go through a register.
      g.emSymAddrByName(addrTmp, varName)
    baseReg = addrTmp
  for i in 0 ..< aggrWordCount(g.prog, typeSym):
    g.ab.tree MovX64:
      if toRegs:
        g.emReg regs[i]
        if slotDirect: g.emWordAtSlot(varName, i * 8) else: g.emWordThroughPtr(baseReg, i)
      else:
        if slotDirect: g.emWordAtSlot(varName, i * 8) else: g.emWordThroughPtr(baseReg, i)
        g.emReg regs[i]
  if addrTmp != NoReg: g.giveBack addrTmp

proc structToRegs*(g: var CodeGen; varName: SymId; typeSym: SymId; regs: openArray[Reg]) =
  ## aggregate → regs[i] (one GPR per 8-byte word).
  g.transferAggrWords(varName, typeSym, regs, toRegs = true)

proc regsToStruct*(g: var CodeGen; varName: SymId; typeSym: SymId; regs: openArray[Reg]) =
  ## regs[i] → aggregate (one GPR per 8-byte word).
  g.transferAggrWords(varName, typeSym, regs, toRegs = false)

proc aggrSrcEnd*(g: var CodeGen; name: SymId; staged: var Reg): AggrEnd =
  ## The copy-source form of the aggregate `name`, and how many registers it costs:
  ##   * an rsp-relative `(s)` slot — an allocator-homed `NamedStack` local OR an emitter-
  ##     synthesized temp (`stackSlots`) — costs NOTHING;
  ##   * a by-ref aggregate param, whose pointer is ALREADY in a register, costs nothing
  ##     either (the old code copied that register into a fresh staging one);
  ##   * only a module-level global/const/threadvar genuinely needs an address, because its
  ##     `lea` is RIP-relative and there is no rsp-relative form of it.
  ## `staged` receives the register to `giveBack`, or `NoReg`.
  staged = NoReg
  let home = g.plan.homeOfSym(name)
  case home.kind
  of NamedStack: return slotEnd(name)
  of StackPtr:
    staged = g.pickStagingSealed("a spilled by-ref src pointer", AddrSlot)
    g.ab.tree MovX64: (g.emReg staged; g.emStackMem(home.ptrName))
    return regEnd(staged)
  of InReg: return regEnd(home.r)
  of InRegPair:
    raiseAssert "arkham x64n: aggrSrcEnd of InRegPair " & g.spelling(name)
  else:
    if name in g.stackSlots: return slotEnd(name)
    staged = g.pickStagingSealed("an aggregate-copy source address", AddrSlot)
    g.emSymAddrByName(staged, name)
    return regEnd(staged)

proc flatCopyToPtr(g: var CodeGen; srcVar: SymId; sizeBytes: int; dstPtr, tmp: Reg) =
  ## Copy the `sizeBytes`-byte aggregate stack slot `srcVar` into `[dstPtr]`, through
  ## scratch `tmp`, by the one `copyAggr` (word bulk + byte tail — any size,
  ## layout-agnostic). `srcVar` is a synthetic `(s)` slot at every call site, so the
  ## source is addressed straight off rsp and the copy holds TWO registers, not three.
  ## Three was the count that exhausted the staging pool in `toDecimal64` under
  ## `-d:danger`, and it was never a machine requirement — only a consequence of forcing
  ## every source into a register first.
  g.bindTemp(tmp, addrSlot())
  var sp = NoReg
  let src = g.aggrSrcEnd(srcVar, sp)
  g.copyAggr(regEnd(dstPtr), src, sizeBytes, tmp)
  g.giveBack sp
  g.unbindTemp(tmp)

proc copyNestedAggrTemp*(g: var CodeGen; tmpName: SymId; sizeBytes: int; dstPtr: Reg) =
  ## Copy a `buildNestedAggrTemp` temp into the sub-aggregate at `[dstPtr]`.
  g.bridgeStep("a nested-aggregate temp copy", bdTwoInRegs)
  let scratch = g.pickStagingSealed("a nested-aggregate-field copy word", AddrSlot)
  g.flatCopyToPtr(tmpName, sizeBytes, dstPtr, scratch)
  g.giveBack scratch

proc emFieldOperand*(g: var CodeGen; dst: Location) =
  ## The `(mem (dot <base> field))` operand for a `Field` destination, dispatching on
  ## how its base aggregate is addressed (a pointer register / a named stack slot / an
  ## lvalue subtree). nifasm sizes the access from the field's declared type. A
  ## `FbGlob`/`FbTvar` (survivor-spill) base must be pre-materialized into an `FbReg`
  ## by the caller BEFORE the enclosing store instruction opens — `emGlobalAddr` is a
  ## separate `lea`, so re-deriving it inside this operand would corrupt the open tree.
  case dst.base.kind
  of FbReg:  g.emPtrFieldMem(dst.base.reg, dst.aggrType, dst.field)
  of FbSlot: g.emAggrFieldMem(dst.base.sym, dst.field)
  of FbLval: g.emLvalFieldMem(dst.base.lval, dst.field)
  of FbGlob, FbTvar:
    raiseAssert "arkham x64n: FbGlob/FbTvar field base must be pre-materialized " &
                "(materializeGlobBase) before the operand opens"

proc emFieldAddr*(g: var CodeGen; dst: Location; into: Reg) =
  ## `&(base.field)` → `into`: just `lea` over the field's own memory operand, so the
  ## base forms need no special handling. The recursion base for a nested aggregate
  ## field.
  g.ab.tree LeaX64: (g.emReg into; g.emFieldOperand(dst))

proc materializeGlobBase*(g: var CodeGen; dst: Location; avoid: Reg): (Location, Reg) =
  ## If `dst` is a survivor-spill `baseGlob` field (the `reserveHeldScratch` totality
  ## backstop: `&g` could not be held in a callee-saved register), re-`lea` `&g` into a
  ## fresh transient and return an equivalent `baseReg` field over it (plus the transient
  ## to `giveBack`). Otherwise pass `dst` through unchanged (`NoReg` cleanup).
  ##
  ## For a SCALAR field this must be called AFTER the value is evaluated, so the transient
  ## need not survive the value's possible call (a global address is re-derivable, so we
  ## simply recompute it here instead of holding it across the call).
  if dst.base.kind notin {FbGlob, FbTvar}: return (dst, NoReg)
  let t = g.pickStagingSealed("a re-derived global field base", AddrSlot, avoid = avoid)
  g.emSymAddr(t, (if dst.base.kind == FbTvar: tvarLoc(dst.base.sym, dst.typ)
                  else: globLoc(dst.base.sym, dst.typ)))
  (fieldLocReg(dst.aggrType, dst.field, t, dst.typ), t)
