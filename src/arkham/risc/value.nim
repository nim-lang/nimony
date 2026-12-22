#
#           Arkham — native Arm code generator for Leng
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#

## Pass 3: code generation. Walks a Leng module, runs the analyser + register
## allocator per proc, and emits typed asm-NIF that `nifasm` type-checks,
## assembles and links.
##
## ONE emitter, three targets: AArch64/Darwin, AArch64/Linux (`a64Linux`), and
## bare-metal Cortex-M (`thumbM`). They share the asm-NIF vocabulary by
## design — `add3`, `cmp`, `beq`, `ldr`, `adr` mean the same thing on all
## three — so what actually varies is the register file (`md`), the word size
## (`slots.setTargetWord`), and which features the target simply does not have,
## every one of which is refused BY NAME rather than mis-emitted.
##
## That is why there is no separate Cortex-M emitter: a second one would have had
## to reimplement the register-binding protocol, which is the part with a formal
## model behind it (`proofs/arkham_bindings.tla`).
##
## All asm-NIF tags are emitted through nifasm's own enums (`A64Inst` /
## `NifasmDecl`, see asmbuf) — the single source of truth for the vocabulary.
##
## ABI: AAPCS64. Integer/pointer arguments and the integer return go in x0–x7 /
## x0 (NGRN). Aggregates ≤16 bytes pack into GPRs; aggregates >16 bytes are
## passed by reference (a pointer to a caller copy); large aggregate results use
## the x8 indirect-result register. v1 implements the scalar (int/pointer) path
## end-to-end; floats (HFAs in v0–v7), stack-passed args, and aggregate value
## codegen `raiseAssert` for now.

import std / [assertions, tables, sets, strutils, sequtils]
import nifcore, nifcdecl
import "../core" / [asmslots, machinedesc, analyser, planner, programs, asmbuf,
                    context, diag, typeutil, constdata,
                    mirrors, temps, exprpred, typenav, regbind, abi,
                    layout, stress]
import machine_a64 as machine
from machine_cortexm import nil
  # Fully qualified: `machine_cortexm` names its own `LR`/`IP`/`IntCalleeSaved` for the
  # Cortex-M register file, every one of which would collide with `machine`'s
  # AArch64 spelling of the same idea. Which target a name refers to should be
  # visible at the use site, not decided by import order.
export typenav   # SymCat / SymInfo / getType / exprSlot; re-exported so the
                 # backends' `g.lookupSym(...).cat` keeps resolving
export regbind   # the emitter's register-binding state (`g.rb`) — the single
                 # owner of reg<->name bindings, see regbind.nim
import emit, mem, aggr
from a64 import nil

# When the backend targets Linux (`g.a64Linux`), an `importc`'d libc function
# recognised as a syscall (see `programs.collect` / `LinuxSyscalls`) is emitted as
# a `(syproc …)` and invoked inline via a `(svc 0)` marker (number in x8, args
# x0–x5, result x0) instead of a Darwin dynamic `extcall`, so nifasm's static ELF
# backend serves it without a dynamic linker. `LinuxA64ExitNr` and the table live
# in `programs`; AArch64 uses the asm-generic unistd numbers (write=64 not 1).

include compat2   # getOrQuit on host Nim

proc marshalStackAggrArg(g: var CodeGen; a: Cursor; paramNm: SymId)    # defined below

# ── 64-bit scalars on a 32-bit target (Cortex-M, RV32) ──────────────────────
# Defined in the wide-integer section at the end of this module, because they
# need the whole value core they dispatch out of. Every one of these is a no-op
# on the 64-bit targets: `isWideSlot` is false there by construction, so not one
# of the call sites below can fire.
proc emitWideAsLoc(g: var CodeGen; c: Cursor; dest: var Location)
proc emitWideIntoLoc(g: var CodeGen; c: Cursor; dst: Location)
proc emitWideCmp(g: var CodeGen; aC, bC: Cursor; ek: LengExpr;
                  whenTrue: bool): RiscInst
proc emitWideToNarrow(g: var CodeGen; innerC, targetC: Cursor;
                      dest: var Location; toBool: bool)
proc wideRet*(g: var CodeGen; c: Cursor)
proc wideValueIntoTemp*(g: var CodeGen; valC: Cursor): SymId
proc wideValueSlot(g: var CodeGen; c: Cursor): WideRef
# MODEL: the `pickStaging` action in proofs/arkham_bindings.tla — only ever returns a
# register with no live owner (the `Free` guard); staging on an occupied reg breaks
# NoSharedRegister. Change this ⇒ re-check that action.

# MODEL: the `steal` action in proofs/arkham_bindings.tla — the evicted victim must move
# to a stack slot (loc→Stack, binding cleared) or LiveLocalsHaveHomes / RegisterBindingsMatchLoc
# break. Change this ⇒ re-check that action.
# MODEL: a staging register handed out for a *held* value must be tracked, not raw (see
# proofs/arkham_bindings.tla NoSharedRegister) — hence the total `borrowTmp` below, not a
# bare `pickStaging`; two raw staging values would otherwise collide on one register.

# ── indexed/global/nested array address emission (premat-before-tree two-pass) ─
# A memory operand tree (`(mem (at …))`) is emitted inside an already-open asm-NIF
# tree, so any helper instruction needed to form an embedded value — a global's
# address, a computed index, a stride scratch — must be emitted BEFORE that tree
# opens, or it would land *inside* the operand and corrupt the asm-NIF. The two
# passes split exactly that concern: `prematAccess` (pass 1) materializes every
# embedded value into a register as a preceding statement; `emAccessAddr` (pass 2)
# re-emits the address tree consuming those registers in the same traversal order.
# Mirrors the x86-64 backend (`x64/`); the nifasm A64 `(at)` parser folds the
# resulting `base + idx*scale` / `(at base idx scratch)` from the element type.

# ── floating-point expressions (single + double precision) ──────────────────
# `bits` (32/64) is the value's precision, threaded top-down: it selects s/d
# register views and single/double instructions. A bare literal has no inherent
# width, so it adopts the contextual `bits`.

# MODEL: the init-home seal in proofs/arkham_bindings.tla (`beginInit` seals the home;
# ValueConsistency). The `sealHome` below protects a register-local home while its own
# value is built — without it a steal evicts the home and the write lands in a stale reg.
# ── AAPCS64 small-aggregate (≤16B) marshalling ──────────────────────────────
# A ≤16-byte aggregate travels in 1–2 consecutive GPRs. The transfer is purely
# POSITIONAL — eightbyte i is the 8 bytes at offset 8·i — and never consults the
# field layout, so an object, a tuple, an array and a field packing that straddles
# the eightbyte boundary all marshal alike. A trailing PARTIAL eightbyte (an
# aggregate whose size is not a multiple of 8) goes through `loadAggrTail` /
# `storeAggrTail`, which touch exactly the aggregate's own bytes. The >16-byte
# by-reference / x8-indirect paths still `raiseAssert`. Layout/size live in
# slots.nim so the register allocator shares them.

# ── the atomic rows (`{.intrinsic: "AtomicX".}` → LL/SC loops) ──────────────
# No load/store target has a lock prefix: every read-modify-write is a
# load-exclusive / store-exclusive retry loop, spelled per CPU in `a64`,
# `cortexm` and `rv32` (`mem.emitAtomicInstr` dispatches). Memory ordering is
# always the strong form, so the memory-order operands are not evaluated (see
# `evaluatedOperands`).
#
# An atomic arrives as `(instr …)`, so its operands are wherever the ALLOCATOR put
# them and the sequence assumes no ABI; the three registers it takes for itself are
# `AtomicScratchRegs`, which the allocator never hands out. See `emitAtomicInstr`.

# ── mem* intrinsics: inline copies (no libc) ─────────────────────────────────
# memcpy/memmove/memset/memcmp masquerade as importc calls (see programs.collect).
# arkham has no C runtime, so each lowers inline. memcpy/memmove copy 16-byte
# pairs (`ldp`/`stp`) on AArch64, 8-byte words elsewhere, then a byte tail (a
# byte loop of the 1.4 MB token block was the whole bif gap on AArch64, and the
# word loop still 2–3x libc). A compile-time memcpy of 0..64 bytes unrolls.
# Result lands in x0 (memcpy/memmove/memset return dest, memcmp the first byte
# difference).

# ════════════════════════════════════════════════════════════════════════════
#  The value core — the load/store twin of `x64/value`'s. The destination is threaded as a parameter (constraint in, resolved
#  location out); every register decision is made inline at the point of
#  emission (machine `aarch64MachineN`). Transient scratch the emitter needs
#  (a folded memory operand a64 must load, a global address temp, a
#  produce-into-memory spill) comes from the reserved staging bridges
#  x14/x15/v31 (`IntBridgeRegs`/`FloatBridgeReg`), withheld from the pick
#  pools so one is always free.
# ════════════════════════════════════════════════════════════════════════════

proc genStore*(g: var CodeGen; rhs: Cursor; dst: Location)
proc prematLval*(g: var CodeGen; c: Cursor)
proc genConstr*(g: var CodeGen; c: Cursor; dst: Location)
proc genAconstr*(g: var CodeGen; c: Cursor; dst: Location)
proc genAggrInPlace*(g: var CodeGen; c: Cursor; p: Reg)

# ── fused value core (step 3): decide-and-emit overloads ─────────────────────
# The destination is a threaded parameter (constraint in, resolved location
# out) instead of the allocator's per-position plan — the a64 twin of the x64
# fused core.
proc emitValue*(g: var CodeGen; c: Cursor; dest: var Location)
proc emitFValue*(g: var CodeGen; c: Cursor; dest: var Location)
proc emitBin*(g: var CodeGen; c: Cursor; dest: var Location)
proc emitMod(g: var CodeGen; c: Cursor; dest: var Location)
proc emitFBin*(g: var CodeGen; c: Cursor; dest: var Location)
proc emitCondValue*(g: var CodeGen; c: Cursor; dest: var Location)
proc emitCond*(g: var CodeGen; c: Cursor; toLabel: SymId; whenTrue: bool)
proc emitScalarCmp*(g: var CodeGen; aC0, bC0: Cursor; ek: LengExpr;
                    whenTrue: bool; fuseBranchTo = NoSymId): RiscInst
proc emitMemLoad*(g: var CodeGen; c: Cursor; dest: var Location)
proc emitAddr*(g: var CodeGen; c: Cursor; dest: var Location)
proc emitLvalAddr*(g: var CodeGen; lv: Cursor; aslot: AsmSlot; dest: var Location)
proc emitCast*(g: var CodeGen; c: Cursor; dest: var Location)
proc emitCall*(g: var CodeGen; c: Cursor; dest: var Location; hiddenPtr = false;
               tail = false)
proc emitMemInstr*(g: var CodeGen; c: Cursor; op: IntrinsicOp; dest: var Location)
proc emitInstr*(g: var CodeGen; c: Cursor; dest: var Location)
proc produceIntoMem*(g: var CodeGen; c: Cursor; dst: Location)
proc produceIntoFMem*(g: var CodeGen; c: Cursor; dst: Location)
proc storeReg*(g: var CodeGen; dst: Location; src: Reg)


# ── fused value core: emit-time destination protocol (`emit.nim`) ───────────
# Lazy-bind lifecycle identical to x64's: `takeTmp` RESERVES (pickedRegs flag
# guards the reserve→bind gap; the consumer binds on materialization);
# `freeVal` releases. Pool dry → mint an `etmp` slot (declared by the
# post-body prologue). The a64-only rule: intrinsic/atomic operands must
# NEVER fall back to the bridges — the atomics own x14/x15/x16.

# ── scalar Location → register / register → Location ─────────────────────────

proc place*(g: var CodeGen; src: Location; dest: Reg) =
  ## `dest ← <scalar Location src>`. The pure-emit analogue of `emitLoad`: a
  ## global/threadvar address is formed straight into `dest` (no borrowed temp),
  ## a complex lvalue routes through the value core's address machinery.
  ##
  ## `dest` is about to be WRITTEN, so whatever it mirrored is stale — and a
  ## memory `src` may still be in a register, which turns the load into a move.
  ## The invalidation is the half that is not optional.
  let src = g.forwardOf(src)
  if src.kind == InReg and src.r == dest: (g.killMirror(dest); return)  # already there
  g.killMirror(dest)
  case src.kind
  of InReg: g.movReg(dest, src.r)
  of Imm: g.placeImm(dest, src)
  of NamedStack:
    # The slot carries its own type, so nifasm sizes this load by it: a narrow local
    # comes back `ldrsb`/`ldrb`-extended into arkham's canonical 64-bit form, whether
    # arkham stored it or a callee holding `ptr int8` wrote the one byte.
    g.emScalarLoad(dest, src.name)
  of Glob:
    if g.globalIsGvarSlot(src.name):
      # Fold the page offset into the load: `adrp x17, g@PAGE ; ldr dest, [x17, g@PAGEOFF]`
      # (one `add` fewer than the address-then-deref below). nifasm sizes it from the
      # gvar's own scalar type.
      g.ab.tree GloadA64: (g.emReg dest; g.ab.sym g.prog.gvarRefName(src.name))
    else:
      # A read-only `const` (rodata label, no page-offset site): form the address, deref.
      # The deref is typed `(ptr <its declared type>)` so it yields the PRECISE type —
      # `dest` is bound to the *value* type, so a bare `(mem dest)` would drop a pointer
      # level (harmless for a scalar, but a POINTER const would load `object` where
      # `(ptr object)` is wanted; nifasm is strict). Cast in the deref rather than spend
      # a bridge.
      g.emAdr(dest, g.prog.gvarRefName(src.name))
      var pt = g.prog.ptrTypeOf(g.globalDeclType(src.name))
      g.ab.tree MovA64:
        g.emReg dest
        g.ab.tree MemX:
          g.ab.tree CastX: (g.genTypeBody(pt); g.emReg dest)
  of Tvar:
    # Address, then deref — and the deref is typed `(ptr <its declared type>)` for the
    # same reason the `const` arm above casts: `dest` is bound to the *value* type, so
    # a bare `(mem dest)` drops a pointer level and a POINTER threadvar would load
    # `object` where `(ptr object)` is wanted.
    if g.a64Linux: g.emAdr(dest, src.name)
    else: g.genTlvAddr(src.name, dest)
    var pt = g.prog.ptrTypeOf(g.globalDeclType(src.name))
    g.ab.tree MovA64:
      g.emReg dest
      g.ab.tree MemX:
        g.ab.tree CastX: (g.genTypeBody(pt); g.emReg dest)
  of Mem:
    let wr = g.pairFieldReg(src.cur)
    if wr != NoReg:
      g.movReg(dest, wr)
      return
    # `dest` is written by the load below and nothing else, so as long as the ADDRESS
    # does not read it, it is a legal home for a re-derivable global base the premat
    # would otherwise have no register for (see `lateGlobalBase`).
    let spare = if g.exprReadsReg(src.cur, dest): NoReg else: dest
    let savedSpare = g.lateBaseSpare
    g.lateBaseSpare = spare
    g.prematLval(src.cur)
    g.lateBaseSpare = savedSpare
    g.ab.tree MovA64: (g.emReg dest; g.ab.tree MemX: g.emLvalAddr(src.cur))
    g.unbindLvalTemps(src.cur)
  else: raiseAssert "arkham a64n: place src " & $src.kind

proc placeF(g: var CodeGen; src: Location; dest: FReg; bits: int) =
  ## `dest ← <float Location src>`.
  case src.kind
  of InFReg: g.fmovF(dest, src.f, bits)
  of NamedStack: g.emFloatScalarLoad(dest, src.name, bits)
  of Glob:
    let b = g.takeBridge(); g.emAdr(b, g.prog.gvarRefName(src.name))
    g.emFLoad(dest, b, bits); g.dropBridge b
  of Mem:
    g.prematLval(src.cur)
    g.ab.tree FldrA64: (g.emFReg(dest, bits); g.ab.tree MemX: g.emLvalAddr(src.cur))
    g.unbindLvalTemps(src.cur)
  else: raiseAssert "arkham a64n: placeF src " & $src.kind

proc storeReg*(g: var CodeGen; dst: Location; src: Reg) =
  ## `<scalar Location dst> ← src` (integer/pointer).
  case dst.kind
  of InReg: g.movReg(dst.r, src)
  of NamedStack: g.emScalarStore(dst.name, src)
  of Glob:
    if g.globalIsGvarSlot(dst.name):
      # Fold: `adrp x17, g@PAGE ; str src, [x17, g@PAGEOFF]` — no bridge, no address `add`.
      g.ab.tree GstoreA64: (g.emReg src; g.ab.sym g.prog.gvarRefName(dst.name))
    else:
      let b = g.takeBridge(g.globalAddrSlot(dst.name)); g.emAdr(b, g.prog.gvarRefName(dst.name))
      g.ab.tree MovA64:
        g.ab.tree MemX: g.emReg b
        g.emReg src
      g.dropBridge b
  of Tvar:
    let b = g.takeBridge(g.globalAddrSlot(dst.name))
    g.genTlvAddr(dst.name, b)
    g.ab.tree MovA64:
      g.ab.tree MemX: g.emReg b
      g.emReg src
    g.dropBridge b
  of Mem:
    let wr = g.pairFieldReg(dst.cur)
    if wr != NoReg:
      g.movReg(wr, src)
      return
    g.prematLval(dst.cur)
    g.ab.tree MovA64:
      g.ab.tree MemX: g.emLvalAddr(dst.cur)
      g.emReg src
    g.unbindLvalTemps(dst.cur)
  else: raiseAssert "arkham a64n: storeReg dst " & $dst.kind

# ── lvalue addressing (mirrors x64 emLvalAddr/prematLval/unbindLvalTemps) ───

proc reloadMemBase*(g: var CodeGen; pos: int) =
  ## A deref/at/pat base or register index the allocator spilled (NamedStack/Mem)
  ## must be in a register for `[reg]` addressing: load it into a bridge, repoint
  ## its location, and park the home so `restoreMemBase` puts it back. (A register-
  ## homed base returns immediately — no steal can move it under us anymore.)
  let loc = g.plan.planned(pos)
  if loc.kind notin {NamedStack, Mem}: return
  # A bridge, but never the LAST one while there is another answer. Any register
  # with no live binding serves just as well — the reload dies with the operand —
  # and `pickUnboundReg` finds those the whole-proc home union hides. Taking the
  # last bridge here is what leaves a step with no alternative holding nothing:
  # under a 64-bit lowering (which juggles pairs) this is reached with one already
  # gone, and on the `cortex-m 64` corpus it was the last over-budget take left.
  var s = NoReg
  if g.liveBridges() + 1 < g.distinctBridges():
    s = g.tryTakeBridge(loc.typ)
  if s == NoReg:
    s = g.pickUnboundReg()
    if s != NoReg:
      g.pickedRegs.incl s
      g.bindTemp(s, loc.typ)
    else:
      # Nothing in the pools either: now the last bridge is the right answer, and
      # this operand genuinely has no other.
      s = g.takeBridge(loc.typ)
  g.place(loc, s)
  g.savedHomes[pos] = loc
  g.plan.planAtEmitTime(pos, regLoc(s, loc.typ))

proc addrValLoc(g: var CodeGen; c: Cursor): Location =
  ## Compute an lvalue's base/index value into the destination `emitLvalue` decided
  ## (`resolveLvalVal`) and parked in the memo, unless `evalLvalParts` did already.
  let pos = g.posOf(c)
  if pos in g.lvalPartsDone:
    g.lvalPartsDone.excl pos
    return g.plan.planned(pos)
  result = g.plan.planned(pos)
  g.emitValue(c, result)
  g.plan.planAtEmitTime(pos, result)

proc prematAddrVal*(g: var CodeGen; c: Cursor) =
  ## Materialize an lvalue base/index value `c` into a register for the enclosing
  ## `(mem …)`. A register-homed base materializes in place; a genuinely spilled base
  ## (`NamedStack`/`Mem`) is brought into a bridge by `reloadMemBase`. Scoped to the
  ## lvalue tree (NOT general `emitValue`). The destination was decided by
  ## `emitLvalue` (`resolveLvalVal`) and parked in the memo; thread it.
  discard g.addrValLoc(c)
  g.reloadMemBase(g.posOf(c))

proc evalLvalPart(g: var CodeGen; c: Cursor) =
  if c.kind == TagLit and g.posOf(c) notin g.lvalPartsDone:
    discard g.addrValLoc(c)
    g.lvalPartsDone.incl g.posOf(c)

proc evalLvalAddr(g: var CodeGen; c: Cursor) =
  ## Compute the address of the lvalue `c`, whose parts are evaluated, into a slot.
  let slot = addrSlot()
  g.prematLval(c)
  let s = g.takeBridge(slot)
  g.ab.tree LeaA64: (g.emReg s; g.emLvalAddr(c))
  g.unbindLvalTemps(c)
  g.freeLvalTemps(c)
  let nm = g.mintSpillName("etmp")
  g.declSpillSlot(nm, slot, isFloat = false)
  let home = namedStackLoc(nm, slot, spillTemp = true)
  g.storeReg(home, s)
  g.dropBridge s
  g.lvalAddrSlot[g.posOf(c)] = home

proc evalLvalParts*(g: var CodeGen; c: Cursor) =
  ## Compute the pointer and the indexes of the lvalue `c` ahead of `prematLval`, which
  ## then only loads them, and the address of all but the last dimension of `a[i][j][k]`.
  ## Only for a proc that ran out; the x86-64 twin says why.
  if g.plan.withheld == {} or c.kind != TagLit: return
  if g.lvalAddrSlot.hasKey(g.posOf(c)): return
  var cc = c
  case c.exprKind
  of DotC:
    inc cc
    g.evalLvalParts(cc)
  of BaseobjC:
    inc cc; skip cc; skip cc                             # base type, depth
    g.evalLvalParts(cc)
  of DerefC:
    inc cc
    g.evalLvalPart(cc)
  of AtC:
    inc cc
    g.evalLvalParts(cc)
    if hasRegIndex(cc) and not g.lvalAddrSlot.hasKey(g.posOf(cc)):
      g.evalLvalAddr(cc)
    skip cc
    g.evalLvalPart(cc)
  of PatC:
    inc cc
    g.evalLvalPart(cc)
    skip cc
    g.evalLvalPart(cc)
  else: discard

proc raiseForIndexedBase*(g: var CodeGen; c: Cursor; lateBase: bool) =
  ## I2/I3: the honest bridge demand of an `(at …)` / `(pat …)` address chain.
  ##
  ## TWO only when both ends really need a bridge of their own — a computed index
  ## AND a base that must be reloaded into one. It is one otherwise, and saying two
  ## unconditionally is not merely pessimistic: this chain is reached with two
  ## bridges already held (`foldRhs`'s load destination plus `produceIntoMem`'s
  ## produce bridge), so an unconditional two made every such composition look like
  ## it needed four of three.
  ##
  ## A LATE base costs no bridge here. It is materialized after the index, by which
  ## point `emLvalGlobalBase`'s cascade has a staging-pool register, a freed bridge,
  ## or the caller's `lateBaseSpare` — the load destination the consumer is about to
  ## overwrite anyway — to put it in.
  ##
  ## Under-stating this is SAFE in the sense that matters: `tryTakeBridge` refuses a
  ## take past the declaration, so a chain that turns out to want two where one was
  ## declared fails at the declaration rather than silently.
  var idx = c
  skip idx                                   # the base; `idx` now names the index
  let idxComputed = idx.kind notin {IntLit, UIntLit}
  if idxComputed and not lateBase:
    g.bridgeRaise(bdTwoInRegs, "an indexed lvalue with a spilled base and a computed index")

proc prematLval*(g: var CodeGen; c: Cursor) =
  # A `(mem …)` whose base AND index both spilled reloads each into a bridge
  # (`reloadMemBase`), and an `(at …)` stride scratch that found the pools dry
  # takes one that lives until the operand is emitted (`bindStrideScratch`). Both
  # outlive this proc — the consumer's `freeLvalTemps` releases them — so the
  # demand is the enclosing STEP's, and this is where it becomes known.
  ## Materialize an lvalue's embedded values (a deref pointer, an index, a global
  ## base address) into their allocated registers BEFORE the consuming `(mem …)`/
  ## `(lea …)` tree opens.
  if c.kind == Symbol:
    let loc = g.plan.planned(g.posOf(c))
    if loc.kind == InReg and g.plan.locationOfSym(c.symId, cursorToPosition(g.buf[], c)).kind == NoLoc:
      # a module-level global aggregate base: `lea reg, &g` into the address register
      # the walk reserved (fused: a lazy-bound pick — bind it here, at
      # materialization; pre-fuse it was bound by the caller).
      #
      # Ask the address mirrors BEFORE binding, because binding retires them: when
      # the walk's pick landed on the very register that still holds `&g` — which is
      # exactly what happens for a run of accesses to the same global, since a
      # mirror leaves its register allocatable — the materialization is already
      # done and costs NOTHING. Otherwise `emGlobalAddr` still turns the `adrp`+`add`
      # into a `mov` off the mirroring register.
      let already = g.lookupSym(c.symId).cat == scGlobal and
                    g.rb.addrMirror(g.prog.gvarRefName(c.symId)) == loc.r
      if loc.isTemp and not g.rb.isBoundTemp(loc.r): g.bindTemp(loc.r, ScalarSlot)
      if not already: g.emGlobalAddr(loc.r, c.symId)
    elif g.plan.locationOfSym(c.symId, cursorToPosition(g.buf[], c)).kind == NoLoc:
      # A global base with no allocated register (`lateGlobalBase`): derive `&g` here.
      # The caller ordered this AFTER the index, so nothing between this point and the
      # consuming `(mem …)` tree can clobber a volatile — any register with no live
      # binding will do, and taking one leaves both bridges for the operand reloads
      # that have no other answer. A bridge only if even that finds nothing.
      # `freeLvalTemps` drops it with the rest of the lvalue's temps either way
      # (`dropBridge` is `unbindTemp`, which also clears the reserve flag).
      var s = g.pickUnboundReg()
      var borrowed = false
      if s != NoReg:
        g.pickedRegs.incl s
        g.bindTemp(s, ScalarSlot)
      else:
        s = g.tryTakeBridge()
        if s == NoReg and g.lateBaseSpare != NoReg:
          # Nothing free and both bridges are staging. The caller named one register
          # it is about to OVERWRITE anyway — `place`'s load destination, which it
          # only offers after proving this address does not read it. `&g` goes there
          # and the load consuming it reads `[s + idx]` back into `s`. Without this
          # the shape `x op globalArray[i]` has no third register to stand in and the
          # compilation stops outright; a set literal's membership test is exactly
          # that shape, and inlining puts one inside an enclosing binary operator.
          #
          # BORROWED, not taken: the register stays the caller's, so the matching
          # `unbindLvalTemps` must not release it (it is still holding the loaded
          # value the caller is about to consume).
          s = g.lateBaseSpare
          borrowed = true
        elif s == NoReg:
          s = g.takeBridge()
      g.emGlobalAddr(s, c.symId)
      let gpos = g.posOf(c)
      g.lvalGlobBase[gpos] = s
      if borrowed: g.lateBaseBorrowedAt.incl gpos
    else:
      let home = g.plan.homeOfSym(c.symId)
      if home.kind == StackPtr:                # the slot holds &aggregate: load it first
        let s = g.takeBridge()
        g.emScalarLoad(s, home.ptrName)
        g.lvalGlobBase[g.posOf(c)] = s
    return
  if c.kind == TagLit:
    g.evalLvalParts(c)
    let cpos = g.posOf(c)
    if g.lvalAddrSlot.hasKey(cpos):
      let s = g.takeBridge(addrSlot())
      let slot = g.lvalAddrSlot.getOrQuit(cpos)
      g.place(slot, s)
      g.lvalGlobBase[cpos] = s
      return
    case c.exprKind
    of DotC:
      var cc = c
      cc.into:
        g.prematLval(cc)
        while cc.hasMore: skip cc
    of DerefC:
      var cc = c
      cc.into:
        g.prematAddrVal(cc)                               # the pointer → its reg (follow steals)
        while cc.hasMore: skip cc
    of AtC:
      let atPos = g.posOf(c)
      var cc = c
      var recycle = NoReg
      cc.into:
        let baseCur = cc
        # A re-derivable global base with no allocated register goes LAST: the index
        # is what it would otherwise have to survive, and deriving `&g` after it needs
        # no survivor at all (`lateGlobalBase`).
        let late = g.lateGlobalBase(baseCur) or g.lateSpilledBase(baseCur)
        g.raiseForIndexedBase(cc, late)
        if not late: g.prematLval(cc)
        skip cc                                           # base
        if cc.kind notin {IntLit, UIntLit}:
          g.prematAddrVal(cc)                             # follow steals
          recycle = g.strideRecycle(cc, baseCur)          # last-resort stride scratch
        if late: g.prematLval(baseCur)
        while cc.hasMore: skip cc
      if g.plan.aux.hasKey(atPos) and g.plan.aux.getOrQuit(atPos).scratch.len > 0:
        g.bindStrideScratch(atPos, recycle)
    of PatC:
      let patPos = g.posOf(c)
      var cc = c
      var recycle = NoReg
      cc.into:
        let baseCur = cc
        # A SPILLED base pointer goes last, exactly as a global's address does in
        # `AtC` above: reloading it is one `ldr` from a fixed frame offset, so
        # materializing it before the index only buys a bridge held across the
        # index's whole evaluation. `PatC` never had this arm, and it is the one
        # composition `tightCompositions` still counted.
        let late = g.lateSpilledBase(baseCur)
        g.raiseForIndexedBase(cc, late)
        if not late: g.prematAddrVal(cc)                  # the pointer → its reg
        skip cc
        if cc.kind notin {IntLit, UIntLit}:
          g.prematAddrVal(cc)                             # follow steals
          recycle = g.strideRecycle(cc, baseCur)          # last-resort stride scratch
        if late: g.prematAddrVal(baseCur)
        while cc.hasMore: skip cc
      if g.plan.aux.hasKey(patPos) and g.plan.aux.getOrQuit(patPos).scratch.len > 0:
        g.bindStrideScratch(patPos, recycle)
    of BaseobjC:                                          # transparent: materialize inner lvalue
      var cc = c
      cc.into:
        skip cc; skip cc                                 # base type, depth
        g.prematLval(cc)
        while cc.hasMore: skip cc
    of AconstrC, OconstrC:
      # An aggregate CONSTRUCTOR in lvalue position (`[a, b][i]`): build it into a
      # stack slot here, before the consuming `(mem …)` tree opens, and let
      # `emLvalAddr` address that slot. A constructor has no address of its own.
      let home = g.inlineAggrHome(c)
      if not g.varType.hasKey(home):
        let t = g.getType(c)
        g.emTypedStackVar(home, t)
        if t.kind == Symbol: g.varType[home] = t.symId
        g.genStore(c, namedStackLoc(home, g.exprSlot(c)))
    else: discard

# ── memory loads / address-of ────────────────────────────────────────────────

proc aggrAddrInto*(g: var CodeGen; lv: Cursor; dest: Reg; aslot: AsmSlot; doBind: bool) =
  ## THE address-of any lvalue into register `dest`: `&(deref p)`
  ## is `p`; a global/threadvar leas its absolute address; a `baseobj` is the inner
  ## lvalue's address (base at offset 0); anything else leas the `emLvalAddr` subtree.
  ## `doBind` names a fresh temp `dest`. Shared by `(addr …)` / aggregate marshalling /
  ## aggregate copy.
  if lv.kind == TagLit and lv.exprKind == DerefC:
    var p: Cursor
    block:
      var dd = lv
      dd.into:
        p = dd; skip dd
        while dd.hasMore: skip dd
    let pLoc = g.addrValLoc(p)               # the CALLER's walk decided p's spot
    if doBind:
      g.bindTemp(dest, AsmSlot(cls: AUInt, size: wordSize(), align: wordAlign(),
                              typ: g.getType(p)))
    g.place(pLoc, dest)
    if pLoc.kind == InReg and pLoc.isTemp and pLoc.r != dest: g.unbindTemp(pLoc.r)
  elif lv.kind == TagLit and lv.exprKind == BaseobjC:
    var inner: Cursor
    block:
      var bc = lv
      bc.into:
        skip bc; skip bc                                  # base type, depth
        inner = bc
        while bc.hasMore: skip bc
    if inner.kind == TagLit and inner.exprKind == DerefC:
      var p: Cursor
      block:
        var dd = inner
        dd.into:
          p = dd; skip dd
          while dd.hasMore: skip dd
      let pLoc = g.addrValLoc(p)             # the CALLER's walk decided p's spot
      if doBind: g.bindTemp(dest, aslot)
      g.place(pLoc, dest)
      if pLoc.kind == InReg and pLoc.isTemp and pLoc.r != dest: g.unbindTemp(pLoc.r)
    else:
      g.aggrAddrInto(inner, dest, aslot, doBind)         # base sub-object at offset 0
  elif lv.kind == Symbol and g.lookupSym(lv.symId).cat in {scGlobal, scTvar}:
    if doBind: g.bindTemp(dest, aslot)
    var lc = lv
    let loc = g.asLoc(lc)
    case loc.kind
    of Glob: g.emGlobalAddr(dest, loc.name)
    of Tvar:
      if g.a64Linux: g.emAdr(dest, loc.name)
      else: g.genTlvAddr(loc.name, dest)
    else: raiseAssert "arkham a64n: &sym resolved to " & $loc.kind
  elif lv.kind == Symbol:                               # a LOCAL aggregate var
    let home = g.plan.locationOfSym(lv.symId, cursorToPosition(g.buf[], lv))
    if doBind: g.bindTemp(dest, aslot)
    case home.kind
    of NamedStack:
      g.ab.tree LeaA64:
        g.emReg dest
        g.ab.sym home.name
    of StackPtr: g.emScalarLoad(dest, home.ptrName)     # the slot already IS the address
    of InReg: g.movReg(dest, home.r)                    # by-ref aggregate param: reg holds &it
    of InRegPair:
      raiseAssert "arkham a64n: aggrAddr of InRegPair local " & g.spelling(lv.symId)
    else: raiseAssert "arkham a64n: aggrAddr of local " & g.spelling(lv.symId) & " home " & $home.kind
  else:
    # The lvalue's embedded picks come from the CALLER's `emitLvalue` walk
    # (and the caller frees them with `freeLvalTemps`) — x64's contract.
    g.evalLvalParts(lv)
    if doBind: g.bindTemp(dest, aslot)
    var bound: seq[Reg] = @[]
    g.bindLvalGlobalBases(lv, bound)                    # bind any UNBOUND global-base reg first
    g.prematLval(lv)
    g.ab.tree LeaA64: (g.emReg dest; g.emLvalAddr(lv))
    g.unbindLvalTemps(lv)
    for r in bound: g.unbindTemp(r)

# ── integer arithmetic ───────────────────────────────────────────────────────

proc foldRhs(g: var CodeGen; op: RiscInst; dest: Reg; rhsLoc: Location; rhsC: Cursor;
             w32 = false) =
  ## `dest = dest op rhs`, materializing the rhs as a64 needs (no memory operand; a
  ## large/non-add immediate goes through a bridge). `dest` already holds the lhs.
  ## `w32` selects the 32-bit W-form tag for add/sub/mul (see wForm/emitBin).
  ## Keep W-form multiplication: a 64-bit shift would retain overflow bits
  case rhsLoc.kind
  of Imm:
    if op in {AddA64, SubA64} and rhsLoc.ival >= 0 and rhsLoc.ival <= 0xFFFF:
      g.binImm(op, dest, rhsLoc.ival, w32)
    elif op in {LslA64, LsrA64, AsrA64} and rhsLoc.ival >= 0 and rhsLoc.ival <= 63:
      # arm64 shifts take an immediate count natively (`lsl x, x, #n`), same form
      # `extendTo` already emits — so a constant shift amount folds in place rather
      # than being materialized into a bridge register (`mov b, #n; lsl x, b`).
      g.binImm(op, dest, rhsLoc.ival)
    elif op == MulA64 and not w32 and rhsLoc.ival >= 2 and (rhsLoc.ival and (rhsLoc.ival - 1)) == 0:
      var k = 0'i64
      var t = rhsLoc.ival
      while t > 1: (t = t shr 1; inc k)
      g.binImm(LslA64, dest, k)
    elif op in {AndA64, OrrA64, EorA64} and g.logicalImmOk(rhsLoc.ival):
      g.binImm(op, dest, rhsLoc.ival)
    else:
      let b = g.takeBridge(avoid = dest)
      g.movImm(b, rhsLoc.ival)
      g.binReg(op, dest, b, w32)
      g.dropBridge b
  of InReg:
    g.binReg(op, dest, rhsLoc.r, w32)
  of NamedStack, Mem, Glob, Tvar:
    let b = g.takeBridge(avoid = dest)
    g.place(rhsLoc, b)
    g.binReg(op, dest, b, w32)
    g.dropBridge b
  else: raiseAssert "arkham a64n: foldRhs " & $rhsLoc.kind


proc foldRhs3(g: var CodeGen; op: RiscInst; dest, rn: Reg; rhsLoc: Location; rhsC: Cursor;
              w32 = false) =
  ## `dest = rn op rhs` — the 3-operand twin of `foldRhs`. `rn` holds the left
  ## source (a live local's register, distinct from `dest`); nothing is moved into
  ## `dest` first. Materializes the rhs exactly as `foldRhs` does.
  case rhsLoc.kind
  of Imm:
    if op in {AddA64, SubA64} and rhsLoc.ival >= 0 and rhsLoc.ival <= 0xFFFF:
      g.binImm3(op, dest, rn, rhsLoc.ival, w32)
    elif op in {LslA64, LsrA64, AsrA64} and rhsLoc.ival >= 0 and rhsLoc.ival <= 63:
      g.binImm3(op, dest, rn, rhsLoc.ival)
    elif op == MulA64 and not w32 and rhsLoc.ival >= 2 and (rhsLoc.ival and (rhsLoc.ival - 1)) == 0:
      var k = 0'i64
      var t = rhsLoc.ival
      while t > 1: (t = t shr 1; inc k)
      g.binImm3(LslA64, dest, rn, k)
    elif op in {AndA64, OrrA64, EorA64} and g.logicalImmOk(rhsLoc.ival):
      g.binImm3(op, dest, rn, rhsLoc.ival)
    else:
      let b = g.takeBridge(avoid = dest)
      g.movImm(b, rhsLoc.ival)
      g.binReg3(op, dest, rn, b, w32)
      g.dropBridge b
  of InReg:
    g.binReg3(op, dest, rn, rhsLoc.r, w32)
  of NamedStack, Mem, Glob, Tvar:
    let b = g.takeBridge(avoid = dest)
    g.place(rhsLoc, b)
    g.binReg3(op, dest, rn, b, w32)
    g.dropBridge b
  else: raiseAssert "arkham a64n: foldRhs3 " & $rhsLoc.kind

# ── calls ────────────────────────────────────────────────────────────────────

proc emitMemIntrin*(g: var CodeGen; argCurs: seq[Cursor]; builtin: string;
                    locOps = 0) =
  ## Inline `mem*` copy. The allocator placed the 3 args in x0/x1/x2 (a normal
  ## int-arg call); during this leaf intrinsic the free arg registers x3/x4/x5 are the
  ## loop scratch (raw, caller-saved). Result → x0 (moved to its home by emitCall).
  ## A compile-time memcpy of 0..64 bytes unrolls into sized loads/stores.
  var unroll = false
  var nUnroll = 0'i64
  if builtin == "memcpy" and argCurs.len >= 3:
    let (ok, n) = g.tryConstFold(argCurs[2])
    if ok and n >= 0 and n <= 64:
      unroll = true
      nUnroll = n
  let nArgs = if unroll: 2 else: min(3, argCurs.len)
  var placed: set[Reg] = {}
  for idx in 0 ..< nArgs:
    let aSym = if argCurs[idx].kind == Symbol: argCurs[idx].symId else: NoSymId
    g.releaseArgDest(g.md.intArgRegs[idx], aSym)         # a dead local's name, if any
    if g.isWideExpr(argCurs[idx]):
      # A 64-bit count on a 32-bit target (Cortex-M): the low word IS the count —
      # `size_t` is the word there — read the way `(conv (i 32) …)` reads a wide
      # value. Never fires on the 64-bit targets (`isWideSlot` is false there by
      # construction). Measured: `memcpy_bulk` passes its `(i 64)` loop counter.
      g.wideLoad(g.md.intArgRegs[idx], g.wideValueSlot(argCurs[idx]), 0)
      g.rb.sealAccum g.md.intArgRegs[idx]
      placed.incl g.md.intArgRegs[idx]
      continue
    var aD = regLoc(g.md.intArgRegs[idx], ScalarSlot)
    if idx < locOps and not (argCurs[idx].kind == TagLit and argCurs[idx].exprKind == HaddrC):
      g.emitLvalAddr(argCurs[idx], addrSlot(), aD)       # a block-memory row's bare location
    else:
      g.emitValue(argCurs[idx], aD)                      # → x0 / x1 / x2 directly
    if aD.kind != InReg or aD.r != g.md.intArgRegs[idx]:
      # A fixed register is a REQUEST the value core may answer with the value's
      # home instead — a spilled local's stack slot, in particular a 64-bit count
      # on a 32-bit target (measured: Cortex-M on `memcpy_bulk`, where reading
      # `.r` off the NamedStack answer was a FieldDefect). The loop below reads the
      # argument registers raw, so bring the value there the way `emitCall` does
      # for a function-pointer target that came back off-register.
      g.place(aD, g.md.intArgRegs[idx])
    g.unbindTemp(g.md.intArgRegs[idx])                   # used raw below
    # Sealed until every argument is placed: the next one may stage through a
    # scratch register, and this one must not be it (see the x64 twin).
    g.rb.sealAccum g.md.intArgRegs[idx]
    placed.incl g.md.intArgRegs[idx]
  g.rb.unsealAccums placed
  # The three ARGUMENT registers, read off the machine rather than written as
  # slot literals: `a0`/`a1`/`a2` are `x0`/`x1`/`x2` on Arm and `x10`/`x11`/`x12`
  # on RISC-V, where those literals name `zero`, `ra` and `sp` instead.
  let (dst, src, n) = (g.md.intArgRegs[0], g.md.intArgRegs[1], g.md.intArgRegs[2])
  let (i, b, b2) = (g.md.memIntrinScratch[0], g.md.memIntrinScratch[1],
                    g.md.memIntrinScratch[2])
  # The loop scratch is written RAW below. These are argument registers, so the
  # allocator may have homed a call-free local in one; it is dead at this call (the
  # intrinsic IS a call position), but its binding is not, and `emReg` would spell
  # the scratch under its name.
  for i in 0 ..< g.md.memIntrinScratch.len: g.releaseStaleName(g.md.memIntrinScratch[i])
  if unroll:
    if nUnroll > 0:
      g.copyAggr(dst, src, int(nUnroll), i)
    g.movReg(g.md.intRetReg, dst)
    return
  case builtin
  of "memcpy", "memmove":
    let done = g.freshLabel()
    if builtin == "memmove":
      let fwd = g.freshLabel()
      g.ab.tree CmpA64: (g.emReg dst; g.emReg src)
      g.emBr(BlsA64, fwd)
      g.movReg(i, n)
      g.emitLoop:
        g.ab.tree CmpA64: (g.emReg i; g.ab.intLit 0)
        g.emBr(BeqA64, done)
        g.binImm(SubA64, i, 1)
        g.emLdrb(b, src, i); g.emStrb(b, dst, i)
      g.emLab(fwd)
    # Forward copy. Safe for `memmove` too: this path is taken only for
    # dst <= src, so every chunk is read before any write can reach it.
    if g.md.arch == Arm64:
      # 16 bytes per iteration through the pair instructions: `ldp` post-indexed,
      # `stp` pre-indexed — the two forms nifasm has, because they are the ones a
      # prologue/epilogue needs. `stp b, b2, [dst, #16]!` writes at dst+16 and
      # then keeps dst there, so `dst` runs biased by -16 through the loop and
      # is un-biased after it. The pointers themselves advance, `n` counts down,
      # and `i` keeps the original destination for the return value — that is
      # the whole register budget (x0–x2 plus the three scratch), with nothing
      # left for an index. Measured against the 8-byte indexed loop this
      # replaces: it was 2x libc on `nifbench`'s `clone` (a 1.4 MB token block)
      # and 3x on `bif-load`, the two phases that are nothing but this copy.
      let tail = g.freshLabel()
      let unbias = g.freshLabel()
      g.movReg(i, dst)                                   # the return value
      g.ab.tree CmpA64: (g.emReg n; g.ab.intLit 16)
      g.emBr(BloA64, tail)
      g.binImm(SubA64, dst, 16)
      g.emitLoop:
        g.ab.tree LdpA64: g.emReg b; g.emReg b2; g.emReg src; g.ab.intLit 16
        g.ab.tree StpA64: g.emReg b; g.emReg b2; g.emReg dst; g.ab.intLit 16
        g.binImm(SubA64, n, 16)
        g.ab.tree CmpA64: (g.emReg n; g.ab.intLit 16)
        g.emBr(BloA64, unbias)
      g.emLab(unbias)
      g.binImm(AddA64, dst, 16)
      g.emLab(tail)
      # One quadword if 8 or more bytes remain, then the byte tail (< 8 bytes).
      let bytes = g.freshLabel()
      g.ab.tree CmpA64: (g.emReg n; g.ab.intLit 8)
      g.emBr(BloA64, bytes)
      g.ab.tree LdrA64:
        g.emReg b
        g.ab.tree MemX: (g.emReg src; g.ab.intLit 0)
      g.ab.tree StrA64:
        g.ab.tree MemX: (g.emReg dst; g.ab.intLit 0)
        g.emReg b
      g.binImm(AddA64, src, 8)
      g.binImm(AddA64, dst, 8)
      g.binImm(SubA64, n, 8)
      g.emLab(bytes)
      g.movImm(b2, 0)
      g.emitLoop:
        g.ab.tree CmpA64: (g.emReg b2; g.emReg n)
        g.emBr(BhsA64, done)
        g.emLdrb(b, src, b2); g.emStrb(b, dst, b2)
        g.binImm(AddA64, b2, 1)
      g.emLab(done)
      g.movReg(g.md.intRetReg, i)
    else:
      # Word bulk + byte tail. `i` counts WORDS, then bytes; `b2` is n div wordsize.
      # `emLoadQwordAt` moves one target word — 8 bytes on the 64-bit targets, 4 on
      # Cortex-M — so the shift follows the word (measured: a fixed 3 on Cortex-M
      # copied half the bulk and resumed the byte tail past the gap, memcpy_bulk).
      let wshift = (if wordBits() == 64: 3 else: 2)
      let tail = g.freshLabel()
      g.movReg(b2, n)
      g.binImm(LsrA64, b2, wshift)                       # words = n div wordsize
      g.movImm(i, 0)
      g.emitLoop:
        g.ab.tree CmpA64: (g.emReg i; g.emReg b2)
        g.emBr(BhsA64, tail)
        g.emLoadQwordAt(b, src, i)
        g.emStoreQwordAt(dst, i, b)
        g.binImm(AddA64, i, 1)
      g.emLab(tail)
      g.binImm(LslA64, i, wshift)                        # i = words * wordsize, now bytes
      g.emitLoop:
        g.ab.tree CmpA64: (g.emReg i; g.emReg n)
        g.emBr(BhsA64, done)
        g.emLdrb(b, src, i); g.emStrb(b, dst, i)
        g.binImm(AddA64, i, 1)
      g.emLab(done)
      g.movReg(g.md.intRetReg, dst)
  of "memset":
    let done = g.freshLabel()
    g.movImm(i, 0)
    g.emitLoop:
      g.ab.tree CmpA64: (g.emReg i; g.emReg n)
      g.emBr(BhsA64, done)
      g.emStrb(src, dst, i)                              # store low byte of `val` (in x1)
      g.binImm(AddA64, i, 1)
    g.emLab(done)
    g.movReg(g.md.intRetReg, dst)
  of "memcmp":
    let diff = g.freshLabel()
    let equal = g.freshLabel(); let done = g.freshLabel()
    g.movImm(i, 0)
    g.emitLoop:
      g.ab.tree CmpA64: (g.emReg i; g.emReg n)
      g.emBr(BhsA64, equal)
      g.emLdrb(b, dst, i); g.emLdrb(b2, src, i)          # dst=pa, src=pb
      g.ab.tree CmpA64: (g.emReg b; g.emReg b2)
      g.emBr(BneA64, diff)
      g.binImm(AddA64, i, 1)
    g.emLab(diff)
    g.movReg(g.md.intRetReg, b); g.binReg(SubA64, g.md.intRetReg, b2)
    g.emBr(BA64, done)
    g.emLab(equal)
    g.movImm(g.md.intRetReg, 0)
    g.emLab(done)
  else: raiseAssert "arkham a64n: unsupported mem intrinsic: " & builtin

proc emitPopcountSw(g: var CodeGen; dst, scratch, mask: Reg; bits: int) =
  ## `dst = popcount(dst)` with the classic SWAR sequence. `scratch` and `mask`
  ## must name registers the sequence may clobber: the C builtin passes raw
  ## argument registers (a call-like leaf), while the portable intrinsic takes
  ## them from the wide scratch pool. `bits` is 32 or 64; on a 32-bit machine
  ## only the former reaches here (a 64-bit operand is split before the call).
  let wide = bits == 64
  if wide and wordBits() == 32:
    raiseAssert "arkham a64n: 64-bit popcount SWAR on a 32-bit target"
  if not wide and wordBits() == 64:
    # `cuint` should already be zero-extended, but a cast or a signed source
    # must not let bits 32..63 leak into the count.
    g.movImm(mask, 0xFFFF_FFFF'i64)
    g.binReg3(AndA64, dst, dst, mask)
  let shift = if wide: 56 else: 24
  g.movImm(mask, if wide: 0x5555_5555_5555_5555'i64 else: 0x5555_5555'i64)
  g.binImm3(LsrA64, scratch, dst, 1)
  g.binReg3(AndA64, scratch, scratch, mask)
  g.binReg3(SubA64, dst, dst, scratch)
  g.movImm(mask, if wide: 0x3333_3333_3333_3333'i64 else: 0x3333_3333'i64)
  g.binImm3(LsrA64, scratch, dst, 2)
  g.binReg3(AndA64, scratch, scratch, mask)
  g.binReg3(AndA64, dst, dst, mask)
  g.binReg3(AddA64, dst, dst, scratch)
  g.movImm(mask, if wide: 0x0F0F_0F0F_0F0F_0F0F'i64 else: 0x0F0F_0F0F'i64)
  g.binImm3(LsrA64, scratch, dst, 4)
  g.binReg3(AddA64, dst, dst, scratch)
  g.binReg3(AndA64, dst, dst, mask)
  g.movImm(mask, if wide: 0x0101_0101_0101_0101'i64 else: 0x0101_0101'i64)
  g.binReg3(MulA64, dst, dst, mask)
  g.binImm(LsrA64, dst, shift)
  g.binImm(AndA64, dst, 0xFF)

proc emitPopcountNeon(g: var CodeGen; dst, src: Reg; bits: int; f: FReg) =
  ## AArch64's scalar popcount through AdvSIMD: stage the low 32/64 bits in a
  ## vector register, count its bytes, reduce them, and move the scalar back.
  ## AdvSIMD is mandatory on AArch64, so this needs no feature gate. The caller
  ## names the scratch register: the C builtin uses V0 (a call-like leaf), while
  ## the portable intrinsic uses the emitter's reserved float bridge so it can
  ## nest inside an ordinary integer expression.
  g.fmovFromGpr(f, src, bits)
  g.ab.tree VpopcntA64:
    g.emFReg(f, 64)
    g.emFReg(f, 64)
  g.fmovToGpr(dst, f, bits)

proc emitClz32Sw(g: var CodeGen; dst, scratch, mask: Reg) =
  ## `dst = clz32(dst)` without Zbb. Smear every bit below the highest set bit
  ## down to bit 0, invert the word, and count the zeroes that are now ones.
  ## `x == 0` is undefined in the C builtin and yields 32 here.
  for shift in [1, 2, 4, 8, 16]:
    g.binImm3(LsrA64, scratch, dst, shift)
    g.binReg3(OrrA64, dst, dst, scratch)
  g.binImm(EorA64, dst, -1)
  g.emitPopcountSw(dst, scratch, mask, 32)

proc emitClzBuiltin(g: var CodeGen; argCurs: seq[Cursor]; bits: int) =
  ## `__builtin_clz`/`__builtin_clzll`, a call-like leaf. AArch64 and Cortex-M
  ## have `clz` directly. RV32 uses it under Zbb and a SWAR fallback on the
  ## baseline, where the instruction does not exist.
  let sw = g.md.arch == Rv32 and Zbb notin g.md.caps
  let arg = g.md.intArgRegs[0]
  let argSym = if argCurs[0].kind == Symbol: argCurs[0].symId else: NoSymId
  if bits == 64 and wordBits() == 32:
    # A 64-bit operand is two words. If the high word is nonzero its CLZ is the
    # answer; otherwise the low word's CLZ is the remaining part. This is a
    # branch diamond, not a conditional select: Zicond is not baseline RV32.
    let high = g.md.intArgRegs[1]
    let scratch = g.md.intArgRegs[2]
    let mask = g.md.intArgRegs[3]
    let wide = g.wideValueSlot(argCurs[0])
    g.releaseArgDest(arg, argSym)
    g.releaseStaleName(high)
    g.releaseStaleName(scratch)
    g.releaseStaleName(mask)
    g.wideLoad(arg, wide, 0)
    g.wideLoad(high, wide, 1)
    g.releaseStaleName(arg)
    g.releaseStaleName(high)
    let lHighZero = g.freshLabel()
    let lDone = g.freshLabel()
    g.ab.tree CmpA64: (g.emReg high; g.ab.intLit 0)
    g.emBr(BeqA64, lHighZero)
    if sw:
      g.emitClz32Sw(high, scratch, mask)
      g.movReg(arg, high)
    else:
      g.ab.tree ClzA64: (g.emReg arg; g.emReg high; g.ab.intLit 32)
    g.emBr(BA64, lDone)
    g.emLab(lHighZero)
    if sw:
      g.emitClz32Sw(arg, scratch, mask)
    else:
      g.ab.tree ClzA64: (g.emReg arg; g.emReg arg; g.ab.intLit 32)
    g.binImm(AddA64, arg, 32)
    g.emLab(lDone)
  else:
    let scratch = g.md.intArgRegs[1]
    let mask = g.md.intArgRegs[2]
    g.releaseArgDest(arg, argSym)
    var aD = regLoc(arg, ScalarSlot)
    g.emitValue(argCurs[0], aD)
    if aD.kind != InReg or aD.r != arg:
      g.place(aD, arg)
    g.unbindTemp(arg)
    g.releaseStaleName(arg)
    if sw:
      g.releaseStaleName(scratch)
      g.releaseStaleName(mask)
      g.emitClz32Sw(arg, scratch, mask)
    else:
      g.ab.tree ClzA64: (g.emReg arg; g.emReg arg; g.ab.intLit bits)
  if g.md.intRetReg != arg:
    g.movReg(g.md.intRetReg, arg)

proc emitCtz32(g: var CodeGen; dst, scratch, mask: Reg) =
  ## `dst = ctz(dst)` for a 32-bit operand. AArch64 and Cortex-M have
  ## `rbit` + `clz` directly. RV32 has `clz` only under Zbb, so isolate the
  ## lowest set bit and subtract its leading-zero count from 31: that is the
  ## number of trailing zeroes. The baseline reuses `emitClz32Sw`.
  if g.md.arch == Rv32:
    g.movReg(scratch, dst)
    g.emNeg(scratch)
    g.binReg3(AndA64, dst, dst, scratch)
    if Zbb in g.md.caps:
      g.ab.tree ClzA64: (g.emReg dst; g.emReg dst; g.ab.intLit 32)
    else:
      g.emitClz32Sw(dst, scratch, mask)
    g.binImm(EorA64, dst, 31)
  else:
    g.ab.tree RbitA64: (g.emReg dst; g.emReg dst; g.ab.intLit 32)
    g.ab.tree ClzA64: (g.emReg dst; g.emReg dst; g.ab.intLit 32)

proc emitCtzBuiltin(g: var CodeGen; argCurs: seq[Cursor]; bits: int) =
  ## `__builtin_ctz`/`__builtin_ctzll`, a call-like leaf. AArch64 and Cortex-M
  ## use `rbit` + `clz`; RV32 uses the clz-based identity in `emitCtz32`.
  let arg = g.md.intArgRegs[0]
  let argSym = if argCurs[0].kind == Symbol: argCurs[0].symId else: NoSymId
  if bits == 64 and wordBits() == 32:
    # A 64-bit operand is two words. If the low word is nonzero its CTZ is the
    # answer; otherwise the high word's CTZ plus 32 is. A branch diamond, not a
    # conditional select: Zicond is not baseline RV32.
    let high = g.md.intArgRegs[1]
    let scratch = g.md.intArgRegs[2]
    let mask = g.md.intArgRegs[3]
    let wide = g.wideValueSlot(argCurs[0])
    g.releaseArgDest(arg, argSym)
    g.releaseStaleName(high)
    g.releaseStaleName(scratch)
    g.releaseStaleName(mask)
    g.wideLoad(arg, wide, 0)
    g.wideLoad(high, wide, 1)
    g.releaseStaleName(arg)
    g.releaseStaleName(high)
    let lHigh = g.freshLabel()
    let lDone = g.freshLabel()
    g.ab.tree CmpA64: (g.emReg arg; g.ab.intLit 0)
    g.emBr(BeqA64, lHigh)
    g.emitCtz32(arg, scratch, mask)
    g.emBr(BA64, lDone)
    g.emLab(lHigh)
    g.emitCtz32(high, scratch, mask)
    g.movReg(arg, high)
    g.binImm(AddA64, arg, 32)
    g.emLab(lDone)
  else:
    let scratch = g.md.intArgRegs[1]
    let mask = g.md.intArgRegs[2]
    g.releaseArgDest(arg, argSym)
    var aD = regLoc(arg, ScalarSlot)
    g.emitValue(argCurs[0], aD)
    if aD.kind != InReg or aD.r != arg:
      g.place(aD, arg)
    g.unbindTemp(arg)
    g.releaseStaleName(arg)
    if g.md.arch == Rv32:
      g.releaseStaleName(scratch)
      g.releaseStaleName(mask)
      g.emitCtz32(arg, scratch, mask)
    else:
      g.ab.tree RbitA64: (g.emReg arg; g.emReg arg; g.ab.intLit bits)
      g.ab.tree ClzA64: (g.emReg arg; g.emReg arg; g.ab.intLit bits)
  if g.md.intRetReg != arg:
    g.movReg(g.md.intRetReg, arg)

proc emitBitBuiltin*(g: var CodeGen; argCurs: seq[Cursor]; builtin: string) =
  ## A GCC bit builtin lowered inline. Popcount is the path nimony's stdlib
  ## reaches (`countBits32`/`countBits64` in `countbits_impl`); clz and ctz are
  ## here for C-builtin compatibility. The argument is placed in the normal
  ## integer-argument register and the result left in `intRetReg`.
  let bits =
    case builtin
    of "__builtin_popcount", "__builtin_clz", "__builtin_ctz": 32
    of "__builtin_popcountll", "__builtin_clzll", "__builtin_ctzll": 64
    else: raiseAssert "arkham a64n: bit builtin not yet implemented: " & builtin
  if builtin in ["__builtin_clz", "__builtin_clzll"]:
    g.emitClzBuiltin(argCurs, bits)
    return
  if builtin in ["__builtin_ctz", "__builtin_ctzll"]:
    g.emitCtzBuiltin(argCurs, bits)
    return
  let arg = g.md.intArgRegs[0]
  let scratch = g.md.intArgRegs[1]
  let mask = g.md.intArgRegs[2]
  let argSym = if argCurs[0].kind == Symbol: argCurs[0].symId else: NoSymId
  let useZbb = g.md.arch == Rv32 and Zbb in g.md.caps
  if bits == 64 and wordBits() == 32:
    # A 64-bit argument lives in two words on a 32-bit target. Materialize it
    # once, count each half, and add the two counts. `arg` is the low word and
    # the final result; the other argument registers serve as the high word
    # and the SWAR scratch. The caller's argument registers are unused here:
    # this is the whole call, and Leng calls are flat.
    let high = scratch
    let swar = g.md.intArgRegs[3]
    let wide = g.wideValueSlot(argCurs[0])
    g.releaseArgDest(arg, argSym)
    g.releaseStaleName(high)
    g.releaseStaleName(mask)
    g.releaseStaleName(swar)
    g.wideLoad(arg, wide, 0)
    g.wideLoad(high, wide, 1)
    g.releaseStaleName(arg)                # the count is raw from here on
    if useZbb:
      g.ab.tree CpopRv: (g.emReg(arg); g.emReg(arg))
      g.ab.tree CpopRv: (g.emReg(high); g.emReg(high))
    else:
      g.emitPopcountSw(arg, mask, swar, 32)
      g.emitPopcountSw(high, mask, swar, 32)
    g.binReg3(AddA64, arg, arg, high)
  else:
    g.releaseArgDest(arg, argSym)
    var aD = regLoc(arg, ScalarSlot)
    g.emitValue(argCurs[0], aD)
    if aD.kind != InReg or aD.r != arg:
      g.place(aD, arg)
    g.unbindTemp(arg)
    g.releaseStaleName(arg)                # the count is raw from here on
    g.releaseStaleName(scratch)
    g.releaseStaleName(mask)
    if g.md.arch == Arm64:
      g.emitPopcountNeon(arg, arg, bits, g.md.floatArgRegs[0])
    elif useZbb:
      g.ab.tree CpopRv: (g.emReg(arg); g.emReg(arg))
    else:
      g.emitPopcountSw(arg, scratch, mask, bits)
  if g.md.intRetReg != arg:
    g.movReg(g.md.intRetReg, arg)

# ── Cortex-M atomics: LDREX/STREX, and the barrier is a separate instruction ──
# ARMv7-M has the exclusive pair and NOTHING else: no acquire/release form of a
# load or a store (that is ARMv8-M), and no 64-bit exclusive pair at all. So an
# atomic here is three things the AArch64 lowering gets for free from its
# opcodes — a `dmb` in front, the retry loop, and a `dmb` behind — and a 64-bit
# cell is refused by name rather than split into two claims, which would be two
# atoms and not one.
#
# The scratch is `bridgeRegs` (r10/r11/r8), which is the same choice AArch64
# makes (x14/x15/x16): the sequence needs exactly three registers nothing else
# may hold — the observed value, the value to store, and the status — and those
# three are the ones the allocator never assigns.

# ── stores ───────────────────────────────────────────────────────────────────

proc storeScalar*(g: var CodeGen; dst, v: Location) =
  ## Move a just-computed scalar `v` into a scalar home `dst`, releasing `v` if a temp.
  case dst.kind
  of InReg: g.place(v, dst.r)
  of InFReg:
    let bits = dst.typ.size * 8
    if v.kind in {NamedStack, Mem, Glob}: g.placeF(v, dst.f, bits)
    elif v.kind == InFReg and v.f != dst.f:
      g.fmovF(dst.f, v.f, bits)
      if v.isTemp: g.unbindFTmp(v.f)
  of NamedStack:
    let bits = dst.typ.size * 8
    # Decided by `memToMemBridgeDemand`, executed here — see the x86-64 twin.
    let need = memToMemBridgeDemand(g.md, dst, v)
    if dst.typ.isFloat:
      if need.fregs > 0:
        let fs = g.takeFBridge(bits)
        g.placeF(v, fs, bits)
        g.emFloatScalarStore(dst.name, fs, bits)
        g.dropFBridge(fs)
      elif v.kind == InFReg:
        g.emFloatScalarStore(dst.name, v.f, bits)
        # The register still holds what the slot now holds: keep that instead of
        # killing the binding, and the next read of `dst` comes from the register.
        if v.isTemp and not g.mirrorFStored(v.f, dst): g.unbindFTmp(v.f)
      else: raiseAssert "arkham a64n: float scalar store rhs " & $v.kind
    else:
      if need.gprs > 0:
        let b = g.takeBridge(need.slot)
        if v.kind == Imm: g.placeImm(b, v) else: g.place(v, b)
        g.emScalarStore(dst.name, b)
        g.dropBridge b
      elif v.kind == InReg:
        g.emScalarStore(dst.name, v.r)
        if v.isTemp and not g.mirrorStored(v.r, dst): g.unbindTemp(v.r)
      else: raiseAssert "arkham a64n: scalar store rhs " & $v.kind
  else: raiseAssert "arkham a64n: scalar store dst " & $dst.kind

# ── aggregates ───────────────────────────────────────────────────────────────

proc aggrArgAddr*(g: var CodeGen; a: Cursor; dst: Reg) =
  ## Put the ADDRESS of an aggregate call-argument SOURCE into `dst` (a usable scratch
  ## register). Mirrors the register-marshalling source dispatch — a symbol local/global,
  ## a by-ref param pointer already in a register, an lvalue, or an `oconstr`/`aconstr`
  ## built into a temp — but yields an address, which the stack-passed path reads through.
  if a.kind == TagLit and a.exprKind in {DotC, DerefC, AtC, PatC}:
    g.aggrAddrInto(a, dst, addrSlot(), doBind = false)
  elif a.kind == Symbol:
    case g.lookupSym(a.symId).cat
    of scGlobal: g.emGlobalAddr(dst, a.symId)
    of scTvar: g.genTlvAddr(a.symId, dst)
    else:
      let home = a.symId
      let hl = g.plan.locationOfSym(home, cursorToPosition(g.buf[], a))
      if hl.kind == InReg: g.movReg(dst, hl.r)          # by-ref param: pointer already in a reg
      elif hl.kind == StackPtr: g.emScalarLoad(dst, hl.ptrName)   # its slot holds the pointer
      elif hl.kind == InRegPair:
        # A ≤16B by-value aggregate the allocator kept in a GPR PAIR — it has no
        # address at all, so there is nothing to `lea`. Give it one: a slot of its own,
        # written from the pair.
        #
        # The fall-through used to emit `lea dst, <name>` for this, naming a `(s)` var
        # that was never declared, because a pair home declares none — the eightbytes
        # ARE the fields and every other reader gets at them positionally
        # (`aggrWordsToFromRegs` returns early on `InRegPair` for exactly that reason).
        # nifasm caught it as "Unknown or invalid symbol". `semos.runEval` is the shape
        # that reaches it: its `sourceDir: string` is pair-homed, and the
        # `runProgram(…)` call it feeds needs NINE argument words, so that one argument
        # is marshalled onto the outgoing stack — the one path that wants an address.
        #
        # No extra scratch: `dst` is the bridge being filled, so take the slot's address
        # into it first and store the pair words THROUGH it. And no partial tail to
        # worry about — `canHomeInRegPair` admits only 8/16-byte aggregates whose every
        # field is a full 8-byte word at an 8-byte offset, so whole eightbytes are exact.
        let ptyp = g.getType(a)
        if ptyp.kind != Symbol:
          raiseAssert "arkham a64: register-pair aggregate of non-nominal type: " & g.spelling(home)
        let slot = g.lengSym(synth("pairaddr") & $g.posOf(a) & ".0")
        g.emStackVar(slot, ptyp.symId)
        g.ab.tree LeaA64: (g.emReg dst; g.ab.sym slot)
        for k in 0 ..< aggrWordCount(g.prog, ptyp.symId):
          g.ab.tree MovA64: (g.emWordThroughPtr(dst, k); g.emReg pairWord(hl, k))
      else: g.ab.tree LeaA64: (g.emReg dst; g.ab.sym home)
  else:                                                 # oconstr/aconstr → build into a temp, then &temp
    let pos = g.posOf(a)
    let home = g.lengSym(synth("aggtmp") & $pos & ".0")
    g.emTypedStackVar(home, g.getType(a))
    g.varType[home] = g.getType(a).symId
    g.genStore(a, namedStackLoc(home, g.exprSlot(a)))
    g.ab.tree LeaA64: (g.emReg dst; g.ab.sym home)

proc marshalStackAggrArg(g: var CodeGen; a: Cursor; paramNm: SymId) =
  ## Write an aggregate call argument that did NOT fit the integer arg registers to its
  ## outgoing stack slot(s) `(mem (sp) (arg paramNm [k]))`. The fixed frame keeps SP
  ## constant, so the source is read and the slots written at stable offsets — no
  ## held-scratch survivors across a `sub sp`. A >16B aggregate passes ONE pointer word;
  ## a ≤16B by-value one passes its eightbytes (a FULL eightbyte as a raw `(u 64)` word,
  ## a trailing PARTIAL eightbyte through `loadAggrTail` — exact bytes, no over-read).
  ##
  ## Both staging bridges are live here (the source address and the word carrier), so
  ## the one tail shape that would need a third scratch — a 3/5/6/7-byte aggregate,
  ## which has neither a single covering load nor a full word to borrow from — spends
  ## the source address instead, after its last read.
  g.bridgeStep("a stack-passed aggregate argument", bdTwoInRegs)
  let tcur = g.getType(a)
  if tcur.kind != Symbol:
    raiseAssert "arkham a64: aggregate stack-arg of non-nominal type"
  let tn = tcur.symId
  let sz = aggrByteSize(g.prog, tn)
  let byRef = sz > g.md.aggrByRefThreshold
  let src = g.takeBridge()
  g.aggrArgAddr(a, src)                                 # &source (by-value) / the pointer (by-ref)
  if byRef:
    g.ab.tree MovA64:
      g.ab.tree MemX: (g.emReg SP; g.ab.tree ArgX: g.ab.sym paramNm)
      g.emReg src
  else:
    let w = g.takeBridge(avoid = src)
    let mw = wordSize()          # the ABI marshalling word (see aggrWordCount)
    for i in 0 ..< aggrWordCount(g.prog, tn):
      if sz - i * mw >= mw:
        g.ab.tree MovA64: (g.emReg w; g.emWordThroughPtr(src, i))
      else:
        # The source address is not read again after the last word, so the tail may
        # consume it — which is what lets a 3/5/6/7-byte aggregate load with the two
        # bridges this step holds (see `loadAggrTail`).
        g.loadAggrTail(w, src, sz, i * mw, baseDies = true)
      g.ab.tree MovA64:
        g.ab.tree MemX:
          g.emReg SP
          g.ab.tree ArgX: (g.ab.sym paramNm; g.ab.intLit i.int64)
        g.emReg w
    g.dropBridge w
  g.dropBridge src

proc genNestedAggrField(g: var CodeGen; dst: Location; valC, fty: Cursor) =
  ## Materialize an aggregate field value `valC` (a nested `oconstr`/`aconstr`, an
  ## aggregate symbol, …) of declared field type `fty` into the sub-aggregate at field
  ## `dst`: build it into a synthetic temp through the general `genStore` (which
  ## recurses for deeper nesting) WITHOUT holding a bridge, then copy that temp through
  ## the field address. Computing the field pointer AFTER the recursive build keeps only
  ## two bridges live at once (the field ptr + the word-transfer temp), so nesting is
  ## not depth-bounded by the bridge count.
  if fty.kind != Symbol:
    raiseAssert "arkham a64n: nested aggregate field of non-nominal type"
  let ntn = fty.symId
  let pos = g.posOf(valC)
  let tmpName = g.lengSym(synth("nctmp") & $pos & ".0")
  g.emTypedStackVar(tmpName, fty)
  g.varType[tmpName] = ntn
  g.genStore(valC, namedStackLoc(tmpName, slotOf(g.prog, fty)))    # build (no bridge held)
  # The field pointer and the word temp are live together; the source inside
  # `flatCopyToPtr` is a NAMED slot and costs no register (`AggrEnd`), which is
  # what took this step from three bridges to two.
  g.withBridges(bdTwoInRegs, "a nested-aggregate field copy"):
    let fptr = g.takeBridge()
    g.emFieldAddr(dst, fptr)
    let tmp = g.takeBridge(avoid = fptr)
    g.flatCopyToPtr(tmpName, aggrByteSize(g.prog, ntn), fptr, tmp)
    g.dropBridge tmp
    g.dropBridge fptr

proc genFieldStore*(g: var CodeGen; dst: Location; valC: Cursor) =
  ## Store value `valC` into the aggregate-field destination `dst` — the `Field` case of
  ## `genStore`, and the ONE per-field store behind `genConstr`. A scalar/float/pointer
  ## field emits its value into the field operand (a POINTER field reinterprets a scalar
  ## via `(cast (ptr …) reg)` for nifasm's strict typing); a nested aggregate field
  ## recurses through `genNestedAggrField`. No per-field special-casing at the call site.
  if dst.typ.kind == AMem and containsEmptyAconstr(valC):
    # Built in place: through a temp it would cost a stack slot as big as the
    # field and a copy over every word of it — for an empty `(aconstr T)` (or a
    # constructor holding one) that is a size the IR does not show. Holding the
    # field address across the build is sound: field values are flat operands
    # (xelim hoisted the calls). The x64 twin has the story.
    if dst.base.kind == FbReg and g.rb.isBoundTemp(dst.base.reg):
      # The base is a scratch of the build itself: move it onto the field and
      # back rather than taking a register per nesting level.
      let r = dst.base.reg
      let off = fieldByteOffset(g.prog, dst.aggrType, dst.field)
      if off != 0: g.binImm(AddA64, r, off)
      g.genAggrInPlace(valC, r)
      if off != 0: g.binImm(SubA64, r, off)
    else:
      let fptr = g.takeFillReg("an in-place field address")
      g.emFieldAddr(dst, fptr)
      g.genAggrInPlace(valC, fptr)
      g.dropFillReg fptr
  elif dst.typ.kind == AMem:                            # nested aggregate field
    let ftyCur = g.fieldTypeByName(dst.aggrType, dst.field)
    g.genNestedAggrField(dst, valC, ftyCur)
  else:                                                 # scalar / float / pointer field
    var v: Location
    if g.isFloatExpr(valC):
      # Seed the rhs target with the FIELD's slot rather than leaving it
      # `dontCare` — the same lesson as the `Mem` destination in `genStore`,
      # which this path had not learned. A float LITERAL picks its bit pattern
      # from the destination slot (`emitFValue`) and the `fstr` below takes its
      # width from `v.typ`; with neither known both default to 64, so a
      # `float32` field gets the DOUBLE pattern written EIGHT bytes wide, over
      # whatever field follows it. `dst.typ` is the field's own slot here (the
      # `AMem` case returned above), so the destination type is the authority.
      v = (if dst.typ.kind == AFloat: Location(kind: Undef, typ: dst.typ)
           else: dontCare)
      g.emitFValue(valC, v)
    else:
      v = needsReg(g.valueSlot(valC))                   # single-use (allocSingleUse's shape)
      g.emitValue(valC, v)
    if v.kind == InFReg or v.typ.isFloat:               # float field
      let bits = if v.typ.size == 4: 32 else: 64
      var fr = NoFReg
      var fb = false
      if v.kind == InFReg: fr = v.f
      else:                                             # eftmp spill (pool-dry) → bridge
        fr = g.takeFBridge(bits); g.placeF(v, fr, bits); fb = true
      g.ab.tree FstrA64: (g.emFieldOperand(dst); g.emFReg(fr, bits))
      if fb: g.dropFBridge(fr)
      elif v.isTemp: g.unbindFTmp(v.f)
    else:
      var fty = resolveType(g.prog, g.fieldTypeByName(dst.aggrType, dst.field))
      var vr = NoReg
      var vb = NoReg
      if v.kind == InReg: vr = v.r
      else:                                             # etmp spill (pool-dry) → bridge
        vb = g.takeBridge(v.typ); g.place(v, vb); vr = vb
      g.ab.tree MovA64:
        g.emFieldOperand(dst)
        if isPtrType(fty):
          g.ab.tree CastX:
            g.genTypeBody(fty)
            g.emReg vr
        else: g.emReg vr
      if vb != NoReg: g.dropBridge vb
      elif v.kind == InReg and v.isTemp: g.unbindTemp(v.r)

proc constrFieldStores*(g: var CodeGen; c: Cursor; base: Location) =
  ## The ONE field-store loop behind `genConstr`/`genConstrIntoLval`/nested fields:
  ## walk `(oconstr T child*)` and store each value into its field via the uniform
  ## `genStore`. `base` names the destination aggregate — a stack slot (`NamedStack`)
  ## or an lvalue subtree (`Mem`, pre-materialized by the caller).
  ##
  ## A child is one of: a `(kv field value)`; a nested `(oconstr BaseT …)` (an
  ## INHERITED base sub-object — recurse, storing the base's fields BY NAME into the
  ## same destination, since nifasm flattens inherited fields); or a leading BARE
  ## value (the inherited base's positional initializer — the RTTI/vtable header at
  ## offset 0; `aggrLayout` lists base fields first). Mirrors the leng C backend.
  var base = base
  var loaded = NoReg
  if base.kind == StackPtr:
    loaded = g.takeBridge()
    g.emScalarLoad(loaded, base.ptrName)
    base = regLoc(loaded, ScalarSlot)
  var tc = c; inc tc                                    # the constructed type symbol
  let typeSym = tc.symId
  # A UNION constructor is the one that is NOT total — the x64 twin
  # (`x64/value.constrFieldStores`) carries the full reasoning. In short:
  # `(oconstr T …)` names every field of an object, which is what lets this back
  # end store exactly what is listed and zero nothing, but a union's members
  # share storage so only the ACTIVE one is named — and `defaultvalues` names
  # none at all for a default. The C back end never noticed; a designated
  # initializer zeroes what it does not mention.
  #
  # `&u` is taken as `&u.<first member>`: a union's members all sit at offset 0,
  # so that IS the union's address, and `emFieldAddr` already handles every base
  # form this side has.
  if typeSymIsUnion(g.prog, typeSym):
    let un = aggrByteSize(g.prog, typeSym)
    let ulay = aggrLayout(g.prog, typeSym)
    if un > 0 and ulay.len > 0:
      let m0 = ulay[0].name
      let mSlot = g.fieldSlotByName(typeSym, m0)
      let udst =
        case base.kind
        of NamedStack: fieldLoc(typeSym, m0, base.name, mSlot)
        of InReg:      fieldLocReg(typeSym, m0, base.r, mSlot)
        of Mem:        fieldLocLval(typeSym, m0, base.cur, mSlot)
        else: raiseAssert "arkham a64n: bad union oconstr base " & $base.kind
      let up = g.takeBridge(ScalarSlot)
      g.emFieldAddr(udst, up)
      let uz = g.takeBridge(ScalarSlot, avoid = up)
      g.movImm(uz, 0)
      g.emZeroBytesThroughPtr(up, uz, un)
      g.dropBridge uz
      g.dropBridge up
  var cc = c
  cc.into:
    skip cc                                             # the constructed type
    var posIdx = 0                                      # positional (inherited-base) value index
    template storeField(field: SymId; valC: Cursor) =
      let fSlot = g.fieldSlotByName(typeSym, field)
      let fdst =
        case base.kind
        of NamedStack: fieldLoc(typeSym, field, base.name, fSlot)
        of InReg:      fieldLocReg(typeSym, field, base.r, fSlot)
        of Mem:        fieldLocLval(typeSym, field, base.cur, fSlot)
        else: raiseAssert "arkham a64n: bad oconstr base " & $base.kind
      g.genStore(valC, fdst)
    while cc.hasMore:
      if cc.kind == TagLit and cc.exprKind == OconstrC:
        g.constrFieldStores(cc, base)                  # nested inherited-base sub-object
      elif cc.substructureKind == KvU:
        var kv = cc
        kv.into:
          let field = kv.symId; inc kv
          storeField(field, kv)
          while kv.hasMore: skip kv                     # optional inherited-depth INTLIT
      else:                                             # leading bare inherited-base value
        storeField(aggrLayout(g.prog, typeSym)[posIdx].name, cc)
        inc posIdx
      skip cc
  if loaded != NoReg: g.dropBridge loaded

when not defined(nimony):
  {.pragma: untyped.}

proc genZeroFill*(g: var CodeGen; p: Reg; total: int) =
  ## Write `total` zero bytes at `[p]` — an empty `(aconstr T)`, the all-zero
  ## array — as a RUNTIME word loop plus a sub-word tail, never one store per
  ## element (a small array is unrolled). `p` is a register the caller owns
  ## (`takeFillReg`, not a bridge); the loop advances it and moves it back before
  ## returning, so an enclosing in-place build can go on using it. The zero and
  ## the counter are bridges. (The x64 twin is `x64/value.genZeroFill`.)
  if total <= 0: return
  let w = wordSize()
  let words = total div w
  let looped = words > 8
  g.withBridges(bdTwoInRegs, "an all-zero array fill"):
    let z = g.takeBridge()
    g.movImm(z, 0)
    if looped:
      let cnt = g.takeBridge(avoid = z)
      g.movImm(cnt, words)
      let done = g.freshLabel()
      g.emitLoop:
        g.ab.tree MovA64: (g.emScalarAtOff(p, 0, w); g.emReg z)
        g.binImm(AddA64, p, w)
        g.binImm(SubA64, cnt, 1)
        g.ab.tree CmpA64: (g.emReg cnt; g.ab.intLit 0)
        g.emBr(BeqA64, done)
      g.emLab done
      g.dropBridge cnt
      g.emZeroBytesThroughPtr(p, z, total - words * w)
    else:
      g.emZeroBytesThroughPtr(p, z, total)
    g.dropBridge z
  if looped: g.binImm(SubA64, p, words * w)

template aconstrElemStores*(g: var CodeGen; c: Cursor; i, destOp, addrOp: untyped) {.untyped.} =
  ## An EMPTY `(aconstr T)` never gets here: every caller fills it through one
  ## address register with `genZeroFill`.
  block:
    var tc = c; inc tc
    let elemTyRaw = innerType(g.prog, resolveType(g.prog, tc))  # nominal element type
    let elemSlot = slotOf(g.prog, elemTyRaw)
    let et = resolveType(g.prog, elemTyRaw)
    let etIsPtr = isPtrType(et)
    var cc = c
    cc.into:
      skip cc
      var i {.inject.} = 0
      while cc.hasMore:
        let valC = cc
        if elemSlot.kind == AMem and containsEmptyAconstr(valC):
          # Built in place, for the reason `genFieldStore` gives.
          let eptr = g.takeFillReg("an in-place element address")
          g.ab.tree LeaA64: (g.emReg eptr; addrOp)     # &element[i]
          g.genAggrInPlace(valC, eptr)
          g.dropFillReg eptr
          inc i
          skip cc
          continue
        if elemSlot.kind == AMem:                       # nested aggregate element
          let ntn = elemTyRaw.symId
          let pos = g.posOf(valC)
          let tmpName = g.lengSym(synth("nctmp") & $pos & ".0")
          g.emTypedStackVar(tmpName, elemTyRaw)
          g.varType[tmpName] = ntn
          g.genStore(valC, namedStackLoc(tmpName, elemSlot))   # build (no bridge held)
          g.withBridges(bdTwoInRegs, "an `aconstr` aggregate element copy"):
            let eptr = g.takeBridge()
            g.ab.tree LeaA64: (g.emReg eptr; addrOp)   # &element[i]
            let tmp = g.takeBridge(avoid = eptr)
            g.flatCopyToPtr(tmpName, aggrByteSize(g.prog, ntn), eptr, tmp)
            g.dropBridge tmp
            g.dropBridge eptr
          inc i
          skip cc
          continue
        if g.isWideSlot(elemSlot):
          # A 64-bit array element. `destOp` is an `(at …)` operand typed with
          # the ELEMENT type, and a 64-bit-typed move is not one this target has
          # — the eight bytes go through the element's address instead. The value
          # is produced FIRST, because it may contain a call and the address
          # register would not survive one.
          let wnm = g.wideValueIntoTemp(valC)
          let ew = g.takeBridge()
          g.ab.tree LeaA64: (g.emReg ew; addrOp)
          g.wideCopyToAddr(wnm, ew)
          g.dropBridge ew
          inc i
          skip cc
          continue
        var v: Location
        if g.isFloatExpr(valC):
          # The ELEMENT's slot, not `dontCare`: `elemSlot` is the authority
          # for a float literal's bit pattern and for the `fstr` width below,
          # so an unseeded `[1.5'f32, …]` initializer wrote the double
          # pattern and every element read back as 0.0.
          v = (if elemSlot.kind == AFloat: Location(kind: Undef, typ: elemSlot)
               else: dontCare)
          g.emitFValue(valC, v)
        else:
          v = needsReg(ScalarSlot)
          g.emitValue(valC, v)
        if v.kind == InFReg or v.typ.isFloat:
          let bits = if v.typ.size == 4: 32 else: 64
          var fr = NoFReg
          var fb = false
          if v.kind == InFReg: fr = v.f
          else:                                         # eftmp spill (pool-dry) → bridge
            fr = g.takeFBridge(bits); g.placeF(v, fr, bits); fb = true
          g.ab.tree FstrA64: (destOp; g.emFReg(fr, bits))
          if fb: g.dropFBridge(fr)
          elif v.isTemp: g.unbindFTmp(v.f)
        else:
          var etc = et
          var vr = NoReg
          var vb = NoReg
          if v.kind == InReg: vr = v.r
          else:                                         # etmp spill (pool-dry) → bridge
            vb = g.takeBridge(v.typ); g.place(v, vb); vr = vb
          g.ab.tree MovA64:
            destOp
            if etIsPtr:
              g.ab.tree CastX:
                g.genTypeBody(etc)
                g.emReg vr
            else: g.emReg vr
          if vb != NoReg: g.dropBridge vb
          elif v.kind == InReg and v.isTemp: g.unbindTemp(v.r)
        inc i
        skip cc

proc genConstr*(g: var CodeGen; c: Cursor; dst: Location) =
  ## `dst` is the destination aggregate's own location — a `NamedStack` slot, or a
  ## `StackPtr` whose pointer `constrFieldStores` loads into a base register. (It used
  ## to take the NAME and rebuild a `NamedStack` from it, which erased the difference
  ## and left the pointer case to a predicate re-derived downstream.)
  g.constrFieldStores(c, dst)

proc genAconstr*(g: var CodeGen; c: Cursor; dst: Location) =
  ## Emit `(aconstr ArrayT e0 e1 …)` into the aggregate destination `dst`. The array
  ## twin of `genConstr`, and it takes the same `Location` for the same reason: a
  ## `NamedStack` slot IS the array, while a `StackPtr` slot holds a POINTER to it (a
  ## by-ref aggregate param whose pointer the allocator could not keep in a register).
  ## Addressing `(at name idx)` in the second case would write the elements over the
  ## pointer's own 8 bytes and on up the stack, so load the pointer and store through
  ## it — exactly what `constrFieldStores` does for the `oconstr` twin.
  if isEmptyAconstr(c):
    # The all-zero array: its address into a fill register, not a bridge —
    # `genZeroFill` needs both bridges RV32 has.
    let p = g.takeFillReg("an all-zero array address")
    if dst.kind == StackPtr: g.emScalarLoad(p, dst.ptrName)
    else: g.ab.tree LeaA64: (g.emReg p; g.ab.sym dst.name)
    g.genZeroFill(p, typeSizeAlign(g.prog, sub(c))[0])
    g.dropFillReg p
  elif dst.kind == StackPtr:
    let base = g.takeBridge()
    g.emScalarLoad(base, dst.ptrName)
    var atc = c; inc atc                                # the array type
    let elemTy = innerType(g.prog, resolveType(g.prog, atc))
    g.aconstrElemStores(c, i, g.emPtrElemMem(base, elemTy, i), g.emPtrElemAt(base, elemTy, i))
    g.dropBridge base
  else:
    g.aconstrElemStores(c, i, g.emAggrElemMem(dst.name, i), g.emAggrElemAt(dst.name, i))

proc genConstrIntoLval*(g: var CodeGen; c: Cursor; lhs: Cursor) =
  g.prematLval(lhs)
  g.constrFieldStores(c, memLoc(lhs, ScalarSlot))            # base = the lvalue subtree
  g.unbindLvalTemps(lhs)

proc genAconstrIntoLval*(g: var CodeGen; c: Cursor; lhs: Cursor) =
  if isEmptyAconstr(c):
    # The all-zero array: `&lhs` into one fill register, then fill through it.
    let p = g.takeFillReg("an all-zero array address")
    g.aggrAddrInto(lhs, p, ScalarSlot, doBind = false)
    g.genZeroFill(p, typeSizeAlign(g.prog, sub(c))[0])
    g.dropFillReg p
    return
  g.prematLval(lhs)
  g.aconstrElemStores(c, i, g.emLvalElemMem(lhs, i), g.emLvalElemAt(lhs, i))
  g.unbindLvalTemps(lhs)

proc genAggrInPlace*(g: var CodeGen; c: Cursor; p: Reg) =
  ## Build the constructor `c` — an `oconstr` or `aconstr` that
  ## `containsEmptyAconstr` — straight into the aggregate at `[p]`; `p` holds that
  ## address again afterwards. A `conv`/`cast` of one is byte-transparent.
  var x = c
  while x.kind == TagLit and x.exprKind in {ConvC, CastC}:
    x = sub(x)
    skip x                                              # the target type
  if x.kind != TagLit:
    raiseAssert "arkham " & g.md.targetName & ": in-place aggregate build of " & $x.kind
  case x.exprKind
  of OconstrC: g.constrFieldStores(x, regLoc(p, ScalarSlot))
  of AconstrC:
    var atc = sub(x)                                    # the array type
    if isEmptyAconstr(x):
      g.genZeroFill(p, typeSizeAlign(g.prog, atc)[0])  # straight through `p`
      return
    let elemTy = innerType(g.prog, resolveType(g.prog, atc))
    g.aconstrElemStores(x, i, g.emPtrElemMem(p, elemTy, i), g.emPtrElemAt(p, elemTy, i))
  else:
    raiseAssert "arkham " & g.md.targetName & ": in-place aggregate build of " & $x.exprKind

proc genBaseobj*(g: var CodeGen; c: Cursor; dst: Location) =
  ## `(baseobj BaseType depth value)` — an object→base up-conversion (slicing). The base
  ## sub-object is laid out FIRST (offset 0), so the base view is the value's prefix: build
  ## the (derived) `value` into a synthetic temp, then copy the BaseType fields into the
  ## aggregate destination `dst`. Mirror of the x64 path (a64 copies field-by-field).
  assert dst.kind == NamedStack, "arkham a64n: baseobj into " & $dst.kind
  var cc = c
  cc.into:
    let baseTy = cc; skip cc                              # base type (a Symbol)
    skip cc                                               # depth — ignored
    let valC = cc
    let pos = g.posOf(valC)
    let derivedTy = g.getType(valC)
    let dtmp = g.lengSym(synth("botmp") & $pos & ".0")
    g.emTypedStackVar(dtmp, derivedTy)
    g.varType[dtmp] = derivedTy.symId
    g.genStore(valC, namedStackLoc(dtmp, g.exprSlot(valC)))   # build derived
    # The base view is the derived value's PREFIX (base fields first, offset 0), so a
    # flat copy of `sizeof(BaseType)` bytes is exact — and unlike a per-field copy it
    # stays correct when a base field is itself an aggregate.
    g.withBridges(bdTwoInRegs, "a `baseobj` prefix copy"):
      let dptr = g.takeBridge()
      g.ab.tree LeaA64: (g.emReg dptr; g.ab.sym dst.name)
      let tmp = g.takeBridge(avoid = dptr)
      g.flatCopyToPtr(dtmp, aggrByteSize(g.prog, baseTy.symId), dptr, tmp)
      g.dropBridge tmp
      g.dropBridge dptr
    while cc.hasMore: skip cc

proc aggrAddrLoc*(g: var CodeGen; loc: Location; dest: Reg) =
  ## Address of an aggregate DESTINATION location into the (bound) `dest` — the dst twin
  ## of `aggrAddrInto`.
  case loc.kind
  of NamedStack:
    g.ab.tree LeaA64:
      g.emReg dest
      g.ab.sym loc.name
  of StackPtr: g.emScalarLoad(dest, loc.ptrName)   # the slot already holds the address
  of Glob: g.emGlobalAddr(dest, loc.name)
  of Tvar: g.genTlvAddr(loc.name, dest)
  of Mem: g.aggrAddrInto(loc.cur, dest, addrSlot(), doBind = false)
  else: raiseAssert "arkham a64n: aggrAddrLoc of " & $loc.kind

proc genAggrCopyStore*(g: var CodeGen; rhs: Cursor; dst: Location; size: int;
                       srcSlot = NoSymId) =
  ## THE whole-aggregate copy `dst = rhs`: reduce BOTH sides to an address in a register
  ## (`aggrAddrLoc`/`aggrAddrInto`), then `copyAggr`. The allocator reserved
  ## `[dstAddr, srcAddr]`; the per-field transfer register is a staging bridge (x14/x15),
  ## taken here — both addresses are already in `a[0]`/`a[1]`, so a bridge is free — sparing
  ## a pool GPR so the copy fits under high register pressure.
  ## `srcSlot`: copy out of that named stack slot instead of `rhs` (the
  ## `aggtmp` a self-reading constructor was built in; `rhs` is then only the
  ## constructor, for its type).
  g.bridgeStep("a whole-aggregate copy", bdTwoInRegs)
  # Emit-time picks: pool temp, else callee-saved survivor, else a staging
  # bridge — the copy crosses no call, so even a bridge-backed address is safe
  # and the acquisition is total. (When both bridges serve as addresses, the
  # transfer register falls back to the produce bridge x16 below.)
  let srcPair =
    if rhs.kind == Symbol and srcSlot == NoSymId: g.plan.homeOfSym(rhs.symId) else: noLoc
  if dst.kind == InRegPair or srcPair.kind == InRegPair:
    var tn = NoTypeSym
    if rhs.kind == Symbol: tn = g.varType.getOrDefault(rhs.symId, NoTypeSym)
    if tn == NoTypeSym and not cursorIsNil(dst.typ.typ) and dst.typ.typ.kind == Symbol:
      tn = dst.typ.typ.symId
    if tn == NoTypeSym:
      let t = g.getType(rhs)
      if t.kind == Symbol: tn = t.symId
    let nwords = aggrWordCount(g.prog, tn)
    if dst.kind == InRegPair and srcPair.kind == InRegPair:
      for i in 0 ..< nwords:
        let d = pairWord(dst, i)
        let s = pairWord(srcPair, i)
        if d != s: g.movReg(d, s)
    elif dst.kind == InRegPair:
      let addrR = g.takeBridge()
      if srcSlot != NoSymId:
        g.ab.tree LeaA64: (g.emReg addrR; g.ab.sym srcSlot)
      elif rhs.kind == Symbol:
        g.aggrAddrInto(rhs, addrR, addrSlot(), doBind = true)
      else:
        g.emitLvalue(rhs)
        g.aggrAddrInto(rhs, addrR, addrSlot(), doBind = true)
        g.freeLvalTemps(rhs)
      for i in 0 ..< nwords:
        g.ab.tree MovA64:
          g.emReg pairWord(dst, i)
          g.emWordThroughPtr(addrR, i)
      g.dropBridge addrR
    else:
      # src InRegPair → memory dest
      let addrR = g.takeBridge()                 # already bound by `takeBridge`
      # A `Mem` destination's embedded base/index values — and the a64 stride scratch
      # a non-scale element size needs — are decided by the lvalue WALK, exactly as in
      # the general copy path below. Without it `aggrAddrLoc` re-emits the address tree
      # with nothing reserved, and a 16-byte element (`s[i] = e` on a `seq[HashEntry]`)
      # has no addressing scale to fold into: nifasm rejects the 2-operand `(at …)`.
      if dst.kind == Mem: g.emitLvalue(dst.cur)
      g.aggrAddrLoc(dst, addrR)
      if dst.kind == Mem: g.freeLvalTemps(dst.cur)
      for i in 0 ..< nwords:
        g.ab.tree MovA64:
          g.emWordThroughPtr(addrR, i)
          g.emReg pairWord(srcPair, i)
      g.dropBridge addrR
    return
  var a0, a1: Reg
  var h0 = dontCare
  var h1 = dontCare
  var b0 = NoReg
  var b1 = NoReg
  let early = g.plan.withheld != {}        # both ends' parts with nothing held
  if early:
    if dst.kind == Mem: (g.emitLvalue(dst.cur); g.evalLvalParts(dst.cur))
    if srcSlot == NoSymId and rhs.kind == TagLit: (g.emitLvalue(rhs); g.evalLvalParts(rhs))
  block:
    var r = g.pickTempReg()
    if r == NoReg: r = g.pickHeldReg(canSpill = true)
    # Before a bridge: any register with no LIVE binding (`pickUnboundReg`). The copy
    # crosses no call, so a caller-saved one is as good as a survivor — and every
    # bridge left free here is one the two addresses' own materialization can use.
    if r == NoReg: r = g.pickUnboundReg()
    if r != NoReg:
      g.pickedRegs.incl r; h0 = regLoc(r, ScalarSlot, isTemp = true); a0 = r
    else:
      b0 = g.takeBridge(); a0 = b0
  if dst.kind == Mem and not early:
    g.emitLvalue(dst.cur)                  # pick the dst lvalue's embedded values
  g.bindTemp(a0, ScalarSlot); g.aggrAddrLoc(dst, a0)             # &dst
  if dst.kind == Mem: g.freeLvalTemps(dst.cur)
  # The SOURCE register is reserved only NOW, after `&dst` is in `a0`. Reserving
  # both up front used to hand the two bridges out before either address was
  # materialized — and materializing a `Mem` destination whose base or index is
  # itself spilled needs a bridge of its own (`reloadMemBase`), which was then
  # gone. Deferring costs nothing: `a1` is not read until `&rhs` is emitted, and
  # any bridge the destination borrowed is back by then.
  block:
    var r = g.pickTempReg()
    if r == NoReg: r = g.pickHeldReg(canSpill = true)
    if r == NoReg: r = g.pickUnboundReg()
    if r != NoReg:
      g.pickedRegs.incl r; h1 = regLoc(r, ScalarSlot, isTemp = true); a1 = r
    else:
      b1 = g.takeBridge(avoid = b0); a1 = b1
  g.bindTemp(a1, ScalarSlot)
  if srcSlot != NoSymId:
    g.ab.tree LeaA64: (g.emReg a1; g.ab.sym srcSlot)    # &aggtmp
  else:
    if rhs.kind == TagLit and not early:
      g.emitLvalue(rhs)                    # pick the src lvalue's embedded values
    g.aggrAddrInto(rhs, a1, addrSlot(), doBind = false)  # &rhs
    if rhs.kind == TagLit: g.freeLvalTemps(rhs)
  var tmp: Reg
  if b0 != NoReg and b1 != NoReg:
    tmp = g.takeProduceBridge(addrSlot())   # both staging bridges gone: r8/x16 serves
  else:
    tmp = g.takeBridge(addrSlot())
  g.copyAggr(a0, a1, size, tmp)
  g.dropBridge tmp                   # unbind (uniform for a bridge or x16)
  g.unbindTemp(a1); g.unbindTemp(a0)
  g.freeVal(h1); g.freeVal(h0)

proc genStore*(g: var CodeGen; rhs: Cursor; dst: Location) =
  ## The general destination-passing store: emit `rhs` so its value lands at `dst`. An
  ## aggregate COPY goes through the ONE `genAggrCopyStore`; constructors/calls/baseobj
  ## PRODUCE per-form; a scalar/float destination through `storeScalar`.
  g.bridgeStep("`genStore`")                            # I1 + I2
  # A `Mem` destination's `typ` is often the dont-care `ScalarSlot` (the lvalue
  # subtree is the authority, not the Location), so its width is read off the
  # subtree — otherwise a 64-bit `obj.field` store looks like a word one.
  let dstIsWide = (if dst.kind == Mem: g.isWideExpr(dst.cur)
                   else: g.isWideSlot(dst.typ))
  if dstIsWide or g.isWideExpr(rhs):
    if dst.kind == InReg:
      # The one register destination a wide value can legitimately have is the
      # ABI result register — `(ret …)` routes through here. Everything else
      # would be a 64-bit value asked to fit in 32 bits.
      if dst.r == g.md.intRetReg: g.wideRet(rhs)
      else:
        raiseAssert "arkham cortex-m: 64-bit value into register " & $dst.r
    else:
      g.emitWideIntoLoc(rhs, dst)
    return
  let (dstAggr, aggrSize) = g.dstAggrInfo(dst)
  if dstAggr and isAggrCopySrc(rhs):                         # the ONE whole-aggregate copy path
    g.genAggrCopyStore(rhs, dst, aggrSize)
    return
  if dstAggr and rhs.kind == TagLit and rhs.exprKind in {OconstrC, AconstrC} and
     constrReadsDst(rhs, dst, ordered = constrIsOrdered(g.prog, rhs)):
    # A constructor that reads its own destination (`v = V(x: p, y: v.x / p)`):
    # see the x64 twin. Build into an `aggtmp` slot, then copy it whole.
    let pos = g.posOf(rhs)
    let home = g.lengSym(synth("aggtmp") & $pos & ".0")
    g.emTypedStackVar(home, g.getType(rhs))
    let t = g.getType(rhs)
    if t.kind == Symbol: g.varType[home] = t.symId
    g.genStore(rhs, namedStackLoc(home, g.exprSlot(rhs)))
    g.genAggrCopyStore(rhs, dst, aggrSize, srcSlot = home)
    return
  if rhs.kind == TagLit and rhs.exprKind in {ConvC, CastC} and
     g.exprSlot(rhs).kind == AMem:
    # A distinct / representation-preserving conversion of an AGGREGATE (`Path(s)` for
    # `Path = distinct string`) is byte-transparent — store its underlying operand into
    # the same destination (allocator twin in `allocStore`).
    var inner = rhs
    inner.into:
      skip inner                                             # the target type
      g.genStore(inner, dst)                         # the operand → same dest
      while inner.hasMore: skip inner
    return
  if dst.kind in {NamedStack, StackPtr} and dst.typ.kind == AMem:
    # `StackPtr` reaches its aggregate through the slot's pointer; `NamedStack` IS it.
    let dstVar = (if dst.kind == StackPtr: dst.ptrName else: dst.name)
    let tn = (if dst.kind == StackPtr: dst.pointeeType else: g.varType.getOrQuit(dstVar))
    if rhs.kind == TagLit and rhs.exprKind == OconstrC: g.genConstr(rhs, dst)
    elif rhs.kind == TagLit and rhs.exprKind == AconstrC:
      g.genAconstr(rhs, dst)
    elif rhs.kind == TagLit and rhs.exprKind == CallC:
      if aggrByteSize(g.prog, tn) > 2 * wordSize():   # the same rule as `retIndirect`
        if dst.kind == StackPtr:
          g.emScalarLoad(g.indirectResultReg, dst.ptrName)
        else:
          g.ab.tree LeaA64: (g.emReg g.indirectResultReg; g.ab.sym dstVar)
        var d = dontCare
        g.emitCall(rhs, d, hiddenPtr = true)             # the callee writes through x8
      else:
        var d = dontCare
        g.emitCall(rhs, d)                               # ≤16B result in x0:x1
        g.regsToStruct(dstVar, tn, 0)
    elif rhs.kind == TagLit and rhs.exprKind == BaseobjC:
      g.genBaseobj(rhs, dst)                               # object→base slice
    else: raiseAssert "arkham a64n: aggregate store rhs " & $rhs.exprKind
  elif dst.kind in {Glob, Tvar} and dst.typ.kind == AMem:
    # Aggregate store into a GLOBAL or a THREADVAR: address it into a pointer scratch
    # and build/copy the aggregate THROUGH that pointer — `oconstr` field-by-field
    # (InReg base), a symbol by whole-aggregate copy, a call by its ABI (>16B → &g as
    # the hidden result ptr x8; ≤16B → the result regs x0:x1 stored through &g). The
    # &g address temp is a callee-saved survivor picked at emission (`takeHeld`), so
    # it also outlives the macOS TLV thunk behind a threadvar's `(adr …)`.
    if rhs.kind == TagLit and rhs.exprKind == CallC and
       dst.typ.size > g.md.aggrByRefThreshold:
      g.emAdr(g.indirectResultReg, dst.name)        # wide result: &g is the hidden ptr
      var d = dontCare
      g.emitCall(rhs, d, hiddenPtr = true)
    else:
      # The &g address scratch, held across the build: a callee-saved survivor
      # (a call rhs clobbers every volatile).
      var heldLoc = g.takeHeld("an aggregate global &g")
      let addrT = heldLoc.r
      g.bindTemp(addrT, ScalarSlot)
      # Materialize &g BEFORE anything else, the call rhs included: the value the
      # callee leaves in x0:x1 is exactly what a threadvar's TLV thunk would use as
      # its own argument and result register.
      g.emAdr(addrT, dst.name)
      if rhs.kind == TagLit and rhs.exprKind == OconstrC:
        g.constrFieldStores(rhs, regLoc(addrT, dst.typ))
      elif rhs.kind == TagLit and rhs.exprKind == AconstrC:
        var atc = rhs; inc atc                            # the array type
        let elemTy = innerType(g.prog, resolveType(g.prog, atc))
        if isEmptyAconstr(rhs):
          g.genZeroFill(addrT, typeSizeAlign(g.prog, atc)[0])  # the all-zero array
        else:
          g.aconstrElemStores(rhs, i, g.emPtrElemMem(addrT, elemTy, i), g.emPtrElemAt(addrT, elemTy, i))
      elif rhs.kind == TagLit and rhs.exprKind == CallC:  # ≤16B result in x0:x1
        var d = dontCare
        g.emitCall(rhs, d)
        g.regsToStructThroughPtr(addrT, g.getType(rhs).symId, 0)
      else: raiseAssert "arkham a64n: aggregate global store rhs " & $rhs.exprKind
      g.unbindTemp(addrT)
      g.freeVal(heldLoc)
  elif dst.kind in {Glob, Tvar}:                             # scalar/float/pointer global/tvar
    if dst.typ.kind == AFloat:
      # `dst.typ` is the global's own float slot and the `bits` below already
      # trusts it; the VALUE has to trust it too, or a float literal builds
      # the double pattern and `emFStore` writes its low half — `gf = 3.5'f32`
      # on a `float32` global stored 0.0.
      var fv = Location(kind: Undef, typ: dst.typ)
      g.emitFValue(rhs, fv)
      let bits = if dst.typ.size == 4: 32 else: 64
      var fr = NoFReg
      var fb = false
      if fv.kind == InFReg: fr = fv.f
      else:                                              # eftmp spill (pool-dry) → bridge
        fr = g.takeFBridge(bits); g.placeF(fv, fr, bits); fb = true
      let b = g.takeBridge()
      if dst.kind == Glob: g.emAdr(b, dst.name) else: g.genTlvAddr(dst.name, b)
      g.emFStore(fr, b, bits)
      g.dropBridge b
      if fb: g.dropFBridge(fr)
      elif fv.kind == InFReg and fv.isTemp: g.unbindFTmp(fv.f)
    else:
      var v = needsReg(g.valueSlot(rhs))                 # single-use rhs (allocSingleUse's shape)
      g.emitValue(rhs, v)
      var vb = NoReg
      var vr: Reg
      if v.kind == InReg: vr = v.r
      else: (vb = g.takeBridge(); g.place(v, vb); vr = vb)
      g.storeReg(dst, vr)
      if vb != NoReg: g.dropBridge vb
      elif v.kind == InReg and v.isTemp: g.unbindTemp(v.r)
  elif dst.kind == Mem:                                      # store through complex lvalue
    let wr = g.pairFieldReg(dst.cur)
    if wr != NoReg:
      var v = regLoc(wr, if dst.typ.size > 0: dst.typ else: ScalarSlot)
      g.emitValue(rhs, v)
      return
    let lhs = dst.cur
    # A global aggregate base in the lvalue needs an address scratch, held across the
    # rhs; bind it so prematLval's `lea scratch, &g` emits a checked name. Only
    # a CONSTRUCTOR build holds `&g` across the rhs (a scalar store emits the rhs
    # FIRST, so its global base is a plain walk pick — no survivor needed).
    var globScratch = NoReg
    var globHeld = dontCare
    if (rhs.kind == TagLit and rhs.exprKind in {OconstrC, AconstrC}) and
       g.lvalueGlobalBase(lhs):
      globHeld = g.takeHeld("a global address")
      globScratch = globHeld.r
    if globScratch != NoReg: g.bindTemp(globScratch, ScalarSlot)
    let globBaseLoc = (if globScratch != NoReg: regLoc(globScratch, ScalarSlot)
                       else: dontCare)
    if rhs.kind == TagLit and rhs.exprKind == OconstrC:
      g.emitLvalue(lhs, globBaseLoc, isStore = true)
      g.genConstrIntoLval(rhs, lhs)
      g.freeLvalTemps(lhs)
    elif rhs.kind == TagLit and rhs.exprKind == AconstrC:
      g.emitLvalue(lhs, globBaseLoc, isStore = true)
      g.genAconstrIntoLval(rhs, lhs)
      g.freeLvalTemps(lhs)
    else:
      var v: Location
      if g.isFloatExpr(rhs):
        # Seed the rhs target with the DESTINATION's slot rather than leaving it
        # `dontCare`. Two things downstream read a width that `dontCare` does not
        # carry: a float LITERAL picks its bit pattern from the destination slot
        # (`emitFValue`), and the `fstr` below takes its width from `v.typ`. With
        # neither known both defaulted to 64, so `a[0] = 1.0'f32` on a
        # `float32` element wrote the DOUBLE pattern, eight bytes wide, over its
        # neighbour — and read back as 0.0 because the low half of `1.0` is zero.
        #
        # The destination type is the authority here, exactly as it is for a
        # conversion's target type (see the same lesson recorded in
        # `x64/value.emitCast`).
        let lhsSlot = g.exprSlot(lhs)
        v = (if lhsSlot.kind == AFloat: Location(kind: Undef, typ: lhsSlot)
             else: dontCare)
        g.emitFValue(rhs, v)                             # rhs value FIRST
      else:
        v = needsReg(ScalarSlot)
        g.emitValue(rhs, v)
      # lvalue picks AFTER the rhs: the live rhs value is a bound temp, so the
      # picks cannot land on it. `isStore=false`: the rhs is done, nothing must
      # survive it — the walk takes an ordinary temp for a global base.
      g.emitLvalue(lhs, globBaseLoc, isStore = false)
      let floatRhs = v.kind == InFReg or (v.kind in {NamedStack, Mem} and v.typ.isFloat)
      g.prematLval(lhs)
      if floatRhs:
        let bits = if v.typ.size == 4: 32 else: 64
        var fr = NoFReg
        if v.kind != InFReg: (fr = g.takeFBridge(bits); g.placeF(v, fr, bits))
        else: fr = v.f
        g.ab.tree FstrA64:
          g.ab.tree MemX: g.emLvalAddr(lhs)
          g.emFReg(fr, bits)
        if v.kind != InFReg: g.dropFBridge(fr)
        elif v.isTemp: g.unbindFTmp(v.f)
      else:
        var dstTy = resolveType(g.prog, g.getType(lhs))
        let dstPtr = isPtrType(dstTy)
        var vr = NoReg
        var vBridge = NoReg
        if v.kind == Imm:
          discard
        elif v.kind == InReg: vr = v.r
        else: (vBridge = g.takeBridge(v.typ); g.place(v, vBridge); vr = vBridge)
        g.ab.tree MovA64:
          g.ab.tree MemX: g.emLvalAddr(lhs)
          if v.kind == Imm: g.emImm(v)
          elif dstPtr:
            g.ab.tree CastX:
              g.genTypeBody(dstTy)
              g.emReg vr
          else: g.emReg vr
        if vBridge != NoReg: g.dropBridge vBridge
        elif v.kind == InReg and v.isTemp: g.unbindTemp(v.r)
      g.unbindLvalTemps(lhs)
      # A STORE: the `(mem …)` was the destination operand, so every register in
      # the address was only read and a global base still holds `&g` — keep it as
      # an address mirror for the next access to the same global.
      g.freeLvalTemps(lhs, addrIntact = true)
    if globScratch != NoReg: g.unbindTemp(globScratch)
    g.freeVal(globHeld)
  elif dst.kind == Field:                                    # a field within an aggregate
    g.genFieldStore(dst, rhs)
  else:                                                      # scalar / float register or `(s)` slot
    # Dest threading: a register home receives the rhs DIRECTLY (the store
    # collapses); a slot home takes a single-use temp then stores. Never
    # thread a NamedStack dest into emitValue — leaves would emit nothing.
    if dst.kind == InFReg:
      var v = dst
      g.emitFValue(rhs, v)
      g.storeScalar(dst, v)
    elif dst.kind == InReg:
      var v = dst
      g.emitValue(rhs, v)
      g.storeScalar(dst, v)
    elif dst.typ.isFloat:
      var v = g.takeFTmp(dst.typ)                # carry the precise (f N) width
      g.emitFValue(rhs, v)
      g.storeScalar(dst, v)
      g.freeVal(v)
    else:
      var v = needsReg(dst.typ)
      g.emitValue(rhs, v)
      g.storeScalar(dst, v)
      g.freeVal(v)

# ── fused value core (step 3): implementations ──────────────────────────────

proc emitLeafImm*(g: var CodeGen; dest: var Location; natural: Location) =
  ## FUSED literal leaf: resolve the constraint against the immediate; a
  ## register destination gets it materialized (binding a fresh temp first).
  ##
  ## A Leng literal carries no type of its own — `42` and `'a'` are typed by where
  ## they go — so the callers hand one over as a dont-care slot. Take the type from
  ## the DESTINATION when it has one, or the temp minted below is bound `(i 64)`
  ## and a `(c 8)` value loses its range and signedness on the way in.
  var natural = natural
  if cursorIsNil(natural.typ.typ) and not cursorIsNil(dest.typ.typ):
    natural.typ = dest.typ
  g.resolveDest(dest, natural)
  if dest.kind == InReg:
    if dest.isTemp and not g.rb.isBoundTemp(dest.r): g.bindTemp(dest.r, dest.typ)
    g.placeImm(dest.r, natural)
  elif dest.kind == NamedStack and dest.spillTemp:
    # `needsReg` under a dry pool minted an etmp slot: the literal MUST be
    # stored into it (silently skipping it hands the consumer's reload
    # garbage) — through the produce bridge, like produceIntoMem.
    let s = g.takeProduceBridge(dest.typ)
    g.placeImm(s, natural)
    g.storeReg(dest, s)
    g.unbindTemp(s)

proc produceIntoMem*(g: var CodeGen; c: Cursor; dst: Location) =
  ## FUSED totality bridge: `dst` is an `(s)` spill slot (`etmpN.0`, minted when
  ## `takeTmp` found the pools dry). Produce into the reserved produce bridge
  ## x16 (never allocator-assigned), then store to the slot.
  ##
  ## x16 is handed to `emitValue` for the WHOLE node, so it is live for the
  ## node's entire evaluation — the old claim that it is "not held across the
  ## recursion, so deep chains reuse it level-by-level" holds only for a leaf and
  ## for a load. For a COMBINING node it is false: `emitBin` computes its
  ## accumulator here and then evaluates the other operand, which re-enters this
  ## proc and would scribble on the partial. That is a silent miscompile — it
  ## returned a pointer where a sum was expected (`addr_chain_depth`).
  ##
  ## The invariant is therefore "x16 is FREE on entry", and it is the CALLER's to
  ## keep: a step that would hold its partial here across a sibling recursion must
  ## not put it here in the first place — see `emitBin`'s swap suppression.
  ##
  ## What this side CAN do is stop the register looking free while it is not. The
  ## destination is threaded into `emitValue` UNBOUND (a leaf may produce raw into
  ## it, and only then is it bound for the store), so a nested draw testing
  ## `isBoundTemp` would have called it free and handed it out. `pickedRegs` is the
  ## reserve→bind gap's existing guard everywhere else in this emitter, and it is
  ## what the draw now consults too.
  ##
  ## Once the proc ran out (`plan.withheld`) that reservation is what a nest would
  ## exhaust, one register per level, and it is not needed: nothing is in the register
  ## before the value is, and from then on it is bound.
  var s = g.produceBridge                                 # x16 (IP0) / r8
  if g.rb.isBoundTemp(s):
    # An enclosing step does hold a partial in it.
    s = g.takeBridge(dst.typ)
    g.unbindTemp(s)
  let nested = s in g.producing
  if g.plan.withheld == {}: g.pickedRegs.incl s           # reserved until `unbindTemp`
  else: g.producing.incl s
  # Stage at the canonical 64-bit width for a sub-word INTEGER destination. arkham
  # keeps every scalar full-width in a register (a narrowing is an explicit extend,
  # never the move), the `(s)` slot is declared `(i 64)` regardless, and the store
  # into it is sized by the SLOT either way — so this changes no machine code. Bound
  # at the narrow destination width instead, the move that brings the value in was a
  # narrowing reg→reg move (`(mov (u 32)bridge (u 64)zi`, `cast[uint32](zi)` spilled
  # in `toDecimal64`), which nifasm rejects. Same rule, same reason, as `emitCast`.
  var slot = dst.typ
  if slot.cls in {ABool, AInt, AUInt} and slot.size < 8: slot = ScalarSlot
  var d = regLoc(s, slot, isTemp = true)
  g.emitValue(c, d)
  if not g.rb.isBoundTemp(s): g.bindTemp(s, slot)         # a leaf produced raw: bind for the store
  g.storeReg(dst, s)
  g.unbindTemp(s)
  if not nested: g.producing.excl s

proc produceIntoFMem*(g: var CodeGen; c: Cursor; dst: Location) =
  ## The SIMD twin: produce into the float bridge (v31), then store.
  let bits = dst.typ.size * 8
  var fs = g.md.floatBridgeReg
  if g.rb.isBoundFTmp(fs):                    # an enclosing step has a partial in it
    fs = g.takeFBridge(bits)
    g.dropFBridge(fs)
  var d = fregLoc(fs, dst.typ, isTemp = true)
  g.emitFValue(c, d)
  if not g.rb.isBoundFTmp(fs): g.bindFTmp(fs, bits)
  g.emFloatScalarStore(dst.name, fs, bits)
  g.unbindFTmp(fs)

proc takeDying(g: var CodeGen; name: SymId; home: Location; pos: int): Location =
  ## The DONATION door (`mayDonate`): hand `name`'s home register to the consumer as
  ## its own temp, released by the consumer's `freeVal`. See the x64 twin, including
  ## why there is no `(kill name)`. Anything else returns `home`.
  result = home
  if not g.mayDonate(name, home, pos): return
  discard g.rb.takeBindingIf(home.r, name)
  g.bindTemp(home.r, home.typ)
  g.pickedRegs.incl home.r
  result = regLoc(home.r, home.typ, isTemp = true)

proc emitValueImpl(g: var CodeGen; c: Cursor; dest: var Location)

proc emitValue*(g: var CodeGen; c: Cursor; dest: var Location) =
  let pinned = dest.kind in {InReg, InFReg}
  g.emitValueImpl(c, dest)
  if c.kind == TagLit and g.plan.donateOthers.len > 0:
    g.markDonateDone(c, dest, pinned)

proc emitValueImpl(g: var CodeGen; c: Cursor; dest: var Location) =
  ## FUSED decide-and-emit (a64): resolve `dest` against `c`, emit, return the
  ## resolved location. Callers route float-typed values to `emitFValue`.
  if g.ranDry:                                 # nobody will read what is emitted here
    if dest.kind notin {InReg, InFReg, NamedStack, Mem}:
      dest = regLoc(g.md.bridgeRegs[0], dest.typ, isTemp = true)
    return
  g.bridgeStep("`emitValue`", res = dest)                           # I1 + I2
  if g.isWideExpr(c):
    # A 64-bit value on a 32-bit target has no register to be resolved into: it
    # is eight bytes at an address, and the wide-integer section is the arm that knows how
    # to put them there.
    g.emitWideAsLoc(c, dest)
    return
  if dest.kind == NamedStack and dest.spillTemp:
    g.produceIntoMem(c, dest)
    return
  let pos = g.posOf(c)                            # for the keepovf no-fold guard
  case c.kind
  of IntLit: g.emitLeafImm(dest, immLoc(intVal(c), ScalarSlot))
  of UIntLit: g.emitLeafImm(dest, immLoc(cast[int64](uintVal(c)), ScalarSlot))
  of CharLit: g.emitLeafImm(dest, immLoc(int64(ord(charLit(c))), ScalarSlot))
  of Symbol:
    # THE read side of store forwarding: a value whose home is a stack slot may
    # still be in the register that stored it there. Which door depends on where
    # the location GOES — an unconstrained `dest` is returned to the caller, which
    # may emit more code before consuming it, so the register is handed over
    # (`takeForwarded`, released by the caller's `freeVal` like any temp); a FIXED
    # destination is served by the very next instruction, where the cheaper
    # unowned read is enough and leaves the mirror alive for later reads.
    let symHome = g.plan.locationOfSym(c.symId, cursorToPosition(g.buf[], c))
    let home = (if dest.kind notin {Undef, NeedsReg, RegOrImm}: g.forwardOf(symHome)
                elif symHome.kind == InReg: g.takeDying(c.symId, symHome, pos)
                else: g.takeForwarded(symHome))
    if home.kind != NoLoc:
      g.resolveDest(dest, home)
      if dest.kind == NamedStack and dest.spillTemp:
        g.produceIntoMem(c, dest); return
      if dest.kind == InReg and dest.isTemp and home.kind == InReg and
         home.r == dest.r and g.rb.isMirror(dest.r):
        # The accumulator IS the register still mirroring this value — the load is
        # already done. Take the register over from the mirror (a `(rebind …)`,
        # zero machine code): the consumer may now write it in place, and a mirror
        # the consumer overwrites is the one way this map goes wrong.
        g.bindTemp(dest.r, dest.typ)
      if dest.kind == InReg and not (home.kind == InReg and home.r == dest.r):
        if dest.isTemp and not g.rb.isBoundTemp(dest.r):
          g.bindTemp(dest.r, dest.typ)
        g.place(home, dest.r)
    else:
      g.forceRegDest(dest)
      if dest.kind == NamedStack and dest.spillTemp:
        g.produceIntoMem(c, dest); return
      let si = g.lookupSym(c.symId)
      if si.cat == scProc:
        if dest.isTemp and not g.rb.isBoundTemp(dest.r): g.bindTemp(dest.r, dest.typ)
        g.emAdr(dest.r, si.asmName)
      else:
        var cc = c
        let loc = g.asLoc(cc)
        if dest.isTemp and not g.rb.isBoundTemp(dest.r): g.bindTemp(dest.r, loc.typ)
        g.place(loc, dest.r)
  of StrLit:
    g.forceRegDest(dest)
    if dest.kind == NamedStack and dest.spillTemp:
      g.produceIntoMem(c, dest); return
    let nm = g.lengSym("msg." & $g.rodata.len & "." & g.prog.thisModuleSuffix)
    # NUL-terminated: a literal's address alone does not say whether the callee reads
    # it as a `cstring` or as a length-carrying `string` payload. See the x86-64 twin.
    g.rodata.add (nm, strVal(c) & '\0')
    if dest.isTemp and not g.rb.isBoundTemp(dest.r): g.bindTemp(dest.r, dest.typ)
    g.emAdr(dest.r, nm)
  of TagLit:
    case c.exprKind
    of AddC, SubC, MulC, DivC, BitandC, BitorC, BitxorC, ShlC, ShrC:
      let (isConst, cval) =
        (if pos != g.noFoldPos: g.tryConstFold(c) else: (false, 0'i64))
      if isConst: g.emitLeafImm(dest, immLoc(cval, ScalarSlot))
      else: g.emitBin(c, dest)
    of ModC:
      let (isConst, cval) =
        (if pos != g.noFoldPos: g.tryConstFold(c) else: (false, 0'i64))
      if isConst: g.emitLeafImm(dest, immLoc(cval, ScalarSlot))
      else: g.emitMod(c, dest)
    of EqC, NeqC, LtC, LeC, AndC, OrC, NotC: g.emitCondValue(c, dest)
    of DerefC, DotC, AtC, PatC: g.emitMemLoad(c, dest)
    of AddrC, HaddrC: g.emitAddr(c, dest)
    of CastC, ConvC: g.emitCast(c, dest)
    of CallC: g.emitCall(c, dest)
    of InstrC: g.emitInstr(c, dest)
    of NegC, BitnotC:
      block:
        let (isConst, cval) =
          (if pos != g.noFoldPos: g.tryConstFold(c) else: (false, 0'i64))
        if isConst:
          g.emitLeafImm(dest, immLoc(cval, ScalarSlot))
          return
      g.forceRegDest(dest)
      if dest.kind == NamedStack and dest.spillTemp:
        g.produceIntoMem(c, dest); return
      var resType, inner: Cursor
      block:
        var cc = c
        cc.into:
          resType = cc; skip cc                   # result type
          inner = cc; skip cc
          while cc.hasMore: skip cc
      var iv = dest                               # dest-thread into the operand
      g.emitValue(inner, iv)
      if dest.kind == InReg:
        if dest.isTemp and not g.rb.isBoundTemp(dest.r) and
           not (iv.kind == InReg and iv.r == dest.r):
          g.bindTemp(dest.r, dest.typ)
        if iv.kind == InReg and iv.r != dest.r: g.movReg(dest.r, iv.r)
        elif iv.kind != InReg: g.place(iv, dest.r)
        g.emNeg(dest.r)
        if c.exprKind == BitnotC: g.binImm(SubA64, dest.r, 1)  # ~a = -a - 1
        g.normalizeUnaryWidth(resType, dest.r)
        if not (iv.kind == InReg and iv.r == dest.r): g.freeVal(iv)
    of SufC, ParC:
      var inner: Cursor
      block:
        var cc = c
        cc.into:
          inner = cc; skip cc
          while cc.hasMore: skip cc
      g.emitValue(inner, dest)
    of TrueC: g.emitLeafImm(dest, immLoc(1, ScalarSlot))
    of FalseC: g.emitLeafImm(dest, immLoc(0, ScalarSlot))
    of NilC:
      g.resolveDest(dest, immLoc(0, g.exprSlot(c)))
      if dest.kind == NamedStack and dest.spillTemp:
        g.produceIntoMem(c, dest); return
      if dest.kind == InReg:
        if dest.isTemp and not g.rb.isBoundTemp(dest.r): g.bindTemp(dest.r, dest.typ)
        # `(nil)` type-checks against a pointer only; a word-typed spill gets the number.
        if dest.isTemp and dest.typ == ScalarSlot: g.movImm(dest.r, 0)
        else: g.ab.tree MovA64: (g.emReg dest.r; g.ab.nilValue())
    of SizeofC:
      var t = c; var sz = 0'i64
      t.into:
        sz = typeSizeAlign(g.prog, t)[0].int64
        while t.hasMore: skip t
      g.emitLeafImm(dest, immLoc(sz, ScalarSlot))
    else: raiseAssert "arkham a64n: emitValue(fused) expr " & $c.exprKind
  else: raiseAssert "arkham a64n: emitValue(fused) kind " & $c.kind

# ── fused value core: unconverted-proc stubs (die as each case lands) ────────
proc emitDivPow2(g: var CodeGen; c, resTypeC, lhsC: Cursor; k: int;
                 dest: var Location) =
  ## `x div 2^k` without a divide. `udiv`/`sdiv` are 8–12 cycles and unpipelined on
  ## the A76-class cores this targets, and `nifcore.leaveScope` — ten instructions
  ## of work, run once per subtree the whole toolchain walks — spent one of them
  ## dividing a byte count by `sizeof(NifToken)`.
  ##
  ## Unsigned is one `lsr`. Signed needs the round-toward-zero fixup: `asr` alone
  ## rounds toward MINUS INFINITY, so `-1 div 2` would come out -1 instead of 0.
  ## Bias by 2^k-1 first, but only when the value is negative — which `asr #63`
  ## (all ones or all zeros) turns into a branchless mask.
  ##
  ## Both work at the full 64-bit register width whatever the type's own width is,
  ## because a sub-64-bit value is already canonically extended into the register
  ## (the invariant `normalizeBinWidth` maintains), and both `lsr` and `asr` of a
  ## canonical value leave a canonical one.
  let signed = isSignedType(resolveType(g.prog, resTypeC))
  var acc = dest
  if acc.kind != InReg: acc = g.takeTmp(g.binResultSlot(resTypeC))
  if acc.kind == NamedStack and acc.spillTemp:
    g.produceIntoMem(c, acc)                             # pools dry: whole node via x16
    dest = acc
    return
  let rD = acc.r
  var ldst = acc
  g.emitValue(lhsC, ldst)                                # dividend → the accumulator
  if acc.isTemp and not g.rb.isBoundTemp(rD): g.bindTemp(rD, acc.typ)
  g.retypeBinDest(rD, resTypeC, inheritedOperand = false)
  if signed:
    let t = g.takeBridge(avoid = rD)
    g.binImm3(AsrA64, t, rD, wordBits() - 1)             # t := x < 0 ? -1 : 0
    g.binImm3(LsrA64, t, t, wordBits() - k)              # t := x < 0 ? 2^k-1 : 0
    g.binReg(AddA64, rD, t)                              # x += bias
    g.dropBridge t
    g.binImm(AsrA64, rD, k)
  else:
    g.binImm(LsrA64, rD, k)
  dest = acc

proc emitModPow2(g: var CodeGen; c, resTypeC, lhsC: Cursor; k: int;
                 dest: var Location) =
  ## `x mod 2^k` without a divide. Unsigned is one `and` with the low-k mask,
  ## in place of a divide, a multiply and a subtract; `2^k-1` is a run of ones,
  ## hence always a valid AArch64 logical immediate for k in 1..63.
  ##
  ## Signed (Nim `mod` truncates toward zero, so the remainder takes the
  ## dividend's sign): the mask alone gives the Euclidean remainder, so a
  ## negative dividend selects `-((-x) & mask)` instead of `x & mask` —
  ## `-3 mod 2` is -1, not 1. AArch64 spells the select with `csellt` over a
  ## pre-negated bridge (nifasm has no `csneg` tag); the 32-bit targets have
  ## no conditional select in their baseline ISA, so they take the arithmetic
  ## form, `u ^ ((t ^ u) & signmask)` with `u = x & mask` and
  ## `t = -((-x) & mask)`. Both are far cheaper than the `sdiv` sequence —
  ## on RV32 baseline the alternative is a `__modsi3` libcall.
  var acc = dest
  if acc.kind != InReg: acc = g.takeTmp(g.binResultSlot(resTypeC))
  if acc.kind == NamedStack and acc.spillTemp:
    g.produceIntoMem(c, acc)
    dest = acc
    return
  let rD = acc.r
  var ldst = acc
  g.emitValue(lhsC, ldst)
  if acc.isTemp and not g.rb.isBoundTemp(rD): g.bindTemp(rD, acc.typ)
  g.retypeBinDest(rD, resTypeC, inheritedOperand = false)
  let mask = (1'i64 shl k) - 1
  if not isSignedType(resolveType(g.prog, resTypeC)):
    g.binImm(AndA64, rD, mask)
  elif g.md.arch == Arm64:
    # Both of the result's type: the select wants its operands to agree, and a temp
    # can still have the type of what was loaded into it.
    g.retypeBinDest(rD, resTypeC, inheritedOperand = true)
    let t = g.takeBridge(typeToSlot(resolveType(g.prog, resTypeC)), avoid = rD)
    g.movReg(t, rD)                                      # t := x
    g.emNeg(t)                                           # t := -x
    g.binImm(AndA64, t, mask)                            # t := (-x) & mask
    g.emNeg(t)                                           # t := -((-x) & mask)
    g.ab.tree CmpA64: (g.emReg rD; g.ab.intLit 0)        # LT iff x < 0
    g.binImm(AndA64, rD, mask)                           # plain AND: flags survive
    g.ab.tree CselltA64: (g.emReg rD; g.emReg t; g.emReg rD)
    g.dropBridge t
  else:
    let t = g.takeBridge(avoid = rD)
    let s = g.takeBridge(avoid = rD)
    g.movReg(t, rD)
    g.emNeg(t)
    g.binImm(AndA64, t, mask)
    g.emNeg(t)                                           # t := -((-x) & mask)
    g.binImm3(AsrA64, s, rD, wordBits() - 1)             # s := x < 0 ? -1 : 0
    g.binImm(AndA64, rD, mask)                           # rD := x & mask
    g.binReg3(EorA64, t, t, rD)                          # t ^= rD
    g.binReg(AndA64, t, s)                               # t &= s
    g.binReg(EorA64, rD, t)                              # rD ^= t
    g.dropBridge s
    g.dropBridge t
  dest = acc

# ── emitBin's / emitScalarCmp's operand-side helpers ────────────────────────
proc leafLoc(g: var CodeGen; cur: Cursor; isMem, deferOk: bool; deferred: var bool): Location =
  ## A leaf's location (the x86-64 twin's `leafLoc`). A memory leaf is DEFERRED
  ## when `deferOk` allows: its embedded base/index values are picked now
  ## (`emitLvalue`), the access itself folds through a bridge in the consuming
  ## instruction, and `freeLvalTemps` releases the picks after. Otherwise the
  ## leaf resolves through `emitValue` with a dont-care destination: an
  ## immediate stays an `Imm`, a symbol is its home, a memory leaf is loaded.
  result = dontCare
  if isMem and deferOk:
    g.emitLvalue(cur)
    g.evalLvalParts(cur)
    result = memLoc(cur, ScalarSlot)
    deferred = true
  else:
    g.emitValue(cur, result)

proc cmpBridgeSlot(g: var CodeGen; loc: Location; opC: Cursor): AsmSlot =
  ## The slot a compare operand's bridge is typed at: a pointer operand keeps its
  ## pointer type (nifasm checks the binding), anything else the location's own.
  if isPtrType(resolveType(g.prog, g.getType(opC))): g.exprSlot(opC)
  else: loc.typ

proc placeCmpOperand(g: var CodeGen; loc: Location; opC: Cursor; bridge: Reg) =
  ## Materialize a compare operand into its bridge; an immediate is typed by the
  ## operand's own type so a pointer-typed literal binds as a pointer.
  if loc.kind == Imm: g.placeImmTyped(bridge, loc, g.getType(opC))
  else: g.place(loc, bridge)

proc mulOperands(mulC: Cursor): (Cursor, Cursor) =
  ## The two operands of a `(mul T A B)` node.
  var a, b: Cursor
  var mc = mulC
  mc.into:
    skip mc
    a = mc; skip mc
    b = mc
    while mc.hasMore: skip mc
  (a, b)

proc isMaddLeaf(g: var CodeGen; c: Cursor): bool =
  g.isFoldableLeaf(c) or g.isFoldableMemLeaf(c) or
    (c.kind == Symbol and g.lookupSym(c.symId).cat == scGlobal)

proc tryEmitMadd(g: var CodeGen; lhsC, rhsC: Cursor; ek: LengExpr;
                 resTypeC: Cursor; dest: var Location): bool =
  ## Fused integer multiply-add: `a*b + c`, `c - a*b` (A64/Thumb).
  ## `a*b - c` has no fused form here: msub subtracts the product from its
  ## addend, so it needs the addend first (the rhs-mul shape).
  result = false
  let mulLhs = lhsC.kind == TagLit and lhsC.exprKind == MulC
  let mulRhs = rhsC.kind == TagLit and rhsC.exprKind == MulC
  let resSize = slotOf(g.prog, resTypeC).size
  # Thumb's MLA/MLS are 32-bit; A64 covers the rest (W-form below 64 bits).
  if g.md.arch in {Arm64, ThumbM} and (g.md.arch == Arm64 or resSize <= 4) and
     ek in {AddC, SubC} and (mulRhs or (mulLhs and ek == AddC)):
    let (mulC, otherC) = if mulLhs: (lhsC, rhsC) else: (rhsC, lhsC)
    let (maC, mbC) = mulOperands(mulC)
    # maC is evaluated first; mbC and otherC must be leaves so tA/tB
    # survive their evaluation (a call would clobber the volatile temps).
    if g.isMaddLeaf(mbC) and g.isMaddLeaf(otherC):
      if dest.kind != InReg: dest = g.takeTmp(g.binResultSlot(resTypeC))
      if dest.kind == InReg:
        # An argument register being built is not picked, only named: keep it out.
        let sealedHere = not dest.isTemp and not g.plan.isSealed(dest.r)
        if sealedHere: g.plan.seal {dest.r}
        var tA = g.takeTmp(g.exprSlot(maC))
        var tB = g.takeTmp(g.exprSlot(mbC))
        if sealedHere: g.plan.unseal {dest.r}
        if tA.kind == InReg and tB.kind == InReg:
          var dD = dest
          g.emitValue(maC, tA)
          if tA.isTemp and not g.rb.isBoundTemp(tA.r): g.bindTemp(tA.r, tA.typ)
          g.emitValue(mbC, tB)
          if tB.isTemp and not g.rb.isBoundTemp(tB.r): g.bindTemp(tB.r, tB.typ)
          g.emitValue(otherC, dD)
          if dest.isTemp and not g.rb.isBoundTemp(dest.r): g.bindTemp(dest.r, dest.typ)
          if g.md.arch == ThumbM:
            g.ab.tree (if ek == SubC: MsubM else: MaddM):
              g.emReg dest.r
              g.emReg tA.r
              g.emReg tB.r
          else:
            let w = resSize < 8
            g.ab.tree (if ek == SubC: (if w: MsubwA64 else: MsubA64)
                       else: (if w: MaddwA64 else: MaddA64)):
              g.emReg dest.r
              g.emReg tA.r
              g.emReg tB.r
          g.freeVal(tA)
          g.freeVal(tB)
          g.normalizeBinWidth(resTypeC, dest.r, AddA64)
          result = true

proc directReg(g: var CodeGen; xC: Cursor): Reg =
  ## `xC`'s register home when it can be named as an instruction operand
  ## directly, else `NoReg`. `emRegOk` is the rule `emReg` enforces.
  result = NoReg
  if xC.kind == Symbol:
    let home = g.plan.locationOfSym(xC.symId, cursorToPosition(g.buf[], xC))
    if home.kind == InReg and g.emRegOk(home.r): result = home.r

proc tryEmitMulConst(g: var CodeGen; lhsC, rhsC: Cursor; ek: LengExpr;
                     resTypeC: Cursor; dest: var Location): bool =
  ## `x * k` for a small positive constant k: `k = 1` is the operand itself,
  ## `k = 2^n` an `lsl`, and `k = 2^n + 1` (n <= 3) one shifted `add` through
  ## `lea`. False leaves the generic `mul` path. A64 only: the other targets
  ## fold scaled indices into addressing or have no shifted-register add.
  result = false
  if g.md.arch != Arm64 or ek != MulC: return
  let (kL, vL) = g.tryConstFold(lhsC)
  let (kR, vR) = g.tryConstFold(rhsC)
  var k = 0'i64
  var xC: Cursor
  if kR and not kL:
    k = vR; xC = lhsC
  elif kL and not kR:
    k = vL; xC = rhsC
  else:
    return false
  let u = uint64(k)
  if k == 1:
    g.emitValue(xC, dest)
    result = true
  elif k > 1 and (u and (u - 1)) == 0'u64:           # 2^n
    var n = 0
    while (1'u64 shl n) != u: inc n
    if dest.kind != InReg: dest = g.takeTmp(g.exprSlot(xC))
    if dest.kind == InReg:
      let srcR = g.directReg(xC)
      if srcR == NoReg: g.emitValue(xC, dest)
      if dest.isTemp and not g.rb.isBoundTemp(dest.r): g.bindTemp(dest.r, dest.typ)
      if srcR != NoReg:
        g.ab.tree Lsl3A64: (g.emReg dest.r; g.emReg srcR; g.ab.intLit n)
      else:
        g.ab.tree LslA64: (g.emReg dest.r; g.ab.intLit n)
      g.normalizeBinWidth(resTypeC, dest.r, LslA64)
      result = true
  elif k > 1 and ((u - 1) and (u - 2)) == 0'u64:     # 2^n + 1
    var n = 0
    while (1'u64 shl n) != u - 1: inc n
    if n <= 3:                                        # the mem shift is 0..3
      if dest.kind != InReg: dest = g.takeTmp(g.exprSlot(xC))
      if dest.kind == InReg:
        # The shifted add takes base and index from any register, so a source
        # already in one needs no copy through `dest`.
        let srcR = g.directReg(xC)
        if srcR == NoReg: g.emitValue(xC, dest)
        let r = if srcR != NoReg: srcR else: dest.r
        if dest.isTemp and not g.rb.isBoundTemp(dest.r): g.bindTemp(dest.r, dest.typ)
        g.ab.tree LeaA64:
          g.emReg dest.r
          g.ab.tree MemX:
            g.emReg r
            g.emReg r
            g.ab.intLit n
        g.normalizeBinWidth(resTypeC, dest.r, AddA64)
        result = true

proc emitBin*(g: var CodeGen; c: Cursor; dest: var Location) =
  ## FUSED a64 binary-arith: the shared allocBin policy decided inline
  ## (Sethi–Ullman swap, dest passthrough, rhs recycling, aliasRhs), emitted
  ## with the a64 non-destructive 3-op / W-form machinery.
  g.bridgeStep("a binary op with a spilled result", bdTwoInRegs, res = dest)
  let op = g.binInst(c)
  let ek = c.exprKind
  var lhsC, rhsC, resTypeC: Cursor
  block:
    var cc = c
    cc.into:
      resTypeC = cc; skip cc                             # result type
      lhsC = cc; skip cc
      rhsC = cc; skip cc
      while cc.hasMore: skip cc
  checkArithResultType(g.prog, resTypeC, lengInfo(c))
  if lhsC.kind == Symbol and rhsC.kind == Symbol and lhsC.symId == rhsC.symId and
     ek in {SubC, BitandC, BitorC}:
    # `x - x`, `x and x`, `x or x` on one variable: the algebraic result, not the
    # instruction. `sub r, r` would be a correct `0`, but it is exactly the shape
    # nifasm rejects as a register collision (a dropped source operand), which is
    # the check worth keeping. (Integer only: `emitBin` never sees floats.)
    if ek == SubC: g.emitLeafImm(dest, immLoc(0, ScalarSlot))
    else:
      # Into a register of its own unless the caller pinned one: a bare symbol
      # would hand up `x`'s home, and a consumer that re-represents a computed
      # operand in place (`int8(x and x)`'s extend) would rewrite `x` itself.
      g.forceRegDest(dest)
      g.emitValue(lhsC, dest)
    return
  if ek == DivC:
    let k = g.pow2Log(rhsC)
    if k > 0:
      g.emitDivPow2(c, resTypeC, lhsC, k, dest)
      return
  if g.tryEmitMadd(lhsC, rhsC, ek, resTypeC, dest): return
  if g.tryEmitMulConst(lhsC, rhsC, ek, resTypeC, dest): return
  let lhsMem = g.isFoldableMemLeaf(lhsC)
  let swap = ek notin {ShlC, ShrC} and (commutativeExpr(ek) or ek == SubC) and
             (g.isFoldableLeaf(lhsC) or lhsMem) and
             not (g.isFoldableLeaf(rhsC) or g.isFoldableMemLeaf(rhsC)) and
             # `exprReadsReg`, not `symInReg`: a lhs MEMORY leaf whose base/index is
             # the dest (`x = a[x] + (y*2)`) reads it too, and the swap computed the
             # rhs into `x` before indexing with it (tests/arkham/bin_alias_order).
             not (dest.kind == InReg and g.exprReadsReg(lhsC, dest.r))
  if swap:
    var acc = dest
    # The accumulator ends up holding the RESULT, so it is bound at the result's
    # own type — an `(i 64)` dont-care would throw the value's range away.
    if acc.kind != InReg: acc = g.takeTmp(g.binResultSlot(resTypeC))
    if acc.kind == NamedStack and acc.spillTemp:
      g.produceIntoMem(c, acc)                           # pools dry: whole node via x16
      dest = acc
      return
    let rD = acc.r
    var rdst = acc
    g.emitValue(rhsC, rdst)                              # rhs → the accumulator
    if acc.isTemp and not g.rb.isBoundTemp(rD): g.bindTemp(rD, acc.typ)
    # Same retype the general path does below: the accumulator may be a named
    # local's home whose declared type is not the type of the value now landing
    # in it (an integer computed into a `(ptr …)` local under an enclosing cast).
    g.retypeBinDest(rD, resTypeC, inheritedOperand = false)
    var lDeferred = false
    let lLoc = g.leafLoc(lhsC, lhsMem, true, lDeferred)   # the leaf lhs: its natural place
    let foldOp = if op == SubA64: AddA64 else: op
    if op == SubA64:
      g.emNeg(rD)                       # rD := -rhs
    g.foldRhs(foldOp, rD, lLoc, lhsC)                    # bridges serve Imm/slot/Mem lhs
    if lhsMem: g.freeLvalTemps(lhsC)
    else: g.freeVal(lLoc)                                # a donated or forwarded-mirror temp
    g.normalizeBinWidth(resTypeC, rD, op)
    dest = acc
    return
  var lDest = needsReg(g.binResultSlot(resTypeC))
  if dest.kind == InReg and ek notin {ShlC, ShrC} and
     not g.isFoldableLeaf(lhsC) and
     (g.isFoldableLeaf(rhsC) or g.isFoldableMemLeaf(rhsC)) and
     not g.exprReadsReg(lhsC, dest.r) and not g.exprReadsReg(rhsC, dest.r):
    lDest = dest                                         # compute lhs straight into dest
  g.emitValue(lhsC, lDest)
  # The lhs partial is LIVE in `lDest` across the rhs evaluation, which recurses
  # into arbitrary emission — see the x86-64 twin for the failure this prevents.
  # A bound temp is already excluded from every pick; a fixed destination carries
  # no binding, so say what it is holding.
  let lSeal = lDest.kind == InReg and not g.plan.isSealed(lDest.r) and
              not g.rb.isBoundTemp(lDest.r)
  if lSeal: g.plan.seal {lDest.r}
  var rDest = dontCare
  if ek == DivC: rDest = needsReg(g.valueSlot(rhsC))     # sdiv/udiv need a register rhs
  g.emitValue(rhsC, rDest)
  if lSeal: g.plan.unseal {lDest.r}                        # the partial is consumed below
  var res = dest
  case dest.kind
  of Undef, NeedsReg, RegOrImm:
    if lDest.kind == InReg and lDest.isTemp: res = lDest # in-place on the dead lhs temp
    elif rDest.kind == InReg and rDest.isTemp and lDest.kind == InReg and
         ek notin {ShlC, ShrC, DivC}:
      res = rDest                                        # recycle the dead rhs temp
    else: res = g.takeTmp(g.binResultSlot(resTypeC))
  else: discard
  let aliasRhs = res.kind == InReg and rDest.kind == InReg and res.r == rDest.r and
                 not (lDest.kind == InReg and res.kind == InReg and lDest.r == res.r)
  var resStaging = NoReg
  var rD: Reg
  if res.kind in {NamedStack, Mem}:                      # incl. a takeTmp-dry etmp slot
    resStaging = g.takeBridge(res.typ)
    rD = resStaging
  else:
    assert res.kind == InReg, "arkham a64n: bin result " & $res.kind
    rD = res.r
  let reusedLhs = lDest.kind == InReg and lDest.r == rD
  let reusedRhs = rDest.kind == InReg and rDest.r == rD
  if res.kind == InReg and res.isTemp and not g.rb.isBoundTemp(rD):
    g.bindTemp(rD, res.typ)
  g.retypeBinDest(rD, resTypeC, reusedLhs or reusedRhs)
  let w32 = op in {AddA64, SubA64, MulA64} and not aliasRhs and isUnsigned32(resTypeC)
  if aliasRhs:
    if op in {UdivA64, SdivA64, LslA64, LsrA64, AsrA64}:
      # `dest := rhs op lhs` below relies on the op being commutative (or, for
      # `sub`, fixable by a following `neg`). Division is neither: computing
      # `512 div x` where `x div 512` was asked for is silently wrong. The same goes
      # for a shift and its count. Move the divisor out of the destination first and emit the operands in order.
      let b = g.takeBridge(avoid = rD)
      g.movReg(b, rD)                                    # b := rhs (the divisor)
      g.place(lDest, rD)                                 # dest := lhs
      g.binReg(op, rD, b)                                # dest := lhs div rhs
      g.dropBridge b
    else:
      g.foldRhs(op, rD, lDest, lhsC, w32)                # dest := rhs op lhs
      if op == SubA64:
        g.emNeg(rD)                     # dest := lhs - rhs
  elif lDest.kind == InReg and lDest.r != rD and op in ThreeOpInsts:
    g.foldRhs3(op, rD, lDest.r, rDest, rhsC, w32)        # dest := lhs op rhs (no mov)
  else:
    g.place(lDest, rD)                                   # dest := lhs
    g.foldRhs(op, rD, rDest, rhsC, w32)                  # dest op= rhs
  if not w32:
    g.normalizeBinWidth(resTypeC, rD, op)
  if not reusedRhs: g.freeVal(rDest)
  if not reusedLhs: g.freeVal(lDest)
  if resStaging != NoReg:
    g.storeReg(res, resStaging)
    g.dropBridge resStaging
  dest = res

proc emitMod(g: var CodeGen; c: Cursor; dest: var Location) =
  ## FUSED `(mod T a b)` → `dest = a - (a div b)*b` (allocDivModRisc's placement
  ## decided inline).
  g.bridgeStep("a `mod` with a spilled result", bdTwoInRegs, res = dest)
  var rt, divC, dvsC: Cursor
  block:
    var cc = c
    cc.into:
      rt = cc; skip cc
      divC = cc; skip cc
      dvsC = cc; skip cc
      while cc.hasMore: skip cc
  let signed = isSignedType(rt)
  let k = g.pow2Log(dvsC)
  if k > 0:
    g.emitModPow2(c, rt, divC, k, dest)
    return
  var lD = needsReg(g.binResultSlot(rt))
  g.emitValue(divC, lD)
  var rD0 = needsReg(g.valueSlot(dvsC))
  g.emitValue(dvsC, rD0)
  var dvsReg: Reg
  var dvsBridge = NoReg
  if rD0.kind == InReg:
    dvsReg = rD0.r
  else:                                                  # pool-dry etmp divisor: bridge reload
    dvsBridge = g.takeBridge(rD0.typ)
    g.place(rD0, dvsBridge)
    dvsReg = dvsBridge
  var res = dest
  case dest.kind
  of Undef, NeedsReg, RegOrImm:
    if lD.kind == InReg and lD.isTemp: res = lD          # reuse the dead dividend temp
    else: res = g.takeTmp(g.binResultSlot(rt))
  else: discard
  var resStaging = NoReg
  var rD: Reg
  if res.kind in {NamedStack, Mem}:
    resStaging = g.takeBridge(res.typ); rD = resStaging
  else:
    assert res.kind == InReg, "arkham a64n: mod result " & $res.kind
    rD = res.r
  let reusedDiv = lD.kind == InReg and lD.r == rD
  if res.kind == InReg and res.isTemp and not reusedDiv and not g.rb.isBoundTemp(rD):
    g.bindTemp(rD, res.typ)
  g.place(lD, rD)                                        # dest := a
  # `a mod b` needs THREE live registers — a, b and the quotient — and this one
  # expression can already be holding both bridges: one staging a memory result,
  # one reloading a spilled divisor. The budget is two, so when they are gone the
  # quotient comes from the callee-saved file instead (`pickHeldReg` records it,
  # so the prologue saves it). `toDecimal64`'s `q mod 2 != 0` at `-d:danger` is
  # the case: the compare's own staging plus the mod's leaves nothing.
  let qBridge = g.tryTakeBridge(avoid = rD)
  let qTmp = if qBridge == NoReg: g.takeTmp(ScalarSlot) else: dontCare
  if qBridge != NoReg or qTmp.kind == InReg:
    let q = if qBridge != NoReg: qBridge else: qTmp.r
    g.movReg(q, rD)                                      # q := a
    g.binReg(if signed: SdivA64 else: UdivA64, q, dvsReg)# q := a div b
    g.binReg(MulA64, q, dvsReg)                          # q := (a div b)*b
    g.binReg(SubA64, rD, q)                              # dest := a - q
    if qBridge != NoReg: g.dropBridge qBridge
    else: g.freeVal(qTmp)
  else:
    # Nothing left to hold the quotient in: no bridge (this one expression can
    # already own both — one staging a memory result, one reloading a spilled
    # divisor), no volatile temp, no callee-saved survivor. `toDecimal64`'s
    # `q mod 2 != 0` at `-d:danger` reaches exactly that.
    #
    # Three values are live — a, b, the quotient — but only until the multiply:
    # after `q*b` the DIVISOR is dead, so park `a` in the spill slot `takeTmp`
    # just handed us and let b's register carry it back. Costs a store and a
    # load on a path that would otherwise not compile at all. It requires that
    # register to be OURS, which it is whenever the divisor was staged rather
    # than read out of a local's home.
    let dvsOwned = dvsBridge != NoReg or (rD0.kind == InReg and rD0.isTemp)
    if not dvsOwned: discard g.outOfRegs("a `mod` quotient")
    g.storeReg(qTmp, rD)                                 # slot := a
    g.binReg(if signed: SdivA64 else: UdivA64, rD, dvsReg)  # rD := a div b
    g.binReg(MulA64, rD, dvsReg)                         # rD := (a div b)*b
    g.place(qTmp, dvsReg)                                # b's reg := a (b now dead)
    g.binReg(SubA64, dvsReg, rD)                         # := a - (a div b)*b
    g.movReg(rD, dvsReg)
    g.freeVal(qTmp)
  if dvsBridge != NoReg: g.dropBridge dvsBridge
  else: g.freeVal(rD0)
  if not reusedDiv: g.freeVal(lD)
  if resStaging != NoReg:
    g.storeReg(res, resStaging)
    g.dropBridge resStaging
  dest = res

proc fmaLeaf(g: var CodeGen; c: Cursor): bool =
  ## A float operand safe to evaluate while tA/tB are live: a literal, or a
  ## value already in a register or slot (no call can clobber them).
  c.kind == FloatLit or g.foldableFloatLeaf(c)

proc tryEmitFma(g: var CodeGen; lhsC, rhsC: Cursor; ek: LengExpr;
                fslot: AsmSlot; dest: var Location): bool =
  ## Fused multiply-add: `a*b + c`, `a*b - c`, `c - a*b` in one rounding
  ## (A64 only). False leaves the generic path to emit both ops.
  result = false
  let mulLhs = lhsC.kind == TagLit and lhsC.exprKind == MulC
  let mulRhs = rhsC.kind == TagLit and rhsC.exprKind == MulC
  let (mulC, otherC) = if mulLhs: (lhsC, rhsC) else: (rhsC, lhsC)
  if g.md.arch == Arm64 and ek in {AddC, SubC} and (mulLhs or mulRhs) and
     slotOf(g.prog, g.getType(mulC)).size == fslot.size:
    let tag =
      if ek == AddC: FmaddA64
      elif mulLhs: FnmsubA64          # a*b - c
      else: FmsubA64                 # c - a*b
    let (maC, mbC) = mulOperands(mulC)
    # maC is evaluated first; mbC and the addend must be leaves so tA/tB
    # survive their evaluation (a call would clobber the volatile temps).
    if g.fmaLeaf(mbC) and g.fmaLeaf(otherC):
      if dest.kind != InFReg: dest = g.takeFTmp(fslot)
      if dest.kind == InFReg:
        let fb = if fslot.size == 4: 32 else: 64
        var tA = g.takeFTmp(fslot)
        var tB = g.takeFTmp(fslot)
        if tA.kind == InFReg and tB.kind == InFReg:
          var dD = dest
          dD.typ = fslot
          g.emitFValue(maC, tA)
          if tA.isTemp and not g.rb.isBoundFTmp(tA.f): g.bindFTmp(tA.f, fb)
          g.emitFValue(mbC, tB)
          if tB.isTemp and not g.rb.isBoundFTmp(tB.f): g.bindFTmp(tB.f, fb)
          g.emitFValue(otherC, dD)
          if dest.isTemp and not g.rb.isBoundFTmp(dest.f): g.bindFTmp(dest.f, fb)
          g.ab.tree tag:
            g.emFReg(dest.f, fb)
            g.emFReg(tA.f, fb)
            g.emFReg(tB.f, fb)
          result = true
        g.freeVal(tA)
        g.freeVal(tB)

proc emitFBin*(g: var CodeGen; c: Cursor; dest: var Location) =
  ## FUSED a64 float binary-arith (allocFBin's policy inline).
  let op = fbinInst(c.exprKind)
  let ek = c.exprKind
  var lhsC, rhsC: Cursor
  var fslot = defaultFloatSlot()
  block:
    var cc = c
    cc.into:
      fslot = slotOf(g.prog, cc); skip cc              # result float type
      lhsC = cc; skip cc
      rhsC = cc; skip cc
      while cc.hasMore: skip cc
  let lHome = (if lhsC.kind == Symbol: g.plan.locationOfSym(lhsC.symId, cursorToPosition(g.buf[], lhsC)) else: noLoc)
  if g.tryEmitFma(lhsC, rhsC, ek, fslot, dest): return
  let swap = ek in {AddC, MulC} and g.foldableFloatLeaf(lhsC) and
             not g.foldableFloatLeaf(rhsC) and
             not (dest.kind == InFReg and lHome.kind == InFReg and lHome.f == dest.f)
  if swap:
    var acc = dest
    if acc.kind != InFReg: acc = g.takeFTmp(fslot)
    if acc.kind == NamedStack and acc.spillTemp:
      g.produceIntoFMem(c, acc); dest = acc; return
    let bits = if fslot.size == 4: 32 else: 64      # the OP's width, never the temp's
    var rdst = acc
    rdst.typ = fslot                                  # a literal operand materializes at it
    g.emitFValue(rhsC, rdst)                           # rhs → the accumulator
    if acc.isTemp and not g.rb.isBoundFTmp(acc.f): g.bindFTmp(acc.f, bits)
    if lHome.kind == InFReg:
      g.fbin(op, acc.f, lHome.f, bits)
    else:                                              # spilled float local: bridge load
      let lt = g.takeFBridge(bits)
      g.emFloatScalarLoad(lt, lHome.name, bits)
      g.fbin(op, acc.f, lt, bits)
      g.dropFBridge(lt)
    dest = acc
    return
  if dest.kind != InFReg: dest = g.takeFTmp(fslot)
  if dest.kind == NamedStack and dest.spillTemp:
    g.produceIntoFMem(c, dest); return
  if not dest.isTemp and dest.kind == InFReg:
    # The x64 twin's alias guard: the consumer handed us a local's own home
    # and the rhs still reads that local (`z = 1.0 - (r - z)`). Compute into
    # a temp, then move the result home.
    let lhsIsHome = lHome.kind == InFReg and lHome.f == dest.f
    if not lhsIsHome and g.exprReadsFReg(rhsC, dest.f):
      let home = dest
      let bits = if fslot.size == 4: 32 else: 64
      var t = g.takeFTmp(fslot)
      if t.kind == NamedStack:
        g.produceIntoFMem(c, t)
        g.emFloatScalarLoad(home.f, t.name, bits)
      else:
        g.emitFBin(c, t)
        g.fmovF(home.f, t.f, bits)
        g.freeVal(t)
      dest = home
      return
  let res = dest
  # The width is the operation's, from its result type, not the temp's the
  # consumer passed (see the x64 twin: a generic 8-byte temp made a float32
  # multiply a double op over a single-materialized literal).
  let bits = if fslot.size == 4: 32 else: 64
  var early = Location(kind: Undef)
  if g.plan.withheldF != {} and not g.foldableFloatLeaf(rhsC):
    # Nothing is held while an operand is computed, or a nest would take any number.
    early = g.takeFTmp(fslot)
    g.emitFValue(rhsC, early)
  var lD = res
  lD.typ = fslot
  g.emitFValue(lhsC, lD)                               # a → the result register
  if res.isTemp and not g.rb.isBoundFTmp(res.f): g.bindFTmp(res.f, bits)
  if rhsC.kind == Symbol and g.plan.locationOfSym(rhsC.symId, cursorToPosition(g.buf[], rhsC)).kind == InFReg:
    let rHome = g.plan.locationOfSym(rhsC.symId, cursorToPosition(g.buf[], rhsC))
    if rHome.f == res.f and
       not (lhsC.kind == Symbol and lhsC.symId == rhsC.symId):
      raiseAssert "arkham: float operand fold aliases the destination register"
    g.fbin(op, res.f, rHome.f, bits)                   # in-place local fold
  else:
    var rD = early
    if early.kind == Undef:
      rD = g.takeFTmp(fslot)
      g.emitFValue(rhsC, rD)
    if rD.kind == InFReg:
      g.fbin(op, res.f, rD.f, bits)
      g.freeVal(rD)
    else:                                              # eftmp-spilled rhs: bridge fold
      let fs2 = g.takeFBridge(bits)
      g.emFloatScalarLoad(fs2, rD.name, bits)
      g.fbin(op, res.f, fs2, bits)
      g.dropFBridge(fs2)
  dest = res

proc emitFValue*(g: var CodeGen; c: Cursor; dest: var Location) =
  ## FUSED a64 SIMD value: resolve `dest` (a v-register / eftmp slot) and
  ## materialize the float value there.
  if g.ranDry:                                 # nobody will read what is emitted here
    if dest.kind notin {InFReg, NamedStack}:
      dest = fregLoc(g.md.floatBridgeReg, dest.typ, isTemp = true)
    return
  if dest.kind == NamedStack and dest.spillTemp:
    g.produceIntoFMem(c, dest); return
  let f64 = defaultFloatSlot()
  case c.kind
  of FloatLit:
    if dest.kind != InFReg:
      dest = g.takeFTmp(if dest.typ.kind == AFloat: dest.typ else: f64)
      if dest.kind == NamedStack:
        g.produceIntoFMem(c, dest); return
    let bits = if dest.typ.size == 4: 32 else: 64
    if dest.isTemp and not g.rb.isBoundFTmp(dest.f): g.bindFTmp(dest.f, bits)
    let gpr = g.takeBridge()
    if bits == 32: g.movImm(gpr, int64(cast[uint32](float32(floatVal(c)))))
    else: g.movImm(gpr, cast[int64](floatVal(c)))
    g.fmovFromGpr(dest.f, gpr, bits)
    g.dropBridge gpr
  of Symbol:
    var home = g.plan.locationOfSym(c.symId, cursorToPosition(g.buf[], c))
    if home.kind == NoLoc:                             # a module-level float global / tvar
      var cc = c
      home = g.asLoc(cc)
    # store forwarding, the float half — see `emitValue` for the two doors
    home = (if dest.kind != InFReg: g.takeFForwarded(home) else: g.forwardFOf(home))
    case home.kind
    of InFReg:
      if dest.kind != InFReg:
        dest = home                                    # use the home in place
      elif home.f != dest.f:
        let bits = if dest.typ.size == 4: 32 else: 64
        if dest.isTemp and not g.rb.isBoundFTmp(dest.f): g.bindFTmp(dest.f, bits)
        g.fmovF(dest.f, home.f, bits)
      elif dest.isTemp and g.rb.isFMirror(dest.f):
        # the accumulator IS the mirroring register: take it over (see the GPR twin)
        g.bindFTmp(dest.f, if dest.typ.size == 4: 32 else: 64)
    else:
      if dest.kind != InFReg:
        dest = g.takeFTmp(if home.typ.kind == AFloat: home.typ else: g.exprSlot(c))
        if dest.kind == NamedStack:
          g.produceIntoFMem(c, dest); return
      let bits = if dest.typ.size == 4: 32 else: 64
      if dest.isTemp and not g.rb.isBoundFTmp(dest.f): g.bindFTmp(dest.f, bits)
      g.placeF(home, dest.f, bits)
  of TagLit:
    case c.exprKind
    of AddC, SubC, MulC, DivC: g.emitFBin(c, dest)
    of NegC:
      if dest.kind != InFReg:
        dest = g.takeFTmp(if dest.typ.kind == AFloat: dest.typ else: f64)
        if dest.kind == NamedStack:
          g.produceIntoFMem(c, dest); return
      let bits = if dest.typ.size == 4: 32 else: 64
      var inner: Cursor
      block:
        var cc = c
        cc.into:
          skip cc
          inner = cc; skip cc
          while cc.hasMore: skip cc
      var iv = dest                                    # dest-thread into the operand
      g.emitFValue(inner, iv)
      if dest.isTemp and not g.rb.isBoundFTmp(dest.f): g.bindFTmp(dest.f, bits)
      g.ensureFAccum(dest.f, iv, bits)
      g.ab.tree FnegA64: g.emFReg(dest.f, bits)
    of InfC, NeginfC, NanC:
      # `inf` / `-inf` / `nan` have no `fmov` immediate encoding (a64's 8-bit
      # float immediate covers only normal values), so they travel the same
      # route as any other float literal: bit pattern into a bridge GPR, then
      # `fmov` across.
      if dest.kind != InFReg:
        dest = g.takeFTmp(if dest.typ.kind == AFloat: dest.typ else: f64)
        if dest.kind == NamedStack:
          g.produceIntoFMem(c, dest); return
      let bits = if dest.typ.size == 4: 32 else: 64
      if dest.isTemp and not g.rb.isBoundFTmp(dest.f): g.bindFTmp(dest.f, bits)
      let gpr = g.takeBridge()
      g.movImm(gpr, specialFloatBits(c.exprKind, bits))
      g.fmovFromGpr(dest.f, gpr, bits)
      g.dropBridge gpr
    of ConvC, CastC: g.emitCast(c, dest)
    of CallC: g.emitCall(c, dest)
    of InstrC: g.emitInstr(c, dest)              # a vector row / float intrinsic
    of DotC, AtC, DerefC, PatC:
      # float lvalue load → fldr res, [addr]
      if dest.kind != InFReg:
        dest = g.takeFTmp(if dest.typ.kind == AFloat: dest.typ else: g.exprSlot(c))
        if dest.kind == NamedStack:
          g.produceIntoFMem(c, dest); return
      let bits = if dest.typ.size == 4: 32 else: 64
      g.emitLvalue(c)                                  # pick embedded base/index
      g.prematLval(c)
      if dest.isTemp and not g.rb.isBoundFTmp(dest.f): g.bindFTmp(dest.f, bits)
      g.ab.tree FldrA64:
        g.emFReg(dest.f, bits)
        g.ab.tree MemX: g.emLvalAddr(c)
      g.unbindLvalTemps(c)
      g.freeLvalTemps(c)
    of SufC, ParC:
      var inner: Cursor
      block:
        var cc = c
        cc.into:
          inner = cc; skip cc
          while cc.hasMore: skip cc
      g.emitFValue(inner, dest)
    else: raiseAssert "arkham a64n: emitFValue(fused) expr " & $c.exprKind
  else: raiseAssert "arkham a64n: emitFValue(fused) kind " & $c.kind
proc emitScalarCmp*(g: var CodeGen; aC0, bC0: Cursor; ek: LengExpr;
                    whenTrue: bool; fuseBranchTo = NoSymId): RiscInst =
  ## FUSED integer `cmp`: operands resolve dontCare (a home / immediate stays
  ## put; a computed subtree takes a temp) and the bridges serve everything
  ## else — 075b051's stackHomeSlot / placeImmTyped bridge typing preserved.
  ##
  ## `fuseBranchTo` names the label a conditional branch would jump to next. Given
  ## one, an `== 0` / `!= 0` (`nil` included — it is the same zero) is emitted as a
  ## single `cbz`/`cbnz` instead of `cmp`+`b.eq`, and `NoA64Inst` comes back to say
  ## the branch is already emitted. Only equality fuses: AArch64 has no
  ## compare-and-branch for the ordering conditions.
  g.bridgeStep("a `cmp` with both operands spilled", bdTwoInRegs)
  var aC = aC0
  var bC = bC0
  if g.isWideExpr(aC) or g.isWideExpr(bC):
    return g.emitWideCmp(aC, bC, ek, whenTrue)
  let signed = not (g.cmpOperandUnsigned(aC) or g.cmpOperandUnsigned(bC))
  result =
    case ek
    of EqC:  (if whenTrue: BeqA64 else: BneA64)
    of NeqC: (if whenTrue: BneA64 else: BeqA64)
    of LtC:  (if whenTrue: (if signed: BltA64 else: BloA64) else: (if signed: BgeA64 else: BhsA64))
    of LeC:  (if whenTrue: (if signed: BleA64 else: BlsA64) else: (if signed: BgtA64 else: BhiA64))
    else: raiseAssert "arkham a64n: cond " & $ek
  if isCmpImmLeaf(aC) and not isCmpImmLeaf(bC):
    # `cmp`'s first operand must be a register, so a literal there is first
    # materialised into a bridge. Leng has no `>`/`>=` — they ARE `<`/`<=` with
    # the operands exchanged — so `0 <= i` reaches us as `(le 0 i)` and every
    # lower-bound check paid that materialisation. Exchange and mirror instead.
    swap(aC, bC)
    result = mirrorBranch(result)
  var aMem = false
  # A mem lhs folds via a bridge, which is then held while the rhs is evaluated. A proc
  # that ran out has the lhs wait in a slot instead.
  let early = g.plan.withheld != {} and not g.isFoldableLeaf(bC)
  var aD = g.leafLoc(aC, g.isFoldableMemLeaf(aC), not early, aMem)
  if early and aD.kind == InReg and aD.isTemp and aD.r in g.bridgeRegs:
    discard g.outOfRegs("a compare operand")
  var aReg = NoReg
  var aBridge = NoReg
  if aD.kind == InReg: aReg = aD.r
  elif not early:
    aBridge = g.takeBridge(g.cmpBridgeSlot(aD, aC))
    g.placeCmpOperand(aD, aC, aBridge)
    aReg = aBridge
  var bMem = false
  let bD = g.leafLoc(bC, g.isFoldableMemLeaf(bC), true, bMem)
  if aReg == NoReg:
    aBridge = g.takeBridge(g.cmpBridgeSlot(aD, aC))
    g.placeCmpOperand(aD, aC, aBridge)
    aReg = aBridge
  var fused = false
  if bD.kind == Imm and bD.ival == 0 and ek in {EqC, NeqC} and fuseBranchTo != NoSymId:
    # `x == 0` / `x != 0` against a label: one `cbz`/`cbnz`, no flags involved.
    # `result` already carries the sense (`whenTrue` folded in) and, for a swapped
    # `0 == x`, the mirror — and mirroring leaves BeqA64/BneA64 alone, so reading
    # it here is exactly reading "branch when equal / when not equal".
    g.ab.tree (if result == BeqA64: CbzA64 else: CbnzA64):
      g.emReg aReg
      g.ab.sym fuseBranchTo
    fused = true
  elif bD.kind == Imm and bD.ival >= 0 and bD.ival <= 0xFFFF:
    g.ab.tree CmpA64: (g.emReg aReg; g.emImm(bD))
  else:
    var bReg = NoReg
    var bBridge = NoReg
    if bD.kind == InReg: bReg = bD.r
    else:
      bBridge = g.takeBridge(g.cmpBridgeSlot(bD, bC), avoid = aReg)
      g.placeCmpOperand(bD, bC, bBridge)
      bReg = bBridge
    g.ab.tree CmpA64: (g.emReg aReg; g.emReg bReg)
    if bBridge != NoReg: g.dropBridge bBridge
  if bMem: g.freeLvalTemps(bC)
  else: g.freeVal(bD)
  if aBridge != NoReg: g.dropBridge aBridge
  if aMem: g.freeLvalTemps(aC)
  else: g.freeVal(aD)
  if fused: result = NoA64Inst

proc emitFloatCmp*(g: var CodeGen; aC, bC: Cursor; ek: LengExpr; whenTrue: bool): RiscInst =
  ## The float twin of `emitScalarCmp`: emit `fcmp` and return the `b.cond` taken
  ## when the relation holds as `whenTrue`. Unlike x86, AArch64 needs no second
  ## branch for NaN: `fcmp` leaves an unordered pair as C=1 V=1 Z=0 N=0, which
  ## every one of `lo`/`ls`/`eq` reads as false and `ne` as true — IEEE's answers.
  let fbits = g.floatBits(aC)
  result =
    case ek
    of EqC:  (if whenTrue: BeqA64 else: BneA64)
    of NeqC: (if whenTrue: BneA64 else: BeqA64)
    of LtC:  (if whenTrue: BloA64 else: BhsA64)
    of LeC:  (if whenTrue: BlsA64 else: BhiA64)
    else: raiseAssert "arkham a64n: float cond " & $ek
  # Both operands are seeded with the compare's OWN float slot rather
  # than `dontCare`. `emitFValue` picks a float LITERAL's bit pattern
  # from the destination slot, so an unseeded one builds the DOUBLE
  # pattern — and the `fcmp` below, correctly `fbits` wide, then reads
  # the wrong half of it. That is why `f > 1.4'f32` compared garbage
  # while `f > g` with a `float32` variable was right: only the literal
  # operand had no width to go on. Same lesson as the `Mem` destination
  # in `genStore` and the field destination in `genFieldStore`.
  let cmpSlot = g.exprSlot(aC)
  let seed = (if cmpSlot.kind == AFloat: Location(kind: Undef, typ: cmpSlot)
              else: dontCare)
  var fa = seed
  g.emitFValue(aC, fa)
  var fb = seed
  g.emitFValue(bC, fb)
  var ra = NoFReg
  var rb = NoFReg
  if fa.kind != InFReg: (ra = g.takeFBridge(fbits); g.placeF(fa, ra, fbits))
  if fb.kind != InFReg: (rb = g.takeFBridge(fbits); g.placeF(fb, rb, fbits))
  g.ab.tree FcmpA64:
    g.emFReg((if ra != NoFReg: ra else: fa.f), fbits)
    g.emFReg((if rb != NoFReg: rb else: fb.f), fbits)
  if rb != NoFReg: g.dropFBridge(rb)
  if ra != NoFReg: g.dropFBridge(ra)
  g.freeVal(fb)
  g.freeVal(fa)

proc emitCond*(g: var CodeGen; c: Cursor; toLabel: SymId; whenTrue: bool) =
  ## FUSED branch test — the a64 twin of x64's emitCond.
  if c.kind == TagLit and c.exprKind == OvfC:
    case g.ovfMode
    of OvfSign:
      g.ab.tree CmpA64: (g.emReg g.ovfReg; g.ab.intLit 0)
      g.emBr(if whenTrue: BltA64 else: BgeA64, toLabel)
    of OvfCmpLo:
      g.ab.tree CmpA64: (g.emReg g.ovfReg; g.emReg g.ovfReg2)
      g.emBr(if whenTrue: BloA64 else: BhsA64, toLabel)
    of OvfNeqZero:
      g.ab.tree CmpA64: (g.emReg g.ovfReg; g.ab.intLit 0)
      g.emBr(if whenTrue: BneA64 else: BeqA64, toLabel)
    of OvfNone:
      raiseAssert "arkham a64n: (ovf) with no preceding keepovf"
    for i in 0 ..< g.ovfBridges.len: g.dropBridge g.ovfBridges[i]
    g.ovfBridges = @[]
    g.ovfMode = OvfNone
    return
  if c.kind == TagLit and c.exprKind in {AndC, OrC, NotC}:
    let ek = c.exprKind
    var aC = default(Cursor)
    var bC = default(Cursor)
    block:
      var cc = c
      cc.into:
        if cc.hasMore: (aC = cc; skip cc)
        if cc.hasMore: (bC = cc; skip cc)
        while cc.hasMore: skip cc
    case ek
    of NotC: g.emitCond(aC, toLabel, not whenTrue)
    of AndC:
      if whenTrue:
        let lSkip = g.freshLabel()
        g.emitCond(aC, lSkip, false)
        g.emitCond(bC, toLabel, true)
        g.emLab(lSkip)
      else:
        g.emitCond(aC, toLabel, false)
        g.emitCond(bC, toLabel, false)
    else:
      if whenTrue:
        g.emitCond(aC, toLabel, true)
        g.emitCond(bC, toLabel, true)
      else:
        let lSkip = g.freshLabel()
        g.emitCond(aC, lSkip, true)
        g.emitCond(bC, toLabel, false)
        g.emLab(lSkip)
    return
  if c.kind == TagLit and c.exprKind in {EqC, NeqC, LtC, LeC}:
    let ek = c.exprKind
    var aC, bC: Cursor
    block:
      var cc = c
      cc.into:
        aC = cc; skip cc
        bC = cc; skip cc
        while cc.hasMore: skip cc
    if g.isFloatExpr(aC):
      g.emBr(g.emitFloatCmp(aC, bC, ek, whenTrue), toLabel)
      return
    let tag = g.emitScalarCmp(aC, bC, ek, whenTrue, fuseBranchTo = toLabel)
    if tag != NoA64Inst: g.emBr(tag, toLabel)      # NoA64Inst: fused into a cbz/cbnz
    return
  # A bare truthiness test — `if flag`, `while p` — is a zero test, so it is a
  # `cbz`/`cbnz` too and never needs the flags.
  var v = needsReg(g.valueSlot(c))
  g.emitValue(c, v)
  let zTag = if whenTrue: CbnzA64 else: CbzA64
  if v.kind == InReg:
    g.ab.tree zTag: (g.emReg v.r; g.ab.sym toLabel)
    g.freeVal(v)
  else:                                            # pool-dry etmp bool: bridge reload
    let b = g.takeBridge(v.typ)
    g.place(v, b)
    g.ab.tree zTag: (g.emReg b; g.ab.sym toLabel)
    g.dropBridge b

proc emitCondValue*(g: var CodeGen; c: Cursor; dest: var Location) =
  ## FUSED comparison as a 0/1 VALUE: the result temp is reserved and bound
  ## before the condition emits, so operand picks cannot land on it.
  case dest.kind
  of Undef, NeedsReg, RegOrImm: dest = g.takeTmp(ScalarSlot)
  else: discard
  if dest.kind == NamedStack and dest.spillTemp:
    g.produceIntoMem(c, dest); return
  let res = dest
  assert res.kind == InReg, "arkham a64n: cond-value result " & $res.kind
  if res.isTemp and not g.rb.isBoundTemp(res.r): g.bindTemp(res.r, res.typ)
  let lEnd = g.freshLabel()
  if not res.isTemp and g.exprReadsReg(c, res.r):
    # `b = not b`: the destination is a home the condition READS, so the
    # assume-1 scheme below would overwrite the operand before testing it and
    # `b` would stick at false. Test first, then write — the x64 order.
    let lFalse = g.freshLabel()
    g.emitCond(c, lFalse, whenTrue = false)
    g.movImm(res.r, 1)
    g.emBr(BA64, lEnd)
    g.emLab(lFalse)
    g.movImm(res.r, 0)
    g.emLab(lEnd)
    dest = res
    return
  if g.plan.withheld != {} and res.r in g.producing:
    # A nest of comparisons on its way to memory: held across the operands, this
    # register would be one per level.
    g.unbindTemp(res.r)
    let lTrue = g.freshLabel()
    g.emitCond(c, lTrue, whenTrue = true)
    g.bindTemp(res.r, res.typ)
    g.movImm(res.r, 0)
    g.emBr(BA64, lEnd)
    g.emLab(lTrue)
    g.movImm(res.r, 1)
    g.emLab(lEnd)
    dest = res
    return
  g.movImm(res.r, 1)
  # A register the caller names (an argument register) carries no binding of its own,
  # and the operands must not pick it while it holds the 1.
  let seal = not res.isTemp and res.r notin g.pickedRegs
  if seal: g.pickedRegs.incl res.r
  g.emitCond(c, lEnd, whenTrue = true)
  if seal: g.pickedRegs.excl res.r
  g.movImm(res.r, 0)
  g.emLab(lEnd)
  dest = res
proc lvalBaseIn(g: var CodeGen; c: Cursor; r: Reg): bool =
  ## Did `emitLvalue` give the address of `c`'s global base the register `r`?
  var cc = c
  while cc.kind == TagLit and cc.exprKind in {DotC, AtC, BaseobjC}:
    let isBaseobj = cc.exprKind == BaseobjC
    inc cc
    if isBaseobj: (skip cc; skip cc)                     # base type, depth
  result = cc.kind == Symbol and
           g.plan.locationOfSym(cc.symId, g.posOf(cc)).kind == NoLoc and
           g.plan.planned(g.posOf(cc)).kind == InReg and g.plan.planned(g.posOf(cc)).r == r

proc emitMemLoad*(g: var CodeGen; c: Cursor; dest: var Location) =
  ## FUSED addressing expr in VALUE position → load `[addr]` into a register.
  let wr = g.pairFieldReg(c)
  if wr != NoReg:
    g.forceRegDest(dest)
    if dest.kind == NamedStack and dest.spillTemp:
      g.produceIntoMem(c, dest); return
    let res = dest
    # A POINTER field keeps its real type (`valueSlot`'s rule), exactly as the memory
    # path below does: a `dontCare` destination arrives as the generic `(i 64)`
    # `ScalarSlot`, and a `(cmp thatTemp (nil))` — the null test on a `seq`'s `data`
    # word, read out of a by-value ≤16B aggregate held in a register pair — is a type
    # error against it.
    var bindSlot = res.typ
    if g.slotIsPointer(g.exprSlot(c)): bindSlot = g.exprSlot(c)
    if res.isTemp and not g.rb.isBoundTemp(res.r): g.bindTemp(res.r, bindSlot)
    if res.r != wr: g.movReg(res.r, wr)
    dest = res
    return
  g.forceRegDest(dest)
  if dest.kind == NamedStack and dest.spillTemp:
    g.produceIntoMem(c, dest); return
  let res = dest
  let sealedHere = res.kind == InReg and not res.isTemp and not g.plan.isSealed(res.r)
  if sealedHere: g.plan.seal {res.r}
  if g.plan.withheld != {} and res.isTemp and not g.rb.isBoundTemp(res.r):
    # `res` is bound below, before the address is computed: see `evalLvalParts`. Until
    # then it is anybody's scratch, but no part may be left in it.
    let picked = res.r in g.pickedRegs
    g.pickedRegs.incl res.r
    g.emitLvalue(c, globBase = res)
    if not picked: g.pickedRegs.excl res.r
    g.evalLvalParts(c)
  else:
    g.emitLvalue(c, globBase = res)             # picks; a global base reuses the result reg
  # The base's address goes into `res` before the index is computed.
  let baseSealed = sealedHere and g.lvalBaseIn(c, res.r)
  if sealedHere and not baseSealed: g.plan.unseal {res.r}
  let cty = resolveType(g.prog, g.getType(c))
  if cty.typeKind in {LengType.ArrayT, LengType.FlexarrayT}:
    # an array / flexarray lvalue DECAYS to its address
    if res.isTemp and not g.rb.isBoundTemp(res.r): g.bindTemp(res.r, ScalarSlot)
    g.prematLval(c)
    g.ab.tree LeaA64: (g.emReg res.r; g.emLvalAddr(c))
    g.unbindLvalTemps(c)
  else:
    var bindSlot = res.typ
    if g.slotIsPointer(g.exprSlot(c)): bindSlot = g.exprSlot(c)
    if res.isTemp and not g.rb.isBoundTemp(res.r): g.bindTemp(res.r, bindSlot)
    g.prematLval(c)
    g.ab.tree MovA64:
      g.emReg res.r
      g.ab.tree MemX: g.emLvalAddr(c)
    g.unbindLvalTemps(c)
  g.freeLvalTemps(c)
  if baseSealed: g.plan.unseal {res.r}
  dest = res

proc emitAddr*(g: var CodeGen; c: Cursor; dest: var Location) =
  ## FUSED `(addr lvalue)` → a pointer in a register; identity `&(deref p)`
  ## with a register-homed `p` and a transient dest is `p`'s register itself.
  var lv: Cursor
  block:
    var cc = c
    cc.into:
      lv = cc; skip cc
      while cc.hasMore: skip cc
  if dest.kind in {NeedsReg, RegOrImm, Undef}:
    if lv.kind == TagLit and lv.exprKind == DerefC:
      var p = lv; inc p
      if p.kind == Symbol:
        let home = g.plan.locationOfSym(p.symId, cursorToPosition(g.buf[], p))
        if home.kind == InReg:
          dest = home                           # the address IS p's register
          return
  g.forceRegDest(dest)
  if dest.kind == NamedStack and dest.spillTemp:
    g.produceIntoMem(c, dest); return
  g.emitLvalAddr(lv, g.exprSlot(c), dest)

proc emitLvalAddr*(g: var CodeGen; lv: Cursor; aslot: AsmSlot; dest: var Location) =
  ## The address of the lvalue `lv` into the register `dest` (an `InReg`: a temp,
  ## or an argument register); `aslot` types it. `emitAddr`'s general case.
  let res = dest
  # Same stale-scalar-in-arg-reg hole as the x64 twin: `&stackAgg` dest-threaded
  # into x0 while a dead bool/int local is still bound there.
  if res.kind == InReg and not res.isTemp and g.rb.isBound(res.r) and
     not g.rb.isBoundTemp(res.r) and not g.rb.isPtrBound(res.r):
    g.releaseStaleName(res.r)
  g.emitLvalue(lv, globBase = res)              # a global base reuses the lea dest
  let baseSealed = not res.isTemp and not g.plan.isSealed(res.r) and g.lvalBaseIn(lv, res.r)
  if baseSealed: g.plan.seal {res.r}
  g.aggrAddrInto(lv, res.r, aslot,
                 doBind = res.isTemp or not g.rb.isBound(res.r))
  g.freeLvalTemps(lv)
  if baseSealed: g.plan.unseal {res.r}
  dest = res

proc emitCast*(g: var CodeGen; c: Cursor; dest: var Location) =
  ## FUSED `(conv|cast Type inner)` — the a64 twin: bit-reinterprets use fmov,
  ## a pointer-typed literal spells its cast out (075b051's placeImmTyped).
  let isCast = c.exprKind == CastC
  var targetCur, tc, inner: Cursor
  block:
    var cc = c
    cc.into:
      targetCur = cc
      tc = resolveType(g.prog, cc); skip cc
      inner = cc; skip cc
      while cc.hasMore: skip cc
  let toBool = not isCast and slotOf(g.prog, tc).kind == ABool   # `x != 0`
  if g.isWideExpr(inner) and not g.isWideExpr(c) and
     not g.isFloatExpr(c):
    # The NARROWING direction: `int32(x64)` / `cast[uint](x64)`. The widening one
    # and wide→wide are produced by `emitWideAsLoc`, which `emitValue` reached
    # before this proc; `float(x64)` is not a narrowing at all and is refused a
    # few lines down (`isWideSlot` is about INTEGERS, so a 64-bit float does not
    # answer to it and would otherwise fall in here).
    g.emitWideToNarrow(inner, targetCur, dest, toBool)
    return
  if g.isFloatExpr(c):                          # → float result
    if g.isWideExpr(inner):
      # `float32(someInt64)` — the mirror of the float→int64 case. FPv4-SP
      # converts FROM a 32-bit integer only, and narrowing the source first
      # would be silently wrong for anything past 2^31.
      lengError c, "arkham cortex-m: converting a 64-bit integer to a float needs " &
        "a runtime routine this backend does not provide — FPv4-SP converts from " &
        "32 bits (see M5 in doc/cortex_m.md)", lengInfo(c)
    if dest.kind != InFReg:
      dest = g.takeFTmp(if dest.typ.kind == AFloat: dest.typ
                        else: defaultFloatSlot())
    if dest.kind == NamedStack and dest.spillTemp:
      g.produceIntoFMem(c, dest); return
    let res = dest
    # Both widths come from the TYPES, never from a register slot (the x64
    # twin's lesson): `dest` and a don't-care operand location are generic
    # 8-byte floats, so `float64(16777217.0'f32)` materialized the literal as an
    # f64 and then "converted" it from 32 bits.
    var tgc = targetCur
    let dstBits = if slotOf(g.prog, tgc).size == 4: 32 else: 64
    if g.isFloatExpr(inner):
      let srcBits = g.floatBits(inner)
      var fv = dontCare
      fv.typ = AsmSlot(cls: AFloat, size: srcBits div 8, align: srcBits div 8)
      g.emitFValue(inner, fv)
      if res.isTemp and not g.rb.isBoundFTmp(res.f): g.bindFTmp(res.f, dstBits)
      if srcBits == dstBits:
        g.ensureFAccum(res.f, fv, dstBits)
      else:
        if fv.kind == InFReg: g.emFcvt(res.f, fv.f, dstBits, srcBits)
        else:
          let b = g.takeFBridge(srcBits)
          g.placeF(fv, b, srcBits)
          g.emFcvt(res.f, b, dstBits, srcBits)
          g.dropFBridge(b)
        g.freeVal(fv)
    else:
      var iv = needsReg(ScalarSlot)
      g.emitValue(inner, iv)
      var ivReg: Reg
      var ivBridge = NoReg
      if iv.kind == InReg: ivReg = iv.r
      else:
        ivBridge = g.takeBridge(iv.typ)
        g.place(iv, ivBridge)
        ivReg = ivBridge
      if res.isTemp and not g.rb.isBoundFTmp(res.f): g.bindFTmp(res.f, dstBits)
      let (srcW, srcSigned) = g.srcWidthSigned(inner)
      if isCast:
        g.fmovFromGpr(res.f, ivReg, dstBits)
      else:
        g.extendTo(ivReg, srcW, srcSigned)
        g.fcvtI2F(if srcSigned: ScvtfA64 else: UcvtfA64, res.f, ivReg, dstBits)
      if ivBridge != NoReg: g.dropBridge ivBridge
      else: g.freeVal(iv)
    dest = res
    return
  if g.isFloatExpr(inner):                      # float → int/ptr
    g.forceRegDest(dest)
    if dest.kind == NamedStack and dest.spillTemp:
      g.produceIntoMem(c, dest); return
    let res = dest
    # The OPERAND's float width (see the x64 twin): a don't-care location is a
    # generic 8-byte float, so its slot cannot tell an f32 from an f64.
    let fbits = g.floatBits(inner)
    var fv = dontCare
    fv.typ = AsmSlot(cls: AFloat, size: fbits div 8, align: fbits div 8)
    g.emitFValue(inner, fv)
    var fb = NoFReg
    if fv.kind != InFReg:
      fb = g.takeFBridge(fbits)
      g.placeF(fv, fb, fbits)
      g.freeVal(fv)
      fv = fregLoc(fb, fv.typ)
    if res.isTemp and not g.rb.isBoundTemp(res.r): g.bindTemp(res.r, res.typ)
    if isCast:
      g.fmovToGpr(res.r, fv.f, fbits)
    elif toBool:                                # the bits but the sign
      g.fmovToGpr(res.r, fv.f, fbits)
      g.binImm(LslA64, res.r, wordBits() + 1 - fbits)
      g.nonZeroTo01(res.r)
    else:
      g.fcvtF2I(if isSignedType(tc): FcvtzsA64 else: FcvtzuA64, res.r, fv.f, fbits)
      if not isPtrType(tc):
        let targetW = intTypeWidth(tc)
        if targetW < 64: g.extendTo(res.r, targetW, signed = isSignedType(tc))
    if fb != NoFReg: g.dropFBridge(fb)
    else: g.freeVal(fv)
    dest = res
    return
  # ── int↔int / pointer reinterpret. Narrowing over a frozen symbol home
  # forces a fresh temp (copy-then-narrow, source intact).
  # A conversion over a local read at its LAST use (`Plan.donates`) takes the
  # local's register as its own temp (`takeDying`, at the read below) and
  # re-represents the value there: nothing reads the local at its declared type
  # afterwards, so none of the copy guards below applies (#3558). Only the
  # narrowing one stays.
  var root = inner
  while root.kind == TagLit and root.exprKind in {CastC, ConvC}:
    inc root; skip root                                  # past tag + target type
  let rootDies = root.kind == Symbol and dest.kind in {Undef, NeedsReg, RegOrImm} and
                 g.mayDonate(root.symId,
                             g.plan.locationOfSym(root.symId, cursorToPosition(g.buf[], root)),
                             cursorToPosition(g.buf[], root))
  block:
    if inner.kind == TagLit and inner.exprKind in {CastC, ConvC} and not rootDies and
       dest.kind in {Undef, NeedsReg, RegOrImm}:
      # A cast CHAIN over a register-homed local: see the x64 twin. The inner
      # relabel threads the local's home up, and the extend would rewrite it.
      if root.kind == Symbol and
         g.plan.locationOfSym(root.symId, cursorToPosition(g.buf[], root)).kind == InReg:
        g.forceRegDest(dest)
    if inner.kind == Symbol and not rootDies and dest.kind in {Undef, NeedsReg, RegOrImm}:
      # The same hazard one level down: `cast[int32](u)` over a register-homed
      # `u: uint32` keeps the width but changes the EXTENSION, and the tail
      # re-extends whatever register the value is in — `u`'s own. Only a pure
      # relabel (same register representation) may use the home in place.
      let sh = g.plan.locationOfSym(inner.symId, cursorToPosition(g.buf[], inner))
      var tgc2 = targetCur
      let tslot = slotOf(g.prog, tgc2)
      if sh.kind == InReg and tslot.kind in {ABool, AInt, AUInt} and
         sh.typ.kind in {ABool, AInt, AUInt} and not sameRegRepr(sh.typ, tslot):
        g.forceRegDest(dest)
    if inner.kind == Symbol:
      let sh = g.plan.locationOfSym(inner.symId, cursorToPosition(g.buf[], inner))
      var tgc = targetCur
      if sh.kind in {InReg, NamedStack} and slotOf(g.prog, tgc).size < sh.typ.size:
        g.forceRegDest(dest)
      elif sh.kind == InReg and not rootDies and dest.kind in {Undef, NeedsReg, RegOrImm} and
           (isPtrType(tc) or g.slotIsPointer(sh.typ)):
        # A pointer-ness change over a register-homed local, with no destination
        # of our own: without a temp the value would be threaded up in the
        # SYMBOL's home and the re-representation below would `rebindLocalAs`
        # that home — retyping the local itself for the rest of its scope. A
        # later use at its declared type then fails the binding checker. The
        # x64 twin carries the measured repro.
        g.forceRegDest(dest)
  if dest.kind == NamedStack and dest.spillTemp:
    # The destination is an `(s)` SPILL slot: the pools were dry when the guard above
    # forced a register. Stage the WHOLE node through the produce bridge — that
    # re-enters here with a fixed REGISTER destination, so the re-representation
    # really happens — and store the converted value. Falling through instead
    # threaded the slot down as the INNER's destination and bailed out at the
    # spilled guard below, dropping the conversion. Same shape as the two float
    # arms above; `produceIntoMem`'s x16-is-free contract is the caller's, as there.
    g.produceIntoMem(c, dest); return
  if dest.kind in {NamedStack, Mem}:
    # a memory-home destination: compute into a temp, re-represent, store
    var tmp = needsReg(dest.typ)
    g.emitCast(c, tmp)
    if tmp.kind == InReg:
      g.storeReg(dest, tmp.r)
      g.freeVal(tmp)
    else:
      let b = g.takeBridge(tmp.typ)
      g.place(tmp, b)
      g.storeReg(dest, b)
      g.dropBridge b
    return
  # Pre-retype a register-homed named dest to the INNER's type while the inner
  # emits, and put the target type back after the extend below. The register
  # genuinely HOLDS the inner's value until `extendTo` converts it, so a `(u 8)`
  # local receiving an `(i 64)` value is a narrowing move nifasm rejects — rightly:
  # the narrowing is the `lsl`/`lsr` pair that follows, not the move. Zero machine
  # code; only the declared type moves. Mirrors the x86-64 twin.
  if dest.kind == InReg and not dest.isTemp and g.exprReadsReg(inner, dest.r):
    # The pre-retype below renames the destination to the INNER's type while the
    # inner emits — wrong when the inner READS the destination at its own type
    # (`a = uint64(ord(p * a <= x))` multiplied by a `bool`-typed `a`). Convert
    # into a temp, then move it home.
    let home = dest
    var t = needsReg(home.typ)
    g.emitCast(c, t)
    if t.kind == InReg:
      g.movReg(home.r, t.r)
      g.freeVal(t)
    else:
      g.place(t, home.r)
    dest = home
    return
  var preRetyped = NoSymId
  if dest.kind == InReg and not dest.isTemp:
    let nm = g.rb.boundName(dest.r)
    var st = g.getType(inner)
    if nm != NoSymId and bindTypeDiffers(g.prog, st, targetCur):
      g.rebindLocalAs(nm, dest.r, st)
      preRetyped = nm
  var iv = dest                                 # identity: thread dest down
  if iv.kind == Undef:
    # An unconstrained dest could resolve to the inner's memory home — but the
    # cast re-represents (rebind/extend) in a REGISTER. Demand reg-or-imm: a
    # foldable literal stays an Imm (returned above), a memory home loads.
    iv = regOrImm(dest.typ)
  if iv.typ.cls in {ABool, AInt, AUInt} and iv.typ.size < 8 and not isPtrType(tc) and
     (iv.kind in {NeedsReg, RegOrImm} or
      (iv.kind == InReg and iv.isTemp and not g.rb.isBoundTemp(iv.r))):
    # An int↔int re-representation happens IN a register and is FINISHED by the
    # explicit `extendTo` below, so the register that receives the source must be
    # bound at the canonical 64-bit width. Binding it at the TARGET's narrow width
    # instead made the move that brings the (64-bit) source in a narrowing reg→reg
    # move — `(mov u16tmp i64local)` — which nifasm rejects, even though the very
    # next `lsl`/`lsr` pair is what performs the narrowing.
    iv.typ = ScalarSlot
  let anyReg = iv.kind in {NeedsReg, RegOrImm}
  g.emitValue(inner, iv)
  if anyReg and inner.kind == TagLit and iv.kind == InReg and not iv.isTemp and
     not isPtrType(tc) and
     min(intTypeWidth(tc), g.srcWidthSigned(inner)[0]) < wordBits():
    # The inner is the value of a local after all (`x * 1`) and came back in the
    # local's own register, which the extend below would rewrite.
    let home = iv.r
    iv = g.takeTmp(iv.typ)
    if iv.kind == InReg:
      g.bindTemp(iv.r, iv.typ)
      g.movReg(iv.r, home)
    else:
      g.storeReg(iv, home)
  dest = iv
  if dest.kind == Imm:
    # A folded constant reinterprets freely, but a narrowing cast must keep only
    # the target width (`cast[byte](4000)` → 160), else a later `(mov (u 8) 4000)`
    # fails nifasm's literal-fits-width check.
    if toBool: dest.ival = ord(dest.ival != 0)
    elif not isPtrType(tc):
      let tw = intTypeWidth(tc)
      if tw < 64:
        dest.ival = truncateImm(dest.ival, tw, isSignedType(tc))
    return
  if dest.kind == NamedStack and dest.spillTemp:
    # The INNER settled in an `(s)` spill slot: the pools ran dry resolving it, and
    # the value came back in memory. The re-representation is an INSTRUCTION, so it
    # has nowhere to happen there — this used to just `return`, and the cast became
    # a no-op. Stage it: load the slot into the produce bridge, convert, store back.
    # x16 is free by the same argument that let it be used a moment ago: reaching
    # here means `emitValue` routed the inner through `produceIntoMem`, which took
    # and released it.
    let s = g.takeProduceBridge(ScalarSlot)    # canonical 64-bit: the extend narrows
    var rl = regLoc(s, ScalarSlot, isTemp = true)
    g.emScalarLoad(s, dest.name)
    g.reReprCast(rl, inner, targetCur, tc, isCast, NoSymId)
    g.emScalarStore(dest.name, s)
    g.unbindTemp(s)
    return
  assert dest.kind == InReg, "arkham a64n: cast result " & $dest.kind
  g.reReprCast(dest, inner, targetCur, tc, isCast, preRetyped)

type
  MoveSrc = enum
    ## Where a register-passed argument word comes from once phase 1 has run.
    ## None of them is computed any more: each is a register, a place in memory,
    ## or an address, and phase 2 only moves. (The x64 twin's, plus the 64-bit
    ## scalar words of a 32-bit target.)
    msLeaf         ## a scalar leaf expression `cur` (a literal, a symbol)
    msReg          ## register `r` (a float move: `f`): a park, a pair-home word
    msLoc          ## the park slot `loc`
    msPtrWord      ## word `idx` of the aggregate the register `r` points to
    msSlotPtrWord  ## word `idx` of the aggregate the slot `loc` holds a pointer to
    msHomeWord     ## word `idx` of the aggregate in the stack home `name`
    msGlobalWord   ## word `idx` of the global (or thread-local) `name`
    msHomeAddr     ## `&name`, a stack home
    msGlobalAddr   ## `&name`, a module-level global
    msTvarAddr     ## `&name`, a thread-local
    msWideTrunc    ## the low word of the 64-bit value in slot `name`
    msWideWord     ## word `idx` of the 64-bit value in slot `name`
  ArgMove = object
    dst: Reg                     ## the ABI register — or, for a float, `fdst`
    fdst: FReg
    nameIdx, word: int           ## binds `(arg pN [word])`; `word < 0`: unindexed
    kind: MoveSrc
    cur: Cursor
    r: Reg
    f: FReg
    loc: Location
    name: SymId
    idx: int                     ## the word index
    bytes: int                   ## the aggregate's size (a short last word is a
                                 ## tail); a float's width
    isTvar: bool
    valueSym: SymId              ## a leaf's own symbol, which may stay bound to `dst`
    reads: set[Reg]              ## the registers loading this move reads
    freads: set[FReg]

proc memLvalDest(g: var CodeGen; lv: Cursor): Location =
  ## Where a store to the lvalue `lv` goes: the destination `(asgn lv …)` uses.
  if lv.kind == Symbol:
    result = g.plan.locationOfSym(lv.symId, cursorToPosition(g.buf[], lv))
    if result.kind == NoLoc:
      var lc = lv
      result = g.asLoc(lc)                      # a global / threadvar
    elif result.kind == InReg and g.varType.hasKey(lv.symId):
      result = memLoc(lv, g.exprSlot(lv))       # a by-ref aggregate param's pointee
  else:
    result = memLoc(lv, ScalarSlot)

proc memAddrInto(g: var CodeGen; lv: Cursor; r: Reg) =
  ## `r` ← the address of the lvalue `lv` (`r` is bound by the caller).
  if lv.kind != Symbol: g.emitLvalue(lv)
  g.aggrAddrInto(lv, r, addrSlot(), doBind = false)
  if lv.kind != Symbol: g.freeLvalTemps(lv)

proc takeMemTmp(g: var CodeGen; what: string): Reg =
  let t = g.takeTmp(ScalarSlot)
  if t.kind != InReg: raiseAssert "arkham risc: no temp for " & what & " in " & g.curProcName
  g.bindTemp(t.r, ScalarSlot)
  result = t.r

proc lowMask(n: int): int64 =
  ## The low `n` bytes set (0 < n < 8).
  (1'i64 shl (8 * n)) - 1

proc emitMemInstr*(g: var CodeGen; c: Cursor; op: IntrinsicOp; dest: var Location) =
  ## A block-memory row: an instruction like any other, chosen from the operands'
  ## TYPE and the byte count N — see the x86-64 twin. The byte-order compare of a
  ## scalar uses `rev` on AArch64 and a byte at a time elsewhere; a scalar wider
  ## than a register (a 64-bit value on a 32-bit target) takes the memory form.
  let ops = memRowOperands(c)
  let countArg = memRowCountArg(ops, op)
  let present = not cursorIsNil(countArg)
  if present and not isConstCount(countArg):
    # A runtime count: the inline loop a call to the importc'd C function of that
    # name gets (the `memIntrin` arm of `emitCall`) — the analyser records it as a
    # call point for that reason.
    g.killAllMirrors()
    var lits = createTokenBuf(4, sharedPool = c.pool, sharedTags = c.tags)
    let argCurs = memRowArgs(c, op, lits)
    let builtin = case op
                  of ZeroMemOp: "memset"
                  of CopyMemOp: "memcpy"
                  else: "memcmp"
    g.emitMemIntrin(argCurs, builtin, locOps = (if op == ZeroMemOp: 1 else: 2))
    if op != CmpMemOp:
      dest = Location(kind: Undef)              # no value: nothing consumes this node
      return
    if not (dest.kind == InReg and not dest.isTemp):
      dest = regLoc(g.md.intRetReg, ScalarSlot, isTemp = true)
    elif dest.r != g.md.intRetReg:
      g.movReg(dest.r, g.md.intRetReg)
    return
  let l0 = memRowLoc(ops[0])
  let l1 = if memLocOperands(op) > 1: memRowLoc(ops[1]) else: l0
  let slot = g.exprSlot(l0)
  var n = slot.size
  if present:
    let (ok, v) = g.tryConstFold(countArg)
    assert ok, "arkham risc: a block-memory row's constant count did not fold"
    n = int(v)
  let scalar = slot.kind in {AInt, AUInt, AFloat} and slot.size in [1, 2, 4, 8] and
               slot.size <= wordSize()
  if op != CmpMemOp: dest = Location(kind: Undef)
  if n == 0 and op != CmpMemOp: return
  case op
  of ZeroMemOp:
    let d = g.memLvalDest(l0)
    if scalar and n == slot.size:
      var lits = createTokenBuf(2, sharedPool = c.pool, sharedTags = c.tags)
      if slot.isFloat: lits.addFloatLit 0.0
      else: lits.addIntLit 0
      g.genStore(cursorAt(lits, 0), d)          # `D = 0`
    elif scalar and n < slot.size and d.kind == InReg:
      g.bridgeStep("a partial zero", bdTransient)
      let m = g.takeBridge()
      g.movImm(m, not lowMask(n))
      g.binReg(AndA64, d.r, m)
      g.dropBridge m
    else:
      g.bridgeStep("a memory zero", bdTwoInRegs)
      let p = g.takeBridge(addrSlot())
      g.memAddrInto(l0, p)
      let z = g.takeBridge(avoid = p)
      g.movImm(z, 0)
      g.emZeroBytesThroughPtr(p, z, n)
      g.dropBridge z
      g.dropBridge p
  of CopyMemOp:
    let d = g.memLvalDest(l0)
    if n == slot.size and (scalar or slot.kind == AMem):
      g.genStore(l1, d)                         # `D = S`, the assignment
    elif scalar and n < slot.size and d.kind == InReg:
      g.bridgeStep("a partial copy", bdTwoInRegs)
      let t = g.takeBridge()
      var tv = regLoc(t, ScalarSlot)
      g.emitValue(l1, tv)
      if tv.kind != InReg: g.place(tv, t)
      elif tv.r != t: g.movReg(t, tv.r)
      let m = g.takeBridge(avoid = t)
      g.movImm(m, lowMask(n))
      g.binReg(AndA64, t, m)
      g.movImm(m, not lowMask(n))
      g.binReg(AndA64, d.r, m)
      g.binReg(OrrA64, d.r, t)
      g.dropBridge m
      g.dropBridge t
    else:
      g.genAggrCopyStore(l1, d, n)              # straight-line moves
  else:
    # `cmpMemIns`: memcmp's sign, as the row's declared result type.
    let resSlot = slotOf(g.prog, instrTargetOf(g.prog, sub(c).symId).retType)
    let ta = g.takeMemTmp("a memory compare")
    let tb = g.takeMemTmp("a memory compare")
    let done = g.freshLabel()
    if scalar and n <= slot.size:
      for (t, v) in [(ta, l0), (tb, l1)]:
        if slot.isFloat:
          var fv = Location(kind: Undef, typ: slot)
          g.emitFValue(v, fv)
          g.fmovToGpr(t, fv.f, slot.size * 8)
          g.freeVal(fv)
        else:
          var tv = regLoc(t, ScalarSlot, isTemp = true)
          g.emitValue(v, tv)
          if tv.kind != InReg: g.place(tv, t)
          elif tv.r != t: g.movReg(t, tv.r)
      if g.md.arch == Arm64:
        # memory order is least significant first: byte-reverse, shift the N
        # bytes down, compare unsigned, `(a > b) - (a < b)`.
        for t in [ta, tb]:
          g.ab.tree RevA64: (g.emReg t; g.emReg t; g.ab.intLit 64)
          if n < 8: g.binImm(LsrA64, t, int64(64 - 8 * n))
        g.ab.tree CmpA64: (g.emReg ta; g.emReg tb)
        g.ab.tree CsethiA64: g.emReg ta
        g.ab.tree CsetloA64: g.emReg tb
        g.binReg(SubA64, ta, tb)
      else:
        # a byte at a time from the least significant one: the first difference
        # decides, as an unsigned byte difference.
        g.bridgeStep("a scalar compare", bdTwoInRegs)
        let ba = g.takeBridge()
        let bb = g.takeBridge(avoid = ba)
        for i in 0 ..< n:
          g.movReg(ba, ta); g.binImm(AndA64, ba, 0xFF)
          g.movReg(bb, tb); g.binImm(AndA64, bb, 0xFF)
          g.binReg(SubA64, ba, bb)
          if i < n - 1:
            g.ab.tree CmpA64: (g.emReg ba; g.ab.intLit 0)
            g.emBr(BneA64, done)
            g.binImm(LsrA64, ta, 8); g.binImm(LsrA64, tb, 8)
        g.emLab done
        g.movReg(ta, ba)
        g.dropBridge bb
        g.dropBridge ba
    else:
      # The first differing byte decides, as an unsigned byte difference.
      g.bridgeStep("a memory compare", bdTwoInRegs)
      let pa = g.takeBridge(addrSlot())
      g.memAddrInto(l0, pa)
      let pb = g.takeBridge(addrSlot(), avoid = pa)
      g.memAddrInto(l1, pb)
      if n == 0: g.movImm(ta, 0)
      for i in 0 ..< n:
        g.ab.tree MovA64: (g.emReg ta; g.emByteAtImm(pa, i))
        g.ab.tree MovA64: (g.emReg tb; g.emByteAtImm(pb, i))
        g.binReg(SubA64, ta, tb)
        if i < n - 1:
          g.ab.tree CmpA64: (g.emReg ta; g.ab.intLit 0)
          g.emBr(BneA64, done)
      g.emLab done
      g.dropBridge pb
      g.dropBridge pa
    g.freeVal(regLoc(tb, ScalarSlot, isTemp = true))
    # Retype the temp (zero code; the value is canonical at any width) to the
    # row's result type — or, for a fixed destination, to that destination's
    # type, since `movReg` spells no cast — so the consumer type-checks.
    let rs = if dest.kind notin {Undef, NeedsReg, RegOrImm} and dest.typ.size > 0: dest.typ
             else: resSlot
    g.bindTemp(ta, rs)
    let res = regLoc(ta, rs, isTemp = true)
    case dest.kind
    of Undef, NeedsReg, RegOrImm:
      dest = res
    of InReg:
      g.movReg(dest.r, ta)
      g.freeVal(res)
    else:
      g.storeScalar(dest, res)

proc takeSettledTemp(g: var CodeGen): Location =
  ## An expression temp that a later bit builtin cannot overwrite. The pools
  ## already keep the return register out, but the builtin uses the other
  ## argument registers as scratch, and Cortex-M's last-resort draw may hand
  ## those out too. Skip every register the intrinsic can touch; if none is
  ## free, spill instead of gambling on a live value.
  result = dontCare
  let maxPicks = g.md.intTempRegs.len + g.md.intCalleeSaved.len +
                 g.md.intArgRegs.len + 1
  var skipped: seq[Reg] = @[]
  var found = false
  for _ in 0 ..< maxPicks:
    result = g.takeTmp(ScalarSlot)
    if result.kind != InReg:
      found = true
      break
    if result.r != g.md.intRetReg and result.r notin g.md.intArgRegs:
      found = true
      break
    skipped.add result.r
  if not found:
    let nm = g.mintSpillName("etmp")
    g.declSpillSlot(nm, ScalarSlot, isFloat = false)
    result = namedStackLoc(nm, ScalarSlot, spillTemp = true)
  for r in skipped: g.unbindTemp(r)

proc settleResultReg(g: var CodeGen; dest: var Location; resReg: Reg) =
  ## Move a value produced in a fixed register into `dest`. An unconstrained
  ## destination gets an ordinary expression temp, not `resReg` itself: the
  ## value may have to survive the evaluation of a sibling operand. A second
  ## intrinsic there writes the same fixed register without asking who lives in
  ## it, so `add(popcount(a), popcountll(b))` used to compile to `add x0, x0`.
  ## `takeSettledTemp` also keeps the temp out of the intrinsic's scratch.
  case dest.kind
  of Undef, NeedsReg, RegOrImm:
    dest = g.takeSettledTemp()
    g.settleResultReg(dest, resReg)
  of InReg:
    if dest.isTemp and not g.rb.isBoundTemp(dest.r): g.bindTemp(dest.r, dest.typ)
    if dest.r != resReg: g.movReg(dest.r, resReg)
  of NamedStack, Mem:
    let bound = g.rb.isBoundTemp(resReg)
    if not bound: g.bindTemp(resReg, ScalarSlot)
    g.storeReg(dest, resReg)
    if not bound: g.unbindTemp(resReg)
  else: raiseAssert "arkham a64n: result-register dest " & $dest.kind

proc callsWideDivider(g: var CodeGen; n: Cursor): bool =
  ## Does evaluating `n` call the 64-bit divider? On a 32-bit target a 64-bit
  ## `div`/`mod` is a `bl`, which the IR does not show as a call; on a 64-bit
  ## one nothing is wide and the answer is always no.
  if n.kind != TagLit: return false
  if n.exprKind in {DivC, ModC} and g.isWideExpr(n): return true
  var cc = n
  cc.into:
    while cc.hasMore:
      if g.callsWideDivider(cc): return true
      skip cc
  return false

proc emitCall*(g: var CodeGen; c: Cursor; dest: var Location; hiddenPtr = false;
               tail = false) =
  ## A call: every argument expression runs, each register-passed word becomes a
  ## move into its ABI register, and the moves are performed as one parallel move
  ## (see the phases below); the result settles from x0/v0.
  ##
  ## `tail` marks a call in `(ret (call …))` position. Leng requires calls to be
  ## bound and forbids nesting them, so that shape is not an expression the
  ## backend gets to second-guess — it is the producer saying "tail-call this",
  ## and the legality question (nothing of ours may outlive the frame) was
  ## answered there. Here it means only: after the arguments are in place, undo
  ## the prologue and BRANCH. The callee then returns to our caller with our
  ## return value already in the return register, so nothing is bound afterwards
  ## and nothing follows.
  ##
  ## `(popframe)` rather than an inline teardown because arkham does not know its
  ## own frame yet: `usedCallee`/`hasStackVars` are final only after the whole
  ## body is emitted (a mid-body last-resort register pick still adds a prologue
  ## pair — in nimsem that happens in 2273 of 3906 procs). nifasm has assembled
  ## the prologue by the time it reaches the marker and can simply reverse it.
  discard hiddenPtr                            # the x8 hidden pointer is set by the caller
  g.tailCallEmitted = false                    # BEFORE the mem-intrinsic early return
                                               # below: a stale `true` from an earlier
                                               # call would make `RetS` skip the epilogue
  # Every store-forwarding mirror dies at a call, and BEFORE the marshalling: the
  # callee clobbers the volatiles a mirror lives in, and — for a value whose
  # address escaped — could write the slot itself. (Address-taken locals are never
  # mirrored, so only the clobber is load-bearing; clearing the whole map anyway
  # costs a call-free straight-line region nothing.)
  g.killAllMirrors()
  var argCurs: seq[Cursor] = @[]
  var fsym = NoSymId
  var targetCur: Cursor
  var indirect = false
  block:
    var fc = c
    fc.into:
      targetCur = fc
      indirect = isIndirectCallTarget(g.typeCtx, fc)
      if not indirect: fsym = fc.symId
      skip fc
      while fc.hasMore: (argCurs.add fc; skip fc)
  var tgt: CallTarget
  var fnptrReg = NoReg
  var fnTargetName = NoSymId
  var fnptrLoc = dontCare
  if indirect:
    let proctype = g.proctypeOfTarget(targetCur)
    var retType = proctype
    block:
      var q = proctype
      q.into:
        skip q; skip q
        retType = q
        while q.hasMore: skip q
    fnptrLoc = needsReg(ScalarSlot)
    g.emitValue(targetCur, fnptrLoc)           # fn-ptr target → a held register
    if fnptrLoc.kind != InReg:
      # `needsReg` is a REQUEST, not a guarantee: with every held register taken the
      # value core answers with a spill slot instead. `blr` needs a register, so bring
      # it back into a bridge. Reachable once a proc is under real pressure — a
      # stack-passed parameter costs a callee-saved register for the incoming-args
      # base, which is what first drove `deps.buildGraph` over the edge.
      let r = g.takeBridge()
      g.place(fnptrLoc, r)
      fnptrLoc = regLoc(r, ScalarSlot, isTemp = true)
    fnptrReg = fnptrLoc.r
    if targetCur.kind == Symbol and g.rb.boundName(fnptrReg) == targetCur.symId:
      tgt = CallTarget(asmName: targetCur.symId, retType: retType, sigType: proctype,
                       foreignResult: isCConvProctype(g.prog, proctype))
    else:
      let nm = g.rb.freshTmpName(g.prog.pool, "fntmp")
      g.ab.tree RebindA64:
        g.ab.symDef nm
        var pc = proctype
        g.genTypeBody(pc)
        g.ab.rawReg fnptrReg
      g.rb.bindScratch(fnptrReg, nm, isPtr = false)
      fnTargetName = nm
      tgt = CallTarget(asmName: nm, retType: retType, sigType: proctype,
                       foreignResult: isCConvProctype(g.prog, proctype))
  else:
    if not g.callTarget.hasKey(fsym):
      let si = g.lookupSym(fsym)
      if si.cat in {scGlobal, scTvar}:
        var d = si.decl
        var proctype: Cursor
        d.into:
          inc d; skip d
          proctype = resolveType(g.prog, d)
          while d.hasMore: skip d
        g.callTarget[fsym] = CallTarget(
          indirect: true, asmName: fsym, retType: g.indirectRetType(si.decl),
          foreignResult: isCConvProctype(g.prog, proctype))
      else:
        g.callTarget[fsym] = foreignCallTarget(g.prog, fsym)
    tgt = g.callTarget.getOrQuit(fsym)
    if tgt.memIntrin.len > 0:
      g.emitMemIntrin(argCurs, tgt.memIntrin)    # (fused arg emission inside)
      if not (dest.kind == InReg and not dest.isTemp):
        dest = regLoc(g.md.intRetReg, ScalarSlot, isTemp = true)
      elif dest.r != g.md.intRetReg:
        g.movReg(dest.r, g.md.intRetReg)
      return
    if tgt.bitBuiltin.len > 0:
      g.emitBitBuiltin(argCurs, tgt.bitBuiltin)
      g.settleResultReg(dest, g.md.intRetReg)
      return
  let hasResult = not retIsVoid(tgt.retType)
  let resSlot = if hasResult: slotOf(g.prog, tgt.retType) else: ScalarSlot
  let resultIsFloat = hasResult and resSlot.kind == AFloat
  let resultByRef = hasResult and resSlot.kind == AMem and resSlot.size > 16
  # A tail call is a DIRECTIVE, not a shape to be validated — whether anything of
  # ours may outlive the frame was decided by whoever wrote `(ret (call …))`. What
  # is checked here is only what arkham cannot MECHANICALLY do: an outgoing stack
  # argument is written at `[sp, …]` and `(popframe)` moves SP out from under it;
  # an external/syscall/indirect target does not reach the plain `b`; and a >16B
  # result travels through a hidden pointer that is not ours to forward yet.
  # Declining is silent and costs nothing — the call is emitted as an ordinary one.
  # `indirect` is the local the target resolution above set — the `CallTarget`
  # built for an indirect call does not carry the flag, so `tgt.indirect` is not
  # the thing to ask. An indirect tail call is refused because the pointer lives in
  # a register `(popframe)` may restore out from under the branch.
  # A target without `TailCall` declines unconditionally: `(tailcall)`/`(popframe)`
  # are AArch64-only tags (`A64Inst`), so the Thumb-2 selector has no spelling for either and
  # the prologue it builds is not the one `(popframe)` knows how to walk back.
  var doTail = tail and TailCall in g.md.caps and
               not indirect and not tgt.extern and not tgt.syscall and
               not tgt.indirect and not resultByRef and
               tgt.memIntrin.len == 0 and tgt.bitBuiltin.len == 0
  # AAPCS64 passes a composite LARGER than `aggrByRefThreshold` indirectly: the
  # caller allocates the copy in its OWN frame and hands the callee a pointer to
  # it. `(popframe)` gives that frame back before the branch, and the callee's
  # frame starts exactly where ours was — so it overwrites the argument it was
  # called with, through the pointer it was handed. Declining is the only
  # answer here: the copy is the ABI's, not an optimization we may skip.
  #
  # x86-64 reaches this too, and needs the same guard — `abi.planCall` is shared,
  # so `byRef` above the threshold (SysV 16, Win64 8) is arkham's rule on BOTH
  # backends and the copy lands in the caller's frame either way. The x64 twin of
  # this is the `pl.byRef` arm of the `plan.args` loop in `x64/value.nim`.
  #
  # `frameIsAddressable` does not cover it either, on either backend: it scans
  # `plan.symPos`, the DECLARED symbols, while these copies are minted by the
  # emitter as it marshals. `programs.publish` is the shape — no stack-homed
  # local of its own, a 65-byte `sink TokenBuf` argument, and so a tail call
  # that handed `[]=` a pointer into the frame it had just released.
  if doTail:
    for a in argCurs:
      let s = g.exprSlot(a)
      if s.kind == AMem and s.size > g.md.aggrByRefThreshold:
        doTail = false
        break
  # The syntactic half of the same question, and the x64 twin of it: an argument
  # that is LITERALLY the address of one of our locals. `frameIsAddressable` is
  # the sound half and gates the void statement-call rewrite in `stmt.nim`, but
  # the `(ret (call …))` encoding reaches here without it.
  if doTail and g.tailCallLeaksFrame(argCurs): doTail = false
  var heldArgs: seq[Location] = @[]

  proc settleCallResult(g: var CodeGen; dest: var Location) {.closure.} =
    if not hasResult or resultByRef: return
    if resultIsFloat:
      let rbits = if resSlot.size == 4: 32 else: 64
      if dest.kind != InFReg:
        dest = g.takeFTmp(resSlot)             # the float pool excludes v0
      if dest.kind == InFReg:
        if dest.isTemp and not g.rb.isBoundFTmp(dest.f): g.bindFTmp(dest.f, rbits)
        if dest.f != g.md.floatRetReg: g.fmovF(dest.f, g.md.floatRetReg, rbits)
      else:
        g.emFloatScalarStore(dest.name, g.md.floatRetReg, rbits)
    elif resSlot.kind == AMem or g.isWideSlot(resSlot):
      discard        # ≤16B aggregate / 64-bit scalar result: caller reads x0:x1
    else:
      case dest.kind
      of Undef, NeedsReg, RegOrImm:
        dest = regLoc(g.md.intRetReg, resSlot, isTemp = true)   # x0 itself is raw-usable
      of InReg:
        if dest.r != g.md.intRetReg:
          if dest.isTemp and not g.rb.isBoundTemp(dest.r): g.bindTemp(dest.r, resSlot)
          g.movReg(dest.r, g.md.intRetReg)
      of NamedStack, Mem:
        g.storeReg(dest, g.md.intRetReg)
      else: raiseAssert "arkham a64n: call result dest " & $dest.kind

  var callArgSlots: seq[AsmSlot] = @[]
  let declSlots = g.calleeParamSlots(fsym, tgt)
  for j, a in argCurs:
    var s = g.exprSlot(a)
    # THE ABI follows the CALLEE's declaration, not the argument expression's
    # type. They can disagree in WIDTH — Leng leaves the C truncation of
    # `exit(x + y)` (an `int64` sum into a `cint` parameter) implicit — and on
    # a target where a scalar can span two registers that disagreement is an
    # ABI mismatch, not a rounding detail: the caller would stage two words
    # where the callee declared one. Only the width is taken; the CLASS stays
    # the expression's, so an aggregate or a float argument is untouched.
    if j < declSlots.len and s.kind notin {AMem, AFloat} and
       declSlots[j].kind notin {AMem, AFloat} and declSlots[j].size != s.size:
      s.size = declSlots[j].size
      s.align = declSlots[j].align
    callArgSlots.add s
  # Apple's AArch64 ABI passes a `{.varargs.}` call's VARIADIC tail on the stack,
  # 8-byte slotted, even while x2–x7 sit idle — the one place it departs from
  # AAPCS64, and libc is compiled to that rule. `open(path, flags, 0o666)` put the
  # mode in x2, so every file arkham created got whatever the stack happened to
  # hold as its permission bits. Linux/AAPCS64 keeps filling registers, so this is
  # Darwin-only. The call goes through a declaration of its own SHAPE whose tail
  # is `(s)` parameters (`a64.variadicTarget`), so the tail is marshalled exactly
  # like any other stack argument — no count limit, floats and aggregates alike.
  # Linux/AAPCS64 passes the tail like any other argument, but the call still
  # goes through a shape declaration: the extern's own decl names its fixed
  # params only, and nifasm checks every `(arg pN)` against the signature.
  let variadicFrom = if tgt.isVarargs and g.md.arch == Arm64 and not g.a64Linux: tgt.fixedParams
                     else: -1
  if variadicFrom >= 0 or (tgt.isVarargs and g.md.arch == Arm64 and tgt.extern):
    tgt.asmName = a64.variadicTarget(g, tgt.asmName, callArgSlots, tgt.fixedParams)
  let plan = planCall(g.md, callArgSlots, retByRef = false, variadicFrom)
  if doTail:
    for pa in plan.args:
      if pa.onStack: (doTail = false; break)
  # Every 64-bit argument is produced into a stack slot BEFORE the `(prepare …)`
  # block opens. Inside it, arguments are staged straight into r0–r3, and a
  # 64-bit `div`/`mod` is a `bl` to the module's divider — which clobbers
  # exactly those registers. Producing the value first turns the marshalling
  # into loads, which clobber nothing.
  var wideArgSlots = newSeq[SymId](argCurs.len)
  for j in 0 ..< argCurs.len:
    if plan.args[j].isWideScalar or g.isWideExpr(argCurs[j]):
      wideArgSlots[j] = g.wideValueIntoTemp(argCurs[j])
  # Which registers does a LATER argument's evaluation destroy? x64's rule
  # (`laterClob`), with the 32-bit divider as the instruction that writes by
  # fiat: an argument that is not itself 64-bit can still divide in 64 bits
  # while it is computed — `use(s, LUT[i mod 10])` divides for the ADDRESS of
  # the aggregate it passes (#3351) — and that `bl` writes every register the
  # convention lets it.
  var laterClob = newSeq[set[Reg]](argCurs.len + 1)
  for j in countdown(argCurs.len - 1, 0):
    laterClob[j] = laterClob[j+1]
    if wideArgSlots[j] == NoSymId and g.callsWideDivider(argCurs[j]):
      for r in g.md.convClobbersGpr: laterClob[j].incl r
  # ── chibicc's shape, as on x86-64 (see `x64/value.nim` for the full argument).
  #
  # Phase 1 runs EVERY argument expression and reduces each register-passed word
  # to a MOVE: a source that is no longer computed (a register, a place in memory,
  # an address) and the ABI register it belongs in. Phase 2 performs the moves as
  # ONE PARALLEL MOVE. A move goes early, during phase 1, when no other argument
  # reads its register — the common case, in source order, and how a computed
  # scalar is built straight in its register. A source that sits in ANOTHER
  # argument's register (a parameter still in its incoming register, a pair home,
  # a by-reference pointer) is just a move whose read the resolver orders — or,
  # in a cycle, redirects through a copy.
  #
  # A source must SURVIVE phase 1, and a move goes early only into a register
  # no later argument destroys (`laterClob`). No RISC instruction pins an
  # argument register (`divRemReg` / `shiftCountReg` are `NoReg`); what
  # destroys one here is the 32-bit target's 64-bit divider, a `bl` through
  # r0–r3. MODEL: proofs/call_marshal.tla, `Fixed` (x64's row; on a 64-bit
  # RISC target `laterClob` is empty, which is the runner's `risc` row).
  #
  # From here to the `(call)` marker, an argument that has been loaded is LIVE in
  # its ABI register: nothing else may take it (`stagedArgs`), and on Cortex-M —
  # whose only volatiles are these four — the last-resort scratch draw would
  # otherwise be entitled to. A register is claimed BEFORE the value is built
  # into it, never after: a draw made during the evaluation would be handing
  # out the destination.
  #
  # Leng calls are FLAT — an argument is never itself a call — so this is one
  # window per call and not a stack of them.
  assert g.md.divRemReg == NoReg and g.md.shiftCountReg == NoReg,
         "arkham risc: a fixed-role argument register needs the x64 park (`takeParked`)"
  var sealedArgs: set[Reg] = {}
  var sealedFArgs: set[FReg] = {}
  var pending: seq[ArgMove] = @[]
  var claims: set[Reg] = {}
  for pl in plan.args:
    if not pl.onStack and not pl.isFloat:
      for k in 0 ..< pl.words: claims.incl g.md.gprAt(pl, k)
  var fclaims: set[FReg] = {}
  for j, pl in plan.args:
    if pl.isFloat and not pl.onStack:
      fclaims.incl g.md.floatArgRegs[pl.fpIndex]
  var reads = newSeq[set[Reg]](argCurs.len)      # claimed or later-destroyed regs
  var freads = newSeq[set[FReg]](argCurs.len)
  for j in 0 ..< argCurs.len:
    for r in claims + laterClob[0]:
      if g.exprReadsReg(argCurs[j], r): reads[j].incl r
    for f in fclaims:
      if g.exprReadsFReg(argCurs[j], f): freads[j].incl f
  proc placeNow(j: int; m: ArgMove; computes = false): bool {.closure.} =
    ## May argument `j`'s move `m` write its ABI register during phase 1? A move
    ## that `computes` its value is evaluation, not movement: the stress mode
    ## leaves it be (see `stressLateMoves`).
    if stressLateMoves and not computes: return false
    if m.fdst == NoFReg and m.dst in laterClob[j+1]: return false
    for k in 0 ..< reads.len:
      if k != j and (if m.fdst != NoFReg: m.fdst in freads[k] else: m.dst in reads[k]):
        return false
    true
  proc park(g: var CodeGen; slot: AsmSlot): Location {.closure.} =
    ## A value held until the moves: a temp outside the argument registers and
    ## whatever a later argument destroys, or a spill slot when none is free.
    ## Freed after the call.
    let r = g.pickTempReg(avoid = claims + laterClob[0])
    if r == NoReg:
      let nm = g.mintSpillName("etmp")
      g.declSpillSlot(nm, slot, isFloat = false)
      result = namedStackLoc(nm, slot, spillTemp = true)
    else:
      g.pickedRegs.incl r
      result = regLoc(r, slot, isTemp = true)
    heldArgs.add result
  proc fpark(g: var CodeGen; bytes: int): Location {.closure.} =
    ## A float park: a SIMD temp (never an argument register), or a spill slot.
    result = g.takeFTmp(AsmSlot(cls: AFloat, size: bytes, align: bytes))
    heldArgs.add result
    if result.kind == InFReg: g.bindFTmp(result.f, bytes * 8)
  g.stagedArgs = {}
  g.ab.tree PrepareA64:
    g.ab.sym tgt.asmName
    proc bindArg(g: var CodeGen; dst: Reg; j, word: int) {.closure.} =
      g.ab.tree MovA64:
        g.ab.tree ArgX:
          g.ab.sym g.paramName(j)
          if word >= 0: g.ab.intLit word.int64
        g.emReg dst
      # A loaded argument is referenced RAW, so nothing in `rb` says it is live —
      # and a LATER argument still runs: a stack-passed scalar evaluates through
      # `needsReg`, whose temp draw would hand this register straight back out
      # (`deps.buildGraph`: `ldrb w5, …; str x5, [sp]` over the payload word of
      # `commandLineArgs` already in x5). `stagedArgs` alone does not stop it —
      # only the Cortex-M last-resort draw reads it. The x64 twin seals the same way.
      g.rb.sealAccum dst; sealedArgs.incl dst
    proc loadWord(g: var CodeGen; dst, p: Reg; idx, aggrSize: int) =
      let w = wordSize()
      if aggrSize - idx * w < w: g.loadAggrTail(dst, p, aggrSize, idx * w)
      else:
        g.ab.tree MovA64: (g.emReg dst; g.emWordThroughPtr(p, idx))
    proc loadAddr(g: var CodeGen; m: ArgMove; b: Reg) =
      ## `b` ← the address a `msSlotPtrWord` / `msHomeWord` / `msGlobalWord` reads through.
      case m.kind
      of msSlotPtrWord: g.place(m.loc, b)
      of msHomeWord:
        g.ab.tree LeaA64: (g.emReg b; g.ab.sym m.name)
      else:
        if m.isTvar: g.genTlvAddr(m.name, b) else: g.emGlobalAddr(b, m.name)
    proc load(g: var CodeGen; m: ArgMove; dst: Reg) =
      ## `dst` ← the move's source.
      g.withBridges(bdTwoInRegs, "a call-argument move"):
        case m.kind
        of msLeaf:
          var aD = regLoc(dst, ScalarSlot)
          g.emitValue(m.cur, aD)
          assert aD.kind == InReg and aD.r == dst,
                 "arkham risc: a leaf argument was loaded outside its ABI register"
          g.unbindTemp(dst)                    # referenced RAW from here on
        of msReg: g.movReg(dst, m.r)
        of msLoc: g.place(m.loc, dst)
        of msPtrWord: g.loadWord(dst, m.r, m.idx, m.bytes)
        of msHomeWord:
          if m.bytes - m.idx * wordSize() >= wordSize():
            # A whole word needs no address: nifasm folds the offset into the
            # slot's own frame displacement.
            g.ab.tree MovA64: (g.emReg dst; g.emWordAtSlot(m.name, m.idx * wordSize()))
          else:                                # a short tail reads exact bytes
            let b = g.takeBridge()
            g.loadAddr(m, b)
            g.loadWord(dst, b, m.idx, m.bytes)
            g.dropBridge b
        of msSlotPtrWord, msGlobalWord:
          let b = g.takeBridge()
          g.loadAddr(m, b)
          g.loadWord(dst, b, m.idx, m.bytes)
          g.dropBridge b
        of msHomeAddr:
          g.ab.tree LeaA64: (g.emReg dst; g.ab.sym m.name)
        of msGlobalAddr: g.emGlobalAddr(dst, m.name)
        of msTvarAddr: g.genTlvAddr(m.name, dst)
        of msWideTrunc: g.wideArgTruncated(m.name, dst)
        of msWideWord: g.wideLoad(dst, slotWide(m.name), m.idx)
    proc emitMove(g: var CodeGen; m: ArgMove) {.closure.} =
      if m.fdst != NoFReg:
        let bits = m.bytes * 8
        g.rb.sealF m.fdst; sealedFArgs.incl m.fdst
        case m.kind
        of msLeaf:
          var fD = fregLoc(m.fdst, AsmSlot(cls: AFloat, size: m.bytes, align: m.bytes))
          g.emitFValue(m.cur, fD)
          assert fD.kind == InFReg and fD.f == m.fdst,
                 "arkham risc: a float argument was loaded outside its ABI register"
        of msReg: g.fmovF(m.fdst, m.f, bits)
        of msLoc: g.emFloatScalarLoad(m.fdst, m.loc.name, bits)
        else: raiseAssert "arkham risc: a float argument move from " & $m.kind
        g.ab.tree FmovA64:
          g.ab.tree ArgX: g.ab.sym g.paramName(m.nameIdx)
          g.emFReg(m.fdst, bits)
        return
      if not (m.kind == msReg and m.r == m.dst):
        g.releaseArgDest(m.dst, m.valueSym)
      g.stagedArgs.incl m.dst                  # claimed before the value is built
      g.load(m, m.dst)
      g.bindArg(m.dst, m.nameIdx, m.word)
    proc sameAddr(a, b: ArgMove): bool =
      ## Two moves reading their words through the same address.
      a.kind == b.kind and a.kind in {msSlotPtrWord, msGlobalWord} and
        a.nameIdx == b.nameIdx and a.name == b.name and a.isTvar == b.isTvar and
        (a.kind != msSlotPtrWord or a.loc.name == b.loc.name)
    proc emitAddrGroup(g: var CodeGen; grp: seq[ArgMove]) =
      ## The words of one argument behind one address: the address is loaded once.
      for m in grp:
        g.releaseArgDest(m.dst, NoSymId)
        g.stagedArgs.incl m.dst
      g.withBridges(bdTwoInRegs, "an aggregate argument's words"):
        let b = g.takeBridge()
        g.loadAddr(grp[0], b)
        for m in grp: g.loadWord(m.dst, b, m.idx, m.bytes)
        g.dropBridge b
      for m in grp: g.bindArg(m.dst, m.nameIdx, m.word)
    proc evalInto(g: var CodeGen; m: var ArgMove; p: Location) =
      ## A leaf/computed move's expression, evaluated into `p` now; the move
      ## then only moves from there.
      var aD = p
      if m.fdst != NoFReg: g.emitFValue(m.cur, aD) else: g.emitValue(m.cur, aD)
      m.valueSym = NoSymId
      m.reads = {}; m.freads = {}
      case aD.kind
      of InReg: (m.kind = msReg; m.r = aD.r; m.reads = {aD.r})
      of InFReg: (m.kind = msReg; m.f = aD.f; m.freads = {aD.f})
      else: (m.kind = msLoc; m.loc = aD)
    proc redirect(g: var CodeGen; ms: var seq[ArgMove]; d: Reg) =
      ## Every move in `ms` that reads register `d` reads a copy made NOW instead:
      ## how a cycle of the parallel move is broken.
      var copy = noLoc
      for m in ms.mitems:
        if d notin m.reads: continue
        if m.kind == msLeaf:
          g.evalInto(m, g.park(ScalarSlot))    # an expression is evaluated, not copied
          continue
        assert m.kind in {msReg, msPtrWord} and m.r == d,
               "arkham risc: a call-argument move reads a register it does not name"
        if copy.kind == NoLoc:
          copy = g.park(if m.kind == msPtrWord: addrSlot() else: ScalarSlot)
          if copy.kind == InReg:
            g.bindTemp(copy.r, copy.typ)
            g.movReg(copy.r, d)
          else: g.storeReg(copy, d)
        if copy.kind == InReg:
          m.r = copy.r; m.reads = {copy.r}
        else:
          m.kind = (if m.kind == msReg: msLoc else: msSlotPtrWord)
          m.loc = copy; m.reads = {}
    proc deferMoves(g: var CodeGen; j: int; ms: var seq[ArgMove]) {.closure.} =
      ## Argument `j`'s moves wait for phase 2; a source a later argument
      ## destroys is copied out of its way first.
      for r in laterClob[j+1]: g.redirect(ms, r)
      for m in ms: pending.add m
    proc fredirect(g: var CodeGen; ms: var seq[ArgMove]; d: FReg) =
      ## `redirect` for a float register. A float park is never an argument
      ## register — the float temp pools exclude them on every target.
      var copy = noLoc
      for m in ms.mitems:
        if d notin m.freads: continue
        if m.kind == msLeaf:
          g.evalInto(m, g.fpark(m.bytes))
          continue
        assert m.kind == msReg and m.f == d,
               "arkham risc: a float argument move reads a register it does not name"
        if copy.kind == NoLoc:
          copy = g.fpark(m.bytes)
          if copy.kind == InFReg: g.fmovF(copy.f, d, m.bytes * 8)
          else: g.emFloatScalarStore(copy.name, d, m.bytes * 8)
        if copy.kind == InFReg: (m.f = copy.f; m.freads = {copy.f})
        else: (m.kind = msLoc; m.loc = copy; m.freads = {})
    proc scalarArg(g: var CodeGen; j: int; m: var ArgMove) {.closure.} =
      ## A scalar argument's one move, integer or float: early when it may be;
      ## else a computed value is evaluated into a park, and a leaf stays where
      ## it lives.
      let leaf = isLeafArg(m.cur)
      if leaf and leafCore(m.cur).kind == Symbol: m.valueSym = leafCore(m.cur).symId
      if placeNow(j, m, computes = not leaf):  # its own expression may read `dst`
        g.emitMove(m)                          # computed straight into its register
      else:
        if not leaf:
          g.evalInto(m, (if m.fdst != NoFReg: g.fpark(m.bytes) else: g.park(ScalarSlot)))
        var ms = @[m]
        g.deferMoves(j, ms)
    proc resolve(g: var CodeGen; ms: seq[ArgMove]) =
      ## Perform `ms` as one parallel move: a move goes once no other remaining
      ## move reads its destination. When none can go, every remaining
      ## destination is read by another move — a cycle — and redirecting one
      ## destination's readers to a copy breaks it.
      var ms = ms
      proc eligible(ms: seq[ArgMove]; i: int): bool =
        for k in 0 ..< ms.len:
          if k != i and (if ms[i].fdst != NoFReg: ms[i].fdst in ms[k].freads
                         else: ms[i].dst in ms[k].reads):
            return false
        true
      while ms.len > 0:
        var pick = -1
        for i in 0 ..< ms.len:
          if eligible(ms, i):
            pick = i
            break
        if pick >= 0 and ms[pick].kind in {msSlotPtrWord, msGlobalWord}:
          # Every eligible word behind the same address goes with it.
          let m0 = ms[pick]
          var grp: seq[ArgMove] = @[]
          for i in countdown(ms.len - 1, 0):
            if sameAddr(ms[i], m0) and eligible(ms, i):
              grp.insert([ms[i]], 0)
              ms.delete i
          g.emitAddrGroup(grp)
        elif pick >= 0:
          g.emitMove(ms[pick])
          ms.delete pick
        elif ms[0].fdst != NoFReg:
          let fd = ms[0].fdst
          g.fredirect(ms, fd)
        else:
          let d = ms[0].dst
          g.redirect(ms, d)
    # ── phase 1: every argument expression runs ──────────────────────────────
    for j in 0 ..< argCurs.len:
      let a = argCurs[j]
      let pl = plan.args[j]
      let aSym = if a.kind == Symbol: a.symId else: NoSymId
      if pl.onStack:
        # The outgoing area lives at the bottom of the fixed frame (nifasm folds
        # the largest one into `(ssize)`), so a call with a stack argument needs
        # the frame `sub` even in a proc without a stack variable of its own.
        # Without it `(mem (sp) (arg …))` is the prologue's register-save pair:
        # `fcntl(fd, F_SETFL, flags)` (variadic on Darwin, so `flags` goes on
        # the stack) wrote `flags` over the caller's saved x20.
        g.plan.hasStackVars = true
        # The outgoing slot IS the park: stored now, from wherever the value is.
        if g.exprSlot(a).kind == AMem:
          g.marshalStackAggrArg(a, g.paramName(j))
        elif pl.isFloat:
          # A float past the SIMD argument registers: into a float temp (or its
          # spill slot, pool dry) and `fstr`d to its outgoing slot. The width is the
          # argument's own, for the reason the register arm below gives.
          let fSlot = g.exprSlot(a)
          let bytes = if fSlot.kind == AFloat: fSlot.size else: defaultFloatSlot().size
          let bits = bytes * 8
          let p = g.takeFTmp(AsmSlot(cls: AFloat, size: bytes, align: bytes))
          if p.kind == InFReg: g.bindFTmp(p.f, bits)
          var fD = p
          g.emitFValue(a, fD)
          var src = NoFReg
          if fD.kind == InFReg: src = fD.f
          else:
            src = g.takeFBridge(bits)
            g.emFloatScalarLoad(src, fD.name, bits)
          g.ab.tree FstrA64:
            g.ab.tree MemX:
              g.emReg SP
              g.ab.tree ArgX: g.ab.sym g.paramName(j)
            g.emFReg(src, bits)
          if fD.kind != InFReg: g.dropFBridge(src)
          g.freeVal(fD)
        elif pl.isWideScalar or g.isWideExpr(a):
          g.wideArgToStack(wideArgSlots[j], g.paramName(j))
        else:
          var aD = needsReg(g.valueSlot(a))
          g.emitValue(a, aD)
          var srcReg: Reg
          var srcBridge = NoReg
          if aD.kind == InReg: srcReg = aD.r
          else:
            srcBridge = g.takeBridge(aD.typ)
            g.place(aD, srcBridge)
            srcReg = srcBridge
          g.ab.tree MovA64:
            g.ab.tree MemX:
              g.emReg SP
              g.ab.tree ArgX: g.ab.sym g.paramName(j)
            g.emReg srcReg
          if srcBridge != NoReg: g.dropBridge srcBridge
          g.freeVal(aD)
      elif pl.isAgg:
        let tcur = g.getType(a)
        if tcur.kind != Symbol:
          raiseAssert "arkham a64: aggregate call-arg of non-nominal type"
        let tn = tcur.symId
        let byteSize = aggrByteSize(g.prog, tn)
        var now = true
        var ms: seq[ArgMove] = @[]
        for k in 0 ..< pl.words:
          ms.add ArgMove(dst: g.md.gprAt(pl, k), fdst: NoFReg, f: NoFReg, nameIdx: j,
                         word: (if pl.byRef: -1 else: k), idx: k, bytes: byteSize, r: NoReg)
          if not placeNow(j, ms[^1]): now = false
        template fromPtr(p: Location) =
          ## Every word through the pointer at `p` (a register or a slot).
          for m in ms.mitems:
            if pl.byRef:
              if p.kind == InReg: (m.kind = msReg; m.r = p.r; m.reads = {p.r})
              else: (m.kind = msLoc; m.loc = p)
            elif p.kind == InReg: (m.kind = msPtrWord; m.r = p.r; m.reads = {p.r})
            else: (m.kind = msSlotPtrWord; m.loc = p)
        if a.kind == TagLit and a.exprKind in {DotC, DerefC, AtC, PatC}:
          # The address is the computed part: into a park, words read through it.
          g.emitLvalue(a)
          let p = g.park(addrSlot())
          if p.kind == InReg:
            g.aggrAddrInto(a, p.r, addrSlot(), doBind = true)
          else:
            let b = g.takeBridge(addrSlot())
            g.aggrAddrInto(a, b, addrSlot(), doBind = false)
            g.storeReg(p, b)
            g.dropBridge b
          g.freeLvalTemps(a)
          fromPtr(p)
        elif a.kind == Symbol and g.lookupSym(aSym).cat in {scGlobal, scTvar}:
          let isTvar = g.lookupSym(aSym).cat == scTvar
          for m in ms.mitems:
            m.name = aSym; m.isTvar = isTvar
            m.kind =
              if not pl.byRef: msGlobalWord
              elif isTvar: msTvarAddr
              else: msGlobalAddr
        else:
          # In memory already, or BUILT into memory here (a constructor into its
          # synthetic slot) — which is what phase 1 exists for.
          var home = aSym
          if a.kind != Symbol:
            home = g.lengSym(synth("aggtmp") & $g.posOf(a) & ".0")
            g.emTypedStackVar(home, tcur)
            g.varType[home] = tn
            g.genStore(a, namedStackLoc(home, callArgSlots[j]))
          let hh = g.plan.homeOfSym(home)
          case hh.kind
          of InReg: fromPtr(regLoc(hh.r, addrSlot()))
          of StackPtr: fromPtr(namedStackLoc(hh.ptrName, addrSlot()))
          of InRegPair:
            assert not pl.byRef, "arkham risc: a pair-homed aggregate passed by reference"
            for m in ms.mitems:
              m.kind = msReg; m.r = pairWord(hh, m.idx); m.reads = {m.r}
          else:
            for m in ms.mitems:
              m.name = home
              m.kind = (if pl.byRef: msHomeAddr else: msHomeWord)
        if now: g.resolve(ms)
        else: g.deferMoves(j, ms)
      elif pl.isFloat:
        # The width is the argument's OWN: `emitFValue` picks a LITERAL's bit
        # pattern from the destination slot, and a `float32` literal materialized
        # as the double pattern has a zero low half (the half `fmov s, s` reads).
        let fSlot = g.exprSlot(a)
        var m = ArgMove(fdst: g.md.floatArgRegs[pl.fpIndex], f: NoFReg, dst: NoReg, r: NoReg,
                        nameIdx: j, word: -1, kind: msLeaf, cur: a, freads: freads[j],
                        bytes: (if fSlot.kind == AFloat: fSlot.size
                                else: defaultFloatSlot().size))
        g.scalarArg(j, m)
      elif g.isWideExpr(a) or pl.isWideScalar:
        # The value sits in `wideArgSlots[j]` already: one truncated word, or the
        # two words of a 64-bit scalar.
        var ms: seq[ArgMove] = @[]
        var now = true
        for k in 0 ..< (if pl.isWideScalar: pl.words else: 1):
          ms.add ArgMove(dst: g.md.gprAt(pl, k), fdst: NoFReg, f: NoFReg, nameIdx: j, idx: k,
                         r: NoReg, name: wideArgSlots[j],
                         word: (if pl.isWideScalar: k else: -1),
                         kind: (if pl.isWideScalar: msWideWord else: msWideTrunc))
          if not placeNow(j, ms[^1]): now = false
        if now: g.resolve(ms)
        else: g.deferMoves(j, ms)
      else:
        var m = ArgMove(fdst: NoFReg, f: NoFReg, dst: g.md.gprAt(pl), nameIdx: j, word: -1,
                        kind: msLeaf, cur: a, r: NoReg, reads: reads[j])
        g.scalarArg(j, m)
    # ── phase 2: one parallel move ───────────────────────────────────────────
    g.resolve(pending)
    # Every argument is in place; the call itself clobbers all four, so from the
    # marker on nobody's claim survives.
    g.stagedArgs = {}
    if tgt.syscall and Freestanding notin g.md.caps:
      g.ab.tree SvcA64: g.ab.intLit 0
    elif tgt.extern:
      checkImportLib(tgt)                    # only a CALL needs a library to bind it
      g.ab.keyword ExtcallA64                # a dynamic import: through its stub
    elif doTail:
      # The arguments are in their ABI registers; from here nothing of ours is
      # live, so undo the prologue and branch. `(popframe)` is inside the
      # prepare block on purpose: it must follow the last `(arg …)` store and
      # precede the branch, and it touches only SP and callee-saved registers —
      # never x0–x7, where the arguments now sit.
      g.ab.keyword PopframeA64
      g.ab.keyword TailcallA64
      g.tailCallEmitted = true
    else:
      # On Cortex-M a "syscall" is an ordinary `bl` to the semihosting shim
      # `emitSemihostRuntime` emitted under the same name — there is no trap
      # instruction to reach an OS with, because there is no OS.
      g.ab.keyword CallA64
    if not doTail and hasResult and not resultByRef and
       resSlot.kind != AMem and not g.isWideSlot(resSlot):
      # The binding-establishing move; a float result is announced into its
      # v-register the same way (nifasm elides both same-register moves).
      if resultIsFloat:
        g.ab.tree FmovA64:
          g.emFReg(g.md.floatRetReg, (if resSlot.size == 4: 32 else: 64))
          g.ab.tree ResX: g.ab.sym g.lengSym(synth("ret.0"))
      else:
        g.ab.tree MovA64:
          g.emReg g.md.intRetReg
          g.ab.tree ResX: g.ab.sym g.lengSym(synth("ret.0"))
        # A sub-register integer lives EXTENDED in its register (`sameRegRepr`);
        # foreign code owes only the low bits (AAPCS64 leaves the rest
        # unspecified: `mov w0, #-5` returns 0x00000000FFFFFFFB). The x64 twin
        # of this is in `x64/value.emitCall`.
        if (tgt.extern or tgt.foreignResult) and resSlot.kind in {AInt, AUInt, ABool} and
            resSlot.size * 8 < wordBits():
          g.extendTo(g.md.intRetReg, resSlot.size * 8, signed = resSlot.kind == AInt)
  g.rb.unsealAccums(sealedArgs)
  for f in sealedFArgs: g.rb.unsealF f
  if fnTargetName != NoSymId:
    g.ab.tree KillA64: g.ab.sym fnTargetName
    discard g.rb.takeBinding(fnptrReg)
  g.freeVal(fnptrLoc)
  for h in heldArgs: g.freeVal(h)
  if not doTail: g.settleCallResult(dest)

when declared(FldrqOp):
  # STAGED, INERT until the shared `lib/intrinsics` table carries the AdvSIMD rows.
  # `instrTargetOf` resolves an `(instr …)` through `intrinsicOpByName`, so without
  # those rows a `{.instruction: "fldrq".}` declaration cannot even be spelled and
  # nothing below is reachable. Compiling it anyway is what broke the build: this
  # repo must build against the intrinsic table as it stands today. The guard flips
  # the whole path on by itself the moment the rows land — no edit here.
  const FloatVecOps = {FldrqOp, FstrqOp, VfaddOp, VfsubOp, VfmulOp, VfmlaOp,
                       VdupOp, VaddvOp}
  # The integer-sum rows are newer than the float rows, so they are staged the
  # same way: inert until the shared table carries them.
  const IntSumOps: set[IntrinsicOp] =
    when declared(VpairOp): {VpairOp, VpadalOp, Vaddv32Op, VzeroOp}
    else: {}
  const Sum64Ops: set[IntrinsicOp] =
    when declared(Vadd64Op): {Vadd64Op, Vhadd64Op, VdupiOp}
    else: {}
  const VecOps = FloatVecOps + IntSumOps + Sum64Ops

  template Vec128Slot(): AsmSlot = AsmSlot(cls: AFloat, size: 16, align: 16)

  proc vecHomeF(g: var CodeGen; a: Cursor): FReg =
    ## A 128-bit vector operand: the vectorizer spells every one as a plain local,
    ## and a local of type `(f 128)` lives in a SIMD register or fails loudly at
    ## its declaration (`genVarDecl`), so the home lookup here cannot miss.
    if a.kind != Symbol:
      lengError a, "a 128-bit vector operand must be a plain local"
    let home = g.plan.locationOfSym(a.symId, cursorToPosition(g.buf[], a))
    if home.kind != InFReg:
      lengError a, "128-bit vector local `" & g.spelling(a.symId) &
                "` has no SIMD register home"
    result = home.f

  proc vecLaneBits(g: var CodeGen; a: Cursor): int =
    ## The trailing lane-width knob: an int LITERAL, read here and folded into the
    ## emitted instruction — never evaluated into a register (see `ptLaneBits`).
    if a.kind != IntLit or int(intVal(a)) notin [32, 64]:
      lengError a, "a vector op's lane-bits operand must be the literal 32 or 64"
    result = int(intVal(a))

  proc vecByteOff(g: var CodeGen; a: Cursor): int =
    ## A vector load/store's byte-offset operand: an int literal, multiple of 16.
    if a.kind != IntLit or (int(intVal(a)) and 15) != 0 or intVal(a) < 0:
      lengError a, "a vector load/store offset must be a non-negative literal multiple of 16"
    result = int(intVal(a))

  proc emitVecInstr(g: var CodeGen; c: Cursor; op: IntrinsicOp;
                    argCurs: seq[Cursor]; dest: var Location) =
    ## The AdvSIMD rows. Vector VALUES are `(f 128)` locals homed in SIMD
    ## registers; the ops read those homes directly and write the destination
    ## register in place — there is no 128-bit register-register move anywhere,
    ## by construction (`vfmla`'s tie is asserted, not repaired with a copy).
    ##
    ## The nifasm tags carry an explicit trailing lane-bits literal because a
    ## 128-bit binding names the register without naming a lane width.
    case op
    of FstrqOp:
      # (instr fstrq p off v) — statement position, no result.
      let off = g.vecByteOff(argCurs[1])
      let vf = g.vecHomeF(argCurs[2])
      var pd = g.takeInstrReg(g.exprSlot(argCurs[0]), false)
      g.emitValue(argCurs[0], pd)
      g.ab.tree FstrqA64:
        g.ab.tree MemX:
          g.emReg pd.r
          if off != 0: g.ab.intLit off
        g.emFReg(vf, 64)
      g.freeVal(pd)
    of FldrqOp:
      let off = g.vecByteOff(argCurs[1])
      var pd = g.takeInstrReg(g.exprSlot(argCurs[0]), false)
      g.emitValue(argCurs[0], pd)
      if dest.kind != InFReg:
        dest = g.takeFTmp(Vec128Slot)
        if dest.kind == NamedStack:
          lengError c, "out of SIMD registers for a 128-bit vector value"
      if dest.isTemp and not g.rb.isBoundFTmp(dest.f): g.bindFTmp(dest.f, 128)
      g.ab.tree FldrqA64:
        g.emFReg(dest.f, 64)
        g.ab.tree MemX:
          g.emReg pd.r
          if off != 0: g.ab.intLit off
      g.freeVal(pd)
    of VdupOp:
      let bits = g.vecLaneBits(argCurs[1])
      var fv = dontCare
      g.emitFValue(argCurs[0], fv)
      if dest.kind != InFReg:
        dest = g.takeFTmp(Vec128Slot)
        if dest.kind == NamedStack:
          lengError c, "out of SIMD registers for a 128-bit vector value"
      if dest.isTemp and not g.rb.isBoundFTmp(dest.f): g.bindFTmp(dest.f, 128)
      var srcF = NoFReg
      var viaBridge = false
      if fv.kind == InFReg:
        srcF = fv.f
      else:                                        # an eftmp spill (float pool dry)
        srcF = g.takeFBridge(bits)
        g.placeF(fv, srcF, bits)
        viaBridge = true
      g.ab.tree VdupA64:
        g.emFReg(dest.f, 64)
        g.emFReg(srcF, bits)
        g.ab.intLit bits
      if viaBridge: g.dropFBridge(srcF)
      elif fv.kind == InFReg and fv.isTemp and fv.f != dest.f: g.unbindFTmp(fv.f)
    of VaddvOp:
      # scalar = horizontal add of every lane — the reduction epilogue. The
      # result is an ORDINARY scalar float (an `(f W)` value in the float pool),
      # so it composes with the surrounding scalar expression tree.
      let bits = g.vecLaneBits(argCurs[1])
      let srcF = g.vecHomeF(argCurs[0])
      if dest.kind != InFReg:
        dest = g.takeFTmp(AsmSlot(cls: AFloat, size: bits div 8, align: bits div 8))
        if dest.kind == NamedStack:
          lengError c, "out of SIMD registers for a vaddv result"
      if dest.isTemp and not g.rb.isBoundFTmp(dest.f): g.bindFTmp(dest.f, bits)
      g.ab.tree VaddvA64:
        g.emFReg(dest.f, bits)
        g.emFReg(srcF, 64)
        g.ab.intLit bits
    of VfmlaOp:
      # dest = acc + a*b, fused, accumulating IN PLACE (tie = 0): the vectorizer
      # spells every use as `acc = vfmla(acc, a, b, bits)`, so the destination IS
      # the accumulator's home and the machine op needs no 128-bit copy.
      let bits = g.vecLaneBits(argCurs[3])
      let accF = g.vecHomeF(argCurs[0])
      if dest.kind != InFReg or dest.f != accF:
        lengError c, "vfmla accumulates in place: spell it `acc = vfmla(acc, a, b, bits)`"
      g.ab.tree VfmlaA64:
        g.emFReg(accF, 64)
        g.emFReg(g.vecHomeF(argCurs[1]), 64)
        g.emFReg(g.vecHomeF(argCurs[2]), 64)
        g.ab.intLit bits
    of VfaddOp, VfsubOp, VfmulOp:
      let bits = g.vecLaneBits(argCurs[2])
      let aF = g.vecHomeF(argCurs[0])
      let bF = g.vecHomeF(argCurs[1])
      if dest.kind != InFReg:
        dest = g.takeFTmp(Vec128Slot)
        if dest.kind == NamedStack:
          lengError c, "out of SIMD registers for a 128-bit vector value"
      if dest.isTemp and not g.rb.isBoundFTmp(dest.f): g.bindFTmp(dest.f, 128)
      let tag = case op
                of VfaddOp: VfaddA64
                of VfsubOp: VfsubA64
                else: VfmulA64
      g.ab.tree tag:
        g.emFReg(dest.f, 64)
        g.emFReg(aF, 64)
        g.emFReg(bF, 64)
        g.ab.intLit bits
    else:
      when declared(VpairOp):
        case op
        of VzeroOp:
          # all-zero lanes: `(veor D D D)` is the zeroing idiom nifasm already has,
          # so this needs no tag of its own
          if dest.kind != InFReg:
            dest = g.takeFTmp(Vec128Slot)
            if dest.kind == NamedStack:
              lengError c, "out of SIMD registers for a 128-bit vector value"
          if dest.isTemp and not g.rb.isBoundFTmp(dest.f): g.bindFTmp(dest.f, 128)
          g.ab.tree VeorA64:
            g.emFReg(dest.f, 64)
            g.emFReg(dest.f, 64)
            g.emFReg(dest.f, 64)
        of VpairOp:
          # pairwise u8 -> u16 widening add
          let aF = g.vecHomeF(argCurs[0])
          if dest.kind != InFReg:
            dest = g.takeFTmp(Vec128Slot)
            if dest.kind == NamedStack:
              lengError c, "out of SIMD registers for a 128-bit vector value"
          if dest.isTemp and not g.rb.isBoundFTmp(dest.f): g.bindFTmp(dest.f, 128)
          g.ab.tree Vpair8A64:
            g.emFReg(dest.f, 64)
            g.emFReg(aF, 64)
        of VpadalOp:
          # u16 pairs accumulate into the u32 lanes of `acc`, in place (tie 0)
          let accF = g.vecHomeF(argCurs[0])
          if dest.kind != InFReg or dest.f != accF:
            lengError c, "vpadal16 accumulates in place: spell it `acc = vpadal16(acc, x)`"
          let bF = g.vecHomeF(argCurs[1])
          g.ab.tree Vpadal16A64:
            g.emFReg(accF, 64)
            g.emFReg(bF, 64)
        of Vaddv32Op:
          # ADDV writes an S register, so the u32 result reaches the GPR through
          # `fmov`; the vector source is left untouched
          let srcF = g.vecHomeF(argCurs[0])
          if dest.kind != InReg:
            dest = g.takeInstrReg(g.exprSlot(c), false)
          if dest.isTemp and not g.rb.isBoundTemp(dest.r): g.bindTemp(dest.r, dest.typ)
          var tmp = g.takeFTmp(AsmSlot(cls: AFloat, size: 4, align: 4))
          if tmp.kind != InFReg:
            lengError c, "out of SIMD registers for a vaddv32 result"
          if tmp.isTemp and not g.rb.isBoundFTmp(tmp.f): g.bindFTmp(tmp.f, 32)
          g.ab.tree Vaddv32A64:
            g.emFReg(tmp.f, 32)
            g.emFReg(srcF, 64)
          g.ab.tree FmovA64:
            g.emReg(dest.r)
            g.emFReg(tmp.f, 32)
          g.freeVal(tmp)
        else:
          when declared(Vadd64Op):
            case op
              of Vadd64Op:
                # 64-bit integer lane add
                let aF = g.vecHomeF(argCurs[0])
                let bF = g.vecHomeF(argCurs[1])
                if dest.kind != InFReg:
                  dest = g.takeFTmp(Vec128Slot)
                  if dest.kind == NamedStack:
                    lengError c, "out of SIMD registers for a 128-bit vector value"
                if dest.isTemp and not g.rb.isBoundFTmp(dest.f): g.bindFTmp(dest.f, 128)
                g.ab.tree Vadd64A64:
                  g.emFReg(dest.f, 64)
                  g.emFReg(aF, 64)
                  g.emFReg(bF, 64)
              of VdupiOp:
                # broadcast a GPR scalar to every 64-bit lane
                var src = g.takeInstrReg(g.exprSlot(argCurs[0]), false)
                g.emitValue(argCurs[0], src)
                if dest.kind != InFReg:
                  dest = g.takeFTmp(Vec128Slot)
                  if dest.kind == NamedStack:
                    lengError c, "out of SIMD registers for a 128-bit vector value"
                if dest.isTemp and not g.rb.isBoundFTmp(dest.f): g.bindFTmp(dest.f, 128)
                g.ab.tree VdupiA64:
                  g.emFReg(dest.f, 64)
                  g.emReg src.r
                g.freeVal(src)
              of Vhadd64Op:
                # horizontal 64-bit add, folded out of the vector into a GPR
                let srcF = g.vecHomeF(argCurs[0])
                if dest.kind != InReg:
                  dest = g.takeInstrReg(g.exprSlot(c), false)
                if dest.isTemp and not g.rb.isBoundTemp(dest.r): g.bindTemp(dest.r, dest.typ)
                var tmp = g.takeFTmp(AsmSlot(cls: AFloat, size: 8, align: 8))
                if tmp.kind != InFReg:
                  lengError c, "out of SIMD registers for a vhadd64 result"
                if tmp.isTemp and not g.rb.isBoundFTmp(tmp.f): g.bindFTmp(tmp.f, 64)
                g.ab.tree Vhadd64A64:
                  g.emFReg(tmp.f, 64)
                  g.emFReg(srcF, 64)
                g.ab.tree FmovA64:
                  g.emReg(dest.r)
                  g.emFReg(tmp.f, 64)
                g.freeVal(tmp)

              else:
                raiseAssert "arkham a64n: not a vector op: " & IntrinsicNames[op]
          else:
            raiseAssert "arkham a64n: not a vector op: " & IntrinsicNames[op]
      else:
        raiseAssert "arkham a64n: not a vector op: " & IntrinsicNames[op]

proc emitFloatInstr(g: var CodeGen; c: Cursor; op: IntrinsicOp; dest: var Location) =
  ## A float-valued `(instr SYM x)`: an FP-to-FP row (`fsqrt d, d`, `frintm d, d`).
  ## No call point, no fixed register, no flags — the twin of the `NegC` arm.
  var arg = c
  inc arg                                        # past the tag
  skip arg                                       # past the callee
  if dest.kind != InFReg:
    dest = g.takeFTmp(if dest.typ.kind == AFloat: dest.typ else: g.exprSlot(c))
    if dest.kind == NamedStack:
      g.produceIntoFMem(c, dest); return
  let bits = if dest.typ.size == 4: 32 else: 64
  var iv = dest                                    # dest-thread into the operand
  g.emitFValue(arg, iv)
  if dest.isTemp and not g.rb.isBoundFTmp(dest.f): g.bindFTmp(dest.f, bits)
  g.ensureFAccum(dest.f, iv, bits)
  let tag = case op
    of FloorOp: FrintmA64
    of CeilOp: FrintpA64
    of TruncOp: FrintzA64
    of RoundOp: FrintaA64
    else: FsqrtA64
  g.ab.tree tag: (g.emFReg(dest.f, bits); g.emFReg(dest.f, bits))

proc emitWidePopcount(g: var CodeGen; c: Cursor; arg: Cursor;
                      dest: var Location) =
  ## `Popcount` of a 64-bit operand on a 32-bit target. The value is two words
  ## in memory, so the wide lowering's own scratch pool supplies the high word
  ## and the SWAR scratch; the result is still one `int32` in a register.
  case dest.kind
  of NeedsReg, RegOrImm: dest = g.takeInstrReg(dest.typ, false)
  of Undef: dest = g.takeInstrReg(ScalarSlot, false)
  of InReg: discard
  else:
    lengError c, "`Popcount` cannot produce directly into " & $dest.kind,
              lengInfo(c)
  let res = dest
  let sealedHere = res.kind == InReg and not res.isTemp and
                   not g.plan.isSealed(res.r)
  if sealedHere: g.plan.seal {res.r}
  let wide = g.wideValueSlot(arg)
  if sealedHere: g.plan.unseal {res.r}
  if res.isTemp and not g.rb.isBoundTemp(res.r):
    g.bindTemp(res.r, res.typ)
  let scratch = g.takeWideRegs(3, "a 64-bit popcount")
  let high = scratch[0]
  let s1 = scratch[1]
  let s2 = scratch[2]
  g.wideLoad(res.r, wide, 0)
  g.wideLoad(high, wide, 1)
  if g.md.arch == Rv32 and Zbb in g.md.caps:
    g.ab.tree CpopRv: (g.emReg res.r; g.emReg res.r)
    g.ab.tree CpopRv: (g.emReg high; g.emReg high)
  else:
    g.emitPopcountSw(res.r, s1, s2, 32)
    g.emitPopcountSw(high, s1, s2, 32)
  g.binReg3(AddA64, res.r, res.r, high)
  g.dropWideRegs(scratch)
  dest = res

proc emitAtomicTight(g: var CodeGen; c: Cursor; op: IntrinsicOp;
                     argCurs: seq[Cursor]; dest: var Location) =
  ## An atomic row in a proc that ran out of registers. Its sequence has the three
  ## `atomicScratch` registers to itself, so an operand cannot be in a bridge; what is
  ## left to choose is how many registers it wants BESIDES them, and here that is two:
  ## the cell's address and the new value.
  ##
  ## * The result is in the third scratch register, which every sequence writes last,
  ##   and gets a register of its own when the operands have given theirs back.
  ## * `expected` is needed before the loop and after it, not in it. It waits in a slot.
  let row = IntrinsicRows[op]
  let n = min(argCurs.len, row.evaluatedOperands)
  let scratch = g.md.atomicScratch[2]
  if dest.typ.size == 0 and not row.isVoidResult: dest.typ = g.exprSlot(c)
  # The values first, so that no register of the row is held across an evaluation.
  var ops: seq[Location] = @[]
  for i in 0 ..< n:
    let a = argCurs[i]
    var d = default(Location)
    if i == 1 and op == AtomicCompareExchangeOp:
      if a.kind == Symbol: d = g.plan.locationOfSym(a.symId, g.posOf(a))
      if d.kind notin {InReg, NamedStack}:
        let nm = g.mintSpillName("etmp")
        let slot = g.exprSlot(a)
        g.declSpillSlot(nm, slot, isFloat = false)
        d = namedStackLoc(nm, slot, spillTemp = true)
        g.produceIntoMem(a, d)
    elif not g.isFoldableLeaf(a) and not g.isWideExpr(a):
      d = needsReg(g.exprSlot(a))
      g.emitValue(a, d)
    ops.add d
  for i in 0 ..< n:
    if not (i == 1 and op == AtomicCompareExchangeOp) and
       not (ops[i].kind == InReg and ops[i].isTemp and
            ops[i].r notin g.md.atomicScratch and ops[i].r notin g.md.bridgeRegs):
      var d = g.takeInstrReg(g.exprSlot(argCurs[i]), atomic = true)
      if ops[i].kind == Undef: g.emitValue(argCurs[i], d)
      else:
        if not g.rb.isBoundTemp(d.r): g.bindTemp(d.r, ops[i].typ)
        g.place(ops[i], d.r)
        g.freeVal(ops[i])
      ops[i] = d
    g.plan.planAtEmitTime(g.posOf(argCurs[i]), ops[i])
  for i in 0 ..< g.md.atomicScratch.len: g.releaseStaleName(g.md.atomicScratch[i])
  # Written by its raw name: until the last instruction it holds something else.
  g.emitAtomicInstr(c, op, argCurs,
                    if row.isVoidResult: Location(kind: Undef)
                    else: regLoc(scratch, dest.typ))
  for d in ops: g.freeVal(d)
  if row.isVoidResult: return
  g.forceRegDest(dest)
  case dest.kind
  of InReg:
    if dest.r != scratch:
      if dest.isTemp and not g.rb.isBoundTemp(dest.r): g.bindTemp(dest.r, dest.typ)
      g.movReg(dest.r, scratch)
  of NamedStack:
    var slot = dest.typ
    if slot.cls in {ABool, AInt, AUInt} and slot.size < 8: slot = ScalarSlot
    g.bindTemp(scratch, slot)
    g.storeReg(dest, scratch)
    g.unbindTemp(scratch)
  else: raiseAssert "arkham: no place for the result of an atomic"

proc emitInstr*(g: var CodeGen; c: Cursor; dest: var Location) =
  ## FUSED a64 `(instr SYM X*)`: operand placement inline (pool → survivor,
  ## never a bridge — the atomics own x14/x15/x16); resolved operand Locations
  ## go to the `plan.locs` memo so `emitAtomicInstr` reads them unchanged.
  ##
  ## An intrinsic row may write memory (the atomics), claim registers of its own
  ## and run an LL/SC retry loop — none of which the mirror map models. It clears,
  ## like a call.
  g.killAllMirrors()
  var fsym = NoSymId
  var argCurs: seq[Cursor] = @[]
  block:
    var fc = c
    fc.into:
      fsym = fc.symId; skip fc
      while fc.hasMore: (argCurs.add fc; skip fc)
  let tgt = instrTargetOf(g.prog, fsym)
  let row = IntrinsicRows[tgt.op]
  if row.isFlagRead or row.isFlagWrite or row.isAssemblerOnly:
    lengError c, "`" & IntrinsicNames[tgt.op] & "` is a flag instruction; flags " &
              "are only legal inside an `{.assembler.}` proc, where the body — " &
              "not the allocator — decides what runs between the compare and " &
              "the branch", lengInfo(c)
  if not g.hasHereLowering(row.targets):
    lengError c, "`" & IntrinsicNames[tgt.op] & "` has no " &
              g.md.targetName & " lowering — " &
              "guard the call with a `when`"
  if tgt.op.isMemOp:
    g.emitMemInstr(c, tgt.op, dest)
    return
  if tgt.op.isFloatUnary:
    g.emitFloatInstr(c, tgt.op, dest)
    return
  when declared(VecOps):                         # see the staging guard above
    if tgt.op in VecOps and SimdVector notin g.md.caps:
      # The rows below are AArch64 AdvSIMD spellings, and nothing makes them
      # neutral. A target without them must be told so here, at the one place
      # that knows which op was asked for — the alternative is that the day the
      # intrinsic table carries these rows, every load/store target starts
      # emitting `(vfadd …)` because it was not named in a branch.
      lengError c, "`" & IntrinsicNames[tgt.op] & "` is a 128-bit vector " &
                "operation and " & g.md.targetName & " has no SIMD vocabulary"
    if tgt.op in VecOps:
      g.emitVecInstr(c, tgt.op, argCurs, dest)
      return
  if row.inoutOperand >= 0:
    # A two-address row: the destination operand IS its home, so nothing is
    # placed for it; the sources are evaluated as usual and given back after.
    var ops: seq[Location] = @[]
    var i = 0
    for a in argCurs:
      if i != row.inoutOperand:
        var d = Location(kind: RegOrImm, typ: ScalarSlot)
        g.emitValue(a, d)
        g.plan.planAtEmitTime(cursorToPosition(g.buf[], a), d)
        ops.add d
      inc i
    g.emitInoutInstr(c, tgt.op, argCurs)
    for d in ops:
      if d.kind == InReg: g.freeVal d
    dest = Location(kind: Undef)                # no value: nothing consumes this
    return
  if row.isVoidResult and row.evaluatedOperands == 0 and row.arity > 0 and
     not tgt.op.isAtomic:
    # `not isAtomic` is load-bearing: a fence is also a void row whose only
    # operand is an unevaluated memory-order knob, and it belongs to the atomic
    # sequence path further down, which knows what a fence lowers to.
    # A row with no result whose operands the INSTRUCTION encodes: `bkpt #imm8`.
    # Taken here for the same reason `isNullaryVoid` is — everything below is
    # written around a first operand that needs a register, and this one must
    # NOT get one: there is no register form of the comment field.
    case tgt.op
    of BkptOp:
      var immC = argCurs[0]
      if immC.kind notin {IntLit, UIntLit}:
        lengError immC, "`bkpt` takes a literal immediate — the instruction " &
                  "encodes it, so there is no register form to compute one into",
                  lengInfo(c)
      let v = (if immC.kind == IntLit: intVal(immC) else: cast[int64](uintVal(immC)))
      if v < 0 or v > 255:
        lengError immC, "`bkpt` takes an 8-bit immediate (0..255); " & $v &
                  " does not fit the instruction", lengInfo(c)
      g.ab.tree BkptM: g.ab.intLit v
    else:
      raiseAssert "arkham arm: no lowering for the void intrinsic `" &
                  IntrinsicNames[tgt.op] & "`"
    dest = Location(kind: Undef)
    return
  if row.isNullaryVoid:
    # No operands to place, no result to home, nothing to free — and taken here
    # because everything below is written around `argCurs[0]` existing. `dest`
    # stays `Undef`: the node yields no value.
    case tgt.op
    of SemihostOp:
      # The three-instruction RISC-V semihosting request. nifasm emits all three
      # from this one keyword — the outer two are architectural no-ops whose only
      # job is to make the middle `ebreak` recognisable as a semihosting call, so
      # they are not separable and there is nothing here to give an operand to.
      # a0/a1 were set by the `{.assembler.}` body that names them.
      g.ab.keyword SemihostRv
    of CpuRelaxOp:
      # `yield` is HINT #1: architecturally a NOP, so it needs no feature test,
      # and it writes no register, no flag and no memory. Nothing to tell the
      # allocator about. Both Arm profiles have it and both SPELL it `yield`, and
      # the buffer interns a tag by its spelling — so one tag serves both, and
      # the `MInst` twin was only ever a second Nim name for the same string.
      g.ab.keyword YieldA64
    else:
      raiseAssert "arkham arm: no lowering for the nullary intrinsic `" &
                  IntrinsicNames[tgt.op] & "`"
    dest = Location(kind: Undef)
    return
  if g.plan.withheld != {} and tgt.op.isAtomic and row.evaluatedOperands > 0:
    g.emitAtomicTight(c, tgt.op, argCurs, dest)
    return
  # In a proc that ran out no register of the row is held while an operand is evaluated,
  # nor does the result stay in one that was for this row only (see the x86-64 twin).
  if g.plan.withheld != {}:
    if not row.isVoidResult and dest.kind in {Undef, NeedsReg, RegOrImm}:
      if dest.typ.size == 0: dest.typ = g.exprSlot(c)
      g.forceRegDest(dest)
      if dest.kind == NamedStack:
        g.produceIntoMem(c, dest)
        return
  if tgt.op == PopcountOp and wordBits() == 32 and tgt.argBits == 64:
    g.emitWidePopcount(c, argCurs[0], dest)
    return
  var early: seq[Location] = @[]
  if g.plan.withheld != {}:
    for i in 0 ..< min(argCurs.len, row.evaluatedOperands):
      var d = default(Location)
      if not g.isFoldableLeaf(argCurs[i]) and not g.isWideExpr(argCurs[i]):
        d = needsReg(g.exprSlot(argCurs[i]))
        g.emitValue(argCurs[i], d)
      early.add d
  # Resolve the result FIRST and seal it, so an operand pick cannot land on it.
  var res = Location(kind: Undef)
  if not row.isVoidResult:
    case dest.kind
    of NeedsReg, RegOrImm: dest = g.takeInstrReg(dest.typ, tgt.op.isAtomic)
    of Undef: dest = g.takeInstrReg(ScalarSlot, tgt.op.isAtomic)
    else: discard
    res = dest
  let sealedHere = res.kind == InReg and not res.isTemp and not g.plan.isSealed(res.r)
  if sealedHere: g.plan.seal {res.r}
  var ops: seq[Location] = @[]
  block:
    var i = 0
    for a in argCurs:
      if i >= row.evaluatedOperands: break     # trailing memory-order knobs
      # Operand 0 of a three-address row is `emitBin`'s leaf lhs: read where it
      # lives, not copied into a register of its own first — the tail takes an
      # `InReg` location as its source (`rev x, x` for `x = bswap(x)`, `rev y, x`
      # for `y = bswap(x)`). Only a register home qualifies: these instructions
      # have no memory or immediate form, and the result may be narrower than
      # the operand (`popcount` of an `int64` is an `int32`), so a value that
      # needs loading is loaded at its own width, into its own register. The
      # atomic and volatile sequences pick every operand themselves.
      var d =
        if i == 0 and res.kind == InReg and not tgt.op.isAtomic and
           not tgt.op.isVolatile and a.kind == Symbol and
           g.plan.locationOfSym(a.symId, cursorToPosition(g.buf[], a)).kind == InReg:
          dontCare
        else:
          # No immediate atomics on a64 (the LL/SC loops have no spare scratch to
          # materialize one — the allocator's atomicValueMayBeImm was x86-only).
          g.takeInstrReg(g.exprSlot(a), tgt.op.isAtomic)
      if i < early.len and early[i].kind != Undef:
        if d.isTemp and not g.rb.isBoundTemp(d.r): g.bindTemp(d.r, early[i].typ)
        g.place(early[i], d.r)
        g.freeVal(early[i])
      else:
        g.emitValue(a, d)
      g.plan.planAtEmitTime(cursorToPosition(g.buf[], a), d)
      ops.add d
      inc i
  if sealedHere: g.plan.unseal {res.r}
  if tgt.op.isAtomic:
    g.emitAtomicInstr(c, tgt.op, argCurs, res)
    for d in ops:
      if not (res.kind == InReg and d.kind == InReg and d.r == res.r): g.freeVal(d)
    return
  if tgt.op.isVolatile:
    # ONE access, at exactly the pointee's width, and no more of a lowering than
    # that: a volatile access is the one place where "the same value, fetched
    # differently" is the wrong answer.
    #
    # The width comes from the TYPE at the call site, not from `tgt.argBits`,
    # which reads the first declared parameter — here a `ptr T`, whose own bits
    # say nothing about the cell.
    #
    # And it comes from the POINTER, not from the value or the result. Those agree
    # whenever the source went through `volatileStore[T](dest: ptr T; val: T)`, so
    # this only ever differs for hand-written asm-NIF — where the pointer is still
    # the one operand that cannot be wrong about the cell it addresses.
    var ptrTyp = g.getType(argCurs[0])
    ptrTyp = g.prog.resolveType(ptrTyp)
    let cellTyp =
      if ptrTyp.kind == TagLit and ptrTyp.typeKind in {LengType.PtrT, LengType.AptrT}:
        g.prog.innerType(ptrTyp)
      elif tgt.op == VolatileLoadOp: g.getType(c)
      else: g.getType(argCurs[1])
    let cell = slotOf(g.prog, cellTyp)
    if cell.kind == AMem or cell.kind == AFloat or cell.size > wordSize() or
       cell.size notin [1, 2, 4, 8]:
      lengError c, "a volatile access must be ONE machine access, and a " &
                $cell.size & "-byte cell is not one on this target — no " &
                "widening, no splitting into halves, because for a device " &
                "register the difference is what the device sees",
                lengInfo(c)
    var pt = g.prog.ptrTypeOf(cellTyp)
    # The base is `(cast (ptr T) <reg>)` rather than a bare `(mem <reg> 0)`,
    # which nifasm reads as a plain machine word: the cast is what sizes the
    # access, and a sub-word cell without it is silently widened.
    if tgt.op == VolatileLoadOp:
      # This branch returns before the general tail below, so it owes the tail's
      # result binding itself: a slot-homed destination makes `res` a fresh
      # `takeInstrReg` temp, and that pick does not bind (#288).
      if res.isTemp and not g.rb.isBoundTemp(res.r): g.bindTemp(res.r, res.typ)
      g.ab.tree MovA64:
        g.emReg res.r
        g.ab.tree MemX:
          g.ab.tree CastX: (g.genTypeBody(pt); g.emReg ops[0].r)
          g.ab.intLit 0
    else:
      g.ab.tree MovA64:
        g.ab.tree MemX:
          g.ab.tree CastX: (g.genTypeBody(pt); g.emReg ops[0].r)
          g.ab.intLit 0
        g.emReg ops[1].r
    for d in ops:
      if not (res.kind == InReg and d.kind == InReg and d.r == res.r): g.freeVal(d)
    dest = res
    return
  if tgt.op in {HeapStartOp, HeapSizeOp, NoinitStartOp, NoinitSizeOp}:
    # Before the generic tail, which reads `argCurs[0]`: these take no operands.
    #
    # Link-time constants: nifasm knows where the layout put each region, and the
    # runtime cannot compute either — a firmware image has no OS to ask. Same
    # shape as `(dataload)`: a MOVW/MOVT pair the image writer patches.
    let isHeap = tgt.op in {HeapStartOp, HeapSizeOp}
    if Freestanding notin g.md.caps:
      lengError c, "`" & IntrinsicNames[tgt.op] & "` is a region a BOARD LAYOUT " &
                "reserved; a hosted target has an OS to ask for memory instead",
                lengInfo(c)
    if not g.board.given:
      lengError c, "`" & IntrinsicNames[tgt.op] & "` needs a board layout — pass " &
                "`--layout:<file>` so there IS a reserved region to name",
                lengInfo(c)
    if isHeap and g.board.heapSize == 0:
      lengError c, "the board layout reserves no heap, so `" &
                IntrinsicNames[tgt.op] & "` has nothing to answer with",
                lengInfo(c)
    if not isHeap and g.board.noinitSize == 0:
      lengError c, "the board layout keeps nothing back from the startup code, " &
                "so `" & IntrinsicNames[tgt.op] & "` has nothing to answer with — " &
                "add a `(noinit …)` row",
                lengInfo(c)
    # Returns before the general tail, so it owes the tail's result binding (see
    # the volatile branch, #288). Cortex-M is the only target with these rows and
    # its `emReg` check is vacuous (no pure-scratch pool), so a raw register here
    # was silent: a slot-homed result went out as an untyped `(r4)`.
    if res.isTemp and not g.rb.isBoundTemp(res.r): g.bindTemp(res.r, res.typ)
    g.ab.tree MovA64:
      g.emReg res.r
      g.ab.keyword (case tgt.op
                    of HeapStartOp: HeapstartX
                    of HeapSizeOp: HeapsizeX
                    of NoinitStartOp: NoinitstartX
                    else: NoinitsizeX)
    dest = res
    return
  if res.kind != InReg:
    raiseAssert "arkham a64n: intrinsic result is not in a register"
  let a0 = g.plan.planned(cursorToPosition(g.buf[], argCurs[0]))
  let aliasesA0 = a0.kind == InReg and a0.r == res.r
  if res.isTemp and not aliasesA0 and not g.rb.isBoundTemp(res.r):
    g.bindTemp(res.r, res.typ)
  var src = res.r
  if a0.kind == InReg: src = a0.r
  else: g.place(a0, res.r)
  let bits = if tgt.argBits in [8, 16, 32]: 32 else: 64
  case tgt.op
  of ClzPinnedOp, ClzOp:
    if g.md.arch == Rv32 and Zbb notin g.md.caps:
      lengError c, "`" & IntrinsicNames[tgt.op] &
        "` on RV32 requires the Zbb extension; pass --feature:zbb"
    g.ab.tree ClzA64: (g.emReg res.r; g.emReg src; g.ab.intLit bits)
  of PopcountOp:
    if g.md.arch == Rv32 and Zbb in g.md.caps:
      g.ab.tree CpopRv: (g.emReg res.r; g.emReg src)
    elif g.md.arch == Arm64 and
         not g.rb.isBoundFTmp(g.md.floatBridgeReg):
      g.emitPopcountNeon(res.r, src, bits, g.md.floatBridgeReg)
    else:
      # The float bridge is busy (or this is a 32-bit target): use the same
      # SWAR expansion as the C builtin, with scratch from the wide pool.
      let scratch = g.takeWideRegs(2, "a popcount")
      if res.r != src: g.movReg(res.r, src)
      g.emitPopcountSw(res.r, scratch[0], scratch[1],
                       (if g.md.arch == Arm64: bits else: 32))
      g.dropWideRegs(scratch)
  of RbitOp:
    g.ab.tree RbitA64: (g.emReg res.r; g.emReg src; g.ab.intLit bits)
  of CtzOp:
    g.ab.tree RbitA64: (g.emReg res.r; g.emReg src; g.ab.intLit bits)
    g.ab.tree ClzA64: (g.emReg res.r; g.emReg res.r; g.ab.intLit bits)
  of RevOp, BswapOp:
    g.ab.tree RevA64: (g.emReg res.r; g.emReg src; g.ab.intLit bits)
    if tgt.argBits == 16:
      g.binImm(LsrA64, res.r, 16)
  of RorOp, Mul3Op, UmulhOp:
    # The two-source AArch64 rows: three-address, so the destination needs no
    # copy of `a` first. A rotate exists at 32 and 64 bits only; the `w` forms
    # leave the 32-bit result zero-extended, which is arkham's canonical form.
    if tgt.op == RorOp and tgt.argBits notin [32, 64]:
      lengError c, "AArch64 rotates 32- and 64-bit values only; `ror` on a " &
                $tgt.argBits & "-bit operand has no instruction here", lengInfo(c)
    let a1 = g.plan.planned(cursorToPosition(g.buf[], argCurs[1]))
    let tag =
      case tgt.op
      of RorOp: (if bits == 32: Rorw3A64 else: Ror3A64)
      of Mul3Op: (if bits == 32: Mulw3A64 else: Mul3A64)
      else: Umulh3A64
    g.ab.tree tag:
      g.emReg res.r
      g.emReg src
      case a1.kind
      of InReg: g.emReg a1.r
      of Imm:
        if tgt.op != RorOp:
          raiseAssert "arkham a64n: `" & IntrinsicNames[tgt.op] &
                      "` operand was not placed in a register"
        if a1.ival < 0 or a1.ival >= bits:
          lengError c, "a rotate count must be 0.." & $(bits - 1), lengInfo(c)
        g.ab.intLit a1.ival
      else:
        raiseAssert "arkham a64n: `" & IntrinsicNames[tgt.op] &
                    "` operand location " & $a1.kind
  of VgClientRequestOp:
    # `(vgreq D S)` — one node, because valgrind only recognizes its request
    # sequence when the instructions arrive INTACT and adjacent. Emitting the
    # rotates and the `orr x10, x10, x10` marker as ordinary instructions would
    # expose them to exactly the passes that are right about everything else: the
    # marker is a provable no-op and the rotates cancel, so a peephole would be
    # correct to delete the lot, and would silently turn every request into
    # nothing. Handing nifasm the whole sequence as one opcode puts it out of
    # reach of the optimizer instead of asking the optimizer to make an exception.
    #
    # The encoder stages x3/x4 through x14/x15/x16, which the allocator never hands
    # out — the same reason an atomic's LL/SC loop needs no clobber analysis — so
    # only their stale NAMES have to go, exactly as `emitAtomicInstr` does.
    for i in 0 ..< g.md.bridgeRegs.len: g.releaseStaleName(g.md.bridgeRegs[i])
    g.ab.tree VgreqA64: (g.emReg res.r; g.emReg src)
  else:
    raiseAssert "arkham a64n: no lowering for intrinsic `" & IntrinsicNames[tgt.op] & "`"
  for d in ops:
    if d.kind == InReg and d.r != res.r: g.freeVal(d)
  dest = res

# ════════════════════════════════════════════════════════════════════════════
#  64-bit integers on a 32-bit target (Cortex-M, RV32)
# ════════════════════════════════════════════════════════════════════════════

## Here, at the end of the value core, and not a module of its own: it is one
## more emitter arm rather than a second code generator, and it needs the whole
## value core it dispatches out of and back into.
##
## ## `int` is 32 bits on this target
##
## Nimony maps `int` to the target's width, so under `--cpu:arm32` it is a
## 32-bit type (`nifconfig.nim` takes `bits` from the CPU table). NOTHING here
## is on the path of ordinary integer code: this file serves values declared
## explicitly 64-bit, which is why `isWideSlot` asks about a SIZE and never
## about a type's name. The `tests/native/arkham/` corpus is misleading on the point —
## it was authored for x86-64 and AArch64, where `int` WAS 64 bits, so every
## `int` in it arrives here as `(i 64)`. That makes it a good stress test and a
## bad model of a firmware image.
##
## ## Why 64-bit values live in MEMORY
##
## The obvious lowering is a register PAIR, and on a target with a normal
## register file it is the right one. Cortex-M is not that target: the arkham
## machine model gets four allocatable homes (r4–r7) and an EMPTY volatile temp
## pool, because on this ABI the only caller-saved registers ARE the argument
## registers, and emitter scratch is drawn while a call's arguments are staged
## (see `machine_cortexm.nim`). A pair allocator would be competing for two of four
## homes per live 64-bit value, and every consumer in the shared value core
## (`place`, `storeReg`, `freeVal`, the binding protocol with a formal model
## behind it) would have to grow a second-register case.
##
## So a 64-bit value here is EIGHT BYTES AT AN ADDRESS, and the ops read and
## write it a word at a time. `slots.inRegClass` already says as much — a
## 64-bit scalar fails it on a 32-bit target, so the allocator gives every such
## local a stack home without being told anything new. What this file adds is
## the arithmetic.
##
## The cost is real (an `int64` `x + y` is 6 instructions instead of 2) and it
## is the price of the target's register file, not of the representation. What
## it buys is that the ONE thing a 64-bit lowering must never do — produce a
## plausible wrong number — cannot happen by a register running out.
##
## ## The addressing contract
##
## Each half is spelled `(cast (u 32) (mem <base> <byte offset>))`. The cast is
## load-bearing: the slot's own type is `(i 64)`, and without saying otherwise
## the access would be a 64-bit-typed one that nifasm refuses (`checkRegWidthM`)
## — refuses, note, rather than silently truncating, which is why an arm this
## file forgets shows up as a type error and not as a wrong answer.
##
## ## Flags across a carry chain
##
## `adds`/`adcs` (and `subs`/`sbcs`) are separated here by loads and stores of
## the operand halves. That is sound because `emitLoadStoreImm` on this target
## only ever encodes an LDR/STR — it never materializes an out-of-range offset
## through an arithmetic instruction, it raises — and neither does nifasm's own
## fold of a memory operand into IP. A memory operand carrying an INDEX would
## break that (`emitMemAccessM` computes `base+index` into IP with an `add`), so
## every `WideRef` below is base+displacement and never an indexed one.


# ── minting and resolving ───────────────────────────────────────────────────

proc emitWideInto(g: var CodeGen; c0: Cursor; dst: WideRef)
proc wideLvalRef(g: var CodeGen; c: Cursor; scratch: var Reg): WideRef =
  ## The eight bytes an lvalue expression denotes: `(deref p)`, `(dot o f)`,
  ## `(at a i)`. The address goes into a scratch register; the caller frees it.
  if g.plan.withheld != {}:
    g.emitLvalue(c)
    g.evalLvalParts(c)
    scratch = g.takeWideRegs(1, "a 64-bit lvalue address")[0]
  else:
    scratch = g.takeWideRegs(1, "a 64-bit lvalue address")[0]
    g.emitLvalue(c)
  g.aggrAddrInto(c, scratch, addrSlot(), doBind = false)
  g.freeLvalTemps(c)
  baseWide(scratch)

proc wideValueSlot(g: var CodeGen; c: Cursor): WideRef =
  ## The eight bytes of ANY 64-bit expression, **in a stack slot**.
  ##
  ## Never a register-relative reference, even when the value already has an
  ## address. A staging bridge is scratch, not a survivor: it does not outlive a
  ## call, and the operand evaluated AFTER this one may contain one — `gs[i] +
  ## f()` would then add through a pointer the callee had overwritten. Paying a
  ## two-word copy for a global or an lvalue is the price of that not being
  ## possible; a plain stack home (which is where every 64-bit local already
  ## lives) costs nothing.
  let cc = stripParens(c)
  if cc.kind == Symbol:
    let home = g.plan.locationOfSym(cc.symId, g.posOf(cc))
    if home.kind == NamedStack: return slotWide(home.name)
  let nm = g.mintWideSlot()
  result = slotWide(nm)
  g.emitWideInto(cc, result)

# ── narrow ↔ wide ───────────────────────────────────────────────────────────

proc emitNarrowValueInto(g: var CodeGen; c: Cursor; dest: Reg) =
  ## Emit a NON-wide expression so its value lands in `dest`.
  ##
  ## A LITERAL is produced straight into the pinned register: no temp, no
  ## `place`. `dest` is one of the wide lowering's own scratch registers, taken
  ## and bound by `takeWideRegs`, and with four of them held (`wideShift`) the
  ## pools are dry: `needsReg` for the literal count `2` in `(shl y 2)` minted an
  ## etmp SLOT, whose store then wanted a produce bridge — and every bridge was one
  ## of those four ("every scratch bridge in use", tests/arkham/bin_alias_order on
  ## the cortex-m 64 corpus). Everything else keeps the temp route: a SYMBOL may
  ## be a 64-bit slot whose LOW word is what `place` fetches (`1 shl n` with
  ## `n: int64` — the pinned route emitted no load at all), and a computed
  ## operand's own emission may need scratch of its own.
  let cc = stripParens(c)
  if cc.kind in {IntLit, UIntLit, CharLit}:
    var v = regLoc(dest, g.valueSlot(c))
    g.emitValue(cc, v)
    return
  var v = needsReg(g.valueSlot(c))
  g.emitValue(c, v)
  g.place(v, dest)
  g.freeVal(v)

proc narrowReg(g: var CodeGen; c: Cursor; n: int; what: string): seq[Reg] =
  ## `n` scratch registers, the NON-wide value of `c` in the first. In a proc that ran
  ## out it is evaluated before any of them is taken.
  if g.plan.withheld != {}:
    var v = needsReg(g.valueSlot(c))
    g.emitValue(c, v)
    result = g.takeWideRegs(n, what)
    g.place(v, result[0])
    g.freeVal(v)
  else:
    result = g.takeWideRegs(n, what)
    g.emitNarrowValueInto(c, result[0])

proc wideFromNarrowExpr(g: var CodeGen; dst: WideRef; c: Cursor; signed: bool) =
  ## Widen a NARROWER expression to the 64-bit value at `dst`.
  ##
  ## The source's own width matters as much as its signedness: a `(i 16)` arrives
  ## in a register in its CANONICAL (sign-extended) form, so widening it as
  ## unsigned — which a `cast` does — has to re-normalize the low 32 bits first
  ## or the value is already wrong before the high word is chosen. `cast[int64](
  ## int16(64536))` is 64536, not -1000, and the difference survives into the
  ## answer.
  let t = g.narrowReg(c, 1, "a 64-bit widening operand")[0]
  let (srcW, _) = g.srcWidthSigned(c)
  if srcW < wordBits(): g.extendTo(t, srcW, signed)
  g.wideFromNarrow(dst, t, signed)
  g.dropWideRegs(@[t])

# ── arithmetic ──────────────────────────────────────────────────────────────

proc wideShift(g: var CodeGen; dst, a: WideRef; amount: Cursor; ek: LengExpr;
               signed: bool) =
  ## `dst = a shl/shr n` for a RUNTIME shift count. Branching on `n >= 32` rather
  ## than the branchless mask sequence: this costs two forward branches and saves
  ## two of the four scratch registers, which on this register file is the better
  ## trade — and `asr`'s big-shift case needs a conditional term either way.
  let rs = g.narrowReg(amount, 4, "a 64-bit shift")
  let (n, lo, hi, t) = (rs[0], rs[1], rs[2], rs[3])
  g.wideLoad(lo, a, 0)
  g.wideLoad(hi, a, 1)
  let lBig = g.freshLabel()
  let lEnd = g.freshLabel()
  if g.md.arch == Rv32:
    # A register shift there uses 5 bits of the count: shifting by the 32 below would
    # shift by 0, so n = 0 is an arm of its own.
    g.ab.tree CmpA64: (g.emReg n; g.ab.intLit 0)
    g.emBr(BeqA64, lEnd)
  g.ab.tree CmpA64: (g.emReg n; g.ab.intLit 32)
  g.emBr(BhsA64, lBig)
  # 0 .. 31 — `x shr 32` on Thumb-2's register-shift forms is 0, which is what
  # makes the n = 0 case (a shift by the full width of the other half) correct
  # without a third arm.
  g.movImm(t, 32)
  g.ab.tree Sub3A64: (g.emReg t; g.emReg t; g.emReg n)         # t = 32 - n
  case ek
  of ShlC:
    g.ab.tree Lsl3A64: (g.emReg hi; g.emReg hi; g.emReg n)
    g.ab.tree Lsr3A64: (g.emReg t; g.emReg lo; g.emReg t)
    g.ab.tree Orr3A64: (g.emReg hi; g.emReg hi; g.emReg t)
    g.ab.tree Lsl3A64: (g.emReg lo; g.emReg lo; g.emReg n)
  else:
    g.ab.tree Lsl3A64: (g.emReg t; g.emReg hi; g.emReg t)
    g.ab.tree Lsr3A64: (g.emReg lo; g.emReg lo; g.emReg n)
    g.ab.tree Orr3A64: (g.emReg lo; g.emReg lo; g.emReg t)
    if signed:
      g.ab.tree Asr3A64: (g.emReg hi; g.emReg hi; g.emReg n)
    else:
      g.ab.tree Lsr3A64: (g.emReg hi; g.emReg hi; g.emReg n)
  g.emBr(BA64, lEnd)
  g.emLab(lBig)                                                # 32 .. 63
  g.ab.tree Sub3A64: (g.emReg n; g.emReg n; g.ab.intLit 32)
  case ek
  of ShlC:
    g.ab.tree Lsl3A64: (g.emReg hi; g.emReg lo; g.emReg n)
    g.movImm(lo, 0)
  else:
    if signed:
      g.ab.tree Asr3A64: (g.emReg lo; g.emReg hi; g.emReg n)
      g.ab.tree Asr3A64: (g.emReg hi; g.emReg hi; g.ab.intLit 31)
    else:
      g.ab.tree Lsr3A64: (g.emReg lo; g.emReg hi; g.emReg n)
      g.movImm(hi, 0)
  g.emLab(lEnd)
  g.wideStore(dst, 0, lo)
  g.wideStore(dst, 1, hi)
  g.dropWideRegs(rs)

# ── comparison ──────────────────────────────────────────────────────────────

proc emitWideCmp(g: var CodeGen; aC, bC: Cursor; ek: LengExpr;
                  whenTrue: bool): RiscInst =
  ## The 64-bit twin of `emitScalarCmp`: emit the compare, return the branch
  ## that means "the condition holds".
  ##
  ## Equality goes through xor/or rather than the borrow chain, because after a
  ## 64-bit `subs`/`sbcs` the Z flag describes the HIGH word alone — `beq` there
  ## would call `0x1_00000000` equal to `0x2_00000000`. The ordered conditions
  ## read only N/V (signed) or C (unsigned), which the chain does carry, and
  ## `<=` is `>=` with the operands exchanged for the same reason: `ble` reads Z.
  let signed = not (g.cmpOperandUnsigned(aC) or g.cmpOperandUnsigned(bC))
  if ek in {EqC, NeqC}:
    let aw = g.wideValueSlot(aC)
    let bw = g.wideValueSlot(bC)
    let rs = g.takeWideRegs(2, "a 64-bit equality test")
    g.wideLoad(rs[0], aw, 0)
    g.ab.tree Eor3A64: (g.emReg rs[0]; g.emReg rs[0]; g.emWideWord(bw, 0))
    g.wideLoad(rs[1], aw, 1)
    g.ab.tree Eor3A64: (g.emReg rs[1]; g.emReg rs[1]; g.emWideWord(bw, 1))
    g.ab.tree Orr3A64: (g.emReg rs[0]; g.emReg rs[0]; g.emReg rs[1])
    g.ab.tree CmpA64: (g.emReg rs[0]; g.ab.intLit 0)
    g.dropWideRegs(rs)
    return if ek == EqC: (if whenTrue: BeqA64 else: BneA64)
           else: (if whenTrue: BneA64 else: BeqA64)
  # `a < b` is the borrow out of `a - b`; `a <= b` is `b >= a`.
  let swapped = ek == LeC
  let lhsC = if swapped: bC else: aC
  let rhsC = if swapped: aC else: bC
  let lw = g.wideValueSlot(lhsC)
  let rw = g.wideValueSlot(rhsC)
  if g.md.arch == Rv32:
    # No flags: the answer is the low words' `sltu` where the high words are equal,
    # and the high words' own comparison where they are not.
    let rs = g.takeWideRegs(3, "a 64-bit compare")
    g.wideLoad(rs[0], lw, 0)
    g.wideLoad(rs[1], rw, 0)
    g.ab.tree SltuRv: (g.emReg rs[0]; g.emReg rs[0]; g.emReg rs[1])
    g.wideLoad(rs[1], lw, 1)
    g.wideLoad(rs[2], rw, 1)
    let lSame = g.freshLabel()
    g.ab.tree CmpA64: (g.emReg rs[1]; g.emReg rs[2])
    g.emBr(BeqA64, lSame)
    g.movImm(rs[0], 1)
    g.ab.tree CmpA64: (g.emReg rs[1]; g.emReg rs[2])
    g.emBr((if signed: BltA64 else: BloA64), lSame)
    g.movImm(rs[0], 0)
    g.emLab(lSame)
    g.ab.tree CmpA64: (g.emReg rs[0]; g.ab.intLit 0)
    g.dropWideRegs(rs)
    return if swapped != whenTrue: BneA64 else: BeqA64
  let t = g.takeWideRegs(1, "a 64-bit compare")[0]
  g.wideLoad(t, lw, 0)
  g.ab.tree Subs3M: (g.emReg t; g.emReg t; g.emWideWord(rw, 0))
  g.wideLoad(t, lw, 1)                        # a load never disturbs the flags
  g.ab.tree Sbcs3M: (g.emReg t; g.emReg t; g.emWideWord(rw, 1))
  g.dropWideRegs(@[t])
  # After the chain: "borrow" == lhs < rhs. `swapped` already turned `a <= b`
  # into `b < a`, so the answer for `<=` is the NEGATION of what we test.
  let lt = if signed: BltA64 else: BloA64
  let ge = if signed: BgeA64 else: BhsA64
  if swapped: (if whenTrue: ge else: lt)
  else:       (if whenTrue: lt else: ge)

# ── the wide producer ───────────────────────────────────────────────────────

proc wideCallInto(g: var CodeGen; c: Cursor; dst: WideRef)

proc emitWideInto(g: var CodeGen; c0: Cursor; dst: WideRef) =
  ## Produce the 64-bit value of `c` into the eight bytes at `dst`. THE entry
  ## point: every wide expression form is one arm here, and a form with no arm
  ## is refused by name rather than routed to the 32-bit emitter, which would
  ## compute the low word and call it the answer.
  ##
  ## A NARROWER expression asked for in 64 bits (`f(x32)` where `f` declares an
  ## `int64` parameter) is widened by its OWN signedness. Literals are excluded
  ## from that shortcut and keep their two-halves arm: a literal is materialized
  ## by `movImm`, which is a 32-bit move here, so `4294967296` would widen from a
  ## truncated 0.
  let c = stripParens(c0)
  let isLiteral = c.kind in {IntLit, UIntLit, CharLit} or
                  (c.kind == TagLit and
                   c.exprKind in {TrueC, FalseC, NilC, SizeofC})
  if not isLiteral and g.isFloatExpr(c):
    # `int64(someFloat)`. FPv4-SP converts to a 32-bit integer and no wider, so
    # this needs a runtime routine to be RIGHT for anything past 2^31 — and a
    # `vcvt` plus a sign-extend would be quietly wrong exactly there. Refused by
    # name; `int32(f)` is the conversion this core has.
    lengError c, "arkham cortex-m: converting a float to a 64-bit integer needs a " &
      "runtime routine this backend does not provide — FPv4-SP converts to 32 " &
      "bits (see M5 in doc/cortex_m.md)", lengInfo(c)
  if not isLiteral and not g.isWideExpr(c):
    let sgn = isSignedType(resolveType(g.prog, g.getType(c)))
    g.wideFromNarrowExpr(dst, c, sgn)
    return
  case c.kind
  of IntLit, UIntLit, CharLit:
    let v = case c.kind
            of IntLit: intVal(c)
            of UIntLit: cast[int64](uintVal(c))
            else: int64(ord(charLit(c)))
    let t = g.takeWideRegs(1, "a 64-bit literal")[0]
    g.movImm(t, v and 0xFFFF_FFFF'i64)
    g.wideStore(dst, 0, t)
    g.movImm(t, (v shr 32) and 0xFFFF_FFFF'i64)
    g.wideStore(dst, 1, t)
    g.dropWideRegs(@[t])
  of Symbol:
    var scratch = default(Reg)
    let src = g.wideSymRef(c, scratch)
    g.wideCopy(dst, src)
    if scratch != NoReg: g.unbindTemp(scratch)
  of TagLit:
    case c.exprKind
    of SufC, ParC:
      var inner = c
      inner.into:
        g.emitWideInto(inner, dst)
        skip inner
        while inner.hasMore: skip inner
    of TrueC:  g.wideStoreImm(dst, 0, 1); g.wideStoreImm(dst, 1, 0)
    of FalseC, NilC:
      let t = g.takeWideRegs(1, "a 64-bit zero")[0]
      g.movImm(t, 0)
      g.wideStore(dst, 0, t)
      g.wideStore(dst, 1, t)
      g.dropWideRegs(@[t])
    of SizeofC:
      var t = c
      var sz = 0'i64
      t.into:
        sz = typeSizeAlign(g.prog, t)[0].int64
        while t.hasMore: skip t
      g.wideStoreImm(dst, 0, sz)
      g.wideStoreImm(dst, 1, 0)
    of DerefC, DotC, AtC, PatC:
      var scratch = default(Reg)
      let src = g.wideLvalRef(c, scratch)
      g.wideCopy(dst, src)
      if scratch != NoReg: g.unbindTemp(scratch)
    of AddC, SubC, MulC, DivC, ModC, BitandC, BitorC, BitxorC, ShlC, ShrC:
      let (isConst, cval) = g.tryConstFold(c)
      if isConst and g.posOf(c) != g.noFoldPos:
        let t = g.takeWideRegs(1, "a folded 64-bit constant")[0]
        g.movImm(t, cval and 0xFFFF_FFFF'i64)
        g.wideStore(dst, 0, t)
        g.movImm(t, (cval shr 32) and 0xFFFF_FFFF'i64)
        g.wideStore(dst, 1, t)
        g.dropWideRegs(@[t])
        return
      var resTypeC, aC, bC: Cursor
      block:
        var cc = c
        cc.into:
          resTypeC = cc; skip cc
          aC = cc; skip cc
          bC = cc; skip cc
          while cc.hasMore: skip cc
      let ek = c.exprKind
      let signed = isSignedType(resolveType(g.prog, resTypeC))
      if ek in {ShlC, ShrC}:
        let aw = g.wideValueSlot(aC)
        g.wideShift(dst, aw, bC, ek, signed)
        return
      let aw = g.wideValueSlot(aC)
      let bw = g.wideValueSlot(bC)
      case ek
      of AddC: g.wideCarryChain(Adds3M, Adcs3M, dst, aw, bw)
      of SubC: g.wideCarryChain(Subs3M, Sbcs3M, dst, aw, bw)
      of BitandC: g.wideWordwise(And3A64, dst, aw, bw)
      of BitorC:  g.wideWordwise(Orr3A64, dst, aw, bw)
      of BitxorC: g.wideWordwise(Eor3A64, dst, aw, bw)
      of MulC: g.wideMul(dst, aw, bw)
      of DivC: g.wideDivMod(dst, aw, bw, signed, wantRem = false)
      of ModC: g.wideDivMod(dst, aw, bw, signed, wantRem = true)
      else: raiseAssert "arkham cortex-m: wide binop " & $ek
    of NegC, BitnotC:
      var resTypeC, innerC: Cursor
      block:
        var cc = c
        cc.into:
          resTypeC = cc; skip cc
          innerC = cc; skip cc
          while cc.hasMore: skip cc
      discard resTypeC
      let aw = g.wideValueSlot(innerC)
      if c.exprKind == NegC: g.wideNeg(dst, aw) else: g.wideNot(dst, aw)
    of CastC, ConvC:
      var targetC, innerC: Cursor
      block:
        var cc = c
        cc.into:
          targetC = cc; skip cc
          innerC = cc; skip cc
          while cc.hasMore: skip cc
      let lit = stripParens(innerC)
      if g.isWideExpr(innerC):
        let src = g.wideValueSlot(innerC)
        g.wideCopy(dst, src)
      elif (lit.kind == IntLit and (intVal(lit) < low(int32) or intVal(lit) > high(uint32).int64)) or
           (lit.kind == UIntLit and uintVal(lit) > high(uint32).uint64):
        g.emitWideInto(lit, dst)         # an unsuffixed literal no 32-bit type holds
      elif g.isFloatExpr(innerC):
        lengError c, "arkham cortex-m: converting a float to a 64-bit integer needs " &
          "a runtime routine this backend does not provide — FPv4-SP converts to " &
          "32 bits (see M5 in doc/cortex_m.md)", lengInfo(c)
      else:
        # Widening a narrower value: the SOURCE's signedness decides the high
        # word, not the target's. `uint32(x).int64` must be zero-extended even
        # though `int64` is signed, and `int32(x).uint64` sign-extended even
        # though `uint64` is not — this is the one place where taking the
        # target's sign produces a number wrong by 2^32 that nothing downstream
        # can tell.
        #
        # …and a `cast` is unsigned regardless. `cast` is a REINTERPRETATION of
        # the source's bits, so it zero-extends where `conv` sign-extends; this
        # is `reReprCast`'s `(not isCast) and srcSigned`, stated again because
        # the wide path does its own widening.
        let it = g.getType(innerC)
        let signedSrc = isSignedType(resolveType(g.prog, it))
        g.wideFromNarrowExpr(dst, innerC, (c.exprKind != CastC) and signedSrc)
    of CallC: g.wideCallInto(c, dst)
    of AddrC, HaddrC, InstrC:
      lengError c, "arkham cortex-m: `" & $c.exprKind &
        "` producing a 64-bit value is not supported", lengInfo(c)
    of EqC, NeqC, LtC, LeC, AndC, OrC, NotC:
      # A bool widened to 64 bits: emit the 0/1 and zero-extend it.
      g.wideFromNarrowExpr(dst, c, signed = false)
    else:
      lengError c, "arkham cortex-m: 64-bit expression `" & $c.exprKind &
        "` is not supported", lengInfo(c)
  else:
    raiseAssert "arkham cortex-m: 64-bit expression kind " & $c.kind

# ── calls, parameters and returns ───────────────────────────────────────────
#
# A 64-bit scalar travels EXACTLY like a two-word by-value aggregate: two
# consecutive argument registers (`abi.planCall` now sizes a scalar's `words`
# from its slot), or eight bytes of the outgoing stack area, and r0:r1 for a
# result. That is not AAPCS32 — which would even-align the register pair and
# make `f(int32, int64)` use r2:r3 — and it does not have to be: a firmware
# image has nothing to link against, so arkham owns both sides of every call.
# The rule that DOES matter is that the two sides agree, and they agree by
# reading the same `CallPlan`.

proc wideCallInto(g: var CodeGen; c: Cursor; dst: WideRef) =
  ## A 64-bit call result: raw out of r0:r1, straight into memory.
  ##
  ## `dst` must be a SLOT. An address in a register is not a survivor across the
  ## call that just happened — see `wideValueSlot` — so a register-relative
  ## destination lands in a temp and is copied afterwards.
  var d = dontCare
  g.emitCall(c, d)
  let lo = g.md.intRetReg
  let hi = g.md.intArgRegs[1]
  if dst.kind == wrSlot:
    g.wideStore(dst, 0, lo)
    g.wideStore(dst, 1, hi)
  else:
    let tmp = slotWide(g.mintWideSlot())
    g.wideStore(tmp, 0, lo)
    g.wideStore(tmp, 1, hi)
    g.wideCopy(dst, tmp)

proc emitWideIntoLoc(g: var CodeGen; c: Cursor; dst: Location) =
  ## Produce a 64-bit value into a resolved destination `Location` — the
  ## `genStore` arm for wide values.
  if dst.kind == NamedStack:
    g.emitWideInto(c, slotWide(dst.name))
    return
  # Anything addressed through a register: compute the VALUE first (its
  # evaluation may contain a call, which the address register would not
  # survive), then take the address and copy.
  let tmp = slotWide(g.mintWideSlot())
  g.emitWideInto(c, tmp)
  let a = g.takeWideRegs(1, "a 64-bit destination address")[0]
  case dst.kind
  of Field: g.emFieldAddr(dst, a)          # &(base.field), however the base is addressed
  of Glob, Tvar, Mem, StackPtr: g.aggrAddrLoc(dst, a)
  else: raiseAssert "arkham cortex-m: 64-bit value into location kind " & $dst.kind
  g.wideCopy(baseWide(a), tmp)
  g.dropWideRegs(@[a])

proc emitWideAsLoc(g: var CodeGen; c: Cursor; dest: var Location) =
  ## The `emitValue` arm: a 64-bit value has no register to be resolved into,
  ## so it lands in a temp slot and `dest` names that slot.
  ##
  ## `spillTemp` is deliberately FALSE. It means "the emitter must produce into
  ## this through a staging register", and the value is already there. A consumer
  ## that is not wide-aware will try to `mov` the slot into a 32-bit register,
  ## which nifasm rejects as a type mismatch — loudly, and before anything runs.
  if dest.kind == NamedStack and not dest.spillTemp:
    g.emitWideInto(c, slotWide(dest.name))
    return
  let w = g.wideValueSlot(c)
  dest = namedStackLoc(w.name, WideSlot)

proc wideRet*(g: var CodeGen; c: Cursor) =
  ## `return <64-bit>` — the value into r0:r1.
  let src = g.wideValueSlot(c)
  g.wideLoad(g.md.intRetReg, src, 0)
  g.wideLoad(g.md.intArgRegs[1], src, 1)

# ── the narrowing direction ─────────────────────────────────────────────────

proc wideNonZero(g: var CodeGen; r: Reg; src: WideRef) =
  ## `r = ord(src != 0)` for a 64-bit `src` whose low word is already in `r`.
  let h = g.takeBridge(avoid = r)
  g.wideLoad(h, src, 1)
  g.binReg(OrrA64, r, h)
  g.dropBridge h
  g.nonZeroTo01(r)

proc emitWideToNarrow(g: var CodeGen; innerC, targetC: Cursor;
                      dest: var Location; toBool: bool) =
  ## `(conv (i 32) <64-bit>)` and friends: the low word IS the answer, then
  ## re-normalized to the target's own width so a sub-word result stays
  ## canonically extended in its register. A conversion to `bool` reads both.
  let src = g.wideValueSlot(innerC)
  g.forceRegDest(dest)
  if dest.kind != InReg:
    # The pools were dry, so `dest` is a produce-into slot. Stage through the
    # produce bridge, which exists for exactly this.
    let b = g.takeProduceBridge(ScalarSlot)
    g.wideLoad(b, src, 0)
    let tslot = slotOf(g.prog, targetC)
    if toBool: g.wideNonZero(b, src)
    else: g.extendTo(b, tslot.size * 8, tslot.kind == AInt)
    g.storeReg(dest, b)
    g.unbindTemp(b)
    return
  if dest.isTemp and not g.rb.isBoundTemp(dest.r):
    g.bindTemp(dest.r, slotOf(g.prog, targetC))
  g.wideLoad(dest.r, src, 0)
  let tslot = slotOf(g.prog, targetC)
  if toBool: g.wideNonZero(dest.r, src)
  else: g.extendTo(dest.r, tslot.size * 8, tslot.kind == AInt)

proc wideValueIntoTemp*(g: var CodeGen; valC: Cursor): SymId =
  ## Produce a 64-bit value into a stack slot and hand back the slot's NAME.
  ##
  ## The name rather than a `WideRef` because the callers are in the shared part
  ## of the emitter, above this include, where the type is not in scope yet — and
  ## because the value has to exist BEFORE its destination address is computed
  ## (its evaluation may contain a call, which a staging bridge does not survive).
  g.wideValueSlot(valC).name

# ── 64-bit division ─────────────────────────────────────────────────────────
#
# ARMv7E-M has `sdiv`/`udiv` for 32 bits and nothing for 64, and a firmware
# image has no `libgcc` to borrow `__aeabi_ldivmod` from. So the image carries
# its own: a restoring shift-subtract divider, emitted ONCE per module and only
# when something divides.
#
# The routines are called with a bare `(bl)` and read their arguments raw out of
# r0–r3, like the semihosting shims — arkham owns both sides, and a `(prepare)`
# block would only restate an ABI that is fixed here. What that DOES cost is the
# frame: `bl` overwrites lr, so a proc that looked like a leaf until it divided
# has to be told (see `helperCalls`).
