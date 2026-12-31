#
#           Arkham — x86-64 / System V (Linux) code generator for Leng
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#

## Pass 3 (x86-64 backend). A first, scalar-integer code generator: it shares the
## front-end (`core/context`: the `CodeGen` state, the Leng type/lvalue
## analysis) and the (arch-neutral) register allocator with the AArch64 backend,
## and emits System V / Linux asm-NIF that `nifasm` assembles+links to an ELF
## executable. Process exit is lowered to the Linux `exit` syscall (rax=60), so
## the produced binaries run without libc.
##
## v0 scope (mirrors arkham's AArch64 v1): integer/pointer scalars held in
## registers, arithmetic / bitops, `while`, comparisons, and a `main` that
## `exit`s. Floats, aggregates, memory lvalues, parameters, `if`/`case`, div/mod
## and shifts `raiseAssert` for now.

import std / envvars
import std / syncio
import std / [assertions, tables, sets, os, strutils, sequtils, algorithm]
import nifcore, nifcdecl, lengaa
import "../core" / [asmslots, machinedesc, analyser, planner, programs, asmbuf,
                    stress, context, diag, typeutil, constdata,
                    mirrors, temps, exprpred, abi, divmagic]
import "../core/typenav"
import platform
export typenav   # SymCat / SymInfo / getType / exprSlot; re-exported so the
                 # backends' `g.lookupSym(...).cat` keeps resolving
import "../core/regbind"
export regbind   # the emitter's register-binding state (`g.rb`) — the single
                 # owner of reg<->name bindings, see regbind.nim
import machine as machine_x64
import emit, mem, aggr

include compat2   # getOrQuit on host Nim

let x64MachineA* = stressed(x64Machine)
  ## The machine arkham allocates against: `x64Machine` itself, unless the
  ## `-d:arkhamStress` shrink is armed (see `stress.nim`). A module-level `let`
  ## so the environment is read and the pools rebuilt once, not per proc.

# ── SSE / floating-point scratch pool + emit helpers ─────────────────────────
# x86-64 floats live in xmm0..xmm15 (the FReg slots F0..F15). The register operand
# is always `(xmmN)`; the precision is carried by the instruction tag (movss vs
# movsd, addss vs addsd, …), unlike AArch64 where `(sN)`/`(dN)` encode it.

# A spilled float scalar lives in an `(s) (f N)` stack slot (x64 has no callee-
# saved xmm registers, so a float that must survive a call has nowhere else to
# go). It is loaded/stored with movss/movsd against `(mem (rsp) name)`.
# ── low-level emit helpers ───────────────────────────────────────────────────


proc emSyscall*(g: var CodeGen) = g.ab.keyword SyscallX64

# ── expressions ──────────────────────────────────────────────────────────────

# value-core emitters (defined far below) used by the shared memory-move helpers
# (`scalarMemMov`/`floatMemMov`) to emit a folded access chain:
proc prematLval*(g: var CodeGen; c: Cursor; asBase = false; hint = NoReg;
                 foldDisp = false)
# ── fused value core (step 3): decide-and-emit overloads ─────────────────────
# These carry the destination as a threaded parameter (constraint in, resolved
# location out); every register decision is made inline at the point of
# emission.
proc emitValue*(g: var CodeGen; c: Cursor; dest: var Location)
proc emitBin*(g: var CodeGen; c: Cursor; dest: var Location)
proc emitDivMod(g: var CodeGen; c: Cursor; dest: var Location)
proc emitCondValue*(g: var CodeGen; c: Cursor; dest: var Location)
proc emitCond*(g: var CodeGen; c: Cursor; toLabel: SymId; whenTrue: bool)
proc emitScalarCmp*(g: var CodeGen; aC0, bC0: Cursor; ek: LengExpr;
                    whenTrue: bool): X64Inst
proc emitMemLoad*(g: var CodeGen; c: Cursor; dest: var Location; late = false)
proc emitAddr*(g: var CodeGen; c: Cursor; dest: var Location)
proc emitLvalAddr*(g: var CodeGen; lv: Cursor; aslot: AsmSlot; dest: var Location)
proc emitCast*(g: var CodeGen; c: Cursor; dest: var Location)
proc emitCall*(g: var CodeGen; c: Cursor; dest: var Location; hiddenPtr = false;
               tail = false)
proc emitInstr*(g: var CodeGen; c: Cursor; dest: var Location)
proc emitMemInstr*(g: var CodeGen; c: Cursor; op: IntrinsicOp; dest: var Location)
proc emitFValue*(g: var CodeGen; c: Cursor; dest: var Location)

proc fregOperand(g: var CodeGen; v: Location; bits: int; what: string;
                 avoid = NoFReg): FReg =
  ## The register holding the float operand `v`. With the pool dry (`takeFTmp`) it is
  ## an `eftmp` slot, loaded into a staging register here. End it with `freeFOperand`.
  if v.kind == InFReg: return v.f
  result = g.pickFStagingSealed(what, avoid)
  g.bindFTmp(result)
  g.emFloatScalarLoad(result, v.name, bits)

proc freeFOperand(g: var CodeGen; v: Location; f: FReg) =
  if v.kind != InFReg:
    g.unbindFTmp(f)
    g.rb.unsealF f
  g.freeVal(v)

# ── named local variables (nifasm type-checks them; raw scratch stays `(reg)`) ─

when not defined(arkhamNoNarrowHomes):
  let nhFilter = getEnv("ARKHAM_NH", "*")
    ## `ARKHAM_NH`: "*" (default) = the narrow-home filter everywhere; "-" = nowhere;
    ## otherwise a comma-separated allowlist of proc asm-names. The bisect driver
    ## halves the list until one proc alone reproduces the crash.
  proc nhEnabledFor*(name: string): bool =
    if nhFilter == "*": return true
    if nhFilter == "-": return false
    for it in nhFilter.split(','):
      if it == name: return true
    false

# ── bindings across a DIVERGING call ────────────────────────────────────────
# A `(attr "noreturn")` callee never comes back, so the statement after its call is
# reached only by a branch that jumped OVER the whole `(prepare …)` — at which point
# every register still holds what it held before. Nothing has to survive the call;
# what has to survive is the NAME. `rb` is linear and cannot say "not this path", so
# the `(kill nm)`s the marshalling must emit (nifasm rejects a raw write to a bound
# register) erase names that are still live, and the reads after fall back to raw
# `(reg)` operands nothing can check. Snapshot, then re-establish.

# ── stack-slot declarations + memory operands (x86 addressing) ───────────────
# nifasm keeps field names / element types, so a memory operand stays symbolic:
#  * a spilled/address-taken scalar or aggregate is a `(var :name (s) T)` slot,
#    addressed `(mem (rsp) name)` / `(mem (dot (rsp) name field))`;
#  * a pointer in a register is dereferenced `(mem reg)`.
# Storing an immediate to memory is unimplemented in nifasm, so callers
# materialize the value into a register first.

# ── store forwarding: writing and reading the mirror map ────────────────────
# The map, its invalidation rules and the two safety predicates live in
# regbind.nim / mirrors.nim; these are the two doors the x86-64 emitter
# uses them through.

proc winTvarPtr(g: var CodeGen; loc: Location; what: string): Reg =
  ## `&threadvar` in a staging register, typed `(ptr T)` so the `(mem p)` deref
  ## carries the thread-local's PRECISE type (nifasm is strict — same reason the
  ## `Glob` arms below type their address temp).
  ##
  ## Windows only, and unconditional there: a PE thread-local has no folded
  ## segment form. The loader puts each thread's block where it likes and records
  ## the address in the TEB, so every access materialises it (`emTvarAddr`).
  ## nifasm REFUSES the `fs:[off]` operand on win_x64, so a site that forgets this
  ## fails to assemble instead of reading an unrelated address.
  var pSlot = ScalarSlot
  if not cursorIsNil(loc.typ.typ):
    pSlot = typeToSlot(g.prog.ptrTypeOf(loc.typ.typ))
  result = g.pickStagingSealed(what, pSlot)
  # `pSlot` is what the deref below wants, and it is what comes back out:
  # `emTvarAddr` stages its block walk through this register under a raw-address
  # type, then restores the binding it was handed. This used to re-establish
  # `pSlot` itself, which read as "only this caller needs it" — the site that
  # forgot to is what #157 shipped with.
  g.emTvarAddr(result, loc.name)

proc winTvarMov(g: var CodeGen; loc: Location; reg: Reg; load: bool) =
  ## A thread-local GPR scalar access on Windows: address, then deref.
  let p = g.winTvarPtr(loc, (if load: "a thread-local load address"
                             else: "a thread-local store address"))
  if load:
    g.ab.tree MovX64:
      g.emReg reg
      g.ab.tree MemX: g.emReg p
  else:
    g.ab.tree MovX64:
      g.ab.tree MemX: g.emReg p
      g.emReg reg
  g.giveBack p

proc prematLoad(g: var CodeGen; c: Cursor; dest: Reg) =
  ## `prematLval` for a load of `c` into `dest`: until the `mov` overwrites it, `dest`
  ## may hold part of the address (`reloadMemBase`). Its binding is the value's again
  ## when this returns.
  let bound = g.rb.boundName(dest)
  let isTemp = g.rb.isBoundTemp(dest)
  let typ = if isTemp: g.tmpBindTyp.getOrQuit(dest) else: ScalarSlot
  g.prematLval(c, hint = dest, foldDisp = true)
  if isTemp and g.rb.boundName(dest) != bound: g.bindTemp(dest, typ)

proc scalarMemMov(g: var CodeGen; loc: Location; reg: Reg; load: bool) =
  ## The one GPR scalar memory move over every lvalue kind, both directions:
  ## `load` → `reg ← <loc>`; else `<loc> ← reg`. Load and store are mirror images
  ## — the value register and the memory operand swap order in the `(mov …)` — apart
  ## from `Glob`, which folds its address into the access where it can (`(gload …)`/
  ## `(gstore …)`, no scratch at all) and otherwise has to materialize the address
  ## first: a store must stage that address in a SEPARATE register, since `reg` still
  ## holds the value being stored, while a load can fall back to staging it in `reg`
  ## itself. See the branch.
  case loc.kind
  of InReg:
    if load: g.movReg(reg, loc.r) else: g.movReg(loc.r, reg)
  of Tvar:
    if g.prog.windows:                            # no folded form — see `winTvarPtr`
      g.winTvarMov(loc, reg, load)
    else:                                         # nifasm resolves a tvar to FS:[off]
      g.ab.tree MovX64:
        if load: (g.emReg reg; g.ab.sym loc.name)
        else:    (g.ab.sym loc.name; g.emReg reg)
  of Glob:
    if g.globalFoldsIntoAccess(loc.name, load, reg):
      # The address folds INTO the access: one RIP-relative `mov` instead of an
      # `(lea T &g)` and a `(mov D (mem T))`, and no staging register at all — which
      # is the half that matters inside an address computation that has already spent
      # every scratch it has. nifasm sizes and extends the access from the gvar's own
      # declared type, exactly as the `(mem …)` form did.
      g.ab.tree (if load: GloadX64 else: GstoreX64):
        g.emReg reg
        g.ab.sym g.prog.gvarRefName(loc.name)
      return
    if load:                                       # &g into a typed staging temp, then deref
      # The address temp is `(ptr <globalType>)` so the `(mem p)` deref yields the
      # global's PRECISE type. Mirror of the store branch below, and the form to prefer:
      # `reg` keeps one binding for the whole step.
      var pSlot = ScalarSlot
      if not cursorIsNil(loc.typ.typ):
        pSlot = typeToSlot(g.prog.ptrTypeOf(loc.typ.typ))
      var p = g.pickStagingScratch()
      if p == NoReg and g.rb.isBoundTemp(reg):
        # NOTHING free — and this step must not be the one that fails, because it is
        # reached from inside an address computation that already owns every staging
        # register (`-d:danger` `toDecimal64`: an `(at <global> <expr>)` whose base
        # address is staged and whose index reads a second global). So drop the demand
        # to ZERO extra registers instead of hunting for one, per design.md's "keep
        # each step's demand inside that budget".
        #
        # `reg` is the LOAD's destination: whatever it holds is dead, so it can carry
        # the address for the two instructions before the value lands in it. The
        # pointer level that costs — nifasm would deref a `(ptr T)`-bound `reg` to `T`
        # while the destination wants `T` — is supplied by the `(cast (aptr T) …)` the
        # element operand already wraps its address register in, which reads `reg`
        # whatever its binding says. So `reg` is bound as a raw address across the
        # `lea` and as the value's own type across the `mov`; both rebinds are
        # zero machine code.
        g.releaseStaleName(reg)
        g.bindTemp(reg, AddrSlot)                  # a raw `(u 64)` address for the lea
        g.emGlobalAddr(reg, loc.name)
        g.releaseStaleName(reg)
        g.bindTemp(reg, loc.typ)                   # the value's own type for the mov
        g.ab.tree MovX64:
          g.emReg reg
          if cursorIsNil(loc.typ.typ): g.emWordThroughPtr(reg, 0)
          else: g.emPtrElemMem(reg, loc.typ.typ, 0)
      else:
        p = g.pickStagingSealed("a global load address", pSlot)
        g.emGlobalAddr(p, loc.name)
        g.ab.tree MovX64:
          g.emReg reg
          g.ab.tree MemX: g.emReg p
        g.giveBack p
    else:                                          # &g into a staging temp, then store
      # Type the address temp as `(ptr <globalType>)` so the `(mem p)` deref carries
      # the global's PRECISE type — a store of a typed pointer value into a pointer
      # global would otherwise mismatch a generic `(i 64)` mem (nifasm is strict).
      var pSlot = ScalarSlot
      if not cursorIsNil(loc.typ.typ):
        pSlot = typeToSlot(g.prog.ptrTypeOf(loc.typ.typ))
      let p = g.pickStagingSealed("a global store address", pSlot)
      g.emGlobalAddr(p, loc.name)
      g.ab.tree MovX64:
        g.ab.tree MemX: g.emReg p
        g.emReg reg
      g.giveBack p
  of NamedStack:                                  # spilled scalar / synthetic spill slot
    g.ab.tree MovX64:
      if load: (g.emReg reg; g.emStackMem(loc.name))
      else:    (g.emStackMem(loc.name); g.emReg reg)
  of Mem:
    let wr = g.pairFieldReg(loc.cur)
    if wr != NoReg:
      if load:
        if wr != reg: g.movReg(reg, wr)
      else:
        if wr != reg: g.movReg(wr, reg)
      return
    # A folded access chain: materialize the embedded base/index values (statements
    # BEFORE the consuming `mov`), emit the chain as one nifasm address operand,
    # then release the address temps — the value-core lvalue machinery.
    if load: g.prematLoad(loc.cur, reg)
    else: g.prematLval(loc.cur, foldDisp = true)
    g.ab.tree MovX64:
      if load:
        g.emReg reg
        g.emMemLval(loc.cur)
      else:
        g.emMemLval(loc.cur)
        g.emReg reg
    g.unbindLvalTemps(loc.cur)
  else: raiseAssert "arkham x64: scalarMemMov on location kind " & $loc.kind

proc emitLoadLoc*(g: var CodeGen; loc: Location; dest: Reg) =
  ## `dest ← <scalar Location>` (the one scalar load, over every lvalue kind).
  g.scalarMemMov(loc, dest, load = true)

proc emitStoreLoc*(g: var CodeGen; loc: Location; src: Reg) =
  ## `<scalar Location> ← src` (GPR). The store counterpart of `emitLoadLoc`.
  ##
  ## THE invalidation point for a store: whatever mirrored this slot's old value
  ## is stale from here on. It sits at the lowest level on purpose — every scalar
  ## store funnels through here, so no store path can forget it. (A store to a
  ## COMPUTED lvalue cannot invalidate anything else: only an address-taken local
  ## can be reached that way, and those are never mirrored — see `mayMirror`.)
  if loc.kind == NamedStack: g.killMirrorsOf loc.name
  g.scalarMemMov(loc, src, load = false)

proc floatMemMov(g: var CodeGen; loc: Location; reg: FReg; bits: int; load: bool) =
  ## The one SIMD scalar memory move, both directions: `load` → `reg ← <loc>`; else
  ## `<loc> ← reg`. The float twin of `scalarMemMov`; floats occur only as InFReg /
  ## NamedStack / Mem (no Tvar/Glob), and the `Mem` arm is the mirror-image swap.
  case loc.kind
  of InFReg:
    if load: g.fmovF(reg, loc.f, bits) else: g.fmovF(loc.f, reg, bits)
  of NamedStack:
    if load: g.emFloatScalarLoad(reg, loc.name, bits)
    else:    g.emFloatScalarStore(loc.name, reg, bits)
  of Tvar:
    let op = fmovInst(bits)
    if g.prog.windows:                            # no folded form — see `winTvarPtr`
      let p = g.winTvarPtr(loc, "a thread-local float address")
      if load:
        g.ab.tree op:
          g.emFReg reg
          g.ab.tree MemX: g.emReg p
      else:
        g.ab.tree op:
          g.ab.tree MemX: g.emReg p
          g.emFReg reg
      g.giveBack p
    else:                                         # nifasm resolves a tvar to FS:[off]
      g.ab.tree op:
        if load: (g.emFReg reg; g.ab.sym loc.name)
        else:    (g.ab.sym loc.name; g.emFReg reg)
  of Glob:
    # &g into a typed staging GPR, then movss/movsd through it. The address temp is
    # `(ptr <floatType>)` so the `(mem p)` deref yields the float's precise width.
    var pSlot = ScalarSlot
    if not cursorIsNil(loc.typ.typ):
      pSlot = typeToSlot(g.prog.ptrTypeOf(loc.typ.typ))
    let p = g.pickStagingSealed("a global float address", pSlot)
    g.emGlobalAddr(p, loc.name)
    let op = fmovInst(bits)
    g.ab.tree op:
      if load:
        g.emFReg reg
        g.ab.tree MemX: g.emReg p
      else:
        g.ab.tree MemX: g.emReg p
        g.emFReg reg
    g.giveBack p
  of Mem:
    let op = fmovInst(bits)
    g.prematLval(loc.cur, foldDisp = true)
    g.ab.tree op:
      if load:
        g.emFReg reg
        g.emMemLval(loc.cur)
      else:
        g.emMemLval(loc.cur)
        g.emFReg reg
    g.unbindLvalTemps(loc.cur)
  else: raiseAssert "arkham x64: floatMemMov on location kind " & $loc.kind

proc emitStoreFLoc(g: var CodeGen; loc: Location; src: FReg; bits: int) =
  ## `<float Location> ← src`.
  if loc.kind == NamedStack: g.killMirrorsOf loc.name   # see `emitStoreLoc`
  g.floatMemMov(loc, src, bits, load = false)

# MODEL: the `pickStaging` action in proofs/arkham_bindings.tla — only ever returns a
# register with no live owner (the `Free` guard); staging on an occupied reg breaks
# NoSharedRegister. Change this ⇒ re-check that action.
# ── fused value core: emit-time destination protocol (step 3) ────────────────
# The merged emitter decides registers at the point of emission: `dest` flows
# down as a constraint (dontCare / needsReg / regOrImm / a fixed location) and
# comes back resolved — vmgen's dest threading. The temp lifecycle keeps the
# LAZY-BIND convention the emitter bodies already follow: `takeTmp` RESERVES a
# register (the `pickedRegs` flag makes it invisible to every freeness filter,
# so a nested pick can't steal a reserved accumulator), and the consumer binds
# it (`bindTemp`, which emits the `(rebind …)`) only when it materializes a
# value into it — exactly the allocator's reserve→(bind…unbind)→release shape,
# so the ported decision code keeps its structure and the serial staging-
# bridge reuse of deep spill chains keeps working. `freeVal` releases: clears
# the pick flag and unbinds if bound. An exhausted pool mints an `etmpN.0`
# spill slot (declared by the prologue, which the body-buffer model writes
# after the body), keeping temp allocation total.

# ── conditions / branches ────────────────────────────────────────────────────

# Linux syscalls are recognised in `programs.collect` (the `LinuxSyscalls` table)
# and emitted as `(syproc …)` declarations whose proctype puts args in the syscall
# ABI registers (arg4 → r10, not the C ABI's rcx) and declares the kernel's
# clobbers (rcx, r11). A call site then uses the ordinary declarative `(prepare …)`
# path with a `(syscall)` marker — see `emitSyproc` and `emitCall`.

# ── the atomic rows (`{.intrinsic: "AtomicX".}` → x86 lock-prefixed sequences) ──
# x86-64 has a strong memory model: a plain aligned `mov` is already an atomic
# load/store, `xchg` with memory is implicitly locked, and an RMW that returns the
# old value uses `lock xadd` / a `lock cmpxchg` retry loop. The memory-order
# operands are not evaluated at all (see `evaluatedOperands`): every sequence here
# is at least acquire/release, which satisfies whichever order was asked for.
#
# An atomic arrives as `(instr …)`, so its operands are wherever the ALLOCATOR put
# them and the sequence must not assume an ABI. The only registers it takes for
# itself are `rax` — architecturally required as `cmpxchg`'s comparand — and `r11`,
# the reserved staging bridge, as the working register; which of the two a given row
# claims is `atomicRegClaims`. That claim is ENFORCED by a seal `emitInstr` holds
# across the operand picks: it used to rest on "the allocator never hands those out",
# which is true of the pools and false of `takeInstrReg`'s staging fallback.
# The `work` register removes every aliasing question among the operands themselves —
# the caller's `p`, `val` and destination registers may coincide freely, because the
# sequence reads them and writes only its own.

# ── mem* intrinsics: inline byte loops (no libc) ─────────────────────────────
# memcpy/memmove/memset/memcmp masquerade as importc calls (see programs.collect).
# arkham has no C runtime, so each lowers inline. Sizes are runtime values; the
# result lands in RAX (memcpy/memmove/memset return dest, memcmp the first byte
# difference). Unlike the AArch64 backend these can't use the 2-register scratch
# pool (it can't hold dst+src+n+i+b at once), so they evaluate operands into
# fixed caller-saved registers (rdi/rsi/rdx/rcx/r8): free scratch since a mem*
# sequence contains no calls.
#
# memcpy splits on size: n < 64 is a qword loop + byte tail (no 8-byte overrun),
# n ≥ 64 is `rep movsq`/`rep movsb`. A compile-time n ≤ 64 unrolls instead.
# `rep` startup dominates the bif writer's tens of thousands of 1–7 byte copies.

# ── by-value aggregate marshalling (SysV) ────────────────────────────────────
# A ≤16-byte aggregate of full 8-byte fields travels in 1–2 GPRs (word i ↔ the
# field at byte offset 8·i); a >16-byte aggregate is passed/returned by reference
# (a pointer). This is self-consistent arkham↔arkham — NOT strict SysV, which
# would pass a >16B argument as a stack copy (MEMORY class) and return it via a
# hidden pointer in the first integer arg. A ≤16B result travels in rax:rdx.

# ── stack frame: callee-saved save/restore + incoming stack parameters ───────
# x86-64 has no pair store, so each used callee-saved GPR is a single `push`/`pop`.
# Frames are needed when the proc uses a callee-saved register (for a cross-call
# local or a stack-param home). Saved registers stay RAW (`(rbx)`), never named
# locals, so the epilogue can pop them without nifasm's bound-register guard.

# ── thread-local storage ─────────────────────────────────────────────────────
# nifasm accesses an x86-64 thread-local as `FS:[off]` (it resolves a tvar symbol
# to a displacement-only FS-segment memory operand). nifasm (the linker) owns the
# unified per-thread block `arkham.tls.0` across all bundled modules and points FS
# at it via `arch_prctl(ARCH_SET_FS, &block)` in the entry prologue it synthesizes;
# arkham only references the block for `&tvar`. The block is `.bss`, so a literal
# initializer is baked into its image bytes (nifasm's `allocTlsSlotX64`) — nothing
# runs before `main` that could store one.


# ── value core: shared helpers of the fused emitter ──────────────────────────
# Single-pass: every register decision is made inline at the point of emission
# (dest threading); `g.plan` carries only the decl-only pre-pass (param/local
# homes) plus the emitter-private `locs`/`aux` memo the fused lvalue walk
# writes. Every proc body is emitted through `genProc` → `emitProcBody`.

proc place*(g: var CodeGen; src: Location; dest: Reg) =
  ## Materialize `src` into register `dest` (no-op when it is already there).
  ##
  ## `dest` is about to be WRITTEN, so whatever it mirrored is stale — and a
  ## memory `src` may still be in a register, which turns the load into a move.
  ## Both are the same one-line consultation of the map; the invalidation is the
  ## half that is not optional.
  let s = g.forwardOf(src)
  if s.kind == InReg and s.r == dest: (g.killMirror(dest); return)  # already there
  g.killMirror(dest)
  case s.kind
  of InReg: (if s.r != dest: g.movReg(dest, s.r))
  of Imm: g.placeImm(dest, s)
  of NamedStack, Mem, Glob, Tvar: g.emitLoadLoc(s, dest)
  else: raiseAssert "arkham x64n: place src " & $s.kind

proc aggrAddrInto*(g: var CodeGen; lv: Cursor; dest: Reg; aslot: AsmSlot; doBind: bool)
proc genConstr*(g: var CodeGen; c: Cursor; dst: Location)
proc genStore*(g: var CodeGen; rhs: Cursor; dst: Location)
proc genAggrInPlace*(g: var CodeGen; c: Cursor; p: Reg)
proc binMemLval(g: var CodeGen; op: X64Inst; dest: Reg; c: Cursor)

proc aggrArgSource(g: var CodeGen; a: Cursor; tcur: Cursor; tn: SymId):
                  (SymId, Reg, bool) =
  ## Reach the bytes of a NON-LVALUE aggregate call argument `a` of nominal type `tn`,
  ## and describe where they are as `(home, ptrReg, isTvar)`: a named stack slot
  ## (`home`), a pointer already in a register (`ptrReg` — a >16B by-ref param), or a
  ## module-level symbol read through its address (both empty/`NoReg`; `isTvar` picks
  ## FS-relative over RIP-relative). An `(oconstr …)`/`(aconstr …)` is BUILT here into a
  ## synthetic slot and reported as that `home`. Shared by the register-passed and the
  ## stack-passed marshalling in `emitCallInner` — only the destination differs.
  var home = NoSymId
  var ptrReg = NoReg
  var isTvar = false
  if a.kind == Symbol:
    let sloc = g.plan.locationOfSym(a.symId, cursorToPosition(g.buf[], a))
    if sloc.kind in {NamedStack, StackPtr}:
      # By NAME either way: the readers (`transferAggrWords`, `aggrSrcEnd`,
      # `emAggrSrcAddr`, `genAggrCopy`) re-ask the home and load the pointer for a
      # `StackPtr` — this only has to not lose the symbol.
      home = a.symId
    elif sloc.kind == InRegPair:
      home = a.symId                           # structToRegs reads the pair from the name
    elif sloc.kind == InReg:
      ptrReg = sloc.r                             # a >16B by-ref param: its pointer is already in a reg
    elif g.lookupSym(a.symId).cat == scGlobal:
      discard                                     # a global: read through &global (home == "")
    elif g.lookupSym(a.symId).cat == scTvar:
      isTvar = true                               # a thread-local: read through &threadvar
    else:
      raiseAssert "arkham x64: aggregate symbol arg neither local nor global: " & g.spelling(a.symId) &
        " (locKind=" & $sloc.kind & ")"
  else:                                           # oconstr/aconstr: build into a temp
    let pos = cursorToPosition(g.buf[], a)
    home = g.lengSym(synth("aggtmp") & $pos & ".0")
    g.emTypedStackVar(home, tcur)
    g.varType[home] = tn
    g.genStore(a, namedStackLoc(home, g.exprSlot(a)))
  (home, ptrReg, isTvar)

proc binFold(g: var CodeGen; op: X64Inst; dest: Reg; loc: Location; opCur: Cursor) =
  ## `dest op= <memory operand>` (a `NamedStack` slot or a `Mem` access chain `opCur`),
  ## EXCEPT a sub-8-byte field: it has no 64-bit ALU memory form (`add r64, m32` doesn't
  ## exist, and a folded 64-bit read would over-read the field). Such a field is loaded
  ## through a staging reg first — the sized `mov` sign/zero-extends it to the full
  ## 64-bit register — then `op dest, reg`.
  if g.exprSlot(opCur).size < 8:
    # `dest` already holds the other operand (the accumulator); the staging reg that
    # receives the sized load must NOT be `dest`, or the load clobbers it and the
    # `op dest, s` degenerates to `op dest, dest` — dropping this operand (the set
    # membership `setbyte and (1 shl bit)` miscompiled to `setbyte and setbyte`).
    # The sub-width operand is sign/zero-extended into a full 64-bit register by the
    # sized load below, so bind the staging reg to the WIDE type of the operand's
    # class (a char/uint → `(u 64)`, a signed int → `(i 64)`).
    # The staging pick comes AFTER the address is materialized: `prematLval`
    # needs registers of its own (a spilled address chain stages through
    # `produceIntoMem`), and a pick held across it is one register the chain
    # cannot have — the pick-before-use ordering that ran `semBodyCheckBody`
    # dry. The rebind only has to precede the `mov` that uses `s`.
    let wide = AsmSlot(cls: g.exprSlot(opCur).cls, size: 8, align: 8)
    if loc.kind == NamedStack:
      let s = g.pickStagingSealed("a sub-width operand", wide, avoid = dest)
      g.emitLoadLoc(loc, s)                       # sized load → sign/zero-extended
      g.binReg(op, dest, s)
      g.giveBack s
    else:                                         # Mem: load via the lvalue (premat base)
      g.prematLval(opCur, foldDisp = true)
      var s = g.pickStagingScratch(avoid = dest)
      if s != NoReg:
        g.plan.seal s
        g.bindTemp(s, wide)
        g.stagingNote(s, "a sub-width operand")
        g.ab.tree MovX64: (g.emReg s; g.emMemLval(opCur))
        g.unbindLvalTemps(opCur)
        g.binReg(op, dest, s)
        g.giveBack s
      else:
        # Nothing free, because the premat just took the last register for the
        # global's address or a spilled pointer. That address is dead as soon as the `mov` below has
        # read it, so let its register BE the destination — the zero-extra-demand
        # trick `emitLoadLoc` already uses for a global scalar. `-d:danger`
        # `parseBiggestFloat` tests a `set[char]` held in a `const` with every
        # other register live, and hunting for a spare one is not an option here
        # (design.md: the emitter has no spiller, so each step's demand must fit).
        s = g.takeLvalReg(opCur)
        if s == NoReg or s == dest:
          raiseAssert "arkham x64n: no staging register for a sub-width operand" &
                      " in proc " & g.curProcName & g.stagingCensus(dest)
        # Bound as the VALUE's type across the `mov`: the address side reads `s`
        # through the `(cast (ptr T) …)` `emLvalAddr` wraps a global base in, so
        # it does not care what the binding says.
        g.bindTemp(s, wide)
        g.ab.tree MovX64: (g.emReg s; g.emMemLval(opCur))
        g.unbindLvalTemps(opCur)
        g.binReg(op, dest, s)
        g.giveBack s
  elif loc.kind == NamedStack:
    g.binMem(op, dest, loc)
  else:
    g.binMemLval(op, dest, opCur)

proc emitMemIntrin*(g: var CodeGen; argCurs: seq[Cursor]; builtin: string;
                    locOps = 0) =
  ## Value-core `mem*` intrinsic: allocCall placed the 3 args in rdi/rsi/rdx (a
  ## normal int-arg call), so just emit them, bind the loop scratch (rsi/rdx/rcx),
  ## and run the shared inline loop. Result → rax (moved to its home by emitCall).
  ##
  ## A compile-time memcpy size of 0..64 bytes unrolls into sized `mov`s (no
  ## `rep`, no 8-byte overrun of a 7-byte dest such as the string prefix cache).
  let s = AsmSlot(cls: AInt, size: 8, align: 8)
  var unroll = false
  var nUnroll = 0'i64
  if builtin == "memcpy" and argCurs.len >= 3:
    let (ok, n) = g.tryConstFold(argCurs[2])
    if ok and n >= 0 and n <= 64:
      unroll = true
      nUnroll = n
  let nArgs = if unroll: 2 else: min(3, argCurs.len)
  # Each argument register is SEALED once it holds its value: the next
  # argument may need a scratch register of its own (`&p[i]` stages the index),
  # and an unsealed rdi is as good a pick as any — which overwrote the
  # destination pointer with the index, the first time an operand was more than
  # a leaf (shoggoth's `(memcpy …)` for a copy loop).
  var placed: set[Reg] = {}
  for idx in 0 ..< nArgs:
    var aD = regLoc(g.md.intArgRegs[idx], s)
    g.releaseArgDest(aD.r, (if argCurs[idx].kind == Symbol: argCurs[idx].symId else: NoSymId))
    if idx < locOps and not (argCurs[idx].kind == TagLit and argCurs[idx].exprKind == HaddrC):
      g.emitLvalAddr(argCurs[idx], AddrSlot, aD)  # a block-memory row's bare location
    else:
      g.emitValue(argCurs[idx], aD)             # → rdi / rsi / rdx
    g.rb.sealAccum aD.r
    placed.incl aD.r
  g.rb.unsealAccums placed
  # rdi (dest ptr) and rax (result/byte) are used RAW by the inline loop; a call-free
  # local the allocator homed in one of them leaves a stale typed name that `emReg`
  # would emit. Kill it so the loop sees raw registers (rsi/rdx/rcx get fresh temps).
  g.releaseStaleName(RDI); g.releaseStaleName(RAX)
  if unroll:
    if nUnroll > 0:
      g.copyAggr(RDI, RSI, int(nUnroll), RAX)
    g.movReg(RAX, RDI)
  else:
    g.bindTemp(RSI, s); g.bindTemp(RDX, s); g.bindTemp(RCX, s)
    g.genMemIntrinBody(builtin)

proc atomicValueIsImm(loc: Location): bool {.inline.} = loc.kind == Imm

proc emitBitBuiltin(g: var CodeGen; argCurs: seq[Cursor]; builtin: string) =
  ## Value-core GCC bit builtin: the single integer argument goes to rdi (a
  ## normal int-arg call), then the inline scan. Result → rax (moved to its
  ## home by emitCall). The legacy twin is `genBitBuiltin`.
  var aD = regLoc(RDI, AsmSlot(cls: AInt, size: 8, align: 8))
  g.releaseArgDest(aD.r, (if argCurs[0].kind == Symbol: argCurs[0].symId else: NoSymId))
  g.emitValue(argCurs[0], aD)                         # → rdi
  let ar = RDI
  case builtin
  of "__builtin_ctzll", "__builtin_ctz":
    # count trailing zeros == index of the least-significant set bit == BSF.
    # (x == 0 is UB in C and never reached: nimony callers guard the zero case.)
    g.ab.tree BsfX64: (g.emReg RAX; g.emReg ar)
  of "__builtin_bswap64":
    # reverse all 8 bytes: move the arg into rax, BSWAP it in place (64-bit).
    g.movReg(RAX, ar)
    g.ab.tree BswapX64: (g.emReg RAX; g.ab.intLit 64)
  of "__builtin_bswap32":
    g.movReg(RAX, ar)
    g.ab.tree BswapX64: (g.emReg RAX; g.ab.intLit 32)
  of "__builtin_bswap16":
    # x86 BSWAP r16 is undefined; reverse as a 32-bit bswap then take the high half
    # back down (the two low bytes end up swapped in bits 0..15).
    g.movReg(RAX, ar)
    g.ab.tree BswapX64: (g.emReg RAX; g.ab.intLit 32)
    g.ab.tree ShrX64: (g.emReg RAX; g.ab.intLit 16)
  of "__builtin_popcountll":
    g.ab.tree PopcntX64: (g.emReg RAX; g.emReg ar; g.ab.intLit 64)
  of "__builtin_popcount":
    g.ab.tree PopcntX64: (g.emReg RAX; g.emReg ar; g.ab.intLit 32)
  of "__builtin_clzll", "__builtin_clz":
    # BSR gives the index of the highest set bit; CLZ is (W-1) - BSR, which for
    # a power-of-two W is BSR xor (W-1). The same lowering as ClzOp, including
    # the C `x == 0` undefined case.
    let bits = if builtin == "__builtin_clzll": 64 else: 32
    g.ab.tree BsrX64: (g.emReg RAX; g.emReg ar)
    g.ab.tree XorX64: (g.emReg RAX; g.ab.intLit(bits - 1))
  else:
    raiseAssert "arkham x64n: bit builtin not yet implemented: " & builtin

proc produceIntoMem*(g: var CodeGen; c: Cursor; dst: Location) =
  ## Totality bridge of the FUSED core: `dst` is an `(s)` spill slot (`etmpN.0`,
  ## minted when `takeTmp` found the pools dry). Materialize the value into a
  ## transient staging register — the reserved bridge guarantees one is always
  ## free — then store it to the slot. No `locs` override: the fused
  ## `emitValue` takes the destination as a parameter, so the recursion simply
  ## passes the bound staging register.
  g.bridgeStep("a produce-into-memory", bdTwoInRegs)
  block:
    let ti = g.transparentCastInner(c, dst)
    if ti.hit:
      var d = dst                        # the inner produces into the shared slot
      g.emitValue(ti.inner, d)
      return
  when defined(arkhamDbgSpill):
    stderr.writeLine "DBG produceIntoMem slot=" & g.spelling(dst.name)
  if c.kind == TagLit and c.exprKind in {DerefC, DotC, AtC, PatC} and
     lvalHasComputedPart(c):
    # A LOAD into the slot whose ADDRESS is itself computed: the address must be
    # materialized before any transfer register is needed, and the address
    # registers die with the `(mem …)` tree. Taking the transfer register up
    # front (below) would hold it across that materialization — one register per
    # level of a spilled address chain, which overruns the r10/r11 budget at
    # depth 3. See `emitMemLoad`'s `late`.
    #
    # An address with NO computed part takes the path below instead: there is no
    # recursion for `late` to protect, and the staging register taken up front is
    # the one a global base leas into (`globBase`), so the load costs ONE
    # register rather than two.
    var d = needsReg(dst.typ)
    g.emitMemLoad(c, d, late = true)
    g.emitStoreLoc(dst, d.r)
    # The staging register still holds what the slot now holds — keep it as a
    # mirror so the read this spill exists to serve costs no reload.
    if not g.releaseAsMirror(d.r, dst): g.giveBack d.r
    return
  # The staging reg is NOT bound/sealed across the recursion: a leaf/combine
  # binds it only when it materializes the value, so a deep right-nested
  # spilled chain reuses the SAME bridge register level-by-level — one
  # always-free bridge keeps produce-into total at ANY depth.
  # Statement position: nothing is half-emitted here, so `pickStaging` may fall
  let s = g.pickStaging("a produce-into-memory spill")
  var d = regLoc(s, dst.typ, isTemp = true)
  g.emitValue(c, d)
  # `s` carries the produced value into the spill store and MUST be a tracked
  # binding. A bin/combine producer already bound it; a LEAF (symbol/load/imm)
  # produced into a register does not — bind it here so `emitStoreLoc`'s
  # `emReg s` emits the checked name. `giveBack` unbinds.
  if not g.rb.isBoundTemp(s): g.bindTemp(s, dst.typ)
  g.emitStoreLoc(dst, s)                 # spill the produced value to its `(s)` slot
  if not g.releaseAsMirror(s, dst): g.giveBack s   # else: kept as a mirror, still bound

proc emitLeafImm*(g: var CodeGen; dest: var Location; natural: Location) =
  ## FUSED literal leaf: resolve the constraint against the immediate; a
  ## register destination gets it materialized (binding a fresh temp first —
  ## an already-bound temp, e.g. the produce staging, is left as is).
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
    g.movImm(dest.r, natural.ival)
  elif dest.kind == NamedStack and dest.spillTemp:
    # `needsReg` under a dry pool minted an etmp slot: the literal MUST be
    # stored into it (silently skipping it hands the consumer's reload
    # garbage) — through staging, like produceIntoMem.
    let s = g.pickStagingSealed("a literal spill", dest.typ)
    g.movImm(s, natural.ival)
    g.emitStoreLoc(dest, s)
    g.giveBack s

proc lhsMayDonate(g: CodeGen; c: Cursor): bool =
  ## Is `c` a binary operation whose left operand is a symbol read that `donates`
  ## lists? (Only a hint: `takeDying` decides at the read.)
  if c.kind != TagLit or not binArithOp(c)[1]: return false
  var cc = c
  inc cc                                          # past the tag
  skip cc                                         # the result type
  result = cc.kind == Symbol and g.plan.donates.hasKey(cursorToPosition(g.buf[], cc))

proc takeDying(g: var CodeGen; name: SymId; home: Location; pos: int): Location =
  ## The DONATION door (`mayDonate`): hand `name`'s home register to the consumer as
  ## its own temp. The name dies here (a `(rebind)`, no machine code) and the
  ## consumer's `freeVal` releases the register like any temp's, so every "the
  ## operand is a dead temp, compute in place" choice downstream — the two-operand
  ## RMW, the in-place conversion — applies to the local without knowing about it.
  ## Anything else returns `home`.
  result = home
  if not g.mayDonate(name, home, pos): return
  discard g.rb.takeBindingIf(home.r, name)
  # No `(kill name)`: the `(rebind …)` ends `name` in nifasm as well, and an explicit
  # kill would tell the peephole that the VALUE dies here (`deadAfter`). It does
  # not — it lives on under the temp's name — and the peephole then folded the
  # local's `(mov x 7)` into its first read and dropped the store this register
  # still needed (tests/nimony/sets/tsetbitops).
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
  ## FUSED decide-and-emit (vmgen dest threading): resolve `dest` — a
  ## constraint (dontCare / needsReg / regOrImm) or a fixed location — against
  ## `c`, emit the code that materializes the value there, and return the
  ## resolved location in `dest` for the consumer. An `Imm` / in-home leaf
  ## stays put (the consumer folds or reads it). Callers route float-typed
  ## values to `emitFValue`.
  g.bridgeStep("`emitValue`")
  if dest.kind == NamedStack and dest.spillTemp:
    g.produceIntoMem(c, dest)
    return
  # THE place dont-care destinations acquire a type. A caller that asks for "some
  # register" with a placeholder slot is not saying the value is an `(i 64)` — it is
  # saying it does not care WHERE the value goes. What the value IS, is `c`'s own
  # type, and every temp minted for this destination downstream binds from this
  # slot. Filling it here types them all at one site instead of at each mint, and
  # keeps a `(c 8)` a `(c 8)` instead of flattening it to the register's width.
  if dest.kind in {Undef, NeedsReg, RegOrImm} and cursorIsNil(dest.typ.typ):
    let s = g.exprSlot(c)
    if not cursorIsNil(s.typ) and s.cls notin {AFloat, AMem}:
      dest.typ = s
  let pos = cursorToPosition(g.buf[], c)          # for the keepovf no-fold guard
  case c.kind
  of IntLit: g.emitLeafImm(dest, immLoc(intVal(c), ScalarSlot))
  of UIntLit: g.emitLeafImm(dest, immLoc(cast[int64](uintVal(c)), ScalarSlot))
  of CharLit: g.emitLeafImm(dest, immLoc(int64(ord(charLit(c))), ScalarSlot))
  of Symbol:
    # THE read side of store forwarding: a value whose home is a stack slot may
    # still be sitting in the register that stored it there, and then this leaf
    # costs nothing at all (`resolveDest` folds it, or the load below turns into
    # a register move — or vanishes, when the accumulator IS that register).
    #
    # Which door depends on where the location GOES. An unconstrained `dest` is
    # returned to the caller, which may evaluate more code before consuming it,
    # so the register has to be handed over (`takeForwarded`, released by the
    # caller's `freeVal` like any temp). A FIXED destination is served by the
    # very next instruction, so the cheaper unowned read is enough — and it
    # leaves the mirror alive for the reads after this one.
    let symHome = g.plan.locationOfSym(c.symId, pos)
    let home = (if dest.kind notin {Undef, NeedsReg, RegOrImm}: g.forwardOf(symHome)
                elif symHome.kind == InReg: g.takeDying(c.symId, symHome, pos)
                else: g.takeForwarded(symHome))
    if home.kind != NoLoc:                        # a function-local: its (frozen) home
      g.resolveDest(dest, home)
      if dest.kind == NamedStack and dest.spillTemp:
        g.produceIntoMem(c, dest); return         # takeTmp went dry
      if dest.kind == InReg and dest.isTemp and home.kind == InReg and
         home.r == dest.r and g.rb.isMirror(dest.r):
        # The accumulator IS the register still mirroring this value — the load
        # is already done. Take the register over from the mirror (a `(rebind …)`,
        # zero machine code) because the consumer may now write it in place; a
        # mirror the consumer overwrites is the one way this map goes wrong.
        g.bindTemp(dest.r, dest.typ)
      if dest.kind == InReg and not (home.kind == InReg and home.r == dest.r):
        if dest.isTemp and not g.rb.isBoundTemp(dest.r): g.bindTemp(dest.r, dest.typ)
        if dest.isTemp and home.kind == InReg and isSubWidthIntSlot(dest.typ):
          # A REGISTER-homed local into a SUB-WIDTH temp: reinterpret through
          # `(cast …)` (zero machine code) — a plain mov would be a narrowing
          # move nifasm rejects; the real truncation is the consumer's extendTo.
          var tc = dest.typ.typ
          g.ab.tree MovX64:
            g.emReg dest.r
            g.ab.tree CastX:
              g.genTypeBody(tc)
              g.emReg home.r
        else:
          g.place(home, dest.r)
    else:
      g.forceRegDest(dest)
      if dest.kind == NamedStack and dest.spillTemp:
        g.produceIntoMem(c, dest); return
      let si = g.lookupSym(c.symId)
      if si.cat == scProc:                        # a proc as a value → its code pointer
        if dest.isTemp and not g.rb.isBoundTemp(dest.r): g.bindTemp(dest.r, dest.typ)
        g.ab.tree LeaX64: (g.emReg dest.r; g.ab.sym si.asmName)
      else:                                       # a module-level global / tvar: load it
        var cc = c
        let loc = g.asLoc(cc)
        if dest.isTemp and not g.rb.isBoundTemp(dest.r): g.bindTemp(dest.r, loc.typ)
        g.place(loc, dest.r)
  of StrLit:
    g.forceRegDest(dest)
    if dest.kind == NamedStack and dest.spillTemp:
      g.produceIntoMem(c, dest); return
    let nm = g.strLitBlob(strVal(c))
    if dest.isTemp and not g.rb.isBoundTemp(dest.r): g.bindTemp(dest.r, dest.typ)
    g.ab.tree LeaX64: (g.emReg dest.r; g.ab.sym nm)
  of TagLit:
    case c.exprKind
    of AddC, SubC, MulC, BitandC, BitorC, BitxorC, ShlC, ShrC:
      let (isConst, cval) =
        (if pos != g.noFoldPos: g.tryConstFold(c) else: (false, 0'i64))
      if isConst: g.emitLeafImm(dest, immLoc(cval, ScalarSlot))
      else: g.emitBin(c, dest)
    of DivC, ModC:
      let (isConst, cval) =
        (if pos != g.noFoldPos: g.tryConstFold(c) else: (false, 0'i64))
      if isConst: g.emitLeafImm(dest, immLoc(cval, ScalarSlot))
      else: g.emitDivMod(c, dest)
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
      # Unary in-place: the operand computes into the result register, the op
      # applies in place (the fused port of allocValue's NegC + emitValue's).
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
        if c.exprKind == NegC:
          g.ab.tree NegX64: g.emReg dest.r
        else:
          g.ab.tree NotX64: g.emReg dest.r
        g.normalizeUnaryWidth(resType, dest.r)
        if not (iv.kind == InReg and iv.r == dest.r): g.freeVal(iv)
    of SufC, ParC:                                # wrapper → the inner value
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
      # nil is a 0 of the `(nil)` type (a null pointer): keep the nil slot so
      # the consumer emits/binds `(nil)`, not an `(i 64)` 0.
      g.resolveDest(dest, immLoc(0, g.exprSlot(c)))
      if dest.kind == NamedStack and dest.spillTemp:
        g.produceIntoMem(c, dest); return
      if dest.kind == InReg:
        if dest.isTemp:
          if not g.rb.isBoundTemp(dest.r): g.bindTemp(dest.r, dest.typ)
        elif g.rb.isBound(dest.r) and not g.rb.isPtrBound(dest.r):
          g.bindTemp(dest.r, g.exprSlot(c))       # displace the stale int-typed name
        g.ab.tree MovX64: (g.emReg dest.r; g.ab.nilValue())
    of OvfC:
      # Wrapping arithmetic: `(ovf)` is always false as a VALUE; materializing
      # it into a register would be a flag-read hazard — reject like before.
      g.resolveDest(dest, immLoc(0, ScalarSlot))
      if dest.kind == InReg:
        raiseAssert "arkham x64n: (ovf) is only valid as an if/ite condition right after keepovf"
    of SizeofC:
      var t = c; var sz = 0'i64
      t.into:
        sz = typeSizeAlign(g.prog, t)[0].int64
        while t.hasMore: skip t
      g.emitLeafImm(dest, immLoc(sz, ScalarSlot))
    else: raiseAssert "arkham x64n: emitValue(fused) expr " & $c.exprKind
  else: raiseAssert "arkham x64n: emitValue(fused) kind " & $c.kind

proc reloadMemBase*(g: var CodeGen; pos: int; hint = NoReg) =
  ## A `deref`/`pat`/`at` pointer base or register index the allocator left in a
  ## `NamedStack`/`Mem` home (a genuinely spilled pointer) must be in a register for
  ## `[reg]` addressing. Load it into a sealed staging reg, point its location at that
  ## reg for the lval emission, and park the original home in `savedHomes` so
  ## `restoreMemBase` (via `unbindLvalTemps`) puts it back. (A register-homed base is
  ## the common case and returns immediately — no steal can move it under us anymore.)
  let loc = g.plan.planned(pos)
  if loc.kind notin {NamedStack, Mem}: return
  if hint != NoReg:
    # The consumer's destination, still empty: like a borrowed stride scratch
    # (`takeLvalStride`), it holds the address until the access overwrites it.
    if g.rb.isBoundTemp(hint): g.bindTemp(hint, loc.typ)
    g.emitLoadLoc(loc, hint)
    g.savedHomes[pos] = loc
    g.plan.planAtEmitTime(pos, regLoc(hint, loc.typ))
    g.lvalStrideBorrowed.incl pos
    return
  let s = g.pickStagingSealed("a memory address base/index", loc.typ)
  g.emitLoadLoc(loc, s)
  g.savedHomes[pos] = loc
  g.plan.planAtEmitTime(pos, regLoc(s, loc.typ))

proc prematAddrVal*(g: var CodeGen; c: Cursor; reload = true) =
  ## Materialize an lvalue base/index value `c` into a register for the enclosing
  ## `(mem …)`. A register-homed base materializes in place; a genuinely spilled base
  ## (`NamedStack`/`Mem`) is brought into a staging reg by `reloadMemBase`. Scoped to
  ## the lvalue tree (NOT general `emitValue`). The destination was decided by
  ## `emitLvalue` (`resolveLvalVal`) and parked in the memo; thread it.
  let pos = cursorToPosition(g.buf[], c)
  var d = g.plan.planned(pos)
  if d.kind == InReg and d.isTemp and not g.rb.isBoundTemp(d.r) and g.lhsMayDonate(c):
    # The register reserved for a computed index is only a reservation: nothing is
    # in it yet, and the consumer reads whatever `planAtEmitTime` records below.
    # When the computation's left operand may donate its register (the byte index
    # `(shr x 3)` of a set test), pinning the result to the reservation would cost
    # the very copy donation saves — let the computation choose.
    g.freeVal(d)
    d = needsReg(d.typ)
  g.emitValue(c, d)
  g.plan.planAtEmitTime(pos, d)
  if reload: g.reloadMemBase(pos)

proc baseHint(g: var CodeGen; lv: Cursor; hint: Reg): Reg =
  ## May the spilled pointer of `lv` be reloaded into `hint`, the destination of the
  ## access? Not when the address reads it, and not when it is a local's home: that
  ## name has a type of its own.
  if hint != NoReg and not g.lvalUsesReg(lv, hint) and
     (g.rb.isBoundTemp(hint) or not g.rb.isBound(hint)): hint
  else: NoReg

proc prematComputed(g: var CodeGen; c: Cursor; hint: Reg) =
  ## `prematAddrVal` of a pointer or index. When it is computed and no temp is free, it
  ## goes to a slot, and the computation may use `hint`: the destination of the access
  ## is reserved, but empty until the access is emitted.
  let pos = cursorToPosition(g.buf[], c)
  let d = g.plan.planned(pos)
  if hint == NoReg or c.kind != TagLit or not g.tempPoolDry() or
     not (d.kind == NeedsReg or (d.kind == NamedStack and d.spillTemp)) or
     not (hint in g.pickedRegs or g.rb.isBoundTemp(hint)):
    g.prematAddrVal(c, reload = false)
    return
  if d.kind == NeedsReg: g.plan.planAtEmitTime(pos, g.takeTmp(d.typ))    # the slot
  let picked = hint in g.pickedRegs
  let bound = g.rb.isBoundTemp(hint)
  let sealed = g.plan.isSealed(hint)
  let typ = if bound: g.tmpBindTyp.getOrQuit(hint) else: ScalarSlot
  g.unbindTemp(hint)
  g.plan.unseal hint
  g.prematAddrVal(c, reload = false)
  g.releaseStaleName(hint)                              # a mirror the computation left
  if picked: g.pickedRegs.incl hint
  if sealed: g.plan.seal hint
  if bound: g.bindTemp(hint, typ)

proc prematAddrValAs(g: var CodeGen; c, valueCur: Cursor) =
  ## `prematAddrVal` with the emitted VALUE decoupled from the POSITION whose register
  ## receives it: the address operand of a displacement-folded `(deref (… + K))` holds
  ## only the base, but it lives in the register the allocator reserved for the whole
  ## pointer expression. Everything downstream (`emLvalAddr`, `unbindLvalTemps`) keys
  ## off that position and is unchanged — only the value in the register differs.
  let pos = cursorToPosition(g.buf[], c)
  var d = g.plan.planned(pos)
  g.emitValue(valueCur, d)
  g.plan.planAtEmitTime(pos, d)

proc forgetIndex(g: var CodeGen; c: Cursor) =
  ## The pool temps in the address `c` have been released: `freeLvalTemps` must not
  ## release them again, somebody else may own them by then.
  let pos = cursorToPosition(g.buf[], c)
  let l = g.plan.planned(pos)
  if l.kind == InReg and l.isTemp:
    g.pickedRegs.excl l.r
    g.plan.planAtEmitTime(pos, dontCare)
  elif c.kind == TagLit and c.exprKind in {DotC, AtC, BaseobjC, DerefC, PatC}:
    var cc = c
    cc.into:
      if c.exprKind == BaseobjC: (skip cc; skip cc)     # base type, depth
      g.forgetIndex(cc); skip cc
      if c.exprKind in {AtC, PatC}: g.forgetIndex(cc)
      while cc.hasMore: skip cc

proc shortHint(g: var CodeGen; lv: Cursor; hint: Reg): Reg =
  ## `baseHint`, but only when registers are short.
  if g.stagingFreeNow({}) < 3: g.baseHint(lv, hint) else: NoReg

proc takeBaseReg(g: var CodeGen; c: Cursor; hint: Reg): Reg =
  ## The register for the address of the symbol `c`, a transient base: `hint` when
  ## registers are short, else a staging register, sealed.
  let pos = cursorToPosition(g.buf[], c)
  result = g.shortHint(c, hint)
  if result != NoReg and g.rb.isBoundTemp(result): g.lvalStrideBorrowed.incl pos
  else:
    result = g.pickStagingScratch()
    if result == NoReg: return
    g.plan.seal result
  g.lvalGlobBase[pos] = result

proc dropReservations(g: var CodeGen; c: Cursor) =
  ## `emitLvalue` reserved a register for every computed part of the address `c`, and
  ## nothing is in them yet. Give them back: `prematAddrVal` takes one when the part is
  ## computed. A reservation would sit idle while the OTHER part is computed.
  var cc = c
  cc.into:
    if c.exprKind == BaseobjC: (skip cc; skip cc)       # base type, depth
    for i in 0 .. ord(c.exprKind in {AtC, PatC}):       # the base or pointer, the index
      let pos = cursorToPosition(g.buf[], cc)
      let l = g.plan.planned(pos)
      if (i == 1 or c.exprKind in {DerefC, PatC}) and cc.kind == TagLit:
        if l.kind == InReg and l.isTemp and l.r in g.pickedRegs and not g.rb.isBound(l.r):
          g.freeVal(l)
          g.plan.planAtEmitTime(pos, needsReg(l.typ))
      elif i == 0 and cc.kind == TagLit and cc.exprKind in {DotC, AtC, BaseobjC, DerefC, PatC}:
        g.dropReservations(cc)
      skip cc
    while cc.hasMore: skip cc

proc ownIndexReg(g: var CodeGen; c: Cursor): Reg =
  ## The register of the index of `c`, if it holds nothing but that: a reloaded spilled
  ## index or a computed one, not a local's home.
  result = NoReg
  var cc = c
  cc.into:
    skip cc
    let pos = cursorToPosition(g.buf[], cc)
    let l = g.plan.planned(pos)
    if l.kind == InReg and (l.isTemp or g.savedHomes.hasKey(pos)): result = l.r
    while cc.hasMore: skip cc

proc foldLvalAddr(g: var CodeGen; c: Cursor; hint: Reg) =
  ## Registers are short: compute the address of the indexed access `c` into ONE
  ## register with a `lea`, and release the base, the index and the stride scratch it
  ## is made of. `a[i][j][k]` then costs a register per level only while that level
  ## is computed, not until the access itself.
  if g.atNeedsScratch(c):
    let pos = cursorToPosition(g.buf[], c)
    let own = if g.stagingFreeNow({}) == 0: g.ownIndexReg(c) else: NoReg
    if own != NoReg:
      # `scratch == index` is legal, and the `lea` is the only reader of the index.
      g.lvalStride[pos] = own
      g.lvalStrideBorrowed.incl pos
    else: g.takeLvalStride(c, pos, hint = hint)
  # `hint` even when this address already sits in it: the `lea` reads it first.
  var r = if hint != NoReg and g.rb.isBoundTemp(hint): hint else: g.baseHint(c, hint)
  let borrowed = r != NoReg
  if not borrowed: r = g.takeLvalReg(c)
  if r == NoReg: r = g.pickStagingSealed("the address of an indexed access", AddrSlot)
  elif g.rb.isBoundTemp(r): g.bindTemp(r, AddrSlot)
  g.ab.tree LeaX64:
    g.emReg r
    g.emLvalAddr(c)
  g.unbindLvalTemps(c)
  g.forgetIndex(c)
  let pos = cursorToPosition(g.buf[], c)
  g.lvalGlobBase[pos] = r
  if borrowed: g.lvalStrideBorrowed.incl pos

proc finishIndexed(g: var CodeGen; c: Cursor; asBase: bool; hint: Reg) =
  ## The base and the index of the `(at …)`/`(pat …)` node `c` are in registers.
  if asBase and g.atIndexIsReg(c) and g.stagingFreeNow({}) < 3: g.foldLvalAddr(c, hint)
  else: g.takeLvalStride(c, cursorToPosition(g.buf[], c), asBase, hint)

proc prematLval*(g: var CodeGen; c: Cursor; asBase = false; hint = NoReg;
                 foldDisp = false) =
  ## Materialize an lvalue's embedded values (a `deref` pointer, an index, a global
  ## base's address) into their allocated registers BEFORE the consuming `(mem …)` /
  ## `(lea …)` tree opens (an emit-inside-the-tree would corrupt it). For a stack /
  ## register-pointer symbol base this is a no-op.
  ##
  ## `hint` is the consuming instruction's DESTINATION register: reserved but not
  ## yet written, so an `(at)`/`(pat)` stride scratch may borrow it instead of
  ## taking a third staging register (see `takeLvalStride`).
  if c.kind == Symbol:
    # A module-level global aggregate base: `lea baseReg, &global`. The base register
    # (the access result for a load/addr, or a store scratch) was assigned by the
    # allocator and is already bound by the caller — see emitMemLoad / emitAddr.
    let pos = cursorToPosition(g.buf[], c)
    let loc = g.plan.planned(pos)
    let home = g.plan.homeOfSym(c.symId)
    if g.plan.locationOfSym(c.symId, cursorToPosition(g.buf[], c)).kind == NoLoc:        # a module-level global / threadvar base
      if loc.kind == InReg:
        g.emSymAddrByName(loc.r, c.symId)                # allocator-assigned base reg (glob or tvar)
      else:
        # transient base (the allocator reserved nothing): lea &sym into an emit-time
        # staging GPR (R11 bridge), parked in `lvalGlobBase` for `emLvalAddr`, released
        # by `unbindLvalTemps`. Sealed+bound BEFORE any sibling premat picks staging.
        let s = g.takeBaseReg(c, hint)
        if s == NoReg: raiseAssert "arkham x64: no staging register for a global base address"
        g.bindTemp(s, addrSlot())
        g.emSymAddrByName(s, c.symId)                    # &global (RIP-rel) / &threadvar (FS+off)
    elif home.kind == StackPtr:
      # spilled by-ref POINTER: load it into emit-time staging, parked in
      # `lvalGlobBase` for `emLvalAddr` (same lifecycle as a transient global base).
      let s = g.takeBaseReg(c, hint)
      if s == NoReg: raiseAssert "arkham x64: no staging register for a spilled by-ref pointer"
      g.bindTemp(s, AddrSlot)
      g.ab.tree MovX64:
        g.emReg s
        g.emStackMem(home.ptrName)
    return
  if c.kind == TagLit:
    case c.exprKind
    of DotC:
      var cc = c
      cc.into:
        g.prematLval(cc, asBase, hint)                  # a dot over an indexed base propagates
        while cc.hasMore: skip cc
    of DerefC:
      let (baseCur, _, folded) = (if foldDisp: g.derefDispSplit(c)
                                  else: (c, 0'i32, false))
      var cc = c
      cc.into:
        # Folded: only the BASE goes into the register the allocator reserved for the
        # whole pointer expression; `emMemLval` re-derives the same displacement.
        let ptrPos = cursorToPosition(g.buf[], cc)
        if folded: g.prematAddrValAs(cc, baseCur)
        else: g.prematComputed(cc, hint)                # the pointer → its register (follow steals)
        g.reloadMemBase(ptrPos, g.baseHint(c, hint))
        while cc.hasMore: skip cc
    of AtC:
      var baseSeal: set[Reg] = {}
      var cc = c
      cc.into:
        var idxPeek = cc; skip idxPeek
        # A computed index goes first: the base's address needs nothing but its own
        # register, and before the index it would only hold that across the
        # evaluation. A call in the base would clobber the index, or one in the index
        # write what the base reads.
        let idxFirst = idxPeek.kind == TagLit and not subtreeHasCall(c, g.prog.memIntrinsics)
        if idxFirst:
          g.dropReservations(c)
          g.prematComputed(idxPeek, hint)
        let clob = g.sealIndexClobbers(idxPeek)         # an emit-time base staging pick
        # The base may use the destination (a global's address, a borrowed stride
        # scratch), but not when the index overwrites it, and then no pick may take it.
        let baseHint = if hint in g.fixedRegsClobberedBy(idxPeek): NoReg else: hint
        let baseCur = cc
        g.prematLval(cc, asBase = true, hint = baseHint); skip cc   # base IS indexed by THIS at
        g.plan.unseal clob
        if hint != NoReg and g.lvalUsesReg(baseCur, hint) and
           not g.rb.isBoundTemp(hint) and not g.plan.isSealed(hint):
          baseSeal = {hint}
          g.plan.seal baseSeal
        if idxFirst: g.reloadMemBase(cursorToPosition(g.buf[], cc), g.shortHint(c, hint))
        elif cc.kind notin {IntLit, UIntLit}:           # register index → its reg
          g.prematAddrVal(cc)                           # follow steals
        while cc.hasMore: skip cc
      g.finishIndexed(c, asBase, hint)                  # stride / nested-base scratch ← staging
      g.plan.unseal baseSeal
    of PatC:
      var cc = c
      cc.into:
        var idxPeek = cc; skip idxPeek
        let clob = g.sealIndexClobbers(idxPeek)         # a spilled pointer's reload
        # A spilled pointer is reloaded AFTER the index: before it, the reload would
        # only hold a register across the index's evaluation. A call may write the
        # slot, so then the pointer goes first.
        let late = not subtreeHasCall(idxPeek, g.prog.memIntrinsics)
        if late and cc.kind == TagLit and not subtreeHasCall(cc, g.prog.memIntrinsics):
          g.dropReservations(c)
        let ptrPos = cursorToPosition(g.buf[], cc)
        if late: g.prematComputed(cc, hint)             # the pointer → its register (follow steals)
        else: g.prematAddrVal(cc)
        g.plan.unseal clob
        skip cc
        if cc.kind notin {IntLit, UIntLit}:             # register index → its reg
          if late:
            g.prematComputed(cc, hint)
            # The pointer has first call on `hint`, unless it does not need it.
            let ptrInMem = g.plan.planned(ptrPos).kind in {NamedStack, Mem}
            g.reloadMemBase(cursorToPosition(g.buf[], cc),
                            (if ptrInMem: NoReg else: g.shortHint(c, hint)))
          else: g.prematAddrVal(cc)
        if late:
          let h = g.baseHint(c, hint)
          if h == NoReg and cc.kind notin {IntLit, UIntLit} and
             g.savedHomes.hasKey(cursorToPosition(g.buf[], cc)):
            g.bridgeRaise(bdTwoInRegs, "an access with a spilled pointer and index")
          g.reloadMemBase(ptrPos, h)
        while cc.hasMore: skip cc
      g.finishIndexed(c, asBase, hint)                  # stride / nested-base scratch ← staging
    of BaseobjC:                                        # transparent: materialize the inner lvalue
      var cc = c
      cc.into:
        skip cc; skip cc                               # base type, depth
        g.prematLval(cc, hint = hint)                  # the inner lvalue
        while cc.hasMore: skip cc
    of AconstrC, OconstrC:
      # A constructor used as an lvalue base (`[a,b][i]`): build it into a synthetic stack
      # temp `aggtmp<pos>` HERE (before the access instruction opens), then address that
      # temp in `emLvalAddr`. Mirrors the aggregate call-arg materialization.
      let pos = cursorToPosition(g.buf[], c)
      let home = g.lengSym(synth("aggtmp") & $pos & ".0")
      var tcur = c; inc tcur                            # the constructed (array/object) type
      g.emTypedStackVar(home, tcur)
      if tcur.kind == Symbol: g.varType[home] = tcur.symId
      g.genStore(c, namedStackLoc(home, g.exprSlot(c)))
    else: discard

proc binMemLval(g: var CodeGen; op: X64Inst; dest: Reg; c: Cursor) =
  ## `dest op= [<lvalue c>]` — fold a memory-load operand into an ALU op via the
  ## value-core address machinery (prematLval / emLvalAddr / unbindLvalTemps).
  ## The mirror of emitMemLoad with an ALU op in place of the load `mov`.
  let wr = g.pairFieldReg(c)
  if wr != NoReg:
    g.binReg(op, dest, wr)
    return
  g.prematLval(c, foldDisp = true)
  g.ab.tree op:
    g.emReg dest
    g.emMemLval(c)
  g.unbindLvalTemps(c)

proc aggrAddrInto*(g: var CodeGen; lv: Cursor; dest: Reg; aslot: AsmSlot; doBind: bool) =
  ## THE address-of any lvalue into register `dest`: `&(deref p)`
  ## is `p` itself; a global/threadvar leas its absolute address; a `baseobj` is the inner
  ## lvalue's address (base sub-object at offset 0), retyped; anything else leas the
  ## `emLvalAddr` subtree. `doBind` names a fresh temp `dest` (ptr-typed via `aslot`,
  ## except a deref carries the pointer's own nominal type). The single source of truth
  ## for "where does this aggregate/lvalue live", shared by `(addr …)`, the aggregate
  ## marshalling, and the aggregate copy.
  if lv.kind == TagLit and lv.exprKind == DerefC:
    # &(deref p) == p — produce the pointer directly into dest. Carry p's own (named,
    # unresolved) pointer type, not `aslot`'s structural spelling, so a peer `ptr Named`
    # in a later compare/store matches.
    var p: Cursor
    block:
      var dd = lv
      dd.into:
        p = dd; skip dd
        while dd.hasMore: skip dd
    var pLoc = g.plan.planned(cursorToPosition(g.buf[], p))  # the CALLER's walk decided p's spot
    g.emitValue(p, pLoc)
    g.plan.planAtEmitTime(cursorToPosition(g.buf[], p), pLoc)
    if doBind:
      g.bindTemp(dest, AsmSlot(cls: AUInt, size: 8, align: 8, typ: g.getType(p)))
    g.place(pLoc, dest)
    if pLoc.kind == InReg and pLoc.isTemp and pLoc.r != dest: g.unbindTemp(pLoc.r)
  elif lv.kind == TagLit and lv.exprKind == BaseobjC:
    # `&(baseobj BaseT depth inner)`: base sub-object at offset 0, so the address is
    # `&inner` retyped to `(ptr BaseT)`.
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
      var pLoc = g.plan.planned(cursorToPosition(g.buf[], p)) # the CALLER's walk decided p's spot
      g.emitValue(p, pLoc)
      g.plan.planAtEmitTime(cursorToPosition(g.buf[], p), pLoc)
      if doBind: g.bindTemp(dest, aslot)                  # (ptr BaseT)
      g.place(pLoc, dest)
      if pLoc.kind == InReg and pLoc.isTemp and pLoc.r != dest: g.unbindTemp(pLoc.r)
    else:
      g.aggrAddrInto(inner, dest, aslot, doBind)         # base sub-object at offset 0
  elif lv.kind == Symbol and g.lookupSym(lv.symId).cat in {scGlobal, scTvar}:
    # &global / &threadvar (no stack base / embedded value to materialize).
    if doBind: g.bindTemp(dest, aslot)
    var lc = lv
    let loc = g.asLoc(lc)                                # Glob/Tvar with the global's precise type
    case loc.kind
    of Glob: g.emGlobalAddr(dest, loc.name)             # &global → RIP-relative lea
    of Tvar:                                            # &threadvar = this thread's block + offset
      # A foreign tvar (other module) resolves the same way — nifasm whole-program-links
      # and folds its unified-block FS offset into the lea (see `emTvarAddr`).
      g.emTvarAddr(dest, loc.name)
    else: raiseAssert "arkham x64n: &sym resolved to " & $loc.kind
  elif lv.kind == Symbol:                               # a LOCAL aggregate var
    let home = g.plan.locationOfSym(lv.symId, cursorToPosition(g.buf[], lv))
    if doBind: g.bindTemp(dest, aslot)
    case home.kind
    of NamedStack: g.emStackAddr(dest, home.name)       # &local stack slot
    of StackPtr:
      g.ab.tree MovX64: (g.emReg dest; g.emStackMem(home.ptrName))  # slot holds &aggregate
    of InReg: g.movReg(dest, home.r)                    # by-ref aggregate param: reg holds &it
    of InRegPair:
      raiseAssert "arkham x64n: aggrAddr of InRegPair local " & g.spelling(lv.symId)
    else: raiseAssert "arkham x64n: aggrAddr of local " & g.spelling(lv.symId) & " home " & $home.kind
  else:
    if doBind: g.bindTemp(dest, aslot)                  # bind first: a global base leas &g into dest
    let resultName = g.rb.boundName(dest)
    var bound: seq[Reg] = @[]
    g.bindLvalGlobalBases(lv, bound)                    # bind any UNBOUND global-base reg first
    g.prematLval(lv, hint = dest)                       # `dest` is still empty: it may host the stride
    g.ab.tree LeaX64:
      g.emReg dest
      g.emLvalAddr(lv)
    # A spilled index can borrow dest and rebind it as an integer. Keep that
    # type through the address read; only the result of lea is a pointer.
    if doBind and g.rb.boundName(dest) != resultName:
      g.bindTemp(dest, aslot)
    g.unbindLvalTemps(lv)
    for r in bound: g.unbindTemp(r)

proc buildNestedAggrTemp(g: var CodeGen; valC, fty: Cursor): (SymId, int) =
  ## Build an aggregate field/element value `valC` (an inline `(oconstr/aconstr …)`, an
  ## aggregate symbol, or a memory lvalue) — of declared nominal type `fty` — into a
  ## synthetic stack temp through the general `genStore` (which recurses for deeper
  ## nesting), and return the temp's name + byte size.
  ##
  ## The caller derives the DESTINATION pointer only AFTER this returns (then calls
  ## `copyNestedAggrTemp`): a pointer held across the build costs one staging register
  ## per nesting level, and a depth-4 nest exhausted the pool. Computing it afterwards
  ## keeps only two staging registers live at once — the destination pointer and the
  ## word-transfer scratch — so nesting is no longer depth-bounded by the pool size.
  ## (a64's `genNestedAggrField` already orders it this way; this is the x64 twin.)
  if fty.kind != Symbol:
    raiseAssert "arkham x64n: nested aggregate field of non-nominal type"
  let ntn = fty.symId
  let pos = cursorToPosition(g.buf[], valC)
  let tmpName = g.lengSym(synth("nctmp") & $pos & ".0")
  g.emTypedStackVar(tmpName, fty)
  g.varType[tmpName] = ntn
  g.genStore(valC, namedStackLoc(tmpName, g.exprSlot(valC)))    # build (no staging held)
  (tmpName, aggrByteSize(g.prog, ntn))

proc genAggrCopyStore*(g: var CodeGen; rhs: Cursor; dst: Location; size: int)

proc genFieldStore*(g: var CodeGen; dst: Location; valC: Cursor) =
  ## Store value `valC` into the aggregate-field destination `dst` — the `Field` case
  ## of `genStore`, and the ONE per-field store behind `genConstr`. A scalar/float/
  ## pointer field emits its value and moves it into the field operand (a POINTER field
  ## reinterprets a scalar register via `(cast (ptr …) reg)` for nifasm's strict
  ## typing); a nested aggregate field recurses (`genNestedAggrField` builds/copies the
  ## value into the field's address). No per-field special-casing at the call site.
  if dst.typ.kind == AMem and valC.kind == Symbol:     # nested aggregate, already built
    # A named aggregate (a local, a param, a global) needs no building: copy it
    # straight into the field. Through a temp it cost a stack slot as big as the
    # field — 16 MB for a global `Outer(inner: big)` (nimony#2846) — and a second copy.
    # Addressing a symbol evaluates nothing, so no register is held across a call.
    let fty = g.fieldTypeByName(dst.aggrType, dst.field)
    if fty.kind != Symbol:
      raiseAssert "arkham x64n: nested aggregate field of non-nominal type"
    g.genAggrCopyStore(valC, dst, aggrByteSize(g.prog, fty.symId))
  elif dst.typ.kind == AMem and containsEmptyAconstr(valC):
    # Built in place: through a temp it would cost a stack slot as big as the
    # field and a copy over every word of it — for an empty `(aconstr T)` (or a
    # constructor holding one) that is a size the IR does not show (a closure
    # env's 16 MB array). Holding the field address across the build is sound:
    # field values are flat operands (xelim hoisted the calls).
    if dst.base.kind == FbReg and g.rb.isBoundTemp(dst.base.reg):
      # The base is a scratch of the build itself — an enclosing in-place
      # build's address. Move it onto the field and back rather than taking a
      # register per nesting level.
      let r = dst.base.reg
      let off = fieldByteOffset(g.prog, dst.aggrType, dst.field)
      if off != 0: g.binImm(AddX64, r, off)
      g.genAggrInPlace(valC, r)
      if off != 0: g.binImm(SubX64, r, off)
    else:
      let (d, gbTmp) = g.materializeGlobBase(dst, NoReg)
      let fptr = g.pickStagingSealed("an in-place field address", AddrSlot)
      g.emFieldAddr(d, fptr)
      g.genAggrInPlace(valC, fptr)
      g.giveBack fptr
      if gbTmp != NoReg: g.giveBack gbTmp
  elif dst.typ.kind == AMem:                            # nested aggregate field
    # Build the value into its own stack temp FIRST, holding nothing (see
    # `buildNestedAggrTemp`), and only then derive the field address for the copy.
    # A `baseGlob` (spilled-survivor) base is likewise re-derived AFTER the build, so
    # its transient crosses no call rather than being held across the whole recursion.
    let ftyCur = g.fieldTypeByName(dst.aggrType, dst.field)
    let (tmpName, sizeBytes) = g.buildNestedAggrTemp(valC, ftyCur)
    let (d, gbTmp) = g.materializeGlobBase(dst, NoReg)
    let fptr = g.pickStagingSealed("a nested-aggregate-field pointer", AddrSlot)
    g.emFieldAddr(d, fptr)
    g.copyNestedAggrTemp(tmpName, sizeBytes, fptr)
    g.giveBack fptr
    if gbTmp != NoReg: g.giveBack gbTmp
  else:                                                 # scalar / float / pointer field
    var v: Location
    if g.isFloatExpr(valC):
      # Seed the rhs target with the FIELD's slot rather than leaving it
      # `dontCare`. `emitFValue` picks a float LITERAL's bit pattern from the
      # destination slot, and the `movss`/`movsd` choice below reads `v.typ`
      # too; with neither known both default to 64, so a `float32` field got
      # the DOUBLE pattern stored eight bytes wide, over whatever field
      # follows it. `dst.typ` is the field's own slot here (the `AMem` case
      # returned above), so the destination type is the authority.
      v = (if dst.typ.kind == AFloat: Location(kind: Undef, typ: dst.typ)
           else: dontCare)
      g.emitFValue(valC, v)
    else:
      v = needsReg(ScalarSlot)                          # single-use (allocSingleUse's shape)
      g.emitValue(valC, v)
    # Re-derive a spilled-survivor `&g` AFTER the value eval (so it survives no call).
    let (d, gbTmp) = g.materializeGlobBase(dst, if v.kind == InReg: v.r else: NoReg)
    if v.kind == InFReg:                                # float field
      let bits = if v.typ.size == 4: 32 else: 64
      g.ab.tree (if bits == 32: MovssX64 else: MovsdX64):
        g.emFieldOperand(d)
        g.emFReg v.f
      if v.isTemp: g.unbindFTmp(v.f)
    elif v.kind == NamedStack:
      # A foldable stack-homed scalar/pointer rhs — e.g. a demoted local/param read
      # straight from its `(s)` slot. x86 has no mem→mem `mov`, so bridge the value
      # through a staging register before storing it into the field operand.
      var fty = resolveType(g.prog, g.fieldTypeByName(d.aggrType, d.field))
      let s = g.pickStagingSealed("a constr field stack rhs", v.typ)
      g.emitLoadLoc(v, s)
      g.ab.tree MovX64:
        g.emFieldOperand(d)
        if isPtrType(fty):
          g.ab.tree CastX:
            g.genTypeBody(fty)
            g.emReg s
        else:
          g.emReg s
      g.giveBack s
    else:
      var fty = resolveType(g.prog, g.fieldTypeByName(d.aggrType, d.field))
      g.ab.tree MovX64:
        g.emFieldOperand(d)
        case v.kind
        of Imm: g.emImm(v)
        of InReg:
          if isPtrType(fty):
            g.ab.tree CastX:
              g.genTypeBody(fty)
              g.emReg v.r
          else:
            g.emReg v.r
        else: raiseAssert "arkham x64n: constr field rhs " & $v.kind
      if v.kind == InReg and v.isTemp: g.unbindTemp(v.r)
    if gbTmp != NoReg: g.giveBack gbTmp

proc constrFieldStores*(g: var CodeGen; c: Cursor; base: Location) =
  ## The ONE field-store loop behind `genConstr`/`genConstrIntoLval`/nested fields:
  ## walk `(oconstr T child*)` and store each value into its field via the uniform
  ## `genFieldStore`. `base` names the destination aggregate — a stack slot
  ## (`NamedStack`), a pointer in a register (`InReg`), or an lvalue subtree (`Mem`,
  ## pre-materialized by the caller).
  ##
  ## A child is one of: a `(kv field value)` (store at that field); a nested
  ## `(oconstr BaseT …)` (an INHERITED base sub-object — recurse, storing the base's
  ## fields BY NAME into the same destination: nifasm flattens inherited fields, so
  ## each resolves to its offset-0-relative slot in the derived aggregate); or a
  ## leading BARE value (the inherited base's positional initializer, in practice the
  ## RTTI/vtable header pointer at offset 0 — `aggrLayout` lists base fields first, so
  ## it fills the next positional field). This mirrors the leng C backend's oconstr.
  var base = base
  var loaded = NoReg
  if base.kind == StackPtr:
    loaded = g.pickStagingSealed("an oconstr spilled by-ref base", AddrSlot)
    g.ab.tree MovX64: (g.emReg loaded; g.emStackMem(base.ptrName))
    base = regLoc(loaded, AddrSlot)
  var tc = c; inc tc                                    # the constructed type symbol
  let typeSym = tc.symId
  # A UNION constructor is the one that is NOT total, and this is where that has
  # to be paid for.
  #
  # `(oconstr T …)` names every field of an object — that is what lets this back
  # end store exactly what is listed and zero nothing — but a union's members
  # share storage, so `doc/tags.md` makes it the stated exception: only the
  # ACTIVE member is named. `hexer/defaultvalues` names NONE for a default, so
  # `default(T)` left a union holding whatever the storage held. The C back end
  # never noticed, because a designated initializer zeroes what it does not
  # mention.
  #
  # `std/posix/io_uring`'s SQE is the case that found it: `getSqe` does
  # `result[] = default(Sqe)`, the `opFlags` union kept stale bytes, and the
  # kernel answered EINVAL to every submission after the first.
  #
  # It goes HERE and not at the field store, even though that is where the union
  # lands: an aggregate constructor is first built into a temp and then copied,
  # so zeroing the destination is undone by the copy — the temp is the thing
  # nobody wrote. `constrFieldStores` is the one routine that builds either.
  #
  # The whole extent, not the widest member: members overlap at offset 0, but
  # the widest is not always a scalar (`InnerSqeCmd`'s is `array[2, uint64]`),
  # so "store a zero into the biggest one" does not generalize. Whatever member
  # the constructor names is stored on top, below.
  if typeSymIsUnion(g.prog, typeSym):
    let un = aggrByteSize(g.prog, typeSym)
    if un > 0:
      let up = g.pickStagingSealed("a union constructor base", AddrSlot)
      case base.kind
      of NamedStack: g.emAggrHomeAddr(up, base.name)
      of InReg:      g.movReg(up, base.r)
      of Glob, Tvar: g.emSymAddr(up, base)
      of Mem:
        g.ab.tree LeaX64:
          g.emReg up
          g.ab.tree MemX: g.emLvalAddr(base.cur)
      else: raiseAssert "arkham x64n: bad union oconstr base " & $base.kind
      let uz = g.pickStagingSealed("a union constructor zero", ScalarSlot, avoid = up)
      g.movImm(uz, 0)
      g.emZeroBytesThroughPtr(up, uz, un)
      g.giveBack uz
      g.giveBack up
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
        of Glob, Tvar: fieldLocGlob(typeSym, field, base.name, fSlot,  # addr re-derived per store
                                    isTvar = base.kind == Tvar)
        else: raiseAssert "arkham x64n: bad oconstr base " & $base.kind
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
  if loaded != NoReg: g.giveBack loaded

proc genConstrIntoLval*(g: var CodeGen; c: Cursor; lhs: Cursor) =
  ## Emit `(oconstr T (kv field value)*)` straight into the memory aggregate addressed
  ## by lvalue `lhs` (e.g. `n->chunks[0] = (p, size)`). The address-targeted twin of
  ## `genConstr`: collapse the destination to ONE address register, then store each
  ## field through it (`fieldLocReg`).
  ##
  ## The former shape — premat the lvalue's embedded regs and hold them across ALL
  ## the field stores (base reload + stride + embedded value = up to three staging
  ## registers) — ran the pool dry the moment a nested-aggregate field needed its
  ## field pointer + copy scratch on top (3 held + 2 = 5 concurrent; a proc with
  ## enough live locals has 4 free). One lea up front costs a single held register
  ## however deep the lvalue is, the same "reduce to an address" move the aggregate
  ## assignment above made for the same reason. Field values are flat operands
  ## (xelim hoisted calls), so nothing clobbers the address across the stores.
  let addrReg = g.pickStagingSealed("an oconstr destination address", AddrSlot)
  g.aggrAddrInto(lhs, addrReg, AddrSlot, doBind = false) # premats + releases internally
  g.freeLvalTemps(lhs)                                   # release computed index/pointer values
  g.constrFieldStores(c, regLoc(addrReg, ScalarSlot))    # base = &lhs in one register
  g.giveBack addrReg

when not defined(nimony):
  {.pragma: untyped.}

proc genZeroFill*(g: var CodeGen; p: Reg; total: int) =
  ## Write `total` zero bytes at `[p]` — an empty `(aconstr T)`, the all-zero
  ## array — as a RUNTIME quadword loop plus a sub-word tail, never one store per
  ## element. The zero is an immediate, so it costs no register. `p` is a scratch
  ## the caller owns; the loop advances it and moves it back before returning, so
  ## an enclosing in-place build can go on using it.
  g.bridgeStep("an all-zero array fill", bdTwoInRegs)
  if total <= 0: return
  let words = total div 8
  template zstore(bits, idx: int) =
    g.ab.tree MovX64:
      g.ab.tree MemX:
        g.ab.tree AtX:
          g.ab.tree CastX:
            g.ab.aptrType: g.ab.uintType(bits)
            g.emReg p
          g.ab.intLit idx.int64
      g.ab.intLit 0
  let looped = words > 8
  if looped:
    let cnt = g.pickStagingSealed("an all-zero fill count", ScalarSlot, avoid = p)
    g.movImm(cnt, words)
    let done = g.freshLabel()
    g.emitLoop:
      zstore(64, 0)
      g.binImm(AddX64, p, 8)
      g.binImm(SubX64, cnt, 1)
      g.emJcc(JeX64, done)
    g.emLab done
    g.giveBack cnt
  var off = (if looped: 0 else: words * 8)            # the tail, relative to `p`
  if not looped:
    for k in 0 ..< words: zstore(64, k)
  var rem = total - words * 8
  for w in [4, 2, 1]:
    if rem >= w:
      zstore(w * 8, off div w)
      off += w; rem -= w
  if looped: g.binImm(SubX64, p, words * 8)

proc prematLvalAcross(g: var CodeGen; lhs, values: Cursor) =
  ## `prematLval` of an address that is read again after `values`, the elements of a
  ## constructor. A division or a variable shift in them overwrites its fixed
  ## registers (`fixedRegsClobberedBy`). If the address sits in one of those, or leaves
  ## no other register free, compute it into one register that they keep, and release the
  ## rest: one of its own temps, or a free one if they are all overwritten.
  g.prematLval(lhs)
  let clob = g.fixedRegsClobberedBy(values)
  if clob == {}: return
  var own: set[Reg] = {}
  for x in g.md.intCallerSavedSet:
    if g.rb.isBoundTemp(x) and g.lvalUsesReg(lhs, x): own.incl x
  if own * clob == {} and g.stagingFreeNow(clob) > 0: return
  var r = NoReg
  for x in own - clob: r = x
  if r == NoReg:
    let sealed = g.sealIndexClobbers(values)
    r = g.pickStagingSealed("an array constructor's address", AddrSlot)
    g.plan.unseal sealed
  g.ab.tree LeaX64:
    g.emReg r
    g.emLvalAddr(lhs)
  g.unbindLvalTemps(lhs)
  g.bindTemp(r, AddrSlot)
  g.lvalGlobBase[cursorToPosition(g.buf[], lhs)] = r

template aconstrElemStores*(g: var CodeGen; c: Cursor; i, destOp: untyped) {.untyped.} =
  ## The ONE element-store loop behind `genAconstr`/`genAconstrIntoLval`: walk
  ## `(aconstr ArrayT e0 e1 …)`, emit each (bare) element value and store it at the
  ## destination operand `destOp` emits (an operand expression over the element
  ## index `i`, which the template injects). nifasm sizes each store from the array's
  ## element type; a pointer element is reinterpreted via `(cast (ptr …) reg)` for
  ## nifasm's strict typing. The array twin of `constrFieldStores`.
  ## An EMPTY `(aconstr T)` never gets here: every caller fills it through one
  ## address register with `genZeroFill`.
  block:
    var tc = c; inc tc                                  # the array type
    let elemTyRaw = innerType(g.prog, resolveType(g.prog, tc))  # nominal element type
    let elemSlot = slotOf(g.prog, elemTyRaw)
    let et = resolveType(g.prog, elemTyRaw)
    let etIsPtr = isPtrType(et)
    var cc = c
    cc.into:
      skip cc                                           # the array type
      var i {.inject.} = 0
      while cc.hasMore:
        let valC = cc
        if elemSlot.kind == AMem and containsEmptyAconstr(valC):
          # Built in place, for the reason `genFieldStore` gives.
          let clob = g.sealIndexClobbers(valC)       # `eptr` is read again after the build
          let eptr = g.pickStagingSealed("an in-place element address", AddrSlot)
          g.plan.unseal clob
          g.ab.tree LeaX64: (g.emReg eptr; destOp)   # &element[i]
          g.genAggrInPlace(valC, eptr)
          g.giveBack eptr
          inc i
          skip cc
          continue
        if elemSlot.kind == AMem:                       # nested aggregate element
          # Build first, lea `&element[i]` after — the field twin's depth-independence
          # (see `buildNestedAggrTemp`) applies to array elements just the same.
          let (tmpName, sizeBytes) = g.buildNestedAggrTemp(valC, elemTyRaw)
          let eptr = g.pickStagingSealed("an aconstr aggregate-element pointer", AddrSlot)
          g.ab.tree LeaX64: (g.emReg eptr; destOp)   # &element[i]
          g.copyNestedAggrTemp(tmpName, sizeBytes, eptr)
          g.giveBack eptr
          inc i
          skip cc
          continue
        var v: Location
        if g.isFloatExpr(valC):
          # The ELEMENT's slot, not `dontCare`: `elemSlot` is the authority
          # for a float literal's bit pattern and for the store width below,
          # so an unseeded `[1.5'f32, …]` initializer wrote the double
          # pattern and every element read back as 0.0.
          v = (if elemSlot.kind == AFloat: Location(kind: Undef, typ: elemSlot)
               else: dontCare)
          g.emitFValue(valC, v)
        else:
          v = needsReg(ScalarSlot)
          g.emitValue(valC, v)
        if v.kind == InFReg:                            # float element
          let bits = if v.typ.size == 4: 32 else: 64
          g.ab.tree (if bits == 32: MovssX64 else: MovsdX64):
            destOp
            g.emFReg v.f
          if v.isTemp: g.unbindFTmp(v.f)
        else:
          # scalar/ptr element. The element must be in a GPR to store (no mem→mem
          # mov); load a spilled (NamedStack) value into a staging register first.
          var vReg: Reg
          var ownV = false
          if v.kind == InReg:
            vReg = v.r
          else:
            vReg = g.pickStagingSealed("aconstr scalar element", v.typ)
            g.emitLoadLoc(v, vReg)
            ownV = true
          var etc = et
          g.ab.tree MovX64:
            destOp
            if etIsPtr:
              g.ab.tree CastX: (g.genTypeBody(etc); g.emReg vReg)
            else:
              g.emReg vReg
          if ownV: g.giveBack(vReg)
          elif v.isTemp: g.unbindTemp(v.r)
        inc i
        skip cc

proc genAconstrIntoLval*(g: var CodeGen; c: Cursor; lhs: Cursor) =
  ## Emit `(aconstr ArrayT e0 e1 …)` straight into the array addressed by lvalue `lhs`.
  ## The address-targeted twin of `genAconstr` (cf. `genConstrIntoLval` for objects).
  if isEmptyAconstr(c):
    # The all-zero array: `&lhs` into one register, then fill through it.
    let p = g.pickStagingSealed("an all-zero array address", AddrSlot)
    g.aggrAddrInto(lhs, p, AddrSlot, doBind = false)    # premats + releases internally
    g.freeLvalTemps(lhs)
    g.genZeroFill(p, typeSizeAlign(g.prog, sub(c))[0])
    g.giveBack p
    return
  g.prematLvalAcross(lhs, c)                             # the lvalue's base/index regs, once
  g.aconstrElemStores(c, i, g.emLvalElemMem(lhs, i))
  g.unbindLvalTemps(lhs)                                 # release the lvalue's base/index temps

proc genConstr*(g: var CodeGen; c: Cursor; dst: Location) =
  ## Emit `(oconstr T (kv field value)*)` into the aggregate destination `dst`: each
  ## value was placed in a register temp by the allocator (a SIMD temp for a float
  ## field); store it at the field's offset. `dst` is the destination's own location —
  ## a `NamedStack` slot, or a `StackPtr` whose pointer `constrFieldStores` loads into
  ## a base register. (It used to take the NAME and rebuild a `NamedStack` from it,
  ## erasing that difference for a predicate to re-derive downstream.)
  g.constrFieldStores(c, dst)

proc genAconstr*(g: var CodeGen; c: Cursor; dst: Location) =
  ## Emit `(aconstr ArrayT e0 e1 …)` into the aggregate destination `dst`: store each
  ## (bare) element value at its index. The array twin of `genConstr`, and it takes
  ## the same `Location` for the same reason — a `NamedStack` slot IS the array, while
  ## a `StackPtr` slot holds a POINTER to it (a by-ref aggregate param whose pointer
  ## the allocator could not keep in a register). Addressing `(at (rsp) name idx)` in
  ## the second case would write the elements over the pointer's own 8 bytes and on up
  ## the stack, so load the pointer and store through it — exactly what
  ## `constrFieldStores` does for the `oconstr` twin.
  if isEmptyAconstr(c):
    # The all-zero array: its address into one register, then fill through it.
    let p = g.pickStagingSealed("an all-zero array address", AddrSlot)
    if dst.kind == StackPtr:
      g.ab.tree MovX64: (g.emReg p; g.emStackMem(dst.ptrName))
    else:
      g.emAggrHomeAddr(p, dst.name)
    g.genZeroFill(p, typeSizeAlign(g.prog, sub(c))[0])
    g.giveBack p
  elif dst.kind == StackPtr:
    let base = g.pickStagingSealed("an aconstr spilled by-ref base", AddrSlot)
    g.ab.tree MovX64: (g.emReg base; g.emStackMem(dst.ptrName))
    var atc = c; inc atc                                # the array type
    let elemTy = innerType(g.prog, resolveType(g.prog, atc))
    g.aconstrElemStores(c, i, g.emPtrElemMem(base, elemTy, i))
    g.giveBack base
  else:
    g.aconstrElemStores(c, i, g.emAggrElemMem(dst.name, i))

proc genAggrInPlace*(g: var CodeGen; c: Cursor; p: Reg) =
  ## Build the constructor `c` — an `oconstr` or `aconstr` that
  ## `containsEmptyAconstr` — straight into the aggregate at `[p]`; `p` holds that
  ## address again afterwards. A `conv`/`cast` of one is byte-transparent.
  var x = c
  while x.kind == TagLit and x.exprKind in {ConvC, CastC}:
    x = sub(x)
    skip x                                              # the target type
  if x.kind != TagLit:
    raiseAssert "arkham x64n: in-place aggregate build of " & $x.kind
  case x.exprKind
  of OconstrC: g.constrFieldStores(x, regLoc(p, ScalarSlot))
  of AconstrC:
    var atc = sub(x)                                    # the array type
    if isEmptyAconstr(x):
      g.genZeroFill(p, typeSizeAlign(g.prog, atc)[0])  # straight through `p`
      return
    let elemTy = innerType(g.prog, resolveType(g.prog, atc))
    g.aconstrElemStores(x, i, g.emPtrElemMem(p, elemTy, i))
  else: raiseAssert "arkham x64n: in-place aggregate build of " & $x.exprKind

proc genBaseobj*(g: var CodeGen; c: Cursor; dst: Location) =
  ## `(baseobj BaseType depth value)` — an object→base up-conversion (slicing). Inheritance
  ## lays the base sub-object FIRST (offset 0), so the base view is the value's prefix:
  ## build the (derived) `value` into a synthetic temp, then copy only the BaseType fields
  ## into the aggregate destination `dst`. `depth` is informational (BaseType is the target).
  assert dst.kind == NamedStack, "arkham x64n: baseobj into " & $dst.kind
  var cc = c
  cc.into:
    let baseTy = cc; skip cc                              # the base type (a Symbol)
    skip cc                                               # depth (intlit) — ignored
    let valC = cc
    let pos = cursorToPosition(g.buf[], valC)
    let derivedTy = g.getType(valC)
    let derivedTn = derivedTy.symId
    let dtmp = g.lengSym(synth("botmp") & $pos & ".0")
    g.emTypedStackVar(dtmp, derivedTy)
    g.varType[dtmp] = derivedTn
    g.genStore(valC, namedStackLoc(dtmp, g.exprSlot(valC)))   # build derived (no held temp)
    let scratch = g.pickStagingSealed("a baseobj prefix copy", AddrSlot)
    g.genAggrCopy(dst.name, dtmp, baseTy.symId, scratch)         # copy the base prefix
    g.giveBack scratch
    while cc.hasMore: skip cc

proc storeScalar*(g: var CodeGen; dst, v: Location) =
  ## Move a just-computed scalar `v` into a scalar home `dst` (InReg / InFReg /
  ## NamedStack), releasing `v` if it is a temp. When BOTH `dst` and `v` are memory
  ## — a stolen-victim local stored into a stack-homed var/lhs, which x86 cannot do
  ## directly — the value is bridged through a transient staging register.
  case dst.kind
  of InReg: g.place(v, dst.r)                           # dest-passed ⇒ usually a no-op
  of InFReg:
    let bits = dst.typ.size * 8
    if v.kind in {NamedStack, Mem}: g.floatMemMov(v, dst.f, bits, load = true)
    elif v.kind == InFReg and v.f != dst.f: g.fmovF(dst.f, v.f, bits)
  of NamedStack:
    let bits = dst.typ.size * 8
    # The bridge is DECIDED by `memToMemBridgeDemand` and only executed here, so
    # the allocator can ask the same question without emitting (machinedesc.nim).
    let need = memToMemBridgeDemand(g.md, dst, v)
    if dst.typ.isFloat:
      if need.fregs > 0:
        let fs = g.pickFStagingSealed("a scalar store")
        g.floatMemMov(v, fs, bits, load = true)
        g.emitStoreFLoc(dst, fs, bits)
        g.rb.unsealF fs
      elif v.kind == InFReg:
        g.emitStoreFLoc(dst, v.f, bits)
        # The register still holds what the slot now holds: keep that instead of
        # killing the binding, and the next read of `dst` comes from the register.
        if v.isTemp and not g.releaseFAsMirror(v.f, dst): g.unbindFTmp(v.f)
      else: raiseAssert "arkham x64n: float scalar store rhs " & $v.kind
    else:
      if need.gprs > 0:
        let s = g.pickStagingSealed("a scalar store", need.slot)
        g.emitLoadLoc(v, s)
        g.emitStoreLoc(dst, s)
        if not g.releaseAsMirror(s, dst): g.giveBack s
      elif v.kind == InReg:
        g.emitStoreLoc(dst, v.r)
        if v.isTemp and not g.releaseAsMirror(v.r, dst): g.unbindTemp(v.r)
      else: raiseAssert "arkham x64n: scalar store rhs " & $v.kind
  else: raiseAssert "arkham x64n: scalar store dst " & $dst.kind

proc aggrAddrLoc*(g: var CodeGen; loc: Location; dest: Reg) =
  ## Address of an aggregate DESTINATION location into the (bound) `dest` — the dst twin
  ## of `aggrAddrInto`: a named stack slot / global leas its address; a complex lvalue
  ## (`Mem`) routes through `aggrAddrInto` on its captured subtree.
  case loc.kind
  of NamedStack: g.emStackAddr(dest, loc.name)
  of StackPtr:
    g.ab.tree MovX64: (g.emReg dest; g.emStackMem(loc.ptrName))  # the slot IS the address
  of Glob, Tvar: g.emSymAddr(dest, loc)   # &global (RIP-rel) / &threadvar (FS base + offset)
  of Mem: g.aggrAddrInto(loc.cur, dest, addrSlot(), doBind = false)
  else: raiseAssert "arkham x64n: aggrAddrLoc of " & $loc.kind

proc aggrDstEnd(g: var CodeGen; loc: Location; staged: var Reg): AggrEnd =
  ## The copy-destination twin of `aggrSrcEnd`: a `NamedStack` slot is written straight
  ## through `(mem (rsp) name off)` and costs no register; a global/threadvar/computed
  ## lvalue must have its address materialized. `staged` receives the register to
  ## `giveBack`, or `NoReg`.
  staged = NoReg
  if loc.kind == NamedStack:
    return slotEnd(loc.name)
  if loc.kind == Field:                                 # a nested aggregate field
    let (d, gbTmp) = g.materializeGlobBase(loc, NoReg)
    staged = g.pickStagingSealed("an aggregate-copy field address", AddrSlot)
    g.emFieldAddr(d, staged)
    g.giveBack gbTmp                                    # its address is in `staged` now
    return regEnd(staged)
  if loc.kind == StackPtr:
    staged = g.pickStagingSealed("a spilled by-ref dst pointer", AddrSlot)
    g.ab.tree MovX64: (g.emReg staged; g.emStackMem(loc.ptrName))
    return regEnd(staged)
  staged = g.pickStagingSealed("an aggregate-copy dst address", ScalarSlot)
  g.aggrAddrLoc(loc, staged)
  regEnd(staged)

proc genAggrCopyStore*(g: var CodeGen; rhs: Cursor; dst: Location; size: int) =
  ## THE whole-aggregate copy `dst = rhs`: reduce each side to the form the machine can
  ## address it in (`aggrDstEnd`/`aggrSrcEnd`), then `copyAggr`. ONE path for every
  ## (destination form × source form). The working registers come from the emit-time
  ## STAGING set (the R11 bridge + free caller-saved), NOT the allocator pool, so the copy
  ## never starves when register-homed locals fill the pool; each is sealed before the next
  ## is picked (and before address computation, which may itself stage), so they stay
  ## disjoint.
  ##
  ## The count is TIERED by operand form rather than fixed at three: a named `(s)` slot on
  ## either side is addressed straight off rsp and needs no register at all, so two named
  ## ends cost one register (the transfer), one named end costs two, and only a copy
  ## between two COMPUTED addresses costs three. Three-for-everything was self-inflicted —
  ## the price of "reduce both sides to an address" — and it is what ran the staging pool
  ## dry once `-d:danger` filled every volatile with a call-free local.
  g.bridgeStep("a whole-aggregate copy", bdTwoInRegs)
  if dst.kind == InRegPair:
    var tn = NoTypeSym
    if not cursorIsNil(dst.typ.typ) and dst.typ.typ.kind == Symbol:
      tn = dst.typ.typ.symId
    elif rhs.kind == Symbol:
      tn = g.varType.getOrDefault(rhs.symId, NoTypeSym)
    if tn == NoTypeSym:
      let t = g.getType(rhs)
      if t.kind == Symbol: tn = t.symId
    var dwords: seq[Reg] = @[dst.r0]
    if dst.r1 != NoReg: dwords.add dst.r1
    if rhs.kind == Symbol:
      g.structToRegs(rhs.symId, tn, dwords)
    else:
      g.emitLvalue(rhs)
      let srcAddr = g.pickStagingSealed("an InRegPair copy src address", ScalarSlot)
      g.aggrAddrInto(rhs, srcAddr, addrSlot(), doBind = false)
      g.marshalAggrFromAddr(srcAddr, tn, dwords)
      g.freeLvalTemps(rhs)
      g.giveBack srcAddr
    return
  if rhs.kind == Symbol:
    let sh = g.plan.homeOfSym(rhs.symId)   # an InRegPair is a whole-proc param home
    if sh.kind == InRegPair:
      let tn = g.varType.getOrDefault(rhs.symId)
      var words: seq[Reg] = @[sh.r0]
      if sh.r1 != NoReg: words.add sh.r1
      if dst.kind == NamedStack:
        g.regsToStruct(dst.name, tn, words)
      else:
        var dstAddr = NoReg
        let dstE = g.aggrDstEnd(dst, dstAddr)
        if dstE.slot != NoSymId:
          g.regsToStruct(dstE.slot, tn, words)
        else:
          g.regsToStructThroughPtr(dstE.reg, tn, words)
        g.giveBack dstAddr
      return
  if dst.kind == Mem:
    g.emitLvalue(dst.cur)                  # pick the dst lvalue's embedded values
  var dstAddr = NoReg
  let dstE = g.aggrDstEnd(dst, dstAddr)                                  # &dst (or its slot)
  if dst.kind == Mem: g.freeLvalTemps(dst.cur)
  var srcAddr = NoReg
  let srcE =
    if rhs.kind == Symbol: g.aggrSrcEnd(rhs.symId, srcAddr)
    else:
      g.emitLvalue(rhs)                    # pick the src lvalue's embedded values
      srcAddr = g.pickStagingSealed("an aggregate-copy src address", ScalarSlot)
      g.aggrAddrInto(rhs, srcAddr, addrSlot(), doBind = false)
      g.freeLvalTemps(rhs)
      regEnd(srcAddr)
  # In the top tier both addresses have already consumed the R11 bridge, so the per-word
  # transfer register is a third staging pick and can genuinely fail under pressure. Fall
  # back to the pool register `allocAggrCopy` reserved for exactly this (it can demote a
  # local; the emitter cannot). Staging succeeds in the common case, and then the
  # reserved register simply goes unused.
  var tmp = g.pickStagingScratch()
  if tmp == NoReg:
    tmp = g.pickHeldReg()        # non-demoting callee-saved grab (freed right after)
  if tmp == NoReg:
    tmp = g.pickStagingSealed("an aggregate-copy transfer register", AddrSlot)
  else:
    g.releaseStaleName(tmp)      # drop a dead binding so `(rebind)` is legal
    g.plan.seal tmp
    g.bindTemp(tmp, AddrSlot)
  g.copyAggr(dstE, srcE, size, tmp)
  g.giveBack tmp                                                 # unbinds + unseals the bridge
  g.giveBack srcAddr; g.giveBack dstAddr                         # unbind + unseal (NoReg ⇒ no-op)

proc rmwMemOp(ek: LengExpr): tuple[op: X64Inst, ok: bool] =
  ## The ALU ops nifasm will encode with a MEMORY destination — see the
  ## `dest.kind == okMem` arms of `x64/instr.nim`. `mul` is absent because x86-64
  ## has no `imul m, r`, and the shifts because nifasm refuses one outright
  ## ("Shift destination cannot be memory": the count would have to be `cl`).
  case ek
  of AddC: (AddX64, true)
  of SubC: (SubX64, true)
  of BitandC: (AndX64, true)
  of BitorC: (OrX64, true)
  of BitxorC: (XorX64, true)
  else: (AddX64, false)

proc rmwIntOperand(g: var CodeGen; c: Cursor): bool =
  ## May `c` take part in a folded ALU op — as its memory destination or as its
  ## source? nifasm's `checkIntegerArithmetic`/`checkArithCompatible` admit exactly
  ## the SIZED integers: no pointer of any kind (Leng has no pointer arithmetic),
  ## and no `(c 8)` either — a char is `AUInt` in a slot but its own kind to nifasm,
  ## so the slot class alone is not the question to ask.
  if c.kind in {IntLit, UIntLit}: return true      # a literal is typed by where it goes
  if c.kind == TagLit and c.exprKind in {SufC, ParC}:
    # `(suf 1 "i32")` is how a front end spells a typed literal, and `exprSlot`
    # deliberately does NOT honour an integer suffix — it recurses to the bare
    # literal, whose slot carries no type cursor at all. So ask the literal.
    var t = c; inc t
    return g.rmwIntOperand(t)
  let s = g.exprSlot(c)
  if s.cls notin {AInt, AUInt} or cursorIsNil(s.typ): return false
  var t = s.typ
  result = resolveType(g.prog, t).typeKind in {LengType.IT, LengType.UT}

proc rmwStripConv(g: var CodeGen; c: Cursor; memBits: int): Cursor =
  ## Peel a `(conv (i W) x)` / `(cast (i W) x)` off an RMW source when `W >= memBits`.
  ## The folded instruction reads only the DESTINATION's width, and the low `memBits`
  ## bits of `x` and of `intW(x)` are the same bits — so the conversion is dead, and
  ## with it the `mov`+`movsx` pair that materializes it. `c.free += int32(size)`
  ## becomes the one `add %r9d, 0x30(%rcx)` gcc emits, instead of three instructions.
  ## A NARROWING conversion (`W < memBits`) is not dead: there the truncated value
  ## would have to be re-extended to the destination's width first.
  result = c
  while result.kind == TagLit and result.exprKind in {ConvC, CastC}:
    var t = result; inc t                          # the target type
    let tt = resolveType(g.prog, t)
    if tt.typeKind notin {LengType.IT, LengType.UT}: break
    if typeBits(tt) < memBits: break
    var inner = t; skip inner
    if not inner.hasMore or not g.rmwIntOperand(inner): break
    result = inner

proc tryRmwStore*(g: var CodeGen; lhs: Cursor): bool =
  ## `x.f = x.f <op> v` as ONE instruction — `(add (mem x.f) v)` — instead of the
  ## load, the ALU op on a temp and the store back that `genStore` would emit.
  ##
  ## Three instructions become one, and the sign extensions go with them: an `(i 32)`
  ## field read into a 64-bit temp needs a `movsx` in and a truncating `mov` out,
  ## while the folded form runs at the field's own width (`intMemAccess(dest.typ).bits`).
  ## In the allocator's `rawDealloc` the three sites `a.occ -= size`,
  ## `c.free += size` and `inc c.foreignCells` cost 14 instructions unfolded and 3
  ## folded — 33 % of that proc's hot path.
  ##
  ## `lhs` is the assignment target and its sibling is the rhs. Returns false — having
  ## emitted nothing — for every shape that does not fold, and the caller falls through
  ## to the general store.
  ##
  ## WHAT MAKES IT SOUND. The fold moves the destination's READ from before the rhs
  ## to the instruction itself, so the rhs must not be able to write that location:
  ## hence no call in it. It also evaluates the address ONCE instead of twice, which
  ## is strictly safer. Flags are the other thing an ALU op costs that a `mov` does
  ## not, and `scanCondFusions` only ever fuses a compare across statements that emit
  ## NO machine code — an assignment is not one of those either way, so a fold here
  ## can never be the statement that separates a fused compare from its branch.
  if not g.isFoldableMemLeaf(lhs): return false     # dot/deref/at/pat, and not a
                                                    # field of a register-homed pair
  var rhs = lhs; skip rhs
  if rhs.kind != TagLit: return false
  let (op, ok) = rmwMemOp(rhs.exprKind)
  if not ok: return false
  var aC, bC: Cursor
  block:
    var cc = rhs
    cc.into:
      skip cc                                       # the result type
      if not cc.hasMore: return false
      aC = cc; skip cc
      if not cc.hasMore: return false
      bC = cc; skip cc
      if cc.hasMore: return false                   # not the (op T a b) shape
  # Which operand IS the destination? Position 0 always; position 1 only when the
  # operator is commutative — `x.f = v - x.f` is not a read-modify-write of `x.f`.
  var srcC: Cursor
  if sameTree(aC, lhs): srcC = bC
  elif commutativeExpr(rhs.exprKind) and sameTree(bC, lhs): srcC = aC
  else: return false
  if subtreeHasCall(srcC, g.prog.memIntrinsics): return false   # see WHAT MAKES IT SOUND
  if not g.rmwIntOperand(lhs) or not g.rmwIntOperand(srcC): return false
  srcC = g.rmwStripConv(srcC, g.exprSlot(lhs).size * 8)
  # The source value FIRST, then the lvalue's address parts — the order (and the
  # reason for it) that `genStore`'s scalar arm spells out. `regOrImm` is the
  # operand-B constraint this instruction shape was written for: x86 allows one
  # memory operand, so a stack-homed source is loaded rather than folded.
  var v = regOrImm(ScalarSlot)
  g.emitValue(srcC, v)
  var staging = NoReg
  if v.kind in {NamedStack, Mem}:                   # demoted (stolen) local → a register
    staging = g.pickStagingSealed("an rmw source", v.typ)
    g.emitLoadLoc(v, staging)
    v = regLoc(staging, v.typ)
  elif v.kind == Imm and (v.ival < low(int32).int64 or v.ival > high(int32).int64):
    # nifasm's memory-destination arm encodes the immediate as an `int32`; a wider
    # one has to travel in a register (`emitBin` guards its own imm fold the same way).
    staging = g.pickStagingSealed("an rmw imm64 source", ScalarSlot)
    g.movImm(staging, v.ival)
    v = regLoc(staging, ScalarSlot)
  g.emitLvalue(lhs, dontCare, isStore = false)
  g.prematLval(lhs, foldDisp = true)
  g.ab.tree op:
    g.emMemLval(lhs)
    case v.kind
    of Imm: g.emImm(v)
    of InReg: g.emReg v.r
    else: raiseAssert "arkham x64n: rmw source " & $v.kind
  # Both releases, as `genStore` does: `freeLvalTemps` gives back the computed
  # index/pointer values, `unbindLvalTemps` the staging `prematLval` took — a
  # transient global base among them. With only the first, every `H[k] += v` on
  # a global array leaked one sealed register until the pool ran dry.
  g.unbindLvalTemps(lhs)
  g.freeLvalTemps(lhs)
  if staging != NoReg: g.giveBack staging
  elif v.kind == InReg and v.isTemp: g.unbindTemp(v.r)
  return true

proc resultBufferObservable(g: CodeGen; dst: Location; call: Cursor): bool =
  ## May the callee of `call` reach `dst` other than as its result buffer?
  ## `lengaa` answers for the program's own variables; a back-end temp (a
  ## `NamedStack` name the facts do not declare) is fresh, and a global or
  ## thread-local is always reachable.
  case dst.kind
  of NamedStack:
    # A declaration's own initializer: nothing can point at storage that does
    # not exist yet (a pointer kept from a previous loop iteration is dangling).
    result = dst.name != g.initDecl and g.aaFacts.declares(dst.name) and
             g.aaFacts.symMayBeObserved(dst.name, call)
  of StackPtr: result = g.aaFacts.symMayBeObserved(dst.ptrName, call)
  of Mem:
    result = dst.cur.kind != Symbol or
             g.aaFacts.symMayBeObserved(dst.cur.symId, call)
  else: result = true

proc genStore*(g: var CodeGen; rhs: Cursor; dst: Location) =
  ## The general destination-passing store of the value core. An aggregate COPY (symbol /
  ## lvalue source) goes through the ONE `genAggrCopyStore` regardless of destination form;
  ## constructors/calls/baseobj PRODUCE into the destination per-form; a scalar/float
  ## destination goes through `storeScalar`.
  g.bridgeStep("`genStore`")
  let (dstAggr, aggrSize) = g.dstAggrInfo(dst)
  if dstAggr and isAggrCopySrc(rhs):                     # the ONE whole-aggregate copy path
    g.genAggrCopyStore(rhs, dst, aggrSize)
    return
  if dstAggr and rhs.kind == TagLit and rhs.exprKind in {OconstrC, AconstrC} and
     constrReadsDst(rhs, dst, ordered = constrIsOrdered(g.prog, rhs)):
    # `v = V(x: p, y: v.x / p)`: the constructor is evaluated before the store,
    # but building it field by field INTO `v` overwrites `v.x` before `y` reads
    # it. Build into a fresh `aggtmp` slot, then copy the whole aggregate.
    let pos = cursorToPosition(g.buf[], rhs)
    let home = g.lengSym(synth("aggtmp") & $pos & ".0")
    var tcur = rhs; inc tcur                              # the constructed type
    g.emTypedStackVar(home, tcur)
    if tcur.kind == Symbol: g.varType[home] = tcur.symId
    g.genStore(rhs, namedStackLoc(home, g.exprSlot(rhs)))
    # `&dst` and a data word at once (`genAggrCopyStore`'s budget).
    g.bridgeRaise(bdTwoInRegs, "a self-reading constructor copy")
    if dst.kind == Mem: g.emitLvalue(dst.cur)
    var dstAddr = NoReg
    let dstE = g.aggrDstEnd(dst, dstAddr)
    if dst.kind == Mem: g.freeLvalTemps(dst.cur)
    var tmp = g.pickStagingSealed("a self-reading constructor copy", AddrSlot)
    g.copyAggr(dstE, AggrEnd(slot: home, reg: NoReg), aggrSize, tmp)
    g.giveBack tmp
    g.giveBack dstAddr
    return
  if dstAggr and rhs.kind == TagLit and rhs.exprKind == CallC and
     g.callConvOf(rhs).passesByRef(aggrSize):
    # A >16B result travels through a hidden pointer, and the callee may build it
    # IN PLACE (`lengaa.nrvoLocal`), writing the buffer before it is done reading
    # its inputs. So the buffer must be something the callee cannot reach — the C
    # ABI's rule, and the caller half of `lengaa`'s contract. A destination that
    # cannot promise that gets a fresh temp and a copy.
    if g.resultBufferObservable(dst, rhs):
      let pos = cursorToPosition(g.buf[], rhs)
      let home = g.lengSym(synth("restmp") & $pos & ".0")
      let tcur = g.getType(rhs)
      g.emTypedStackVar(home, tcur)
      if tcur.kind == Symbol: g.varType[home] = tcur.symId
      g.genStore(rhs, namedStackLoc(home, g.exprSlot(rhs)))   # a temp: unobservable
      # The copy holds `&dst` and a data word at once (`genAggrCopyStore`'s budget).
      g.bridgeRaise(bdTwoInRegs, "a call result copy")
      if dst.kind == Mem: g.emitLvalue(dst.cur)
      var dstAddr = NoReg
      let dstE = g.aggrDstEnd(dst, dstAddr)
      if dst.kind == Mem: g.freeLvalTemps(dst.cur)
      var tmp = g.pickStagingSealed("a call result copy", AddrSlot)
      g.copyAggr(dstE, AggrEnd(slot: home, reg: NoReg), aggrSize, tmp)
      g.giveBack tmp
      g.giveBack dstAddr
      return
    if dst.kind == Mem and dst.cur.kind == Symbol:
      # A pointer-homed aggregate (a by-ref param, or this proc's own result built
      # in place): its register already holds the buffer address to pass on.
      let home = g.plan.homeOfSym(dst.cur.symId)
      if home.kind == InReg:
        let hidden = g.callConvOf(rhs).intArgRegs[0]
        let w = g.emCallerSaveOpen()                       # see the NamedStack arm below
        g.dropStaleBinding(hidden)
        g.movReg(hidden, home.r)
        var d = dontCare
        g.emitCall(rhs, d, hiddenPtr = true)
        g.emCallerSaveClose(w, d)
        return
  if rhs.kind == TagLit and rhs.exprKind in {ConvC, CastC} and
     g.exprSlot(rhs).kind == AMem:
    # A distinct / representation-preserving conversion of an AGGREGATE (`Path(s)` for
    # `Path = distinct string`) is byte-transparent — store its underlying operand into
    # the same destination (allocator twin in `allocStore`).
    var inner = rhs
    inner.into:
      skip inner                                         # the target type
      g.genStore(inner, dst)                     # the operand → same dest
      while inner.hasMore: skip inner
    return
  if dst.kind in {NamedStack, StackPtr} and dst.typ.kind == AMem:
    # `StackPtr` reaches its aggregate through the slot's pointer; `NamedStack` IS it.
    let dstVar = (if dst.kind == StackPtr: dst.ptrName else: dst.name)
    let tn = (if dst.kind == StackPtr: dst.pointeeType else: g.varType.getOrQuit(dstVar))
    if rhs.kind == TagLit and rhs.exprKind == OconstrC:
      g.genConstr(rhs, dst)                              # build object field-by-field
    elif rhs.kind == TagLit and rhs.exprKind == AconstrC:
      g.genAconstr(rhs, dst)                              # build array element-by-element
    elif rhs.kind == TagLit and rhs.exprKind == CallC:   # call-returned aggregate
      let cc = g.callConvOf(rhs)                         # the CALLEE's result convention
      let hidden = cc.intArgRegs[0]
      if cc.passesByRef(aggrByteSize(g.prog, tn)):       # pass &dst as the hidden result ptr
        # The window opens BEFORE `&dst` is written into rdi. rdi is an ABI argument
        # register and may be a caller-saved local's home; writing it here — outside
        # `emitCall`, which is where the save would otherwise happen — destroys that
        # value in place. (nifasm forbids naming a register that carries a live
        # binding, so the write comes out as `(lea <thatlocal> …)` and the corruption
        # is invisible to any scan for raw register operands.)
        let w = g.emCallerSaveOpen()
        g.dropStaleBinding(hidden)
        if dst.kind == StackPtr:
          g.ab.tree MovX64: (g.emReg hidden; g.emStackMem(dst.ptrName))  # slot holds &aggregate
        else:
          g.emStackAddr(hidden, dstVar)
        var d = dontCare
        g.emitCall(rhs, d, hiddenPtr = true)             # the callee writes through it
        g.emCallerSaveClose(w, d)
      else:
        var d = dontCare
        g.emitCall(rhs, d)                               # ≤16B result in rax:rdx
        g.releaseRetRegs()
        g.regsToStruct(dstVar, tn, x64RetRegs)
    elif rhs.kind == TagLit and rhs.exprKind == BaseobjC:
      g.genBaseobj(rhs, dst)                    # object→base slice
    else: raiseAssert "arkham x64n: aggregate store rhs " & $rhs.exprKind
  elif dst.kind in {Glob, Tvar} and dst.typ.kind == AFloat:  # float global / threadvar
    # `dst.typ` is the global's own float slot and `gbits` below already
    # trusts it; the VALUE has to trust it too, or a float literal builds the
    # double pattern and the store writes its low half — `gf = 3.5'f32` on a
    # `float32` global stored 0.0.
    var fv = Location(kind: Undef, typ: dst.typ)
    g.emitFValue(rhs, fv)                                # rhs → an xmm
    let gbits = if dst.typ.size == 4: 32 else: 64
    let f = g.fregOperand(fv, gbits, "a spilled float global store")
    let op = if gbits == 32: MovssX64 else: MovsdX64
    # &dst is re-derived into a transient here (no call since the rhs), so the allocator
    # reserves nothing — matching the scalar global store. Type the address `(ptr (f N))`
    # so the `(mem p)` deref carries the precise float type (nifasm is strict). `emSymAddr`
    # handles a global (RIP-rel lea) or a thread-local (FS base + offset) uniformly.
    var pSlot = ScalarSlot
    if not cursorIsNil(dst.typ.typ): pSlot = typeToSlot(g.prog.ptrTypeOf(dst.typ.typ))
    let addrT = g.pickStagingSealed("a float global store address", pSlot)
    g.emSymAddr(addrT, dst)
    g.ab.tree op:
      g.ab.tree MemX: g.emReg addrT
      g.emFReg f
    g.giveBack addrT
    g.freeFOperand(fv, f)
  elif dst.kind in {Glob, Tvar} and dst.typ.kind == AMem:
    # Aggregate store into a module-level symbol — a global OR a thread-local. Compute
    # `&dst` into a pointer (via `emSymAddr`, the ONE address-of for either kind) and
    # build/copy the aggregate THROUGH that pointer — an `oconstr` field-by-field, an
    # array by element, a call by its ABI (>16B → &dst as the hidden result pointer in
    # rdi; ≤16B → the result regs stored through &dst). The build dispatches only on the
    # RHS kind; global-vs-threadvar lives entirely in `emSymAddr`. The address temp
    # is a callee-saved survivor picked at emission (`takeHeld`).
    if rhs.kind == TagLit and rhs.exprKind == CallC and
       g.callConvOf(rhs).passesByRef(dst.typ.size):
      let hidden = g.callConvOf(rhs).intArgRegs[0]
      let w = g.emCallerSaveOpen()                       # the pointer first: see the sibling site
      g.dropStaleBinding(hidden)
      g.emSymAddr(hidden, dst)                           # &dst is the hidden result ptr
      var d = dontCare
      g.emitCall(rhs, d, hiddenPtr = true)               # callee writes through rdi
      g.emCallerSaveClose(w, d)
    else:
      # `spilled`: the address survivor could not get a callee-saved register
      # (totality backstop), so no register holds `&dst` across the build —
      # re-derive it per use instead (the address is re-derivable for either kind).
      var survivor = NoReg                               # the callee-saved &dst holder
      let heldLoc = g.takeHeld("an aggregate global &g", canSpill = true)
      let spilled = heldLoc.kind == NamedStack
      if not spilled: survivor = heldLoc.r
      if rhs.kind == TagLit and rhs.exprKind == OconstrC:
        if spilled:
          g.constrFieldStores(rhs, dst)                  # Glob/Tvar base: &dst re-derived per field
        else:
          g.bindTemp(survivor, ScalarSlot)
          g.emSymAddr(survivor, dst)
          g.constrFieldStores(rhs, regLoc(survivor, dst.typ))  # build field-by-field through &dst
          g.unbindTemp(survivor)
      elif rhs.kind == TagLit and rhs.exprKind == AconstrC:
        # &dst held for the element loop: a transient when spilled (correct unless an
        # element value itself calls under genuine exhaustion — astronomically rare; a
        # literal-element array has none), else the reserved survivor.
        let addrT = if spilled: g.pickStagingSealed("a spilled aconstr sym base", AddrSlot)
                    else: (g.bindTemp(survivor, ScalarSlot); survivor)
        g.emSymAddr(addrT, dst)
        var atc = rhs; inc atc                            # the array type
        let elemTy = innerType(g.prog, resolveType(g.prog, atc))
        if isEmptyAconstr(rhs):
          g.genZeroFill(addrT, typeSizeAlign(g.prog, atc)[0])  # the all-zero array
        else:
          g.aconstrElemStores(rhs, i, g.emPtrElemMem(addrT, elemTy, i))
        if spilled: g.giveBack addrT else: g.unbindTemp(addrT)
      elif rhs.kind == TagLit and rhs.exprKind == CallC:  # ≤16B result in rax:rdx
        var d = dontCare
        g.emitCall(rhs, d)
        g.releaseRetRegs()
        # lea AFTER the call (rax:rdx hold the result): a transient when spilled, sealing
        # the result regs so the pick avoids them; else the reserved survivor.
        var addrT: Reg
        if spilled:
          g.plan.seal {RAX, RDX}
          addrT = g.pickStagingSealed("a spilled call-result sym base", AddrSlot)
          g.plan.unseal {RAX, RDX}
        else:
          addrT = survivor; g.bindTemp(addrT, ScalarSlot)
        g.emSymAddr(addrT, dst)
        g.regsToStructThroughPtr(addrT, g.getType(rhs).symId, x64RetRegs)
        if spilled: g.giveBack addrT else: g.unbindTemp(addrT)
      else: raiseAssert "arkham x64n: aggregate sym store rhs " & $rhs.exprKind
      g.freeVal(heldLoc)
  elif dst.kind in {Glob, Tvar}:                         # scalar/pointer global / threadvar
    var v = needsReg(ScalarSlot)                         # single-use rhs (allocSingleUse's shape)
    g.emitValue(rhs, v)
    var glbStaging = NoReg
    if v.kind in {NamedStack, Mem}:                      # demoted (stolen) local rhs → reg
      glbStaging = g.pickStagingSealed("a global store rhs", v.typ)
      g.emitLoadLoc(v, glbStaging)
      v = regLoc(glbStaging, v.typ)
    assert v.kind == InReg, "arkham x64n: global store rhs " & $v.kind
    case dst.kind
    of Tvar:
      if g.prog.windows:                                 # no folded form
        g.winTvarMov(dst, v.r, load = false)
      else:                                              # nifasm resolves FS:[off]
        g.ab.tree MovX64:
          g.ab.sym dst.name
          g.emReg v.r
    of Glob:                                             # &g into a transient, then store
      if g.globalFoldsIntoAccess(dst.name, false, v.r):
        g.ab.tree GstoreX64: (g.emReg v.r; g.ab.sym g.prog.gvarRefName(dst.name))
        if glbStaging != NoReg: g.giveBack glbStaging
        elif v.isTemp: g.unbindTemp(v.r)
        return
      # Type the address temp as `(ptr <globalType>)` so the `(mem p)` deref carries the
      # global's PRECISE type — a typed-pointer value into a pointer global would
      # otherwise mismatch a generic mem (nifasm is strict; see `scalarMemMov`).
      var pSlot = ScalarSlot
      if not cursorIsNil(dst.typ.typ): pSlot = typeToSlot(g.prog.ptrTypeOf(dst.typ.typ))
      # The address is re-derived here (no call since the rhs), so a transient staging
      # register suffices — no allocator-reserved survivor.
      let addrT = g.pickStagingSealed("a global store address", pSlot,
                    avoid = (if v.kind == InReg: v.r else: NoReg))
      g.emGlobalAddr(addrT, dst.name)
      g.ab.tree MovX64:
        g.ab.tree MemX: g.emReg addrT
        g.emReg v.r
      g.giveBack addrT
    else: discard
    if glbStaging != NoReg: g.giveBack glbStaging
    elif v.isTemp: g.unbindTemp(v.r)
  elif dst.kind == Mem:                                  # store through a complex lvalue (dot/deref/at)
    let wr = g.pairFieldReg(dst.cur)
    if wr != NoReg:
      var v = regLoc(wr, if dst.typ.size > 0: dst.typ else: ScalarSlot)
      g.emitValue(rhs, v)
      return
    # (A whole-aggregate copy through an `Mem` lvalue went through `genAggrCopyStore` at
    # the top; here the rhs PRODUCES into the address — a constructor or a scalar/float.)
    let lhs = dst.cur
    # A global aggregate base needs an address scratch, held across the rhs; bind it so
    # prematLval's `lea scratch, &g` emits a checked name.
    # Only a CONSTRUCTOR build needs `&g` held across the rhs; a scalar store
    # emits the rhs FIRST (fused order), so its global base is a transient
    # premat staging pick (the dontCare marker) — no survivor, no exhaustion.
    var globScratch = NoReg
    var globHeld = dontCare
    if (rhs.kind == TagLit and rhs.exprKind in {OconstrC, AconstrC}) and
       g.lvalueGlobalBase(lhs):
      globHeld = g.takeHeld("a global address")
      globScratch = globHeld.r
    if globScratch != NoReg: g.bindTemp(globScratch, AsmSlot(cls: AInt, size: 8, align: 8))
    let globBaseLoc = (if globScratch != NoReg: regLoc(globScratch, ScalarSlot)
                       else: dontCare)
    if rhs.kind == TagLit and rhs.exprKind == OconstrC:
      g.emitLvalue(lhs, globBaseLoc, isStore = true)
      g.genConstrIntoLval(rhs, lhs)                       # build field-by-field into the address
      g.freeLvalTemps(lhs)
    elif rhs.kind == TagLit and rhs.exprKind == AconstrC:
      g.emitLvalue(lhs, globBaseLoc, isStore = true)
      g.genAconstrIntoLval(rhs, lhs)                      # build array element-by-element
      g.freeLvalTemps(lhs)
    else:
      # Evaluate the rhs BEFORE materializing the lhs base. A stack-homed `deref`/`at`
      # base pointer is reloaded into a fresh STAGING register at emit time (see
      # `reloadMemBase`), which the register allocator does not track — so if the base
      # were materialized first, evaluating the rhs (whose value-core temps the
      # allocator DID place) could land on that staging register and clobber the base.
      # This is exactly the self-referencing field store `x.f = g(x.f)` (e.g. the
      # allocator's `next.prevSize = size or (next.prevSize and 1)`): the rhs re-reads
      # `next.prevSize` through its own base, overwriting the not-yet-consumed store
      # base. Emitting the base AFTER the rhs makes `pickStagingScratch` avoid the live
      # rhs value (it is a `boundTemp`) and reuse a now-dead rhs intermediate's register.
      # Safe to reorder: hexer un-nests, so every lvalue-embedded value is an idempotent
      # symbol/immediate load. `prematLval(lhs)` therefore moves down to just before
      # each store's `emLvalAddr(lhs)`.
      # If the rhs is a sub-width int bin-arith stored into this (same-or-narrower)
      # integer field, the store truncates → its `shl;sar` re-normalize is dead.
      let savedSuppress = g.binNormSuppressPos
      block:
        let dstTyR = resolveType(g.prog, g.getType(lhs))
        let w = if isPtrType(dstTyR): 8 else: typeToSlot(dstTyR).size
        g.binNormSuppressPos = g.binStoreSuppressPos(rhs, w)
      var v: Location
      if g.isFloatExpr(rhs):
        # The DESTINATION's slot, not `dontCare` — the same reason as in
        # `genFieldStore`: a float literal takes its bit pattern from the
        # destination slot and the store below takes its width from `v.typ`,
        # so an unseeded `a[0] = 1.0'f32` wrote the double pattern over the
        # element's neighbour and read back as 0.0.
        let lhsSlot = g.exprSlot(lhs)
        v = (if lhsSlot.kind == AFloat: Location(kind: Undef, typ: lhsSlot)
             else: dontCare)
        g.emitFValue(rhs, v)                              # rhs value FIRST
      else:
        v = needsReg(ScalarSlot)
        g.emitValue(rhs, v)
      # lvalue picks AFTER the rhs: the live rhs value is a bound temp, so the
      # picks (and later premat staging) cannot land on it. `isStore=false`:
      # a global base stages transiently — nothing to survive, the rhs is done.
      g.emitLvalue(lhs, globBaseLoc, isStore = false)
      g.binNormSuppressPos = savedSuppress
      let floatRhs = v.kind == InFReg or
                     (v.kind in {NamedStack, Mem} and v.typ.isFloat)
      if floatRhs:                                        # float store
        let bits = fmovBits(v.typ)
        if v.kind != InFReg:                              # demoted (stolen) float local → staging xmm
          let fs = g.pickFStagingSealed("a memory store rhs")
          g.floatMemMov(v, fs, bits, load = true)
          g.prematLval(lhs, foldDisp = true)                               # base regs AFTER the rhs is secured
          g.ab.tree fmovInst(bits):
            g.emMemLval(lhs)
            g.emFReg fs
          g.rb.unsealF fs
        else:
          g.prematLval(lhs, foldDisp = true)
          g.ab.tree fmovInst(bits):
            g.emMemLval(lhs)
            g.emFReg v.f
          if v.isTemp: g.unbindFTmp(v.f)
      else:                                               # integer/immediate store
        # A POINTER destination field reinterprets the source register via
        # `(cast <fieldType> reg)`: nifasm is strict, so an `(i 64)` reg (e.g. a
        # materialized `nil`, or pointer arithmetic) cannot move into a `(ptr T)`
        # field without it (mirrors genConstr's pointer-field store).
        var dstTy = resolveType(g.prog, g.getType(lhs))
        let dstPtr = isPtrType(dstTy)
        var rhsStaging = NoReg
        if v.kind in {NamedStack, Mem}:                   # demoted (stolen) local → staging reg
          rhsStaging = g.pickStagingSealed("a memory store rhs", v.typ)
          g.emitLoadLoc(v, rhsStaging)
          v = regLoc(rhsStaging, v.typ)
        g.prematLval(lhs, foldDisp = true)                                  # base regs AFTER the rhs is secured
        g.ab.tree MovX64:
          g.emMemLval(lhs)
          case v.kind
          of Imm: g.emImm(v)
          of InReg:
            if dstPtr:
              g.ab.tree CastX:
                g.genTypeBody(dstTy)
                g.emReg v.r
            else:
              g.emReg v.r
          else: raiseAssert "arkham x64n: store rhs " & $v.kind
        if rhsStaging != NoReg: g.giveBack rhsStaging
        elif v.kind == InReg and v.isTemp: g.unbindTemp(v.r)
      g.unbindLvalTemps(lhs)                              # release embedded base/index temps
      g.freeLvalTemps(lhs)
    if globScratch != NoReg: g.unbindTemp(globScratch)
    g.freeVal(globHeld)
  elif dst.kind == Field:                                # a field within an aggregate
    g.genFieldStore(dst, rhs)
  else:                                                  # scalar / float home (reg or `(s)` slot)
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
      var v = g.takeFTmp(dst.typ)            # carry the precise (f N) width
      g.emitFValue(rhs, v)
      g.storeScalar(dst, v)
    else:
      var v = needsReg(dst.typ)
      g.emitValue(rhs, v)
      g.storeScalar(dst, v)

# ── emitBin's two operand-side helpers ───────────────────────────────────────
proc foldInto(g: var CodeGen; fop: X64Inst; rD: Reg; loc: Location; cur: Cursor; typ: AsmSlot) =
  ## `rD op= loc` for a LEAF location; `cur` is its node (a memory fold materializes
  ## its address from it). A 64-bit immediate stages through a register.
  case loc.kind
  of Imm:
    if loc.ival < low(int32).int64 or loc.ival > high(int32).int64:
      # The staging register holds a 64-bit immediate, so it is bound 64 bits
      # wide whatever `typ` says: a sub-width slot (the `u8` of an outer
      # conversion's destination) made `(mov (u 8) 4294967295)`, which nifasm
      # rightly rejects.
      let wide = if typ.size >= 8: typ else: AsmSlot(cls: typ.cls, size: 8, align: 8)
      let s = g.pickStagingSealed("a bin imm64", wide)
      g.movImm(s, loc.ival)
      g.binReg(fop, rD, s)
      g.giveBack s
    else: g.binImm(fop, rD, loc.ival)
  of InReg: g.binReg(fop, rD, loc.r)
  of NamedStack, Mem: g.binFold(fop, rD, loc, cur)   # sub-width field → load+extend
  else: raiseAssert "arkham x64n: bin leaf operand " & $loc.kind

proc leafLoc(g: var CodeGen; cur: Cursor; isMem, deferOk: bool; deferred: var bool): Location =
  ## A leaf's location. A memory leaf is DEFERRED when `deferOk` allows: its
  ## embedded base/index values are picked now (`emitLvalue`), the access itself
  ## folds into the consuming instruction, and `freeLvalTemps` releases the picks
  ## after. Otherwise the leaf resolves through `emitValue` with a dont-care
  ## destination: an immediate stays an `Imm`, a symbol is its home (or the
  ## register still mirroring it, taken over), a memory leaf is loaded into a temp.
  result = dontCare
  if isMem and deferOk:
    g.emitLvalue(cur)
    result = memLoc(cur, ScalarSlot)
    deferred = true
  else:
    g.emitValue(cur, result)

# ── fused value core: unconverted-proc stubs (die as each case lands) ────────
proc emitBin*(g: var CodeGen; c: Cursor; dest: var Location) =
  ## FUSED binary-arith in vmgen's ORDER (compiler/vmgen.nim `genBinaryABC`): the
  ## operands become LOCATIONS first, the result register is chosen once both
  ## exist, then ONE placement and the op.
  ##
  ## A LEAF operand — an immediate, a symbol's home, a memory access — is never
  ## materialized early: it is read where it lives, straight into the result
  ## register (`place`) or folded as the op's second operand. Only a COMPUTED
  ## operand occupies a register while its sibling is emitted, and that register
  ## is either a BOUND temp (the pools and the staging picker stay off it) or the
  ## pinned destination itself — the latter only when the sibling is a leaf that
  ## does not read it, and `exprReadsReg` on a LEAF is a bounded check. So no
  ## half-built value sits unprotected in a home register across a recursive
  ## emission, and the seal-the-partial defence the previous shape needed (the
  ## dest-steal and staging-collision miscompiles it defended against) has
  ## nothing left to defend.
  ##
  ## Placement:
  ##   leaf op computed     the computed side accumulates (pinned dest or a temp),
  ##                        the leaf folds after it (sub: `neg` first, then add)
  ##   computed op leaf     the computed side accumulates, the leaf folds
  ##   computed op computed lhs in a bound temp, rhs wherever, RMW on the lhs temp
  ##                        — or `mov dest, T` when pinned, which is the peephole's
  ##                        copy forwarding to take, not this proc's hazard to run
  ##   leaf op leaf         `mov res, lhs ; op res, rhs` — or `op rhsTemp, lhs`
  ##                        when the rhs arrived in a dying temp (a forwarded
  ##                        mirror), with `neg` for sub
  ## A pinned destination that the rhs LOCATION is (`x = y + x`) takes the
  ## `op x, y` form; one a deferred rhs MEMORY operand reads (`x = y + a[x]`)
  ## loads that operand first. A destination the lhs reads through a memory
  ## operand (`x = a[x] + (y*2)`) is NOT the accumulator: the previous swap asked
  ## only about a bare symbol and computed `y*2` into `x` before indexing with it
  ## (tests/arkham/bin_alias_order, exit 13 on the old shape).
  let pos = cursorToPosition(g.buf[], c)
  let (op, isBin) = binArithOp(c)
  assert isBin, "arkham x64n: emitBin on a non-bin node"
  let ek = c.exprKind
  let suppressNorm = pos >= 0 and pos == g.binNormSuppressPos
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
  let isShift = ek in {ShlC, ShrC}
  let varShift = isShift and g.md.shiftCountReg != NoReg and not isConstShiftCount(rhsC)
  let pinned = dest.kind == InReg
  # `isFoldableMemLeaf`, not `isMemLeaf`: a field of a register-homed ≤16B aggregate
  # IS a GPR, so folding it as `[mem]` would address a slot that does not exist.
  # `isImmLeaf` besides `isFoldableLeaf`: the latter knows BARE literals only, and a
  # front-end spells a typed one `(suf 511u "u32")`.
  var lhsMem = g.isFoldableMemLeaf(lhsC)
  var rhsMem = g.isFoldableMemLeaf(rhsC)
  let lhsLeaf = lhsMem or g.isFoldableLeaf(lhsC) or isImmLeaf(lhsC)
  let rhsLeaf = rhsMem or g.isFoldableLeaf(rhsC) or isImmLeaf(rhsC)
  let resSlot = g.binResultSlot(resTypeC)

  # ── leaf op computed: the rhs accumulates, the leaf lhs folds after ─────────
  # (The Sethi–Ullman swap.) Not for shifts. A PINNED dest is the accumulator, so a
  # lhs that reads it — the symbol homed there (`r = r + (r shl 10)`, the `!&`
  # idiom) or a memory operand whose base/index is it (`x = a[x] + (y*2)`) —
  # takes the general path below instead: rhs into a temp, `op dest, T`. A pinned
  # caller never frees a temp handed back as `dest`, so accumulating beside the
  # dest is not an option here (it leaked one temp per `!&` and ran hashStrLong
  # into `etmp` spill slots).
  if lhsLeaf and not rhsLeaf and not isShift and (commutativeExpr(ek) or ek == SubC) and
     not (pinned and (g.exprReadsReg(lhsC, dest.r) or
                      dest.r in g.fixedRegsClobberedBy(lhsC))):
    var acc = dest
    # The accumulator receives the RHS first and only becomes the result's type at
    # `normalizeBinWidth` below, so it is minted at the RHS's type and retyped after
    # the normalizer. Minting it at the result type made the rhs fill a narrowing
    # reg→reg move.
    let accIncoming = g.exprSlot(rhsC)
    if not pinned: acc = g.takeTmp(accIncoming)
    if acc.kind == NamedStack and acc.spillTemp:
      g.produceIntoMem(c, acc)                           # pools dry: whole node via staging
      dest = acc
      return
    let rD = acc.r
    var rdst = acc
    g.emitValue(rhsC, rdst)                              # rhs → the accumulator
    if acc.isTemp and not g.rb.isBoundTemp(rD): g.bindTemp(rD, acc.typ)
    if acc.isTemp and accIncoming.cls notin {AInt, AUInt}:
      # A BOOL rhs (`r + (eq a 3)`) landed as a bool binding, and nifasm refuses
      # integer arithmetic on one. The value is a normalized 0/1, so putting the
      # result's integer type on the register now is a zero-code rebind — unlike
      # the int→int case, which stays at the incoming type until `normalizeBinWidth`.
      var rtcB = resTypeC
      g.bindTemp(rD, slotOf(g.prog, rtcB))
    var lDeferred = false
    let lLoc = g.leafLoc(lhsC, lhsMem, true, lDeferred)    # the leaf lhs: its natural place
    let foldOp = if op == SubX64: AddX64 else: op        # sub folds as add (after neg)
    let rdSeal = not g.plan.isSealed(rD) and not g.rb.isBoundTemp(rD)
    if rdSeal: g.plan.seal {rD}                          # the fold's staging picks stay off rD
    if op == SubX64:
      g.ab.tree NegX64: g.emReg rD                       # rD := -rhs
    g.foldInto(foldOp, rD, lLoc, lhsC, acc.typ)            # rD := rD <foldOp> lhs
    if lDeferred: g.freeLvalTemps(lhsC)                  # embedded picks die with the fold
    else: g.freeVal(lLoc)                                # a forwarded-mirror temp
    if not suppressNorm: g.normalizeBinWidth(resTypeC, rD, op)
    if acc.isTemp and g.rb.isBoundTemp(rD) and
       slotTypeDiffers(g.prog, accIncoming, resTypeC):
      var rtcS = resTypeC
      g.bindTemp(rD, slotOf(g.prog, rtcS))               # now it holds the result
    if rdSeal: g.plan.unseal {rD}
    dest = acc
    return

  # ── every other shape: lhs location, rhs location, THEN the result register ──
  # Two leaves, one of them a memory access, commutative op: the memory leaf is the
  # one to PLACE (`mov res, [mem]` is one instruction at any width) and the other
  # leaf folds. Folding the memory leaf costs a staging load whenever the field is
  # narrower than 8 bytes (`add r64, m32` does not exist — see `binFold`).
  if lhsLeaf and rhsLeaf and rhsMem and not lhsMem and commutativeExpr(ek):
    swap(lhsC, rhsC)
    swap(lhsMem, rhsMem)
  var lLoc: Location
  var lDeferred = false
  if lhsLeaf:
    # A deferred lhs memory operand is read at placement time, AFTER the rhs: a
    # variable shift has moved its count into rcx by then, so an address that reads
    # rcx is loaded now instead.
    # Nor is it deferred when computing that address itself runs a variable shift:
    # that writes cl over the count.
    lLoc = g.leafLoc(lhsC, lhsMem,
                   not (varShift and
                        (g.exprReadsReg(lhsC, g.md.shiftCountReg) or
                         g.md.shiftCountReg in g.fixedRegsClobberedBy(lhsC))), lDeferred)
  else:
    # A computed lhs accumulates: straight into the pinned dest when the rhs is a
    # leaf that does not read it (and the dest is not the shift-count register a
    # variable count is about to take); else into a temp minted at the OPERATOR's
    # result type, not a dont-care `(i 64)` — a Leng literal has no type of its own,
    # and `place` of an `(i 64)` temp into a `(u 32)` named dest is a narrowing
    # move nifasm rejects.
    lLoc = needsReg(resSlot)
    if pinned and rhsLeaf and not g.exprReadsReg(rhsC, dest.r) and
       dest.r notin g.fixedRegsClobberedBy(rhsC) and
       not (varShift and dest.r == g.md.shiftCountReg):
      lLoc = dest                                        # compute lhs straight into dest
    g.emitValue(lhsC, lLoc)
  # The rhs may be FORCED to overwrite a fixed register — `div`/`idiv` take rax and
  # rdx, a variable shift takes cl. A live lhs sitting in such a register has to
  # MOVE before the rhs runs: reaching this needs pressure high enough to leave the
  # lhs in rax at all — `(add (div a b) (div c d))` with every pool register held
  # left the first quotient in rax, and the second `div` overwrote it.
  if lLoc.kind == InReg and lLoc.r in g.fixedRegsClobberedBy(rhsC):
    let old = lLoc
    var safe = g.takeTmp(old.typ)                        # R10, or an etmp slot when dry
    assert not (safe.kind == InReg and
                safe.r in g.fixedRegsClobberedBy(rhsC)),
      "arkham x64n: the temp pool handed out a fixed-role register"
    if safe.kind == InReg:
      g.bindTemp(safe.r, old.typ)
      g.movReg(safe.r, old.r)
    else:
      g.emitStoreLoc(safe, old.r)                        # pools dry: park it in the slot
    g.freeVal(old)                                       # `(kill)`s the binding on rax
    lLoc = safe
  var rLoc = dontCare
  var rDeferred = false
  var countSealed: set[Reg] = {}
  if varShift:
    # x86 variable shift: the count must be in cl. A live bound TEMP there is a real
    # hazard; a (`ShiftRegOk`) HOME is interval-proved dead at every variable shift,
    # and a committed call argument in rcx was PARKED off it by the marshaller — so
    # only a temp is asserted. "Dead" is arkham's word: nifasm still sees the NAME
    # bound to the register and would type the count's store by it, so the binding
    # is retired first (exactly what the div/mod path does for rdx).
    if g.rb.isBoundTemp(g.md.shiftCountReg):
      raiseAssert "arkham: variable shift while the count register holds a live value"
    g.releaseStaleName(g.md.shiftCountReg)
    rLoc = regLoc(g.md.shiftCountReg, ScalarSlot)
    g.emitValue(rhsC, rLoc)
    # The count now lives in cl, unbound, until the shift reads it. What runs in
    # between — the result's staging, a deferred lhs address (`a[i div 24] shr
    # (i mod 24)`: the magic division's multiplier) — picks scratch registers and
    # would take rcx as free. Sealed until the op is emitted.
    if not g.plan.isSealed(g.md.shiftCountReg):
      countSealed = {g.md.shiftCountReg}
      g.plan.seal countSealed
  elif rhsLeaf:
    # A deferred rhs memory operand folds into the op, which runs AFTER the lhs is
    # placed into the result register — so it must neither read a pinned dest nor
    # overwrite it (an index that divides, a dest of rax).
    rLoc = g.leafLoc(rhsC, rhsMem,
                   not (pinned and (g.exprReadsReg(rhsC, dest.r) or
                                    dest.r in g.fixedRegsClobberedBy(rhsC))), rDeferred)
  else:
    g.emitValue(rhsC, rLoc)                              # computed rhs → a bound temp

  # ── the result register: pinned dest; else RMW on the dead lhs temp; else the
  # dead rhs temp (aliasRhs); else a fresh temp ─────────────────────────────────
  var res = dest
  case dest.kind
  of Undef, NeedsReg, RegOrImm:
    if lLoc.kind == InReg and lLoc.isTemp: res = lLoc
    elif rLoc.kind == InReg and rLoc.isTemp and not isShift and
         lLoc.kind in {InReg, Imm, NamedStack, Mem}:
      res = rLoc
    else: res = g.takeTmp(resSlot)
  else: discard
  var rD: Reg
  var resStaging = NoReg
  var resMoveOut = false                                 # `res` stands in for a pinned dest
  if res.kind in {NamedStack, Mem}:                      # incl. a takeTmp-dry etmp slot
    if lDeferred or rDeferred or rLoc.kind == NamedStack:
      g.bridgeRaise(bdTwoInRegs, "a memory bin result with a memory operand")
    resStaging = g.pickStagingSealed("a memory bin result", res.typ)
    rD = resStaging
  else:
    assert res.kind == InReg, "arkham x64n: bin result " & $res.kind
    rD = res.r
    if varShift and rD == g.md.shiftCountReg:
      # The pinned dest IS the count register: compute beside it, move in after.
      res = g.takeTmp(resSlot)
      resMoveOut = true
      if res.kind != InReg:
        resStaging = g.pickStagingSealed("a memory bin result", res.typ)
        rD = resStaging
      else:
        rD = res.r
  let aliasRhs = rLoc.kind == InReg and rLoc.r == rD and
                 not (lLoc.kind == InReg and lLoc.r == rD)
  if aliasRhs and isShift:
    raiseAssert "arkham: variable shift whose destination aliases the count register"
  let reusedLhs = lLoc.kind == InReg and lLoc.r == rD    # in-place RMW on the left temp
  let reusedRhs = rLoc.kind == InReg and rLoc.r == rD    # dest recycled the RHS temp
  # A TEMP destination is bound at the type of what LANDS IN IT — the lhs `place`
  # moves in below — not at the result type. The register only becomes the result's
  # type at `normalizeBinWidth` (the `movzx` after the op), and the retype for that
  # happens down there. Binding it at the result type up front made the lhs move
  # narrowing: `(rebind tmp1 (u 32))` then `(mov tmp1 (i 64)tmp0)`, which nifasm
  # rejects — and rightly, since nothing has converted anything yet.
  let incoming = (if lLoc.kind == InReg: lLoc.typ else: res.typ)
  if res.kind == InReg and res.isTemp and not g.rb.isBoundTemp(rD):
    g.bindTemp(rD, incoming)
  if not isPtrType(resolveType(g.prog, resTypeC)):
    let nm = g.rb.boundName(rD)
    if g.rb.isBoundTemp(rD):
      if reusedLhs or reusedRhs:                         # inherited an operand's binding
        var rtc = resTypeC
        g.bindTemp(rD, slotOf(g.prog, rtc))
    elif nm != NoSymId:
      g.rebindLocalAs(nm, rD, resTypeC)
  let rdSeal = not g.plan.isSealed(rD) and not g.rb.isBoundTemp(rD)
  if rdSeal: g.plan.seal {rD}                            # the fold's staging picks stay off rD
  if aliasRhs:
    g.foldInto(op, rD, lLoc, lhsC, res.typ)                # dest := rhs op lhs
    if op == SubX64:
      g.ab.tree NegX64: g.emReg rD                       # dest := lhs - rhs
  else:
    # `rD` may be a NAMED destination whose type is not ours to change (the retype
    # above put the result type back on it), while the lhs sits in a temp minted at
    # the dont-care `(i 64)`. Retype the TEMP instead — in Leng both operands of an
    # integer op already have the node's result type, and a rebind is zero machine
    # code — so the move below is not a narrowing one.
    if lLoc.kind == InReg and lLoc.isTemp and lLoc.r != rD and
       g.rb.isBoundTemp(lLoc.r) and not g.rb.isBoundTemp(rD) and
       slotTypeDiffers(g.prog, lLoc.typ, resTypeC):
      var rtcL = resTypeC
      g.bindTemp(lLoc.r, slotOf(g.prog, rtcL))
    let lSrc = g.forwardOf(lLoc)                         # what `place` would read
    if op == ImulX64 and rLoc.kind == Imm and g.imulleaOk(rLoc.ival) and
       lSrc.kind == InReg and lLoc.typ.cls in {AInt, AUInt}:
      # Three-operand: `dest := lhs * k` straight from the lhs register, saving the
      # `mov dest, lhs` that `place` + `binImm` would spend. `rD` is written, so
      # what it mirrored is stale — `place`'s invalidation, kept.
      g.killMirror(rD)
      g.emitImullea(rD, lSrc.r, rLoc.ival)
    else:
      g.place(lLoc, rD)                                  # dest := lhs
      g.foldInto(op, rD, rLoc, rhsC, res.typ)              # dest op= rhs
  if not suppressNorm: g.normalizeBinWidth(resTypeC, rD, op)
  # The op ran and the width was normalized, so the register now holds the RESULT.
  # Put the result's type on the temp that was bound at the incoming type above.
  if res.kind == InReg and res.isTemp and g.rb.isBoundTemp(rD) and
     slotTypeDiffers(g.prog, incoming, resTypeC):
    var rtc2 = resTypeC
    g.bindTemp(rD, slotOf(g.prog, rtc2))
  if rdSeal: g.plan.unseal {rD}
  g.plan.unseal countSealed
  if rDeferred: g.freeLvalTemps(rhsC)                    # the deferred fold's picks
  elif not reusedRhs: g.freeVal(rLoc)                    # freeVal frees only temps
  if lDeferred: g.freeLvalTemps(lhsC)
  elif not reusedLhs: g.freeVal(lLoc)
  if resMoveOut:
    g.movReg(dest.r, rD)
    if resStaging != NoReg: g.giveBack resStaging
    else: g.freeVal(res)
    res = dest
  elif resStaging != NoReg:                              # store the result to its memory home
    g.emitStoreLoc(res, resStaging)
    g.giveBack resStaging
  dest = res
proc settleResultReg(g: var CodeGen; dest: var Location; resReg: Reg) =
  ## FUSED result settling: move/store a value produced in the fixed register
  ## `resReg` (rax after a div/mem-intrinsic, rdx for a remainder) into `dest`.
  ##
  ## An unconstrained dest gets an ordinary expression temp, NOT `resReg`
  ## itself: the value may have to survive the evaluation of a sibling operand,
  ## and a second `div`/`mod` there loads its dividend into rax without asking
  ## who lives in it. `(a div 10) != (b div x)` compiled to `cmp rax, rax` —
  ## always equal — and the `mod` twin tripped the remainder-register assert
  ## below. The temp pools exclude rax and rdx, so the temp is out of reach.
  case dest.kind
  of Undef, NeedsReg, RegOrImm:
    dest = g.takeTmp(ScalarSlot)
    g.settleResultReg(dest, resReg)
  of InReg:
    if dest.isTemp and not g.rb.isBoundTemp(dest.r): g.bindTemp(dest.r, dest.typ)
    if dest.r != resReg: g.movReg(dest.r, resReg)
  of NamedStack, Mem:                                   # a memory home / spill slot
    let bound = g.rb.isBoundTemp(resReg)
    if not bound: g.bindTemp(resReg, ScalarSlot)
    g.emitStoreLoc(dest, resReg)
    if not bound: g.unbindTemp(resReg)
  else: raiseAssert "arkham x64n: fixed-reg result dest " & $dest.kind

proc emitDivByMagic(g: var CodeGen; divC: Cursor; dval: int64;
                    signed, wantRem: bool; dest: var Location): bool =
  ## A 64-bit `div`/`mod` by a constant that is not a power of two, as a
  ## multiplication by its reciprocal (`divmagic.nim` has the derivation): one
  ## `mul` and a few shifts instead of a `div` that costs tens of cycles and
  ## does not pipeline. `x mod 10` in every integer-to-string conversion is the
  ## case that matters. Returns false for the divisors the magic does not
  ## cover (0, ±1, ±2^k, low(int64)) — those keep their existing paths.
  ##
  ## nifasm has only the one-operand UNSIGNED `mul` (rdx:rax = rax * src). The
  ## signed high half is derived from it:
  ##   mulhi_s(n, M) = mulhi_u(n, M) - (n < 0 ? M : 0) - (M < 0 ? n : 0)
  ## which is two more instructions than an `imul`, still far below `idiv`.
  let ud = cast[uint64](dval)
  let absD = if signed and dval < 0: 0'u64 - ud else: ud
  if absD <= 2'u64 or (absD and (absD - 1'u64)) == 0'u64: return false
  if signed and dval == low(int64): return false
  let m = if signed: signedDivMagic(dval) else: unsignedDivMagic(ud)
  let acc = g.md.intRetReg                              # rax: dividend, then quotient
  let hiR = g.md.divRemReg                              # rdx: the high half of the product
  # The dividend is still needed after `mul` overwrites rax: by the fixups and
  # by the remainder. The unsigned no-add quotient alone does without it.
  let keepN = signed or m.add or wantRem
  # Both picks below are off rax and rdx. When the register file cannot supply
  # them (a deep address chain, `ARKHAM_STRESS=2`), `idiv` is the lowering that
  # copes: its divisor may sit in a stack slot.
  if g.stagingFreeNow({acc, hiR}) < (if keepN: 2 else: 1): return false
  result = true
  # The dividend (kept for the fixups and the remainder) and the 64-bit
  # multiplier, which `mul` only takes from a register, are live at once.
  g.bridgeStep("a magic division", bdTwoInRegs)
  var aD = regLoc(acc, ScalarSlot)
  g.emitValue(divC, aD)                                 # dividend → rax
  # Both picks are read after `mul`, which writes rdx as well as rax: neither
  # may land there (a dividend copy in rdx was the high half by the remainder).
  let hiSealed = {hiR} - g.plan.sealed
  g.plan.seal hiSealed
  var nR = NoReg
  if keepN:
    nR = g.pickStagingSealed("a magic-division dividend", ScalarSlot, avoid = acc)
    g.movReg(nR, acc)
  let mR = g.pickStagingSealed("a magic-division multiplier", ScalarSlot, avoid = acc)
  g.plan.unseal hiSealed
  g.movImm(mR, cast[int64](m.magic))
  # `mul` writes rdx:rax without naming them, like `idiv`: the value in rax is
  # the dividend being consumed, rdx is proved free above.
  g.dropStaleBinding(acc)
  g.dropStaleBinding(hiR)
  g.ab.tree MulX64: g.emReg mR                          # rdx = mulhi_u(n, magic)
  if signed:
    # Signed high half. rax is free after `mul`: use it for the sign mask.
    g.movReg(acc, nR)
    g.binImm(SarX64, acc, 63)                           # n < 0 ? -1 : 0
    g.binReg(AndX64, acc, mR)
    g.binReg(SubX64, hiR, acc)
    if cast[int64](m.magic) < 0: g.binReg(SubX64, hiR, nR)
    if m.add:
      g.binReg(if dval < 0: SubX64 else: AddX64, hiR, nR)
    g.movReg(acc, hiR)
    if m.shift > 0: g.binImm(SarX64, acc, m.shift)
    g.movReg(hiR, acc)
    g.binImm(ShrX64, hiR, 63)                           # round toward zero
    g.binReg(AddX64, acc, hiR)
  elif m.add:
    g.movReg(acc, nR)
    g.binReg(SubX64, acc, hiR)
    g.binImm(ShrX64, acc, 1)
    g.binReg(AddX64, acc, hiR)
    g.binImm(ShrX64, acc, m.shift)
  else:
    g.movReg(acc, hiR)
    g.binImm(ShrX64, acc, m.shift)
  if wantRem:                                           # n - q * d
    if dval >= low(int32).int64 and dval <= high(int32).int64:
      g.binImm(ImulX64, acc, dval)
    else:
      g.movImm(mR, dval)
      g.binReg(ImulX64, acc, mR)
    g.binReg(SubX64, nR, acc)
    g.movReg(acc, nR)
  g.giveBack mR
  if nR != NoReg: g.giveBack nR
  g.settleResultReg(dest, acc)

proc emitDivMod(g: var CodeGen; c: Cursor; dest: var Location) =
  ## FUSED x86 `idiv`/`div`: dividend → rax (fixed), divisor → a register
  ## (never rax/rdx — the temp pools exclude both); the result (rax quotient /
  ## rdx remainder) moves/stores to `dest`. A constant power-of-two divisor
  ## strength-reduces to shifts.
  let wantRem = c.exprKind == ModC
  var tc, divC, dvsC: Cursor
  block:
    var cc = c
    cc.into:
      tc = cc; skip cc                                  # result type
      divC = cc; skip cc                                # dividend
      dvsC = cc; skip cc                                # divisor
      while cc.hasMore: skip cc
  let signed = isSignedType(resolveType(g.prog, tc))
  # rdx is clobbered. A live bound TEMP there is a real hazard; a (`DivRegOk`)
  # home is interval-proved dead at every div, and a committed call argument in
  # rdx cannot coexist with a later-arg div — the marshaller PARKED it off rdx
  # (`fixedRegsClobberedBy`), so an accum seal on rdx here is the protected case.
  if g.rb.isBoundTemp(g.md.divRemReg):
    raiseAssert "arkham: div/mod while the remainder register holds a live value"
  # A `DivRegOk` home in rdx is interval-proved DEAD here, but "dead" is arkham's
  # word: nifasm still sees the name bound to the register, and `idiv`'s raw
  # `(rdx)` operand bypasses the binding check that would otherwise catch it
  # (`checkFixedRegFree`). Retire the binding so the clobber is declared rather
  # than silent — the same treatment every other raw reuse of a register gets.
  g.releaseStaleName(g.md.divRemReg)
  let acc = g.md.intRetReg                              # rax: dividend, then result

  # Constant power-of-two divisor → shifts (~20-40 cycles saved); a huge
  # mod mask falls through to the magic/`idiv` paths below.
  let (dvsIsConst, dval) = g.tryConstFold(dvsC)
  let isPow2 = dvsIsConst and dval >= 2 and (dval and (dval - 1)) == 0
  if isPow2 and (not wantRem or dval - 1 <= high(int32).int64):
    var k = 0'i64
    var t = dval
    while t > 1: (t = t shr 1; inc k)                   # k = log2(divisor)
    var aD = regLoc(acc, ScalarSlot)
    g.emitValue(divC, aD)                               # dividend → rax
    if wantRem:
      if signed:
        # Truncating remainder: x & mask is the Euclidean remainder, so a
        # negative dividend selects -((-x) & mask) instead — the arithmetic
        # twin of the RISC mask-select, `u ^ ((t ^ u) & signmask)`.
        g.bridgeStep("a signed pow2 mod", bdTwoInRegs)
        let tmp = g.pickStagingSealed("a pow2-mod negated remainder",
                                      ScalarSlot, avoid = acc)
        let sgn = g.pickStagingSealed("a pow2-mod sign mask",
                                      ScalarSlot, avoid = acc)
        g.movReg(tmp, acc)
        g.ab.tree NegX64: g.emReg tmp
        g.binImm(AndX64, tmp, dval - 1)
        g.ab.tree NegX64: g.emReg tmp                    # tmp := -((-x) & mask)
        g.movReg(sgn, acc)
        g.binImm(SarX64, sgn, 63)                        # sgn := x < 0 ? -1 : 0
        g.binImm(AndX64, acc, dval - 1)                  # acc := x & mask
        g.binReg(XorX64, tmp, acc)
        g.binReg(AndX64, tmp, sgn)
        g.binReg(XorX64, acc, tmp)
        g.giveBack sgn
        g.giveBack tmp
      else:                                             # unsigned mod: acc &= 2^k - 1
        g.binImm(AndX64, acc, dval - 1)
    elif not signed:                                    # unsigned div: acc >>>= k
      g.binImm(ShrX64, acc, k)
    else:                                               # signed div: bias, then sar
      let tmp = g.pickStagingSealed("a pow2-div sign bias", ScalarSlot, avoid = acc)
      g.movReg(tmp, acc)
      g.binImm(SarX64, tmp, 63)                         # tmp = sign mask
      g.binImm(ShrX64, tmp, 64 - k)                     # tmp = bias if negative
      g.binReg(AddX64, acc, tmp)
      g.binImm(SarX64, acc, k)
      g.giveBack tmp
    g.settleResultReg(dest, acc)
    return
  if dvsIsConst and intTypeWidth(resolveType(g.prog, tc)) == 64 and
     g.emitDivByMagic(divC, dval, signed, wantRem, dest):
    return
  var aD = regLoc(acc, ScalarSlot)
  var dD = needsReg(ScalarSlot)
  # The divisor first, into a pool register (never rax/rdx) or, pool-dry, a
  # stack slot; then the dividend into rax. The other order parks the dividend
  # in rax across the divisor's evaluation, which may take rax for its own
  # steps: a divisor that is itself a division runs through rax/rdx
  # (`p div ((p div q) or 1)` divided the INNER quotient), and a pool-dry
  # `cast[uint64](f) or 1` staged its bits in rax and divided itself.
  g.emitValue(dvsC, dD)                                 # divisor → a register
  g.emitValue(divC, aD)                                 # dividend → rax
  if dD.kind == InReg and (dD.r == g.md.intRetReg or dD.r == g.md.divRemReg):
    raiseAssert "arkham: div/mod divisor aliases rax/rdx"
  var dvsLoc = dD
  var dvsStaging = NoReg
  # A spilled divisor is a 64-bit slot written by a full 64-bit store; nifasm's
  # r/m64 `div` reads it as it stands, needing no (pool-dry: absent) staging reg.
  let dvsInSlot = dvsLoc.kind == NamedStack and dvsLoc.typ.size in [4, 8]
  if dvsLoc.kind != InReg and not dvsInSlot:            # other divisor → staging
    g.rb.sealAccum g.md.intRetReg                       # not rax (the dividend),
    dvsStaging = g.pickStagingSealed("an idiv divisor", dvsLoc.typ,
                                     avoid = g.md.divRemReg)  # not rdx (div's high half)
    g.rb.unsealAccums {g.md.intRetReg}
    g.emitLoadLoc(dvsLoc, dvsStaging)
    dvsLoc = regLoc(dvsStaging, dvsLoc.typ)
  # `idiv`/`div` WRITE rdx:rax, and nifasm spells those operands as the RAW
  # `(rdx)`/`(rax)` tags — it rejects a symbol there. Its `checkFixedRegFree`
  # then refuses a raw fixed-register operand while a binding is live on it, and
  # rightly: for any other instruction that clobber would destroy the named
  # value in silence, which is the bug class the check exists for.
  #
  # Here it is not a clobber of something else. The value in rax IS the dividend
  # and the instruction turns it into the quotient — the same register, the same
  # live value, renamed by the operation. So surrender the name across the
  # instruction and let `settleResultReg` re-establish one on the result.
  #
  # `(dividend - x) div y` chained off a previous division is the shape that
  # reaches it: the earlier quotient stays in rax, the subtraction runs in place
  # there, and the next `idiv` finds its own input still bound.
  # `std/times.civilFromDays` — five divisions of one running value — is the
  # case in hand, which is every `Date:` header a server writes.
  g.dropStaleBinding(g.md.intRetReg)
  g.dropStaleBinding(g.md.divRemReg)
  # A signed divisor of -1 skips `idiv`: `low(T) div -1` raises #DE there, like a
  # zero divisor, but is `low(T)` (the negation wraps at `T`'s width), and
  # `low(T) mod -1` is 0. Every other divisor's quotient fits `T`.
  var lDone = NoSymId
  if signed and not (dvsIsConst and dval != -1):
    let lDiv = g.freshLabel()
    lDone = g.freshLabel()
    g.ab.tree CmpX64:
      if dvsInSlot:
        g.ab.tree CastX:
          g.ab.intType(dvsLoc.typ.size * 8)
          g.emStackMem(dvsLoc.name)
      else: g.emReg dvsLoc.r
      g.ab.intLit -1
    g.emJcc(JneX64, lDiv)
    if wantRem:
      g.ab.tree XorX64: (g.ab.rawReg g.md.divRemReg; g.ab.rawReg g.md.divRemReg)
    else:
      g.ab.tree NegX64: g.ab.rawReg acc
      g.extendTo(acc, intTypeWidth(resolveType(g.prog, tc)), signed = true)
    g.emJmp(lDone)
    g.emLab(lDiv)
  let op = if signed: IdivX64 else: DivX64
  g.ab.tree op:
    g.ab.rawReg g.md.divRemReg                             # (rdx): high half / remainder
    g.ab.rawReg g.md.intRetReg                             # (rax): low half / quotient
    if dvsInSlot:                                       # divisor, in its slot
      g.ab.tree CastX:
        g.ab.uintType(dvsLoc.typ.size * 8)
        g.emStackMem(dvsLoc.name)
    else: g.emReg dvsLoc.r                              # divisor, by its bound name
  if lDone != NoSymId: g.emLab(lDone)
  if dvsStaging != NoReg: g.giveBack dvsStaging
  else: g.freeVal(dD)
  g.settleResultReg(dest, if wantRem: g.md.divRemReg else: g.md.intRetReg)
proc emitScalarCmp*(g: var CodeGen; aC0, bC0: Cursor; ek: LengExpr;
                    whenTrue: bool): X64Inst =
  ## FUSED integer `cmp` for the relation `ek`: operand placement (allocCond's
  ## memory-fold rules) decided inline, flags set, staging released; returns
  ## the `jcc` tag taken when the relation holds as `whenTrue`.
  var aC = aC0
  var bC = bC0
  let unsigned = g.cmpOperandUnsigned(aC) or g.cmpOperandUnsigned(bC)
  result = cmpJccTag(ek, whenTrue, signed = not unsigned)
  if isCmpImmLeaf(aC) and not isCmpImmLeaf(bC):
    # `cmp`'s LEFT operand must be a register or memory, so a literal there is
    # first materialised with a `mov`. Leng has no `>`/`>=` — they ARE `<`/`<=`
    # with the operands exchanged — so `0 <= i` reaches us as `(le 0 i)` and
    # every lower-bound check paid that `mov`. Exchange the operands and mirror
    # the condition instead; the literal then folds as the immediate, and if the
    # new left is a memory leaf the `cmp [mem], imm` path below takes it.
    swap(aC, bC)
    result = mirrorJcc(result)
  if g.isFoldableMemLeaf(aC) and not g.isFoldableMemLeaf(bC):
    # left is a memory load, right is not → fold the LEFT: `cmp [mem], reg/imm`
    # (x86 allows a memory destination; only one memory operand).
    g.emitLvalue(aC)                                   # pick embedded base/index
    var rD = dontCare
    g.emitValue(bC, rD)                                # right → reg / imm / its home
    var bLoc = rD
    var bigImmStaging = NoReg
    if bLoc.kind == Imm and
       (bLoc.ival < low(int32).int64 or bLoc.ival > high(int32).int64):
      bigImmStaging = g.pickStagingSealed("a cmp imm64", bLoc.typ)
      g.movImm(bigImmStaging, bLoc.ival)
      bLoc = regLoc(bigImmStaging, bLoc.typ)
    var aBound: seq[Reg] = @[]
    g.bindLvalGlobalBases(aC, aBound)                  # bind a global base before the lea
    g.prematLval(aC, foldDisp = true)                                   # materialize the lhs base first
    var rhsStaging = NoReg
    if bLoc.kind == NamedStack:                        # no `cmp [mem], [mem]`
      rhsStaging = g.pickStagingSealed("a cmp(memlhs) rhs", bLoc.typ)
      g.emitLoadLoc(bLoc, rhsStaging)
    g.ab.tree CmpX64:
      g.emMemLval(aC)
      case bLoc.kind
      of Imm: g.emImm(bLoc)
      of InReg: g.emReg bLoc.r
      of NamedStack: g.emReg rhsStaging
      else: raiseAssert "arkham x64n: cmp(memlhs) rhs " & $bLoc.kind
    if rhsStaging != NoReg: g.giveBack rhsStaging
    g.unbindLvalTemps(aC)
    for r in aBound: g.unbindTemp(r)
    if bigImmStaging != NoReg: g.giveBack bigImmStaging
    g.freeVal(rD)
    g.freeLvalTemps(aC)
    return
  # A pointer-typed lhs carries its precise slot so a pool-dry etmp spill and
  # its staged reload stay ptr-typed — `cmp (i 64) (nil)` is a nifasm error
  # (the a64 twin's cmpBridgeSlot rule).
  var lD = needsReg(
    if isPtrType(resolveType(g.prog, g.getType(aC))): g.exprSlot(aC)
    else: ScalarSlot)
  g.emitValue(aC, lD)                                  # left → a register
  # The RHS needs the SAME rule, and did not have it: a pointer-typed operand that
  # goes pool-dry lands in an `etmp` declared `(i 64)`, and the `cmp reg, [rsp+slot]`
  # arm below is then `(ptr …)` vs `(i 64)` — a nifasm type error. Carrying the slot
  # on the dont-care dest keeps the register/immediate/memory folds intact; it only
  # types the temp IF one is taken.
  var rD = dontCare
  if isPtrType(resolveType(g.prog, g.getType(bC))):
    rD = Location(kind: Undef, typ: g.exprSlot(bC))
  # A spilled lhs beside a memory rhs: load the rhs and compare the slot with it. The
  # address of the rhs then does not compete with a reload of the lhs.
  let rhsMem = g.isFoldableMemLeaf(bC)
  let rhsMemFold = rhsMem and lD.kind != NamedStack
  if rhsMemFold:
    g.emitLvalue(bC)                                   # fold the right: cmp reg, [mem]
  elif rhsMem:
    rD = needsReg(g.exprSlot(bC))
    if rD.typ.size < 8: rD.typ = AsmSlot(cls: rD.typ.cls, size: 8, align: 8)
    g.emitMemLoad(bC, rD, late = true)
  else:
    g.emitValue(bC, rD)                                # right → reg / imm / home slot
  var aLoc = lD
  var bLoc = rD
  var bigImmStaging = NoReg
  if bLoc.kind == Imm and
     (bLoc.ival < low(int32).int64 or bLoc.ival > high(int32).int64):
    bigImmStaging = g.pickStagingSealed("a cmp imm64", bLoc.typ)
    g.movImm(bigImmStaging, bLoc.ival)
    bLoc = regLoc(bigImmStaging, bLoc.typ)
  var cmpStaging = NoReg
  if aLoc.kind == NamedStack and rhsMem:               # `cmp [slot], reg`
    g.ab.tree CmpX64: (g.emStackMem(aLoc.name); g.emReg bLoc.r)
    g.giveBack bLoc.r
    g.freeVal(lD)
    return
  if aLoc.kind == NamedStack:                          # pool-dry etmp lhs: load it
    cmpStaging = g.pickStagingSealed("a cmp lhs", aLoc.typ)
    g.emitLoadLoc(aLoc, cmpStaging)
    aLoc = regLoc(cmpStaging, aLoc.typ)
  assert aLoc.kind == InReg, "arkham x64n: cmp lhs " & $aLoc.kind
  when defined(arkhamR11Dbg):
    if aLoc.r == R11:
      stderr.writeLine "R11DBG cmp lhs in " & gArkhamCurProc &
        " isTemp=" & $aLoc.isTemp & " exprKind=" & $aC.exprKind &
        " kind=" & $aC.kind &
        (if aC.kind == Symbol: " sym=" & g.spelling(aC.symId) else: "")
  if rhsMemFold:
    var bBound: seq[Reg] = @[]
    g.bindLvalGlobalBases(bC, bBound)
    g.prematLval(bC, foldDisp = true)
    g.ab.tree CmpX64:
      g.emReg aLoc.r
      g.emMemLval(bC)
    g.unbindLvalTemps(bC)
    for r in bBound: g.unbindTemp(r)
    g.freeLvalTemps(bC)
  else:
    case bLoc.kind
    of Imm:
      # `cmp r, 0` is `test r, r` — same flags, 3 bytes instead of 7. A nil literal
      # is an Imm too but is emitted as `(nil)`, so exclude it explicitly.
      if not isNilImm(bLoc) and bLoc.ival == 0:
        g.cmpZero aLoc.r
      else:
        g.ab.tree CmpX64: (g.emReg aLoc.r; g.emImm(bLoc))
    of InReg:
      g.ab.tree CmpX64: (g.emReg aLoc.r; g.emReg bLoc.r)
    of NamedStack:                                     # spilled scalar: cmp reg, [rsp+slot]
      g.ab.tree CmpX64:
        g.emReg aLoc.r
        g.emStackMem(bLoc.name)
    else: raiseAssert "arkham x64n: cmp rhs " & $bLoc.kind
  if bigImmStaging != NoReg: g.giveBack bigImmStaging
  g.freeVal(rD)
  if cmpStaging != NoReg: g.giveBack cmpStaging
  g.freeVal(lD)

proc floatParityTaken*(ek: LengExpr; whenTrue: bool): bool {.inline.} =
  ## Does the branch `emitFloatCmp` returns need a second one, `jp` to the SAME
  ## target, because "unordered" also means taken? Only `!=`-taken (= `==`-not-
  ## taken): the one float relation x86 cannot branch on with a single jump.
  (ek == NeqC) == whenTrue and ek in {EqC, NeqC}

proc emitFloatCmp*(g: var CodeGen; aC, bC: Cursor; ek: LengExpr; whenTrue: bool;
                   notTaken: SymId; notTakenUsed: var bool): X64Inst =
  ## The float twin of `emitScalarCmp`: emit `comisd`/`comiss` and return the
  ## `jcc` taken when the relation holds as `whenTrue`. Where "unordered" means
  ## NOT taken but ZF reads it as taken (`==`-taken, `!=`-not-taken) it first
  ## emits `jp notTaken` and sets `notTakenUsed`; the caller defines that label
  ## after its jump. Where "unordered" means taken (`floatParityTaken`) the
  ## caller owes a `jp` to its own target next to the returned jump.
  ##
  ## `comisd` reports an UNORDERED pair (either operand NaN) as ZF=PF=CF=1 —
  ## which reads exactly like "equal" and like "below or equal" to the plain
  ## unsigned tags. IEEE says every one of `==`, `<`, `<=` is FALSE against a
  ## NaN (and `!=` is true), so the tags cannot be taken as-is:
  ##   * `<` / `<=`: emit the compare with the operands SWAPPED and test the
  ##     above/above-or-equal side. Those need CF=0, which unordered never
  ##     produces, so the relation comes out false — no extra branch. The
  ##     evaluation order of the operands is untouched; only the two register
  ##     fields of the `comisd` trade places.
  ##   * `==` / `!=`: ZF alone cannot separate "equal" from "unordered", so PF
  ##     decides. `==`-taken needs one guard jump around the `je`; the three
  ##     other combinations are a two-jump disjunction or a single jump.
  let fbits = g.floatBits(aC)
  let swapped = ek in {LtC, LeC}
  # Both operands take the compare's OWN float slot rather than
  # `dontCare`: a float LITERAL picks its bit pattern from the
  # destination slot, so an unseeded one builds the DOUBLE pattern and
  # the `comiss` below — correctly `fbits` wide — reads the wrong half
  # of it. `f > 1.4'f32` compared garbage while `f > g` with a `float32`
  # variable was right, since only the literal had no width to go on.
  let cmpSlot = g.exprSlot(aC)
  let seed = (if cmpSlot.kind == AFloat: Location(kind: Undef, typ: cmpSlot)
              else: dontCare)
  var fa = seed
  g.emitFValue(aC, fa)
  var fb = seed
  g.emitFValue(bC, fb)
  let ra = g.fregOperand(fa, fbits, "a spilled float cmp operand")
  let rb = g.fregOperand(fb, fbits, "a spilled float cmp operand", avoid = ra)
  g.ab.tree (if fbits == 32: ComissX64 else: ComisdX64):
    if swapped: (g.emFReg rb; g.emFReg ra)
    else:       (g.emFReg ra; g.emFReg rb)
  case ek
  of LtC: result = (if whenTrue: JaX64 else: JbeX64)    # a < b  ⟺  b > a (ordered)
  of LeC: result = (if whenTrue: JaeX64 else: JbX64)    # a <= b ⟺  b >= a (ordered)
  of EqC, NeqC:
    let jumpOnEqual = (ek == EqC) == whenTrue
    if jumpOnEqual:
      g.emJcc(JpX64, notTaken)                          # unordered ⇒ not equal
      notTakenUsed = true
      result = JeX64
    else:
      result = JneX64                                   # + `jp` to the target: `floatParityTaken`
  else: raiseAssert "arkham x64n: float relation " & $ek
  g.freeFOperand(fb, rb)
  g.freeFOperand(fa, ra)

proc emitCond*(g: var CodeGen; c: Cursor; toLabel: SymId; whenTrue: bool) =
  ## FUSED branch test: jump to `toLabel` when the condition holds
  ## (`whenTrue`) — short-circuit and/or/not, `cmp`/`jcc` relations, `(ovf)`,
  ## or `cmp v, 0` for a plain boolean value. Operand placement inline.
  ##
  ## A CONSTANT condition decides the branch here, with no code. It is not a rare
  ## case: hexer lowers `while <cond>: …` with the exit inside the body to
  ## `(while (true) …)`, so without this every such loop pays `mov r, 1; cmp r, 0;
  ## jcc` on EVERY iteration — three instructions and a branch to re-derive
  ## something already known at compile time.
  if c.kind == TagLit and c.exprKind in {TrueC, FalseC}:
    if (c.exprKind == TrueC) == whenTrue: g.emJmp(toLabel)   # always taken
    return                                                   # else: never taken
  if c.kind == TagLit and c.exprKind == OvfC:
    let tag =
      if g.ovfSigned: (if whenTrue: JoX64 else: JnoX64)
      else:           (if whenTrue: JbX64 else: JaeX64)
    g.emJcc(tag, toLabel)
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
    of NotC:
      g.emitCond(aC, toLabel, not whenTrue)
    of AndC:
      if whenTrue:
        let lSkip = g.freshLabel()
        g.emitCond(aC, lSkip, false)
        g.emitCond(bC, toLabel, true)
        g.emLab(lSkip)
      else:
        g.emitCond(aC, toLabel, false)
        g.emitCond(bC, toLabel, false)
    else:                                              # OrC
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
      # See `emitFloatCmp` for what NaN does to the flags.
      let lNot = g.freshLabel()
      var lNotUsed = false
      let tag = g.emitFloatCmp(aC, bC, ek, whenTrue, lNot, lNotUsed)
      g.emJcc(tag, toLabel)
      if floatParityTaken(ek, whenTrue): g.emJcc(JpX64, toLabel)   # unordered ⇒ taken
      if lNotUsed: g.emLab(lNot)
      return
    let tag = g.emitScalarCmp(aC, bC, ek, whenTrue)
    g.emJcc(tag, toLabel)
  elif c.kind == Symbol and g.condFuse.tag.hasKey(c.symId):
    # `scanCondFusions` proved this bool has one def and one use, that its defining
    # compare has already run, and that nothing since has emitted a single machine
    # instruction. The flags still hold the answer — take the branch straight off
    # them and never materialize the 0/1 at all.
    let nm = c.symId
    let tag = g.condFuse.tag.getOrQuit(nm)
    g.emJcc((if whenTrue: tag else: invertJcc(tag)), toLabel)
    g.condFuse.tag.del nm
  else:
    var v = needsReg(ScalarSlot)
    g.emitValue(c, v)
    if v.kind == InReg:
      g.cmpZero v.r
      g.emJcc(if whenTrue: JneX64 else: JeX64, toLabel)
      g.freeVal(v)
    else:
      # a pool-dry etmp bool value: load it staged, compare against zero.
      let s = g.pickStagingSealed("a bool cond operand", v.typ)
      g.emitLoadLoc(v, s)
      g.cmpZero s
      g.emJcc(if whenTrue: JneX64 else: JeX64, toLabel)
      g.giveBack s

proc emitCondValue*(g: var CodeGen; c: Cursor; dest: var Location) =
  ## FUSED comparison / and/or/not as a 0/1 VALUE. The condition is emitted
  ## FIRST (jump protocol), the result register is resolved and written only
  ## AFTER it: a result taken up front is a register held across the whole
  ## condition — operand evaluation that deep (a spilled bin chain, a premat'd
  ## address) then runs the transient file dry (`semBodyCheckBody`). Taken
  ## late, the carrier is dead during the condition, so operand picks may use
  ## it freely; there is no clobber hazard because every write happens after
  ## every operand read. Dynamic cost is unchanged (2 instrs on either path);
  ## static cost is one extra `jmp` + label over the assume-1 scheme.
  ##
  ## A PLAIN INTEGER COMPARISON skips all of that: `cmp` already left the answer
  ## in the flags, and `setcc` reads it straight into the result's low byte — two
  ## instructions, no branches, no labels, where the diamond needs five and two
  ## label sites. (`and $1` clears the rest: `setcc` writes ONE byte and leaves
  ## the upper 56 bits as they were, which a consumer's `cmp r, 0` would read.)
  ##
  ## It is sound only because NOTHING may be emitted between the `cmp` and the
  ## `setcc`. `takeTmp` (a pool pick, or a spill-slot Location the produce-into
  ## path fills later) and `bindTemp` (a `(rebind …)` declaration) emit no
  ## instructions, so the flags survive both — that is exactly why the carrier can
  ## still be taken LATE here, keeping the register-pressure property above. The
  ## pool-dry path's `pickStagingSealed` CAN spill and must not come between, so
  ## that case keeps the branch form — consuming the very same live flags via the
  ## `jcc` tag `emitScalarCmp` handed back.
  block setccFastPath:
    if c.kind != TagLit or c.exprKind notin {EqC, NeqC, LtC, LeC}: break setccFastPath
    var aC, bC: Cursor
    block:
      var cc = c
      cc.into:
        aC = cc; skip cc
        bC = cc; skip cc
        while cc.hasMore: skip cc
    if g.isFloatExpr(aC): break setccFastPath   # comisd + the xmm dance: unchanged
    let tag = g.emitScalarCmp(aC, bC, c.exprKind, whenTrue = true)
    if dest.kind in {Undef, NeedsReg, RegOrImm}: dest = g.takeTmp(ScalarSlot)
    if dest.kind == NamedStack and dest.spillTemp:
      let lT = g.freshLabel()
      let lE = g.freshLabel()
      g.emJcc(tag, lT)                          # flags are still live here
      let s = g.pickStagingSealed("a cond value spill", ScalarSlot)
      g.movImm(s, 0)
      g.emJmp lE
      g.emLab lT
      g.movImm(s, 1)
      g.emLab lE
      g.emitStoreLoc(dest, s)
      g.giveBack s
      return
    let res = dest
    assert res.kind == InReg, "arkham x64n: cond-value result " & $res.kind
    if res.isTemp and not g.rb.isBoundTemp(res.r): g.bindTemp(res.r, res.typ)
    g.ab.tree cmpSetccTag(tag): g.emReg res.r
    g.binImm(AndX64, res.r, 1)                  # the byte write left the rest alone
    dest = res
    return
  let lTrue = g.freshLabel()
  let lEnd = g.freshLabel()
  g.emitCond(c, lTrue, whenTrue = true)
  if dest.kind in {Undef, NeedsReg, RegOrImm}: dest = g.takeTmp(ScalarSlot)
  if dest.kind == NamedStack and dest.spillTemp:
    # pool-dry etmp result: materialize through staging (free now — the
    # condition's operand temps are dead), then store to the slot.
    let s = g.pickStagingSealed("a cond value spill", ScalarSlot)
    g.movImm(s, 0)
    g.emJmp lEnd
    g.emLab lTrue
    g.movImm(s, 1)
    g.emLab lEnd
    g.emitStoreLoc(dest, s)
    g.giveBack s
    return
  let res = dest
  assert res.kind == InReg, "arkham x64n: cond-value result " & $res.kind
  if res.isTemp and not g.rb.isBoundTemp(res.r): g.bindTemp(res.r, res.typ)
  g.movImm(res.r, 0)
  g.emJmp lEnd
  g.emLab lTrue
  g.movImm(res.r, 1)
  g.emLab lEnd
  dest = res
proc emitMemLoad*(g: var CodeGen; c: Cursor; dest: var Location; late = false) =
  ## FUSED addressing expr in VALUE position → load `[addr]` into a register.
  ## Decisions inline (allocValue's Deref/Dot/At/Pat case): force a register
  ## result, seal a fixed dest across the embedded-value picks (an index temp
  ## landing on it would mistype the load), pick the embedded values
  ## (`emitLvalue`; a global base reuses the result register), then the old
  ## emission body.
  ##
  ## `late` (the produce-into-memory caller, see `produceIntoMem`): the caller
  ## does not care WHICH register carries the value — it only stores it to an
  ## `(s)` slot. Then the transfer register is taken AFTER the address is
  ## materialized, and `dest` is an out-parameter. That is what keeps a chain of
  ## spilled loads (`((a.more).data)[0]`, `cmpStringPtrs`) inside the r10/r11
  ## budget: taken up front, the result register is held across the recursion
  ## that materializes the address, so every nesting level costs one register —
  ## while the address registers themselves die at each level's `(mem …)` tree.
  ## `late` is only viable because the global-base optimization (`globBase`, one
  ## `lea &g` straight into the result register) is skipped with it; a global
  ## base then takes its own staging register via `prematLval`'s `dontCare`
  ## marker, which is the pre-existing transient path.
  let wr = g.pairFieldReg(c)
  if wr != NoReg:
    if not late:
      g.forceRegDest(dest)
      if dest.kind == NamedStack and dest.spillTemp:
        g.produceIntoMem(c, dest); return
    var res = dest
    if late:
      let slot = if dest.typ.size > 0: dest.typ else: ScalarSlot
      res = regLoc(g.pickStaging("a late pair-field load"), slot, isTemp = true)
      g.bindTemp(res.r, slot)
    elif res.isTemp and not g.rb.isBoundTemp(res.r):
      g.bindTemp(res.r, res.typ)
    if res.r != wr: g.movReg(res.r, wr)
    dest = res
    return
  if not late:
    g.forceRegDest(dest)
    if dest.kind == NamedStack and dest.spillTemp:
      g.produceIntoMem(c, dest); return
  var res = dest
  # A temp as well: `produceIntoMem` passes a staging register nothing marks as taken.
  let sealedHere = not late and res.kind == InReg and not g.plan.isSealed(res.r)
  if sealedHere: g.plan.seal {res.r}
  g.emitLvalue(c, globBase = (if late: dontCare else: res))
  if sealedHere: g.plan.unseal {res.r}
  let cty = resolveType(g.prog, g.getType(c))
  if cty.typeKind in {LengType.ArrayT, LengType.FlexarrayT}:
    # An array / flexible-array-member lvalue DECAYS to its address: `lea`.
    if not late and res.isTemp and not g.rb.isBoundTemp(res.r):
      g.bindTemp(res.r, ScalarSlot)
    g.prematLval(c, hint = (if late: NoReg else: res.r))
    if late:
      res = regLoc(g.pickStaging("a late array-decay address"),
                   ScalarSlot, isTemp = true)
      g.bindTemp(res.r, ScalarSlot)
    g.ab.tree LeaX64:
      g.emReg res.r
      g.emLvalAddr(c)
    g.unbindLvalTemps(c)
  else:
    var bindSlot = res.typ
    if isPtrType(cty): bindSlot = g.exprSlot(c)
    if not late and res.isTemp and not g.rb.isBoundTemp(res.r):
      g.bindTemp(res.r, bindSlot)                       # bind first: a global base leas &g
    if not late: g.prematLoad(c, res.r)                 # into res before the (mem …) tree
    else:
      g.prematLval(c, foldDisp = true)
      # Out of registers: the address is dead once the load has read it, so the load
      # may write one of the address registers.
      var r = g.pickStagingScratch()
      if r != NoReg: g.stagingNote(r, "a late memory-load address")
      else:
        r = g.takeLvalReg(c)
        if r == NoReg: r = g.pickStaging("a late memory-load address")
        g.plan.unseal r
      res = regLoc(r, bindSlot, isTemp = true)
      g.bindTemp(r, bindSlot)
    g.ab.tree MovX64:
      g.emReg res.r
      g.emMemLval(c)
    g.unbindLvalTemps(c)                                # release staging/stride
  g.freeLvalTemps(c)                                    # release the picked embedded temps
  dest = res

proc emitAddr*(g: var CodeGen; c: Cursor; dest: var Location) =
  ## FUSED `(addr lvalue)` → a pointer in a register. Identity `&(deref p)`
  ## with a register-homed `p` and a transient dest is `p`'s register itself —
  ## no temp, no copy (kept non-temp so a consuming binop won't clobber it).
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
          dest = home                                   # the address IS p's register
          return
  g.forceRegDest(dest)
  if dest.kind == NamedStack and dest.spillTemp:
    g.produceIntoMem(c, dest); return
  g.emitLvalAddr(lv, g.exprSlot(c), dest)

proc emitLvalAddr*(g: var CodeGen; lv: Cursor; aslot: AsmSlot; dest: var Location) =
  ## The address of the lvalue `lv` into the register `dest` (an `InReg`: a temp,
  ## or an argument register); `aslot` types it. `emitAddr`'s general case.
  let res = dest
  # Call-arg dest-threading puts `&stackAgg` in rdi/rsi/… while a dead scalar
  # local is still bound there (`AllRegs` homes). `doBind` is false (the dest
  # is the ABI register, not a temp), so the lea would keep that name's type.
  # Kill a non-pointer tenant.
  if res.kind == InReg and not res.isTemp and g.rb.isBound(res.r) and
     not g.rb.isBoundTemp(res.r) and not g.rb.isPtrBound(res.r):
    g.releaseStaleName(res.r)
  g.emitLvalue(lv, globBase = res)                      # a global base reuses the lea dest
  # …but do NOT also bind a fresh temp when the register is raw. A non-temp dest
  # here IS the in-flight ABI argument register, and nothing releases such a
  # binding: the marshaller seals an argument only AFTER emitting it, so there is
  # no point at which this one is dropped, and it survives the `(call)` that
  # clobbers the register. nifasm then rejects the next read —
  #   Access to variable `tmp299.0` in register RDX which was clobbered
  # — which is how `nifbench` and three `cps` tests stopped building natively.
  # The binding is only wanted to type the `lea`; the argument is transferred
  # immediately afterwards, so a raw dest is what this position can support.
  g.aggrAddrInto(lv, res.r, aslot, doBind = res.isTemp)
  g.freeLvalTemps(lv)
  dest = res

type
  HeldFReg = object
    ## A scratch xmm obtained when the pool is dry (`holdFScratch`).
    f: FReg
    saved: SymId                 ## slot keeping the value `f` had, or `NoSymId`
    wasBound: bool               ## `f` already carried a temp name

const NoHeldF = HeldFReg(f: NoFReg, saved: NoSymId, wasBound: false)

proc holdFScratch(g: var CodeGen; avoid = NoFReg): HeldFReg =
  ## A scratch register, whatever is in use: a staging register, else one an
  ## enclosing expression is holding, whose value waits in a slot meanwhile. Only
  ## scalars are ever held across a nested evaluation. End with `dropFScratch`.
  result = HeldFReg(f: g.pickFStaging(avoid), saved: NoSymId, wasBound: false)
  if result.f != NoFReg:
    g.rb.sealF result.f
    return
  result.f = (if avoid != FloatStagingBridge: FloatStagingBridge else: g.md.floatTempRegs[0])
  result.wasBound = g.rb.isBoundFTmp(result.f)
  if not result.wasBound: g.bindFTmp(result.f)
  let slot = AsmSlot(cls: AFloat, size: 8, align: 8)
  result.saved = g.mintSpillName("eftmp")
  g.declSpillSlot(result.saved, slot, isFloat = true)
  g.emFloatScalarStore(result.saved, result.f, 64)

proc dropFScratch(g: var CodeGen; h: HeldFReg) =
  if h.saved == NoSymId:
    g.unbindFTmp h.f
    g.rb.unsealF h.f
  else:
    g.emFloatScalarLoad(h.f, h.saved, 64)
    if not h.wasBound:
      let picked = h.f in g.pickedFRegs
      g.unbindFTmp h.f
      if picked: g.pickedFRegs.incl h.f

proc produceIntoFMem*(g: var CodeGen; c: Cursor; dst: Location) =
  ## FUSED SIMD produce-into: `dst` is an `(s)(f N)` `eftmp` slot. Materialize
  ## into a scratch xmm and store. Total at any depth (`holdFScratch`).
  when defined(arkhamDbgSpill):
    stderr.writeLine "DBG produceIntoFMem slot=" & g.spelling(dst.name)
  let h = g.holdFScratch()
  var d = fregLoc(h.f, dst.typ, isTemp = true)
  g.emitFValue(c, d)
  g.emitStoreFLoc(dst, h.f, dst.typ.size * 8)
  g.dropFScratch h

proc emitFBinSpilled(g: var CodeGen; c, rhsC: Cursor; res: Location; fslot: AsmSlot) =
  ## The right operand of the binary `c` when no register is left for it: the left
  ## one, computed in `res`, waits in a slot while `res` computes the right one. So
  ## a nest of any depth runs in the registers its outermost level has.
  let (op32, op64) = fbinOps(c.exprKind)
  let bits = if fslot.size == 4: 32 else: 64
  let lhs = g.mintSpillName("eftmp")
  g.declSpillSlot(lhs, fslot, isFloat = true)
  g.emFloatScalarStore(lhs, res.f, bits)
  var rD = res
  rD.typ = fslot
  g.emitFValue(rhsC, rD)
  if c.exprKind in {AddC, MulC}:
    g.fbinMem(op32, op64, res.f, lhs, bits)
  else:
    let rhs = g.mintSpillName("eftmp")
    g.declSpillSlot(rhs, fslot, isFloat = true)
    g.emFloatScalarStore(rhs, res.f, bits)
    g.emFloatScalarLoad(res.f, lhs, bits)
    g.fbinMem(op32, op64, res.f, rhs, bits)

proc emitFBin*(g: var CodeGen; c: Cursor; dest: var Location) =
  ## FUSED float binary-arith (allocFBin's policy inline): destructive SSE —
  ## `a` computes straight into the result xmm, `b` folds in place (a float
  ## local in a register) or draws a SIMD temp; a commutative op with a
  ## foldable float leaf lhs and a computed rhs swaps (rhs first).
  let (op32, op64) = fbinOps(c.exprKind)
  let ek = c.exprKind
  var lhsC, rhsC: Cursor
  var fslot = AsmSlot(cls: AFloat, size: 8, align: 8)
  block:
    var cc = c
    cc.into:
      fslot = slotOf(g.prog, cc); skip cc                # result float type
      lhsC = cc; skip cc
      rhsC = cc; skip cc
      while cc.hasMore: skip cc
  let lHome = (if lhsC.kind == Symbol: g.plan.locationOfSym(lhsC.symId, cursorToPosition(g.buf[], lhsC)) else: noLoc)
  let swap = ek in {AddC, MulC} and g.foldableFloatLeaf(lhsC) and
             not g.foldableFloatLeaf(rhsC) and
             not (dest.kind == InFReg and lHome.kind == InFReg and lHome.f == dest.f)
  if swap:
    var acc = dest
    if acc.kind != InFReg: acc = g.takeFTmp(fslot)
    if acc.kind == NamedStack and acc.spillTemp:
      g.produceIntoFMem(c, acc); dest = acc; return
    let bits = if fslot.size == 4: 32 else: 64        # the OP's width, never the temp's
    var rdst = acc
    rdst.typ = fslot                                    # a literal operand materializes at it
    g.emitFValue(rhsC, rdst)                             # rhs → the accumulator
    if acc.isTemp and not g.rb.isBoundFTmp(acc.f): g.bindFTmp(acc.f)
    if lHome.kind == InFReg:
      g.fbin(op32, op64, acc.f, lHome.f, bits)
    else:                                                # spilled float local
      g.fbinMem(op32, op64, acc.f, lHome.name, bits)
    dest = acc
    return
  if dest.kind != InFReg: dest = g.takeFTmp(fslot)
  if dest.kind == NamedStack and dest.spillTemp:
    g.produceIntoFMem(c, dest); return
  if not dest.isTemp and dest.kind == InFReg:
    # `x = y - x` / `z = 1.0 - (r - z)` with the local register-homed: the
    # consumer hands us its own home, and computing the lhs into it destroys a
    # value the rhs still reads. Compute into a temp, then move the result
    # home. (An lhs that IS that local leaves the register unchanged.)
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
  # The width is the operation's, from its result type: `res` is whatever xmm
  # temp the consumer passed, often a generic 8-byte one, and sizing by it
  # emitted `mulsd` for a float32 multiply while the literal operand had been
  # materialized as a single (`y * 2.0'f32` came out 0.0).
  let bits = if fslot.size == 4: 32 else: 64
  var lD = res
  lD.typ = fslot
  g.emitFValue(lhsC, lD)                                 # a → the result xmm
  if res.isTemp and not g.rb.isBoundFTmp(res.f): g.bindFTmp(res.f)
  let rHome = (if rhsC.kind == Symbol: g.plan.locationOfSym(rhsC.symId, cursorToPosition(g.buf[], rhsC)) else: noLoc)
  if rHome.kind == InFReg:
    if rHome.f == res.f and
       not (lhsC.kind == Symbol and lhsC.symId == rhsC.symId):
      raiseAssert "arkham: float operand fold aliases the destination register"
    g.fbin(op32, op64, res.f, rHome.f, bits)             # in-place local fold
  elif rHome.kind == NamedStack:                         # spilled float local
    g.fbinMem(op32, op64, res.f, rHome.name, bits)
  else:
    # An accumulator the caller pinned (xmm0 of a `ret`, an argument register) is
    # no temp, so the right operand could otherwise stage through it.
    let pin = not res.isTemp and not g.rb.isSealedF(res.f)
    if pin: g.rb.sealF res.f
    if g.pickFTempReg() == NoFReg:
      g.emitFBinSpilled(c, rhsC, res, fslot)
    else:
      var rD = g.takeFTmp(fslot)
      g.emitFValue(rhsC, rD)
      assert rD.kind == InFReg, "arkham x64n: float operand " & $rD.kind
      g.fbin(op32, op64, res.f, rD.f, bits)
      g.freeVal(rD)
    if pin: g.rb.unsealF res.f
  dest = res


proc isFloatLitTree(c: Cursor): bool =
  ## A float literal, possibly under `(suf …)`/`(par …)` wrappers — the shape a
  ## typed literal (`2.0'f32`) arrives in.
  var cc = c
  while cc.kind == TagLit and cc.exprKind in {SufC, ParC}: inc cc
  result = cc.kind == FloatLit

proc emitVecConv(g: var CodeGen; c, inner: Cursor; vecSlot: AsmSlot; dest: var Location) =
  ## `(conv|cast Vec inner)`: a vector converts to its own width only, which
  ## relabels the value. So `inner` is produced straight into `dest`.
  let src = g.exprSlot(inner)
  if not isVecSlot(src) or src.size != vecSlot.size:
    lengError c, "a SIMD vector converts only from a vector of the same width"
  if dest.kind != NamedStack: dest.typ = vecSlot         # a consumer's generic slot is a double
  g.emitFValue(inner, dest)

proc emitCast*(g: var CodeGen; c: Cursor; dest: var Location) =
  ## FUSED `(conv|cast Type inner)`. Decisions inline (allocValue CastC/ConvC):
  ## float targets/sources force the SIMD/GPR shapes; a NARROWING cast whose
  ## inner is a symbol with a frozen home forces a fresh temp (narrow-in-place
  ## would corrupt the live variable); otherwise the inner dest-threads (the
  ## identity) and the result is re-represented in place.
  let isCast = c.exprKind == CastC
  var tc, targetCur, inner: Cursor
  block:
    var cc = c
    cc.into:
      targetCur = cc                                     # target type AS WRITTEN (nominal)
      tc = resolveType(g.prog, cc); skip cc              # target type (resolved)
      inner = cc; skip cc
      while cc.hasMore: skip cc
  let toBool = not isCast and slotOf(g.prog, tc).kind == ABool   # `x != 0`
  let targetSlot = slotOf(g.prog, targetCur)
  if isVecSlot(targetSlot):
    g.emitVecConv(c, inner, targetSlot, dest)
    return
  if g.isFloatExpr(c):
    # conversion TO float: the result is an xmm (int source → cvtsi2sd; float
    # source → precision convert).
    if dest.kind != InFReg:
      dest = g.takeFTmp(if dest.typ.kind == AFloat: dest.typ
                        else: AsmSlot(cls: AFloat, size: 8, align: 8))
    if dest.kind == NamedStack and dest.spillTemp:
      g.produceIntoFMem(c, dest); return
    let res = dest
    # The width comes from the conversion's TARGET TYPE, never from the
    # destination register's slot: `dest` is frequently a generic 8-byte float
    # temp (see the `takeFTmp` above), and reading `res.typ.size` then made every
    # `float32(x)` emit `cvtss2sd` instead of `cvtsd2ss` — reinterpreting the low
    # half of a double as a single. `float64(float32(4.5))` came out 0.0, and
    # with it `sigmatch.checkFloatLitRange`, so a self-hosted compiler rejected
    # `printF32 1.0'f32 + 4.5` (tests/nimony/typeconversions).
    let dstBits = if slotOf(g.prog, targetCur).size == 4: 32 else: 64
    if g.isFloatExpr(inner):
      var fv = res                                       # dest-pass into the operand
      # Materializing a literal at the TARGET width is the conversion only when
      # that rounds the same way: f64 -> f32 does (the literal rounds once, at
      # 32 bits). An f32 literal widened to f64 must first be ROUNDED to f32 —
      # `float64(16777217.0'f32)` is 16777216.0 — so it takes the general path.
      if isFloatLitTree(inner) and not (g.floatBits(inner) == 32 and dstBits == 64):
        # A literal is materialized straight at the TARGET width — the value
        # is converted at compile time, as a C compiler folds `(float)2.0` —
        # and there is nothing left to convert at run time. Doing both was the
        # bug: the `FloatLit` arm sized the constant by `fv`'s slot (the
        # target's), so a float64 literal bound for float32 was already a
        # single when `cvtsd2ss` read it as a double: `let x: float32 = 2.0`
        # gave 0.0 on this backend.
        fv.typ = slotOf(g.prog, targetCur)
        g.emitFValue(inner, fv)
        if res.isTemp and not g.rb.isBoundFTmp(res.f): g.bindFTmp(res.f)
      else:
        # A computed operand is produced at ITS OWN width, then converted.
        let srcBits = g.floatBits(inner)
        fv.typ = AsmSlot(cls: AFloat, size: srcBits div 8, align: srcBits div 8)
        g.emitFValue(inner, fv)
        if res.isTemp and not g.rb.isBoundFTmp(res.f): g.bindFTmp(res.f)
        g.emFcvt(res.f, res.f, dstBits, srcBits)
    else:
      var iv = needsReg(ScalarSlot)
      g.emitValue(inner, iv)
      var ivReg: Reg
      var ownIv = false
      if iv.kind == InReg:
        ivReg = iv.r
      else:                                              # spilled operand → staging
        ivReg = g.pickStagingSealed("int→float operand", iv.typ)
        g.emitLoadLoc(iv, ivReg)
        ownIv = true
      if res.isTemp and not g.rb.isBoundFTmp(res.f): g.bindFTmp(res.f)
      if isCast:
        g.fmovFromGpr(res.f, ivReg, dstBits)             # bit reinterpret, no rounding
      else:
        let (srcW, srcSigned) = g.srcWidthSigned(inner)
        g.extendTo(ivReg, srcW, srcSigned)               # normalize to the full int value
        if srcSigned or srcW < 64: g.fcvtI2F(res.f, ivReg, dstBits)
        else: g.fcvtU2F(res.f, ivReg, dstBits)           # 2^63.. has no cvtsi2sd
      if ownIv: g.giveBack(ivReg)
      else: g.freeVal(iv)
    dest = res
    return
  if g.isFloatExpr(inner):
    # FLOAT source → int/ptr target: `(conv)` is cvttsd2si and a narrow target
    # extends; `(cast)` is a BIT REINTERPRET (movq/movd out of the xmm), so it
    # neither rounds nor re-extends — the bits are the value.
    g.forceRegDest(dest)
    if dest.kind == NamedStack and dest.spillTemp:
      g.produceIntoMem(c, dest); return
    let res = dest
    # The width is the OPERAND's float type, never the slot `emitFValue` came
    # back with: a don't-care location is a generic 8-byte float, and reading
    # its size made `cast[uint32](f32)` a `movq` of 64 bits.
    let fbits = g.floatBits(inner)
    var fv = dontCare
    fv.typ = AsmSlot(cls: AFloat, size: fbits div 8, align: fbits div 8)
    g.emitFValue(inner, fv)
    let f = g.fregOperand(fv, fbits, "a spilled float→int operand")
    if res.isTemp and not g.rb.isBoundTemp(res.r): g.bindTemp(res.r, res.typ)
    if isCast:                                           # the low bits, as wide as the target
      let tslot = slotOf(g.prog, tc)
      g.fmovToGpr(res.r, f, fbits)
      g.extendTo(res.r, tslot.size * 8, signed = tslot.kind == AInt)
    elif toBool:                                         # the bits but the sign
      g.fmovToGpr(res.r, f, fbits)
      g.binImm(ShlX64, res.r, 65 - fbits)
      g.nonZeroTo01(res.r)
    else:
      let targetW = if isPtrType(tc): 64 else: intTypeWidth(tc)
      if targetW == 64 and not isPtrType(tc) and not isSignedType(tc):
        g.fcvtF2U(res.r, f, fbits)
      else:
        g.fcvtF2I(res.r, f, fbits)
        if targetW < 64: g.extendTo(res.r, targetW, signed = isSignedType(tc))
    g.freeFOperand(fv, f)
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
      # A cast CHAIN over a register-homed local (`int64(cast[int32](u))`): the
      # inner relabel threads the local's own home register up as its value,
      # and the extend below would then rewrite the LOCAL. A direct symbol
      # operand cannot hit this — a home is normalized for its declared type,
      # so it `arrivesNormalized` — but a relabel changes the type without
      # changing the register. Re-represent in a temp.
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
           (isPtrType(tc) or (not cursorIsNil(sh.typ.typ) and
                              isPtrType(resolveType(g.prog, sh.typ.typ)))):
        # A pointer-ness change over a register-homed local, with no destination
        # of our own: without a temp the value would be threaded up in the
        # SYMBOL's home and the re-representation below would `rebindLocalAs`
        # that home — retyping the local itself for the rest of its scope. A
        # later use at its declared type then fails the binding checker
        # (measured: `(cast (i 64) p)` for a chunk mask, then `p == nil`).
        g.forceRegDest(dest)
  # A memory-home destination: compute into a temp, re-represent, store.
  if dest.kind in {NamedStack, Mem} and not (dest.kind == NamedStack and dest.spillTemp):
    var tmp = needsReg(dest.typ)
    g.emitCast(c, tmp)
    let s = (if tmp.kind == InReg: tmp.r
             else: g.pickStagingSealed("a cast result", tmp.typ))
    if tmp.kind != InReg: g.emitLoadLoc(tmp, s)
    g.emitStoreLoc(dest, s)
    if tmp.kind != InReg: g.giveBack s
    else: g.freeVal(tmp)
    return
  if dest.kind == NamedStack and dest.spillTemp:
    # A SPILL-SLOT destination (`takeTmp` found the pools dry). Threading the slot
    # down as the inner's destination and returning is what the tail of this proc
    # used to do — and the `extendTo` below IS the cast, so the conversion was
    # simply dropped: `cast[uint32](z)` reached its consumer with all 64 bits. It
    # hides behind `+`/`-`/`*`, which are congruent mod 2^n; `div`, `shr` and
    # comparisons are not (`a64_cast_narrow_spilled` divides, which is why it
    # catches this and ordinary arithmetic does not).
    #
    # Route the whole node through the bridge instead: `produceIntoMem` re-enters
    # with a REGISTER destination, so the cast takes the normal path below and its
    # result is stored converted. Exactly the shape the two float arms above already
    # use, and the x86 twin of `eaaafa7`'s AArch64 fix.
    g.produceIntoMem(c, dest); return
  # Pre-retype a register-homed named dest to the INNER's type while the inner
  # emits, and put the target type back after the extend below. Two reasons, one
  # rule: int arithmetic under an int→ptr reinterpret must run int-typed, and the
  # register genuinely HOLDS the inner's value until `extendTo` converts it — a
  # `(u 8)` local receiving an `(i 64)` value is a narrowing move nifasm rejects,
  # and rightly: the narrowing is the `movzx` that follows, not the move.
  # Zero machine code either way; only the declared type moves.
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
      g.emitLoadLoc(t, home.r)
    dest = home
    return
  var preRetyped = NoSymId
  if dest.kind == InReg and not dest.isTemp:
    let nm = g.rb.boundName(dest.r)
    var st = g.getType(inner)
    # What the value ARRIVES as, which is not always the inner's static type: an
    # inner symbol that shares another local's home (an identity-cast alias) comes
    # out of THAT name's binding. `(cast (u -1) exprKind.0)` whose `exprKind.0`
    # lives in an `(i 64)` local retyped the destination to the enum's `(u 16)` and
    # then moved 64 signed bits into it — a mismatch nifasm rejects.
    if inner.kind == Symbol:
      let sh = g.plan.locationOfSym(inner.symId, cursorToPosition(g.buf[], inner))
      if sh.kind == InReg:
        let bt = g.bindTypeOf(sh.r)
        if not cursorIsNil(bt): st = bt
    if nm != NoSymId and bindTypeDiffers(g.prog, st, targetCur):
      g.rebindLocalAs(nm, dest.r, st)
      preRetyped = nm
  var iv = dest                                          # identity: thread dest down
  if iv.kind == Undef:
    # An unconstrained dest could resolve to the inner's memory home — but the
    # cast re-represents (rebind/extend) in a REGISTER. Demand reg-or-imm: a
    # foldable literal stays an Imm (returned above), a memory home loads.
    iv = regOrImm(dest.typ)
  if iv.typ.cls in {ABool, AInt, AUInt} and iv.typ.size < 8 and not isPtrType(tc) and
     (iv.kind in {NeedsReg, RegOrImm} or (iv.kind == InReg and iv.isTemp)):
    # An int↔int re-representation happens IN a register and is FINISHED by the
    # explicit `extendTo` below, so the register that receives the source must be
    # bound at the canonical 64-bit width. Binding it at the TARGET's narrow width
    # instead made `(mov u8tmp 4000)` — a literal that does not fit `(u 8)`, which
    # nifasm rejects, even though the very next `movzx` is what performs the
    # narrowing. Mirrors the a64 twin. A scratch the caller bound already (the
    # THEN value of a `cmov`) is widened the same way.
    iv.typ = ScalarSlot
    if iv.kind == InReg and g.rb.isBoundTemp(iv.r): g.bindTemp(iv.r, ScalarSlot)
  g.emitValue(inner, iv)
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
  var innerSlot = default(Location)
  if dest.kind == NamedStack and dest.spillTemp:
    # The INNER produced into a spill slot despite the register demand above
    # (`takeTmp` found the pools dry inside the recursion). Returning here is the
    # same dropped conversion as the spilled-DESTINATION case, one level down, and
    # it is not hypothetical: `shift_count_clobbers_mask` reaches it on x86-64
    # today. The re-representation below is a register operation, so bring the
    # value into the bridge, let the tail convert it there, and store it back.
    innerSlot = dest
    let s = g.pickStagingSealed("a spilled cast inner", ScalarSlot)
    g.emitLoadLoc(innerSlot, s)
    if not g.rb.isBoundTemp(s): g.bindTemp(s, ScalarSlot)
    dest = regLoc(s, ScalarSlot, isTemp = true)
  assert dest.kind == InReg, "arkham x64n: cast result " & $dest.kind
  let res2 = dest
  let ptrTarget = isPtrType(tc)
  let srcPtr = isPtrType(resolveType(g.prog, g.getType(inner)))
  let kindChange = ptrTarget or srcPtr
  if kindChange:
    let reboundAs = (if ptrTarget: slotOf(g.prog, targetCur) else: ScalarSlot)
    if res2.isTemp:
      g.bindTemp(res2.r, reboundAs)
    else:
      let nm = g.rb.boundName(res2.r)                    # the register's named local
      if nm != NoSymId: g.rebindLocalAs(nm, res2.r, targetCur)
    # And say so in the LOCATION, not only in the binding. They are two records of
    # one fact and the caller reads the Location: `emitBin` binds its result temp
    # at `lDest.typ`, so a cast that left the inner's slot there had the ADD's
    # destination declared as the inner's type. `cast[ptr char](cast[uint](p) + n)`
    # — the sanctioned way to offset a pointer — came out as `(add <aptr> …)`, which
    # is exactly the arithmetic-on-a-pointer nifasm rejects. Only reachable with a
    # bigger `InlineTinyBound`, which is what put this shape in one basic block.
    dest.typ = reboundAs
  let (srcW, srcSigned) = g.srcWidthSigned(inner)
  if kindChange:
    if ptrTarget and not srcPtr and srcW < 64 and
       not g.arrivesNormalized(inner, srcW, signed = false):
      g.extendTo(res2.r, srcW, signed = false)
    elif not ptrTarget:                                  # an address cut to a narrower integer
      g.extendTo(res2.r, intTypeWidth(tc), isSignedType(tc))
  else:
    let targetW = intTypeWidth(tc)
    let srcSgn = (not isCast) and srcSigned
    # A widening extends the source, which is the target's value unless a signed
    # source meets an unsigned target (`uint16(-2'i8)`): that one is truncated to
    # the target like a narrowing.
    if srcW < targetW and (not srcSgn or isSignedType(tc)):
      if not g.arrivesNormalized(inner, srcW, srcSgn):
        g.extendTo(res2.r, srcW, srcSgn)                                # widen
    else:
      let sgn = isSignedType(tc)
      if not g.arrivesNormalized(inner, targetW, sgn):
        g.extendTo(res2.r, targetW, sgn)                              # narrow / equal
    if toBool: g.nonZeroTo01(res2.r)
  # The register now holds the TARGET's value, so put the target type back on the
  # name the pre-retype above widened (see there). `kindChange` already did it.
  if not kindChange:
    if preRetyped != NoSymId:
      g.rebindLocalAs(preRetyped, res2.r, targetCur)
    elif res2.isTemp:
      # Same lesson as the `kindChange` branch above: say the target type in the
      # LOCATION as well as the binding, or the consumer mints its own temp at
      # the INNER's width.
      if g.rb.isBoundTemp(res2.r): g.rebindTempAs(res2.r, targetCur)
      else: g.bindTemp(res2.r, slotOf(g.prog, targetCur))
      dest.typ = slotOf(g.prog, targetCur)
  if innerSlot.kind == NamedStack:
    # Converted in the bridge (see above): put it back in the slot the caller was
    # handed, and give the Location back as that slot — now carrying the TARGET's
    # type, which is what the value in it is.
    g.emitStoreLoc(innerSlot, res2.r)
    g.giveBack res2.r
    innerSlot.typ = dest.typ
    dest = innerSlot

proc callClaims(md: MachineDesc; plan: CallPlan; hiddenPtr: bool): set[Reg] =
  ## Every register the call has a claim on from its first argument to the
  ## `(call)`: the register-passed words of all its arguments, marshalled or
  ## not, and a hidden result pointer. A park may not sit in any of them.
  result = {}
  if hiddenPtr or plan.retByRef: result.incl md.intArgRegs[0]
  for pl in plan.args:
    if not pl.isFloat and not pl.onStack:
      for k in 0 ..< pl.words: result.incl md.gprAt(pl, k)

type
  MoveSrc = enum
    ## Where a register-passed argument word comes from once phase 1 has run.
    ## None of them is computed any more: each is a register, a place in memory,
    ## or an address, and phase 2 only moves.
    msLeaf         ## a scalar leaf expression `cur` (a literal, a symbol), loaded
                   ## by `emitValue`/`emitFValue` — an extension happens in place
    msReg          ## register `r` (a float move: `f`): a park, a pair-home word
    msLoc          ## the park slot `loc`
    msSlotWord     ## word `idx` of the named stack slot `name`
    msPtrWord      ## word `idx` of the aggregate the register `r` points to
    msSlotPtrWord  ## word `idx` of the aggregate the slot `loc` holds a pointer to
    msGlobalWord   ## word `idx` of the global (or thread-local) `name`
    msHomeAddr     ## `&name`, a stack home (a `StackPtr` home: the pointer it holds)
    msGlobalAddr   ## `&name`, a module-level global
    msTvarAddr     ## `&name`, a thread-local
    msFloatBits    ## the bit pattern of the double in the float park `loc` (a Win64
                   ## variadic double in a register position, `ParamPlace.floatBits`)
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
    idx, bytes: int              ## the word index; `bytes < 8`: a partial tail
                                 ## (a float: its width)
    isTvar: bool
    valueSym: SymId              ## a leaf's own symbol, which may stay bound to `dst`
    reads: set[Reg]              ## the registers loading this move reads
    freads: set[FReg]

proc emitCallInner(g: var CodeGen; c: Cursor; dest: var Location; hiddenPtr = false;
                   tail = false) =
  ## A call: every argument expression runs, each register-passed word becomes a
  ## move into its ABI register, and the moves are performed as one parallel move
  ## (see the phases below); the result settles from rax/xmm0 into `dest`.
  ## `hiddenPtr` documents a >16B-result call whose rdi the caller pre-loaded;
  ## the plan derives the same fact from the callee's return type.
  ##
  ## `tail` marks a call in `(ret (call …))` position. Leng binds every call and
  ## forbids nesting them, so that shape is not an expression the backend gets to
  ## second-guess — it is the producer saying "tail-call this", and the legality
  ## question (nothing of ours may outlive the frame) was answered there. Here it
  ## means only: after the arguments are in place, undo the prologue and JUMP. The
  ## callee then returns to our caller with our return value already in rax/xmm0,
  ## so nothing is bound afterwards and nothing follows.
  ##
  ## `(popframe)` rather than an inline teardown because arkham does not know its
  ## own frame yet: `usedCallee`/`hasStackVars` are final only after the whole body
  ## is emitted. nifasm has assembled the prologue by the time it reaches the
  ## marker and can simply reverse it.
  g.bridgeStep("a call", bdTwoInRegs)
  # The CALLEE's argument convention. It is arkham's own (SysV) for everything arkham
  # generates, and the OS's for the one foreign boundary: a call out to an `importc`'d
  # Windows API or through a `stdcall` proctype. Only the argument REGISTERS and the
  # result convention differ — the temp / callee-saved pools stay `g.md`'s, because
  # those describe this caller's own register file.
  let amd = g.callConvOf(c)
  let foreignCall = amd.positionalArgs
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
  var stagedFnptr = NoReg
  var fnptrLoc = dontCare                            # the held fn-ptr value (freed post-call)
  if indirect:
    let proctype = g.proctypeOfTarget(targetCur)
    var retType = proctype
    block:
      var q = proctype
      q.into:
        skip q; skip q
        retType = q
        while q.hasMore: skip q
    if hiddenPtr:
      # The CALLER already wrote the hidden result pointer into rdi (the
      # `hiddenPtr = true` sites in the aggregate-store arms). The marshalling
      # below seals rdi — but the target is evaluated FIRST, and a `(mem …)`
      # chain like `m.context.hook` stages its intermediate pointer through
      # whichever volatile is free, rdi included. Seal it now; the seal is
      # lifted with the argument seals after the call.
      g.rb.sealAccum amd.intArgRegs[0]
    fnptrLoc = needsReg(ScalarSlot)
    g.emitValue(targetCur, fnptrLoc)               # fn-ptr target → a held register
    # The fn-ptr must outlive the marshalling below, and the marshalling treats
    # whatever is bound to an argument register as dead (`releaseArgDest`): it
    # kills the name and overwrites the register. Every other value there IS dead
    # at a call, but the target is evaluated FIRST and read AT the call. With r10,
    # r11 and rax taken, the value core hands out the next staging candidate —
    # an argument register — and the target would be killed inside its own
    # `(prepare …)`. So the HELD register is picked off them. Only that one: the
    # evaluation's intermediates are dead before the marshalling starts, and
    # sealing the argument registers for all of it leaves a `(mem …)` chain only
    # the reserved bridge (the stress pass's bridge-budget assertion).
    if fnptrLoc.kind != InReg or fnptrLoc.r in amd.intArgRegs:
      var argSeals: set[Reg] = {}
      for r in amd.intArgRegs:
        if not g.rb.isAccum(r): argSeals.incl r
      for r in argSeals: g.rb.sealAccum r
      stagedFnptr = g.pickStagingSealed("an indirect call target", AddrSlot)
      g.rb.unsealAccums argSeals
      if fnptrLoc.kind == InReg:                   # an argument register: move it off
        g.movReg(stagedFnptr, fnptrLoc.r)
        g.freeVal(fnptrLoc)
        fnptrLoc = dontCare
      else:                                        # pool-dry etmp: staged reload
        assert fnptrLoc.kind == NamedStack, "arkham x64n: indirect call target loc " & $fnptrLoc.kind
        g.emitLoadLoc(fnptrLoc, stagedFnptr)
      fnptrReg = stagedFnptr
    else:
      fnptrReg = fnptrLoc.r
    let foreignAbi = isForeignAbiProctype(g.prog, proctype)
    let foreignResult = isCConvProctype(g.prog, proctype)
    if targetCur.kind == Symbol and g.rb.boundName(fnptrReg) == targetCur.symId:
      tgt = CallTarget(asmName: targetCur.symId, retType: retType, foreignAbi: foreignAbi,
                       foreignResult: foreignResult)
    else:
      let nm = g.rb.freshTmpName(g.prog.pool, "fntmp")
      g.ab.tree RebindX64:
        g.ab.symDef nm
        var pc = proctype
        g.genTypeBody(pc)
        g.ab.rawReg fnptrReg
      g.rb.bindScratch(fnptrReg, nm, isPtr = false)
      fnTargetName = nm
      tgt = CallTarget(asmName: nm, retType: retType, foreignAbi: foreignAbi,
                       foreignResult: foreignResult)
  else:
    tgt = g.directCallTarget(fsym)
    if tgt.memIntrin.len > 0:                      # C mem* intrinsic → inline loop
      g.emitMemIntrin(argCurs, tgt.memIntrin)      # (fused arg emission inside)
      g.settleResultReg(dest, RAX)
      return
    if tgt.bitBuiltin.len > 0:                     # GCC bit builtin → inline bsf/…
      g.emitBitBuiltin(argCurs, tgt.bitBuiltin)
      g.settleResultReg(dest, RAX)
      return
  let isSyscall = tgt.syscall
  let hasResult = not retIsVoid(tgt.retType)
  let resSlot = if hasResult: slotOf(g.prog, tgt.retType) else: AsmSlot(cls: AInt, size: 8, align: 8)
  let resultIsFloat = hasResult and resSlot.kind == AFloat
  let resultByRef = hasResult and resSlot.kind == AMem and amd.passesByRef(resSlot.size)
  var callArgSlots: seq[AsmSlot] = @[]
  for a in argCurs: callArgSlots.add g.exprSlot(a)
  # A `{.varargs.}` extern: the call goes through a declaration of its own SHAPE
  # (`variadicTarget`), so every variadic argument has a parameter to be marshalled
  # into. On Windows a double in a register position travels as its bits; SysV
  # passes the variadic tail exactly like fixed arguments (and counts the vector
  # registers in `al`, see below).
  if tgt.extern: checkImportLib(tgt)   # only a CALL needs a library to bind it
  let variadicFrom = if tgt.extern and tgt.isVarargs: tgt.fixedParams else: -1
  if variadicFrom >= 0:
    tgt.asmName = g.variadicTarget(tgt.asmName, callArgSlots, variadicFrom)
  let plan = planCall(amd, callArgSlots, resultByRef,
                      (if foreignCall: variadicFrom else: -1))
  if foreignCall:
    # A Win64 call ALWAYS has an outgoing stack-argument area — the 32-byte shadow
    # space — even with no stack-passed argument, so the frame must carry the
    # `(ssize)` region nifasm reserved it in. (The stack-arg arms below set this too,
    # but only when an argument actually spills; four arguments or fewer would leave
    # the callee spilling its registers over this frame's return address.)
    g.plan.hasStackVars = true
  # A tail call is a DIRECTIVE, not a shape to be validated — whether anything of
  # ours may outlive the frame was decided by whoever wrote `(ret (call …))`. What
  # is checked here is only what arkham cannot MECHANICALLY do: an outgoing stack
  # argument is written at `[rsp, …]` that `(popframe)` moves rsp out from under; an
  # external target goes through the IAT/GOT and an indirect one through a register
  # `(popframe)` restores, so neither reaches a plain `jmp rel32`; a syscall is not a
  # branch at all; a >16B result travels through a hidden pointer that is not ours to
  # forward; and a Win64 call always owns a 32-byte shadow area in this frame.
  # Declining is silent and costs nothing — the call is emitted as an ordinary one.
  # (`tailCallEmitted` is cleared by the WRAPPER, not here: the mem-intrinsic and
  # bit-builtin paths above return early, and a stale `true` from an earlier call
  # would make `RetS` skip the epilogue jump.)
  var doTail = tail and not indirect and not tgt.extern and not tgt.syscall and
               not tgt.indirect and not resultByRef and not foreignCall and
               not g.win64Entry and  # `(popframe)` would skip the xmm6–15 restore
               not g.isInterrupt     # … and `jmp` would skip the `iretq`
  # An aggregate LARGER than `aggrByRefThreshold` is passed indirectly on both x64
  # ABIs (SysV 16, Win64 8): the caller allocates the copy in its OWN frame and hands
  # the callee a pointer to it. `(popframe)` gives that frame back before the `jmp`,
  # and the callee's frame starts exactly where ours was — so it overwrites the
  # argument it was called with, through the pointer it was handed. Declining is the
  # only answer: the copy is the ABI's, not an optimization we may skip.
  #
  # `frameIsAddressable` does not cover it, and neither does `tailCallLeaksFrame`
  # below: the first scans `plan.symPos`, the DECLARED symbols, and the second the
  # argument SYNTAX, while this copy is minted by the marshalling below — a proc whose
  # only statement is `f(Big(a: …))` has no stack-homed local and no `addr` in sight.
  if doTail:
    for pl in plan.args:
      if pl.onStack or (pl.isAgg and pl.byRef): doTail = false
  # `(popframe)` gives our slots back BEFORE the `jmp`, and the callee's frame starts
  # where ours was — so an argument that is the address of one of OUR locals points at
  # memory the callee is about to overwrite. Declining here is the whole guard, and it
  # covers the `(ret (call …))` encoding as well as the void statement-call one.
  if doTail and g.tailCallLeaksFrame(argCurs): doTail = false
  # Which ABI argument registers does a LATER argument overwrite by ISA fiat?
  var laterClob: seq[set[Reg]] = @[]
  block:
    var per: seq[set[Reg]] = @[]
    for a in argCurs: per.add g.fixedRegsClobberedBy(a)
    laterClob = newSeq[set[Reg]](per.len + 1)
    for i in countdown(per.len - 1, 0): laterClob[i] = laterClob[i+1] + per[i]
  var heldArgs: seq[Location] = @[]                # parked survivors, freed post-call
  let claims = amd.callClaims(plan, hiddenPtr or resultByRef)

  proc settleCallResult(g: var CodeGen; dest: var Location) {.closure.} =
    ## Move the call result (rax / xmm0) into `dest`.
    if not hasResult: return
    if resultIsFloat:
      if dest.kind != InFReg:
        dest = g.takeFTmp(resSlot)                 # the float pool excludes xmm0
      if dest.kind == InFReg:
        if dest.isTemp and not g.rb.isBoundFTmp(dest.f): g.bindFTmp(dest.f)
        if dest.f != FloatRet:
          g.fmovF(dest.f, FloatRet, (if dest.typ.size == 4: 32 else: 64))
      else:                                        # eftmp slot: store xmm0 straight
        g.emitStoreFLoc(dest, FloatRet, dest.typ.size * 8)
    elif resSlot.kind == AMem:
      discard                                      # aggregate result: consumed by the caller
    else:
      case dest.kind
      of Undef, NeedsReg, RegOrImm:
        dest = regLoc(RAX, resSlot, isTemp = true)
        if not g.rb.isBoundTemp(RAX): g.bindTemp(RAX, resSlot)
      of InReg:
        if dest.isTemp and not g.rb.isBoundTemp(dest.r): g.bindTemp(dest.r, resSlot)
        if dest.r != RAX: g.movReg(dest.r, RAX)
      of NamedStack, Mem:
        let bound = g.rb.isBoundTemp(RAX)
        if not bound: g.bindTemp(RAX, resSlot)
        g.emitStoreLoc(dest, RAX)
        if not bound: g.unbindTemp(RAX)
      else: raiseAssert "arkham x64n: call result dest " & $dest.kind

  # ── chibicc's shape (codegen.c `push_args` / `ND_FUNCALL`), with registers.
  #
  # Phase 1 runs EVERY argument expression and reduces each register-passed word
  # to a MOVE: a source that is no longer computed (a register, a place in memory,
  # an address) and the ABI register it belongs in. Phase 2 performs the moves as
  # ONE PARALLEL MOVE. That is the whole design; what follows are its two rules.
  #
  # A source must SURVIVE phase 1. Memory does. A register does unless a later
  # argument destroys it by ISA fiat (`fixedRegsClobberedBy`: rcx for a variable
  # shift, rdx/rax for a division): a source reading such a register is
  # materialized into a park now. A park itself is never an argument register.
  #
  # A move may be performed EARLY, during phase 1, when its ABI register is
  # destroyed by no later argument and read by no other argument — then nothing
  # can observe the difference. It keeps the common case in source order and
  # lets a computed scalar be built straight in its register. Nothing else is
  # special: a source that sits in ANOTHER argument's ABI register (a parameter
  # still in its incoming register, a pair home, a by-reference pointer) is just
  # a move whose read the resolver orders — or, in a cycle, stashes.
  #
  # MODEL: proofs/call_marshal.tla — phase 1 is `EvalHome`/`EvalComp`/`EvalAddr`,
  # `placeNow` is `PlaceNow`, a `redirect` for exposure is the park in `EvalHome`,
  # `resolve` is `Load`/`Stash`; `ARKHAM_STRESS_MOVES=late` is `Route`'s late
  # branch, which the model may always take.
  var sealedArgs: set[Reg] = {}
  var sealedFArgs: set[FReg] = {}
  var pending: seq[ArgMove] = @[]
  var stashes: seq[Reg] = @[]
  var fclaims: set[FReg] = {}
  for pl in plan.args:
    if pl.isFloat and not pl.onStack: fclaims.incl amd.floatArgRegs[pl.fpIndex]
  var reads = newSeq[set[Reg]](argCurs.len)      # among the claimed registers
  var freads = newSeq[set[FReg]](argCurs.len)
  for j in 0 ..< argCurs.len:
    for r in claims:
      if g.exprReadsReg(argCurs[j], r): reads[j].incl r
    for f in fclaims:
      if g.exprReadsFReg(argCurs[j], f): freads[j].incl f
  proc placeNow(j: int; m: ArgMove; computes = false): bool {.closure.} =
    ## May argument `j`'s move `m` write its ABI register during phase 1? A move
    ## that `computes` its value is evaluation, not movement: the stress mode
    ## leaves it be (see `stressLateMoves`).
    if stressLateMoves and not computes: return false
    if m.fdst != NoFReg:
      for k in 0 ..< freads.len:
        if k != j and m.fdst in freads[k]: return false
      return true
    if m.dst in laterClob[j+1]: return false
    for k in 0 ..< reads.len:
      if k != j and m.dst in reads[k]: return false
    true
  proc park(g: var CodeGen; j: int; slot: AsmSlot): Location {.closure.} =
    ## A park for argument `j`, sealed for the rest of the call and freed after it.
    result = g.takeParked(claims + laterClob[j+1], slot)
    heldArgs.add result
    if result.kind == InReg:
      g.rb.sealAccum result.r; sealedArgs.incl result.r
  proc fpark(g: var CodeGen; bytes: int): Location {.closure.} =
    ## A float park: a SIMD temp (never an argument register), or a spill slot.
    result = g.takeFTmp(AsmSlot(cls: AFloat, size: bytes, align: bytes))
    heldArgs.add result
    if result.kind == InFReg: g.bindFTmp(result.f)
  template outgoingSlot(g: var CodeGen; nameIdx, k: int; indexed: bool) =
    g.ab.tree MemX:
      g.ab.rawReg RSP
      g.ab.tree ArgX:
        g.ab.sym g.paramName(nameIdx)
        if indexed: g.ab.intLit k.int64
  g.ab.tree PrepareX64:
    g.ab.sym tgt.asmName
    if resultByRef:
      g.ab.tree MovX64:
        g.ab.tree ArgX: g.ab.sym g.paramName(0)
        g.emReg amd.intArgRegs[0]
      g.rb.sealAccum amd.intArgRegs[0]; sealedArgs.incl amd.intArgRegs[0]
    proc bindArg(g: var CodeGen; dst: Reg; nameIdx, word: int) {.closure.} =
      g.ab.tree MovX64:
        g.ab.tree ArgX:
          g.ab.sym g.paramName(nameIdx)
          if word >= 0: g.ab.intLit word.int64
        g.emReg dst
      g.rb.sealAccum dst; sealedArgs.incl dst
    proc loadWord(g: var CodeGen; dst, p: Reg; idx, bytes: int) =
      if bytes < 8: g.loadPartialThroughPtr(dst, p, idx * 8, bytes)
      else:
        g.ab.tree MovX64: (g.emReg dst; g.emWordThroughPtr(p, idx))
    proc loadAddr(g: var CodeGen; m: ArgMove; s: Reg) =
      ## `s` ← the address a `msSlotPtrWord` / `msGlobalWord` reads its word through.
      if m.kind == msSlotPtrWord: g.emitLoadLoc(m.loc, s)
      elif m.isTvar: g.emTvarAddr(s, m.name)
      else: g.emGlobalAddr(s, m.name)
    proc load(g: var CodeGen; m: ArgMove; dst: Reg) =
      ## `dst` ← the move's source.
      case m.kind
      of msLeaf:
        var aD = regLoc(dst, ScalarSlot)
        g.emitValue(m.cur, aD)
        assert aD.kind == InReg and aD.r == dst,
               "arkham x64n: a leaf argument was loaded outside its ABI register"
      of msReg: g.movReg(dst, m.r)
      of msLoc: g.emitLoadLoc(m.loc, dst)
      of msSlotWord:
        g.ab.tree MovX64: (g.emReg dst; g.emWordAtSlot(m.name, m.idx * 8))
      of msPtrWord: g.loadWord(dst, m.r, m.idx, m.bytes)
      of msSlotPtrWord, msGlobalWord:
        let s = g.pickStagingSealed("an aggregate-arg address", AddrSlot)
        g.loadAddr(m, s)
        g.loadWord(dst, s, m.idx, m.bytes)
        g.giveBack s
      of msHomeAddr: g.emAggrHomeAddr(dst, m.name)
      of msGlobalAddr: g.emGlobalAddr(dst, m.name)
      of msTvarAddr: g.emTvarAddr(dst, m.name)
      of msFloatBits:
        var f = m.loc.f
        if m.loc.kind != InFReg:
          f = g.pickFStagingSealed("a variadic double's bits")
          g.emFloatScalarLoad(f, m.loc.name, 64)
        g.ab.tree MovfqX64: (g.emReg dst; g.emFReg f)
        if m.loc.kind != InFReg: g.rb.unsealF f
    proc emitMove(g: var CodeGen; m: ArgMove) {.closure.} =
      if m.fdst != NoFReg:
        let bits = m.bytes * 8
        let slot = AsmSlot(cls: AFloat, size: m.bytes, align: m.bytes)
        g.rb.sealF m.fdst; sealedFArgs.incl m.fdst
        case m.kind
        of msLeaf:
          var fD = fregLoc(m.fdst, slot)
          g.emitFValue(m.cur, fD)
          assert fD.kind == InFReg and fD.f == m.fdst,
                 "arkham x64n: a float argument was loaded outside its ABI register"
        of msReg: g.fmovF(m.fdst, m.f, bits)
        of msLoc: g.emFloatScalarLoad(m.fdst, m.loc.name, bits)
        else: raiseAssert "arkham x64n: a float argument move from " & $m.kind
        g.ab.tree (if bits == 32: MovssX64 else: MovsdX64):
          g.ab.tree ArgX: g.ab.sym g.paramName(m.nameIdx)
          g.emFReg m.fdst
        return
      if not (m.kind == msReg and m.r == m.dst):
        g.releaseArgDest(m.dst, m.valueSym)
      g.rb.sealAccum m.dst; sealedArgs.incl m.dst   # no staging inside the load
      g.load(m, m.dst)
      g.bindArg(m.dst, m.nameIdx, m.word)
    proc storeOutgoing(g: var CodeGen; ms: seq[ArgMove]) =
      ## A stack-passed argument's words: the outgoing slot IS their park, written
      ## at once — through one address when they need one.
      var base = NoReg
      if ms[0].kind in {msSlotPtrWord, msGlobalWord}:
        base = g.pickStagingSealed("a stack aggregate-arg address", AddrSlot)
        g.loadAddr(ms[0], base)
      for m in ms:
        let s = g.pickStagingSealed("a stack aggregate-arg word", AddrSlot)
        if base != NoReg: g.loadWord(s, base, m.idx, m.bytes)
        else: g.load(m, s)
        g.ab.tree MovX64: (g.outgoingSlot(m.nameIdx, m.idx, m.word >= 0); g.emReg s)
        g.giveBack s
      if base != NoReg: g.giveBack base
    proc sameAddr(a, b: ArgMove): bool =
      ## Two moves reading their words through the same address.
      a.kind == b.kind and a.kind in {msSlotPtrWord, msGlobalWord} and
        a.nameIdx == b.nameIdx and a.name == b.name and a.isTvar == b.isTvar and
        (a.kind != msSlotPtrWord or a.loc.name == b.loc.name)
    proc emitAddrGroup(g: var CodeGen; grp: seq[ArgMove]) {.closure.} =
      ## The words of one argument behind one address: the address is loaded once.
      for m in grp:
        g.releaseArgDest(m.dst, NoSymId)
        g.rb.sealAccum m.dst; sealedArgs.incl m.dst
      let s = g.pickStagingSealed("an aggregate-arg address", AddrSlot)
      g.loadAddr(grp[0], s)
      for m in grp:
        g.loadWord(m.dst, s, m.idx, m.bytes)
        g.bindArg(m.dst, m.nameIdx, m.word)
      g.giveBack s
    proc evalInto(g: var CodeGen; m: var ArgMove; p: Location) =
      ## A leaf/computed move's expression, evaluated into `p` now; the move
      ## then only moves from there.
      var aD = p
      if m.fdst != NoFReg: g.emitFValue(m.cur, aD) else: g.emitValue(m.cur, aD)
      assert aD.kind == p.kind and (aD.kind != InReg or aD.r == p.r) and
             (aD.kind != InFReg or aD.f == p.f),
             "arkham x64n: a call argument moved under its producer"
      m.valueSym = NoSymId
      m.reads = {}; m.freads = {}
      case p.kind
      of InReg: (m.kind = msReg; m.r = p.r; m.reads = {p.r})
      of InFReg: (m.kind = msReg; m.f = p.f; m.freads = {p.f})
      else: (m.kind = msLoc; m.loc = p)
    proc redirect(g: var CodeGen; ms: var seq[ArgMove]; d: Reg; j: int; stash: bool) =
      ## Every move in `ms` that reads register `d` reads a copy made NOW instead —
      ## a park of argument `j`, or (`stash`) a staging register for the rest of
      ## the call. The one tool for a source that cannot stay where it is: one a
      ## later argument destroys, or one on a cycle of the parallel move.
      proc copyDest(g: var CodeGen; slot: AsmSlot): Location {.closure.} =
        if stash:
          let s = g.pickStagingSealed("a call-argument cycle", slot)
          stashes.add s
          regLoc(s, slot)
        else: g.park(j, slot)
      var copy = noLoc
      for m in ms.mitems:
        if d notin m.reads: continue
        if m.kind == msLeaf:
          g.evalInto(m, g.copyDest(ScalarSlot))   # an expression is evaluated, not copied
          continue
        assert m.kind in {msReg, msPtrWord} and m.r == d,
               "arkham x64n: a call-argument move reads a register it does not name"
        if copy.kind == NoLoc:
          copy = g.copyDest(if m.kind == msPtrWord: AddrSlot else: ScalarSlot)
          if copy.kind == InReg: g.movReg(copy.r, d) else: g.emitStoreLoc(copy, d)
        if copy.kind == InReg:
          m.r = copy.r; m.reads = {copy.r}
        else:
          m.kind = (if m.kind == msReg: msLoc else: msSlotPtrWord)
          m.loc = copy; m.reads = {}
    proc fredirect(g: var CodeGen; ms: var seq[ArgMove]; d: FReg) =
      ## `redirect` for a float register (only a cycle needs it: no instruction
      ## destroys a SIMD register by fiat). A float park is never an argument
      ## register — the float temp pools exclude them on every target.
      var copy = noLoc
      for m in ms.mitems:
        if d notin m.freads: continue
        if m.kind == msLeaf:
          g.evalInto(m, g.fpark(m.bytes))
          continue
        assert m.kind == msReg and m.f == d,
               "arkham x64n: a float argument move reads a register it does not name"
        if copy.kind == NoLoc:
          copy = g.fpark(m.bytes)
          if copy.kind == InFReg:
            g.fmovF(copy.f, d, m.bytes * 8)
          else: g.emitStoreFLoc(copy, d, m.bytes * 8)
        if copy.kind == InFReg: (m.f = copy.f; m.freads = {copy.f})
        else: (m.kind = msLoc; m.loc = copy; m.freads = {})
    proc resolve(g: var CodeGen; ms: seq[ArgMove]) =
      ## Perform `ms` as one parallel move: a move goes once no other remaining
      ## move reads its destination. When none can go, every remaining
      ## destination is read by another move — a cycle — and redirecting one
      ## destination's readers to a stash breaks it.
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
          var busy: set[Reg] = {}
          for m in ms: busy = busy + m.reads + {m.dst}
          var fresh: set[Reg] = {}
          for r in busy:
            if not g.plan.isSealed(r): fresh.incl r
          g.plan.seal fresh                        # the stash must not alias a move
          let d = ms[0].dst
          g.redirect(ms, d, -1, stash = true)
          g.plan.unseal fresh
    # ── phase 1: every argument expression runs ──────────────────────────────
    for j in 0 ..< argCurs.len:
      let a = argCurs[j]
      let pl = plan.args[j]
      let nameIdx = pl.ord
      if pl.isAgg:
        let tcur = g.getType(a)
        if tcur.kind != Symbol:
          raiseAssert "arkham x64: aggregate call-arg of non-nominal type"
        let tn = tcur.symId
        let byteSize = aggrByteSize(g.prog, tn)
        if pl.onStack:
          g.plan.hasStackVars = true           # outgoing stack-arg area ⇒ frame sub
        var dsts: set[Reg] = {}
        var now = true                         # a stack word is always stored now
        var ms: seq[ArgMove] = @[]
        for k in 0 ..< pl.words:
          let dst = (if pl.onStack: NoReg else: amd.gprAt(pl, k))
          ms.add ArgMove(dst: dst, fdst: NoFReg, f: NoFReg, nameIdx: nameIdx,
                         word: (if pl.byRef: -1 else: k),
                         idx: k, bytes: min(8, byteSize - k * 8), r: NoReg)
          if dst != NoReg:
            dsts.incl dst
            if not placeNow(j, ms[^1]): now = false
        template fromPtr(p: Location) =
          ## Every word through the pointer at `p` (a register or a slot).
          for m in ms.mitems:
            if pl.byRef:
              if p.kind == InReg: (m.kind = msReg; m.r = p.r; m.reads = {p.r})
              else: (m.kind = msLoc; m.loc = p)
            elif p.kind == InReg: (m.kind = msPtrWord; m.r = p.r; m.reads = {p.r})
            else: (m.kind = msSlotPtrWord; m.loc = p)
        var staged = NoReg
        if a.kind == TagLit and a.exprKind in {DotC, DerefC, AtC, PatC}:
          # The address is the computed part. When every word goes now it needs
          # a register only for the moves that follow at once; else a park.
          g.emitLvalue(a)
          var p: Location
          if now:
            g.plan.seal dsts                   # the pick must not alias a word
            staged = g.pickStagingSealed("an aggregate-arg address", AddrSlot)
            g.plan.unseal dsts
            p = regLoc(staged, AddrSlot)
          else:
            p = g.park(j, AddrSlot)
          if p.kind == InReg:
            g.aggrAddrInto(a, p.r, AddrSlot, doBind = false)   # bound by the pick
          else:
            let s = g.pickStagingSealed("an aggregate-arg address", AddrSlot)
            g.aggrAddrInto(a, s, AddrSlot, doBind = false)
            g.emitStoreLoc(p, s)
            g.giveBack s
          g.freeLvalTemps(a)
          fromPtr(p)
        else:
          # In memory already, or BUILT into memory here (a constructor into its
          # synthetic slot) — which is what phase 1 exists for.
          let (home, ptrReg, isTvar) = g.aggrArgSource(a, tcur, tn)
          let hl = (if home != NoSymId and a.kind == Symbol:
                      g.plan.locationOfSym(home, cursorToPosition(g.buf[], a))
                    else: noLoc)
          if ptrReg != NoReg:
            fromPtr(regLoc(ptrReg, AddrSlot))
          elif hl.kind == StackPtr:
            fromPtr(namedStackLoc(hl.ptrName, AddrSlot))
          elif hl.kind == InRegPair and not pl.byRef:
            for m in ms.mitems:
              m.kind = msReg; m.r = pairWord(hl, m.idx); m.reads = {m.r}
          else:
            var name = home
            if hl.kind == InRegPair:
              # Passed by reference, so it needs an address: a slot of its own.
              name = g.lengSym(synth("pairaddr") & $cursorToPosition(g.buf[], a) & ".0")
              g.emTypedStackVar(name, tcur)
              for k in 0 ..< aggrWordCount(g.prog, tn):
                g.ab.tree MovX64: (g.emWordAtSlot(name, k * 8); g.emReg pairWord(hl, k))
            elif home == NoSymId:
              name = a.symId
            for m in ms.mitems:
              m.name = name; m.isTvar = isTvar
              m.kind =
                if home != NoSymId or hl.kind == InRegPair:
                  (if pl.byRef: msHomeAddr else: msSlotWord)
                elif pl.byRef: (if isTvar: msTvarAddr else: msGlobalAddr)
                else: msGlobalWord
        if pl.onStack:
          g.storeOutgoing(ms)
        elif now:
          g.resolve(ms)
        else:
          for r in laterClob[j+1]: g.redirect(ms, r, j, stash = false)
          for m in ms: pending.add m
        if staged != NoReg: g.giveBack staged
      elif pl.onStack and g.isFloatExpr(a):
        # A float past the SIMD argument registers (the 9th+): evaluated into a
        # float temp — or its spill slot, when the pool is dry — and stored into its
        # outgoing slot at once, exactly as a 7th+ scalar is. The slot IS its park:
        # nothing later in the call can disturb it. The width is the argument's own,
        # for the reason the register arm below gives.
        g.plan.hasStackVars = true             # outgoing stack-arg area ⇒ frame sub
        let bytes = (if g.exprSlot(a).kind == AFloat: g.exprSlot(a).size else: 8)
        let op = if bytes == 4: MovssX64 else: MovsdX64
        let p = g.takeFTmp(AsmSlot(cls: AFloat, size: bytes, align: bytes))
        if p.kind == InFReg: g.bindFTmp(p.f)
        var fD = p
        g.emitFValue(a, fD)
        assert fD.kind == p.kind and (fD.kind != InFReg or fD.f == p.f),
               "arkham x64n: a stack-passed float argument moved under its producer"
        if p.kind == InFReg:
          g.ab.tree op: (g.outgoingSlot(nameIdx, 0, false); g.emFReg p.f)
        else:
          let s = g.pickFStagingSealed("a spilled stack-passed float argument")
          g.emFloatScalarLoad(s, p.name, bytes * 8)
          g.ab.tree op: (g.outgoingSlot(nameIdx, 0, false); g.emFReg s)
          g.rb.unsealF s
        g.freeVal(p)
      elif pl.onStack:
        # 7th+ scalar: any register, stored into its outgoing slot, released.
        g.plan.hasStackVars = true             # outgoing stack-arg area ⇒ frame sub
        var aD = needsReg(ScalarSlot)
        g.emitValue(a, aD)
        var srcReg = NoReg
        var ownSrc = false
        if aD.kind == InReg:
          srcReg = aD.r
        else:                                  # pool-dry etmp: staged reload
          srcReg = g.pickStaging("a spilled call-arg reload")
          g.bindTemp(srcReg, ScalarSlot)
          g.emitLoadLoc(aD, srcReg)
          ownSrc = true
        g.ab.tree MovX64: (g.outgoingSlot(nameIdx, 0, false); g.emReg srcReg)
        if ownSrc: g.giveBack srcReg else: g.freeVal(aD)
      elif pl.floatBits:
        # A Win64 variadic double in a register position: evaluated into a float
        # park now, its bits moved into the GPR with the other moves.
        let p = g.fpark(8)
        var fD = p
        g.emitFValue(a, fD)
        var ms = @[ArgMove(dst: amd.gprAt(pl), fdst: NoFReg, f: NoFReg, r: NoReg,
                           nameIdx: nameIdx, word: -1, kind: msFloatBits, loc: p)]
        if placeNow(j, ms[0]): g.resolve(ms)
        else:
          for m in ms: pending.add m
      else:
        # A scalar, integer or float: one move into its register.
        let isF = g.isFloatExpr(a)
        var m = ArgMove(dst: NoReg, fdst: NoFReg, f: NoFReg, r: NoReg, nameIdx: nameIdx,
                        word: -1, kind: msLeaf, cur: a)
        if isF:
          # The width is the argument's OWN — `emitFValue` picks a LITERAL's bit
          # pattern from the destination slot, so a `float32` literal materialized
          # as the double pattern has a zero low half. A variadic float reaches
          # here already promoted to double, so its `exprSlot` is `(f 64)`.
          m.fdst = amd.floatArgRegs[pl.fpIndex]
          m.bytes = (if g.exprSlot(a).kind == AFloat: g.exprSlot(a).size else: 8)
          m.freads = freads[j]
        else:
          m.dst = amd.gprAt(pl)
          m.reads = reads[j]
        let leaf = isLeafArg(a)
        if leaf and leafCore(a).kind == Symbol: m.valueSym = leafCore(a).symId
        if placeNow(j, m, computes = not leaf):
          # Computed straight into its register — which its own expression may
          # read (`f(addr p.field)` with `p` in rdi: `lea rdi, [rdi+off]`).
          g.emitMove(m)
        else:
          if not leaf:
            g.evalInto(m, (if isF: g.fpark(m.bytes) else: g.park(j, ScalarSlot)))
          var ms = @[m]
          for r in laterClob[j+1]: g.redirect(ms, r, j, stash = false)
          for m in ms: pending.add m
    # ── phase 2: one parallel move ───────────────────────────────────────────
    g.resolve(pending)
    for s in stashes: g.giveBack s
    if variadicFrom >= 0 and not foreignCall:
      # A SysV variadic callee reads `al` as an upper bound of the vector registers
      # the call passes arguments in. rax carries no argument and the call destroys
      # it, so whatever is bound to it is dead here — the argument registers' case,
      # see `releaseArgDest`.
      var nf = 0
      for pl in plan.args:
        if pl.isFloat and not pl.onStack: inc nf
      g.releaseArgDest(RAX, NoSymId)
      g.ab.tree MovX64: (g.ab.rawReg RAX; g.ab.intLit nf.int64)
    if isSyscall: g.emSyscall()
    elif tgt.extern: g.ab.keyword ExtcallX64     # dynamic import → indirect via the IAT/GOT
    elif doTail:
      g.ab.keyword PopframeX64                   # see the manual path above
      g.ab.keyword TailcallX64
      g.tailCallEmitted = true
    else: g.ab.keyword CallX64
    g.flushArgResidentParams()
    # `releaseArgDest`, one step later and for the RETURN register — and it runs
    # after EVERY call, not only the ones with a result. rax is caller-saved: the
    # call clobbered it, so any name still bound to it is dead here by construction,
    # exactly as `flushArgResidentParams` argues for the argument registers just
    # above (and it emits its own `(kill …)`s at this position, so a kill is legal
    # here). Two things go wrong without it, and only the first needs a result:
    #
    #  * the result ANNOUNCEMENT below, `(mov rax (res ret.0))`, is spelled by
    #    `emReg` under whatever name rax carries — `(mov tmp.2 (res ret.0))`, a
    #    `(u 32)` local receiving the callee's `(i 64)` result, which nifasm rejects;
    #  * a later `div`/`idiv` anywhere in the proc: nifasm tracks the BINDING, not
    #    the value's live range, so a name arkham stopped caring about at its last
    #    use is still bound at the division and "div clobbers RAX, still bound to
    #    variable" is refused. A void call left the binding standing.
    #
    # The one shape that puts a LOCAL on rax is `RetRegOk` (see `analyser`), whose
    # whole claim is that the value dies at this very call: its last use was
    # marshalled into the arguments above, before the `(call)`.
    if not doTail: g.releaseStaleName(RAX)
    if not doTail and hasResult and not resultByRef and resSlot.kind != AMem:
      # The binding-establishing move. `emReg` now emits the raw `(rax)` tag, which
      # is what the announcement wants; a float result is announced into xmm0 the
      # same way (nifasm elides both same-register moves).
      if resultIsFloat:
        g.ab.tree (if resSlot.size == 4: MovssX64 else: MovsdX64):
          g.emFReg FloatRet
          g.ab.tree ResX: g.ab.sym g.lengSym(synth("ret.0"))
      else:
        g.ab.tree MovX64:
          g.emReg RAX
          g.ab.tree ResX: g.ab.sym g.lengSym(synth("ret.0"))
        # A sub-64-bit integer lives in its register EXTENDED to 64 bits
        # (`sameRegRepr`), and arkham's own callees keep that promise. Foreign
        # code does not: neither Win64 nor SysV defines rax's upper bits for a
        # narrow result (`MulDiv(-6, 1, 2)` left 0x00000000FFFFFFFD, so
        # `== -3'i32` was false). Normalize once, here, as `frame` does for
        # the incoming parameters of a proc C calls. An indirect call through a
        # C-convention proctype is the same boundary: a `cdecl` pointer that
        # `dlsym` filled in returned -9996 as 4294957300 (nimony#3304).
        if (tgt.extern or tgt.foreignAbi or tgt.foreignResult) and
            resSlot.kind in {AInt, AUInt, ABool} and
            resSlot.size < 8:
          g.extendTo(RAX, resSlot.size * 8, signed = resSlot.kind == AInt)
  g.rb.unsealAccums(sealedArgs)
  for f in sealedFArgs: g.rb.unsealF f
  if hiddenPtr: g.rb.unsealAccums {amd.intArgRegs[0]}     # the early seal (indirect target)
  if fnTargetName != NoSymId:
    g.ab.tree KillX64: g.ab.sym fnTargetName
    discard g.rb.takeBinding(fnptrReg)
  if stagedFnptr != NoReg: g.giveBack stagedFnptr
  g.freeVal(fnptrLoc)
  for h in heldArgs: g.freeVal(h)
  if not doTail: g.settleCallResult(dest)

when defined(arkhamCallerSaveDbg):
  proc csDbgCall(g: var CodeGen; c: Cursor;
                 saveSet, nested: seq[tuple[reg: Reg, name: SymId]]) =
    ## One `CSCALL` line per emitted call: WHERE the emitter actually saves, in the
    ## same token-position space the analyser measures intervals in. Joined against
    ## the `CSVAR` lines by `scratchpad/csdiff.py`; a call inside a value's interval
    ## with the value in neither `saved` nor `nested` is a save the emitter owed and
    ## did not make. `unbound` is the interesting residue: the allocator thinks the
    ## value is live here, the emitter holds no binding for it.
    var saved, nest, unbound = ""
    var seen = initHashSet[SymId]()
    for it in saveSet: (seen.incl it.name; (if saved.len > 0: saved.add ','); saved.add g.spelling(it.name))
    for it in nested: (seen.incl it.name; (if nest.len > 0: nest.add ','); nest.add g.spelling(it.name))
    for name in g.plan.callerSaveHomes.keys:
      if name notin seen:
        if unbound.len > 0: unbound.add ','
        unbound.add g.spelling(name)
    stderr.write "CSCALL proc=" & gArkhamCurProc & " pos=" &
      $cursorToPosition(g.buf[], c) & " saved=" & saved & " nested=" & nest &
      " unbound=" & unbound & "\n"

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
  g.aggrAddrInto(lv, r, AddrSlot, doBind = false)
  if lv.kind != Symbol: g.freeLvalTemps(lv)

proc takeMemTmp(g: var CodeGen; what: string): Reg =
  let t = g.takeTmp(ScalarSlot)
  if t.kind != InReg: raiseAssert "arkham x64n: no temp for " & what & " in " & g.curProcName
  g.bindTemp(t.r, ScalarSlot)
  result = t.r

proc lowMask(n: int): int64 =
  ## The low `n` bytes set (0 < n < 8).
  (1'i64 shl (8 * n)) - 1

proc emitMemInstr*(g: var CodeGen; c: Cursor; op: IntrinsicOp; dest: var Location) =
  ## A block-memory row (`programs.nim`, "the block-memory rows"): an instruction
  ## like any other, chosen from the operands' TYPE and the byte count N:
  ##
  ## * a scalar with N its width: `D = 0`, `D = S` (any home, the `asgn` path), or
  ##   a compare of the bytes in memory order — `bswap` both, shift the N bytes
  ##   down, compare unsigned;
  ## * a register-resident integer with N below its width: a mask;
  ## * anything else (an aggregate, an array span): straight-line memory moves —
  ##   the aggregate-assignment copy, a run of zero stores, a byte-wise compare.
  ##
  ## Only a count that is not a literal (`memRowIsLoop`) runs a loop: the inline
  ## loop a call to C's `memset`/`memcpy`/`memcmp` gets, inside the caller-save
  ## window `emitCall` opens — which is why the analyser makes that one, and only
  ## that one, a call point. Never diverging, never a tail call.
  let ops = memRowOperands(c)
  let countArg = memRowCountArg(ops, op)
  let present = not cursorIsNil(countArg)
  if present and not isConstCount(countArg):
    g.killAllMirrors()
    let w = g.emCallerSaveOpen()
    g.bridgeStep("a call", bdTwoInRegs)
    var lits = createTokenBuf(4, sharedPool = c.pool, sharedTags = c.tags)
    let argCurs = memRowArgs(c, op, lits)
    let builtin = case op
                  of ZeroMemOp: "memset"
                  of CopyMemOp: "memcpy"
                  else: "memcmp"
    g.emitMemIntrin(argCurs, builtin, locOps = (if op == ZeroMemOp: 1 else: 2))
    if op == CmpMemOp: g.settleResultReg(dest, RAX)
    else: dest = Location(kind: Undef)          # no value: nothing consumes this node
    g.emCallerSaveClose(w, dest)
    return
  let l0 = memRowLoc(ops[0])
  let l1 = if memLocOperands(op) > 1: memRowLoc(ops[1]) else: l0
  let slot = g.exprSlot(l0)
  var n = slot.size
  if present:
    let (ok, v) = g.tryConstFold(countArg)
    assert ok, "arkham x64n: a block-memory row's constant count did not fold"
    n = int(v)
  let scalar = slot.kind in {AInt, AUInt, AFloat} and slot.size in [1, 2, 4, 8]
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
      let m = g.pickStagingSealed("a partial-zero mask", ScalarSlot)
      g.movImm(m, not lowMask(n))
      g.binReg(AndX64, d.r, m)
      g.giveBack m
    else:
      g.bridgeStep("a memory zero", bdTwoInRegs)
      let p = g.pickStagingSealed("a memory-zero address", AddrSlot)
      g.memAddrInto(l0, p)
      let z = g.pickStagingSealed("a memory-zero zero", AddrSlot, avoid = p)
      g.movImm(z, 0)
      g.emZeroBytesThroughPtr(p, z, n)
      g.giveBack z
      g.giveBack p
  of CopyMemOp:
    let d = g.memLvalDest(l0)
    if n == slot.size and (scalar or slot.kind == AMem):
      g.genStore(l1, d)                         # `D = S`, the assignment
    elif scalar and n < slot.size and d.kind == InReg:
      g.bridgeStep("a partial copy", bdTwoInRegs)
      let t = g.pickStagingSealed("a partial-copy value", ScalarSlot)
      var tv = regLoc(t, ScalarSlot)
      g.emitValue(l1, tv)
      if tv.kind == InReg and tv.r != t: g.movReg(t, tv.r)
      let m = g.pickStagingSealed("a partial-copy mask", ScalarSlot, avoid = t)
      g.movImm(m, lowMask(n))
      g.binReg(AndX64, t, m)
      g.movImm(m, not lowMask(n))
      g.binReg(AndX64, d.r, m)
      g.binReg(OrX64, d.r, t)
      g.giveBack m
      g.giveBack t
    else:
      g.genAggrCopyStore(l1, d, n)              # straight-line moves
  else:
    # `cmpMemIns`: memcmp's sign, as `(i 32)` — the row's declared result type.
    let resSlot = slotOf(g.prog, instrTargetOf(g.prog, sub(c).symId).retType)
    let ta = g.takeMemTmp("a memory compare")
    let tb = g.takeMemTmp("a memory compare")
    if n == 0:
      g.movImm(ta, 0)                           # no byte differs
    elif scalar and n <= slot.size:
      for (t, v) in [(ta, l0), (tb, l1)]:
        if slot.isFloat:
          var fv = Location(kind: Undef, typ: slot)
          g.emitFValue(v, fv)
          g.fmovToGpr(t, fv.f, slot.size * 8)
          g.freeVal(fv)
        else:
          var tv = regLoc(t, ScalarSlot, isTemp = true)
          g.emitValue(v, tv)
          if tv.kind == InReg and tv.r != t: g.movReg(t, tv.r)
          elif tv.kind != InReg: g.place(tv, t)
        # memcmp orders the bytes as they lie in memory — least significant
        # first here — so byte-reverse, and shift the N bytes down (which also
        # discards whatever was above them); then compare UNSIGNED.
        g.ab.tree BswapX64: (g.emReg t; g.ab.intLit 64)
        if n < 8: g.binImm(ShrX64, t, int64(64 - 8 * n))
      g.binReg(CmpX64, ta, tb)
      g.ab.tree SetaX64: g.emReg ta             # setcc leaves the flags alone …
      g.ab.tree SetbX64: g.emReg tb
      g.binImm(AndX64, ta, 1)                   # … and writes only the low byte
      g.binImm(AndX64, tb, 1)
      g.binReg(SubX64, ta, tb)                  # -1 / 0 / 1
    else:
      # The first differing byte decides, as an unsigned byte difference.
      g.bridgeStep("a memory compare", bdTwoInRegs)
      let pa = g.pickStagingSealed("a memory-compare address", AddrSlot)
      g.memAddrInto(l0, pa)
      let pb = g.pickStagingSealed("a memory-compare address", AddrSlot, avoid = pa)
      g.memAddrInto(l1, pb)
      let done = g.freshLabel()
      for i in 0 ..< n:
        g.ab.tree MovX64: (g.emReg ta; g.emByteAtImm(pa, i))
        g.ab.tree MovX64: (g.emReg tb; g.emByteAtImm(pb, i))
        g.binReg(SubX64, ta, tb)
        if i < n - 1: g.emJcc(JneX64, done)
      g.giveBack pb
      g.giveBack pa
      g.emLab done
    g.freeVal(regLoc(tb, ScalarSlot, isTemp = true))
    # Retype the temp to the row's result type (zero code — the value is
    # canonical at any width) so whatever consumes it type-checks.
    g.bindTemp(ta, resSlot)
    let res = regLoc(ta, resSlot, isTemp = true)
    case dest.kind
    of Undef, NeedsReg, RegOrImm:
      dest = res
    of InReg:
      g.movReg(dest.r, ta)
      g.freeVal(res)
    else:
      g.storeScalar(dest, res)

proc emitCall*(g: var CodeGen; c: Cursor; dest: var Location; hiddenPtr = false;
               tail = false) =
  ## Caller-save wrapper: every caller-saved local bound right now is stored before
  ## this call's ABI marshalling clobbers its volatile home, and reloaded after the
  ## call returns. Between the two, `plan.callerSaveActive` redirects every read of
  ## those names to the save slot — so an argument whose source is one of them is
  ## marshalled from memory instead of from a register that marshalling itself is
  ## about to overwrite. That is what keeps `design.md`'s partition intact without a
  ## parallel-copy analysis. No caller-saved vars bound ⇒ not one extra instruction.
  ##
  ## A caller that writes an ABI register for THIS call before getting here (the
  ## hidden result pointer in rdi) must open the window itself — see
  ## `emCallerSaveOpen`; this one then finds everything already active and adds
  ## nothing.
  when defined(arkhamCallerSaveDbg):
    if g.plan.callerSaveHomes.len > 0:
      var bound, act: seq[tuple[reg: Reg, name: SymId]] = @[]
      # `active` comes from the redirect table, NOT from the bindings: a window opened
      # early (the hidden-result-pointer sites) has already released the binding, so
      # the value is covered yet invisible to `callerSaveSetAt`.
      for name in g.plan.callerSaveActive.keys: act.add (reg: NoReg, name: name)
      for it in g.callerSaveSetAt():
        if not g.plan.callerSaveActive.hasKey(it.name): bound.add it
      g.csDbgCall(c, bound, act)
  # A DIVERGING call executes only on a path that never rejoins, so at the statement
  # after it every register still holds exactly what it held before — the marshalling
  # simply did not run. `rb` cannot express that: it is linear, and the `(kill nm)`s
  # `releaseArgDest` must emit (nifasm rejects a raw write to a bound register) erase
  # the names for the rest of the proc. Every later read of a still-live local then
  # falls back to a raw `(reg)` that no checker can see — ~96 operands per nifbench
  # build, and the reason `AllRegs`/`DivRegOk` had to be conservative around panics.
  #
  # So snapshot the bindings, and re-establish whatever the call dropped.
  # Every store-forwarding mirror dies at a call, and it dies BEFORE the
  # marshalling: the callee clobbers the volatiles a mirror lives in, and — for a
  # value whose address escaped — could write the slot itself. (Address-taken
  # locals are never mirrored, so only the clobber is load-bearing; clearing the
  # whole map anyway costs a call-free straight-line region nothing and removes
  # the callee-saved case from the argument.)
  g.killAllMirrors()
  g.tailCallEmitted = false               # every early return in `Inner` leaves it clear
  # A TAIL call diverges in exactly the same way, and for the same reason wants the
  # same treatment: control never comes back, so at whatever statement follows in the
  # emission order — the other arm of the `if` this `return f(x)` sat in — every
  # register still holds what it held before, and the names must still be there.
  let diverging = g.isDivergingCall(c) or tail
  var savedBinds: seq[tuple[r: Reg, name: SymId]] = @[]
  if diverging: savedBinds = g.namedBindings()
  let w = g.emCallerSaveOpen()
  g.emitCallInner(c, dest, hiddenPtr, tail)
  if g.tailCallEmitted:
    # The window still OPENED: the marshalling reads a caller-saved local through
    # `plan.callerSaveActive`, which only redirects while the window is open, and
    # the store is what makes that redirect true. It must not CLOSE as code — the
    # reloads would land after the `jmp`, unreachable, addressing slots `(popframe)`
    # has just given back. Only the redirect map is rolled back, and the bindings
    # are re-established by `restoreBindings`, which is naming, not machine code.
    g.plan.callerSaveActive = w.prevActive
    g.restoreBindings(savedBinds)
  else:
    g.emCallerSaveClose(w, dest)
    if diverging: g.restoreBindings(savedBinds)

when declared(FldrqOp):
  # The SSE lowering of the vectorizer's 128-bit rows (`lib/intrinsics`,
  # `shoggoth/vectorizer.nim`). Same rows as the AArch64 back end, but SSE is a
  # TWO-ADDRESS ISA: `addpd D, S` computes `D = D + S`, so where AdvSIMD reads
  # three registers and writes a fourth, every non-destructive op here needs a
  # 128-bit register-register copy first. That copy is what `vecInto` is; the
  # a64 path deliberately has none.
  #
  # A vector local is an ordinary local: the planner homes it in an xmm register
  # or in a stack slot, and every row takes its operands from either. A spilled
  # operand is loaded into the result register where the row lets it be, else
  # into a scratch; no row needs more than two of those beside its result, which
  # is what the never-homed `floatTempRegs` are sized for. The packed SSE
  # instructions could fold a slot only at 16-byte alignment, which one does not
  # have.
  # MODEL: proofs/vector_rows.tla — each row over every placement of its operands.
  const VecOps = {FldrqOp, FstrqOp, VfaddOp, VfsubOp, VfmulOp, VfmlaOp, VdupOp,
                  VaddvOp,
                  FldryOp, FstryOp, VfaddyOp, VfsubyOp, VfmulyOp, VfmlayOp,
                  VdupyOp, VaddvyOp, VzeroupperOp}

  template Vec128Slot(): AsmSlot = AsmSlot(cls: AFloat, size: 16, align: 16)
  template Vec256Slot(): AsmSlot = AsmSlot(cls: AFloat, size: 32, align: 32)

  proc vecHome(g: var CodeGen; a: Cursor): Location =
    ## A vector operand: the vectorizer spells every one as a plain local, whose
    ## home is a SIMD register or a stack slot.
    if a.kind != Symbol:
      lengError a, "a vector operand must be a plain local"
    result = g.plan.locationOfSym(a.symId, cursorToPosition(g.buf[], a))
    if result.kind notin {InFReg, NamedStack}:
      lengError a, "vector operand `" & g.spelling(a.symId) & "` is not a local"

  proc takeVecTmp(g: var CodeGen; dest = NoFReg): HeldFReg =
    ## One scratch register for a vector row, never the row's own `dest`. Bound, and
    ## given back with `dropVecTmp`.
    let f = g.pickFTempReg()
    if f == NoFReg: result = g.holdFScratch(avoid = dest)
    else:
      g.pickedFRegs.incl f
      result = HeldFReg(f: f, saved: NoSymId, wasBound: false)
    if not g.rb.isBoundFTmp(result.f): g.bindFTmp result.f

  proc dropVecTmp(g: var CodeGen; h: HeldFReg) =
    if h.f != NoFReg: g.dropFScratch h

  proc vecInto(g: var CodeGen; dst: FReg; a: Location; bits: int) =
    ## `dst ← a`, wherever `a` is; nothing when it is `dst` already.
    if a.kind == InFReg: g.fmovF(dst, a.f, bits)
    else: g.emFloatScalarLoad(dst, a.name, bits)

  proc vecReg(g: var CodeGen; a: Location; bits: int; tmp: var HeldFReg;
              dest = NoFReg): FReg =
    ## A register holding `a`: its home, or the scratch `tmp` it is loaded into.
    tmp = NoHeldF
    if a.kind == InFReg: return a.f
    tmp = g.takeVecTmp(dest)
    g.vecInto(tmp.f, a, bits)
    result = tmp.f

  proc vecLaneBits(g: var CodeGen; a: Cursor): int =
    ## The trailing lane-width knob: an int LITERAL, read here and folded into the
    ## chosen opcode — never evaluated into a register.
    if a.kind != IntLit or int(intVal(a)) notin [32, 64]:
      lengError a, "a vector op's lane-bits operand must be the literal 32 or 64"
    result = int(intVal(a))

  proc vecByteOff(g: var CodeGen; a: Cursor): int =
    ## A vector load/store's byte-offset operand: an int literal, multiple of 16.
    if a.kind != IntLit or (int(intVal(a)) and 15) != 0 or intVal(a) < 0:
      lengError a, "a vector load/store offset must be a non-negative literal multiple of 16"
    result = int(intVal(a))

  proc vecShuf(g: var CodeGen; d: FReg; imm: int) =
    g.ab.tree ShufpsX64:
      g.emFReg d
      g.emFReg d
      g.ab.intLit imm

  proc vecAddrReg(g: var CodeGen; p: Cursor; pd: var Location): Reg =
    ## The base register of a vector load/store. The vectorizer's pointer
    ## operand is a local walked through the loop; when it lives in a register
    ## that register IS the address, so address through it directly instead
    ## of copying it into a scratch first (`pd` then stays unclaimed).
    if p.kind == Symbol:
      let home = g.plan.locationOfSym(p.symId, cursorToPosition(g.buf[], p))
      if home.kind == InReg: return home.r
    pd = g.takeInstrReg(g.exprSlot(p))
    g.emitValue(p, pd)
    result = pd.r

  proc vecOp(g: var CodeGen; tag: X64Inst; d, s: FReg) =
    g.ab.tree tag:
      g.emFReg d
      g.emFReg s

  proc vecHsum128(g: var CodeGen; dest, src: FReg; bits: int) =
    ## Horizontal add of the 128-bit value in `src` into the scalar `dest`, which
    ## may be the same register.
    ## f64: [v.hi, v.hi] + v, in the low lane.
    ## f32: the same fold gives [a+c b+d ..], and lane 1 is added to lane 0.
    # `shufps X, X, 0xEE` selects 32-bit lanes 2,3,2,3 — i.e. it duplicates
    # the HIGH 8 bytes down into the low half, which is `punpckhqdq X, X`
    # bit for bit. Spelled with `shufps` so the lowering needs one packed
    # shuffle mnemonic rather than two; `punpckhqdq` would buy nothing.
    let add = if bits == 32: AddpsX64 else: AddsdX64
    var tmp = NoHeldF
    if dest != src:
      g.fmovF(dest, src, 128)
      g.vecShuf(dest, 0xEE)
      g.vecOp(add, dest, src)
    else:
      tmp = g.takeVecTmp(dest)
      g.fmovF(tmp.f, dest, 128)
      g.vecShuf(tmp.f, 0xEE)
      g.vecOp(add, dest, tmp.f)
    if bits == 32:
      if tmp.f == NoFReg: tmp = g.takeVecTmp(dest)
      g.fmovF(tmp.f, dest, 128)
      g.vecShuf(tmp.f, 0x55)                       # lane 1 -> lane 0
      g.vecOp(AddssX64, dest, tmp.f)
    g.dropVecTmp tmp

  proc vecStore(g: var CodeGen; argCurs: seq[Cursor]; bits: int) =
    ## `(instr fstrq p off v)` — statement position, no result.
    let off = g.vecByteOff(argCurs[1])
    var t = NoHeldF
    let vf = g.vecReg(g.vecHome(argCurs[2]), bits, t)
    var pd = dontCare
    let base = g.vecAddrReg(argCurs[0], pd)
    g.ab.tree fmovInst(bits):
      g.ab.tree MemX:
        g.emReg base
        if off != 0: g.ab.intLit off
      g.emFReg vf
    g.freeVal(pd)
    g.dropVecTmp t

  proc vecLoad(g: var CodeGen; argCurs: seq[Cursor]; dest: FReg; bits: int) =
    let off = g.vecByteOff(argCurs[1])
    var pd = dontCare
    let base = g.vecAddrReg(argCurs[0], pd)
    g.ab.tree fmovInst(bits):
      g.emFReg dest
      g.ab.tree MemX:
        g.emReg base
        if off != 0: g.ab.intLit off
    g.freeVal(pd)

  proc vecDupSource(g: var CodeGen; arg: Cursor; dest: Location; bits: int): FReg =
    ## The scalar a broadcast replicates: a register-homed local where it is,
    ## anything else computed into `dest`.
    if arg.kind == Symbol:
      let home = g.plan.locationOfSym(arg.symId, cursorToPosition(g.buf[], arg))
      if home.kind == InFReg: return home.f
    var v = fregLoc(dest.f, AsmSlot(cls: AFloat, size: bits div 8, align: bits div 8),
                    isTemp = dest.isTemp)
    g.emitFValue(arg, v)
    result = v.f

  proc vecAccum(g: var CodeGen; c, a: Cursor; dest: Location): Location =
    ## The accumulator of a multiply-add, which works in place: `dest` is its home,
    ## or a temp when the home is a slot the caller stores the result to.
    result = g.vecHome(a)
    let inPlace = if result.kind == InFReg: result.f == dest.f else: dest.isTemp
    if not inPlace:
      lengError c, "a vector multiply-add accumulates in place: spell it `acc = vfmla(acc, a, b, bits)`"

  proc vecResultSlot(g: var CodeGen; op: IntrinsicOp; argCurs: seq[Cursor]): AsmSlot =
    ## The slot of a row's result; size 0 for a row without one.
    let bytes =
      case op
      of FstrqOp, FstryOp, VzeroupperOp: 0
      of VaddvOp, VaddvyOp: g.vecLaneBits(argCurs[1]) div 8
      of FldryOp, VfaddyOp, VfsubyOp, VfmulyOp, VfmlayOp, VdupyOp: 32
      else: 16
    result = AsmSlot(cls: AFloat, size: bytes, align: bytes)

  proc emitVecInstr(g: var CodeGen; c: Cursor; op: IntrinsicOp;
                    argCurs: seq[Cursor]; dest: var Location) =
    let resSlot = g.vecResultSlot(op, argCurs)
    if resSlot.size > 0:
      if dest.kind != InFReg:
        dest = g.takeFTmp(resSlot)
        if dest.kind == NamedStack:
          g.produceIntoFMem(c, dest); return
      if dest.isTemp and not g.rb.isBoundFTmp(dest.f): g.bindFTmp(dest.f)
    case op
    of FstrqOp: g.vecStore(argCurs, 128)
    of FldrqOp: g.vecLoad(argCurs, dest.f, 128)
    of VdupOp:
      # Scalar into lane 0, then splat. `punpcklqdq X, X` = [X.lo, X.lo] for
      # doubles; `shufps X, X, 0` picks lane 0 four times for singles.
      let bits = g.vecLaneBits(argCurs[1])
      let srcF = g.vecDupSource(argCurs[0], dest, bits)
      g.fmovF(dest.f, srcF, bits)
      if bits == 64: g.vecOp(PunpcklqdqX64, dest.f, dest.f)
      else: g.vecShuf(dest.f, 0)
    of VaddvOp:
      # Horizontal add — the reduction epilogue. The result is an ORDINARY scalar
      # float, so it composes with the surrounding scalar expression tree.
      let src = g.vecHome(argCurs[0])
      if src.kind == NamedStack: g.vecInto(dest.f, src, 128)
      g.vecHsum128(dest.f, (if src.kind == InFReg: src.f else: dest.f),
                   g.vecLaneBits(argCurs[1]))
    of VfmlaOp:
      # acc += a*b. SSE has no FMA (that is AVX2/FMA3), so this is a multiply
      # into a scratch followed by an add — TWO roundings where AArch64's `fmla`
      # has one. The vectorizer already documents that its lane split reorders a
      # float sum; this is a second, smaller deviation on this target only.
      let bits = g.vecLaneBits(argCurs[3])
      let acc = g.vecAccum(c, argCurs[0], dest)
      let prod = g.takeVecTmp(dest.f)
      g.vecInto(prod.f, g.vecHome(argCurs[1]), 128)
      var t = NoHeldF
      let bF = g.vecReg(g.vecHome(argCurs[2]), 128, t, dest.f)
      g.vecOp((if bits == 32: MulpsX64 else: MulpdX64), prod.f, bF)
      g.dropVecTmp t
      g.vecInto(dest.f, acc, 128)
      g.vecOp((if bits == 32: AddpsX64 else: AddpdX64), dest.f, prod.f)
      g.dropVecTmp prod
    of VfaddOp, VfsubOp, VfmulOp:
      let bits = g.vecLaneBits(argCurs[2])
      let a = g.vecHome(argCurs[0])
      let b = g.vecHome(argCurs[1])
      let tag = case op
                of VfaddOp: (if bits == 32: AddpsX64 else: AddpdX64)
                of VfsubOp: (if bits == 32: SubpsX64 else: SubpdX64)
                else: (if bits == 32: MulpsX64 else: MulpdX64)
      let destIsA = a.kind == InFReg and a.f == dest.f
      let destIsB = b.kind == InFReg and b.f == dest.f
      var t = NoHeldF
      if not destIsB or destIsA:
        g.vecInto(dest.f, a, 128)
        g.vecOp(tag, dest.f, g.vecReg(b, 128, t, dest.f))
      elif op != VfsubOp:
        # Commutative, so a destination that already holds B stays put:
        # `D = D op A` is the same value.
        g.vecOp(tag, dest.f, g.vecReg(a, 128, t, dest.f))
      else:
        # `subp[sd]` is not commutative, so a destination already holding B
        # cannot absorb the operation: compute `A - B` in a scratch and move
        # it over.
        t = g.takeVecTmp(dest.f)
        g.vecInto(t.f, a, 128)
        g.vecOp(tag, t.f, dest.f)
        g.fmovF(dest.f, t.f, 128)
      g.dropVecTmp t
    # ── 256-bit rows: AVX2 + FMA3. VEX is three-address — no copies anywhere,
    # and `vfmlay` is a real fused multiply-add. Register operands are spelled
    # by their xmm names; the instruction tag carries the 256-bit width.
    of FstryOp: g.vecStore(argCurs, 256)
    of FldryOp: g.vecLoad(argCurs, dest.f, 256)
    of VfaddyOp, VfsubyOp, VfmulyOp:
      let bits = g.vecLaneBits(argCurs[2])
      let a = g.vecHome(argCurs[0])
      let b = g.vecHome(argCurs[1])
      let tag = case op
                of VfaddyOp: (if bits == 32: VaddpsX64 else: VaddpdX64)
                of VfsubyOp: (if bits == 32: VsubpsX64 else: VsubpdX64)
                else: (if bits == 32: VmulpsX64 else: VmulpdX64)
      var ta, tb = NoHeldF
      var aF = dest.f
      if a.kind == NamedStack and not (b.kind == InFReg and b.f == dest.f):
        g.vecInto(dest.f, a, 256)                 # the result register is still free
      else:
        aF = g.vecReg(a, 256, ta, dest.f)
      let bF = g.vecReg(b, 256, tb, dest.f)
      g.ab.tree tag:
        g.emFReg dest.f
        g.emFReg aF
        g.emFReg bF
      g.dropVecTmp tb
      g.dropVecTmp ta
    of VfmlayOp:
      let bits = g.vecLaneBits(argCurs[3])
      let acc = g.vecAccum(c, argCurs[0], dest)
      var ta, tb = NoHeldF
      g.vecInto(dest.f, acc, 256)
      let aF = g.vecReg(g.vecHome(argCurs[1]), 256, ta, dest.f)
      let bF = g.vecReg(g.vecHome(argCurs[2]), 256, tb, dest.f)
      g.ab.tree (if bits == 32: Vfmadd231psX64 else: Vfmadd231pdX64):
        g.emFReg dest.f
        g.emFReg aF
        g.emFReg bF
      g.dropVecTmp tb
      g.dropVecTmp ta
    of VdupyOp:
      let bits = g.vecLaneBits(argCurs[1])
      let srcF = g.vecDupSource(argCurs[0], dest, bits)
      g.vecOp((if bits == 32: VbroadcastssX64 else: VbroadcastsdX64), dest.f, srcF)
    of VaddvyOp:
      # Fold the upper 128 bits onto the lower (`vextractf128` + `addp*`), then
      # the 128-bit horizontal add. The `addp*` is the legacy encoding on
      # purpose: it reads only the low half of the source, which is exactly
      # the half wanted. The upper half is extracted into the result register,
      # unless that is where the source is.
      let bits = g.vecLaneBits(argCurs[1])
      let src = g.vecHome(argCurs[0])
      if src.kind == NamedStack: g.vecInto(dest.f, src, 256)
      let srcF = if src.kind == InFReg: src.f else: dest.f
      var t = NoHeldF
      if srcF == dest.f: t = g.takeVecTmp(dest.f)
      let hi = if t.f != NoFReg: t.f else: dest.f
      g.ab.tree Vextractf128X64:
        g.emFReg hi
        g.emFReg srcF
        g.ab.intLit 1
      g.vecOp((if bits == 32: AddpsX64 else: AddpdX64), dest.f,
              (if t.f != NoFReg: t.f else: srcF))
      g.dropVecTmp t
      g.vecHsum128(dest.f, dest.f, bits)
    of VzeroupperOp:
      g.ab.tree VzeroupperX64:
        discard
    else:
      lengError c, "not a vector row"

proc emitFloatInstr(g: var CodeGen; c: Cursor; op: IntrinsicOp; dest: var Location) =
  ## A float-valued `(instr SYM x)`: an XMM-to-XMM row (`isFloatUnary`). No call
  ## point, no fixed register, no flags — the operand is produced straight into
  ## the result register and the instruction runs in place (`sqrtsd d, d`,
  ## `roundsd d, d, 9`), exactly like the precision convert.
  var arg = c
  inc arg                                                # past the tag
  skip arg                                               # past the callee
  if dest.kind != InFReg:
    dest = g.takeFTmp(if dest.typ.kind == AFloat: dest.typ else: g.exprSlot(c))
    if dest.kind == NamedStack:
      g.produceIntoFMem(c, dest); return
  let bits = g.floatBits(c)
  var iv = dest
  g.emitFValue(arg, iv)                                  # operand → dest
  if dest.isTemp and not g.rb.isBoundFTmp(dest.f): g.bindFTmp(dest.f)
  if op == SqrtOp:
    g.fbin(SqrtssX64, SqrtsdX64, dest.f, dest.f, bits)
  else:
    # SSE4.1 rounding-control immediates, with bit 3 set: the inexact exception
    # is suppressed, as C's floor/ceil/trunc specify. (`Round` has no x64 row.)
    let mode = case op
      of FloorOp: 9
      of CeilOp: 10
      of TruncOp: 11
      else: raiseAssert "no x86-64 row: " & IntrinsicNames[op]  # `targets` gates it
    g.ab.tree(if bits == 32: RoundssX64 else: RoundsdX64):
      g.emFReg dest.f
      g.emFReg dest.f
      g.ab.intLit mode

proc emitInstr*(g: var CodeGen; c: Cursor; dest: var Location) =
  ## FUSED `(instr SYM X*)`: allocInstr's operand/result placement decided
  ## inline; each evaluated operand's resolved Location is written to the
  ## `plan.locs` memo so the shared transliteration bodies (`emitAtomicInstr`,
  ## `emitInoutInstr`, `instrOperandReg`) read them unchanged.
  ##
  ## An intrinsic row may write memory (the atomics), claim fixed registers of its
  ## own (`atomicRegClaims`) and run a retry loop — none of which the mirror map
  ## models. It clears, like a call.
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
  if X64 notin row.targets:
    lengError c, "`" & IntrinsicNames[tgt.op] & "` has no x86-64 lowering — " &
              "guard the call with a `when`"
  when declared(VecOps):
    if tgt.op in VecOps:
      g.emitVecInstr(c, tgt.op, argCurs, dest)
      return
  if tgt.op.isFloatUnary:
    g.emitFloatInstr(c, tgt.op, dest)
    return
  if tgt.op.isMemOp:
    g.emitMemInstr(c, tgt.op, dest)
    return
  if efFixedRegs in row.effects:
    lengError c, "`" & IntrinsicNames[tgt.op] & "` reads or writes registers no " &
              "operand names, so it is only legal inside an `{.assembler.}` " &
              "proc, whose `{.register.}` locals say where they are",
              lengInfo(c)
  if row.isFlagRead or row.isFlagWrite or row.isAssemblerOnly:
    lengError c, "`" & IntrinsicNames[tgt.op] & "` is a flag instruction; flags " &
              "are only legal inside an `{.assembler.}` proc, where no " &
              "instruction may be inserted between one and its use",
              lengInfo(c)
  if row.inoutOperand >= 0:
    # Two-address row: the destination operand IS its home; sources are
    # immediates (per the row) or registers.
    var ops: seq[Location] = @[]
    var i = 0
    for a in argCurs:
      if i != row.inoutOperand:
        var d = regOrImm(ScalarSlot)
        g.emitValue(a, d)
        g.plan.planAtEmitTime(cursorToPosition(g.buf[], a), d)
        ops.add d
      inc i
    g.emitInoutInstr(c, tgt.op, argCurs)
    for d in ops:
      if d.kind == InReg: g.giveBack d.r
    dest = Location(kind: Undef)                # no value: nothing consumes this node
    return
  if row.isNullaryVoid:
    # Nothing to place, nothing to bind, nothing to give back. Taken before the
    # seal/pick machinery below for the same reason `isMachineQuery` is: that
    # machinery is written around `argCurs[0]` existing, and here there is no
    # operand at all. `dest` stays `Undef` — the node yields no value, so nothing
    # downstream consumes it.
    g.emitNullaryIntrinsicX64(tgt.op)
    dest = Location(kind: Undef)
    return
  if tgt.op.isMachineQuery:
    # No operands to place and no flags to preserve: the whole node is "put this
    # machine fact in a register". Taken before the seal/pick machinery below
    # because that machinery is written around `argCurs[0]` existing.
    case dest.kind
    of NeedsReg, RegOrImm: dest = g.takeInstrReg(dest.typ)
    of Undef: dest = g.takeInstrReg(ScalarSlot)
    else: discard
    if dest.kind != InReg:
      raiseAssert "arkham x64n: intrinsic result is not in a register"
    if dest.isTemp and not g.rb.isBoundTemp(dest.r): g.bindTemp(dest.r, dest.typ)
    g.emitIntrinsicOps(tgt.op, tgt.argBits, dest.r, dest.r, 0)
    return
  # Seal what the LOWERING claims, before anything is picked. `takeInstrReg`'s
  # staging fallback draws from `StagingCandidates`, and RAX sits second there — so
  # starve the pools and a compare-exchange's `desired` lands in RAX, the
  # `mov rax, *expected` emitted between them destroys it, and the CAS compares the
  # cell against ITSELF: it reports success and stores the old value back. RDX
  # (idiv) and RCX (shift count) are fixed roles in `MachineDesc`; RAX's atomic role
  # has no such home, so it is stated here. A non-atomic row claims only the R11
  # bridge, as before.
  let claims = if tgt.op.isAtomic: atomicRegClaims(tgt.op) else: {R11}
  let sealedClaims = claims - g.plan.sealed
  g.plan.seal sealedClaims
  # Resolve the result and seal it too, so an operand pick cannot land on it.
  var res = Location(kind: Undef)
  if not row.isVoidResult:
    case dest.kind
    of NeedsReg, RegOrImm: dest = g.takeInstrReg(dest.typ)
    of Undef: dest = g.takeInstrReg(ScalarSlot)
    else: discard
    res = dest
  let sealedHere = res.kind == InReg and not res.isTemp and not g.plan.isSealed(res.r)
  if sealedHere: g.plan.seal {res.r}
  # What the row's own lowering writes, and which an operand may therefore not be
  # read out of. The seals above already keep the PICKS off these; this set is for
  # `instrOperandInPlace`, which does not pick at all.
  var written = claims
  if res.kind == InReg: written.incl res.r
  var ops: seq[Location] = @[]
  let inPlace = inPlaceIntrinsicX64(tgt.op)
  block:
    var i = 0
    for a in argCurs:
      if i >= row.evaluatedOperands: break      # trailing memory-order knobs: never evaluated
      var d: Location
      if i == 0 and inPlace and res.kind == InReg:
        # Operand 0 of an in-place row is `emitBin`'s lhs: the ACCUMULATOR. A
        # leaf is not materialized — it stays a location, and the one `place`
        # below seeds the result from it, which is nothing at all when the leaf
        # already lives there (`x = bswap(x)`). A computed operand accumulates
        # straight into the result: the only other operand an in-place row has
        # is `rol`/`ror`'s immediate count, which cannot read it.
        d = if g.isFoldableLeaf(a) or isImmLeaf(a): dontCare else: res
      else:
        d =
          if (row.tie >= 0 and i != row.tie) or atomicValueMayBeImm(tgt.op, i):
            regOrImm(g.exprSlot(a))
          else:
            g.instrOperandInPlace(a, written)
        if d.kind == Undef:
          d = g.takeInstrReg(g.exprSlot(a))
      g.emitValue(a, d)
      g.plan.planAtEmitTime(cursorToPosition(g.buf[], a), d)
      ops.add d
      inc i
  if sealedHere: g.plan.unseal {res.r}
  g.plan.unseal sealedClaims
  if tgt.op.isAtomic:
    g.emitAtomicInstr(c, tgt.op, argCurs, res)
    for d in ops:
      if d.kind == InReg and d.isTemp and not (res.kind == InReg and d.r == res.r):
        g.giveBack d.r
    return
  if tgt.op.isVolatile:
    # ONE access, at exactly the pointee's width. `emMemAt` is the same typed
    # deref the atomics use, and for the same reason: an untyped `(mem p)` is a
    # 64-bit access, so a sub-word device register would be read or written eight
    # bytes wide.
    #
    # The POINTER decides the width, not the value or the result — those agree
    # whenever the source came through `volatileStore[T](dest: ptr T; val: T)`,
    # and where they do not the pointer is still the operand that cannot be wrong
    # about the cell it addresses.
    var ptrTyp = g.prog.resolveType(g.getType(argCurs[0]))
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
    if tgt.op == VolatileLoadOp:
      # This branch returns before the general tail below, so it owes the tail's
      # result binding itself: a stack-homed destination makes `res` a fresh
      # `takeInstrReg` temp (R10), and that pick does not bind (#288).
      if res.isTemp and not g.rb.isBoundTemp(res.r): g.bindTemp(res.r, res.typ)
      g.ab.tree MovX64: (g.emReg res.r; g.emMemAt(ops[0].r, cellTyp))
    else:
      g.ab.tree MovX64: (g.emMemAt(ops[0].r, cellTyp); g.emReg ops[1].r)
    for d in ops:
      if d.kind == InReg and d.isTemp and not (res.kind == InReg and d.r == res.r):
        g.giveBack d.r
    dest = res
    return
  if tgt.op.isSysOperandRow:
    # `lgdt(addr gdtr)`, `wrcr3(root)`, `ltr(sel)`: the operand is in a register
    # (`instrOperandInPlace` or a fresh pick, as for any row), and the lowering is
    # the one instruction over it. No result, so nothing to bind.
    if ops.len != 1 or ops[0].kind != InReg:
      raiseAssert "arkham x64n: `" & IntrinsicNames[tgt.op] &
                  "` operand is not in a register"
    g.emitSysOperandX64(tgt.op, ops[0].r)
    if ops[0].isTemp: g.giveBack ops[0].r
    dest = Location(kind: Undef)
    return
  if res.kind != InReg:
    raiseAssert "arkham x64n: intrinsic result is not in a register"
  # The transliteration (the old emitInstr tail, over the fresh decisions).
  let a0 = if argCurs.len > 0: g.plan.planned(cursorToPosition(g.buf[], argCurs[0]))
           else: default(Location)
  let aliasesA0 = a0.kind == InReg and a0.r == res.r
  if res.isTemp and not aliasesA0 and not g.rb.isBoundTemp(res.r):
    g.bindTemp(res.r, res.typ)
  if inPlace and not aliasesA0:
    if a0.kind == InReg: g.movReg(res.r, a0.r)
    else: g.place(a0, res.r)
  let src0 = if inPlace: res.r else: g.instrOperandReg(argCurs[0])
  var rotCount = 0'i64
  if tgt.op in {RolOp, RorOp}:
    let cnt = g.plan.planned(cursorToPosition(g.buf[], argCurs[1]))
    if cnt.kind != Imm:
      raiseAssert "arkham x64n: `" & IntrinsicNames[tgt.op] &
                  "` needs a compile-time rotate count"
    rotCount = cnt.ival
  g.emitIntrinsicOps(tgt.op, tgt.argBits, res.r, src0, rotCount)
  for d in ops:
    # `isTemp`: an operand read in place (`instrOperandInPlace`) is a LOCAL'S HOME —
    # `giveBack` would kill a binding and break a seal this row never made.
    if d.kind == InReg and d.isTemp and d.r != res.r: g.giveBack d.r
  dest = res
proc floatConst*(g: var CodeGen; pattern: int64; bits: int): SymId =
  ## The pooled `(rodata …)` blob holding a float constant's bits.
  let key = (bits, pattern)
  result = g.floatPool.getOrDefault(key, SymId(0))
  if result == SymId(0):
    result = g.lengSym(synth("fc") & $g.floatPool.len & ".0." & g.prog.thisModuleSuffix)
    var bytes = newString(bits div 8)
    for i in 0 ..< bits div 8:
      bytes[i] = char((cast[uint64](pattern) shr (8*i)) and 0xFF)
    g.rodata.add (result, bytes)
    g.floatPool[key] = result

proc emitFValue*(g: var CodeGen; c: Cursor; dest: var Location) =
  ## FUSED SIMD value: resolve `dest` (an xmm constraint / fixed register /
  ## `eftmp` slot) against `c` and materialize the float value there.
  if dest.kind == NamedStack and dest.spillTemp:
    g.produceIntoFMem(c, dest); return
  let f64 = AsmSlot(cls: AFloat, size: 8, align: 8)
  case c.kind
  of FloatLit:
    if dest.kind != InFReg:
      dest = g.takeFTmp(if dest.typ.kind == AFloat: dest.typ else: f64)
      if dest.kind == NamedStack:
        g.produceIntoFMem(c, dest); return
    let bits = if dest.typ.size == 4: 32 else: 64
    if dest.isTemp and not g.rb.isBoundFTmp(dest.f): g.bindFTmp(dest.f)
    # One RIP-relative load from the module's constant pool — what gcc emits —
    # instead of `mov gpr, imm64` + `movq xmm, gpr`: one instruction, no GPR.
    let pattern = if bits == 32: int64(cast[uint32](float32(floatVal(c))))
                  else: cast[int64](floatVal(c))
    let cst = g.floatConst(pattern, bits)
    g.ab.tree (if bits == 32: MovssX64 else: MovsdX64):
      g.emFReg dest.f
      g.ab.sym cst
  of Symbol:
    # Store forwarding matters most here: SysV has no callee-saved xmm, so EVERY
    # float local is stack-homed and every read of one is a reload unless the
    # register that stored it still has it (`forwardFOf` turns the `NamedStack`
    # home into that `InFReg` — the arm below it then never runs).
    let fSymHome = g.plan.locationOfSym(c.symId, cursorToPosition(g.buf[], c))
    let home = (if dest.kind != InFReg: g.takeFForwarded(fSymHome)
                else: g.forwardFOf(fSymHome))
    case home.kind
    of InFReg:
      if dest.kind != InFReg:
        dest = home                                      # use the home in place
      elif home.f != dest.f:
        let bits = fmovBits(dest.typ)
        if dest.isTemp and not g.rb.isBoundFTmp(dest.f): g.bindFTmp(dest.f)
        g.fmovF(dest.f, home.f, bits)
      elif dest.isTemp and g.rb.isFMirror(dest.f):
        # the accumulator IS the mirroring register: take it over (see the GPR
        # twin in `emitValue`), because the consumer may write it in place
        g.bindFTmp(dest.f)
    of NamedStack:                                       # spilled float local
      if dest.kind != InFReg:
        dest = g.takeFTmp(home.typ)
        if dest.kind == NamedStack:
          g.produceIntoFMem(c, dest); return
      let bits = fmovBits(dest.typ)
      if dest.isTemp and not g.rb.isBoundFTmp(dest.f): g.bindFTmp(dest.f)
      g.emFloatScalarLoad(dest.f, home.name, bits)
    else:                                                # a float global / tvar read
      if dest.kind != InFReg:
        dest = g.takeFTmp(g.exprSlot(c))
        if dest.kind == NamedStack:
          g.produceIntoFMem(c, dest); return
      let bits = fmovBits(dest.typ)
      if dest.isTemp and not g.rb.isBoundFTmp(dest.f): g.bindFTmp(dest.f)
      var cc = c
      let loc = g.asLoc(cc)
      g.floatMemMov(loc, dest.f, bits, load = true)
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
          skip cc                                        # result float type
          inner = cc; skip cc
          while cc.hasMore: skip cc
      var iv = dest
      g.emitFValue(inner, iv)                            # operand → dest
      if dest.isTemp and not g.rb.isBoundFTmp(dest.f): g.bindFTmp(dest.f)
      # Negation is a sign-bit flip, not `0.0 - x`: under IEEE 754
      # `+0.0 - +0.0 == +0.0`, so the subtraction loses `-(+0.0) == -0.0`.
      let gpr = g.pickStagingSealed("a float neg sign flip",
                                    AsmSlot(cls: AInt, size: 8, align: 8))
      g.fmovToGpr(gpr, dest.f, bits)                     # gpr = bits of operand
      g.ab.tree BtcX64: (g.emReg gpr; g.ab.intLit(bits - 1))
      g.fmovFromGpr(dest.f, gpr, bits)                   # dest = sign-flipped
      g.giveBack gpr
    of InfC, NeginfC, NanC:
      if dest.kind != InFReg:
        dest = g.takeFTmp(if dest.typ.kind == AFloat: dest.typ else: f64)
        if dest.kind == NamedStack:
          g.produceIntoFMem(c, dest); return
      let bits = if dest.typ.size == 4: 32 else: 64
      if dest.isTemp and not g.rb.isBoundFTmp(dest.f): g.bindFTmp(dest.f)
      let gpr = g.pickStagingSealed("a float special-value bit pattern",
                                    AsmSlot(cls: AInt, size: 8, align: 8))
      g.movImm(gpr, specialFloatBits(c.exprKind, bits))
      g.fmovFromGpr(dest.f, gpr, bits)
      g.giveBack gpr
    of ConvC, CastC: g.emitCast(c, dest)                 # conversion TO float
    of CallC: g.emitCall(c, dest)                        # float-result call → xmm0
    of DerefC, DotC, AtC, PatC:
      # float lvalue load → movss/movsd res, [addr]
      if dest.kind != InFReg:
        dest = g.takeFTmp(if dest.typ.kind == AFloat: dest.typ else: g.exprSlot(c))
        if dest.kind == NamedStack:
          g.produceIntoFMem(c, dest); return
      let bits = fmovBits(dest.typ)
      g.emitLvalue(c)                                    # pick embedded base/index
      g.prematLval(c, foldDisp = true)
      if dest.isTemp and not g.rb.isBoundFTmp(dest.f): g.bindFTmp(dest.f)
      g.ab.tree fmovInst(bits):
        g.emFReg dest.f
        g.emMemLval(c)
      g.unbindLvalTemps(c)
      g.freeLvalTemps(c)
    of InstrC: g.emitInstr(c, dest)              # a vector row / float intrinsic
    of SufC, ParC:
      var inner: Cursor
      block:
        var cc = c
        cc.into:
          inner = cc; skip cc
          while cc.hasMore: skip cc
      g.emitFValue(inner, dest)
    else: raiseAssert "arkham x64n: emitFValue(fused) expr " & $c.exprKind
  else: raiseAssert "arkham x64n: emitFValue(fused) kind " & $c.kind
