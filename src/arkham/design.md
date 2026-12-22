# Arkham register strategy

Ordinary expression evaluation can be done with a total of one or two *working*
registers (ignoring the ABI call constraints) if it is allowed to use the
stack. We exploit this: the few registers expression evaluation needs are kept
out of the way, and *all* the remaining registers are mapped to local variables
in a pre-pass. When we run out of registers for a local, we steal from an
existing mapping (demote the coldest local to a stack slot).

## Why one or two registers suffice

A left-leaning chain already collapses to a single accumulator:

```
a = b + c * d * e + f
--->
mov  r1, c
mul  r1, d
mul  r1, e
add  r1, f
add  r1, b
mov  a, r1
```

The interesting case is an operator whose **both** operands are themselves
computed, e.g.

```
a = (b + c) * (d + e)
```

The two sub-sums cannot share one accumulator — while we compute `d + e` we must
keep `b + c` somewhere. With a *second* register that somewhere is a register;
with only *one* it is the stack:

```
mov  r1, b
add  r1, c        ; r1 = b + c
mov  [t], r1      ; spill the left partial to a stack slot
mov  r1, d
add  r1, e        ; r1 = d + e
mul  r1, [t]      ; r1 = (d + e) * (b + c)
mov  a, r1
```

`[t]` is a synthetic stack temporary. Nesting only ever deepens the spill chain;
it never needs a third register, because every partial that is not the live
accumulator goes to the stack. So the working-register budget is a small
constant, independent of the expression's size — which is exactly what frees the
rest of the register file for locals.

A right-nested chain (`b + (c + (d + …))`) would naively need one register per
level; arkham's value core applies a **Sethi–Ullman swap** in `emitBin`
(evaluate the computed operand first, straight into the accumulator, then fold
the leaf operand), collapsing it back to O(1) live registers. `emitBin` follows
vmgen's order in general — operands become locations first, the result register
is chosen once both exist — so a leaf is never materialized early and no
half-built value sits unprotected in a home register across a sibling.

## What the codegen actually does

The pre-pass (`allocateProc`) assigns every value position a `Location` and
every local a home; the pure-emit core (`genProc`/`emitProcBody`) then walks
the tree and emits bytes with no further allocation. Each backend partitions its
register file into the same four roles:

| role                     | AArch64 (AAPCS64)          | x86-64 (System V)        |
|--------------------------|----------------------------|--------------------------|
| arg / return             | x0–x7 (return x0)          | rdi, rsi, rdx, rcx, r8, r9 (return rax) |
| working temps (the pool) | x9–x13                     | r10                      |
| **staging bridge**       | x14, x15 (float v31)       | r11 (float xmm15)        |
| locals across a call     | x19–x28 (callee-saved)     | rbx, r12–r15 (callee-saved) |

The **accumulator** of an expression is a register drawn from the working pool.
When the pool is exhausted, the allocator *produces the value into memory*: it
synthesizes an `etmp` stack slot (`(var :etmpN (s) T)`) and the emitter writes
the value there through a **staging bridge** register — the `[t]` of the example
above. The bridge is reserved permanently *out of the pool* precisely so this is
always emittable: a `mem ← mem` move, the reload of a spilled operand into an
ALU that has no memory form (AArch64's three-operand `mul`/`add`), and a global
or stack address all need a scratch register that is guaranteed free. AArch64
reserves **two** bridges (x14/x15) because a single `cmp` of two spilled operands
must load both into registers (it has no memory-operand compare); x86-64 needs
only **one** (r11) because its instructions take a memory operand directly.

Note how lopsided x86-64 is: a *single* working temp (r10) plus the r11 bridge.
That is only viable because of the principle above — any expression reduces to
an accumulator plus stack spills — and it lets all five of rbx/r12–r15 home
locals.

Locals are mapped to **callee-saved** registers so they survive calls inside the
expression; a local with no live range across a call may instead sit in
`intLocalTempRegs` — the volatile registers with no fixed instruction role, the
ARGUMENT registers first (x86-64 rdi/rsi/r8/r9; AArch64 x1–x7, then x9–x13) and
never the emitter's own scratch or bridge (x86-64 r10/r11; AArch64 x14/x15).
`AllRegs` is what makes an argument register legal: no call point lies in the
value's live range, so nothing marshals over it — and a local passed AS an
argument has its last use inside the call node, so the interval test denies it a
volatile outright. `releaseArgDest` drops the binding a dead local leaves behind
on such a register, which is the only thing marshalling would trip over. When the
callee-saved pool is exhausted, `reserveHeldScratch`/the steal logic demotes the
coldest register-homed local to a stack slot and reuses its register.

### SIMD registers on x86-64

SysV has no callee-saved xmm register, so a float or vector local that lives across
a call is a stack slot, and every other one competes for volatiles. The split is the
one the GPRs have:

* xmm8, xmm9 and the bridge xmm15 are the emitter's and **never home a local**, like
  r10 and r11. A vector row needs at most two scratches beside its result
  (`proofs/vector_rows.tla`), so it always finds them.
* xmm2–xmm7 and xmm10–xmm14 home call-free locals, scalars from the front of the list
  and vectors from the back. One of xmm10–xmm14 that homes nothing in the proc serves
  as an expression temp too (`pickFTempReg`).
* A vector that finds no register evicts a strictly colder float or vector
  (`tryStealF`) or spills; every vector row can read its operands from slots.

A float expression runs in however few registers are left: when none is free for a
right operand, the left one waits in a slot while its register computes the right one
(`emitFBinSpilled`). So the planner need not predict what an expression will use. The
price is a store and a reload per level in a right-nested expression that is
evaluated while all eleven homes are taken.

The AdvSIMD rows still cannot read a spilled operand. AArch64 has eight more
callee-saved registers and a wider pool, so it only reaches that with more than
twenty vectors live, and then it fails loudly.

### How many registers the emitter actually needs

The budget above is a claim about *values*. The steps that overrun it are the ones
that hold an **address** in a register while a value passes through another one, and
they are enumerable: a load through a materialized global base (`lea &g` then
`mov dst, [base+off]`), an `(at …)` stride fold, an aggregate copy word between two
computed ends, a `casejmp` base, an atomic row that claims R11 as its own `work`
register. Each wants **two**. None wants three.

**MEASURED, and the last sentence was wrong.** `-d:arkhamStagingDbg` counts the
staging registers handed out and not yet given back, and reports the PEAK per
proc. Over a whole `nimony n -d:release` build of nimsem — 3,792 procs, zero
leaked registers:

| peak concurrent staging registers | procs |
|---|---|
| 0 | 1,320 (34.8 %) |
| 1 | 1,800 (47.5 %) |
| 2 | 633 (16.7 %) |
| **3** | **39 (1.0 %)** |

Every shape that needs two is *address + word* — an aggregate copy holding a
pointer while a word passes through it. The three-register shape is one of those
nested inside another: `an oconstr destination address + a nested-aggregate-field
pointer + a nested-aggregate-field copy word`. The others, in order of how many
procs hit them: nested-aggregate-field pointer + copy word (495), aggregate-copy
dst + src address (39), stack-param aggregate home + word (35), casejmp index +
base (15), aconstr element pointer + copy word (15).

Three is therefore the size of the Arm scratch set: the measurement above is what
says a fixed reservation of that size covers the enumerated shapes, and the Arm
targets can afford it because their third register (x16 / r8) was already spoken
for and idle. This is the number the allocator needs in order to take over the guarantee that a
staging pick can never fail. R11 is reserved today precisely because nobody knew
it; reserving THREE where these shapes occur, and nothing elsewhere, is what lets
the reservation go — and with it the register the spill census wants back.

Depth does not enter. A chain of spilled pointer loads — `p->a->b->c->…` — costs two
registers at depth 4 and two at depth 10, because `emitMemLoad`'s `late` mode takes
the transfer register *after* the address is materialized, so it is not held across
the recursion, and each level's address registers die with its `(mem …)` tree.
`late` is not free, though: it gives up the global-base fusion that leas `&g`
straight into the result register, so it is taken only when the address HAS a
computed part (`lvalHasComputedPart`). Applied unconditionally it made a plain
`(dot <global> f)` load — which has no recursion to protect — want two registers
where one suffices, and that was a measured out-of-registers failure, not a
hypothetical. `tests/native/arkham/addr_chain_depth` is the fixture; it passes at
`ARKHAM_STRESS=2` at chain depth 5 and at depth 10.

**On x86-64, only one of the two is guaranteed.** R11 is reserved; the second is
whichever ABI volatile happens to be free, falling back to `pickStagingScratch`'s
callee-saved draw. The Arm targets no longer have that gap — all three of their
scratch registers are reserved outright, so a draw there never depends on what the
allocator left over. Closing it on x86-64 means taking a register from the
allocator, and nothing is going spare: rax is the return/div/mul register, rcx and rdx have fixed instruction
roles, rdi–r9 are argument registers that hold live *parameters* (R9 was tried as a
second reserved bridge and is a live param home in any six-parameter proc), rbx/r12–r15
are the callee-saved local homes, and r10 is the allocator's entire temp pool. The
second bridge therefore has to be bought from the callee-saved set — one fewer local
home, plus a push/pop in the procs that use it — and that is a measurement to make,
not a decision to take from the register file's shape.

**The measurement is now made, and it says do not buy it.** `core/bridges` runs on
x86-64 too, so every step declares its demand here as well, and
`tightCompositions` counts the ones that declare more than the single guaranteed
register. Over `tests/native/arkham`, unstressed:

| | x86-64 | AArch64 |
|---|---|---|
| procs | 345 | 342 |
| procs containing a step that declares more than the guarantee | **253 (73 %)** | **0** |
| occurrences | 641 | 0 |

Seventy-three per cent is not a corner. A statically reserved second bridge would
cost a local home in **every** proc to serve a demand that arises in three
quarters of them — and `pickStagingScratch`'s callee-saved draw already buys
exactly that register, from exactly that set, **only in the procs that need it**:
the body-buffer model finalizes the prologue after the body, so a register named
in `usedCallee` during emission still gets its push/pop. The dynamic purchase
dominates the static one on both axes. What the reservation would add is not a
register but a GUARANTEE, and the honest way to state the guarantee is the
counter, not a register taken from the allocator in the 27 % of procs that would
never have used it.

So the asymmetry with the Arm targets stays, and is now quantified rather than
merely admitted. The guarantee comes from the allocator instead, for the procs that
need it: see "Running out of registers" below.

Note what that costs on x86-64: those same volatiles are the emitter's
`StagingCandidates`, so every call-free local homed there is one fewer register the
emitter can transiently borrow. Under `-d:danger` (SROA + inlining) a hot leaf can
home a local in *all* of rdi/rsi/r8/r9 — and rcx/rdx too, via the `ShiftRegOk`/
`DivRegOk` extensions — leaving the emitter only r10/r11. A step that needs
a third register then finds none. Keeping each step's demand inside that budget is
still the *first* answer, because it costs nothing at run time, but it cannot be the
whole answer.

### Running out of registers

A pick with no fallback that finds nothing calls `outOfRegs`. That does not fail. It
marks the proc, the statement is emitted to its end with a placeholder register, and
`genProc` throws the body away (it sits in a side buffer until it is complete) and has
the ALLOCATOR plan the proc again with one more callee-saved register withheld from
the locals (`Plan.withheld`). A proc that never runs out is planned once and emitted
as if this did not exist.

An earlier version gave the emitter a last resort of its own: a private register, and
a `borrowEmergency` that spilled somebody's value and reloaded it afterwards. It was
removed because it was a second allocator with its own rules about who may be
displaced. Planning again has none of that. The coldest local is spilled, by the code
that always spills it.

It would only move the problem if a big enough expression could still use up whatever
is withheld. Three rules make the demand a constant:

 1. **A withheld register is only for a step with no other answer.** An expression
    temp can live in a slot, so `takeTmp` never draws one (`pickTempReg`), and an
    intrinsic's result does not stay in one.
 2. **Once registers are withheld, nothing is held across a nested evaluation.** The
    computed parts of an lvalue (`evalLvalParts`) and the operands of an intrinsic row
    (`emitInstr`) are evaluated first, into slots. Normally they are not: holding them
    is faster, and right as long as registers are there.
 3. **An address is built one dimension at a time.** `a[i][j][k][l]` as one operand
    takes an index and a stride scratch per dimension, nine registers for one `mov`.
    With registers withheld the inner address is computed into a slot first
    (`evalLvalAddr`).

What is left is one step: base, index, stride scratch, the value passing through, and
one value of the enclosing step. That is five registers, whatever the nesting. The
bridges are some of them, and the rest is what a proc may have to withhold,
`MachineDesc.withheldBound`:

| target | bridges | callee-saved | `withheldBound` |
|---|---|---|---|
| x86-64 | 2 (r10, r11) | 6 | 3 |
| AArch64 | 3 | 10 | 2 |
| RV32 | 2 | 10 | 3 |
| Cortex-M | 3 | 4 | 2 |

The hidden result pointer and the base of the stack arguments can take two callee-saved
registers before any is withheld. `checkMachine` asserts that the bound still fits, and
on Cortex-M it does exactly.

An atomic is the one step that is counted differently. Its load/store-exclusive loop
uses all three `atomicScratch` registers, so its operands cannot be in a bridge. In a
proc that ran out it wants two registers besides (`emitAtomicTight`): the result is
written last, into a scratch register, and the pointer to `expected` waits in a slot.
With a register for each, a compare-exchange needs four, which Cortex-M does not have.

**It terminates.** Each attempt withholds one register more than the last, and there
are at most as many attempts as callee-saved registers, plus one. In the last one
`canReplan` is false, and `outOfRegs` fails and names the step instead of asking for
another attempt. The loop is in one place for all targets, `core/replan.nim`.

**An abandoned attempt leaves no trace.** Its code was in a side buffer. What a proc
adds to the module besides (rodata, the pool of float constants that names it, extern
declarations, the label counter) is set back by `replan.rollback`, so the next attempt
emits what it would have emitted as the first. Module-level state that emitting a proc
can change has to be added there. `ARKHAM_STRESS_REPLAN` abandons the first attempt at
every proc and the tester compares the output byte for byte.

The RISC targets do this for floats as well. The first time a proc is planned again it
gives up `md.floatReserve`, two FP registers that then belong to the emitter
(`Plan.withheldF`). x86-64 has its fixed SIMD scratch registers instead.

Registers the assembler uses behind arkham's back would break all of this, so it has
exactly one per target: x17 on AArch64 (every addressing, stride and `casejmp` veneer),
r12 on Cortex-M, x31 on RV32. x16 is arkham's third bridge; nifasm touches it only for
an indirect call and the macOS TLV thunk.

A call the emitter makes on its own must be known to the allocator. On a 32-bit target
a 64-bit `div` or `mod` is a `bl` to the module's divider (`analyser.callsDivider`).

**What is proved and what is tested.** `proofs/replan.tla` models the attempts: with the
numbers of the table no proc is refused at any nesting depth it explores, every proc is
finished after finitely many attempts, and no trace is left; with one register less, or
without one of the rules above, it finds the failure. The demand of each step is an
input to that model. That a step wants no more than that is tested:
`ARKHAM_STRESS_HOSTILE=1` confines the emitter to the registers it was promised, so a
step that lives on an idle register fails in the smallest fixture, and a stress build
fails a proc that wants more than `withheldBound` although there may be more. The tester
runs the corpus that way on every target and it has no known failures. Shrinking the
pools (`ARKHAM_STRESS`) cannot show this: a register withheld from the locals is one the
emitter then finds idle. A new lowering that needs many registers at once needs a
fixture for that reason.

### Making the reservation a bound instead of a measurement

Three different things travel under the name "out of registers", and only one of
them is a design problem. Separating them is most of the work.

**A machine model that reserves fewer bridges than it claims.** RV32 shipped
`bridgeRegs = [R29, R30, R30]` — `ProduceBridge` spelled as `IntBridgeRegs[1]` —
so the target had two bridges where the shared emitter is written against three.
Seven corpus fixtures asserted, all at one call site. This is not pressure; it is
a typo in a table whose invariants were stated in the field documentation and
checked nowhere. `machinedesc.checkMachine` now checks them: distinct entries, at
least `EmitterBridgeDemand` of them, `produceBridge` last, and no overlap with any
allocation pool.

**A number that is measured rather than derived.** The table above says the peak
is three because 3,792 procs were counted. A corpus is not a bound. What makes
three a bound is the reason it does not move:

> A bridge is withheld from every allocation pool, so bridge demand is a property
> of the SHAPE of one emitter step, never of how much pressure the allocator is
> under.

That is testable, and it holds. `-d:arkhamBridgeDbg` reports the peak count of
DISTINCT bound bridges per proc. Over `tests/native/arkham_m` the peak is exactly 3 on
all three RISC targets, and it does not move between `ARKHAM_STRESS=1` and
unstressed — starving the allocator from eight registers to one changes how OFTEN
a bridge is taken (129 procs need none unstressed, 116 at k=1) and never how many
one step wants. Nor does it move with input size: a synthetic `oconstr` nested 1,
2, 4, 8 and 16 deep peaks at 3 every time.

That last one is not luck, but it is not a proof either. It bounds what one step
wants, and says nothing about what the steps around it already hold.

**A step declares its demand** (`BridgeDemand`, through `bridgeStep` / `withBridges` /
`bridgeRaise` in `core/bridges.nim`). `EmitterBridgeDemand` is `ord(high(BridgeDemand))`,
so a step that comes to want one more register makes `machinedesc.checkMachine` ask
every machine model for it. The declaration belongs to the step that HOLDS the
registers, not to the one that takes the last of them.

**The declaration is not a limit.** It used to be: a take past it failed, and so did
entering a step with every bridge held. Random programs compose steps the corpus does
not, and both checks refused programs that had registers to spare. A step that finds
no register now has the proc planned again ("Running out of registers"). A step entered
with less than it declares is only counted (`tightCompositions`).

**What is still checked is that a step gives back what it took.** A leaked bridge is
not a crash: the register stays bound, and every later step has one fewer. The check
is in debug and `-d:arkhamStress` builds (`BridgeCheck`). It exempts a register the
step hands to its caller, as its result or as the register the caller asked for.

**The best answer to a tight step is still to need fewer registers.** `flatCopyToPtr`
used to `lea` its source, a named slot, into a bridge. `AggrEnd` addresses it as
`(mem name off)`, which takes no register and one instruction less, and brought the
peak from three bridges to two. `lateSpilledBase` and `lateGlobalBase` do the same for
an address: the base is loaded after the index, so it does not have to survive it.

### Spending the third bridge

The reservation was three because one step held three. It no longer does, so on
**RV32 the third is spent**: `ProduceBridge` is now `IntBridgeRegs[1]` rather than a
register of its own, `t3` goes back to `IntTempRegs`, and the target reserves two —
exactly `EmitterBridgeDemand`. The register returns to the class that is scarce on
that target (the call-free volatiles: three, now four), not to one that was already
roomy. `checkMachine` would refuse the reservation if the demand were still three,
which is what makes this a spend rather than a gamble.

Two things had to be true first, and both were worth finding:

 * **A scratch with alternatives must not take a bridge first.** `bindStrideScratch`
   asked `tryTakeBridge` before `pickUnboundReg`, which was free while a third bridge
   sat idle and stopped being free the moment it did not: the `(at …)` stride scratch
   would hold a bridge for the whole `(mem …)` while `produceIntoMem` held the other.
   Pool first, bridge only if there is none — the preference `emLvalGlobalBase`'s
   late-base cascade already states. Three Cortex-M fixtures moved a stride scratch
   from `r10` to `r0`/`r1`/`r7`; nothing else in the corpus changed.

 * **The atomic triple is NOT the bridges.** `emitAtomicRmw` and the compare-exchange
   read `bridgeRegs[0..2]` — an LL/SC loop holds `old`, `new` and the store STATUS
   across instructions no allocator sees. That coincided with the bridges only while
   every RISC target reserved exactly three, and a two-element `bridgeRegs` makes it
   an out-of-bounds index. It is `md.atomicScratch` now, its own array, validated by
   `checkMachine` (all three or none; none of them allocatable) — which is the rule
   this document already states after the `cmpxchg`/rax bug: *a register an emitter
   claims must be excluded where the claim is made, not inferred from a pool it
   happens to be in.* A target without a triple has `emitAtomicInstr` refuse by
   name; RV32's triple is the two bridges plus `x8` (see below).
   The split moved no register on any target — emitted asm-NIF byte-identical.

**What it costs, stated rather than hidden.** With two bridges, `ARKHAM_STRESS=1`
describes a machine below what the emitter claims: one temp in the pool and one
step that may hold two. `array2d` reaches it. That is a demand statement, not a
finding — the same thing `StagingFloor` says about `k=1` on x86-64 — and the floor
is now named: the pools must offer at least `EmitterBridgeDemand` registers, so
`rv32StressLevel` (`tests/native/tester.nim`) is 2. Verified at k=2,3,4,6,8 and unstressed, 122/122 at every one.

**Not spendable on either Arm target — and the reasons are different.** The guess
was that Cortex-M's `r8` would go the same way as RV32's `t3`, and it would matter
more there, where `intCalleeSaved` is four registers and the file calls that "thin,
and deliberately so". Both parts turned out wrong, each for a measured reason.

AArch64's `x16` is the third leg of its `ldaxr`/`stlxr` triple, so spending it
means finding the atomic another register, and AArch64 is not short of them —
there is nothing to buy.

Cortex-M's `r8` is the third leg of `ldrex`/`strex` too, and RV32 showed how that
part can be answered: give atomics a register that is reserved but idle. RV32's
`atomicScratch` is the two bridges plus `x8`, the ABI frame pointer this backend
never establishes, so its triple cost no allocatable register at all. Cortex-M has
no such register: `r9` carries `&result` and is live across argument evaluation
(the caller stages it BEFORE `emitCall`, so `f(atomicLoad(p))` would destroy it),
`r12` is nifasm's own scratch, and `r13`–`r15` are architectural.

But two independent measurements say not to bother even if one were found:

 * **`r8` is CALLEE-saved under AAPCS32, where RV32's `t3` is caller-saved.** It
   could only join `intCalleeSaved`, so every use costs a prologue save and an
   epilogue restore rather than nothing. Tried: **761 lines longer** across both
   corpora, with exactly as many spills (129 either way). RV32's `t3` went back to
   `IntTempRegs` and cost nothing to use — that difference, not the register count,
   is why the same move pays there and not here.
 * **`intTempRegs` is EMPTY on Cortex-M.** The deeper one. Everywhere else a
   transient that cannot get a bridge falls back to a volatile
   (`pickUnboundReg`) — RV32 has four — and here there are none, so a bridge is the
   only answer and compositions run three deep. Reserving two breaks
   `addr_chain_depth` immediately: two bridges held by an enclosing step and a
   third genuinely needed.

So the rule is not "the third register belongs to whichever claim is larger". It
is that **a target with no temp pool must reserve a step's own demand PLUS what a
composition holds**, where a target with one only has to cover the first. That is
the same asymmetry `tightCompositions` measures on x86-64, seen from the other
end: x86-64 has so many opportunistic volatiles that one guaranteed register
suffices, and Cortex-M has none at all.

This is what making `atomicScratch` its own field bought, one section up: the
question stopped needing an argument and became a measurement.

The emitted code changed, as this kind of fix must: 21 of 814 files, all of them
Arm/RISC aggregate copies, **327 lines shorter**, with x86-64 byte-identical. The
gates are the runtime ones — 219/219 `linux_arm64` executed natively and 122/122
RV32 under QEMU, the latter covering the 32-bit word width that Cortex-M shares and
that no emulator here can run directly.

## How this deals with the ABI

The calling convention is handled by *partitioning*, not by special-casing the
expression evaluator:

- **Arguments and the return value** live in registers the pool never hands out
  (x0–x7 / rdi…r9, return in x0 / rax). Because argument shuffling and
  expression evaluation use disjoint register sets, marshalling a call's
  arguments can never collide with evaluating them. The convention's full
  caller-saved clobber set is emitted as the proc's `(clobber …)`.

- **Values that must survive a call** are exactly the locals, which already live
  in callee-saved registers; a temporary that the allocator sees crossing a call
  is given a callee-saved home (or spilled) rather than a pool register.

  This is load-bearing, not a preference. The moment a value that is live across a
  call is homed in an *argument* register, the first bullet's disjointness is gone
  and the marshalling of a single call can overwrite the source of one of its own
  later arguments — the general fix for which is a parallel-copy (shuffle)
  algorithm with cycle breaking. Partitioning is how this codegen avoids needing
  one. `rescueHomeRegs` (x86-64 r8/r9, AArch64 x6/x7) is therefore reserved for the
  **caller-save rescue** alone, where each crossed call is bracketed with an explicit
  save/restore; it must never host a value that is merely live across a call.
  `callerSaveHomeCandidates` enforces exactly that.

- **Whole-aggregate copies are tiered by operand FORM, not given a fixed budget.** A
  copy needs a per-word transfer register plus one register per end whose address
  must be computed. A *named* `(s)` slot is not such an end: nifasm folds a byte
  offset into the slot's own frame displacement (`(mem name off)`, bounds-checked
  against the slot), so each named end costs **zero** registers. Two named ends
  therefore cost one register, one named end two, and only a copy between two computed
  addresses costs three. Reducing every source to an address in a register first —
  "one path for all forms" — made three the price of *every* copy, which is what ran
  the emit-time staging pool dry once optimization filled the volatiles with call-free
  locals. The tier is picked by `aggrSrcEnd`/`aggrDstEnd` and carried in `AggrEnd`.

  **The `risc/` backend does not do this yet.** Its `copyAggr` takes two `Reg`s, so a named
  slot end is always lea'd into a bridge first — the untiered shape x86-64 used to
  have. nifasm accepts `(mem name off)` on both Arm targets now, so what is missing is
  the arkham half: port `AggrEnd`/`slotEnd`/`regEnd` across. Unlike the x86-64 spelling
  change that unblocked it, that one CHANGES the emitted code, so it wants its own
  measurement rather than a byte-identity gate.

- **Aggregate results.** A ≤16-byte aggregate is returned by value in the result
  registers (x0:x1 / rax:rdx); a larger one is returned through a hidden pointer
  (x8 on AArch64 / a synthetic first parameter in rdi on x86-64), which the
  prologue parks in a callee-saved register for the body to fill.

- **The frame is fixed.** The prologue saves the used callee-saved registers
  (AArch64 pairs them with fp/lr via `stp`) and lowers SP **once**, by an amount
  that already includes the local/`etmp` slots **and** the largest outgoing
  stack-argument area any call in the body needs. SP is then constant between
  prologue and epilogue. This is what lets stack-passed call arguments be written
  straight to `(mem sp (arg pN k))` at the reserved bottom of the frame with **no
  per-call `sub sp`**, and it keeps every `(s)` slot at a statically known offset.

- **Stack-passed arguments and parameters** appear once the integer arg registers
  are exhausted. An argument that does not fit the *remaining* arg registers goes
  entirely on the stack and consumes none (the AAPCS64 skip rule), so a later,
  smaller argument can still take a free register. On the callee side a
  stack-passed scalar or >16-byte aggregate (a pointer) is loaded from the
  incoming-args region above the frame into its callee-saved home in the
  prologue, before SP moves; a stack-passed ≤16-byte by-value aggregate is left
  in place and its home holds the *address* of those incoming bytes, so the body
  reads its fields through that pointer with no copy.

## Testing the pool-dry arms

Everything above has a *pool-dry* arm — produce-into-memory, the staging chain,
survivor parking, `mintSpillName` — and the `tests/native/arkham` fixtures are too small
to take any of them. `-d:arkhamStress` reaches that regime without bigger
fixtures: `ARKHAM_STRESS=k` keeps only the first `k` registers of each allocatable
pool (`src/arkham/stress.nim`), so the *same* corpus runs against a starved
register file.

The ABI and the reserved emitter bridges (r11/xmm15, x14/x15/v31) are not shrunk —
they are the guarantee the emitters are written against. `ARKHAM_STRESS_HOSTILE=1`
keeps the pools and takes away everything the emitter was not promised.

Each fixture's own `.exitcode`/`.output` stays the oracle, which is the point:
fewer registers may cost performance, or hit a documented out-of-registers assert,
but can never legitimately change what a program computes. A changed answer is
therefore a codegen bug by construction — the half a totality argument cannot
supply, since it proves a register is always available, not that the value
arriving in it is the right one.

### Fixed-register roles must be stated, not assumed

The first defect this mode found is the shape to watch for. `MachineDesc` models
the roles the *allocator* has to respect — `divRemReg` (rdx, clobbered by `idiv`),
`shiftCountReg` (rcx) — and the pools then simply omit rax. Every atomic lowering
read that omission as "rax is mine", which held right up to the point where the
pools ran dry and `takeInstrReg` fell through to the staging set, where rax is the
second candidate. A compare-exchange's `desired` landed there, the `mov rax,
*expected` that precedes the `cmpxchg` destroyed it, and the CAS compared the cell
against itself: reported success, stored the old value back.

The rule this leaves behind: **a register an emitter claims must be excluded where
the claim is made, not inferred from a pool it happens not to be in.** The
exclusion belongs to the *row*, not the opcode class — `atomicRegClaims` names rax
only for the rows that spin on a `cmpxchg` and r11 only for the rows that need a
`work` register, so a compare-exchange gets the bridge back in exchange for rax.
A blanket claim would have made three-operand atomics stop compiling under
pressure instead.

## Store forwarding: the value is in memory AND in a register

A value that lives in a stack slot got there somehow — a register held it and
stored it. Reading it back the way the allocator describes it (`NamedStack`)
reloads what a register still contains. The `RegMapping` in `regbind.nim` is the
one table that remembers otherwise: *which registers currently MIRROR a value
whose home is memory*. `mirrorStored` writes an entry at the release of a store's
source register; `forwardOf`/`takeForwarded` read it; every read site already
asks the right question, because `locationOfSym(name, pos)` is "where is the
VALUE, here" and this is a third answer to it, next to `callerSaveActive`
(dynamic, window-scoped) and `segs` (static, still empty).

Four rules carry the correctness, and each is structural rather than a discipline
to remember:

1. **An entry is an observation, never a reservation.** A mirrored register stays
   fully allocatable — `regFreeForTemp`/`regHoldsLiveLocal` consult `isMirror`
   for exactly that — so forwarding can never cause an out-of-registers. What it
   removes is a *load*, never a register.
2. **An entry keeps its nifasm binding alive.** The register still carries the
   `tmpN.0` it was bound with, so a read of it is a checked symbol and any write
   that does not go through a `RegBind` transition is an assembly-time error
   rather than a silent clobber.
3. **Only the pool and the bridge may hold one** (`mirrorableReg`). That is the
   whole safety argument: most registers have structural RAW uses — ABI
   marshalling, the syscall registers, a frame push — that no transition sees,
   while `emReg`/`emFReg` ASSERT that every use of the pool and the bridge is a
   typed binding. Machine-checked, not argued.
4. **A location that outlives the next instruction transfers ownership**
   (`takeForwarded`: `isTemp` + a `pickedRegs` reservation, released by the
   consumer's own `freeVal`). Handing out an unowned register instead is wrong in
   a way that looks right — the consumer holds it, evaluates the other operand,
   that evaluation legitimately takes the free mirror register, and the held
   location now names a different value.

Invalidation is deliberately coarse, because a missed kill is a miscompile and a
spurious one costs a reload:

 * a store to the name re-keys it (hooked at `emitStoreLoc`/`emScalarStore`, the
   one place every scalar store funnels through);
 * a CALL or an `(instr …)` row clears the map;
 * **every label DEFINITION clears the map** — which is what makes structured
   control flow a non-issue here. arkham emits no merge point that is not a
   label, so `emLab` is the single hook that covers `if`/`case`/`and`/`or`/the
   cond-fusion/`break`, and the one exception (`(loop …)`, whose back edge nifasm
   emits internally) clears in `emitLoop`.
 * a register event needs no hook at all: the entry lives in `RegBind`, so each
   of its ~10 transitions drops what it invalidates as one atomic step. A
   separate table invalidated by hand at those sites is the Cat-1 bug class that
   module exists to close.

**ADDRESS-taken locals are never mirrored** (`Plan.aliasable`, copied from the
analyser's props). They are the only ones a store through a pointer — or a callee
handed that pointer — can write without naming, and arkham has no points-to
analysis to bound that. Every other memory-homed local is alias-immune by
definition, and that one filter is what keeps the invalidation rules finite
instead of requiring a store classifier.

The second kind of entry is an **address** mirror: `r` holds `&g`. AArch64 has no
PC-relative memory operand, so a global's address costs `adrp`+`add` *every* time
it is needed; remembering it makes the next access to the same global a `mov`, or
free when the walk's pick lands on the register that already holds it. It has no
counterpart on x86-64, where the address is a single RIP-relative `lea`. Its
create site is narrower than a value mirror's, and for a reason worth keeping:
the address is only known to survive where the consuming instruction merely READ
it — a store through the address (`freeLvalTemps`'s `addrIntact`), never a load,
whose `mov base, [base]` reuses the base register as its destination.

Measured on the fixture corpus: about 0.9 % fewer emitted instructions on both
targets, concentrated exactly where the model predicts — every float local on
x86-64 is stack-homed (SysV has no callee-saved xmm), so every float read was a
reload. `ARKHAM_NO_FORWARD=1` is the A/B switch. What is NOT implemented is
load→load forwarding: an entry is created only at a store's release point, where
the previous owner provably cannot modify the register again. Recording one at a
load means knowing that nothing wrote the register between the load and the
release, and that question has no cheap chokepoint today.

## Two questions, not one: `homeOfSym` vs `locationOfSym`

A local used to be looked up one way — `locationOfSym(name)` — because there was
one answer: the allocator gives a local a single home for its whole live range,
and returns registers to the pool by *scope*. That is what makes the allocator
fragile under inlining. Inlining lengthens live ranges, moves calls into ranges
that had none, and adds the callee's locals to the same pool; the classification
that decides a home is binary (does the range cross a call?) and the scarce class
it selects — the callee-saved registers — is five wide. So demand grows roughly
additively while supply does not, and the measured result is that **90 % of
spills are cross-call values while six or seven volatile registers sit idle**.
Nothing is spilled for want of registers; it is spilled for want of registers of
the right *kind*, and one home per local means a value can never change kind.

Fixing that means splitting a range — a volatile between calls, the save slot
across one — which makes "where does this value live" depend on WHERE the
question is asked. So the question is now asked in two forms, and every caller
has to say which it means:

 * **`homeOfSym(name)`** — the declared STORAGE. Addressing a stack slot, asking
   whether a name has a slot at all, saving and restoring it around a call, the
   parameter prologue moving an incoming value into its home. These are about the
   place, not the value, and they stay right no matter how the range is split.
 * **`locationOfSym(name, pos)`** — where the VALUE is, at token position `pos`.
   Every read of a local in an expression is one of these, and every such site
   already has a cursor, so it already knows its position.

Today the two answer identically: `RegAlloc.segs` is empty, so `locationOfSym`
falls through to the one home. The split was landed on its own, with the emitted
asm-NIF proven byte-identical, precisely so that the allocator change after it is
an ADDITION — fill `segs` — rather than a rewrite of eighty call sites whose
correctness could then only be argued, not diffed.

It is also what lets the allocator eventually decide locations for *expression*
positions and not just for symbol definitions: `locs` is already indexed by token
position, and the query is now asked that way too.

## What belongs in the machine description

The allocator has always been arch-neutral: `planner`, `regbind`, `analyser` and
`programs` contain no target test at all, and the whole planner asks `md.arch`
seven times, every one of them x86-vs-RISC. The seam is real. What leaked past it
is the EMITTER, and one flag — `CodeGen.thumbM` — was carrying facts of five
quite different kinds.

The first three are not target questions and are gone:

 * **Register roles.** Which register carries `&result` for a wide aggregate
   return, which one the emitter stages a value through, which is the link
   register, which set a call clobbers, which registers are withheld from every
   pool. These read `if g.thumbM: machine_cortexm.X else: X`, which is how slot `R16`
   — not even MAPPED on Cortex-M — once reached the output. They are
   `MachineDesc` fields now, and a role a target lacks is `NoReg`, stated rather
   than defaulted: `Reg`'s zero value is `R0`, so an omitted role would silently
   name a register in use.

   Two of them are deliberately NOT the allocator's pools. `abiCalleeSaved` is
   what the ABI defines, `intCalleeSaved` what the allocator draws homes from;
   they coincide in a shipped build and differ under `-d:arkhamStress`. An
   `.assembler` body does not allocate, so a register it NAMES must still be
   legal and still be saved; and an AArch64 pair-save PAD is a slot in an `stp`,
   not a home, so it too comes from the ABI list. Conflating the two is a bug
   that byte-identical output cannot catch — only the stress suite can.

 * **One spelling per job.** There are exactly two ways to write a register down.
   `ab.rawReg` is the PHYSICAL register — a `(clobber …)` or `(param …)`
   declaration, a frame save, `SP`, a hand-written body. `emReg` is the VALUE:
   a bound register by its checked name, a raw tag otherwise, and in between the
   assertion that catches a temporary which escaped the binder. They are not
   interchangeable, and reaching for the wrong one compiles. The names now say
   which is which — `reg`, `mReg` and the raw arm of `emReg` were three names for
   one of them — and the float `fmov`/`fcvt` operand, which used to be raw on
   AArch64 and named on Cortex-M, is a value on both. That split was never
   arkham's decision: nifasm's AArch64 handlers read it with `parseRegisterA64`,
   which takes a tag and nothing else, while its Thumb-2 handlers had always
   taken either. The emitter was carrying a branch to paper over an asymmetry one
   level down, and the value check had a hole on the target with the LARGER
   register file.

 * **Narrow words.** A value too wide for one register is `size > wordSize()`,
   false by construction wherever the word is eight bytes. Every call site used
   to write `g.thumbM and g.isWideExpr(…)`, which said it twice and said it in
   terms of the wrong fact. `codegen_m64`'s `int64` arithmetic is now inherited by
   the next 32-bit back end rather than rewritten for it.

The last two are the honest ones, and both are now named in the description
rather than inferred from which of two targets is being emitted:

 * **Capability** — `md.caps`, a `set[TargetFeature]`. A conditional select, a
   tail call, double precision, a one-instruction sub-word extend, a
   register-offset memory operand, a pc-relative address fold, acquire/release
   exclusives, a destructive two-operand ALU spelling, branches on conditions
   other than zero, and whether there is an OS underneath at all. These are facts
   about the ASSEMBLER'S VOCABULARY, not about the silicon: AArch64 has `sxtb`,
   but nifasm's a64 selector has no tag for it and lowers an extend as a shift
   pair, so `SubwordExtend` is absent there. What a capability answers is "may
   the emitter write this down", which is the only question it ever asks.

   Two related facts are enums rather than set members because they are choices
   among alternatives, not presence or absence: `immStyle` (which constants may
   ride along as an ALU immediate — a bitmask immediate, a ThumbExpandImm, an
   imm32) and `targetName`/`gprRangeText`, which let a rejection read as prose.
   `immStyle` is an enum rather than a predicate FIELD for one concrete reason:
   a proc there would make `machine` import `nifasm/arm64`, and with it `relocs`,
   for one predicate.

 * **Frame shape** — `md.frameStyle`. `PairFrame` pushes fp/lr and the saved
   registers in pairs and addresses the caller's arguments off the frame pointer;
   `BlockFrame` lowers SP once and stores one register at a time, has no frame
   pointer to spare, and therefore RE-DERIVES the incoming-argument base from SP
   — which is only correct after the prologue has finished, and is why a
   `BlockFrame` target loads its stack parameters in the prologue rather than at
   the top of the body. That single field decides eleven sites that each used to
   ask which target this was. It is named for the shape because the next 32-bit
   back end wants `BlockFrame` verbatim: RISC-V has no paired store either.

   Beside it, `CodeGen.entryExits` says the entry proc EXITS instead of returning
   — true on static Linux and on bare metal, false on Darwin, which is a property
   of the runtime and not of the ISA, so it does not belong in the machine model.

What is LEFT on `thumbM` is three branches, and each is genuinely about this one
target rather than about a class of them: the `{.register: "…"}` rejection
cascade, whose whole value is naming in prose which other thing already lives in
the register the user asked for; one diagnostic that distinguishes the assembler
from the architecture; and the Cortex-M reset path, which initialises RAM and
enables the FPU. A fourth back end will want its own third item and will share
the first two.
