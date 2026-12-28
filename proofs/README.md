# Arkham models

TLA+ models of the arkham backend. The first two exist in two dialects:
classic TLA+ for TLC (`.tla` + `.cfg`) and the NIF dialect for
[tlanif](../../tlanif) (`.nif`); both checkers must agree on the distinct-state
count, and `run_tlanif.sh` asserts it. `live_patch` is tlanif-only, and a Nim
program writes it; the others are TLC-only so far.

| model | what it abstracts | TLC | tlanif |
|---|---|---|---|
| `arkham_bindings` | the register-binding protocol: locals, bound temps, steals, raw staging, fixed-register clobbers, plan/emit replay | `run_arkham_bindings_tlc.sh` | `run_tlanif.sh` |
| `aggr_marshal` | by-value aggregate marshalling: the trailing partial word, four strategies, two storage kinds | `run_aggr_marshal_tlc.sh` | `run_tlanif.sh` |
| `call_marshal` | call-argument marshalling, both backends: phase 1 reduces arguments to moves (early or late, parks for exposure), phase 2 is one parallel move with stashes; integer and float, hidden pointer, pair / pointer homes, a park DEMAND that must be served | `run_call_marshal_tlc.sh` | — |
| `donation_walk` + `donation_emit` | last-use register donation (#3563): which reads may give a local's register away (the analyser's walk), and the emitter protocol that decides at the read (lazy operands, `donateDone`, fixed-register clobbers) | `run_donation_tlc.sh` | — |
| `vector_rows` | the x86-64 vector rows (`emitVecInstr`): every row over every placement of its operands (destination register, own register, stack slot), executed on concrete lanes; the scratch budget the never-homed `floatTempRegs` are sized for | `run_vector_rows_tlc.sh` | — |
| `live_patch` | not arkham: how `nifexec` stops a running program, replaces code and moves globals, and lets it go on (Linux x86-64) | — | `run_live_patch_tlanif.sh` |

```bash
./proofs/run_arkham_bindings_tlc.sh   # ~9 s
./proofs/run_aggr_marshal_tlc.sh      # 8 configurations, expected verdicts asserted
./proofs/run_call_marshal_tlc.sh      # 14 rows: x64 + RISC + 8 injections + 4 probes, ~4 min
./proofs/run_donation_tlc.sh          # 22 rows: 2 models, injections, margins, probes, ~2 min
./proofs/run_vector_rows_tlc.sh       # 7 rows: 4 injections, budget and probe, ~10 s
./proofs/run_tlanif.sh                # the first two models, ~5 s with --jobs (all cores)
./proofs/run_live_patch_tlanif.sh     # 30 rows: 15 injections, 12 probes, 6 to 10 min
```

The TLC runners use `tlc` from `PATH`, `../yrc-proof/tlc`,
`../yrc-proof/tla/tla2tools.jar`, or `~/tla2tools.jar`, in that order. The tlanif
runner uses `tlanif` from `PATH` or `../../tlanif/bin/tlanif`.

---

## 1. `arkham_bindings` — the binding protocol

The model abstracts away instruction selection and treats codegen as a sequence
of register-ownership events. It deliberately models the parts of the allocator
where the real backend bugs lived, so the invariants have teeth (see the
bug-injection table below) rather than just restating a self-consistent protocol.

### What it models

Per-proc codegen events, each recorded in a single `log` by the plan pass and
replayed in order by the emit pass:

- **locals**: bind a live local to a register; kill it.
- **initialize-into-home**: *declare* a local with a register home, then *finish*
  its initializer — the write lands in the home captured at declaration. The home
  is **sealed** while the initializer runs.
- **bound scratch** (`rebind`/`kill`): borrow a temp into a register; release it.
- **steal**: when scratch is needed, evict a live register-local to a stack slot
  and reuse its register (the analogue of arkham's `stealReg`/`recordEviction`).
  Borrowing does **not** require a free register.
- **raw staging**: occupy a register with a live *unbound* scratch value — the
  staging-register fallback. These have no nifasm binding, so they are a separate
  occupancy notion from the binding table.
- **fixed-register clobber**: an idiv/byte-copy instruction that may implicitly
  overwrite a fixed register, evicting a live local first (and never a sealed one).

Two passes, with `plan` forced equal to `emit`:

- `plan`: choose applicable events and append each to `log`.
- `emit`: reset the whole per-proc state (the analogue of clearing
  `regLocal`/`boundTemps`/`freeTmp` and restoring the allocator snapshot), then
  replay `log` exactly. A recorded decision that cannot be replayed against the
  reset state sends the model to `stuck`.
- `done`: the log fully replayed and all transients were released.

### Checked invariants

- `LiveLocalsHaveHomes`, `RegisterBindingsMatchLoc`, `TempBindingsMatchBorrows` —
  the binding table stays consistent with the allocator view.
- `NoSharedRegister` — no two live values (local / bound temp / raw staging) share
  a physical register; a staging value sits only on a register nifasm thinks is
  free; distinct staging values occupy distinct registers.
- `ValueConsistency` — a finished local's value is exactly where the allocator says
  it lives. A steal that moved the local to a stack slot while its initializer still
  wrote into the (now stale) register home breaks this.
- `NotStuck` / `ReplayComplete` — the emit pass can always replay what the plan pass
  recorded, and reaching `done` consumed the whole log.

### It actually catches bugs

Injecting each backend bug class into the spec makes TLC produce a counterexample
(the correct spec passes):

| injected bug | invariant that fails |
|---|---|
| `steal` doesn't move the evicted victim to a stack slot | `LiveLocalsHaveHomes` |
| staging pick skips the free-register check (two raw scratch values collide) | `NoSharedRegister` |
| an init home is **not** sealed, so a steal evicts it mid-initializer (the genInto dest-steal miscompile) | `ValueConsistency` |
| `StartEmit` leaves part of the per-proc state un-reset | `RegisterBindingsMatchLoc` |

### Bounds

3 registers, 2 locals, 2 temps, 2 staging values, 1 fixed register, `MaxLog = 5`:
584,507 distinct states. TLC ~9 s; tlanif 3 m 20 s sequential, **5.6 s** with
`--jobs:8`. `MaxLog = 6` is ~5.3M states.

---

## 2. `aggr_marshal` — by-value aggregate marshalling

A ≤2-word aggregate travels in general-purpose registers, one per word. The model
is about the **trailing partial word** — the part of the object that does not fill
its last register — and what the code may touch while moving it. It is the code's
loop structure, one memory access per step, so an off-by-one in the width/offset
bookkeeping shows up, not just the final policy.

Why it exists: the "trailing partial eightbyte" loop was written five times in
the x86-64 backend. One copy (`transferAggrWords`) was fixed to move the partial
as a raw word — sound only because a *named slot* is padded to a word multiple.
The other four kept moving "the field at the word's offset", which carries exactly
one field: `{u32, u32, u8 mode, bool needsHeap}` (hexer's `CurrentEnv`, 12 bytes)
marshalled from an address arrived with `needsHeap` zeroed; lexim's `{enum, char}`
out of a `seq` lost the `char`. Commit `5e46eb9` (#170) replaced the four with an
exact-bytes strategy, as AArch64 already had.

### Strategies and storage kinds

| `Algo` | code | through an address | on a padded slot |
|---|---|---|---|
| `widest` | x64 `loadPartialThroughPtr` / `storePartialThroughPtr` (4, 2, 1) | pass, 1170 states | pass |
| `a64tail` | a64 `loadAggrTail` / `storeAggrTail` (borrow the last word, or 1/2/4, or bytes) | pass, 1268 | pass |
| `field` | the **old** field-at-offset code | **FAIL** | **FAIL** |
| `fullword` | `transferAggrWords` (the whole word) | **FAIL** | pass, 1144 |

`field` fails `RegsHoldObject` on the very first two-field partial, `{u8, u8}` —
the lexim `Alph` / test `Two` shape. `fullword` through an address fails
`NoOverRead` on a 1-byte object (reads `0..7`). The a64 strategy also passes with
`W = 4` (Cortex-M, 339 states).

### Layouts and invariants

Every naturally aligned object of 1..4 scalar fields from `{1, 2, 4, 8}` that fits
in two words, tail-padded like `typeSizeAlign`. Arrays are not enumerated: an
`(array (u 8) n)` behaves like `n` byte fields except under `field`, where
`fieldAtOffset` finds no field on an array layout — that is the `stuck` phase.

- `NoOverRead` / `NoOverWrite` — every access stays inside the object's storage
  (the object itself, or its word-padded slot when `Padded`).
- `RegsHoldObject` — after the load pass every object byte sits at its position in
  its word register.
- `RoundTrip` — after the store pass the destination holds the object byte for byte.
- `NotStuck` — the strategy could always make its next access.

The procs carry `MODEL:` back-pointers (`grep MODEL: src/arkham`). Change one
side, re-check the other.

### Why the bug slipped through validation (2026-09-10)

The census was run with a `-d:arkhamPartialDbg`-style hook in the four call sites,
over the 495-file `tests/native/arkham` corpus and 3,325 `.c.nif` files from every nimony
`nimcache*`:

- The **test corpus** hit the partial-from-address path in **zero** files before
  #170 added the cases. The old `aggr_partial_eightbyte` test had the right type
  (`Three`, three byte fields) only on the named-local path, and the address path
  (`gpacked`) only with a type whose partial is a single field — where the bug is
  invisible. Type shape and source path were each covered, never together.
- The **compiler corpus** contains the bug shape in exactly one module,
  `src/hexer/lambdalifting.nim` (six sites: `CurrentEnv` passed by value to
  `untypedEnv`/`typedEnv`). The old code loaded `mode` with a byte `mov`, which
  nifasm encodes as `movzx`, so a natively built hexer read `needsHeap` as
  **false**: escaping closure envs were cast to `pointer`/`ptr` instead of
  `(ref RootObj)`/`ref`. The compiler has few escaping closures, and the native
  `hastur boot` checks that stage 1 == stage 2 == stage 3 byte for byte — a
  consistently wrong hexer converges. `hastur tiers native` compiles the test
  programs with the **host-built** (C) compiler, so hexer ran correctly there.
  No gate runs programs compiled by a *natively built* compiler against a
  host-built reference.

---

## 3. `call_marshal` — call-argument marshalling: two phases and a parallel move

The call emitters of both backends (x86-64 `emitCallInner`, RISC `emitCall`)
in chibicc's shape (codegen.c `push_args` / `ND_FUNCALL`), with registers.
Phase 1 runs EVERY argument expression and reduces each register-passed word to a
**move**: a source that is no longer computed — a register, a memory place, an
address — and the ABI register it belongs in. Phase 2 performs the moves as ONE
**parallel move**.

Why it exists: the first revisions of this model followed the emitter's cases —
parks for a computed scalar, an early load "when no later argument clobbers it", a
phase 0 for an argument homed in another argument's register — and each revision
was the shape of the hole just found. The hole underneath was always the same: an
argument's SOURCE may sit in another argument's DESTINATION (a parameter still in
its incoming register, a pair home, a by-reference pointer), which is a parallel
move, and was being solved one case at a time. The emitters now solve it as one;
this model states the protocol, with a DEMAND (a park that must be served; the
`stuck` phase; deadlock checking on) as before.

### The protocol

- **A source must survive phase 1.** Memory does. A register does unless a later
  argument destroys it by ISA fiat (`idiv` writes rdx): such a source is copied
  into a **park** now (`redirect`). A computed value goes into a park, or straight
  into its own ABI register when the next rule allows it.
- **A move may go early** — during phase 1 — when no later argument destroys its
  register and no other argument READS it (`placeNow`). Early is an optimization;
  the model may always take the late branch instead (`Route`), and the corpus holds
  the emitters to the same with `ARKHAM_STRESS_MOVES=late`.
- **The resolver** takes any move whose destination no other remaining move reads.
  When none can go every remaining destination is read — a cycle — and one
  destination's readers are redirected to a **stash**, a copy in a register nothing
  live occupies, or memory.

The park tiers (`takeParked`; `pickTempReg(avoid = claims)` on RISC; `takeFTmp`
for a float), any of which the emitter may take:

| tier | code | what makes it sound |
|---|---|---|
| survivor | `pickHeldReg` | callee-saved; the planner reserves one for the emitter |
| pool | `pickTempReg(avoid)` | r10 and the argument registers themselves, nothing bound, nothing in `avoid` — the call's **claims** (its argument registers and the hidden result pointer) plus the later arguments' clobbers. The float pool holds no argument register on any target |
| memory | spill slot | read back through staging in phase 2 |

### What varies

Every call of 1..3 arguments, integer or float (an argument past its register file
is stack-passed: its expression still runs and clobbers), with or without a hidden
result pointer preloaded into the first argument register. Integer leaves and
computed scalars read a **home**: memory or a register — possibly ANOTHER argument's
ABI register — and two arguments may read the same local; a computed value may
clobber the fixed register. Float leaves and computed floats read a float home (a
computed float may still clobber an integer register). Aggregates of one or two
words live in memory, behind a computed address (whose base is a home), behind a
by-reference pointer homed in a register, or in a register pair. A home may sit in
a register a LATER argument destroys (the exposure `redirect` answers), never in
one an earlier argument already destroyed (the reactive eviction moves such a local
first). Values are identities; a register holds one value or garbage. The `risc`
row is the same spec with no fixed register.

### Invariants and bug injections

`SourcesIntact` (every remaining move's source still holds what it will deliver),
`LoadedIntact` (a loaded argument register keeps its word until the call),
`ArgsInPlace` (at the call every register-passed word is in its ABI register and
the hidden pointer is intact), `NotStuck`. The correct spec passes for x86-64
(16,465,724 states) and for RISC (5,026,508); each injection fails the invariant
it should:

| `Bug` | injected | fails |
|---|---|---|
| `survivorOnly` | a park is callee-saved or nothing — the old `takeHeld(canSpill = false)` | `NotStuck` |
| `noAvoid` | a pool park may sit in a register the call claims | `SourcesIntact` — an early move lands on it |
| `noBound` | a pool park ignores what a register holds | `SourcesIntact` |
| `noLaterClob` | an early move ignores later arguments' clobbers | `LoadedIntact` |
| `noReads` | an early move ignores other arguments' reads — the diverging-call clobber (`tests/native/arkham/noreturn_arg_clobber`, `noreturn_pair_arg_clobber`) | `SourcesIntact` |
| `noExposure` | a source a later argument destroys is not parked | `SourcesIntact` |
| `noOrder` | the resolver loads a move another remaining move still reads | `SourcesIntact` |
| `stashBound` | a stash ignores what a register holds | `SourcesIntact` |

Four probe rows assert that `NoStash`, `NoFloatStash`, `NoPoolPark` and `NoMemPark`
FAIL on the correct spec: cycles (integer and float), pool parks and memory parks
are all reached, so the invariants are not vacuous for them.

The stash rule surprised: an injection letting a stash alias a remaining move's
destination was expected to fail and passed, and the model was right — a stash
that avoids only what is live is sound, which is now the correct spec's rule. A
stash that lands on a pending destination is a source like any other, and the
resolver will not load that destination while the stash is still read. The x86-64
emitter seals those destinations anyway; that is a margin, not a rule.

Float conflicts are reachable in the model but not, today, in the corpus: a proc
that makes a call spills its float locals, so no float source sits in an argument
register at a call. The float half of the resolver is there for totality — and the
`NoFloatStash` probe is the only thing that exercises its cycle break.

Not modelled: byte layout (that is `aggr_marshal`), the inside of an argument's own
expression beyond which homes it reads, Darwin's variadic tail (laid out by the call
site after phase 2), and the value core's spill tier — a computed argument parked
at `ARKHAM_STRESS=2` on RV32 exhausts the two bridges inside its own expression
(`nested_at_read`), which is why the late-moves stress mode leaves computed
arguments in their own register. The procs carry `MODEL:` back-pointers.

## tlanif dialect notes (learned porting)

- Comments are `#text#` attached directly to a token (`(def#text# :X.0.`,
  `Locals.0.#text#`). A comment after `)` or on its own line swallows the file:
  "beginRead with unclosed tags".
- No operator parameters: a def reads let-bound free symbols, supplied at the call
  site with `(let (bind :e.0. …) Def.0.)`. No `CASE` (nest `if`), no `\div`/`%`
  (table lookups), no `[A -> B]`/`Seq(S)` type sets (check domains and elements).
- Strings are model values; `--sym` must not be used on these specs (`FixedRegs`,
  the sentinel and op groups are not symmetric).
- The port found a tlanif bug: the compiled (`--jobs`) `unchanged` captured the
  loop variable of its slot readers by a shared cell, so `(unchanged phase logIdx)`
  copied `phase` into `logIdx`. Fixed in `tlanif/src/compile.nim` (`slotReader`).

## 4. `donation_walk` / `donation_emit` — last-use register donation

A local read at its last use hands its register to the expression consuming it
(`takeDying`), which may then compute in it: `(shr x 3)` in place instead of
`(mov t x) (shr t 3)`, an `int(c)` extended in `c`'s own register. Two facts make
that sound, and each model checks one.

### `donation_walk`: which reads may donate

The analyser's walk keeps, per local, the statement of its latest mention
(`lastUnit`), the first mention in it (`firstInUnit`) and the last use
(`lastUsePos`); a third mention, or one a loop carries, clears `firstInUnit`. The
survivors — one or two mentions — are the DONATION SET. The emitter needs: on
every path, the x-read that follows a member, before x is declared anew, is the
OTHER member, either in the same expression tree or textually later
(`SafeOrder`).

Programs are statement lists of expression statements, `if c1: body elif c2` and
`while c: body`, two deep, with x declared outside or inside a loop around them;
a tree is its number of x mentions. Control flow is not unrolled: the model
computes the FOLLOW relation of the language of x-reads (which read can come
directly after which), so loops iterate any number of times. 39,352 programs.

| `Bug` | injected | result |
|---|---|---|
| `noThird` | a third mention in the statement keeps `firstInUnit` | **FAIL** `SafeOrder` (`x + x + x`) |
| `noLoopExt` | the walk ignores the loop back-edge (`loopExtended`) | **FAIL** `SafeOrder` (a read re-reached by the back-edge) |
| `noRestore` | `iterStmts` does not restore `stmtStart` after a nested list | pass |

`noRestore` passing is a margin, not an oversight: an `elif` condition then
shares a unit with the arm's last statement, and the two are on exclusive paths.
The restore keeps units equal to real statements, which the clobber sets
(`lastUnitClobbers`) are keyed by. The `loopExtended` clause in `firstInUnit` is
likewise redundant with `lastUsePos` carrying the loop's end (a partner that is
no mention never gets read), but removing the extension altogether fails.

### `donation_emit`: when a read donates

Every expression tree of up to 6 nodes (7 checked once: 377,600 states, 6.5 min)
over a mention of x, an immediate, another local, `op`, a constant or variable
shift, `div`, a call, a no-op conversion and a memory leaf `a[i]` (its index in
place or dont-care), with one or two mentions of x, against x's homes:
callee-saved, an argument register, rdx, rcx. The emitter is `emitBin`'s two
orders (leaf op computed: the rhs first; otherwise lhs location, evacuation off a
fixed register the rhs clobbers, rhs location, then the result in the lhs temp,
the rhs temp or a fresh one), `emitDivMod` (divisor, dividend into rax, rdx
asserted temp-free) and a call that clobbers the volatile registers. Values are
identities: every read checks its register still holds what the emitter
believes.

The claim is RELATIVE: where a tree compiles correctly without donation and x's
home obeys the analyser (`AllRegs` positional, `DivRegOk`/`ShiftRegOk`
statement-aware), it compiles correctly with it (`ReadsIntact`, `NotStuck`).
49,172 states at 6 nodes.

| `Bug` | injected | result |
|---|---|---|
| `noWait` | donate without waiting for the other mention (`donateDone`) | **FAIL** `ReadsIntact`: `(x shl f()) shl x` |
| `markAny` | `donateDone` also after a bare home | **FAIL** `ReadsIntact`: `conv(x) shl (x shl 3)` |
| `callOk` | an argument-register home donates across a call | **FAIL** `ReadsIntact`: `(x shl 3) shl f()` |
| `divOk` / `shiftOk` | rdx / rcx donate with a div / variable shift in the statement | pass with the analyser's homes; **FAIL** `NotStuck` with any home the baseline compiles |

So the planner's rdx/rcx checks are a margin given `DivRegOk`/`ShiftRegOk`,
which already keep x out of those registers in such a statement; they would be
load-bearing for a home assigned any other way. The x64 emitter turns that case
into an assertion (`div/mod while the remainder register holds a live value`),
not a miscompile.

`AnalyserSound` (an information row, expected to FAIL) says the analyser's homes
compile correctly without donation; the model refutes it with a call nested in
an operand, `(x shl f()) shl 3` with x in rdi: `AllRegs` is positional, the
call textually follows x, and the shift's lazy lhs is read after the call. Leng
does not reach arkham in that shape — calls are hoisted into their own
statements (`let tmp = f()`) before it — which is also why `callOk`'s
counterexample needs a nested call. The model's calls are more general than the
IR's; nothing in arkham itself relies on the hoisting.

RISC targets plan donation with the same rule, which degenerates there (no
fixed-role registers: a callee-saved home always, a call-free local's home
without a call). The model's emitter is x86-64's; the RISC emitter is checked by
the test suite only. Not modelled: pinned destinations at the root, the
same-symbol `x - x` / `x and x` shortcut (no reads), the call marshaller's
argument moves (that is `call_marshal`), floats (never donated).

## 5. `live_patch` — replacing the code of a running program

`nifexec` stops every thread of the program with ptrace, writes the new code, moves
the globals whose type changed, turns the entries of the replaced procs into jumps and
lets the program go on. The model is about the interleavings a test hardly ever hits:
a thread that is born, or a signal that arrives, while the threads are being stopped.

The source is `live_patch.nim`, a program that prints the model: `live_patch newborn`
prints it with that guard switched off, and up to seven more numbers set the bounds.
`run_live_patch_tlanif.sh` compiles it and checks every variant. It needs a tlanif with
`--check:`, which names the invariants to check and tells which one breaks.

### Actions and the code they stand for

| action | code |
|---|---|
| `Spawn`, `Exit`, `Send`, `SeeSignal` | the kernel: `PTRACE_O_TRACECLONE` stops both threads, a signal stops its thread |
| `EnterF`, `LeaveF` | the program: an ordinary proc that reads a global, and writes it when it returns |
| `LoopF` | the program: the head of the loop of that proc, where the next round goes on in the next version (`loop` in the patch, `enters` in `moves.nim`) |
| `SeeAsk`, `Answer`, `GoOn` | the program: `maybeHotCodeReload` (`std/livereload`) |
| `StartPassive`, `ResumePassive` | the program: a `.passive` proc up to its next suspension, the state taken from its frame |
| `Serve` | `serve` (`child_linux.nim`); **runs** `reported` (`tracedthreads.nim`) |
| `BeginStop`, `Kill`, `AllStopped` | `stopAll` with `liveThreads` (`child_linux.nim`); `Kill` **runs** `needsStop` |
| `Ask`, `Look`, `GiveUp`, `Release` | `awaitCall` and `release` (`nifexec.nim`), only with `asks` 1 |
| `Refuse` | `handle`: `stopForMoves` finds an `obstacle`, or `bindImport` fails (`nifexec.nim`) |
| `Apply…`, `ApplyMove…` | `apply`, without and with `moveGlobals` (`nifexec.nim`); `ApplyMove` only if `obstacle` finds nothing, as `Checker.sees` does: the version a stopped thread is in, and the one its loop goes on in, must not use the global. The suffixes say whether the new version uses the global and whether the loop of the one before leads to it |
| `Redirect` | `redirect` (`child_linux.nim`); which entries get a jump is decided in `nifasm --live-patch` |
| `ResumeOne`, `Resumed` | `resumeAll` (`child_linux.nim`); `ResumeOne` **runs** `resume` |

What `nifexec` decides about a thread is not written a second time here. `live_patch.nim`
imports `src/nifexec/tracedthreads.nim`, calls its procs with every value of a thread's
flags and of what it reports, and prints the answers as conditions of the action. A change
there is a change of the model: without `t.signal = signal` in that file `SignalsKept`
breaks, and nobody has touched `proofs/`. A signal has no fixed number of values, so two
numbers stand for the one a thread was stopped with and the one it reports; the procs may
pass a signal on, but not ask which one it is.

The rest is written by hand: the kernel and the program, which are not in the source at
all, the order of the steps in `stopAll`, `handle` and `resumeAll`, and the invariants.

Not modelled:

- macOS (`child_macos.nim`): Mach suspends the whole task;
- how `obstacle` finds a proc in progress (registers, stacks, memory). The model knows
  which thread is in the proc, `moves.nim` has to find out;
- a jump that is left out on purpose: a proc whose signature changed, and one that mentions
  the frame of a `.passive` proc whose layout changed, keep being called in their old
  version by old code (`writeLivePatch` in `nifasm/image/writelive.nim`). The model always
  writes the jump, so `NewCallsAreNew` does not cover them;
- the sender and the value of a signal. The model has numbers only, and passed while
  `resumeAll` sent the number again with `tgkill` and lost the rest;
- several signals of one number that merge, and a SIGSTOP that does not come from `nifexec`;
- a fault of the program itself while it is being stopped;
- a first thread that ends before the others: `Exit` leaves it out. A variant in which it
  ends too breaks no invariant either (993,028 states), but the model has no `/proc`, whose
  memory map of the program goes away with that thread;
- the build, `nifasm`, the record, and the bytes that are written.

### Invariants and guards

| invariant | says |
|---|---|
| `NobodyRuns` | no thread runs while `nifexec` decides and writes |
| `WillStop` | a thread that has not stopped yet is going to |
| `NoStrayStop` | a SIGSTOP that is on its way is one `serve` waits for, so it never reaches the program |
| `SignalsKept`, `SignalsOnce` | a signal that arrives during the stop gets there, once |
| `PassiveFinishes` | a `.passive` call does the steps of the version it was started in |
| `RefusedIsUnchanged` | a refused reload changes neither code nor globals |
| `NewCallsAreNew` | a call that starts after a reload runs the new version |
| `CountersRight` | a global that moves keeps its value |
| `NobodyIsLeft` | without a reload no thread is held in `maybeHotCodeReload` |
| `SomebodyWaits` | an answer to `nifexec` comes from a thread that waits |

Each row switches off one guard:

| switched off | guard that is missing | result | steps |
|---|---|---|---|
| `newborn` | `serve` keeps a thread stopped that is born during the stop | **FAIL** `WillStop` | 4 |
| `knownOnly` | `stopAll` asks `/proc` instead of its own list | pass, 791,564 states | |
| `giveBack` | `resumeAll` lets a thread go on with the signal that had stopped it | **FAIL** `SignalsKept` | 8 |
| `keepsHeld` | `stopAll` forgets the signals of the last stop | **FAIL** `SignalsOnce` | 8 |
| `stateJumps` | the states of a `.passive` proc get no jumps | **FAIL** `PassiveFinishes` | 10 |
| `noJump` | the entry of an ordinary proc gets a jump | **FAIL** `NewCallsAreNew` | 9 |
| `noObstacle` | a proc in progress keeps the global where it is | **FAIL** `CountersRight` | 10 |
| `refuseLate` | everything that can refuse comes before the first write | **FAIL** `RefusedIsUnchanged` | 6 |
| `sendAgain` | `stopAll` sends no SIGSTOP while one is still `due` | **FAIL** `NoStrayStop` | 12 |
| `noWait` | `stopAll` waits until all threads have stopped | **FAIL** `NobodyRuns` | 3 |
| `noPassiveJump` | the entry of a `.passive` proc gets a jump | **FAIL** `NewCallsAreNew` | 9 |
| `loopUnseen` (with a loop) | `obstacle` looks at the version where a loop goes on, too | **FAIL** `CountersRight` | 20 |
| `noObstacle` (with a loop) | as above | **FAIL** `CountersRight` | 19 |
| `noRelease` (with `asks`) | `release` tells the waiting threads to go on | **FAIL** `NobodyIsLeft` | 24 |
| `plainAnswer` (with `asks`) | the program answers with a compare and exchange | **FAIL** `NobodyIsLeft` | 27 |

`knownOnly` was expected to fail. It passes because a thread that has not been reported
yet is still stopped by the kernel: within the model `/proc` is a margin.

Twelve probes assert that the situations are reached at all: a birth and a signal during the
stop, a SIGSTOP that is reported after the program went on, a global that moves, a refusal, an old proc and an old `.passive` call that go on
after a reload, a `.passive` call that starts after one, (with a loop) a call that goes on
in a newer version than the one it started in, and (with `asks`) an answer, one that comes after
`nifexec` gave up, and a request that finds a thread still waiting from the one before.

The size `loops` makes the proc a loop and lets a version leave the global alone (a
loop goes on in a newer version that does use it). It is 0 for the rows above and 1 for
four rows of `run_live_patch_tlanif.sh`, which have no signals and no refusals: with
them the default bounds have 21,483,888 states and take 38 minutes. `loopUnseen` is what
`nifexec` did before a global stopped moving under the next version of a loop: a thread
in a version that does not use the global, a reload that adds one that does and whose
loop the thread goes on in, and a reload that moves the global.

The last size, `asks`, has threads call `maybeHotCodeReload` wherever they are not in the proc,
and `nifexec` ask before each reload. `plainAnswer` is a thread that has read the request when
`nifexec` gives up: the reload is over when it answers, and nobody would let it go on. The time
that `nifexec` waits is not in the model; it can give up at any moment.

The same guards in the code: without `giveBack`, `stateJumps` or `newborn` a test in
`livetester.nim` fails (`tSignals`, `tSuspended`, `tNewborn`), without `keepsHeld` it hangs.
Without `sendAgain` all of them pass: the window is too short to be hit, only the model
shows what it is for. Neither did 1,600 reloads of programs with threads show that `noWait`
was missing.

### Bounds

| threads | reloads | refusals | signals | calls per thread | states |
|---|---|---|---|---|---|
| 2 | 2 | 1 | 1 | 1 | 776,756 (the default) |
| 3 | 2 | 0 | 0 | 1 | 455,812 |
| 3 | 1 | 1 | 1 | 1 | 3,533,764 (200 s, 1.2 GB) |
| 3 | 2 | 1 | 1 | 1 | 23,912,034 (23 min with 6 workers, 4.8 GB) |
| 2 | 2 | 0 | 0 | 1 | 484,912 with a loop (`loops` 1) |
| 2 | 2 | 1 | 1 | 1 | 21,483,888 with a loop (38 min) |
| 2 | 2 | 0 | 0 | 1 | 583,202 with `asks` 1 |
| 2 | 1 | 1 | 0 | 1 | 365,104 with `asks` 1 |

There is one `.passive` call and one global. The bounds with more than 20 million states need a tlanif that was built with
a current `src/lib`: before nimony's `TokenBuf` freed its `openTags`, tlanif lost about
1.5 KB per state. TLC gives the same number of states for the default bounds and for the loop, and the same verdict
and length of the counterexample for each guard.

## Candidates for further models

Recent miscompiles whose fix was a *protocol* rule rather than an encoding detail:

- the peephole that trusted a jumped-over `(kill …)` — a deadness model over a
  tiny CFG with `kill` markers, invariant: a forwarded/deleted value is dead on
  every path (the two "deadness holes" of the copy-forwarding peephole belong here);
- the fixed-role interval proof that copy-inherit and `trySteal` skipped — extend
  `arkham_bindings` with a fixed-role register whose name may be stale;
- the frame-base setup that ended nifasm's prologue run before the frame `sub`'s
  CFI step — a prologue/epilogue state machine with `(popframe)` tail calls;
- the 13 remaining `takeHeld` sites — `call_marshal` covers the park; each of
  those holds a value across something else (a call, an index expression that
  calls) and needs its own demand modelled the same way;
- the value core's spill tier under a starved pool: a computed call argument
  parked at `ARKHAM_STRESS=2` on RV32 runs out of bridges inside its own
  expression (`nested_at_read`) — a demand model for produce-into-memory;
- a tlanif port of `call_marshal`.
