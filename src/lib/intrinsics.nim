#
#           The intrinsic table
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#

## The single source of truth for `{.instruction: "X".}` / `{.intrinsic: "X".}`.
##
## An intrinsic is declared as an ordinary proc prototype, so overload
## resolution, `sigmatch` and `getType` need no special cases. What a proc
## signature *cannot* express — operand roles, two-address ties, target
## availability, purity — lives here, in one row per opcode, and is checked
## **once, at the declaration**: after `sempragmas` has unified the row's shape
## against the declared signature, the symbol is an ordinary typed proc and
## nothing downstream ever consults the shape again.
##
## Two repositories read this file:
##
## * nimony's `sempragmas` resolves the pragma's name to an `IntrinsicOp`,
##   unifies the signature against the row and rejects a mismatch at the
##   declaration site.
## * arkham (`nativenif`) reads `targets` to answer "does this target have that
##   instruction?" and `tie` / `effects` to drive allocation. The per-target
##   *encoding* is not here — that is `doc/instructions.md` plus the backend's
##   `emitInstr`, and nifasm (a typed assembler) is the backstop that catches a
##   row which is wrong or too loose.
##
## The file is deliberately plain data (no NIF API; `platform` only for
## the extension kind), so both the front end and the back end can use
## it without dragging in the other's cursor type.

import platform

type
  IntrinsicOp* = enum
    NoIntrinsicOp
    # ── target-pinned (`{.instruction: "X".}`): exactly one machine instruction.
    #    The name is the nifasm instruction tag.
    BsfOp
    BsrOp
    PopcntOp
    BswapPinnedOp
    RolOp
    RorOp
    ClzPinnedOp
    RbitOp
    RevOp
    CtzPinnedOp                  ## Zbb `ctz`: the one count-trailing-zeros
                                 ## spelling that is a single instruction.
    CpopOp                       ## Zbb `cpop`: population count, one instruction.
    # ── flags. Two shapes: an instruction that defines flags and returns
    #    nothing, and a zero-operand `bool` that reads one. There is no flag
    #    type and no flag variable — see `doc/intrinsics.md` §6.
    CmpOp
    TestOp
    ZfOp
    NotZfOp
    CfOp
    NotCfOp
    SfOp
    NotSfOp
    OfOp
    NotOfOp
    PfOp
    NotPfOp
    # ── two-address arithmetic: `roInout` on operand 0, no result. These are the
    #    rows the `d = ins(x)` spelling cannot express, so §4.1 gives them the
    #    `ins(var d, x)` form instead.
    AddOp
    SubOp
    AndOp
    OrOp
    XorOp
    ShlOp
    ShrOp
    SarOp
    NegOp
    NotOp
    IncOp
    DecOp
    # ── atomics (`{.intrinsic: "AtomicX".}`). Portable: every target has a
    #    lock-free lowering, though rarely as one instruction — x86-64 spells an
    #    RMW `lock xadd` / a `lock cmpxchg` retry loop, AArch64 an LL/SC
    #    `ldaxr`/`stlxr` loop. That is precisely what `icPortable` means, and it
    #    is why these are rows here rather than `importc: "__atomic_*"` calls:
    #    an atomic is an opcode, and calling it a call made every consumer treat
    #    an inline instruction sequence as an ABI call point.
    AtomicLoadOp
    AtomicStoreOp
    AtomicExchangeOp
    AtomicCompareExchangeOp
    AtomicFetchAddOp
    AtomicFetchSubOp
    AtomicFetchAndOp
    AtomicFetchOrOp
    AtomicFetchXorOp
    AtomicAddFetchOp
    AtomicSubFetchOp
    AtomicTestAndSetOp
    AtomicClearOp
    AtomicThreadFenceOp
    AtomicSignalFenceOp
    # ── the spin-wait hint (`{.intrinsic: "CpuRelax".}`). Portable in the same
    #    sense the fences are: every target has the mechanism and no two spell it
    #    alike — `pause` on x86-64, `yield` on both Arm profiles, nothing at all
    #    on a target that has neither. Deliberately not one of the atomics above
    #    (`isAtomic` is an ordinal range, and this row shares none of their
    #    machinery): it moves no data, touches no cell and orders nothing. It is
    #    a hint to the core that the loop around it is waiting on another core.
    CpuRelaxOp
    # ── AdvSIMD/NEON vector rows (`{.instruction.}`, AArch64). The shoggoth
    #    vectorizer synthesizes their declarations and emits `(instr …)`
    #    applications; user code can also declare them. The vector value type is
    #    the opaque `(f 128)` (see `ptVec128`); lane meaning rides the opcode
    #    plus its trailing lane-bits literal.
    FldrqOp      # vec = fldrq(p: pointer; off: int)  — 16-byte load  [p+off]
    FstrqOp      # fstrq(p: pointer; off: int; v: vec) — 16-byte store [p+off]
    VfaddOp      # vec = vfadd(a, b: vec; lanebits)   — lane-wise fp add
    VfsubOp      # vec = vfsub(a, b: vec; lanebits)
    VfmulOp      # vec = vfmul(a, b: vec; lanebits)
    VfmlaOp      # vec = vfmla(acc, a, b: vec; lanebits) — fused acc + a*b; the
                 # result is tied to `acc` (the machine op accumulates in place)
    VdupOp       # vec = vdup(x: F; lanebits)         — broadcast x to every lane
    VaddvOp      # F = vaddv(v: vec; lanebits)        — horizontal fp add of every
                 # lane into a scalar (the reduction epilogue)
    # ── the integer-sum rows (A64). Lanes are an opaque bag of bits, so the
    #    widening is the opcode: `vpair8` halves u8 lanes into u16, `vpadal16`
    #    accumulates u16 pairs into u32 lanes, `vaddv32` folds the four u32
    #    lanes into a scalar, and `vzero` starts an accumulator.
    VpairOp      # vec = vpair8(v: vec)             — pairwise u8 → u16 add
    VpadalOp     # vec = vpadal16(acc, v: vec)      — u16 pairs accumulate in u32
    Vaddv32Op    # u32 = vaddv32(v: vec)            — horizontal u32 add
    VzeroOp      # vec = vzero()                    — every lane zero
    # ── integer lanes: add is the only arithmetic row.
    VaddiOp      # vec = vaddi(a, b: vec; lanebits) — wrapping lane add, 8 to 64 bits
    Vhadd64Op    # u64 = vhadd64(v: vec)            — horizontal 64-bit add
    VdupiOp      # vec = vdupi(x: int)              — broadcast a GPR to every lane
    # ── the same vocabulary 256 bits wide: AVX2 + FMA3 (x86-64 only, behind
    #    `--cpu:amd64 --cpuPreset:x86-64-v3`). The value type is the opaque `(f 256)` (`ptVec256`).
    #    VEX is three-address, so none of these needs the copies the SSE
    #    lowering of the 128-bit rows does, and `vfmlay` is a real fused
    #    multiply-add: ONE rounding, like AArch64's `fmla`.
    FldryOp      # vec = fldry(p: pointer; off: int)  — 32-byte load  [p+off]
    FstryOp      # fstry(p: pointer; off: int; v: vec) — 32-byte store [p+off]
    VfaddyOp
    VfsubyOp
    VfmulyOp
    VfmlayOp     # tied to `acc`, as `vfmla`
    VdupyOp
    VaddvyOp
    VzeroupperOp # vzeroupper() — clear every ymm's upper half. The vectorizer
                 # emits it after a 256-bit region, so SSE code that follows
                 # (every scalar float op) pays no AVX-SSE transition penalty.
    # ── the machine facts a stack walk needs (`lib/std/stacktraces`). Both are
    #    portable rows: the concept is target-neutral, the instruction is not.
    StackPointerOp
    TraceTableOp
    # ── the size of one thread's thread-local block (`lib/std/rawthreads`). A
    #    thread the runtime creates itself needs storage for every `{.threadvar.}`
    #    in the program, and how many bytes that is is a link-time fact: nifasm
    #    lays every module's thread-locals into one block and only then knows how
    #    big it got. So the row answers with the address of the number, exactly as
    #    `TraceTable` answers with the address of the table — one `lea` against a
    #    label the assembler owns — rather than an immediate no compilation unit
    #    could have supplied.
    TlsSizeOp
    # ── the valgrind client request (`lib/std/valgrind`). Portable in the same
    #    sense: every target has the mechanism, none spells it the same way.
    VgClientRequestOp
    # ── volatile access (`lib/std/volatile`). One load, one store, at exactly
    #    the pointee's width, that no pass may duplicate, elide, reorder against
    #    another volatile, or fold. This is MMIO: reading a status register is
    #    how you learn something changed, and writing a command register is the
    #    something that happens — so the value is beside the point and the access
    #    is the whole content.
    VolatileLoadOp
    VolatileStoreOp
    # ── the heap a bare-metal image was given (`lib/std/system/osalloc`). Two
    #    link-time facts: a hosted program asks its OS for pages, and a firmware
    #    image has whatever the board layout reserved for it and not one byte
    #    more. The numbers are the image writer's, so the row is how the runtime
    #    reaches them rather than something it can compute.
    HeapStartOp
    HeapSizeOp
    # ── the region the startup code was told to leave alone. Everything else in
    #    RAM is established at reset — `.data` copied in, `.bss` zeroed — and a
    #    reboot counter or a crash record is exactly the thing that must not be:
    #    it is written by the run that failed and read by the run after it.
    #    Survives a warm reset, not a power cycle.
    NoinitStartOp
    NoinitSizeOp
    # ── the debugger trap (`lib/std/semihosting`). ARMv7-M's `bkpt #imm8` is how
    #    a bare-metal image asks a debug agent for anything at all: the ARM
    #    semihosting protocol is `bkpt #0xAB` with an operation number in r0 and
    #    a parameter block address in r1. The row is just the instruction — it
    #    has no operands but the immediate the encoding carries, and it names no
    #    register, which is why a semihosting call is written in an
    #    `{.assembler.}` body where r0/r1 can be said out loud. Its result comes
    #    back in r0, which the row cannot describe and the body simply reads.
    BkptOp
    # ── the same protocol, RISC-V's spelling. A semihosting call there is not one
    #    instruction but a fixed three — `slli x0,x0,0x1f`, `ebreak`,
    #    `srai x0,x0,7` — whose outer two are architectural no-ops that exist only
    #    so a debug agent can recognise the middle one as a semihosting request
    #    rather than an ordinary breakpoint. That is why this is its own row and
    #    not `bkpt` with a different encoding: `bkpt` takes the magic number as an
    #    operand, and here the magic is the surrounding instructions.
    #
    #    Nullary and void, for the same reason `bkpt` is: the operation number and
    #    the parameter block live in a0/a1, which an `{.assembler.}` body names out
    #    loud, and the result comes back in a0 where the body reads it.
    SemihostOp
    # ── the raw kernel entry (`lib/std/rawthreads`). One instruction, and the
    #    only way a libc-free image can create a thread: `clone` is not callable
    #    from compiled code, because the child resumes at the instruction after
    #    the syscall with a different stack pointer — every local the surrounding
    #    proc had is gone, and its epilogue would pop from a stack that never held
    #    a frame. So the sequence has to be written where the stack is said out
    #    loud, i.e. an `{.assembler, naked.}` body, and this row is what lets one
    #    say `syscall`.
    #
    #    Nullary and void for the same reason `bkpt` and `semihost` are: the
    #    number is in rax and the arguments in rdi/rsi/rdx/r10/r8/r9 because the
    #    body put them there, and the result comes back in rax where the body
    #    reads it. No column here can describe that, and in an `.assembler` proc
    #    none needs to — there is no allocator to inform.
    SyscallOp
    # ── multi-word arithmetic and branch-free selection (x86-64). These are
    #    what constant-time code is made of: a carry chain (`adc`/`sbb`) and a
    #    full 64x64->128 product (`mul`) are how a field element wider than a
    #    register is added and multiplied without a data-dependent branch, and a
    #    conditional move (`cmovCC`) is how a secret-dependent choice is made
    #    without one. Every row that reads a flag (`uses != {}`) and `mul`, whose
    #    second result is a fixed register no signature can name, is legal only
    #    inside an `{.assembler.}` proc: anywhere else an instruction the
    #    compiler inserted could sit between the flag's definition and its use.
    AdcOp
    SbbOp
    MulOp        # mul(var lo, var hi, s): rdx:rax = rax * s. `lo` must live in
                 # rax and `hi` in rdx — the instruction has no other form.
    ImulOp       # imul(var d, s): d = low half of d * s
    CmovzOp
    CmovnzOp
    CmovcOp
    CmovncOp
    CmovsOp
    CmovnsOp
    CmovoOp
    CmovnoOp
    CmovaOp
    CmovbeOp
    CmovlOp
    CmovgeOp
    CmovgOp
    CmovleOp
    # ── the same building blocks for the Arm ports (AArch64 and ARMv7-M). Arm
    #    is three-address, and its flag-setting arithmetic is a separate
    #    mnemonic (`adds` versus `add`), so a carry chain is a sequence of
    #    value rows that also define flags. Spelled as nifasm spells them (the
    #    `3` marks the three-operand form). A row claims a target only once a
    #    backend lowers it — claiming one arkham cannot yet emit would turn its
    #    clean "no lowering" rejection into a crash: AArch64 has the carry
    #    chain, `mul3`, `umulh` and the `csel`s; `umull`, `umlal` and `bic3`
    #    wait for the Cortex-M port.
    Adds3Op      # d = adds3(a, b): a + b, setting NZCV
    Adcs3Op      # d = adcs3(a, b): a + b + C, setting NZCV
    Subs3Op      # d = subs3(a, b): a - b, setting NZCV (C = NOT borrow, Arm's sense)
    Sbcs3Op      # d = sbcs3(a, b): a - b - NOT C, setting NZCV
    Mul3Op       # d = mul3(a, b): the low half of a * b
    UmulhOp      # d = umulh(a, b): the high 64 bits of a * b (AArch64)
    UmullOp      # umull(var lo, var hi, a, b): hi:lo = a * b (ARMv7-M, 32x32->64)
    UmlalOp      # umlal(var lo, var hi, a, b): hi:lo += a * b (ARMv7-M)
    Bic3Op       # d = bic3(a, b): a and not b — a mask select in one instruction
    CseleqOp     # d = cselCC(a, b): a if the condition holds, else b (AArch64)
    CselneOp
    CselltOp
    CselleOp
    CselgtOp
    CselgeOp
    CselloOp
    CsellsOp
    CselhiOp
    CselhsOp
    # ── block memory operations (`{.intrinsic: "zeroMemIns".}` …). Portable.
    #    The operands are locations, not pointers: `zeroMemIns(x)` names `x`
    #    itself. The written one is spelled `(haddr x)`, like every intrinsic's
    #    `var` operand, and the read ones are the bare lvalues (see `ptLoc`), so
    #    nothing forces a scalar local out of its register: on a scalar the op
    #    is `x = 0`, a move or a compare, on an aggregate or a span straight-line
    #    memory operations. Only a byte count that is not a literal makes it a
    #    loop (in arkham a call point, like the C function). The byte count is
    #    optional (`ptOptSize`): absent, it is the size of the first operand's
    #    type, which is what the back ends know best anyway; present, the op
    #    covers that many bytes starting at the location (an array span — what
    #    shoggoth's `memidioms` emits for a fill/copy loop). Rows rather than
    #    `importc` calls so a pass can emit one in any module by declaring it
    #    there, and an intrinsic declaration has no body for DCE to keep alive.
    ZeroMemOp    # zeroMemIns(dest: var T [; size: int])
    CopyMemOp    # copyMemIns(dest: var T; src: T [; size: int]) — no overlap
    CmpMemOp     # int32 = cmpMemIns(a, b: T [; size: int]) — memcmp's sign
    # ── floating point. IEEE 754 requires `sqrt` to be correctly rounded, and
    #    every FPU this table targets implements exactly that operation in one
    #    instruction (`sqrtsd`/`sqrtss`, `fsqrt`) — a software root is the
    #    fallback for a target without an FPU, not a portable spelling. As a
    #    call it also made each float local live across it a spill on x86-64,
    #    where no xmm register is callee-saved.
    SqrtOp       # f = Sqrt(x: f)  — f32 or f64
    # Rounding to an integral value, in the float's own format. Each is one
    # instruction on AArch64 (`frintm`/`frintp`/`frintz`/`frinta`) and, apart
    # from `Round`, on x86-64 with SSE4.1 (`roundsd` with a mode immediate) —
    # the same baseline `Popcount`'s `popcnt` already assumes. `Round` rounds
    # halfway cases away from zero (C's `round`), which no SSE rounding mode
    # does, so it has no x86-64 row: `std/math` builds it from `Trunc` there.
    FloorOp      # f = Floor(x: f)
    CeilOp       # f = Ceil(x: f)
    TruncOp      # f = Trunc(x: f)
    RoundOp      # f = Round(x: f) — halfway cases away from zero
    # ── x86-64 system instructions: what a kernel needs and a program never
    #    may (all but `cpuid`/`rdtsc`/`xgetbv`/`int3`/`ud2` fault outside ring 0).
    #    Pinned rows named after the mnemonic, like every `{.instruction.}` row.
    #
    #    Three shapes. A nullary row (`cli`, `hlt`) is one instruction with no
    #    operand at all and is legal anywhere. A row whose operands are FIXED
    #    registers (`cpuid`'s four, `in8`'s DX and AL, `wrmsr`'s ECX and EDX:EAX)
    #    is nullary too, for the reason `syscall` is: no signature can say where
    #    those values live, so the row is written in an `{.assembler.}` body whose
    #    `{.register.}` locals say it instead — `efFixedRegs` is what keeps it
    #    there. A row with an ordinary register or pointer operand (`lgdt`,
    #    `wrcr3`, `ltr`) works in compiled code as well, which is where a kernel
    #    wants to write `lidt(addr idtr)`.
    CliOp
    StiOp
    HltOp
    Int3Op
    Ud2Op
    SwapgsOp
    IretqOp      # efFixedRegs: pops RIP, CS, RFLAGS, RSP, SS
    LretqOp      # efFixedRegs: pops RIP, then CS
    PushfqOp     # efFixedRegs: moves RSP
    PopfqOp      # efFixedRegs: moves RSP, defines every flag
    PushOp       # push(x)           — efFixedRegs: moves RSP
    PopOp        # pop(var x)        — efFixedRegs: moves RSP
    CpuidOp      # efFixedRegs: EAX/ECX in, EAX/EBX/ECX/EDX out
    RdtscOp      # efFixedRegs: EDX:EAX out
    RdmsrOp      # efFixedRegs: ECX in, EDX:EAX out
    WrmsrOp      # efFixedRegs: ECX, EDX:EAX in
    XgetbvOp     # efFixedRegs: ECX in, EDX:EAX out
    XsetbvOp     # efFixedRegs: ECX, EDX:EAX in
    In8Op        # efFixedRegs: DX in, AL out
    In16Op       # efFixedRegs: DX in, AX out
    In32Op       # efFixedRegs: DX in, EAX out
    Out8Op       # efFixedRegs: DX, AL in
    Out16Op      # efFixedRegs: DX, AX in
    Out32Op      # efFixedRegs: DX, EAX in
    LgdtOp       # lgdt(p: ptr DescriptorPointer)
    LidtOp       # lidt(p: ptr DescriptorPointer)
    LtrOp        # ltr(sel: uint16)
    InvlpgOp     # invlpg(p: pointer)
    FxsaveOp     # fxsave(p: pointer)  — 512 bytes of x87/SSE state, 16-aligned
    FxrstorOp    # fxrstor(p: pointer)
    Rdcr0Op      # uint64 = rdcr0()
    Rdcr2Op
    Rdcr3Op
    Rdcr4Op
    Rdcr8Op
    Wrcr0Op      # wrcr0(v: uint64)
    Wrcr3Op
    Wrcr4Op
    Wrcr8Op
    WrdsOp       # wrds(sel: uint16)
    WresOp
    WrssOp
    WrfsOp
    WrgsOp
    VmrunOp      # efFixedRegs: RAX in (the VMCB); every other GPR the guest's
    VmloadOp     # efFixedRegs: RAX in
    VmsaveOp     # efFixedRegs: RAX in
    ClgiOp
    StgiOp
    InvlpgaOp    # efFixedRegs: RAX, ECX in
    # ── the firmware's arguments (`{.intrinsic: "EfiArgs".}`). A UEFI application
    #    is called by the firmware with its ImageHandle and the SystemTable
    #    pointer, Win64-style, and the entry stub nifasm writes stores both in a
    #    16-byte cell before the program's `main` runs — `main`'s own parameters
    #    are argc/argv/envp, which a firmware application does not have. The row
    #    answers with the cell's ADDRESS: one `lea`, like `TraceTable`.
    EfiArgsOp
    # ── pinned atomic fragments. One instruction each; the atomic
    #    operations themselves are Nim definitions over these in
    #    `lib/std/atomics` (retry loops and all), not rows here.
    LdaxrOp
    StlxrOp
    LdarOp
    StlrOp
    LdrexOp
    StrexOp
    LrwOp
    ScwOp
    XaddOp
    CmpxchgOp                    ## `lock cmpxchg`: expected in RAX (inout
                                 ## operand 0), desired, cell.
    DmbOp
    MfenceOp
    PauseOp
    YieldOp

  IntrinsicClass* = enum
    ## What kind of name the opcode is — fixed when the row is authored, and not
    ## derivable from `targets`, which is availability and grows as the backends
    ## do. A pinned row can be available everywhere (`mov`/`add`/`cmp` are both
    ## `X64Inst` and `A64Inst`) and is still pinned: `{.instruction: "add".}` means
    ## the machine's two-address add, not "a portable addition". A portable row
    ## can be missing on a target whose backend has not implemented it yet and is
    ## still portable. Deriving the class from `targets` would also make a
    ## declaration's legal spelling flip the day a backend gains an expansion.
    icPortable   ## `{.intrinsic: "X".}` — target-neutral opcode, any expansion
    icPinned     ## `{.instruction: "X".}` — one named machine instruction

  OperandRole* = enum
    roIn         ## a pure source
    roOut        ## a pure destination
    roInout      ## read *and* written (needs the `var`-first spelling)

  IntrinsicEffect* = enum
    efPure       ## no memory effect, no trap: CSE / fold / DCE eligible
    efReads      ## reads memory through a pointer operand
    efWrites     ## writes memory through a pointer operand
    efBarrier    ## no memory reordering across it
    efFixedRegs  ## reads or writes registers (or the stack pointer) that no operand
                 ## names: `cpuid`'s EBX, `in8`'s DX and AL, `push`'s RSP. The
                 ## allocator cannot be told, so the row is legal only in an
                 ## `{.assembler.}` body, whose author placed every one of them
                 ## (`isAssemblerOnly`).

  MachineFlag* = enum
    ## The condition-code bits both targets expose. x86-64 has all five; AArch64's
    ## NZCV covers the same ground under other names (Z, C, N, V — no parity).
    ## They are named here so a row can say which flag it defines or reads, which
    ## is what makes `zf()` checkable without a flag type: the column carries what
    ## a `bool` return cannot.
    mfZF, mfCF, mfSF, mfOF, mfPF

  PatKind* = enum
    ## The type-pattern vocabulary. `…W` binds (or matches) the row's single
    ## width variable `W`, so `(u W) -> (u W)` says "same width in and out"
    ## without enumerating widths. This is a first-order pattern language;
    ## unification is the `matchPat` each front end writes over its own cursors.
    ptNone       ## unused operand slot
    ptVoid       ## no result
    ptBool
    ptIntW       ## `(i W)`
    ptUIntW      ## `(u W)`
    ptAnyIntW    ## `(i W)` | `(u W)` | `(c W)`
    ptInt32      ## `(i 32)` — fixed width, does not bind `W`
    ptAnyInt     ## any integer, width unconstrained and unbound
    ptValW       ## the type an atomic operates on — an integer (binding `W`) or a
                 ## pointer, which is a machine word and binds 64. A free-list head
                 ## and an ARC counter are both atomic cells; only one of them is a
                 ## number, so this is deliberately wider than `ptAnyIntW`.
    ptPtrW       ## `ptr X` where X matches `ptValW` — an atomic's memory operand.
                 ## The pointee is what fixes the access width, and getting that
                 ## wrong is not a slow program but a corrupt neighbouring field,
                 ## so the row names the relationship instead of leaving it to the
                 ## back end to guess.
    ptRawPtr     ## a bare `pointer` — the byte-wide flag cell of `AtomicTestAndSet`
                 ## / `AtomicClear`, which have no pointee type to read a width from
                 ## (C says a flag is a byte, and both back ends agree).
    ptMemOrder   ## a `__ATOMIC_*` memory-order argument. See `matchPat`: v1 accepts
                 ## any type here because v1 reads none.
    ptWeak       ## `AtomicCompareExchange`'s `weak` flag: a `bool` that says a
                 ## spurious failure is acceptable. v1 reads none either — both
                 ## lowerings are the strong form, which is always a legal answer.
    ptVec256     ## `ptVec128`'s 256-bit twin, spelled `(f 256)`: a ymm value.
    ptVec128     ## a 128-bit SIMD register value, spelled `(f 128)` in Leng: an
                 ## opaque bag of bits whose lane interpretation lives entirely in
                 ## the opcode (and its trailing lane-bits operand), exactly as it
                 ## does in the machine's register file. Only the vector rows below
                 ## use it, and only the native back ends lower them.
    ptFloatW     ## `(f W)` — a scalar float binding the width variable (the lane
                 ## width a `vdup` broadcast replicates).
    ptAnyPtr     ## any pointer (`ptr`/`aptr` of anything): a vector load/store's
                 ## address operand. The access width is the instruction's own 16
                 ## bytes — deliberately not derived from the pointee, matching the
                 ## hardware (and `movdqu`'s documented behavior in nifasm).
    ptLaneBits   ## the trailing lane-width knob of the vector rows: an int literal
                 ## (32 or 64) the back end reads at the call site to pick the
                 ## `.4s`/`.2d` arrangement. Like `ptMemOrder` it is not evaluated —
                 ## see `evaluatedOperands` — but unlike it, the back end does read
                 ## its literal value.
    ptLoc        ## a location of any type: the block-memory rows' operands. It
                 ## arrives as `(haddr L)` — written (`roOut`, declared `var`) or
                 ## only read (`roIn`, declared by value; hexer adds the `haddr`) —
                 ## and names L itself, never a pointer value, so a back end may keep
                 ## L in a register and treat the op as a move when L is a scalar.
    ptOptSize    ## the block-memory rows' trailing byte count, which a declaration
                 ## may OMIT: absent, the op covers `sizeof` the first operand.
    ptImmLit     ## an operand the instruction encodes rather than reads from a
                 ## register: `bkpt #imm8`'s comment field. Like `ptLaneBits` it is
                 ## never evaluated (`evaluatedOperands`) and its literal value is
                 ## read at the call site — the difference is only what it means,
                 ## and a row that shared `ptLaneBits` for it would be telling the
                 ## reader it selects a lane arrangement. A non-literal argument is
                 ## a back-end error naming the operand, because there is no
                 ## register form to fall back to.

const
  MaxOperands* = 6
    ## `AtomicCompareExchange` is the widest row: pointer, expected, desired,
    ## `weak`, and a memory order for each of the success and failure paths.
    ## Nothing depends on the exact value.

type
  IntrinsicRow* = object
    cls*: IntrinsicClass
    targets*: set[TargetArch]  ## where the opcode exists at all
    exts*: set[CpuExtension]   ## required extensions on targets listing them
    arity*: int                     ## number of *source* operands (= params)
    params*: array[MaxOperands, PatKind]
    roles*: array[MaxOperands, OperandRole]
    ret*: PatKind
    widths*: set[uint8]             ## the widths `W` may bind to
    tie*: int                       ## source-operand index the destination must
                                    ## alias (a two-address form), or -1. The
                                    ## allocator inserts the copy this needs —
                                    ## the same service the accumulator model
                                    ## already provides for built-in operators.
    effects*: set[IntrinsicEffect]
    uses*: set[MachineFlag]         ## flags the row reads. A row with a `ptBool`
                                    ## result and a non-empty `uses` is a flag
                                    ## read — the only shape that can produce a
                                    ## value with no register behind it.
    defs*: set[MachineFlag]         ## flags the row writes. Documentation in v1
                                    ## (nothing consults it yet), and the column a
                                    ## v2 needs to prove no instruction clobbered
                                    ## a flag between its definition and its read
                                    ## — the check §6 defers.

const
  IntrinsicNames*: array[IntrinsicOp, string] = [
    "",
    "bsf", "bsr", "popcnt", "bswap", "rol", "ror", "clz", "rbit", "rev",
    "ctz", "cpop",
    "cmp", "test",
    # nifasm's own condition tags, verbatim — `of` and `no` included. They were
    # once `ovf`/`novf` because the pragma argument was an identifier, and a Nim keyword
    # cannot be written where an expression is expected; inside a string literal a
    # keyword is just text, so the cover names are gone.
    "zf", "nz", "cf", "nc", "sf", "ns", "of", "no", "pf", "np",
    # The rule, now without exceptions: the source name is the nifasm tag. `and`,
    # `or`, `xor`, `shl`, `shr` and `not` needed cover names (`bitand`, `shiftl`, …)
    # for exactly the reason `of` did, and lost them for the same reason. Nothing
    # in this table is a rename any more — so no consumer has two vocabularies to
    # reconcile, and a reader of one file can trust the other.
    "add", "sub", "and", "or", "xor", "shl", "shr", "sar",
    "neg", "not", "inc", "dec",
    # The atomics are portable rows, so the name is a capitalised opcode
    # rather than a mnemonic: there is no single instruction to
    # name after. It reads as the C builtin with the `__atomic_` prefix dropped and
    # the words joined, which is the mapping the C back end then undoes.
    "AtomicLoad", "AtomicStore", "AtomicExchange", "AtomicCompareExchange",
    "AtomicFetchAdd", "AtomicFetchSub", "AtomicFetchAnd", "AtomicFetchOr",
    "AtomicFetchXor", "AtomicAddFetch", "AtomicSubFetch",
    "AtomicTestAndSet", "AtomicClear", "AtomicThreadFence", "AtomicSignalFence",
    "CpuRelax",
    # The vector rows: the source name is the nifasm tag, as everywhere above.
    "fldrq", "fstrq", "vfadd", "vfsub", "vfmul", "vfmla", "vdup", "vaddv",
    "vpair8", "vpadal16", "vaddv32", "vzero",
    "vaddi", "vhadd64", "vdupi",
    "fldry", "fstry", "vfaddy", "vfsuby", "vfmuly", "vfmlay", "vdupy", "vaddvy",
    "vzeroupper",
    "StackPointer", "TraceTable", "TlsSize", "VgClientRequest",
    "VolatileLoad", "VolatileStore", "HeapStart", "HeapSize",
    "NoinitStart", "NoinitSize", "bkpt", "semihost", "syscall",
    "adc", "sbb", "mul", "imul",
    "cmovz", "cmovnz", "cmovc", "cmovnc", "cmovs", "cmovns", "cmovo", "cmovno",
    "cmova", "cmovbe", "cmovl", "cmovge", "cmovg", "cmovle",
    "adds3", "adcs3", "subs3", "sbcs3", "mul3", "umulh", "umull", "umlal", "bic3",
    "cseleq", "cselne", "csellt", "cselle", "cselgt", "cselge", "csello",
    "csells", "cselhi", "cselhs",
    "zeroMemIns", "copyMemIns", "cmpMemIns",
    "Sqrt", "Floor", "Ceil", "Trunc", "Round",
    "cli", "sti", "hlt", "int3", "ud2", "swapgs", "iretq", "lretq",
    "pushfq", "popfq", "push", "pop",
    "cpuid", "rdtsc", "rdmsr", "wrmsr", "xgetbv", "xsetbv",
    "in8", "in16", "in32", "out8", "out16", "out32",
    "lgdt", "lidt", "ltr", "invlpg", "fxsave", "fxrstor",
    "rdcr0", "rdcr2", "rdcr3", "rdcr4", "rdcr8",
    "wrcr0", "wrcr3", "wrcr4", "wrcr8",
    "wrds", "wres", "wrss", "wrfs", "wrgs",
    "vmrun", "vmload", "vmsave", "clgi", "stgi", "invlpga",
    "EfiArgs",
    "ldaxr", "stlxr", "ldar", "stlr", "ldrex", "strex", "lrw", "scw",
    "xadd", "cmpxchg", "dmb", "mfence", "pause", "yield"]

  Imm8 = [ptImmLit, ptNone, ptNone, ptNone, ptNone, ptNone]
    ## one operand, and the instruction encodes it — see `ptImmLit`.
  AllIn = [roIn, roIn, roIn, roIn, roIn, roIn]
  InoutFirst = [roInout, roIn, roIn, roIn, roIn, roIn]  ## operand 0 read and written
  NoOps = [ptNone, ptNone, ptNone, ptNone, ptNone, ptNone]     ## no operands at all
  Un = [ptAnyIntW, ptNone, ptNone, ptNone, ptNone, ptNone]     ## one integer source
  PtrUn = [ptPtrW, ptNone, ptNone, ptNone, ptNone, ptNone]       ## one pointer source
  ValPtr = [ptValW, ptPtrW, ptNone, ptNone, ptNone, ptNone]      ## value, then its cell
  CmpXchgShape = [ptValW, ptValW, ptPtrW, ptNone, ptNone, ptNone] ## expected, desired, cell
  UnCount = [ptAnyIntW, ptAnyInt, ptNone, ptNone, ptNone, ptNone] ## a value plus a count
  Bin = [ptAnyIntW, ptAnyIntW, ptNone, ptNone, ptNone, ptNone] ## two same-width int sources
  FUn = [ptFloatW, ptNone, ptNone, ptNone, ptNone, ptNone]     ## one float source

  # ── atomic operand shapes ────────────────────────────────────────────────
  # Every one of them ends in a memory order, because the C builtins do and the
  # declarations these rows check are the same declarations the C back end still
  # compiles. v1 ignores the order (see `ptMemOrder`), but dropping the operand
  # would fork the source, so the row carries it and the lowering discards it.
  AtomLoad = [ptPtrW, ptMemOrder, ptNone, ptNone, ptNone, ptNone]
  AtomRmw = [ptPtrW, ptValW, ptMemOrder, ptNone, ptNone, ptNone]
    ## `(cell, operand, order)` — store, exchange and every fetch-op form
  AtomCas = [ptPtrW, ptPtrW, ptValW, ptWeak, ptMemOrder, ptMemOrder]
    ## `(cell, expected, desired, weak, success order, failure order)`. `expected`
    ## is a pointer because a failed compare writes the observed value back through
    ## it — the one atomic with an output that is not the result.
  AtomFlag = [ptRawPtr, ptMemOrder, ptNone, ptNone, ptNone, ptNone]
  AtomFence = [ptMemOrder, ptNone, ptNone, ptNone, ptNone, ptNone]

  # ── volatile operand shapes ──────────────────────────────────────────────
  # The atomic shapes minus the memory order, which is the whole difference in
  # the signature and most of the difference in meaning: an atomic says how this
  # access is ordered against every other thread's, a volatile says only that the
  # access happens, exactly once, at exactly this width.
  VolLoad = [ptPtrW, ptNone, ptNone, ptNone, ptNone, ptNone]
  VolStore = [ptPtrW, ptValW, ptNone, ptNone, ptNone, ptNone]

  # ── vector operand shapes ────────────────────────────────────────────────
  VecLoad = [ptAnyPtr, ptAnyInt, ptNone, ptNone, ptNone, ptNone]
    ## `(address, byte offset)` — the offset is an int literal folded into the
    ## instruction's addressing mode (a multiple of 16), so an unrolled loop
    ## needs no extra pointer bumps.
  VecStore = [ptAnyPtr, ptAnyInt, ptVec128, ptNone, ptNone, ptNone]
  VecBin = [ptVec128, ptVec128, ptLaneBits, ptNone, ptNone, ptNone]
  VecUn = [ptVec128, ptNone, ptNone, ptNone, ptNone, ptNone]    ## one vector
  VecAcc = [ptVec128, ptVec128, ptNone, ptNone, ptNone, ptNone] ## acc + source
  VecFma = [ptVec128, ptVec128, ptVec128, ptLaneBits, ptNone, ptNone]
  VecDup = [ptFloatW, ptLaneBits, ptNone, ptNone, ptNone, ptNone]
  VecHAdd = [ptVec128, ptLaneBits, ptNone, ptNone, ptNone, ptNone]
  YecStore = [ptAnyPtr, ptAnyInt, ptVec256, ptNone, ptNone, ptNone]
  YecBin = [ptVec256, ptVec256, ptLaneBits, ptNone, ptNone, ptNone]
  YecFma = [ptVec256, ptVec256, ptVec256, ptLaneBits, ptNone, ptNone]
  YecHAdd = [ptVec256, ptLaneBits, ptNone, ptNone, ptNone, ptNone]

  MemZero = [ptLoc, ptOptSize, ptNone, ptNone, ptNone, ptNone]
    ## `(dest [, size])`
  MemBin = [ptLoc, ptLoc, ptOptSize, ptNone, ptNone, ptNone]
    ## `(dest, src [, size])` / `(a, b [, size])`
  MemOut = [roOut, roIn, roIn, roIn, roIn, roIn]   ## the destination is only written

  MulShape = [ptAnyIntW, ptAnyIntW, ptAnyIntW, ptNone, ptNone, ptNone]
    ## `(lo, hi, s)`, all one width
  MulRoles = [roInout, roOut, roIn, roIn, roIn, roIn]
    ## `lo` is read (the multiplicand) and written; `hi` is only written

  MulLongShape = [ptAnyIntW, ptAnyIntW, ptAnyIntW, ptAnyIntW, ptNone, ptNone]
    ## `(lo, hi, a, b)`, all one width
  UmullRoles = [roOut, roOut, roIn, roIn, roIn, roIn]
    ## both halves only written
  UmlalRoles = [roInout, roInout, roIn, roIn, roIn, roIn]
    ## both halves read (the accumulator) and written
  Nzcv = {mfZF, mfCF, mfSF, mfOF}
    ## what Arm's flag-setting instructions define (there is no parity flag)

  AllArith = {mfZF, mfCF, mfSF, mfOF, mfPF}
    ## What an x86 arithmetic/compare instruction leaves defined. `test` clears CF
    ## and OF rather than computing them, which is still a definition — the column
    ## says "do not expect the previous value here", and that is what a reader of
    ## `defs` needs to know.
  AllButCarry = {mfZF, mfSF, mfOF, mfPF}
    ## `inc`/`dec` deliberately preserve the carry flag — that is the whole reason
    ## they exist next to `add r, 1`. A row that got this wrong would silently
    ## break a multi-word add loop, so the column records it.
  IntWidths = {8'u8, 16'u8, 32'u8, 64'u8}

  # An atomic is never `efPure`: the whole point is the memory traffic, and a
  # "pure" one would be DCE's to delete. `efBarrier` is on all of them including
  # the plain load and store — v1 emits every sequence at sequential-consistency
  # strength on both targets, so the barrier is the truth about what is emitted,
  # not an aspiration. A v2 that honours the order operand relaxes this per call,
  # which is a property of the call, not of the row.
  AtomRead = {efReads, efBarrier}
  AtomWrite = {efWrites, efBarrier}
  AtomModify = {efReads, efWrites, efBarrier}

  # Not `efBarrier`, and that is the point of having separate rows rather than
  # reusing the atomics. C orders volatile accesses against each other and says
  # nothing about their order against ordinary memory, and it is not a fence: a
  # peripheral write does not flush a store buffer. Reading `efBarrier` here
  # would promise both. Where a device genuinely needs ordering against ordinary
  # memory, that is `dmb`/`dsb`, which are their own instructions.
  #
  # `efReads`/`efWrites` are what keeps them from being deleted or duplicated.
  # The volatile-against-volatile order is not in this column at all — it is not
  # a property either row could state about itself — and lives in the pass (see
  # shoggoth's `intrinsicEffects`).
  VolRead = {efReads}
  VolWrite = {efWrites}

  # ── system instruction shapes ────────────────────────────────────────────
  # Every system row is a full barrier that reads and writes: interrupts going on
  # or off, a new page table, a new IDT — each changes what every later memory
  # access means, so nothing may be moved, merged or deleted across one. That is
  # the widest honest answer, and the same one `syscall` gives. `defs` stays
  # empty even for `popfq`, which restores every flag: a row with `defs` and no
  # value is a flag instruction (`isFlagWrite`), and `popfq` is not something an
  # `if` can test — the flag analysis treats an unknown row as clobbering all.
  SysEff = {efReads, efWrites, efBarrier}
  SysFixedEff = {efReads, efWrites, efBarrier, efFixedRegs}
  PtrOp = [ptAnyPtr, ptNone, ptNone, ptNone, ptNone, ptNone]
    ## one pointer: `lgdt`/`lidt`'s descriptor, `invlpg`'s page, the
    ## `fxsave`/`fxrstor` area

  IntrinsicRows*: array[IntrinsicOp, IntrinsicRow] = [
    # The `NoIntrinsicOp` placeholder. Every field is spelled out: this file also
    # bootstraps under nimony, whose const evaluator has no `default(array[…])`.
    IntrinsicRow(cls: icPortable, targets: {}, arity: 0,
                 params: NoOps, roles: AllIn, ret: ptNone,
                 widths: {}, tie: -1, effects: {}, uses: {}, defs: {}),

    # ── x86-64 ─────────────────────────────────────────────────────────────
    # `bsf`/`bsr` leave the destination unmodified when the source is zero, so
    # they are strictly `inout` on the machine. The row declares the result a
    # pure `out` with "src = 0 is undefined", matching `__builtin_ctz`: a
    # per-row judgement recorded once here instead of rediscovered by every
    # caller. (`tzcnt`/`lzcnt` are gated spellings; `popcnt` below gates on `cePopcnt`.)
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 1,
                 params: Un, roles: AllIn, ret: ptAnyIntW,
                 widths: {16'u8, 32'u8, 64'u8}, tie: -1, effects: {efPure}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 1,
                 params: Un, roles: AllIn, ret: ptAnyIntW,
                 widths: {16'u8, 32'u8, 64'u8}, tie: -1, effects: {efPure}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, exts: {cePopcnt}, arity: 1,
                 params: Un, roles: AllIn, ret: ptAnyIntW,
                 widths: {16'u8, 32'u8, 64'u8}, tie: -1, effects: {efPure}, uses: {}, defs: {}),
    # x86 `bswap` reverses a register in place, so the destination must already
    # hold the source: `tie = 0`. The source spelling stays `d = bswap(x)` and
    # the allocator inserts the copy — which it elides whenever `d` and `x`
    # share a home.
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 1,
                 params: Un, roles: AllIn, ret: ptAnyIntW,
                 widths: {32'u8, 64'u8}, tie: 0, effects: {efPure}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 2,
                 params: UnCount, roles: AllIn, ret: ptAnyIntW,
                 widths: {8'u8, 16'u8, 32'u8, 64'u8}, tie: 0, effects: {efPure}, uses: {}, defs: {}),
    # `ror` is also AArch64's (`ror`/`extr` for a literal count, `rorv` for a
    # register one), at 32 and 64 bits only — a narrower rotate there is refused
    # by the back end rather than emulated. Three-address on a64, so the tie is
    # x86-64's alone and costs nothing there.
    IntrinsicRow(cls: icPinned, targets: {X64, A64}, arity: 2,
                 params: UnCount, roles: AllIn, ret: ptAnyIntW,
                 widths: {8'u8, 16'u8, 32'u8, 64'u8}, tie: 0, effects: {efPure}, uses: {}, defs: {}),

    # ── AArch64 ────────────────────────────────────────────────────────────
    # Three-address, so no tie. `clz(rbit(x))` is the a64 `Ctz`; Rv32's bit
    # scans gate on Zbb, ThumbM has `clz`/`rbit`/`rev` in hardware.
    IntrinsicRow(cls: icPinned, targets: {A64, Rv32, ThumbM}, exts: {ceZbb}, arity: 1,
                 params: Un, roles: AllIn, ret: ptAnyIntW,
                 widths: {32'u8, 64'u8}, tie: -1, effects: {efPure}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {A64, ThumbM}, arity: 1,
                 params: Un, roles: AllIn, ret: ptAnyIntW,
                 widths: {32'u8, 64'u8}, tie: -1, effects: {efPure}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {A64, Rv32, ThumbM}, exts: {ceZbb}, arity: 1,
                 params: Un, roles: AllIn, ret: ptAnyIntW,
                 widths: {32'u8, 64'u8}, tie: -1, effects: {efPure}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {Rv32}, exts: {ceZbb}, arity: 1,
                 params: Un, roles: AllIn, ret: ptAnyIntW,
                 widths: {32'u8}, tie: -1, effects: {efPure}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {Rv32}, exts: {ceZbb}, arity: 1,
                 params: Un, roles: AllIn, ret: ptAnyIntW,
                 widths: {32'u8}, tie: -1, effects: {efPure}, uses: {}, defs: {}),

    # ── flags ──────────────────────────────────────────────────────────────
    # `cmp`/`test` compute nothing and return nothing: their whole output is in
    # `defs`. That is exactly why they are not `efPure` — a "pure" row with a void
    # result is dead by definition, and DCE would be right to delete it. The flag
    # columns are what makes a flag-only instruction non-removable.
    IntrinsicRow(cls: icPinned, targets: {X64, A64, ThumbM, Rv32}, arity: 2,
                 params: Bin, roles: AllIn, ret: ptVoid,
                 widths: {8'u8, 16'u8, 32'u8, 64'u8}, tie: -1, effects: {},
                 uses: {}, defs: AllArith),
    # `test` is x86's and-without-a-destination. Arm spells the same idea `tst`,
    # which is a different instruction under a different tag, so this row stays
    # x86-64: claiming the target and emitting a `cmp` would compute another
    # condition entirely.
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 2,
                 params: Bin, roles: AllIn, ret: ptVoid,
                 widths: {8'u8, 16'u8, 32'u8, 64'u8}, tie: -1, effects: {},
                 uses: {}, defs: AllArith),

    # The reads. Zero operands, `bool` result, and a `uses` naming the one bit —
    # the third field is what distinguishes these from an ordinary predicate, and
    # what lets the rule of §6 ("legal only where it needs no materialisation") be
    # checked without a flag type infecting the type system.
    #
    # `targets` here is availability in the assembler, not in the silicon: every
    # Arm profile has NZCV, but a row is only true if nifasm can turn it into a
    # branch. Cortex-M maps all eight of Arm's conditions (`condOfFlagM`), so it
    # claims each of them; AArch64's `genIteA64` implements the zero flag alone,
    # so it claims `zf`/`nz` and no more. Parity is x86-64's and stays there —
    # no Arm profile has such a bit to read.
    #
    # RV32 has no condition flags at all, and claims four of these anyway, which
    # is the clearest case for reading this column as "the assembler can turn it
    # into a branch". Its selector fuses `(cmp a b)` into the branch that consumes
    # it — a RISC-V branch is the comparison — so `zf`/`nz` are equality and
    # `cf`/`nc` are the unsigned `<`/`>=` a borrow denotes. `sf` and `of` are
    # refused by name there rather than approximated: the sign of a difference
    # agrees with `<` only when the subtraction did not overflow, which is why
    # AArch64's `blt` tests `N != V` and not `N`, and no RISC-V comparison
    # produces the overflow itself.
    IntrinsicRow(cls: icPinned, targets: {X64, A64, ThumbM, Rv32}, arity: 0,
                 params: NoOps, roles: AllIn, ret: ptBool,
                 widths: {}, tie: -1, effects: {}, uses: {mfZF}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64, A64, ThumbM, Rv32}, arity: 0,
                 params: NoOps, roles: AllIn, ret: ptBool,
                 widths: {}, tie: -1, effects: {}, uses: {mfZF}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64, ThumbM, Rv32}, arity: 0,
                 params: NoOps, roles: AllIn, ret: ptBool,
                 widths: {}, tie: -1, effects: {}, uses: {mfCF}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64, ThumbM, Rv32}, arity: 0,
                 params: NoOps, roles: AllIn, ret: ptBool,
                 widths: {}, tie: -1, effects: {}, uses: {mfCF}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64, ThumbM}, arity: 0,
                 params: NoOps, roles: AllIn, ret: ptBool,
                 widths: {}, tie: -1, effects: {}, uses: {mfSF}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64, ThumbM}, arity: 0,
                 params: NoOps, roles: AllIn, ret: ptBool,
                 widths: {}, tie: -1, effects: {}, uses: {mfSF}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64, ThumbM}, arity: 0,
                 params: NoOps, roles: AllIn, ret: ptBool,
                 widths: {}, tie: -1, effects: {}, uses: {mfOF}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64, ThumbM}, arity: 0,
                 params: NoOps, roles: AllIn, ret: ptBool,
                 widths: {}, tie: -1, effects: {}, uses: {mfOF}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 0,
                 params: NoOps, roles: AllIn, ret: ptBool,
                 widths: {}, tie: -1, effects: {}, uses: {mfPF}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 0,
                 params: NoOps, roles: AllIn, ret: ptBool,
                 widths: {}, tie: -1, effects: {}, uses: {mfPF}, defs: {}),

    # ── two-address arithmetic ─────────────────────────────────────────────
    # `roInout` on operand 0 is not `tie`. `tie` says the result aliases a source
    # (`d = bswap(x)` — still a value-producing form, and the allocator inserts
    # the copy). Here there is no result at all: the output goes back through
    # operand 0, which is why §4.1 gives these the `ins(var d, x)` spelling. A
    # `var` parameter reaches Leng as `(haddr d)`, and that tag is exactly what
    # tells the back end "bind d's location" rather than "materialise a pointer".
    #
    # `defs` on these rows is x86-64's truth and only x86-64's. Arm has both a
    # flag-setting and a non-flag-setting form of every one of them (`ADDS` vs
    # `ADD`), and which one an assembler picks is an encoding decision: nifasm
    # asks for the non-setting form, but Thumb's narrow 16-bit encoding — the one
    # it prefers when every operand is a low register — sets the flags anyway.
    # So on Arm the flags after an `add` depend on which registers the caller
    # pinned, which is no basis for a `defs` column and no basis for reading a
    # flag afterwards. Rather than fork the column, arkham's Arm `.assembler`
    # mode requires a flag read to follow its `cmp` immediately (see
    # `codegen_arm_asm.asmIf`), which is the rule that is true on both.
    #
    # RV32 makes the same column false in the opposite direction — it has no flags
    # at all — and claims `add`/`sub` regardless, because `defs` is not what these
    # rows are for. Reading a flag after one is already impossible there: nifasm's
    # RV32 selector fuses `(cmp …)` into the branch that consumes it and checks
    # that nothing was emitted in between, so an `add` between a compare and its
    # read is a named assembly-time error rather than a wrong answer. The
    # destructive `(add D S)` spelling these rows use is what `TwoAddrForms`
    # promises, and RV32's selector encodes it as `add rd, rd, rs`.
    IntrinsicRow(cls: icPinned, targets: {X64, A64, ThumbM, Rv32}, arity: 2,  # add
                 params: Bin, roles: InoutFirst, ret: ptVoid,
                 widths: IntWidths, tie: -1, effects: {}, uses: {}, defs: AllArith),
    IntrinsicRow(cls: icPinned, targets: {X64, A64, ThumbM, Rv32}, arity: 2,  # sub
                 params: Bin, roles: InoutFirst, ret: ptVoid,
                 widths: IntWidths, tie: -1, effects: {}, uses: {}, defs: AllArith),
    # AND/OR/XOR clear CF and OF and set SF/ZF/PF — all five are defined.
    IntrinsicRow(cls: icPinned, targets: {X64, A64, ThumbM}, arity: 2,  # and
                 params: Bin, roles: InoutFirst, ret: ptVoid,
                 widths: IntWidths, tie: -1, effects: {}, uses: {}, defs: AllArith),
    IntrinsicRow(cls: icPinned, targets: {X64, A64, ThumbM}, arity: 2,  # or
                 params: Bin, roles: InoutFirst, ret: ptVoid,
                 widths: IntWidths, tie: -1, effects: {}, uses: {}, defs: AllArith),
    IntrinsicRow(cls: icPinned, targets: {X64, A64, ThumbM}, arity: 2,  # xor
                 params: Bin, roles: InoutFirst, ret: ptVoid,
                 widths: IntWidths, tie: -1, effects: {}, uses: {}, defs: AllArith),
    # The shifts take a count, not a same-width operand, hence `UnCount`. A
    # variable count must live in `cl`; v1 takes a literal, like `rol`/`ror`.
    IntrinsicRow(cls: icPinned, targets: {X64, A64, ThumbM}, arity: 2,  # shl
                 params: UnCount, roles: InoutFirst, ret: ptVoid,
                 widths: IntWidths, tie: -1, effects: {}, uses: {}, defs: AllArith),
    IntrinsicRow(cls: icPinned, targets: {X64, A64, ThumbM}, arity: 2,  # shr
                 params: UnCount, roles: InoutFirst, ret: ptVoid,
                 widths: IntWidths, tie: -1, effects: {}, uses: {}, defs: AllArith),
    IntrinsicRow(cls: icPinned, targets: {X64, A64, ThumbM}, arity: 2,  # sar
                 params: UnCount, roles: InoutFirst, ret: ptVoid,
                 widths: IntWidths, tie: -1, effects: {}, uses: {}, defs: AllArith),
    IntrinsicRow(cls: icPinned, targets: {X64, A64, ThumbM}, arity: 1,  # neg
                 params: Un, roles: InoutFirst, ret: ptVoid,
                 widths: IntWidths, tie: -1, effects: {}, uses: {}, defs: AllArith),
    # x86 NOT touches no flags at all — the one row here whose `defs` is empty.
    # It stays x86-64 while its neighbours gained the Arm targets: Arm spells it
    # `mvn`, a two-operand instruction (`mvn d, s`) in nifasm's Cortex-M tag set
    # and absent from the AArch64 one, so claiming the target would mean claiming
    # a lowering that is a different shape on one profile and missing on the
    # other. `inc`/`dec` stay for a plainer reason: Arm has no such instruction —
    # it writes `add #1`, and inventing that operand is not this row's to do.
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 1,           # not
                 params: Un, roles: InoutFirst, ret: ptVoid,
                 widths: IntWidths, tie: -1, effects: {}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 1,           # inc
                 params: Un, roles: InoutFirst, ret: ptVoid,
                 widths: IntWidths, tie: -1, effects: {}, uses: {}, defs: AllButCarry),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 1,           # dec
                 params: Un, roles: InoutFirst, ret: ptVoid,
                 widths: IntWidths, tie: -1, effects: {}, uses: {}, defs: AllButCarry),

    # ── atomics ────────────────────────────────────────────────────────────
    # `tie` stays -1 throughout even though several x86 lowerings are two-address
    # (`lock xadd [p], r` returns the old value in `r`). `tie` names an alias the
    # allocator must arrange between a result and a declared operand; here the
    # register that gets destroyed is the sequence's own, seeded from an operand by
    # the back end. Spelling that as a tie would over-constrain AArch64, whose LL/SC
    # loop has no such relationship at all.
    #
    # `widths` is `IntWidths` because the machine sizes the access to the cell —
    # `ldaxrb`/`ldaxrh`, `ldrexb`/`ldrexh` and the 8/16-bit `lock` forms all
    # exist. Cortex-M is the exception at the top of the range rather than the
    # bottom: ARMv7-M has no `ldrexd`, so a 64-bit cell is refused by name there
    # (`codegen_arm.emitAtomicInstrM`) — the column cannot say "every width but
    # one on one target", and a per-target width set would be a second place for
    # the same fact to be wrong. Note that `W`
    # usually stays unbound at the declaration: these are generic over the cell
    # type, so the width is the instantiation's and the back end reads it off the
    # pointee at the call site. See `matchPat`.

    IntrinsicRow(cls: icPortable, targets: {X64, A64, ThumbM, Rv32}, arity: 2, # AtomicLoad
                 params: AtomLoad, roles: AllIn, ret: ptValW,
                 widths: IntWidths, tie: -1, effects: AtomRead, uses: {}, defs: {}),
    IntrinsicRow(cls: icPortable, targets: {X64, A64, ThumbM, Rv32}, arity: 3, # AtomicStore
                 params: AtomRmw, roles: AllIn, ret: ptVoid,
                 widths: IntWidths, tie: -1, effects: AtomWrite, uses: {}, defs: {}),
    IntrinsicRow(cls: icPortable, targets: {X64, A64, ThumbM, Rv32}, arity: 3, # AtomicExchange
                 params: AtomRmw, roles: AllIn, ret: ptValW,
                 widths: IntWidths, tie: -1, effects: AtomModify, uses: {}, defs: {}),
    # The result is the success flag, not the cell's type — so `ptBool`, and the
    # observed value leaves through the `expected` pointer instead.
    IntrinsicRow(cls: icPortable, targets: {X64, A64, ThumbM, Rv32}, arity: 6, # AtomicCompareExchange
                 params: AtomCas, roles: AllIn, ret: ptBool,
                 widths: IntWidths, tie: -1, effects: AtomModify, uses: {}, defs: {}),
    # The fetch-ops return the value before the update, the `*_fetch` forms the
    # value after. Two rows rather than one plus a flag: the difference is which
    # register the sequence ends up reading, which is the lowering's whole shape.
    IntrinsicRow(cls: icPortable, targets: {X64, A64, ThumbM, Rv32}, arity: 3, # AtomicFetchAdd
                 params: AtomRmw, roles: AllIn, ret: ptValW,
                 widths: IntWidths, tie: -1, effects: AtomModify, uses: {}, defs: {}),
    IntrinsicRow(cls: icPortable, targets: {X64, A64, ThumbM, Rv32}, arity: 3, # AtomicFetchSub
                 params: AtomRmw, roles: AllIn, ret: ptValW,
                 widths: IntWidths, tie: -1, effects: AtomModify, uses: {}, defs: {}),
    IntrinsicRow(cls: icPortable, targets: {X64, A64, ThumbM, Rv32}, arity: 3, # AtomicFetchAnd
                 params: AtomRmw, roles: AllIn, ret: ptValW,
                 widths: IntWidths, tie: -1, effects: AtomModify, uses: {}, defs: {}),
    IntrinsicRow(cls: icPortable, targets: {X64, A64, ThumbM, Rv32}, arity: 3, # AtomicFetchOr
                 params: AtomRmw, roles: AllIn, ret: ptValW,
                 widths: IntWidths, tie: -1, effects: AtomModify, uses: {}, defs: {}),
    IntrinsicRow(cls: icPortable, targets: {X64, A64, ThumbM, Rv32}, arity: 3, # AtomicFetchXor
                 params: AtomRmw, roles: AllIn, ret: ptValW,
                 widths: IntWidths, tie: -1, effects: AtomModify, uses: {}, defs: {}),
    IntrinsicRow(cls: icPortable, targets: {X64, A64, ThumbM, Rv32}, arity: 3, # AtomicAddFetch
                 params: AtomRmw, roles: AllIn, ret: ptValW,
                 widths: IntWidths, tie: -1, effects: AtomModify, uses: {}, defs: {}),
    IntrinsicRow(cls: icPortable, targets: {X64, A64, ThumbM, Rv32}, arity: 3, # AtomicSubFetch
                 params: AtomRmw, roles: AllIn, ret: ptValW,
                 widths: IntWidths, tie: -1, effects: AtomModify, uses: {}, defs: {}),
    # `targets: {}` — neither back end lowers the flag pair yet, and `targets` is
    # exactly the column that says so: a call is then a compile error naming the
    # target, never a silent fallback. The C back end does not consult `targets`
    # (it has `__atomic_test_and_set`), so the rows are usable there today.
    IntrinsicRow(cls: icPortable, targets: {}, arity: 2,              # AtomicTestAndSet
                 params: AtomFlag, roles: AllIn, ret: ptBool,
                 widths: IntWidths, tie: -1, effects: AtomModify, uses: {}, defs: {}),
    IntrinsicRow(cls: icPortable, targets: {}, arity: 2,              # AtomicClear
                 params: AtomFlag, roles: AllIn, ret: ptVoid,
                 widths: IntWidths, tie: -1, effects: AtomWrite, uses: {}, defs: {}),
    # A fence has no operand but the order and no result at all: its entire content
    # is `efBarrier`, which is what keeps it from being deleted for producing
    # nothing — the same argument `cmp`'s `defs` makes for a flag-only instruction.
    IntrinsicRow(cls: icPortable, targets: {X64, A64, ThumbM, Rv32}, arity: 1, # AtomicThreadFence
                 params: AtomFence, roles: AllIn, ret: ptVoid,
                 widths: IntWidths, tie: -1, effects: {efBarrier}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPortable, targets: {X64, A64, ThumbM, Rv32}, arity: 1, # AtomicSignalFence
                 params: AtomFence, roles: AllIn, ret: ptVoid,
                 widths: IntWidths, tie: -1, effects: {efBarrier}, uses: {}, defs: {}),

    # ── the spin-wait hint ─────────────────────────────────────────────────
    # No operands, no result, no flags: the whole content is `effects`, and it is
    # `effects` that has to keep it alive. Not `efPure` — a pure hint is one CSE
    # is entitled to fold two of into one and DCE is entitled to delete outright,
    # and a deleted `pause` is not a slower program but a spin loop that
    # hammers the bus. `efBarrier` is also the honest description of what the
    # instruction is for: it stands inside a loop that re-reads a lock word, and
    # hoisting that read above it would turn the loop into an infinite one.
    IntrinsicRow(cls: icPortable, targets: {X64, A64, ThumbM}, arity: 0,  # CpuRelax
                 params: NoOps, roles: AllIn, ret: ptVoid,
                 widths: {}, tie: -1, effects: {efBarrier}, uses: {}, defs: {}),

    # ── 128-bit vectors: AdvSIMD (AArch64) and SSE2 (x86-64) ───────────────
    # All pinned: one machine instruction each on AArch64, named by its nifasm
    # tag. The loads/stores carry their memory effect so nothing reorders or
    # deletes them; the arithmetic is pure and CSE-eligible like any other value.
    #
    # `icPinned` is about the row, not the instruction count: SSE is
    # two-address, so the x86-64 lowering of a three-register row is a copy plus
    # the op, and `vfmla` is a multiply plus an add because SSE has no FMA (see
    # `codegen_x64.emitVecInstr2`).
    IntrinsicRow(cls: icPinned, targets: {A64, X64}, arity: 2,           # fldrq
                 params: VecLoad, roles: AllIn, ret: ptVec128,
                 widths: {32'u8, 64'u8}, tie: -1, effects: {efReads}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {A64, X64}, arity: 3,           # fstrq
                 params: VecStore, roles: AllIn, ret: ptVoid,
                 widths: {32'u8, 64'u8}, tie: -1, effects: {efWrites}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {A64, X64}, arity: 3,           # vfadd
                 params: VecBin, roles: AllIn, ret: ptVec128,
                 widths: {32'u8, 64'u8}, tie: -1, effects: {efPure}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {A64, X64}, arity: 3,           # vfsub
                 params: VecBin, roles: AllIn, ret: ptVec128,
                 widths: {32'u8, 64'u8}, tie: -1, effects: {efPure}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {A64, X64}, arity: 3,           # vfmul
                 params: VecBin, roles: AllIn, ret: ptVec128,
                 widths: {32'u8, 64'u8}, tie: -1, effects: {efPure}, uses: {}, defs: {}),
    # `tie: 0` — the machine op accumulates in place (fmla Vd += Vn*Vm), so the
    # result must land where operand 0 lives. The vectorizer spells every use as
    # `(asgn acc (instr vfmla acc a b bits))`, which satisfies the tie with no
    # copy; the a64 back end asserts it rather than inserting a 128-bit move.
    IntrinsicRow(cls: icPinned, targets: {A64, X64}, arity: 4,           # vfmla
                 params: VecFma, roles: AllIn, ret: ptVec128,
                 widths: {32'u8, 64'u8}, tie: 0, effects: {efPure}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {A64, X64}, arity: 2,           # vdup
                 params: VecDup, roles: AllIn, ret: ptVec128,
                 widths: {32'u8, 64'u8}, tie: -1, effects: {efPure}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {A64, X64}, arity: 2,           # vaddv
                 params: VecHAdd, roles: AllIn, ret: ptFloatW,
                 widths: {32'u8, 64'u8}, tie: -1, effects: {efPure}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {A64}, arity: 1,                 # vpair8
                 params: VecUn, roles: AllIn, ret: ptVec128,
                 widths: {}, tie: -1, effects: {efPure}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {A64}, arity: 2,                 # vpadal16
                 params: VecAcc, roles: AllIn, ret: ptVec128,
                 widths: {}, tie: 0, effects: {efPure}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {A64}, arity: 1,                 # vaddv32
                 params: VecUn, roles: AllIn, ret: ptUIntW,
                 widths: {32'u8}, tie: -1, effects: {efPure}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {A64}, arity: 0,                 # vzero
                 params: NoOps, roles: AllIn, ret: ptVec128,
                 widths: {}, tie: -1, effects: {efPure}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {A64, X64}, arity: 3,           # vaddi
                 params: VecBin, roles: AllIn, ret: ptVec128,
                 widths: {8'u8, 16'u8, 32'u8, 64'u8}, tie: -1, effects: {efPure}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {A64}, arity: 1,                 # vhadd64
                 params: VecUn, roles: AllIn, ret: ptUIntW,
                 widths: {64'u8}, tie: -1, effects: {efPure}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {A64, X64}, arity: 1,           # vdupi
                 params: Un, roles: AllIn, ret: ptVec128,
                 widths: {}, tie: -1, effects: {efPure}, uses: {}, defs: {}),

    # ── 256-bit vectors: AVX2 + FMA3 (x86-64, `--cpu:amd64 --cpuPreset:x86-64-v3`) ───────────────
    IntrinsicRow(cls: icPinned, targets: {X64}, exts: {ceAvx2}, arity: 2,   # fldry
                 params: VecLoad, roles: AllIn, ret: ptVec256,
                 widths: {32'u8, 64'u8}, tie: -1, effects: {efReads}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, exts: {ceAvx2}, arity: 3,   # fstry
                 params: YecStore, roles: AllIn, ret: ptVoid,
                 widths: {32'u8, 64'u8}, tie: -1, effects: {efWrites}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, exts: {ceAvx2}, arity: 3,   # vfaddy
                 params: YecBin, roles: AllIn, ret: ptVec256,
                 widths: {32'u8, 64'u8}, tie: -1, effects: {efPure}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, exts: {ceAvx2}, arity: 3,   # vfsuby
                 params: YecBin, roles: AllIn, ret: ptVec256,
                 widths: {32'u8, 64'u8}, tie: -1, effects: {efPure}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, exts: {ceAvx2}, arity: 3,   # vfmuly
                 params: YecBin, roles: AllIn, ret: ptVec256,
                 widths: {32'u8, 64'u8}, tie: -1, effects: {efPure}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, exts: {ceAvx2, ceFma}, arity: 4,  # vfmlay
                 params: YecFma, roles: AllIn, ret: ptVec256,
                 widths: {32'u8, 64'u8}, tie: 0, effects: {efPure}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, exts: {ceAvx2}, arity: 2,   # vdupy
                 params: VecDup, roles: AllIn, ret: ptVec256,
                 widths: {32'u8, 64'u8}, tie: -1, effects: {efPure}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, exts: {ceAvx2}, arity: 2,   # vaddvy
                 params: YecHAdd, roles: AllIn, ret: ptFloatW,
                 widths: {32'u8, 64'u8}, tie: -1, effects: {efPure}, uses: {}, defs: {}),
    # `efBarrier`, like `CpuRelax`: it moves no data, but it must stay where the
    # vectorizer put it — after the last 256-bit value died, before scalar code.
    IntrinsicRow(cls: icPinned, targets: {X64}, exts: {ceAvx2}, arity: 0,   # vzeroupper
                 params: NoOps, roles: AllIn, ret: ptVoid,
                 widths: {}, tie: -1, effects: {efBarrier}, uses: {}, defs: {}),

    # ── stack walking ──────────────────────────────────────────────────────
    # `StackPointer` reads SP into a register. `efPure` is not a shrug: SP is
    # constant between a proc's prologue and its epilogue (`arkham/design.md`),
    # so within one body the value really does not change, and CSE-ing two reads
    # of it is exact rather than merely harmless. The interesting caller is a
    # `{.naked.}` proc, which has no prologue at all — there SP still points at
    # the return address the `call` pushed, and that is the seed of a stack walk.
    IntrinsicRow(cls: icPortable, targets: {X64, A64}, arity: 0,  # StackPointer
                 params: NoOps, roles: AllIn, ret: ptRawPtr,
                 widths: {}, tie: -1, effects: {efPure}, uses: {}, defs: {}),
    # `TraceTable` is the address of the per-proc metadata nifasm lays down at the
    # end of `.text` (`nifasm/tracetable.nim`): the same code ranges and CFA
    # offsets `.eh_frame` carries, in a form the running program can read without
    # a DWARF interpreter. A link-time constant, hence `efPure`. x86-64 only for
    # now — the table is emitted on every target, but only the x86-64 walk is
    # written and tested (`lib/std/stacktraces`).
    IntrinsicRow(cls: icPortable, targets: {X64}, arity: 0,         # TraceTable
                 params: NoOps, roles: AllIn, ret: ptRawPtr,
                 widths: {}, tie: -1, effects: {efPure}, uses: {}, defs: {}),
    # `TlsSize` is the address of an 8-byte cell holding how many bytes one
    # thread's thread-local block occupies — the same `lea`-against-a-label shape
    # as `TraceTable`, and for the same reason: the number is only settled once
    # every module's `{.threadvar.}`s have been laid out, which is after the last
    # compilation unit is gone. `efPure`: a link-time constant.
    # x86-64 only, which is where the block is a flat FS-relative region; the
    # AArch64/Darwin thread-locals go through per-variable descriptors, where
    # "the size of the block" is not the question a thread creator asks.
    IntrinsicRow(cls: icPortable, targets: {X64}, arity: 0,         # TlsSize
                 params: NoOps, roles: AllIn, ret: ptRawPtr,
                 widths: {}, tie: -1, effects: {efPure}, uses: {}, defs: {}),

    # ── valgrind ───────────────────────────────────────────────────────────
    # One request to valgrind, made the only way valgrind accepts one: a fixed
    # sequence of instructions that is architecturally a no-op, which valgrind's
    # JIT recognizes and replaces. Running natively it does nothing at all — which
    # is why the whole mechanism costs an unvalgrinded program only the handful of
    # bytes it never notices executing.
    #
    # The operand is a pointer to the 6-word request block (`request, arg1..arg5`)
    # valgrind reads; the result is what valgrind hands back, or 0 when nothing
    # intercepted the sequence. So `0` means "not running under valgrind" for every
    # request, and every request that returns nothing interesting simply ignores it.
    # No `default` operand for that reason: the caller-supplied default the C macro
    # takes is always 0 here, and passing it would only add a register to shuffle.
    #
    # Not `efPure`: pure would make it CSE-able and DCE-able, and a request deleted
    # for having no result is a request not made. The memory effects are real too —
    # valgrind reads the block — and `efBarrier` is what keeps the surrounding
    # allocator stores on the correct side of it, which is the entire point at a
    # `FREELIKE_BLOCK` (the free-list link must not sink past the request that
    # declares the block dead).
    #
    # AArch64 only for now: the sequence is written and tested there (`nimony n` on
    # linux/arm64). x86-64 has the same mechanism — `rol rdi,{3,13,61,51}` +
    # `xchg rbx,rbx`, args in rax — and wants the same row with `X64` added once
    # its lowering is written and run, exactly as `TraceTable` above is waiting on
    # its AArch64 half.
    IntrinsicRow(cls: icPortable, targets: {A64}, arity: 1,   # VgClientRequest
                 params: [ptRawPtr, ptNone, ptNone, ptNone, ptNone, ptNone],
                 roles: AllIn, ret: ptUIntW,
                 widths: {64'u8}, tie: -1,
                 effects: {efReads, efWrites, efBarrier}, uses: {}, defs: {}),
    # ── volatile ──
    # `W` stays unbound at the declaration exactly as the atomics' does: these are
    # generic over the cell type and the width is read off the pointee at the call
    # site. That is also the only width the access may use — a `volatileLoad` of a
    # 64-bit cell on a 32-bit target is two loads, which is two accesses, which is
    # not what was asked for. The back end refuses it rather than lowering it.
    IntrinsicRow(cls: icPortable, targets: {X64, A64, ThumbM, Rv32}, arity: 1,
                 params: VolLoad, roles: AllIn, ret: ptValW,   # VolatileLoad
                 widths: IntWidths, tie: -1, effects: VolRead, uses: {}, defs: {}),
    IntrinsicRow(cls: icPortable, targets: {X64, A64, ThumbM, Rv32}, arity: 2,
                 params: VolStore, roles: AllIn, ret: ptVoid,  # VolatileStore
                 widths: IntWidths, tie: -1, effects: VolWrite, uses: {}, defs: {}),
    # ── the reserved heap ──
    # `efPure`: both are constants the link fixed, so hoisting one out of a loop
    # or folding two into one is exactly right. Cortex-M only — every other target
    # here is hosted and gets its pages from an OS.
    IntrinsicRow(cls: icPortable, targets: {ThumbM}, arity: 0,   # HeapStart
                 params: NoOps, roles: AllIn, ret: ptRawPtr,
                 widths: {}, tie: -1, effects: {efPure}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPortable, targets: {ThumbM}, arity: 0,   # HeapSize
                 params: NoOps, roles: AllIn, ret: ptUIntW,
                 widths: {32'u8, 64'u8}, tie: -1, effects: {efPure}, uses: {}, defs: {}),
    # ── the region kept back from the startup code ──
    # `efPure` for the same reason as the heap rows: both are constants the link
    # fixed. What lives there is not pure, but these two only name the place.
    IntrinsicRow(cls: icPortable, targets: {ThumbM}, arity: 0,   # NoinitStart
                 params: NoOps, roles: AllIn, ret: ptRawPtr,
                 widths: {}, tie: -1, effects: {efPure}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPortable, targets: {ThumbM}, arity: 0,   # NoinitSize
                 params: NoOps, roles: AllIn, ret: ptUIntW,
                 widths: {32'u8, 64'u8}, tie: -1, effects: {efPure}, uses: {}, defs: {}),
    # ── the debugger trap ──
    # Everything a `bkpt` does is invisible from here: whether a debug agent is
    # attached, what it makes of r0, and — for the semihosting operations that
    # take a parameter block — which memory it reads or writes. So the effects are
    # the widest honest ones. They are what keeps the instruction where the body
    # put it: an `efPure` trap would be DCE's to delete, and one without
    # `efReads`/`efWrites` could have a store sunk past it, which for SYS_WRITE
    # means the agent transmits the buffer before it was filled.
    #
    # `defs` is empty: `bkpt` leaves NZCV alone. What it may change is r0, and no
    # column here can say that — see the enum comment.
    IntrinsicRow(cls: icPinned, targets: {ThumbM}, arity: 1,     # bkpt
                 params: Imm8, roles: AllIn, ret: ptVoid,
                 widths: {}, tie: -1, effects: {efReads, efWrites, efBarrier},
                 uses: {}, defs: {}),
    # Effects verbatim from `bkpt`, and for the identical reason: what a debug
    # agent does on the other side is invisible from here — whether one is
    # attached at all, what it makes of a0, and which memory it reads or writes
    # for the operations that take a parameter block. So it reads, it writes, and
    # nothing moves across it.
    IntrinsicRow(cls: icPinned, targets: {Rv32}, arity: 0,       # semihost
                 params: NoOps, roles: AllIn, ret: ptVoid,
                 widths: {}, tie: -1, effects: {efReads, efWrites, efBarrier},
                 uses: {}, defs: {}),
    # ── the kernel entry ──
    # Effects as wide as the two rows above, and for a stronger reason: a syscall
    # is every side effect there is. `efBarrier` is what keeps a store the kernel
    # is about to read from being sunk past it, and what stops `clone`'s child
    # from being reached by code hoisted across the instruction that created it.
    #
    # `defs` is empty, which is not the claim that flags survive — x86-64's
    # `syscall` also destroys rcx and r11, and no column here can say that
    # either. An `.assembler` body has no allocator to mislead: what the
    # instruction costs is the author's to know, the same way it is in the
    # asm block of any other language.
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 0,        # syscall
                 params: NoOps, roles: AllIn, ret: ptVoid,
                 widths: {}, tie: -1, effects: {efReads, efWrites, efBarrier},
                 uses: {}, defs: {}),
    # ── multi-word arithmetic. 64-bit only: a limb is a machine word, and a
    #    narrower carry chain is a bug rather than a feature.
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 2,        # adc
                 params: Bin, roles: InoutFirst, ret: ptVoid,
                 widths: {64'u8}, tie: -1, effects: {}, uses: {mfCF}, defs: AllArith),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 2,        # sbb
                 params: Bin, roles: InoutFirst, ret: ptVoid,
                 widths: {64'u8}, tie: -1, effects: {}, uses: {mfCF}, defs: AllArith),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 3,        # mul
                 params: MulShape, roles: MulRoles, ret: ptVoid,
                 widths: {64'u8}, tie: -1, effects: {}, uses: {}, defs: AllArith),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 2,        # imul
                 params: Bin, roles: InoutFirst, ret: ptVoid,
                 widths: {16'u8, 32'u8, 64'u8}, tie: -1, effects: {}, uses: {},
                 defs: AllArith),
    # ── conditional moves: `d = s` if the condition holds, else `d` is kept, so
    #    `d` is read and written. No branch, whatever the flag says.
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 2,        # cmovz
                 params: Bin, roles: InoutFirst, ret: ptVoid,
                 widths: {16'u8, 32'u8, 64'u8}, tie: -1, effects: {}, uses: {mfZF},
                 defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 2,        # cmovnz
                 params: Bin, roles: InoutFirst, ret: ptVoid,
                 widths: {16'u8, 32'u8, 64'u8}, tie: -1, effects: {}, uses: {mfZF},
                 defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 2,        # cmovc
                 params: Bin, roles: InoutFirst, ret: ptVoid,
                 widths: {16'u8, 32'u8, 64'u8}, tie: -1, effects: {}, uses: {mfCF},
                 defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 2,        # cmovnc
                 params: Bin, roles: InoutFirst, ret: ptVoid,
                 widths: {16'u8, 32'u8, 64'u8}, tie: -1, effects: {}, uses: {mfCF},
                 defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 2,        # cmovs
                 params: Bin, roles: InoutFirst, ret: ptVoid,
                 widths: {16'u8, 32'u8, 64'u8}, tie: -1, effects: {}, uses: {mfSF},
                 defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 2,        # cmovns
                 params: Bin, roles: InoutFirst, ret: ptVoid,
                 widths: {16'u8, 32'u8, 64'u8}, tie: -1, effects: {}, uses: {mfSF},
                 defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 2,        # cmovo
                 params: Bin, roles: InoutFirst, ret: ptVoid,
                 widths: {16'u8, 32'u8, 64'u8}, tie: -1, effects: {}, uses: {mfOF},
                 defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 2,        # cmovno
                 params: Bin, roles: InoutFirst, ret: ptVoid,
                 widths: {16'u8, 32'u8, 64'u8}, tie: -1, effects: {}, uses: {mfOF},
                 defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 2,        # cmova
                 params: Bin, roles: InoutFirst, ret: ptVoid,
                 widths: {16'u8, 32'u8, 64'u8}, tie: -1, effects: {}, uses: {mfCF, mfZF},
                 defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 2,        # cmovbe
                 params: Bin, roles: InoutFirst, ret: ptVoid,
                 widths: {16'u8, 32'u8, 64'u8}, tie: -1, effects: {}, uses: {mfCF, mfZF},
                 defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 2,        # cmovl
                 params: Bin, roles: InoutFirst, ret: ptVoid,
                 widths: {16'u8, 32'u8, 64'u8}, tie: -1, effects: {}, uses: {mfSF, mfOF},
                 defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 2,        # cmovge
                 params: Bin, roles: InoutFirst, ret: ptVoid,
                 widths: {16'u8, 32'u8, 64'u8}, tie: -1, effects: {}, uses: {mfSF, mfOF},
                 defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 2,        # cmovg
                 params: Bin, roles: InoutFirst, ret: ptVoid,
                 widths: {16'u8, 32'u8, 64'u8}, tie: -1, effects: {}, uses: {mfZF, mfSF, mfOF},
                 defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 2,        # cmovle
                 params: Bin, roles: InoutFirst, ret: ptVoid,
                 widths: {16'u8, 32'u8, 64'u8}, tie: -1, effects: {}, uses: {mfZF, mfSF, mfOF},
                 defs: {}),
    # ── Arm: carry chains, products and selects (see the enum) ──
    IntrinsicRow(cls: icPinned, targets: {A64}, arity: 2,             # adds3
                 params: Bin, roles: AllIn, ret: ptAnyIntW,
                 widths: {32'u8, 64'u8}, tie: -1, effects: {}, uses: {}, defs: Nzcv),
    IntrinsicRow(cls: icPinned, targets: {A64}, arity: 2,             # adcs3
                 params: Bin, roles: AllIn, ret: ptAnyIntW,
                 widths: {32'u8, 64'u8}, tie: -1, effects: {}, uses: {mfCF}, defs: Nzcv),
    IntrinsicRow(cls: icPinned, targets: {A64}, arity: 2,             # subs3
                 params: Bin, roles: AllIn, ret: ptAnyIntW,
                 widths: {32'u8, 64'u8}, tie: -1, effects: {}, uses: {}, defs: Nzcv),
    IntrinsicRow(cls: icPinned, targets: {A64}, arity: 2,             # sbcs3
                 params: Bin, roles: AllIn, ret: ptAnyIntW,
                 widths: {32'u8, 64'u8}, tie: -1, effects: {}, uses: {mfCF}, defs: Nzcv),
    IntrinsicRow(cls: icPinned, targets: {A64}, arity: 2,             # mul3
                 params: Bin, roles: AllIn, ret: ptAnyIntW,
                 widths: {32'u8, 64'u8}, tie: -1, effects: {efPure}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {A64}, arity: 2,             # umulh
                 params: Bin, roles: AllIn, ret: ptAnyIntW,
                 widths: {64'u8}, tie: -1, effects: {efPure}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {}, arity: 4,             # umull
                 params: MulLongShape, roles: UmullRoles, ret: ptVoid,
                 widths: {32'u8}, tie: -1, effects: {}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {}, arity: 4,             # umlal
                 params: MulLongShape, roles: UmlalRoles, ret: ptVoid,
                 widths: {32'u8}, tie: -1, effects: {}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {}, arity: 2,             # bic3
                 params: Bin, roles: AllIn, ret: ptAnyIntW,
                 widths: {32'u8, 64'u8}, tie: -1, effects: {efPure}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {A64}, arity: 2,             # cseleq
                 params: Bin, roles: AllIn, ret: ptAnyIntW,
                 widths: {32'u8, 64'u8}, tie: -1, effects: {}, uses: {mfZF}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {A64}, arity: 2,             # cselne
                 params: Bin, roles: AllIn, ret: ptAnyIntW,
                 widths: {32'u8, 64'u8}, tie: -1, effects: {}, uses: {mfZF}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {A64}, arity: 2,             # csellt
                 params: Bin, roles: AllIn, ret: ptAnyIntW,
                 widths: {32'u8, 64'u8}, tie: -1, effects: {}, uses: {mfSF, mfOF}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {A64}, arity: 2,             # cselle
                 params: Bin, roles: AllIn, ret: ptAnyIntW,
                 widths: {32'u8, 64'u8}, tie: -1, effects: {}, uses: {mfZF, mfSF, mfOF}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {A64}, arity: 2,             # cselgt
                 params: Bin, roles: AllIn, ret: ptAnyIntW,
                 widths: {32'u8, 64'u8}, tie: -1, effects: {}, uses: {mfZF, mfSF, mfOF}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {A64}, arity: 2,             # cselge
                 params: Bin, roles: AllIn, ret: ptAnyIntW,
                 widths: {32'u8, 64'u8}, tie: -1, effects: {}, uses: {mfSF, mfOF}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {A64}, arity: 2,             # csello
                 params: Bin, roles: AllIn, ret: ptAnyIntW,
                 widths: {32'u8, 64'u8}, tie: -1, effects: {}, uses: {mfCF}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {A64}, arity: 2,             # csells
                 params: Bin, roles: AllIn, ret: ptAnyIntW,
                 widths: {32'u8, 64'u8}, tie: -1, effects: {}, uses: {mfCF, mfZF}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {A64}, arity: 2,             # cselhi
                 params: Bin, roles: AllIn, ret: ptAnyIntW,
                 widths: {32'u8, 64'u8}, tie: -1, effects: {}, uses: {mfCF, mfZF}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {A64}, arity: 2,             # cselhs
                 params: Bin, roles: AllIn, ret: ptAnyIntW,
                 widths: {32'u8, 64'u8}, tie: -1, effects: {}, uses: {mfCF}, defs: {}),
    # ── block memory operations ──
    IntrinsicRow(cls: icPortable, targets: {X64, A64, ThumbM, Rv32}, arity: 2,  # zeroMemIns
                 params: MemZero, roles: MemOut, ret: ptVoid,
                 widths: {}, tie: -1, effects: {efWrites}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPortable, targets: {X64, A64, ThumbM, Rv32}, arity: 3,  # copyMemIns
                 params: MemBin, roles: MemOut, ret: ptVoid,
                 widths: {}, tie: -1, effects: {efReads, efWrites}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPortable, targets: {X64, A64, ThumbM, Rv32}, arity: 3,  # cmpMemIns
                 params: MemBin, roles: AllIn, ret: ptInt32,
                 widths: {}, tie: -1, effects: {efReads}, uses: {}, defs: {}),
    # ── floating point ──
    IntrinsicRow(cls: icPortable, targets: {X64, A64}, arity: 1,   # Sqrt
                 params: FUn, roles: AllIn, ret: ptFloatW,
                 widths: {32'u8, 64'u8}, tie: -1, effects: {efPure}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPortable, targets: {X64, A64}, arity: 1,   # Floor
                 params: FUn, roles: AllIn, ret: ptFloatW,
                 widths: {32'u8, 64'u8}, tie: -1, effects: {efPure}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPortable, targets: {X64, A64}, arity: 1,   # Ceil
                 params: FUn, roles: AllIn, ret: ptFloatW,
                 widths: {32'u8, 64'u8}, tie: -1, effects: {efPure}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPortable, targets: {X64, A64}, arity: 1,   # Trunc
                 params: FUn, roles: AllIn, ret: ptFloatW,
                 widths: {32'u8, 64'u8}, tie: -1, effects: {efPure}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPortable, targets: {A64}, arity: 1,   # Round
                 params: FUn, roles: AllIn, ret: ptFloatW,
                 widths: {32'u8, 64'u8}, tie: -1, effects: {efPure}, uses: {}, defs: {}),
    # ── x86-64 system instructions ──
    # The plain nullary ones: one instruction, no operand, legal in compiled code.
    # `iretq` and `lretq` belong with the fixed-register rows below — they pop the
    # stack the allocator thinks it owns.
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 0,        # cli
                 params: NoOps, roles: AllIn, ret: ptVoid,
                 widths: {}, tie: -1, effects: SysEff, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 0,        # sti
                 params: NoOps, roles: AllIn, ret: ptVoid,
                 widths: {}, tie: -1, effects: SysEff, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 0,        # hlt
                 params: NoOps, roles: AllIn, ret: ptVoid,
                 widths: {}, tie: -1, effects: SysEff, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 0,        # int3
                 params: NoOps, roles: AllIn, ret: ptVoid,
                 widths: {}, tie: -1, effects: SysEff, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 0,        # ud2
                 params: NoOps, roles: AllIn, ret: ptVoid,
                 widths: {}, tie: -1, effects: SysEff, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 0,        # swapgs
                 params: NoOps, roles: AllIn, ret: ptVoid,
                 widths: {}, tie: -1, effects: SysEff, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 0,        # iretq
                 params: NoOps, roles: AllIn, ret: ptVoid,
                 widths: {}, tie: -1, effects: SysFixedEff, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 0,        # lretq
                 params: NoOps, roles: AllIn, ret: ptVoid,
                 widths: {}, tie: -1, effects: SysFixedEff, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 0,        # pushfq
                 params: NoOps, roles: AllIn, ret: ptVoid,
                 widths: {}, tie: -1, effects: SysFixedEff, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 0,        # popfq
                 params: NoOps, roles: AllIn, ret: ptVoid,
                 widths: {}, tie: -1, effects: SysFixedEff, uses: {}, defs: {}),
    # `push`/`pop` move RSP under a frame whose slots are addressed from it, so
    # they are for a `{.naked.}` `{.assembler.}` body, which has no slots: reloading
    # CS after `lgdt` is `pop(ret); push(sel); push(ret); lretq()`.
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 1,        # push
                 params: Un, roles: AllIn, ret: ptVoid,
                 widths: {64'u8}, tie: -1, effects: SysFixedEff, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 1,        # pop
                 params: Un, roles: MemOut, ret: ptVoid,
                 widths: {64'u8}, tie: -1, effects: SysFixedEff, uses: {}, defs: {}),
    # The fixed-register ones: the operands are where the opcode says, and the
    # `{.assembler.}` body that uses one pins its locals there.
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 0,        # cpuid
                 params: NoOps, roles: AllIn, ret: ptVoid,
                 widths: {}, tie: -1, effects: SysFixedEff, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 0,        # rdtsc
                 params: NoOps, roles: AllIn, ret: ptVoid,
                 widths: {}, tie: -1, effects: SysFixedEff, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 0,        # rdmsr
                 params: NoOps, roles: AllIn, ret: ptVoid,
                 widths: {}, tie: -1, effects: SysFixedEff, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 0,        # wrmsr
                 params: NoOps, roles: AllIn, ret: ptVoid,
                 widths: {}, tie: -1, effects: SysFixedEff, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 0,        # xgetbv
                 params: NoOps, roles: AllIn, ret: ptVoid,
                 widths: {}, tie: -1, effects: SysFixedEff, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 0,        # xsetbv
                 params: NoOps, roles: AllIn, ret: ptVoid,
                 widths: {}, tie: -1, effects: SysFixedEff, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 0,        # in8
                 params: NoOps, roles: AllIn, ret: ptVoid,
                 widths: {}, tie: -1, effects: SysFixedEff, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 0,        # in16
                 params: NoOps, roles: AllIn, ret: ptVoid,
                 widths: {}, tie: -1, effects: SysFixedEff, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 0,        # in32
                 params: NoOps, roles: AllIn, ret: ptVoid,
                 widths: {}, tie: -1, effects: SysFixedEff, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 0,        # out8
                 params: NoOps, roles: AllIn, ret: ptVoid,
                 widths: {}, tie: -1, effects: SysFixedEff, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 0,        # out16
                 params: NoOps, roles: AllIn, ret: ptVoid,
                 widths: {}, tie: -1, effects: SysFixedEff, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 0,        # out32
                 params: NoOps, roles: AllIn, ret: ptVoid,
                 widths: {}, tie: -1, effects: SysFixedEff, uses: {}, defs: {}),
    # Ordinary operands: a pointer to a descriptor, a selector, a page.
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 1,        # lgdt
                 params: PtrOp, roles: AllIn, ret: ptVoid,
                 widths: {}, tie: -1, effects: SysEff, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 1,        # lidt
                 params: PtrOp, roles: AllIn, ret: ptVoid,
                 widths: {}, tie: -1, effects: SysEff, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 1,        # ltr
                 params: Un, roles: AllIn, ret: ptVoid,
                 widths: {16'u8}, tie: -1, effects: SysEff, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 1,        # invlpg
                 params: PtrOp, roles: AllIn, ret: ptVoid,
                 widths: {}, tie: -1, effects: SysEff, uses: {}, defs: {}),
    # The x87/SSE register state, to and from the 512-byte area the pointer
    # names (64-bit forms: rip and the operand pointers are 64 bits wide). A
    # kernel saves a thread's with one and loads the next thread's with the
    # other.
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 1,        # fxsave
                 params: PtrOp, roles: AllIn, ret: ptVoid,
                 widths: {}, tie: -1, effects: SysEff, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 1,        # fxrstor
                 params: PtrOp, roles: AllIn, ret: ptVoid,
                 widths: {}, tie: -1, effects: SysEff, uses: {}, defs: {}),
    # Control registers: one row per register, because which one is part of the
    # encoding and not an operand. A read is not `efPure` — CR2 changes on every
    # page fault and CR3 on every address-space switch, so two reads are not one.
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 0,        # rdcr0
                 params: NoOps, roles: AllIn, ret: ptUIntW,
                 widths: {64'u8}, tie: -1, effects: {efReads, efBarrier}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 0,        # rdcr2
                 params: NoOps, roles: AllIn, ret: ptUIntW,
                 widths: {64'u8}, tie: -1, effects: {efReads, efBarrier}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 0,        # rdcr3
                 params: NoOps, roles: AllIn, ret: ptUIntW,
                 widths: {64'u8}, tie: -1, effects: {efReads, efBarrier}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 0,        # rdcr4
                 params: NoOps, roles: AllIn, ret: ptUIntW,
                 widths: {64'u8}, tie: -1, effects: {efReads, efBarrier}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 0,        # rdcr8
                 params: NoOps, roles: AllIn, ret: ptUIntW,
                 widths: {64'u8}, tie: -1, effects: {efReads, efBarrier}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 1,        # wrcr0
                 params: Un, roles: AllIn, ret: ptVoid,
                 widths: {64'u8}, tie: -1, effects: SysEff, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 1,        # wrcr3
                 params: Un, roles: AllIn, ret: ptVoid,
                 widths: {64'u8}, tie: -1, effects: SysEff, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 1,        # wrcr4
                 params: Un, roles: AllIn, ret: ptVoid,
                 widths: {64'u8}, tie: -1, effects: SysEff, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 1,        # wrcr8
                 params: Un, roles: AllIn, ret: ptVoid,
                 widths: {64'u8}, tie: -1, effects: SysEff, uses: {}, defs: {}),
    # Segment selectors. In long mode DS/ES are ignored but SS is not: `iretq`
    # reloads it from the descriptor it names, so after a new GDT it must be valid.
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 1,        # wrds
                 params: Un, roles: AllIn, ret: ptVoid,
                 widths: {16'u8}, tie: -1, effects: SysEff, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 1,        # wres
                 params: Un, roles: AllIn, ret: ptVoid,
                 widths: {16'u8}, tie: -1, effects: SysEff, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 1,        # wrss
                 params: Un, roles: AllIn, ret: ptVoid,
                 widths: {16'u8}, tie: -1, effects: SysEff, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 1,        # wrfs
                 params: Un, roles: AllIn, ret: ptVoid,
                 widths: {16'u8}, tie: -1, effects: SysEff, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 1,        # wrgs
                 params: Un, roles: AllIn, ret: ptVoid,
                 widths: {16'u8}, tie: -1, effects: SysEff, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 0,        # vmrun
                 params: NoOps, roles: AllIn, ret: ptVoid,
                 widths: {}, tie: -1, effects: SysFixedEff, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 0,        # vmload
                 params: NoOps, roles: AllIn, ret: ptVoid,
                 widths: {}, tie: -1, effects: SysFixedEff, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 0,        # vmsave
                 params: NoOps, roles: AllIn, ret: ptVoid,
                 widths: {}, tie: -1, effects: SysFixedEff, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 0,        # clgi
                 params: NoOps, roles: AllIn, ret: ptVoid,
                 widths: {}, tie: -1, effects: SysEff, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 0,        # stgi
                 params: NoOps, roles: AllIn, ret: ptVoid,
                 widths: {}, tie: -1, effects: SysEff, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 0,        # invlpga
                 params: NoOps, roles: AllIn, ret: ptVoid,
                 widths: {}, tie: -1, effects: SysFixedEff, uses: {}, defs: {}),
    # `efPure`, as for `TraceTable`: the address of a cell the image owns. What is
    # IN the cell is written once, by the entry stub, before any Nimony code runs.
    IntrinsicRow(cls: icPortable, targets: {X64}, arity: 0,       # EfiArgs
                 params: NoOps, roles: AllIn, ret: ptRawPtr,
                 widths: {}, tie: -1, effects: {efPure}, uses: {}, defs: {}),

    # ── pinned atomic fragments ────────────────────────────────────────────
    IntrinsicRow(cls: icPinned, targets: {A64}, arity: 1,          # ldaxr
                 params: PtrUn, roles: AllIn, ret: ptValW,
                 widths: {8'u8, 16'u8, 32'u8, 64'u8}, tie: -1, effects: {}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {A64}, arity: 2,          # stlxr
                 params: ValPtr, roles: AllIn, ret: ptAnyIntW,
                 widths: {8'u8, 16'u8, 32'u8, 64'u8}, tie: -1, effects: {}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {A64}, arity: 1,          # ldar
                 params: PtrUn, roles: AllIn, ret: ptValW,
                 widths: {8'u8, 16'u8, 32'u8, 64'u8}, tie: -1, effects: {}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {A64}, arity: 2,          # stlr
                 params: ValPtr, roles: AllIn, ret: ptVoid,
                 widths: {8'u8, 16'u8, 32'u8, 64'u8}, tie: -1, effects: {}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {ThumbM}, arity: 1,       # ldrex
                 params: PtrUn, roles: AllIn, ret: ptValW,
                 widths: {8'u8, 16'u8, 32'u8}, tie: -1, effects: {}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {ThumbM}, arity: 2,       # strex
                 params: ValPtr, roles: AllIn, ret: ptAnyIntW,
                 widths: {8'u8, 16'u8, 32'u8}, tie: -1, effects: {}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {Rv32}, arity: 1,         # lrw
                 params: PtrUn, roles: AllIn, ret: ptValW,
                 widths: {32'u8}, tie: -1, effects: {}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {Rv32}, arity: 2,         # scw
                 params: ValPtr, roles: AllIn, ret: ptAnyIntW,
                 widths: {32'u8}, tie: -1, effects: {}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 2,          # xadd
                 params: ValPtr, roles: InoutFirst, ret: ptValW,
                 widths: {8'u8, 16'u8, 32'u8, 64'u8}, tie: 0, effects: {}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 3,          # cmpxchg
                 params: CmpXchgShape, roles: [roInout, roIn, roIn, roIn, roIn, roIn],
                 ret: ptVoid,
                 widths: {8'u8, 16'u8, 32'u8, 64'u8}, tie: -1, effects: {},
                 uses: {}, defs: AllArith),
    IntrinsicRow(cls: icPinned, targets: {A64, ThumbM, Rv32}, arity: 0,  # dmb
                 params: NoOps, roles: AllIn, ret: ptVoid,
                 widths: {}, tie: -1, effects: {}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 0,          # mfence
                 params: NoOps, roles: AllIn, ret: ptVoid,
                 widths: {}, tie: -1, effects: {}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {X64}, arity: 0,          # pause
                 params: NoOps, roles: AllIn, ret: ptVoid,
                 widths: {}, tie: -1, effects: {}, uses: {}, defs: {}),
    IntrinsicRow(cls: icPinned, targets: {A64, ThumbM, Rv32}, arity: 0,  # yield
                 params: NoOps, roles: AllIn, ret: ptVoid,
                 widths: {}, tie: -1, effects: {}, uses: {}, defs: {})
  ]

const LastIntrinsicOp* = YieldOp
  ## The final row. Spelled out rather than `high(IntrinsicOp)` because this file
  ## is also compiled by nimony (it bootstraps `nimsem`), which has no iteration
  ## over an enum *type* — hence the ordinal loop below too.

func intrinsicOpByName*(name: string; cls: IntrinsicClass): IntrinsicOp =
  ## Resolve a pragma argument to its row. The class is part of the key: the
  ## portable `Bswap` and the x86 instruction `bswap` are different rows, and
  ## `{.instruction: "Bswap".}` must not silently mean the portable one.
  result = NoIntrinsicOp
  for i in 1 .. ord(LastIntrinsicOp):
    let op = IntrinsicOp(i)
    if IntrinsicNames[op] == name and IntrinsicRows[op].cls == cls:
      return op

func builtinWrapper*(name: string): string =
  ## The Nim wrapper a GCC bit builtin name forwards to, or "".
  ## The frontend tags `importc` decls with these names with the wrapper's
  ## name, so hexer rewrites calls to the definition in
  ## `system/countbits_impl` and no backend ever sees a C builtin name.
  result = case name
    of "__builtin_popcount": "bitPopcount32"
    of "__builtin_popcountll": "bitPopcount64"
    of "__builtin_clz": "bitClz32"
    of "__builtin_clzll": "bitClz64"
    of "__builtin_ctz": "bitCtz32"
    of "__builtin_ctzll": "bitCtz64"
    of "__builtin_bswap16": "bitBswap16"
    of "__builtin_bswap32": "bitBswap32"
    of "__builtin_bswap64": "bitBswap64"
    else: ""

func isBitBuiltinWrapper*(name: string): bool =
  ## Is `name` one of the wrapper names `builtinWrapper` returns?
  result = name in ["bitPopcount32", "bitPopcount64", "bitClz32", "bitClz64",
                    "bitCtz32", "bitCtz64", "bitBswap16", "bitBswap32",
                    "bitBswap64"]

func isFlagRead*(r: IntrinsicRow): bool {.inline.} =
  ## A row whose value is a machine flag rather than a register: `bool` result,
  ## no operands, and a `uses` naming the bit. Such a value cannot be stored,
  ## passed or returned — the instruction that would materialise it (`setcc`) is
  ## itself a flag reader, and anything emitted between the definition and the
  ## read may have clobbered the bit. v1 therefore allows it in exactly one
  ## place: an `if` condition. See `doc/intrinsics.md` §6.
  r.ret == ptBool and r.uses != {}

func inoutOperand*(r: IntrinsicRow): int =
  ## The index of the row's `inout` operand, or -1. Such a row has no result: it
  ## writes through that operand, which is spelled `var` in the declaration and
  ## arrives as `(haddr d)` at the call site.
  result = -1
  for i in 0 ..< r.arity:
    if r.roles[i] == roInout: return i

func isFlagValue*(r: IntrinsicRow): bool {.inline.} =
  ## A row with a value that also defines flags, as a separate instruction from
  ## its non-flag-setting twin: Arm's `adds`/`subs`. The value alone is `+`; the
  ## row exists for the flags, which only an `{.assembler.}` body can read.
  r.ret notin {ptVoid, ptNone} and r.defs != {} and r.inoutOperand < 0

func isAssemblerOnly*(r: IntrinsicRow): bool =
  ## A row no compiled code may contain: it reads a flag (`adc`, `cmovz`), so
  ## nothing may run between the instruction that set the flag and this one, it
  ## exists only to set flags alongside a value (`adds3`), or it writes a result
  ## no signature can place (`mul`'s high half, `umull`'s pair, `umlal`'s
  ## accumulator pair), or it reads or writes a register no operand names
  ## (`efFixedRegs`). Only an `{.assembler.}` body, where no instruction is ever
  ## inserted and every location is declared, can use it.
  if r.uses != {} or r.isFlagValue: return true
  # A row that touches registers no operand names (`cpuid`, `in8`, `push`): the
  # allocator would keep a live value in one of them.
  if efFixedRegs in r.effects: return true
  var written = 0
  for i in 0 ..< r.arity:
    # A `ptLoc` destination (`zeroMemIns`, `copyMemIns`) is a location the op
    # writes, not a second register result.
    if r.roles[i] == roOut and r.params[i] != ptLoc: return true
    if r.roles[i] == roInout: inc written
  # two results (`umlal`'s register pair) are more than the allocator's
  # one-tied-operand model can place
  result = written > 1

func isFlagWrite*(r: IntrinsicRow): bool {.inline.} =
  ## A row whose only output is flags (`cmp`, `test`): it must be a statement,
  ## since there is no value to bind, and it must not be deleted for having none.
  ## The `inout` exclusion matters: `add` is also void and also sets every flag,
  ## but its result goes to a register, so it is an ordinary instruction that
  ## happens to define flags — not a flag instruction.
  r.ret == ptVoid and r.defs != {} and r.inoutOperand < 0

const IgnoredPats* = {ptMemOrder, ptWeak, ptLaneBits, ptImmLit}
  ## Operand patterns the back ends do not evaluate into a register. See
  ## `evaluatedOperands`. (`ptLaneBits` is still read — as a literal, at the
  ## call site — it just never needs a register.)

func evaluatedOperands*(r: IntrinsicRow): int =
  ## How many leading operands a back end must actually evaluate. Everything past
  ## them is a compile-time knob v1 ignores — the memory orders, and
  ## `AtomicCompareExchange`'s `weak` — and evaluating one is not merely wasted
  ## work: `__ATOMIC_SEQ_CST` and its siblings are `importc` globals with no
  ## definition in a C-runtime-free native program, so a load of one would not
  ## link. Every row is arranged so the ignored operands are the trailing ones,
  ## which is what lets a count stand in for a per-operand test.
  ##
  ## The C back end is the exception and evaluates all of them: it hands the
  ## arguments straight to the real `__atomic_*` builtin, which does read them.
  result = r.arity
  while result > 0 and r.params[result-1] in IgnoredPats: dec result

func isVoidResult*(r: IntrinsicRow): bool {.inline.} =
  ## A row that yields no value and writes no declared operand: `AtomicStore`,
  ## `AtomicClear`, the fences. Distinct from both neighbours — a flag row's output
  ## is the flags (`isFlagWrite`) and a two-address row's goes back through operand
  ## 0 (`inoutOperand`), while here there is nothing to read afterwards at all. The
  ## whole content is in `effects`, and it is `effects` that keeps such a row alive.
  ## The back ends need this to know not to home a result register for the node.
  r.ret == ptVoid and r.defs == {} and r.inoutOperand < 0

func isMachineQuery*(op: IntrinsicOp): bool {.inline.} =
  ## A row that reads a machine or link-time fact instead of computing on
  ## operands: no sources, a register result, and a lowering that is one
  ## instruction with nothing to place. The back ends need the distinction
  ## because every other zero-operand row with a result is a flag read, whose
  ## result cannot be materialised at all — these produce an ordinary register
  ## value. The control-register reads (`rdcr3`) are the same shape.
  op in {StackPointerOp, TraceTableOp, TlsSizeOp, EfiArgsOp} or
    (ord(op) >= ord(Rdcr0Op) and ord(op) <= ord(Rdcr8Op))

proc isSysOperandRow*(op: IntrinsicOp): bool {.inline.} =
  ## An x86-64 system row with ONE register or pointer operand and no result:
  ## `lgdt`, `lidt`, `ltr`, `invlpg`, `fxsave`, `fxrstor`, `wrcrN`, `wrds` …
  ## `wrgs`, and `push`. The
  ## back ends lower them alike — the operand in a register, the opcode over it
  ## (through `(mem …)` for the pointer ones).
  op == PushOp or (ord(op) >= ord(LgdtOp) and ord(op) <= ord(FxrstorOp)) or
    (ord(op) >= ord(Wrcr0Op) and ord(op) <= ord(WrgsOp))

func isNullaryVoid*(r: IntrinsicRow): bool {.inline.} =
  ## A row with no operands and no output of any kind: `CpuRelax`. The back ends
  ## need it named because their operand machinery is written around
  ## `argCurs[0]` existing — `isMachineQuery` is the same shape with a register
  ## result and gets the same early exit for the same reason. Everything such a
  ## row does is in `effects`, so the lowering is "emit the opcode, bind
  ## nothing".
  r.arity == 0 and r.isVoidResult

func isAtomic*(op: IntrinsicOp): bool {.inline.} =
  ## An atomic row. The back ends lower these as a self-contained instruction
  ## sequence rather than a transliteration, so they branch on this once instead of
  ## listing the opcodes at every site.
  ord(op) >= ord(AtomicLoadOp) and ord(op) <= ord(AtomicSignalFenceOp)

func hasInoutOperand*(r: IntrinsicRow): bool =
  ## A row the `d = ins(x)` spelling cannot express — it needs `ins(var d, x)`,
  ## which v1 rejects at the declaration rather than lowering half-way.
  result = false
  for i in 0 ..< r.arity:
    if r.roles[i] == roInout: return true

func isMemOp*(op: IntrinsicOp): bool {.inline.} =
  ## `zeroMemIns`/`copyMemIns`/`cmpMemIns`. Their operands are locations
  ## (`ptLoc`) and the byte count is optional (`ptOptSize`); the C back end
  ## spells them `__builtin_memset(&d, 0, n)` & co.
  ord(op) >= ord(ZeroMemOp) and ord(op) <= ord(CmpMemOp)

func memLocOperands*(op: IntrinsicOp): int {.inline.} =
  ## How many leading operands of a block-memory row are locations: the size, if
  ## any, follows them.
  if op == ZeroMemOp: 1 else: 2

func isFloatUnary*(op: IntrinsicOp): bool {.inline.} =
  ## A float-to-float row of one operand in the operand's own format: `Sqrt`
  ## and the rounding rows. The back ends lower them alike — the operand is
  ## produced into the result register and the instruction runs in place.
  ord(op) >= ord(SqrtOp) and ord(op) <= ord(RoundOp)

func isVolatile*(op: IntrinsicOp): bool {.inline.} =
  ## A volatile access. Two of them may not be reordered against each other, may
  ## not be merged, and may not be deleted — a rule about the pair, so it cannot
  ## live in either row's `effects` and is enforced where ordering is decided.
  op == VolatileLoadOp or op == VolatileStoreOp
