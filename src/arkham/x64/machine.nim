#
#           Arkham — x86-64 / System V backend machine model
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#

## x86-64 / System V (Linux) backend register model: the shared register slots
## (`machinedesc.Reg`) reinterpreted as the x86-64 GPRs, the `regName` shim that
## renders them to AT&T-less x86 spellings, and the `x64Machine` description fed
## to the (arch-neutral) register allocator. x86-64 has 16 GPRs, so it uses only
## the low 16 `Reg` slots; the slot↔hardware mapping follows the ModRM encoding
## order (R0=rax, R1=rcx, …, R7=rdi, R8..R15=r8..r15).

import ../core/machinedesc

const
  RAX* = R0
  RCX* = R1
  RDX* = R2
  RBX* = R3
  RSP* = R4
  RBP* = R5
  RSI* = R6
  RDI* = R7
  # R8..R15 are the slots of the same name.

proc x64RegName*(r: Reg): string =
  case r
  of R0: "rax"
  of R1: "rcx"
  of R2: "rdx"
  of R3: "rbx"
  of R4: "rsp"
  of R5: "rbp"
  of R6: "rsi"
  of R7: "rdi"
  of R8: "r8"
  of R9: "r9"
  of R10: "r10"
  of R11: "r11"
  of R12: "r12"
  of R13: "r13"
  of R14: "r14"
  of R15: "r15"
  of SP: "rsp"
  else: "<noreg>"

const
  ## The GPRs a SysV call clobbers — the caller-saved volatiles arkham manages
  ## (rax + the arg registers + r10/r11). Emitted as the proc's `(clobber …)`.
  x64ClobbersGpr* = [RAX, RDI, RSI, RDX, RCX, R8, R9, R10, R11]

let
  ## System V AMD64 calling convention, as the arch-neutral allocator needs it.
  ##  * integer args:   rdi, rsi, rdx, rcx, r8, r9
  ##  * integer return: rax
  ##  * callee-saved:   rbx, r12–r15 (rbp/rsp reserved for the frame)
  ##  * volatile scratch arkham manages: r10, r11 (the non-arg caller-saved GPRs;
  ##    rax + the arg registers are reserved for return/argument shuffling, as on
  ##    AArch64 where x0–x7 are kept out of the temp pool)
  ##  * float: xmm0–7 args/return (unused by the v0 scalar path)
  x64Machine* = MachineDesc(
    arch: X86,
    intRetReg: RAX,
    floatRetReg: F0,
    divRemReg: RDX,                  # idiv clobbers rdx (remainder / sign-extend high half)
    shiftCountReg: RCX,              # x86 variable shift count must be in cl (rcx)
    intArgRegs: @[RDI, RSI, RDX, RCX, R8, R9],
    floatArgRegs: @[F0, F1, F2, F3, F4, F5, F6, F7],
    intTempRegs: @[R10],             # R11 is RESERVED as the staging bridge (see
                                     # StagingCandidates): an always-free caller-saved
                                     # GPR the emitter can grab to make mem←mem / spilled
                                     # value-position produce-into total, so the allocator's
                                     # `etmp` fallback is always emittable.
    stagingBridgeReg: R11,
    intLocalTempRegs: @[RDI, RSI, R8, R9],  # volatile homes a CALL-FREE local may use once the 5
                                     # callee-saved regs are exhausted (the analyser's `AllRegs`
                                     # interval test guarantees no call in the range, so these
                                     # caller-saved regs are not clobbered). Restricted to the arg
                                     # registers with NO fixed instruction role: rdx (idiv), rcx
                                     # (shift count), rax (return/mul/div), r10/r11 (emitter staging
                                     # + bridge) all have non-call uses and stay OUT. A persistent
                                     # leaf-param home in one of these is excluded in `allocParams`;
                                     # `pickStagingScratch` already routes staging around a live
                                     # local/param home (`regHoldsLiveLocal`).
    intCalleeSaved: @[RBX, R12, R13, R14, R15, RBP],
                                     # RBP last: arkham never sets up an rbp frame, so it is
                                     # a genuine 6th callee-saved home — but only reached
                                     # under full pressure, so the 5 ABI-conventional homes
                                     # keep their familiar assignments.
    withheldBound: 3,                # with r10 and r11: an address (base, index, stride
                                     # scratch), the value and one of the enclosing step
    floatTempRegs: @[F8, F9],        # Never a local's home, like r10: with the bridge F15
                                     # (FloatStagingBridge, the SIMD twin of r11) a vector
                                     # row always finds a result and two scratches.
    floatLocalTempRegs: @[F2, F3, F4, F5, F6, F7, F14, F13, F12, F11, F10],
                                     # SysV has NO callee-saved xmm, so without these
                                     # every float local is a stack slot. A call-free
                                     # local may live in an argument register exactly as
                                     # `intLocalTempRegs` allows for GPRs; xmm0/xmm1 stay
                                     # out because they are the (pair) RETURN registers,
                                     # the role rax/rdx have on the integer side. Scalars
                                     # are homed from the front, vectors from the back;
                                     # one past the argument registers that homes nothing
                                     # serves as a temp too (`pickFTempReg`).
    floatCalleeSaved: @[],
    intCalleeSavedSet: {RBX, R12, R13, R14, R15, RBP},
    floatCalleeSavedSet: {},
    aggrByRefThreshold: 16,
    # ── roles ── x86-64 has none of these: the `call` pushes the return address
    # (no link register), arkham establishes no rbp frame, an indirect result is
    # a hidden FIRST argument rather than a register off the file, and the
    # emitter's always-free scratch is the single `stagingBridgeReg` above rather
    # than a withheld set. Stated rather than defaulted: `Reg`'s zero value is
    # `R0` — rax — so an omitted role would silently name a register in use.
    linkReg: NoReg,
    framePtrReg: NoReg,
    indirectResultReg: NoReg,
    produceBridge: NoReg,
    bridgeRegs: @[],
    floatBridgeReg: NoFReg,
    memIntrinScratch: [NoReg, NoReg, NoReg], # the inline memcpy/memset lowering is
                                     # `risc/`-only; x86-64 uses `rep movs`. [R3, R4,
                                     # R5] here would name rbx/rsp/rbp.
    caps: {CondSelect, TailCall, Float64, SubwordExtend, RegOffsetMem,
           PcRelGlobalFold, TwoAddrForms, AllFlagBranches},
                                     # `PcRelGlobalFold` is read (`globalIsGvarSlot`,
                                     # via `globalFoldsIntoAccess`); the rest predate
                                     # the seam and say what is true of the x86-64
                                     # vocabulary rather than what any branch reads.
                                     # No AcqRelExclusives: x86 orders through the
                                     # `lock` prefix, not an LL/SC pair.
    frameStyle: PushFrame,
    immStyle: X86Imm32,
    gprRangeText: "`rax`..`r15`",
    targetName: "x86-64",
    abiFloatCalleeSaved: @[],
    abiCalleeSaved: @[RBX, R12, R13, R14, R15, RBP],
    intCallerSavedSet: {RAX, RDI, RSI, RDX, RCX, R8, R9, R10, R11},
    convClobbersGpr: @x64ClobbersGpr)

const
  WinShadowSpace* = 32
    ## Win64 requires the caller to reserve 32 bytes below the return address that
    ## the callee may spill its four register arguments into — present whether or
    ## not the callee has four parameters, and NOT part of the stack-argument area.
    ## So the 5th argument sits at `[rsp+32]`, not `[rsp+0]`. nifasm adds this base
    ## to an `(arg …)` offset of an extern call and reserves it in the frame; the
    ## constant is repeated there (`WinShadowSpace` in `assembler.nim`) because the
    ## two tools share no module.

  ## The Win64 calling convention, as the ABI planner (`abi.planCall`) consumes it —
  ## used ONLY to classify the arguments of a call to an `importc`'d Windows API, the
  ## sole foreign boundary of an otherwise self-contained image. Everything arkham
  ## generates on BOTH sides of a call keeps `x64Machine`'s SysV assignment, which is
  ## a valid private convention here: the Win64 callee-saved set (rbx, rbp, rdi, rsi,
  ## r12–r15) CONTAINS SysV's (rbx, r12–r15), so a value arkham parks across a call to
  ## kernel32 survives, and rdi/rsi — volatile under SysV, preserved under Win64 — are
  ## only ever homes for call-free locals.
  ##
  ## Only the argument registers differ from `x64Machine`; the temp/callee-saved pools
  ## describe the CALLER's own register file and are unchanged. Aggregate and float
  ## arguments are rejected by `emitWinExtproc` rather than modelled: Win64 passes an
  ## aggregate in a register only at size 1/2/4/8 (by reference otherwise — not the
  ## `> threshold` rule `planCall` implements) and indexes an SSE argument register
  ## POSITIONALLY, skipping the GPR of the same position. No Windows API arkham binds
  ## takes either.
let
  win64Machine* = MachineDesc(
    arch: X86,
    intRetReg: RAX,
    floatRetReg: F0,
    divRemReg: RDX,
    shiftCountReg: RCX,
    intArgRegs: @[RCX, RDX, R8, R9],
    floatArgRegs: @[F0, F1, F2, F3],
    intTempRegs: @[R10],
    stagingBridgeReg: R11,
    intLocalTempRegs: @[RDI, RSI, R8, R9],
    intCalleeSaved: @[RBX, R12, R13, R14, R15, RBP],
    withheldBound: 3,                # with r10 and r11: an address (base, index, stride
                                     # scratch), the value and one of the enclosing step
    floatTempRegs: @[F8, F9],
    floatLocalTempRegs: @[F2, F3, F4, F5, F14, F13, F12, F11, F10],
                                     # Win64: xmm0-3 args, xmm4-5 volatile
    floatCalleeSaved: @[],
    intCalleeSavedSet: {RBX, R12, R13, R14, R15, RBP},
    floatCalleeSavedSet: {},
    aggrByRefThreshold: 8,
    positionalArgs: true,
    # ── roles ── x86-64 has none of these: the `call` pushes the return address
    # (no link register), arkham establishes no rbp frame, an indirect result is
    # a hidden FIRST argument rather than a register off the file, and the
    # emitter's always-free scratch is the single `stagingBridgeReg` above rather
    # than a withheld set. Stated rather than defaulted: `Reg`'s zero value is
    # `R0` — rax — so an omitted role would silently name a register in use.
    linkReg: NoReg,
    framePtrReg: NoReg,
    indirectResultReg: NoReg,
    produceBridge: NoReg,
    bridgeRegs: @[],
    floatBridgeReg: NoFReg,
    memIntrinScratch: [NoReg, NoReg, NoReg], # the inline memcpy/memset lowering is
                                     # `risc/`-only; x86-64 uses `rep movs`. [R3, R4,
                                     # R5] here would name rbx/rsp/rbp.
    caps: {CondSelect, TailCall, Float64, SubwordExtend, RegOffsetMem,
           PcRelGlobalFold, TwoAddrForms, AllFlagBranches},
                                     # the x64 backend does not consult this set
                                     # yet — it predates the seam — so these say
                                     # what is true of the x86-64 vocabulary
                                     # rather than what any branch reads. No
                                     # AcqRelExclusives: x86 orders through the
                                     # `lock` prefix, not an LL/SC pair.
    frameStyle: PushFrame,
    immStyle: X86Imm32,
    gprRangeText: "`rax`..`r15`",
    targetName: "x86-64",
    abiFloatCalleeSaved: @[],
    abiCalleeSaved: @[RBX, R12, R13, R14, R15, RBP],
    intCallerSavedSet: {RAX, RDI, RSI, RDX, RCX, R8, R9, R10, R11},
    convClobbersGpr: @x64ClobbersGpr)

proc win64EntryOf*(md: MachineDesc): MachineDesc =
  ## `md` with WINDOWS' incoming argument registers — the machine a `stdcall` proc
  ## DEFINITION receives its parameters under (`isWin64AbiProc`).
  ##
  ## Only the ARRIVAL registers are replaced. Everything else in `md` — the temp
  ## pools, the callee-saved set, whatever a stress variant shrank — describes this
  ## proc's own register use, which stays arkham's throughout: the body is generated
  ## exactly as it would be on Linux, and only the boundary changes. That is what
  ## keeps this a two-line ABI difference instead of a second code generator.
  ##
  ## The rest of the Win64 boundary follows from `positionalArgs` (where a float or
  ## aggregate arrives, and which aggregates come by reference), from the shadow
  ## space `emitStackParamLoadsX64` adds to the incoming-argument base, and from the
  ## saves a Win64 callee owes and SysV does not (`Win64EntrySaved`,
  ## `Win64EntrySavedXmm`).
  result = md
  result.intArgRegs = win64Machine.intArgRegs
  result.floatArgRegs = win64Machine.floatArgRegs
  result.positionalArgs = true
  result.aggrByRefThreshold = win64Machine.aggrByRefThreshold

const Win64EntrySavedXmm* = [F6, F7, F8, F9, F10, F11, F12, F13, F14, F15]
  ## The SIMD registers Win64 makes callee-saved — all 128 bits of each — and SysV,
  ## under which a `stdcall` proc's body is generated, treats as scratch (xmm8–14
  ## are its float temp pool, xmm15 the float staging bridge, xmm6/7 argument and
  ## staging registers). Saved to and restored from `(s)` slots, since there is no
  ## `push` for them.

const Win64EntrySaved* = [RDI, RSI]

const AllXmm* = [F0, F1, F2, F3, F4, F5, F6, F7, F8, F9, F10, F11, F12, F13, F14, F15]
  ## What an `{.interrupt.}` handler saves of the SIMD file: under SysV every xmm
  ## register is scratch, and a handler may destroy none of them.

proc interruptErrorCode*(name: string): int =
  ## The x86-64 interrupt `name`s an `{.interrupt.}` handler may declare, and
  ## whether the CPU pushes an error code for it: 1 if it does, 0 if not, -1 if
  ## `name` is not one.
  ##
  ## On x86 the name does not place the handler anywhere — the IDT is a table the
  ## KERNEL builds at run time, and it puts the handler's address in whichever
  ## gate it likes. What the name does decide is the frame the handler finds:
  ## eight vectors arrive with an error code on top of the interrupt frame, and a
  ## handler for one of them must step over it before `iretq`. A name that cannot
  ## be wrong about that is the whole point of asking for one.
  ##
  ## The exceptions take their architectural mnemonic (#DE → "DE"); everything
  ## else — device interrupts, IPIs, the vectors `int n` raises — is "irq".
  ##
  ## "syscall" is not a vector but the `syscall` instruction's entry (the address
  ## in IA32_LSTAR): the CPU pushes nothing at all and does not even switch
  ## stacks, so only a `{.naked.}` assembler body can be one (`setInterrupt`).
  case name
  of "DF", "TS", "NP", "SS", "GP", "PF", "AC", "CP", "VC", "SX": result = 1
  of "DE", "DB", "NMI", "BP", "OF", "BR", "UD", "NM", "MF", "MC", "XM", "VE",
     "HV", "irq", "syscall": result = 0
  else: result = -1
  ## The registers a `stdcall` proc definition must give back that arkham's own
  ## convention treats as volatile. Win64's callee-saved set is SysV's plus rdi and
  ## rsi; the body was generated under SysV, where both are fair game — as homes for
  ## call-free locals (`intLocalTempRegs`), as outgoing argument registers, and as
  ## the operands of the `rep movs` an aggregate copy lowers to. So they are saved
  ## unconditionally in such a proc's prologue rather than only when the allocator
  ## happens to have named them.

const TlsBlockName* = "arkham.tls.0"
const TlsSelfName* = "arkham.tls.self.0"
const TlsIndexName* = "arkham.tlsindex.0"
  ## Windows only. The nifasm-owned 8-byte global the LOADER fills with this
  ## image's TLS slot number — the index into the per-thread block-pointer array
  ## the TEB carries. See `emTvarAddr`; nifasm names its address in the PE TLS
  ## directory (`AddressOfIndex`).
const TebTlsPtrName* = "arkham.teb.tlsptr.0"
  ## Windows only, and not a variable: the TEB field `gs:0x58`,
  ## `ThreadLocalStoragePointer`, spelled as a nifasm-owned thread-local so the
  ## assembler's segment-operand path encodes it. Reading it yields the head of
  ## this thread's array of static-TLS block pointers.
  ## The thread-local at offset 0 of every thread's block, holding that block's own
  ## address. Reading it is how `&threadvar` finds THIS thread's storage — see
  ## `emTvarAddr`.
  ## The static block FS points at (see `emitTlsSetup`); a tvar lives at
  ## `FS:[offset]`, i.e. `&arkham.tls.0 + offset`. Distinct basename so nifasm's
  ## scope keys it uniquely.
