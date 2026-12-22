#
#           Arkham — native code generator for Leng
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#


## `generateA64`, `generateCortexM` and `generateRv32` — a Leng module in,
## load/store asm-NIF out.
##
## One emitter, four targets (AArch64 on Darwin and Linux, Cortex-M, RV32). What
## the 32-bit targets do differently is not a different instruction selector: it
## is a different machine model, a 4-byte word, a synthesized reset path, and an
## honest refusal by name for the features a target does not have
## (`cortexm.rejectUnsupported`). What genuinely belongs to one CPU lives in its
## helper module — `a64`, `cortexm`, `rv32` — and is called qualified. A second
## emitter would have had to reimplement the register-binding protocol, which is
## the part with a formal model behind it (`proofs/arkham_bindings.tla`).

import std / syncio
import std / [assertions, tables, sets]
import nifcore, nifcdecl
import "../core" / [asmslots, machinedesc, analyser, planner, programs, asmbuf,
                    context, diag, typeutil, constdata,
                    regbind, 
                    layout, stress]
import machine_a64 as machine
import "../core" / lengcheck
from machine_cortexm import nil
from machine_rv32 import nil
import emit, value, frame, stmt, asmproc
import runtime
from a64 import nil
from cortexm import nil
from rv32 import nil

const WithheldBound = 4

proc genProcReserving(g: var CodeGen; info: ProcInfo; reserve: int) =
  ## `genProc` with `reserve` callee-saved registers withheld from the locals.
  when defined(arkhamTraceProcs):
    stderr.writeLine "arkham genProc: " & g.spelling(info.asmName)
  if info.isAsm:
    g.genAsmProc(info)
    return
  if info.isNaked:
    # An allocated body assumes a frame everywhere: a spill goes to an `(s)` slot,
    # a call needs the outgoing-argument area, a stack-passed parameter is read
    # relative to it. Removing the prologue under that does not produce a smaller
    # proc, it produces a wrong one — so `{.naked.}` is only ever legal where
    # every location is declared.
    lengError info.decl, "`{.naked.}` requires `{.assembler.}`: without a frame " &
              "the register allocator has nowhere to spill", lengInfo(info.decl)
  if not g.cleanSigComputed:                   # compute the clean-signature set once
    g.cleanSigProcs = cleanSigProcs(g.prog)
    g.noReturnProcs = noReturnProcs(g.prog)
    g.prog.memIntrinsics = memIntrinsicProcs(g.prog)
    g.cleanSigComputed = true
  let an = analyseProc(g.buf[], info.decl, g.tvarNames, g.gvarNames,
                       cleanCallees = g.cleanSigProcs,
                       procIsClean = isCleanSigProc(g.prog, info.decl),
                       noReturnCallees = g.noReturnProcs,
                       memCallees = g.prog.memIntrinsics,
                       facts = g.prog.facts)
  g.varType.clear()
  g.symType.clear()
  g.retAggrSym = NoTypeSym; g.retIndirect = false; g.retIsFloat = false
  g.retIsWide = false
  g.indirectReg = NoReg
  g.isEntryProc = info.isEntry
  g.rb.resetProc(); g.aliasToDecl.clear()
  g.loopEnds = @[]
  g.savedHomes.clear()
  block:
    var rc = info.decl
    inc rc; inc rc; skip rc
    g.retIsVoid = rc.kind == DotToken            # `(proc :f (params …) . (pragmas …) …)`
    if rc.kind == Symbol and slotOf(g.prog, rc).kind == AMem:
      g.retAggrSym = rc.symId
      # The indirect-result rule stated in WORDS, matching
      # `slots.classifyResult`'s `> 2*wordSize()`: an aggregate result wider than
      # two words is written through a caller-supplied pointer. 16 on the 64-bit
      # targets, 8 on Cortex-M — one rule, not two constants that can drift.
      g.retIndirect = aggrByteSize(g.prog, g.retAggrSym) > 2 * wordSize()
    elif rc.kind == TagLit and rc.typeKind == FT:
      g.retIsFloat = true
      g.retFloatBits = if slotOf(g.prog, rc).size == 4: 32 else: 64
    elif not g.retIsVoid:
      g.retIsWide = g.isWideSlot(slotOf(g.prog, rc))
  # The register reserved for a hidden result POINTER. AArch64 parks it in x19,
  # the first callee-saved; Cortex-M's first callee-saved is r4. Reading it off
  # `g.md` rather than naming a constant is what keeps the two in step.
  let indirectHome = if g.md.intCalleeSaved.len > 0: g.md.intCalleeSaved[0] else: NoReg
  let preseal = if g.retIndirect: {indirectHome} else: {}
  block:                                            # pre-fill symType for allocation-time getType
    var pc = info.decl
    pc.into:
      inc pc
      if pc.kind == TagLit:
        var p = pc
        p.into:
          while p.hasMore: (g.recordVarType(p); skip p)
      skip pc; skip pc; skip pc
      if pc.stmtKind == StmtsS: g.recordSymTypes(pc)
      while pc.hasMore: skip pc
  if g.prog.strictLeng:                         # `--strict`, see `lengcheck`
    checkOperandTypes(g.typeCtx, info.decl)
  # The pre-pass allocates HOMES only (decl walk); every expression decision is
  # made inline by the fused emitters at the point of emission. The `(at base
  # idx scratch)` stride scratch is a pick-time reservation inside the fused
  # lvalue walk (emitLvalWalk → ra.aux memo).
  g.pickedRegs = {}
  g.producing = {}
  g.pickedFRegs = {}
  g.rawHomeRegs = {}
  g.emitTmpSpills = 0
  # `g.md`, not a constant: this emitter serves AArch64 AND Cortex-M, and handing
  # the allocator the wrong register file is not a compile error — it silently
  # assigns registers the target does not have.
  g.plan = allocateProc(g.buf[], info.decl, an, g.prog, g.md, g.md, g.typeCtx, preseal,
                        reserve)
  if g.retIndirect:
    g.indirectReg = indirectHome
    g.plan.usedCallee.incl indirectHome
  # fp/lr only when a `bl` exists. An atomic is an
  # instruction now, not a call, so a CAS loop no longer drags a frame onto an
  # otherwise-leaf hot path (rawDealloc and friends) — that is what `hasCall` says.
  # (The frame itself is finalized INSIDE emitProcBody, after the body —
  # body-buffer model.)
  # MODEL: the `StartEmit` per-proc reset in proofs/arkham_bindings.tla. Every per-proc
  # table (regLocal/boundTemps + the ra.locs snapshot) must be reset here or
  # RegisterBindingsMatchLoc breaks.
  g.rb.resetProc(); g.aliasToDecl.clear(); g.savedHomes.clear()
  g.lvalGlobBase.clear(); g.lvalPartsDone.clear(); g.lvalAddrSlot.clear()
  g.lvalStrideOnBridge.clear(); g.lateBaseBorrowedAt.clear()
  g.lateBaseSpare = NoReg; g.ovfBridges.setLen 0
  g.noFoldPos = -1
  g.curProcName = g.spelling(info.asmName)            # names the proc in this backend's diagnostics
  # Can an address into THIS frame exist at all? Only a stack-homed symbol has one, and
  # a tail call gives the frame back BEFORE it branches. The x64 twin in `driver.nim`
  # spells out why the syntactic `tailCallLeaksFrame` alone is not enough.
  g.frameIsAddressable = false
  for pos in g.plan.symPos.values:
    if g.plan.planned(pos).kind == NamedStack:
      g.frameIsAddressable = true
      break
  g.helperCalls = false
  g.isInterrupt = info.irqName.len > 0 and g.md.arch == Rv32
  when defined(arkhamBridgeDbg):
    dbgPeakBridges = 0
    dbgPeakHeldAtRecursion = 0
    tightCompositions = 0
  g.emitProcBody(info, frameHasCall = an.hasCall)
  when defined(arkhamBridgeDbg):
    stderr.writeLine "BRIDGE peak=" & $dbgPeakBridges & " heldAtRecursion=" &
                     $dbgPeakHeldAtRecursion & " tight=" & $tightCompositions &
                     " " & g.curProcName

proc genProc(g: var CodeGen; info: ProcInfo) =
  ## Emit a proc, however many of its values are live at once: see the x86-64 twin.
  let rodataLen = g.rodata.len
  var reserve = 0
  while true:
    g.ranDry = false
    g.canReplan = reserve < (when StressEnabled: WithheldBound else: g.md.intCalleeSaved.len)
    g.genProcReserving(info, reserve)
    if not g.ranDry: break
    g.rodata.setLen rodataLen
    inc reserve
    when defined(arkhamReplanDbg):
      stderr.writeLine "REPLAN reserve=" & $reserve & " " & g.curProcName

proc genType*(g: var CodeGen; name: SymId; decl: Cursor) =
  ## Emit `(type :name <translated body>)` — a top-level type definition that
  ## nifasm's stack-slot allocator consults for aggregate field offsets.
  var c = decl
  c.into:                                     # (type SymbolDef TypePragmas body)
    inc c                                     # name
    let packed = pragmasArePacked(c)
    skip c                                    # TypePragmas (one slot: `.` or (pragmas …))
    g.ab.tree TypeD:
      g.ab.symDef name
      # See the x64 twin: `{.packed.}` is on the declaration and nifasm only
      # sees the body, so it travels as the body's first child.
      g.genTypeBody(c, packed)

proc genGlobal*(g: var CodeGen; nifName: SymId; decl: Cursor) =
  ## Emit a top-level `const`/`gvar`. A true `const` with a value becomes a
  ## read-only `.text` data blob; a `gvar` with a compile-time-constant SCALAR
  ## initializer is laid out as static `.bss`-image data (so it is correct even for
  ## a FOREIGN module's gvar in a bundle, whose entry-time `emitGlobalInits` never
  ## runs — and for a `var` later mutated). Any other (runtime) initializer is a
  ## zeroed slot filled at entry by `emitGlobalInits`.
  # An importc-WITHOUT-exportc gvar names an external (its slot is an `exportc`
  # definition in another bundled module): emit NO slot — references resolve to the
  # bare C name via `emGlobalAddr`. An exportc gvar IS the definition, emitted under
  # that bare C name so importc references in other modules link to it.
  if nifName in g.prog.importcOnlyGvars: return
  let name = g.prog.gvarAsmName(nifName)
  var c = decl
  let isConst = c.stmtKind == ConstS
  c.into:                                     # (gvar SymbolDef VarPragmas Type Value?)
    inc c                                     # name
    skip c                                    # pragmas
    let typeCur = c
    skip c                                    # type
    let hasValue = c.hasMore and c.kind != DotToken
    if isConst and hasValue:
      var bytes = ""
      var relocs: seq[(int, SymId)] = @[]
      constToBytes(g.prog, typeCur, c, bytes, relocs)
      g.ab.tree RodataD:
        g.ab.symDef name
        g.ab.str bytes
        for (off, sym) in relocs:               # symbol-address fields (vtable/RTTI)
          g.ab.tree RelocX:
            g.ab.intLit off
            g.ab.sym sym
    else:
      g.ab.open NifasmDecl.GvarD
      g.ab.symDef name
      var tc2 = typeCur
      g.genTypeBody(tc2)                       # type
      g.genGlobalInitValue(name, typeCur, c, hasValue)
      g.ab.close()
    while c.hasMore: skip c                   # value (runtime inits done at entry)

proc genTvar*(g: var CodeGen; name: SymId; decl: Cursor) =
  ## Emit `(tvar :name <type> <intlit>?)` — a thread-local variable. A literal
  ## initializer is baked into the per-thread template dyld copies on first
  ## access; non-literal initializers are unsupported (a thread-local is
  ## per-thread, so the entry-time `emitGlobalInits` path cannot serve them).
  ##
  ## THE one place the single-thread question is asked. Everything downstream —
  ## every `(adr …)` that reaches the variable — is the same tree either way, so
  ## deciding here decides everything, and a stdlib that wants a thread-local
  ## gets to say so on every target rather than conditioning its own source on
  ## which one it is being built for.
  var c = decl
  c.into:                                     # (tvar SymbolDef VarPragmas Type Value?)
    inc c                                     # name
    skip c                                    # pragmas
    if g.oneThread:
      # One thread of execution — a static ELF (per-thread == per-process) or a
      # board with a single stack slot: emit the thread-local as a plain `.bss`
      # global (no Darwin TLV template, no per-core storage). Its access routes
      # through the ordinary global address path; a compile-time-constant scalar
      # initializer is baked as static `.bss`-image data (correct cross-module),
      # any other initializer is stored at entry by `emitGlobalInits`.
      let typeCur = c
      skip c                                  # type
      g.ab.open NifasmDecl.GvarD
      g.ab.symDef name
      var tc2 = typeCur
      g.genTypeBody(tc2)                       # type
      if c.hasMore and c.kind != DotToken and isConstScalarInit(c):
        g.ab.intLit cast[int64](constLitBits(c))
      g.ab.close()
      while c.hasMore: skip c                 # value (runtime inits done at entry)
      return
    g.ab.open NifasmDecl.TvarD
    g.ab.symDef name
    g.genTypeBody(c)                          # type
    if c.kind == IntLit:
      g.ab.intLit intVal(c)                   # literal initializer → TLV template
    elif c.kind != DotToken:
      raiseAssert "arkham: thread-local initializer must be an integer literal: " & g.spelling(name)
    g.ab.close()
    while c.hasMore: skip c

proc generateCortexM*(buf: var TokenBuf; inputPath: string; tags: TagPool;
                      board = layout.Layout(); facts: seq[string] = @[];
                      strict = false): string =
  ## Compile a parsed Leng module to Cortex-M (ARMv7E-M) asm-NIF, which nifasm's
  ## `cortex_m` target assembles into a bare-metal firmware image.
  ##
  ## This is the AArch64 emitter driven with a different machine model, not a
  ## second code generator. The two targets share the asm-NIF vocabulary by
  ## design — `add3`, `cmp`, `beq`, `ldr`, `adr` mean the same thing on both — so
  ## what a third backend actually needs is the register file, the word size, and
  ## an honest refusal for the features Cortex-M lacks. Reimplementing the fused
  ## value core would mean reimplementing its register-binding protocol, which is
  ## the part with a formal model behind it (proofs/arkham_bindings.tla).
  setTargetWord Word32             # 4-byte pointers, 4-byte platform int
  var g = newCodeGen(buf, stressed(machine_cortexm.cortexMMachine),
                     machine_cortexm.regName)   # `(r0)`..`(r12)`/`(sp)`/`(lr)`
  g.thumbM = true
  g.entryExits = true
  g.board = board
  # A board that declares one stack slot has one thread; so does an image with no
  # board file at all, which declares no stacks and therefore no second thread for
  # anything to run on.
  g.oneThread = not board.given or board.slotCount <= 1
  g.ab.arch = "m"                  # no BodyLib entries apply to this target yet
  g.prog = collect(buf, inputPath, tags, darwin = false, facts = facts)
  g.prog.strictLeng = strict
  cortexm.rejectUnsupported(g)
  g.adoptProgram()
  g.ab.tree StmtsA64:
    g.ab.tree ArchD: g.ab.ident "cortex_m"
    for i in 0 ..< g.prog.mainTypeList.len:
      let (name, decl) = g.prog.mainTypeList[i]
      g.genType(name, decl)
    let globalDecls = g.prog.globalsInOrder()
    for (name, decl) in globalDecls:
      g.genGlobal(name, decl)
    let tvarDecls = g.prog.tvarsInOrder()
    for (name, decl) in tvarDecls:
      g.genTvar(name, decl)             # one thread here, so each becomes a gvar
    g.emitSemihostExitProc(g.lengSym(EntryExitShim)) # the entry's tail-call target, always
    if g.prog.syscalls.len > 0:
      # The `write` shim's console handle and the `:tt` device name it opens.
      # Emitted whenever any shim is, rather than tracked: one word of .bss and
      # four bytes of rodata is not worth a flag.
      g.ab.tree RodataD:
        g.ab.symDef g.semiTtyName
        g.ab.str ":tt\0"
      g.ab.open NifasmDecl.GvarD
      g.ab.symDef g.semiTtyHandle
      g.ab.intType(32)
      g.ab.intLit 0
      g.ab.close()
    for i in 0 ..< g.prog.syscalls.len:  # semihosting shims, called like any proc
      let sp = g.prog.syscalls[i]
      g.emitSemihostRuntime(sp)
    # The board, forwarded for nifasm to place segments from — with every size
    # NORMALIZED TO BYTES. The units are a convenience for whoever writes the
    # file (`(kilobytes 8)` is what a datasheet says); a second reader that has to
    # redo the multiplication is a second chance to get it wrong.
    if g.board.given:
      g.ab.tree NifasmDecl.LayoutD:
        g.ab.tree NifasmDecl.FlashD:
          g.ab.tree StartAddressX: g.ab.intLit int64(g.board.flashStart)
          g.ab.tree BytesX: g.ab.intLit int64(g.board.flashSize)
        g.ab.tree NifasmDecl.SramD:
          g.ab.tree StartAddressX: g.ab.intLit int64(g.board.sramStart)
          g.ab.tree BytesX: g.ab.intLit int64(g.board.sramSize)
        g.ab.tree NifasmDecl.StacksD:
          g.ab.tree SlotsX: g.ab.intLit int64(g.board.slotCount)
          g.ab.tree BytesX: g.ab.intLit int64(g.board.slotSize)
          g.ab.tree TvarX:
            g.ab.tree BytesX: g.ab.intLit int64(g.board.tvarSize)
        if g.board.heapSize > 0:
          g.ab.tree NifasmDecl.HeapD:
            g.ab.tree BytesX: g.ab.intLit int64(g.board.heapSize)
        if g.board.noinitSize > 0:
          g.ab.tree NifasmDecl.NoinitD:
            g.ab.tree BytesX: g.ab.intLit int64(g.board.noinitSize)
        g.ab.tree NifasmDecl.CoreD: g.ab.intLit int64(g.board.core)
    cortexm.emitInterruptTable(g)       # before the bodies only so it reads first
    for i in 0 ..< g.prog.procs.len:
      let info = g.prog.procs[i]
      genProc(g, info)
    # AFTER the bodies: whether anything divides is only known once they are
    # emitted. A firmware image has no `libgcc` to borrow `__aeabi_ldivmod`
    # from, so it carries its own — once, and only if used.
    if g.needsUDiv64: g.emitUDivMod64()
    if g.needsSDiv64: g.emitSDivMod64()
    for i in 0 ..< g.rodata.len:
      let (nm, bytes) = g.rodata[i]
      g.ab.tree RodataD:
        g.ab.symDef nm
        g.ab.str bytes
  result = g.ab.render("." & g.prog.thisModuleSuffix)

proc generateRv32*(buf: var TokenBuf; inputPath: string; tags: TagPool;
                   board = layout.Layout(); facts: seq[string] = @[];
                   strict = false; zbb = false): string =
  ## Compile a parsed Leng module to RV32IMAFD asm-NIF, which nifasm's `riscv32`
  ## target assembles into a bare-metal firmware image. `zbb` enables the
  ## optional Zbb instructions (currently `cpop` and `clz`); the default stays
  ## the RV32IMAFD baseline.
  ##
  ## The same emitter again, driven by a fourth machine model — which is what the
  ## whole `risc/` directory exists to make possible. 75 of the mnemonics it
  ## writes are the same tag id here as on AArch64, and everything the ISAs
  ## genuinely disagree about is a `TargetFeature` this model answers rather than
  ## a branch on which target is being emitted.
  setTargetWord Word32             # 4-byte pointers, 4-byte platform int
  let md = if zbb: machine_rv32.rv32MachineZbb() else: machine_rv32.rv32Machine
  var g = newCodeGen(buf, stressed(md),
                     machine_rv32.regName)      # `(x0)`..`(x30)`/`(sp)`
  g.entryExits = true              # bare metal: the entry cannot RETURN, because
                                   # `ra` at reset holds no valid address
  g.board = board
  g.oneThread = not board.given or board.slotCount <= 1
  # Where the reset path points `sp`. From the board when there is one; otherwise
  # the top of QEMU `virt`'s SRAM region, which is the default `writerv32.nim`
  # lays out against. The two MUST agree — a stack pointer above the region the
  # image declares is not a diagnosable error, it is a store into nothing.
  g.rvStackTop = if board.given: int64(board.sramStart) + int64(board.sramSize)
                 else: rv32.DefaultStackTop
  g.ab.arch = "rv32"               # no BodyLib entries apply to this target yet
  g.prog = collect(buf, inputPath, tags, darwin = false, facts = facts)
  g.prog.strictLeng = strict
  # No `rv32.rejectUnsupported` twin of `cortexm.rejectUnsupported`: RV32IMAFD
  # has both float precisions, hardware divide and self-ordering atomics, so what
  # it lacks is refused per intrinsic (`BitScanOps`, narrow atomics) instead.
  g.adoptProgram()
  g.ab.tree StmtsA64:
    g.ab.tree ArchD: g.ab.ident "riscv32"
    for i in 0 ..< g.prog.mainTypeList.len:
      let (name, decl) = g.prog.mainTypeList[i]
      g.genType(name, decl)
    let globalDecls = g.prog.globalsInOrder()
    for (name, decl) in globalDecls:
      g.genGlobal(name, decl)
    let tvarDecls = g.prog.tvarsInOrder()
    for (name, decl) in tvarDecls:
      g.genTvar(name, decl)             # one thread here, so each becomes a gvar
    g.emitSemihostExitProc(g.lengSym(EntryExitShim)) # the entry's tail-call target, always
    if g.prog.syscalls.len > 0:
      g.ab.tree RodataD:
        g.ab.symDef g.semiTtyName
        g.ab.str ":tt\0"
      g.ab.open NifasmDecl.GvarD
      g.ab.symDef g.semiTtyHandle
      g.ab.intType(32)
      g.ab.intLit 0
      g.ab.close()
    for i in 0 ..< g.prog.syscalls.len:  # semihosting shims, called like any proc
      let sp = g.prog.syscalls[i]
      g.emitSemihostRuntime(sp)
    rv32.emitInterruptTable(g)            # before the bodies only so it reads first
    for i in 0 ..< g.prog.procs.len:
      let info = g.prog.procs[i]
      genProc(g, info)
    if g.needsUDiv64: g.emitUDivMod64()
    if g.needsSDiv64: g.emitSDivMod64()
    for i in 0 ..< g.rodata.len:
      let (nm, bytes) = g.rodata[i]
      g.ab.tree RodataD:
        g.ab.symDef nm
        g.ab.str bytes
  result = g.ab.render("." & g.prog.thisModuleSuffix)

proc generateA64*(buf: var TokenBuf; inputPath: string; tags: TagPool;
                  linux = false; crtEntry = false; facts: seq[string] = @[];
                  strict = false): string =
  ## Compile a parsed Leng module to AArch64 asm-NIF text — Darwin/Mach-O by
  ## default, or Linux/ELF when `linux` (svc-based syscalls, static, no dyld/TLV),
  ## which `nifasm`'s `linux_arm64` target assembles to a qemu-runnable ELF.
  ## `crtEntry` (Linux only, `arkham --crt`): the program is linked with libc by
  ## the system linker instead. crt's `_start` CALLS the entry as `main`, which
  ## returns its status; every `importc` is libc's; and a thread-local is a real
  ## one in libc's static TLS block (threads are pthreads), not a `.bss` global.
  ## `inputPath` and `tags` let the program model load *other* modules on demand
  ## to resolve cross-module symbols (`Foo.0.othermod`).
  setTargetWord Word64             # AArch64: 8-byte pointers, 8-byte platform int
  var g = newCodeGen(buf, aarch64MachineA, machine.regName)
  let crt = linux and crtEntry
  g.a64Linux = linux
  g.entryExits = linux and not crt
  g.oneThread = linux and not crt
  g.ab.arch = "a64"                # BodyLib entries this target may splice
  g.prog = collect(buf, inputPath, tags, darwin = not linux, crtEntry = crt,
                   facts = facts)
  g.prog.strictLeng = strict
  g.adoptProgram()
  g.ab.tree StmtsA64:
    g.ab.tree ArchD: g.ab.ident (if linux: "linux_arm64" else: "arm64")
    # Darwin: thread-local vars resolve their TLV descriptor thunk against
    # libSystem (`__tlv_bootstrap`), so the dylib must be loaded even without
    # extern calls. Each extern is a dynamic import.
    if not linux and (g.prog.needsLibSystem or g.tvars.len > 0):
      g.ab.tree ImpD: g.ab.str DarwinLibSystem
    # Each extern carries its FULL AAPCS64 signature, so a call to it goes
    # through the declarative `(arg pN)`/`(res ret.0)` path like any other call
    # and nifasm checks it. A `{.varargs.}` extern declares its fixed params
    # only; on Darwin the variadic tail is Apple's stack-passed one, which the
    # call site lays out itself (see `emitCallInner`).
    # Linux: an `importc` the syscall table does not know is a symbol of libc or
    # of a foreign object. It is declared like Darwin's, without an import
    # library: the system linker binds it (`--crt`), and a static image rejects
    # the call with a diagnostic (nifasm's `writeElf`) — undeclared, it was a raw
    # "Unknown symbol" that named only the mangled asm name.
    for i in 0 ..< g.prog.externOrder.len:
      let ex = g.prog.externOrder[i]
      g.ab.tree ExtprocD:
        g.ab.symDef ex.asmName
        g.ab.str ex.extName
        g.emitSignature(ex.decl)
    for i in 0 ..< g.prog.mainTypeList.len:
      let (name, decl) = g.prog.mainTypeList[i]
      g.genType(name, decl)
    let globalDecls = g.prog.globalsInOrder()
    for (name, decl) in globalDecls:
      g.genGlobal(name, decl)
    let tvarDecls = g.prog.tvarsInOrder()
    for (name, decl) in tvarDecls:
      g.genTvar(name, decl)
    for i in 0 ..< g.prog.syscalls.len:  # one `(syproc …)` per used syscall
      let sp = g.prog.syscalls[i]
      a64.emitSyproc(g, sp)
    for i in 0 ..< g.prog.procs.len:
      let info = g.prog.procs[i]
      genProc(g, info)
    for i in 0 ..< g.variadicExterns.len:  # the variadic call shapes the bodies used
      let v = g.variadicExterns[i]
      g.ab.tree ExtprocD:
        g.ab.symDef v.asmName
        g.ab.str v.extName
        g.emitSignature(v.decl, v.tail)
    # NOTE: foreign types are NOT emitted here. arkham loads other modules only to
    # resolve their layout for *its own* codegen (sizing, field offsets, ABI). The
    # actual cross-module linking is nifasm's job: a module-suffixed symbol like
    # `Foo.0.othermod` makes nifasm auto-import `othermod.asm.nif` (which arkham
    # produced when it compiled that module). Emitting the decl inline is ignored.
    for i in 0 ..< g.rodata.len:
      let (nm, bytes) = g.rodata[i]
      g.ab.tree RodataD:
        g.ab.symDef nm
        g.ab.str bytes
  result = g.ab.render("." & g.prog.thisModuleSuffix)
