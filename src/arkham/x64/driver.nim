#
#           Arkham — native code generator for Leng
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#


## `generateX64` — a Leng module in, x86-64 asm-NIF out.
##
## The order is what matters here: the program model is loaded, types and
## globals are declared, then each proc is analysed, planned and emitted. A
## `.assembler` body branches off to `asmproc` instead, because nothing about
## it goes through the allocator.

import std / syncio
import std / [tables, sets]
import std / envvars
import nifcore, nifcdecl, lengaa
import "../core" / [asmslots, machinedesc, analyser, planner, programs, asmbuf,
                    stress, context, diag, typeutil, constdata,
                    regbind]
import machine as machine_x64
import emit, value, frame, stmt, asmproc
import "../core" / lengcheck
import asmproc

let nrvoDisabled = existsEnv("ARKHAM_NO_NRVO")
  ## Bisection switch: every >16B result goes through a stack local and a copy again.

proc recordVarType(g: var CodeGen; c: Cursor) =
  ## `(param :nm . type)` / `(var :nm pragmas type …)` → record `symType[nm] = type`.
  var cc = c
  cc.into:
    if cc.kind == SymbolDef:
      let nm = cc.symId; inc cc
      skip cc                                    # pragmas
      let typeCur = cc; skip cc                  # type
      g.symType[nm] = g.declType(typeCur, cc)    # `.` ⇒ inferred from the initializer
    while cc.hasMore: skip cc

proc recordSymTypes(g: var CodeGen; c: Cursor) =
  ## Pre-pass: populate `symType` for every local var decl so `getType` works during
  ## allocation, before emission fills them in incrementally. Recurses statement
  ## containers; nested proc/type decls are allocated separately.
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

proc setEntryAbi(g: var CodeGen; decl: Cursor; isNaked: bool) =
  ## Is this a proc the OS calls INTO? Then its parameters arrive under Windows'
  ## convention rather than arkham's — the one boundary a proc DEFINITION can have
  ## (`isWin64AbiProc`). From here on, everything asking "where does parameter i
  ## arrive" reads `g.entryMd`, and everything asking about this proc's own
  ## register file goes on reading `g.md`.
  ##
  ## Set for EVERY proc, including the `{.assembler.}` ones that leave before the
  ## allocator: these two fields are per-proc state, and a stale `win64Entry` would
  ## push rdi/rsi in the prologue of whatever proc followed a callback.
  let win64 = isWin64AbiProc(g.prog, decl)
  g.entryMd = if win64: win64EntryOf(x64MachineA) else: g.md
  # `{.naked.}` is a promise that this proc emits no prologue, and the rdi/rsi
  # saves ARE prologue. An `.assembler` body that declares itself naked owns every
  # register it touches — including these two — the same way it already owns rbx
  # and r12–r15. So it keeps Windows' arrival registers (its parameters really do
  # come in there, and it reads them by name) and loses only the automatic saves.
  g.win64Entry = win64 and not isNaked

proc setInterrupt(g: var CodeGen; info: ProcInfo) =
  ## Is this proc an `{.interrupt.}` handler, and for which kind of vector? Per
  ## proc, like `setEntryAbi`, and for the same reason: a stale `isInterrupt`
  ## would end the next proc in `iretq`.
  g.isInterrupt = info.irqName.len > 0
  g.irqErrorCode = false
  if not g.isInterrupt: return
  let ec = interruptErrorCode(info.irqName)
  if ec < 0:
    lengError info.decl, "`" & info.irqName & "` is not an x86-64 interrupt. " &
              "Expected an exception mnemonic (DE, DB, NMI, BP, OF, BR, UD, NM, DF, " &
              "TS, NP, SS, GP, PF, MF, AC, MC, XM, VE, CP, HV, VC, SX), \"irq\" or \"syscall\"",
              lengInfo(info.decl)
  g.irqErrorCode = ec == 1
  if info.irqName == "syscall" and not (info.isAsm and info.isNaked):
    # The CPU arrives with the USER's rsp and no frame of its own: a prologue
    # would push onto user memory, and `iretq` would pop a frame never pushed.
    lengError info.decl, "a `{.interrupt: \"syscall\".}` entry must be " &
              "`{.assembler, naked.}`: the CPU pushes no frame and keeps the " &
              "caller's stack, so the body switches stacks and returns itself",
              lengInfo(info.decl)
  if info.isAsm and not info.isNaked:
    # An `.assembler` body has no frame of ours to put the saves in — it owns
    # every register it names, and the handler must therefore own all of them:
    # the frame, the error code, the `iretq`.
    lengError info.decl, "an x86-64 `{.interrupt.}` handler written in " &
              "`{.assembler.}` must be `{.naked.}`: its body saves what it uses " &
              "and ends in `iretq` itself", lengInfo(info.decl)

const WithheldBound = 3
  ## The registers a step without a fallback can need besides r10 and r11, for any proc:
  ## with r11 and r10 that is an address (base, index, stride scratch), the value that
  ## goes through it and one the enclosing step holds. A callee-saved file of six covers
  ## it next to the hidden result pointer, the stack-argument base and the survivor.

proc genProcReserving(g: var CodeGen; info: ProcInfo; reserve: int) =
  ## `genProc` with `reserve` callee-saved registers withheld from the locals.
  g.setEntryAbi(info.decl, info.isNaked)
  g.setInterrupt(info)
  if info.isAsm:
    g.genAsmProc(info)
    return
  if info.isNaked:
    # An allocated body assumes a frame everywhere: a spill goes to an `(s)` slot,
    # a call needs the outgoing-argument area, a parameter past the sixth is read
    # relative to the frame. Removing the prologue under it does not produce a
    # smaller proc, it produces a wrong one — so `{.naked.}` is only ever legal
    # where every location is declared.
    lengError info.decl, "`{.naked.}` requires `{.assembler.}`: without a frame " &
              "the register allocator has nowhere to spill", lengInfo(info.decl)
  # Unlike A64 (where a thread-local goes through a TLV-descriptor thunk call), x64
  # reads/writes a tvar directly as an FS-segment operand — no call — so tvar
  # accesses must NOT mark the proc non-leaf. Hence the empty tvar set here.
  if not g.cleanSigComputed:                   # compute the clean-signature set once
    g.cleanSigProcs = cleanSigProcs(g.prog)
    g.noReturnProcs = noReturnProcs(g.prog)
    g.prog.memIntrinsics = memIntrinsicProcs(g.prog)
    g.cleanSigComputed = true
  let an = analyseProc(g.buf[], info.decl,
                       cleanCallees = g.cleanSigProcs,
                       procIsClean = isCleanSigProc(g.prog, info.decl),
                       noReturnCallees = g.noReturnProcs,
                       memCallees = g.prog.memIntrinsics,
                       facts = g.prog.facts)
  g.varType.clear()                           # reuse the backing storage across procs
  g.symType.clear()
  g.retAggrSym = NoTypeSym; g.retIndirect = false; g.retIsFloat = false
  g.indirectReg = NoReg
  g.isEntryProc = info.isEntry
  g.rb.resetProc()                            # per-proc register-binding state
  g.aliasToDecl.clear()                       # per-proc param ABI alias → decl name
  g.loopEnds = @[]                            # per-proc loop-exit label stack (while/break)
  # Aggregate return convention (before allocation): a named object ≤16B → rax:rdx;
  # >16B → a hidden pointer the caller passes in rdi, parked in a callee-saved reg
  # (rbx) for the proc's lifetime and written through on `ret`.
  block:
    var rc = info.decl
    inc rc; inc rc; skip rc                    # head → name → params, skip → ret type
    g.retIsVoid = rc.kind == DotToken            # `(proc :f (params …) . (pragmas …) …)`
    if rc.kind == Symbol and slotOf(g.prog, rc).kind == AMem:
      g.retAggrSym = rc.symId
      g.retIndirect = g.entryMd.passesByRef(aggrByteSize(g.prog, g.retAggrSym))
    elif rc.kind == TagLit and rc.typeKind == FT:
      g.retIsFloat = true                       # float return → xmm0
      g.retFloatBits = if slotOf(g.prog, rc).size == 4: 32 else: 64
  let preseal = if g.retIndirect: {RBX} else: {}
  block:                                          # pre-fill symType so getType works in the gate
    var pc = info.decl
    pc.into:
      inc pc                                      # name
      if pc.kind == TagLit:                       # (params …)
        var p = pc
        p.into:
          while p.hasMore: (g.recordVarType(p); skip p)
      skip pc                                      # params
      skip pc                                      # ret type
      skip pc                                      # pragmas
      if pc.stmtKind == StmtsS: g.recordSymTypes(pc)
      while pc.hasMore: skip pc                    # drain (body + any trailing)
  if g.prog.strictLeng:                         # `--strict`, see `lengcheck`
    checkOperandTypes(g.typeCtx, info.decl)
  # The pre-pass allocates HOMES only (decl walk); every expression decision is
  # made inline by the fused emitters at the point of emission. The x64 stride
  # scratch comes from emit-time staging (takeLvalStride).
  g.pickedRegs = {}
  g.pickedFRegs = {}
  g.emitTmpSpills = 0
  # The result built in place: the hidden pointer's register is its home (the
  # callee half of the contract `lengaa` states; callers keep the other half in
  # `genStore`).
  g.aaFacts = analyseLocals(info.decl)
  let nrvoSym = if g.retIndirect and g.retAggrSym != NoTypeSym and
                   not nrvoDisabled: nrvoLocal(info.decl)
                else: NoSymId
  g.plan = allocateProc(g.buf[], info.decl, an, g.prog, x64MachineA, g.entryMd,
                        g.typeCtx, preseal, reserve, nrvo = (nrvoSym, RBX))
  g.curProcName = g.spelling(info.asmName)
  # Can an address into THIS frame exist at all? Only a stack-homed symbol has one —
  # a spilled scalar, an aggregate, an address-taken local (`AddrTaken` spills by
  # construction). With every value in a register the frame holds nothing the program
  # can point at, and a tail call's `(popframe)` is then unobservable. This is the
  # SOUND half of the tail-call guard; `tailCallLeaksFrame` is the syntactic half and
  # catches the direct `f(addr x)` shape in procs that do have slots.
  g.frameIsAddressable = false
  for pos in g.plan.symPos.values:
    if g.plan.planned(pos).kind == NamedStack:
      g.frameIsAddressable = true
      break                # names the proc in this backend's diagnostics
  when defined(arkhamCallerSaveDbg):
    # The ALLOCATOR's side of the caller-save audit: for every value it gave a
    # caller-saved home, the live interval it made that decision on, plus every call
    # position inside it. `emitCall` prints where it actually saved (`CSCALL`);
    # `scratchpad/csdiff.py` joins the two. The emitted asm alone cannot answer this —
    # a value that is live but UNBOUND at a call looks correct to an asm-level audit
    # (nothing to save) and is fatal at run time.
    if g.plan.callerSaveHomes.len > 0:
      var allCalls = ""
      for p in an.callPositions:
        if allCalls.len > 0: allCalls.add ','
        allCalls.add $p
      stderr.write "CSPROC proc=" & g.spelling(info.asmName) & " calls=" & allCalls & "\n"
      for name in g.plan.callerSaveHomes.keys:
        let vi = an.vars.getOrDefault(name)
        var crossed = ""
        for p in an.callPositions:
          if p > vi.initEndPos and p <= vi.freeAfter:
            if crossed.len > 0: crossed.add ','
            crossed.add $p
        let home = g.plan.homeOfSym(name)
        stderr.write "CSVAR proc=" & g.spelling(info.asmName) & " var=" & g.spelling(name) &
          " reg=" & (if home.kind == InReg: $home.r else: "?" & $home.kind) &
          " liveStart=" & $vi.liveStart & " initEnd=" & $vi.initEndPos &
          " freeAfter=" & $vi.freeAfter & " lastUse=" & $vi.lastUsePos &
          " defs=" & $vi.defs & " weight=" & $vi.weight &
          " init=" & $vi.initClass & " crossed=" & crossed & "\n"
  when defined(arkhamTracePath):
    stderr.writeLine "[arkham] " & g.spelling(info.asmName) & ": NEW"
  when defined(arkhamDumpLocs):
    block:
      stderr.writeLine "=== allocValue locs ==="
      for pos in g.plan.plannedSpan:
        let l = g.plan.planned(pos)
        if l.kind == Undef: continue
        var s = "  pos " & $pos & " : " & $l.kind
        case l.kind
        of InReg: s.add " r=" & $l.r
        of InRegPair: s.add " r0=" & $l.r0 & " r1=" & $l.r1
        of Imm: s.add " imm=" & $l.ival
        of NamedStack, Glob, Tvar: s.add " " & g.spelling(l.name)
        else: discard
        stderr.writeLine s
  if g.retIndirect:
    g.indirectReg = RBX
    g.plan.usedCallee.incl RBX                   # saved/restored like any callee reg
  # Pure-emit path: the allocator already assigned every value position; emit once.
  # (The frame is finalized INSIDE emitProcBody, after the body — body-buffer model.
  # The entry injects a `call` to the synthetic global-init proc, so it makes a call
  # even when its own body does not — keep rsp 16-aligned for that call.)
  # MODEL: the `StartEmit` per-proc reset in proofs/arkham_bindings.tla. Every per-proc
  # table (regLocal/boundTemps + the ra.locs snapshot) must be reset here or
  # RegisterBindingsMatchLoc breaks.
  g.rb.resetProc(); g.aliasToDecl.clear()
  g.argResidentParams.setLen 0; g.argResidentFlushed = false
  g.postDivergeBinds.setLen 0; g.nameBindTyp.clear()
  g.savedHomes.clear(); g.lvalGlobBase.clear(); g.lvalPartsDone.clear(); g.lvalAddrSlot.clear(); g.stagingHeld = {}
  g.lvalStride.clear(); g.lvalStrideBorrowed.clear()
  g.noFoldPos = -1
  g.curProcName = g.spelling(info.asmName)
  when defined(arkhamDbgProc):
    block:
      var pc = info.decl; inc pc
      stderr.writeLine "DBG emit proc " & g.spelling(pc.symId)
  when defined(arkhamBridgeDbg):
    tightCompositions = 0
  g.emitProcBody(info, an.hasCall)
  when defined(arkhamBridgeDbg):
    stderr.writeLine "BRIDGE tight=" & $tightCompositions & " " & g.spelling(info.asmName)
  when defined(arkhamStagingDbg):
    stderr.writeLine "STAGING proc=" & g.spelling(info.asmName) & " peak=" & $g.stagingPeak &
      " leaked=" & $g.stagingLive.len & " at=" & g.stagingPeakWhat
    g.stagingPeak = 0
    g.stagingPeakWhat = ""
    g.stagingLive.setLen 0

proc genProc(g: var CodeGen; info: ProcInfo) =
  ## Emit a proc, however many of its values are live at once.
  ##
  ## A step that needs a register and finds none calls `outOfRegs`. The body so far
  ## sits in a side buffer, so it is dropped and the ALLOCATOR runs again with one
  ## more register withheld from the locals: it spills the coldest one, by the rules
  ## it always spills by. A proc that does not run out is planned once, exactly as if
  ## none of this existed.
  ##
  ## It ends because a step's demand depends on its shape, not on how many locals there
  ## are nor on how deep the expression is (design.md, "Running out of registers"). Under
  ## stress that is checked: needing more than `WithheldBound` is a failure even though
  ## there would be more.
  var reserve = 0
  while true:
    g.ranDry = false
    g.canReplan = reserve < (when StressEnabled: WithheldBound else: g.md.intCalleeSaved.len)
    g.genProcReserving(info, reserve)
    if not g.ranDry: break
    # `g.rodata` keeps what this attempt added: `floatPool` hands those constants out
    # again, and nifasm drops a blob nothing refers to.
    inc reserve
    when defined(arkhamReplanDbg):
      stderr.writeLine "REPLAN reserve=" & $reserve & " " & g.curProcName

proc genGlobal*(g: var CodeGen; nifName: SymId; decl: Cursor) =
  ## `(gvar :name <type>)` — a zero-initialized `.bss` global (also `const`); any
  ## initializer is run at program entry by `emitGlobalInits`.
  # An importc-WITHOUT-exportc gvar names an external (its slot is an `exportc`
  # definition in another bundled module): emit NO slot — references resolve to
  # the bare C name via `emGlobalAddr`. An exportc gvar IS the definition, emitted
  # under its bare C name so importc references in other modules link to it.
  if nifName in g.prog.importcOnlyGvars: return
  let name = g.prog.gvarAsmName(nifName)
  var c = decl
  let isConst = c.stmtKind == ConstS
  c.into:                                       # (gvar SymbolDef VarPragmas Type Value?)
    inc c                                       # name
    skip c                                      # pragmas
    let typeCur = c
    skip c                                      # type
    let hasValue = c.hasMore and c.kind != DotToken
    if isConst and hasValue:
      # A true `const`: a read-only data blob in `.text` (no `.bss`, no entry-time
      # init — emitGlobalInits skips ConstS).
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
      g.genTypeBody(tc2)                         # type
      # A compile-time constant SCALAR initializer is laid out as *static data*:
      # emit the constant's bits as the gvar's value, so nifasm initializes the
      # (writable) `.bss` slot from the on-disk image. Correct even for a foreign
      # module's gvar in a bundle (its entry-time `emitGlobalInits` never runs) and
      # for a `var` later mutated (a read-only rodata blob would fault). Other
      # (runtime) initializers are still stored at entry by `emitGlobalInits`.
      g.genGlobalInitValue(name, typeCur, c, hasValue)
      g.ab.close()
    while c.hasMore: skip c                      # value (also handled at entry, if runtime)

proc generateX64*(buf: var TokenBuf; inputPath: string; tags: TagPool;
                  windows = false; crtEntry = false; freebsd = false;
                  facts: seq[string] = @[]; strict = false; efi = false;
                  freestanding = false): string =
  ## Compile a parsed Leng module to x86-64 asm-NIF text — Linux/ELF by default, or
  ## Windows/PE when `windows`, which nifasm's `win_x64` target assembles to a static
  ## `.exe` whose imports bind through the import table (each extern's own
  ## `(dynlib …)`-named library).
  ##
  ## The two targets share ONE code generator: the image is self-contained, so the
  ## convention on both sides of every arkham-generated call is arkham's own (SysV,
  ## `x64Machine`) whichever OS it runs on. Only the edges where the OS is the
  ## other party differ, and there are three: the calls OUT to `importc`'d Windows
  ## APIs (Win64 ABI, see `win64Machine`), the calls IN to a `{.stdcall.}` proc
  ## definition the OS was handed a pointer to (`isWin64AbiProc` / `win64EntryOf`
  ## — a thread start routine, a window procedure), and the LINUX entry's exit trap
  ## (see `emProcessExit`; the Windows entry returns to ntdll's thunk like an
  ## ordinary proc).
  ##
  ## `md` is the ALLOCATED-against machine (`x64MachineA`), so the prologue/epilogue's
  ## view of the callee-saved pool matches `allocateProc`'s under `-d:arkhamStress`.
  ## The foreign edge keeps the unshrunk `win64Machine` — that is an ABI, not an
  ## allocation choice (see `stress.nim`).
  setTargetWord Word64             # x86-64: 8-byte pointers, 8-byte platform int
  var g = newCodeGen(buf, x64MachineA, x64RegName)   # register slots as x86 names
  g.ab.immAnyDest = true                      # `mov r/m, imm32` exists here
  g.ab.arch = "x64"                           # BodyLib entries this target may splice
  g.prog = collect(buf, inputPath, tags, windows = windows, crtEntry = crtEntry,
                   freebsd = freebsd, facts = facts, efi = efi, freestanding = freestanding)
  g.prog.strictLeng = strict
  g.adoptProgram()
  g.ab.tree StmtsX64:
    g.ab.tree ArchD:
      g.ab.ident (if windows: "win_x64" elif freebsd: "freebsd_x64"
                  elif efi: "efi_x64" elif freestanding: "elf_x64" else: "x64")
    for i in 0 ..< g.prog.mainTypeList.len:
      let (name, decl) = g.prog.mainTypeList[i]
      g.genType(name, decl)
    if windows:
      # Every `importc` on Windows is a DLL import (there are no raw syscalls to
      # lower to — see `collect`), and every import names its OWN library via
      # the decl's `(dynlib …)` pragma; arkham hardcodes no library name. Externs
      # are emitted grouped per dll behind that dll's `(imp …)` — nifasm binds
      # an `(extproc …)` against the last import library seen. After the types:
      # a signature names the aggregate types it passes, and nifasm resolves them
      # as it reads the declaration.
      var dlls: seq[string] = @[]
      for i in 0 ..< g.prog.externOrder.len:
        let ex = g.prog.externOrder[i]
        if ex.dll notin dlls: dlls.add ex.dll
      for dll in dlls:
        # `""` (only under `--crt`): no import library, the system linker binds it.
        if dll.len > 0:
          g.ab.tree ImpD: g.ab.str dll
        for i in 0 ..< g.prog.externOrder.len:
          let ex = g.prog.externOrder[i]
          if ex.dll == dll: g.emitWinExtproc(ex)
    elif not efi and not freestanding:
      # Linux: an `importc` that is not a syscall names a symbol of a foreign
      # object or of libc. After the types, like the Windows externs above.
      # (A UEFI image declares none: a call to one is refused where it is
      # generated, see `checkImportLib`.)
      for i in 0 ..< g.prog.externOrder.len:
        let ex = g.prog.externOrder[i]
        g.emitSysvExtproc(ex)
    let globalDecls = g.prog.globalsInOrder()
    for (name, decl) in globalDecls:
      g.genGlobal(name, decl)
    # `arkham.tls.0` (the per-thread block FS points at) is owned and emitted by
    # nifasm, the linker — one unified block sized for ALL bundled modules' tvars,
    # plus the entry-prologue `arch_prctl` that sets FS. arkham only references it.
    let tvarDecls = g.prog.tvarsInOrder()
    for (name, decl) in tvarDecls:
      g.genTvar(name, decl)
    for i in 0 ..< g.prog.syscalls.len:  # one `(syproc …)` per used syscall
      let sp = g.prog.syscalls[i]
      g.emitSyproc(sp)
    for i in 0 ..< g.prog.procs.len:
      let info = g.prog.procs[i]
      genProc(g, info)
    for i in 0 ..< g.variadicExterns.len:  # the variadic call shapes the bodies used
      let v = g.variadicExterns[i]
      if windows:
        if v.dll.len > 0:
          g.ab.tree ImpD: g.ab.str v.dll
        g.emitWinExtprocDecl(v.asmName, v.extName, v.dll, v.decl, v.tail)
      else:
        g.emitSysvExtprocDecl(v.asmName, v.extName, v.decl, v.tail)
    for i in 0 ..< g.rodata.len:
      let (nm, bytes) = g.rodata[i]
      g.ab.tree RodataD:
        g.ab.symDef nm
        g.ab.str bytes
  result = g.ab.render("." & g.prog.thisModuleSuffix)
