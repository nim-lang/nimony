#
#           nifasm — the NIF assembler
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#


## `assemble` — the whole run, end to end.
##
## Read the module, pass 1 over its declarations, pass 2 over the reachable
## bodies, then hand the finished buffer to whichever image writer the target
## calls for. Dead-code elimination falls out of the order: only a symbol
## something referenced is ever given a body (`processReachableSymbols`), so a
## bundled module contributes exactly what is used of it.
##
## The synthesized entry stubs live here too — the FS-setup prologue on x86-64,
## the argc/argv/envp one on Linux/AArch64, the argument-supplying one on
## Windows. They are nifasm's own code rather than any module's, which is why
## they are built after every real proc has been emitted.

import std / [tables, sets, os, syncio]
import nifcore, nifcoreparse, nifmodules
import "../../../nimony/src/lib" / [nifreader]
import core / [context, sem, cursors, typesem, modules, 
               tags, model, tagconv, decls, tagpool, stackslots, relocs,
               buffers]
import x64/encoder as x86
import arm64/encoder as arm64
from image/elf32 as elf32 import nil
import image / [dwarf, tracetable]
import image / [writecommon, writeelf, writeelfobj, writecoffobj, writemacho, writepe, writecortexm, writeavr, writerv32]
import pass1, pass2

include compat2   # getOrQuit on host Nim

proc generateSymbol(ctx: var GenContext; sym: Symbol) =
  ## Generate code for a single reachable symbol on-demand. nifasm is the linker:
  ## a reachable FOREIGN symbol is bundled into this same output (its body/storage
  ## emitted, cross-module references resolved as ordinary direct relocations) —
  ## exactly like a local symbol, only the declaration is read from the foreign
  ## module's stream (at its indexed byte offset) instead of the main TokenBuf.
  if sym.name in ctx.generatedSymbols:
    return
  ctx.generatedSymbols.incl sym.name

  if sym.moduleName notin ctx.modules:
    return  # Module not loaded, can't generate

  let m = ctx.modules.getOrQuit(sym.moduleName)
  var n: Cursor
  let fm = m.foreign
  if sym.isForeign and fm != nil:
    n = getDecl(fm, ctx.nameOf(sym.name), asmTags, ctx.pool)  # cached one-decl tree
  else:
    n = cursorAt(m.buf, sym.declStart)
  let declTag = tagToNifasmDecl(n.tag)

  case sym.kind
  of skProc:
    if declTag == ProcD:
      when defined(arkhamDbgSym):
        stderr.writeLine "DBG generateSymbol proc: " & ctx.nameOf(sym.name)
      pass2Proc(n, ctx)
  of skRodata:
    if declTag == RodataD:
      if ctx.target.format == ImageFormat.MachO and sym.dataConst:
        # Mach-O: a const whose fields are symbol addresses must be rebased by dyld,
        # which can only write a *writable* segment — so place it in __DATA (the .bss
        # image, like a statically-initialized gvar) rather than read-only __TEXT.
        # Its bytes go into the data image; each pointer field is recorded for a dyld
        # rebase (writeMachO bakes the preferred target vaddr and slides it at load).
        var rc = n                            # (rodata :name "str" (reloc off sym)*)
        into rc:
          skip rc                             # name (already have sym)
          let s = getStr(rc); skip rc
          # 8-align: pointer fields must be aligned for the load and for dyld's rebase.
          ctx.bssOffset = (ctx.bssOffset + 7) and not 7
          sym.size = ctx.bssOffset            # __DATA byte offset (for adrp+add)
          for i, ch in s:
            if ch != '\0':                    # zero bytes are already zero in the image
              ctx.bssInits.add (off: int64(sym.size + i), val: int64(ch), size: 1)
          ctx.bssOffset += s.len
          while rc.hasMore:
            var relc = rc
            into relc:
              let blobOff = getInt(relc); skip relc
              let tsym = lookupWithAutoImport(ctx, ctx.scope, getSymId(relc), relc)
              skip relc                       # past the target symbol
              if tsym != nil:
                ctx.rodataRebases.add (owner: sym, blobOff: blobOff.int, target: tsym)
            skip rc
      else:
        if sym.offset == -1:
          let labId = ctx.buf.createLabel()
          sym.offset = int(labId)
        ctx.buf.defineLabel(LabelId(sym.offset))
        var rc = n                            # (rodata :name "str" (reloc off sym)*)
        into rc:
          skip rc                             # name (already have sym)
          let s = getStr(rc); skip rc
          for ch in s: ctx.buf.data.add byte(ch)
          # Optional `(reloc off sym)` children: a field of this blob holds the
          # address of another symbol (vtable/RTTI). Mark the target reachable and
          # record the site so `writeElf` bakes its vaddr into the blob (in `.text`).
          while rc.hasMore:
            var relc = rc
            into relc:
              let blobOff = getInt(relc); skip relc
              let tsym = lookupWithAutoImport(ctx, ctx.scope, getSymId(relc), relc)
              skip relc                       # past the target symbol
              if tsym != nil:
                # One WORD, not a fixed eightbyte: arkham reserves exactly
                # `wordSize()` placeholder bytes for the field (see
                # `constToBytes`), and baking 8 over a 4-byte field overwrites
                # whatever follows it in the blob.
                ctx.rodataSymInits.add (labelId: sym.offset, blobOff: blobOff.int,
                                        sym: tsym, size: asmWordSize())
            skip rc
  of skGvar:
    if declTag == GvarD:
      # Allocate space in .bss section
      let size = stackslots.alignedSize(sym.typ)
      let align = asmSizeOf(sym.typ)
      # `takeLocal` bounds the decl and exposes the optional value via `hasVal`.
      var dn = n
      let lc = takeLocal(dn)
      let labId = ctx.bssBuf.createLabel()
      sym.offset = int(labId)
      ctx.bssBuf.defineLabel(labId)
      if ctx.sinkZeroGvars and
          (not lc.hasVal or (lc.val.kind == IntLit and getInt(lc.val) == 0)):
        # A zero global goes to the zero region, which `placeZeroGvars` puts
        # above every initialized byte: the file then stops at the last
        # initialized global and the loader zero-fills the rest (#277). Its
        # `sym.size` is region-relative until then. The type's natural
        # alignment, not its size: a 1 MiB arena must not 1 MiB-align the
        # region; 16 for anything that large keeps SSE access aligned.
        let zalign = if size >= 16: max(asmAlignOf(sym.typ), 16)
                     else: asmAlignOf(sym.typ)
        if zalign > 1:
          ctx.bssZeroOffset = (ctx.bssZeroOffset + zalign - 1) and not (zalign - 1)
        ctx.bssZeroAlign = max(ctx.bssZeroAlign, zalign)
        sym.size = ctx.bssZeroOffset
        ctx.bssZeroSyms.add sym
        ctx.bssZeroOffset += size
        return
      if align > 1:
        ctx.bssOffset = (ctx.bssOffset + align - 1) and not (align - 1)
      sym.size = ctx.bssOffset      # byte offset within .bss (for arm64 adrp+add)
      # A constant-scalar initializer (arkham emits its bits as the gvar's value
      # in `(gvar :name type value?)`): record it so writeElf writes the value into
      # the (writable) .bss image.
      if lc.hasVal and lc.val.kind == IntLit:
        ctx.bssInits.add (off: sym.size.int64, val: getInt(lc.val),
                          size: asmSizeOf(sym.typ))
      elif lc.hasVal and lc.val.kind == Symbol:
        # Symbol-address initializer (a function-pointer hook, or a gvar pointing
        # at another global). Resolve+mark the target (so its body/storage is
        # generated) and record the slot for address baking in writeElf.
        let initName = getSym(lc.val)
        let initSym = lookupWithAutoImport(ctx, ctx.scope, initName, lc.val)
        if initSym != nil:
          ctx.bssSymInits.add (off: sym.size.int64, sym: initSym,
                               size: asmSizeOf(sym.typ))
      elif lc.hasVal and lc.val.kind == StrLit:
        # An AGGREGATE constant initializer — an object/array constructor or a
        # string, laid out by arkham's `constToBytes` as the raw little-endian
        # bytes of the value. Fill the writable image byte-wise, exactly like a
        # `dataConst` rodata blob; zero bytes are already zero in the image.
        # Trailing `(reloc <off> <sym>)` children name the fields holding a
        # symbol ADDRESS, which only the final layout knows — same treatment as
        # the scalar symbol case above, one entry per field.
        let s = getStr(lc.val)
        for i, ch in s:
          if ch != '\0':
            ctx.bssInits.add (off: int64(sym.size + i), val: int64(ch), size: 1)
        var rc = n                            # (gvar :name type "bytes" (reloc …)*)
        into rc:
          skip rc                             # name
          skip rc                             # type
          skip rc                             # the byte blob
          while rc.hasMore:
            var relc = rc
            into relc:
              let blobOff = getInt(relc); skip relc
              let tsym = lookupWithAutoImport(ctx, ctx.scope, getSymId(relc), relc)
              skip relc                       # past the target symbol
              if tsym != nil:
                # One WORD, matching the placeholder arkham reserved — the same
                # rule as the rodata relocation above.
                ctx.bssSymInits.add (off: int64(sym.size) + blobOff, sym: tsym,
                                     size: asmWordSize())
            skip rc
      ctx.bssOffset += size
  of skTvar:
    if declTag == TvarD:
      let size = stackslots.alignedSize(sym.typ)
      if ctx.target.format == ImageFormat.MachO:
        # macOS TLV: give the variable a descriptor index and a byte offset in
        # the per-thread storage region, and bake a literal initializer (if any)
        # into the __thread_data template dyld copies on first access per thread.
        let align = max(asmSizeOf(sym.typ), 1)
        while (ctx.tlvData.len mod align) != 0: ctx.tlvData.add 0
        sym.offset = ctx.tlvSyms.len    # descriptor index
        sym.size = ctx.tlvData.len      # byte offset within the per-thread region
        ctx.tlvSyms.add sym
        # Parse the optional initializer: (tvar :name type value?)
        var dn = n
        let lc = takeLocal(dn)
        var initVal = 0'i64
        if lc.hasVal and lc.val.kind == IntLit: initVal = getInt(lc.val)
        for i in 0 ..< size:
          ctx.tlvData.add byte((initVal shr (8 * i)) and 0xFF)
      else:
        allocTlsSlotX64(ctx, sym, n)
  else:
    discard  # Types and other symbols don't need code generation

proc processReachableSymbols(ctx: var GenContext) =
  ## Process all pending symbols until queue is empty
  while ctx.pendingSymbols.len > 0:
    let id = ctx.pendingSymbols.pop()
    if id in ctx.generatedSymbols:
      continue

    # Handle deduplication
    let canonical = canonicalOf(ctx, id)
    if canonical != id and canonical in ctx.generatedSymbols:
      continue  # Already generated the canonical version

    # Find the symbol by its interned qualified name (nominal identity).
    let sym = ctx.scope.lookup(id)
    if sym != nil:
      generateSymbol(ctx, sym)

proc setupWinEntry(ctx: var GenContext) =
  ## Synthesize the PE entry stub — the Windows counterpart of `setupTls`'s prologue.
  ##
  ## arkham's `main.0` has the C signature `main(argc, argv, envp)` and reads those
  ## three from its argument registers, which on Linux the entry prologue fills from
  ## the stack block the kernel hands over. Windows hands the entry point NOTHING:
  ## the command line is fetched from `GetCommandLineW`, and every register is
  ## undefined. So zero them — `paramCount()` then reports no arguments rather than
  ## `main` storing garbage into `cmdCount`/`cmdLine`/`nimEnviron` and every later
  ## `paramStr` walking a wild pointer. (Wiring the real command line through
  ## `GetCommandLineW` + `CommandLineToArgvW` is a separate step.)
  if not ctx.target.win64Abi or ctx.entrySym == nil: return
  ctx.winEntryOffset = ctx.buf.data.len
  x86.emitMovImmToReg(ctx.buf.data, x86.RDI, 0)             # argc = 0
  x86.emitMovImmToReg(ctx.buf.data, x86.RSI, 0)             # argv = nil
  x86.emitMovImmToReg(ctx.buf.data, x86.RDX, 0)             # envp = nil
  x86.emitJmp(ctx.buf, LabelId(ctx.entrySym.offset))        # → real entry

proc setupWinCrtMain(ctx: var GenContext) =
  ## The COFF object's `main`: the crt's `mainCRTStartup` calls it as a C function,
  ## i.e. with the Win64 convention: argc/argv/envp in rcx/rdx/r8, and rdi, rsi and
  ## xmm6–15 preserved. arkham's `main.0` has the internal convention (SysV
  ## registers, all xmm volatile), so the stub is an adapter: save what Win64 says
  ## the callee keeps, move the arguments over, CALL the entry, restore, return its
  ## status (eax, untouched). The stub is the Windows counterpart of Linux's `main`
  ## being `main.0` itself, which the SysV crt can call directly.
  ##
  ## Its prologue saves xmm registers, which `ProcUnwind` has no step for, so the
  ## stub's `UNWIND_INFO` is built here, next to the bytes it describes.
  const
    UwopPushNonvol = 0'u8
    UwopAllocLarge = 1'u8
    UwopSaveXmm128 = 8'u8
    XmmArea = 10 * 16
    Alloc = XmmArea + 8          # entry rsp ≡ 8 (mod 16), two pushes keep it so,
                                 # `+ 8` makes the save area and the call aligned
  if not ctx.target.win64Abi or ctx.entrySym == nil: return
  let start = ctx.buf.data.len
  ctx.winEntryOffset = start
  x86.emitPush(ctx.buf.data, x86.RSI)
  let afterRsi = ctx.buf.data.len - start
  x86.emitPush(ctx.buf.data, x86.RDI)
  let afterRdi = ctx.buf.data.len - start
  x86.emitSubImm(ctx.buf.data, x86.RSP, int32(Alloc))
  let afterAlloc = ctx.buf.data.len - start
  var afterXmm = default(array[10, int])
  for i in 0 ..< 10:
    x86.emitMovdquStore(ctx.buf.data,
                        x86.MemoryOperand(base: x86.RSP, displacement: int32(16 * i)),
                        x86.XmmRegister(6 + i))
    afterXmm[i] = ctx.buf.data.len - start
  if ctx.tlsOffset > 0 and ctx.winTlsDeltaSym != nil:
    # Where the program's `.tls$` sits in the crt's template, for every thread-local
    # address to add (see `winTlsDelta`): both addresses are RIP-relative, so no
    # base relocation is involved and ASLR cannot skew it. Nothing of the program
    # runs before this — its threads are started from `main.0`.
    ctx.bssOffset = (ctx.bssOffset + 7) and not 7
    ctx.winTlsDeltaSym.size = ctx.bssOffset
    ctx.bssOffset += 8
    let tlsPos = x86.emitLeaRipPlaceholder(ctx.buf, x86.R10)   # r10 = &.tls$
    let startPos = x86.emitLeaRipPlaceholder(ctx.buf, x86.R11) # r11 = &_tls_start
    ctx.winTlsSites = (tlsPos, startPos)
    x86.emitSub(ctx.buf.data, x86.R10, x86.R11)
    let pos = x86.emitMovRipPlaceholder(ctx.buf, x86.R10, 64, signed = false,
                                        isLoad = false)
    ctx.gvarSites.add (pos, ctx.winTlsDeltaSym)
  x86.emitMov(ctx.buf.data, x86.RDI, x86.RCX)              # argc
  x86.emitMov(ctx.buf.data, x86.RSI, x86.RDX)              # argv
  x86.emitMov(ctx.buf.data, x86.RDX, x86.R8)               # envp
  x86.emitCall(ctx.buf, LabelId(ctx.entrySym.offset))      # eax = main.0(argc, argv, envp)
  for i in 0 ..< 10:
    x86.emitMovdquLoad(ctx.buf.data, x86.XmmRegister(6 + i),
                       x86.MemoryOperand(base: x86.RSP, displacement: int32(16 * i)))
  x86.emitAddImm(ctx.buf.data, x86.RSP, int32(Alloc))      # the epilogue proper: the
  x86.emitPop(ctx.buf.data, x86.RDI)                       # unwinder recognizes exactly
  x86.emitPop(ctx.buf.data, x86.RSI)                       # `add rsp; pop…; ret`
  x86.emitRet(ctx.buf.data)
  ctx.winCrtMainEnd = ctx.buf.data.len
  # UNWIND_INFO, codes in DESCENDING prologue offset (the unwinder undoes the
  # prologue backwards from the faulting PC).
  var codes: seq[byte] = @[]
  for i in countdown(9, 0):
    codes.add byte(afterXmm[i])
    codes.add UwopSaveXmm128 or byte((6 + i) shl 4)
    codes.add byte(i); codes.add 0'u8                      # offset / 16, as a u16
  codes.add byte(afterAlloc)
  codes.add UwopAllocLarge                                 # OpInfo 0: size / 8 as a u16
  codes.add byte(Alloc div 8); codes.add 0'u8
  codes.add byte(afterRdi); codes.add UwopPushNonvol or byte(int(x86.RDI) shl 4)
  codes.add byte(afterRsi); codes.add UwopPushNonvol or byte(int(x86.RSI) shl 4)
  ctx.winCrtMainUnwind = @[1'u8, byte(afterXmm[9]), byte(codes.len div 2), 0'u8]
  ctx.winCrtMainUnwind.add codes
  if (codes.len div 2) mod 2 != 0:                         # the array is DWORD-aligned
    ctx.winCrtMainUnwind.add 0'u8; ctx.winCrtMainUnwind.add 0'u8

proc setupLinuxA64Entry(ctx: var GenContext) =
  ## Synthesize the AArch64/Linux entry stub — the counterpart of `setupTls`'s
  ## argc/argv tail on x86-64.
  ##
  ## arkham's `main.0` has the C signature `main(argc, argv, envp)` and reads the
  ## three from x0/x1/x2 straight into the `cmdCount`/`cmdLine`/`nimEnviron` globals
  ## that `std/cmdline` and `std/envvars` are built on. The kernel does NOT put them
  ## in registers: at process entry SP points at the argument block — argc is the
  ## word at [sp], argv[0] follows at [sp+8] — and the registers are undefined. With
  ## no stub the ELF entry was `main.0` itself, so `cmdCount` took whatever x0 held
  ## and `paramCount()` reported -1 (argc 0 ⇒ count = argc-1).
  ##
  ## Unlike x86-64 this is unconditional: AArch64 needs no TLS prologue to hang the
  ## argument setup off, so the stub exists purely for this.
  if ctx.target.cpu != Cpu.Arm64 or ctx.target.os != TargetOS.Linux or
     ctx.entrySym == nil: return
  # Same 4-alignment rule as a proc body (see `pass2Proc`): the stub is appended
  # to a `.text` whose last bytes are a lazily emitted rodata blob of arbitrary
  # length, and the ELF entry must land on an instruction boundary or the very
  # first `ldr` takes SIGBUS.
  while (ctx.buf.data.len and 3) != 0: ctx.buf.data.add 0'u8
  ctx.entryStubOffset = ctx.buf.data.len
  arm64.emitLdr(ctx.buf.data, arm64.X0, arm64.SP, 0'i32)      # x0 = argc
  arm64.emitAddImm(ctx.buf.data, arm64.X1, arm64.SP, 8'u16)   # x1 = &argv[0]
  # envp sits past argv[0..argc-1] and its NULL terminator, i.e. at &argv[argc+1]:
  # `x2 = x1 + 8*argc + 8`. argc is a full 64-bit word on the stack even though
  # `main` types it `(i 32)`, so the shifted add is exact.
  arm64.emitAddShifted(ctx.buf.data, arm64.X2, arm64.X1, arm64.X0, 3'u8)
  arm64.emitAddImm(ctx.buf.data, arm64.X2, arm64.X2, 8'u16)   # x2 = &envp[0]
  arm64.emitB(ctx.buf, LabelId(ctx.entrySym.offset))          # → real entry

proc setupTls(ctx: var GenContext) =
  ## nifasm owns the per-thread TLS. After every bundled tvar has an FS offset
  ## (`ctx.tlsOffset`), reserve the unified `arkham.tls.0` block in `.bss` (sized
  ## for all modules' tvars) and synthesize the entry prologue that points FS at it
  ## via `arch_prctl(ARCH_SET_FS, &arkham.tls.0)`, then jumps to the real entry.
  ## Nim thread-locals have no initializers, so the block is just zeroed `.bss`.
  ## x86-64 only (AArch64 TLS uses a different mechanism, not yet implemented).
  const ArchSetFs = 0x1002      # arch_prctl(2) ARCH_SET_FS
  const ArchPrctlNr = 158       # x86-64 syscall number for arch_prctl
  const Amd64SetFsbase = 129    # FreeBSD sysarch(2) AMD64_SET_FSBASE
  const SysarchNr = 165         # FreeBSD syscall number for sysarch
  if ctx.target.cpu != Cpu.Amd64 or ctx.target.os notin {TargetOS.Linux, TargetOS.FreeBSD} or
     ctx.tlsOffset == 0: return
  if ctx.tlsBlockSym == nil or ctx.entrySym == nil: return
  # Reserve the per-thread block in .bss (16-byte aligned); its address is the FS
  # base, and every tvar lives at `FS:[its offset]` within it.
  ctx.bssOffset = (ctx.bssOffset + 15) and not 15
  ctx.tlsBlockSym.size = ctx.bssOffset
  ctx.bssOffset += (ctx.tlsOffset + 15) and not 15
  # Now that the block has its `.bss` offset, every tvar's literal initializer is at
  # a known image address: bake it in like a gvar's (`allocTlsSlotX64`).
  for it in ctx.tlsInits:
    ctx.bssInits.add (off: int64(ctx.tlsBlockSym.size) + it.off, val: it.val,
                      size: it.size)
  # Synthesize the FS-setup prologue at the end of .text — it becomes the ELF entry
  # (see writeElf) and tail-jumps to the program's real entry proc.
  ctx.entryStubOffset = ctx.buf.data.len
  let pos = x86.emitLeaRipPlaceholder(ctx.buf, x86.RSI)     # lea rsi, [rip+arkham.tls.0]
  ctx.gvarSites.add (pos, ctx.tlsBlockSym)
  # The self-pointer at offset 0: the block records where it is, so `&threadvar`
  # can be computed from FS at run time. The main thread's is filled here; a
  # thread the runtime creates fills its own (see `std/rawthreads`).
  x86.emitMov(ctx.buf.data, x86.MemoryOperand(base: x86.RSI), x86.RSI)
  if ctx.target.os == TargetOS.FreeBSD:
    # FreeBSD's `sysarch(AMD64_SET_FSBASE, &base)` reads the base THROUGH its
    # pointer argument — and the self-pointer just stored makes `rsi` exactly
    # such a pointer. sysarch clobbers rdx (the second result word), which is
    # recomputed below anyway.
    x86.emitMovImmToReg(ctx.buf.data, x86.RDI, Amd64SetFsbase)
    x86.emitMovImmToReg(ctx.buf.data, x86.RAX, SysarchNr)
  else:
    x86.emitMovImmToReg(ctx.buf.data, x86.RDI, ArchSetFs)
    x86.emitMovImmToReg(ctx.buf.data, x86.RAX, ArchPrctlNr)
  x86.emitSyscall(ctx.buf.data)                             # arch_prctl / sysarch
  # Hand the kernel-provided argc/argv to `main(argc, argv)` the way a C crt0 would.
  # At process entry the SysV ABI puts argc at [rsp] and argv[0] at [rsp+8] (NOT in
  # rdi/rsi — the kernel zeroes the registers), and the prologue above leaves rsp
  # untouched. main's full signature takes argc in rdi (param 0) and argv in rsi
  # (param 1); without this they were garbage, so `cmdCount`/`cmdLine` stayed 0 and
  # `paramCount()` returned -1 (every `paramStr` was empty).
  x86.emitMov(ctx.buf.data, x86.RDI, x86.MemoryOperand(base: x86.RSP))            # rdi = argc
  x86.emitLea(ctx.buf.data, x86.RSI, x86.MemoryOperand(base: x86.RSP, displacement: 8'i32))  # rsi = &argv[0]
  # main's 3rd arg (rdx) = the environment block. After argv[0..argc-1] and the NULL
  # terminator, the kernel lays out `envp` at `&argv[argc+1]`. With rdi=argc and
  # rsi=&argv[0]: `envp = rsi + 8*(argc+1) = rsi + 8*argc + 8`. (genMainProc stores
  # this into the `nimEnviron` global; std/envvars + std/posix read it under
  # `-d:nimNativeIo`, matching how rsi feeds `cmdLine`.)
  x86.emitLea(ctx.buf.data, x86.RDX, x86.MemoryOperand(base: x86.RSI, index: x86.RDI,
                                                       scale: 8, displacement: 8'i32, hasIndex: true))  # rdx = &envp[0]
  x86.emitJmp(ctx.buf, LabelId(ctx.entrySym.offset))        # → real entry

proc setupEfiEntry(ctx: var GenContext) =
  ## The entry of a UEFI application. The firmware CALLS it, Win64-style:
  ## ImageHandle in rcx, the SystemTable pointer in rdx, and rdi, rsi and
  ## xmm6–15 owed back on return — while arkham's entry proc is SysV like every
  ## other proc in the image. So this is `setupWinCrtMain`'s adapter with two
  ## additions and no crt:
  ##
  ## * the two arguments go into `arkham.efiargs.0` (the `EfiArgs` intrinsic
  ##   reads them there) rather than into `main`'s parameters, which mean argc,
  ##   argv and envp — a firmware application has none of those, so they are 0;
  ## * the thread-local block is the Linux one, reached through FS — and with no
  ##   kernel to ask, the stub sets the FS base itself with `wrmsr`. It runs in
  ##   ring 0, which is the whole difference from `arch_prctl`.
  ##
  ## `main` returns its status in eax, and that is the `EFI_STATUS` the firmware
  ## receives: 0 is `EFI_SUCCESS`.
  const
    XmmArea = 10 * 16
    Alloc = XmmArea + 8          # entry rsp ≡ 8 (mod 16), two pushes keep it so,
                                 # `+ 8` makes the save area and the call aligned
    Ia32FsBase = 0xC000_0100     # the MSR holding FS's base in long mode
  if not ctx.target.efiApp or ctx.entrySym == nil: return
  ctx.bssOffset = (ctx.bssOffset + 15) and not 15
  ctx.efiArgsSym.size = ctx.bssOffset
  ctx.bssOffset += 16
  let hasTls = ctx.tlsOffset > 0 and ctx.tlsBlockSym != nil
  if hasTls:
    # Reserved and initialized exactly as `setupTls` does it for Linux.
    ctx.bssOffset = (ctx.bssOffset + 15) and not 15
    ctx.tlsBlockSym.size = ctx.bssOffset
    ctx.bssOffset += (ctx.tlsOffset + 15) and not 15
    for it in ctx.tlsInits:
      ctx.bssInits.add (off: int64(ctx.tlsBlockSym.size) + it.off, val: it.val,
                        size: it.size)
  ctx.winEntryOffset = ctx.buf.data.len
  x86.emitPush(ctx.buf.data, x86.RSI)
  x86.emitPush(ctx.buf.data, x86.RDI)
  x86.emitSubImm(ctx.buf.data, x86.RSP, int32(Alloc))
  for i in 0 ..< 10:
    x86.emitMovdquStore(ctx.buf.data,
                        x86.MemoryOperand(base: x86.RSP, displacement: int32(16 * i)),
                        x86.XmmRegister(6 + i))
  let argsPos = x86.emitLeaRipPlaceholder(ctx.buf, x86.RAX)   # rax = &arkham.efiargs.0
  ctx.gvarSites.add (argsPos, ctx.efiArgsSym)
  x86.emitMov(ctx.buf.data, x86.MemoryOperand(base: x86.RAX), x86.RCX)  # ImageHandle
  x86.emitMov(ctx.buf.data, x86.MemoryOperand(base: x86.RAX, displacement: 8'i32),
              x86.RDX)                                                  # SystemTable
  if hasTls:
    let tlsPos = x86.emitLeaRipPlaceholder(ctx.buf, x86.RSI)  # rsi = &arkham.tls.0
    ctx.gvarSites.add (tlsPos, ctx.tlsBlockSym)
    # The self-pointer at offset 0, as on Linux (see `setupTls`).
    x86.emitMov(ctx.buf.data, x86.MemoryOperand(base: x86.RSI), x86.RSI)
    x86.emitMovImmToReg(ctx.buf.data, x86.RCX, Ia32FsBase)
    x86.emitMov(ctx.buf.data, x86.RAX, x86.RSI)               # eax = low half
    x86.emitMov(ctx.buf.data, x86.RDX, x86.RSI)
    x86.emitShr(ctx.buf.data, x86.RDX, 32)                    # edx = high half
    x86.emitFixed(ctx.buf.data, [0x0F'u8, 0x30])              # wrmsr
  x86.emitMovImmToReg(ctx.buf.data, x86.RDI, 0)               # argc = 0
  x86.emitMovImmToReg(ctx.buf.data, x86.RSI, 0)               # argv = nil
  x86.emitMovImmToReg(ctx.buf.data, x86.RDX, 0)               # envp = nil
  x86.emitCall(ctx.buf, LabelId(ctx.entrySym.offset))         # eax = main.0(0, nil, nil)
  for i in 0 ..< 10:
    x86.emitMovdquLoad(ctx.buf.data, x86.XmmRegister(6 + i),
                       x86.MemoryOperand(base: x86.RSP, displacement: int32(16 * i)))
  x86.emitAddImm(ctx.buf.data, x86.RSP, int32(Alloc))
  x86.emitPop(ctx.buf.data, x86.RDI)
  x86.emitPop(ctx.buf.data, x86.RSI)
  x86.emitRet(ctx.buf.data)

const
  OsStartHook = "nimOsStart.0."   ## `proc nimOsStart(tls: pointer)`, before `main`
  OsExitHook = "nimOsExit.0."     ## `proc nimOsExit(status: int32) {.noreturn.}`

proc findOsHooks(ctx: var GenContext) =
  ## A freestanding program's OS module (nimony `--os:PATH`) defines the two
  ## procs its entry stub calls, `nimOsStart` and `nimOsExit`. They are found by
  ## name among the modules the program has loaded so far — the OS module is
  ## part of `system`, which `main` always reaches — and marked used, so they
  ## are generated with everything else `main` needs.
  if ctx.target.os != TargetOS.Freestanding or ctx.entrySym == nil: return
  var n = beginRead(ctx.modules.getOrQuit(MainModuleName).buf)
  # The main module's own first (its names carry no module suffix), then
  # every other.
  ctx.osStartSym = ctx.scope.lookup(ctx.symIdOf("nimOsStart.0"))
  ctx.osExitSym = ctx.scope.lookup(ctx.symIdOf("nimOsExit.0"))
  if ctx.osStartSym != nil: discard lookupWithAutoImport(ctx, ctx.scope, "nimOsStart.0", n)
  if ctx.osExitSym != nil: discard lookupWithAutoImport(ctx, ctx.scope, "nimOsExit.0", n)
  var mods: seq[string] = @[]
  for name in ctx.modules.keys:
    if name != MainModuleName: mods.add name
  for m in mods:
    if ctx.osStartSym == nil:
      ctx.osStartSym = lookupWithAutoImport(ctx, ctx.scope, OsStartHook & m, n)
    if ctx.osExitSym == nil:
      ctx.osExitSym = lookupWithAutoImport(ctx, ctx.scope, OsExitHook & m, n)
  if ctx.osExitSym == nil:
    quit "nifasm: a freestanding program needs `proc nimOsExit(status: int32)` " &
         "(`exportc`, in its OS module) to end with main's result"

proc callHook(ctx: var GenContext; sym: Symbol) =
  if sym.offset == -1:
    sym.offset = int(ctx.buf.createLabel())
  x86.emitCall(ctx.buf, LabelId(sym.offset))

proc setupFreestandingEntry(ctx: var GenContext) =
  ## The entry of a program for a kernel nifasm knows nothing about (`elf_x64`;
  ## nimony `--os:PATH`). Everything kernel-specific is the OS module's; the
  ## stub only orders it, entered with rsp 16-byte aligned:
  ##
  ## * the thread-local block, reserved as `setupTls` does for Linux, with its
  ##   self-pointer at offset 0, goes to `nimOsStart(block)` — whose job is to
  ##   make it the FS base. Without thread-locals there is no call, and with
  ##   them and no `nimOsStart` the program is refused;
  ## * `main.0(0, nil, nil)`: such a kernel passes arguments its own way;
  ## * `nimOsExit(status)` with main's result, which does not return (the `ud2`
  ##   after it says so to anyone reading).
  if ctx.target.os != TargetOS.Freestanding or ctx.entrySym == nil: return
  let hasTls = ctx.tlsOffset > 0 and ctx.tlsBlockSym != nil
  if hasTls:
    if ctx.osStartSym == nil:
      quit "nifasm: this program has thread-locals, so its OS module must define " &
           "`proc nimOsStart(tls: pointer)` (`exportc`) to point FS at their block"
    ctx.bssOffset = (ctx.bssOffset + 15) and not 15
    ctx.tlsBlockSym.size = ctx.bssOffset
    ctx.bssOffset += (ctx.tlsOffset + 15) and not 15
    for it in ctx.tlsInits:
      ctx.bssInits.add (off: int64(ctx.tlsBlockSym.size) + it.off, val: it.val,
                        size: it.size)
  ctx.entryStubOffset = ctx.buf.data.len
  if hasTls:
    let pos = x86.emitLeaRipPlaceholder(ctx.buf, x86.RDI)   # rdi = &arkham.tls.0
    ctx.gvarSites.add (pos, ctx.tlsBlockSym)
    x86.emitMov(ctx.buf.data, x86.MemoryOperand(base: x86.RDI), x86.RDI)
    let start = ctx.osStartSym      # a copy: `ctx` is passed as `var`
    callHook(ctx, start)
  x86.emitMovImmToReg(ctx.buf.data, x86.RDI, 0)               # argc = 0
  x86.emitMovImmToReg(ctx.buf.data, x86.RSI, 0)               # argv = nil
  x86.emitMovImmToReg(ctx.buf.data, x86.RDX, 0)               # envp = nil
  x86.emitCall(ctx.buf, LabelId(ctx.entrySym.offset))         # eax = main.0(0, nil, nil)
  x86.emitMov(ctx.buf.data, x86.RDI, x86.RAX)                 # edi = status
  let exit = ctx.osExitSym
  callHook(ctx, exit)
  x86.emitFixed(ctx.buf.data, [0x0F'u8, 0x0B])                # ud2

proc setupTlsWin(ctx: var GenContext) =
  ## Windows thread-locals. Where `setupTls` reserves one `.bss` block and points
  ## FS at it per thread, this hands the whole job to the loader: `.tls` carries a
  ## TEMPLATE of one thread's block, and the loader copies it for every thread the
  ## process ever creates — `CreateThread`'d ones included — leaving a pointer to
  ## that copy in `TEB->ThreadLocalStoragePointer[*AddressOfIndex]`. So there is no
  ## entry prologue here and no per-thread hook anywhere: a thread has its
  ## thread-locals before it runs its first instruction.
  ##
  ## The tvar offsets themselves are the ones `allocTlsSlotX64` already handed out;
  ## the template is indexed by exactly those, so `arkham.tls.self.0` still owns
  ## offset 0 (unused here — Windows finds the block through the TEB, not through a
  ## self-pointer) and every real tvar sits where its `lea` says it does.
  if not ctx.target.win64Abi or ctx.tlsOffset == 0: return
  if ctx.winTlsIndexSym == nil: return
  ctx.winTlsTemplate = newSeq[byte]((ctx.tlsOffset + 15) and not 15)
  for it in ctx.tlsInits:
    for i in 0 ..< it.size:
      let at = it.off.int + i
      if at < ctx.winTlsTemplate.len:
        ctx.winTlsTemplate[at] = byte((it.val shr (8 * i)) and 0xFF)
  # The index cell is an ordinary writable global; the loader fills it before any
  # of our code runs. 8-byte aligned so arkham's 64-bit load of it is aligned.
  ctx.bssOffset = (ctx.bssOffset + 7) and not 7
  ctx.winTlsIndexSym.size = ctx.bssOffset
  ctx.bssOffset += TlsIndexCellBytes

proc writeFirmware(ctx: var GenContext; outfile: string; memMap: elf32.MemoryMap) =
  ## The bare-metal image: what precedes the code (vector table, reset jump, or
  ## nothing) and where it is loaded are properties of the core, not of an OS.
  case ctx.target.cpu
  of Cpu.Rv32:
    # A firmware image, not a hosted executable — but unlike Cortex-M there is
    # no vector table at its head, so the code starts at the load address and
    # `absBase` is that address exactly. See `writerv32.nim`.
    ctx.buf.absBase = Rv32LoadAddr
    finalize(ctx.buf)
    var code: seq[byte] = newSeq[byte](ctx.buf.data.len)
    for i in 0 ..< ctx.buf.data.len: code[i] = ctx.buf.data[i]
    # The entry is the ENTRY PROC, not the first byte emitted. Those coincide
    # today only because `pass2` generates `_start`/`main.0` eagerly the moment
    # it sees one; nothing guarantees it, and a wrong entry starts executing
    # some other proc's prologue with no diagnostic.
    var entryOff = 0
    if ctx.entrySym != nil:
      let pos = ctx.buf.getLabelPosition(LabelId(ctx.entrySym.offset))
      if pos < 0:
        quit "nifasm: entry point '" & ctx.nameOf(ctx.entrySym.name) &
             "' has no address"
      entryOff = pos
    try:
      writeFile(outfile, writeRv32Image(ctx, code, entryOff))
    except:
      quit "nifasm: cannot write " & outfile
  of Cpu.CortexM:
    # A firmware image, not a hosted executable: vector table, then code.
    #
    # `absBase` is what makes the MOVW+MOVT absolute relocations correct: those
    # carry a label's real ADDRESS, and the code is loaded 8 bytes above the
    # image base because the vector table sits there. Without it every
    # `(adr …)` would resolve 8 bytes low — near enough to look plausible and
    # read the wrong bytes.
    ctx.buf.absBase = memMap.flashBase + uint32(ctx.interruptTableBytes)
    finalize(ctx.buf)
    var code: seq[byte] = newSeq[byte](ctx.buf.data.len)
    for i in 0 ..< ctx.buf.data.len: code[i] = ctx.buf.data[i]
    # The reset vector points at the ENTRY PROC, not at the first byte emitted.
    # Those coincide today only because `pass2` generates `_start`/`main.0`
    # eagerly the moment it sees it; nothing guarantees that, and a wrong reset
    # vector starts executing some other proc's prologue with no diagnostic.
    # A module of bare top-level statements has no entry symbol, and there 0 is
    # genuinely right.
    var entryOff = 0
    if ctx.entrySym != nil:
      let pos = ctx.buf.getLabelPosition(LabelId(ctx.entrySym.offset))
      if pos < 0:
        quit "nifasm: entry point '" & ctx.nameOf(ctx.entrySym.name) &
             "' has no address"
      entryOff = pos
    try:
      writeFile(outfile, writeCortexMImage(ctx, code, entryOff, memMap))
    except:
      quit "nifasm: cannot write " & outfile
  of Cpu.Avr:
    # A firmware image: a reset `jmp`, then the code.
    #
    # `absBase` is the reset vector's four bytes, and it is load-bearing: a
    # label's position is measured inside `ctx.buf`, which does not contain the
    # vector, while the finished image prepends it. Without this every `call`
    # and `jmp` resolves four bytes low — which on this machine is two words,
    # so it lands on a real instruction in the middle of the intended proc and
    # runs. The flash base itself contributes nothing: the core begins
    # executing at 0 and no board says otherwise.
    ctx.buf.absBase = uint32(ResetVectorBytes)
    finalize(ctx.buf)
    var code: seq[byte] = newSeq[byte](ctx.buf.data.len)
    for i in 0 ..< ctx.buf.data.len: code[i] = ctx.buf.data[i]
    # The reset vector points at the ENTRY PROC, not at the first byte emitted.
    # Those coincide today only because `pass2` generates the entry eagerly the
    # moment it sees it; nothing guarantees that, and a wrong reset vector
    # starts executing some other proc's prologue with no diagnostic.
    var entryOff = 0
    if ctx.entrySym != nil:
      let pos = ctx.buf.getLabelPosition(LabelId(ctx.entrySym.offset))
      if pos < 0:
        quit "nifasm: entry point '" & ctx.nameOf(ctx.entrySym.name) &
             "' has no address"
      entryOff = pos
    try:
      writeFile(outfile, writeAvrImage(ctx, code, entryOff))
    except:
      quit "nifasm: cannot write " & outfile
  of Cpu.Amd64, Cpu.Arm64:
    quit "nifasm: no firmware image layout for " & $ctx.target.cpu

proc assemble*(filename, outfile: string; symMap = false; emitObj = false;
               listing = ""; debugInfo = true;
               memMap = elf32.defaultMemoryMap(); imageBase = 0'u64) =
  var buf = parseFromFile(filename, sharedTags = asmTags)
  # The main module's pool is shared with every foreign module (getDecl is passed
  # `ctx.pool`), so a `SymId` from ANY cursor is a valid key in the one scope table.
  # Captured before the `move buf` below so the ref keeps the pool alive regardless.
  let mainPool = buf.pool

  # Extract base directory from filename
  let baseDir = filename.splitFile.dir
  # The module being assembled — its symbol suffix (e.g. `foo.asm.nif` → "foo"), so a
  # `name.0.foo` reference resolves to a local definition instead of a foreign import.
  let thisModule = extractModuleSuffix(filename)

  var ctx = newGenContext(mainPool, baseDir, thisModule,
                          symMap = symMap, emitObj = emitObj,
                          debugInfo = debugInfo, listing = listing)
  let scope = ctx.rootScope

  # Store main module. `beginRead` BEFORE the move forces the buffer's
  # CursorOwner into existence, which takes a tracked ref on its pool/tags. The
  # move's `=wasMoved` ARC-decrements the moved-from buffer's `pool`; without the
  # owner's ref that would free a pool no cursor yet protects (the classic
  # "beginRead-after-move" heap bug, see [[reindex-tool]]).
  discard beginRead(buf)
  ctx.modules[MainModuleName] = LoadedModule(buf: move buf, loaded: true)

  # The unified per-thread TLS block is owned by nifasm, not any single module
  # (arkham only references it for `&tvar`/`FS:[off]`). Define it up front so those
  # references resolve; it's pre-marked generated (nifasm sizes + allocates it in
  # `setupTls` once all bundled tvars are known) and FS is set in the entry prologue.
  ctx.tlsBlockSym = Symbol(name: ctx.symIdOf("arkham.tls.0"), kind: skGvar,
                           typ: Type(kind: UIntT, bits: 8), offset: -1)
  scope.define(ctx.tlsBlockSym)
  ctx.generatedSymbols.incl ctx.symIdOf("arkham.tls.0")

  # A UEFI application's two firmware arguments, which the entry stub stores and
  # the `EfiArgs` intrinsic reads (`setupEfiEntry`). Inert on every other target:
  # nothing references it, and only the UEFI stub gives it a `.bss` slot.
  ctx.efiArgsSym = Symbol(name: ctx.symIdOf(EfiArgsSymbol), kind: skGvar,
                          typ: Type(kind: UIntT, bits: 64), offset: -1)
  scope.define(ctx.efiArgsSym)
  ctx.generatedSymbols.incl ctx.symIdOf(EfiArgsSymbol)

  # Same treatment for the stack-trace table's label: nifasm owns the data, so it
  # owns the symbol. Defining it up front is what lets `lea D, (lab arkham.traceinfo.0)`
  # resolve like any other label instead of sending `lookupWithAutoImport` off to
  # look for a module named `traceinfo`. Its LabelId is created after the pass-2
  # buffer reset below (the reset restarts label numbering).
  ctx.traceSym = Symbol(name: ctx.symIdOf(TraceInfoSymbol), kind: skLabel, offset: -1)
  scope.define(ctx.traceSym)
  ctx.generatedSymbols.incl ctx.symIdOf(TraceInfoSymbol)

  # And for the thread-local-block size cell, which is the same arrangement once
  # more: nifasm owns the bytes, so it owns the symbol, and defining it here is
  # what lets `lea D, (lab arkham.tlssize.0)` resolve as a label.
  ctx.tlsSizeSym = Symbol(name: ctx.symIdOf(TlsSizeSymbol), kind: skLabel, offset: -1)
  scope.define(ctx.tlsSizeSym)
  ctx.generatedSymbols.incl ctx.symIdOf(TlsSizeSymbol)

  # The block's self-pointer: an ordinary thread-local at offset 0, pre-allocated
  # so `allocTlsSlotX64` never hands that slot to a variable. arkham reads it to
  # get the FS base — `&threadvar` is `FS:[0] + offset`, because x86-64 has a
  # FS-relative load but no FS-relative `lea`, and the main thread's block
  # address (which is what a RIP-relative `lea` gives) is the wrong answer on
  # every other thread.
  ctx.tlsSelfSym = Symbol(name: ctx.symIdOf(TlsSelfSymbol), kind: skTvar,
                          typ: Type(kind: UIntT, bits: 64), offset: 0)
  scope.define(ctx.tlsSelfSym)
  ctx.generatedSymbols.incl ctx.symIdOf(TlsSelfSymbol)

  # The Windows pair. Both are defined unconditionally — the architecture is only
  # known after `pass1` reads the `(arch …)` directive, and both are inert off
  # Windows: being generated symbols they are skipped by the tvar offset
  # allocation below, and nothing but arkham's PE path ever references them.
  #
  # `arkham.teb.tlsptr.0` is not a variable. It is the TEB field at `gs:0x58`
  # spelled as a thread-local so the segment-operand path encodes it, with
  # `gsFixedSlot` telling that path to use GS and to read `offset` as the TEB
  # displacement rather than a slot in a block nifasm laid out.
  ctx.winTebTlsPtrSym = Symbol(name: ctx.symIdOf(TebTlsPtrSymbol), kind: skTvar,
                               typ: Type(kind: UIntT, bits: 64),
                               offset: TebTlsPtrOffset, gsFixedSlot: true)
  scope.define(ctx.winTebTlsPtrSym)
  ctx.generatedSymbols.incl ctx.symIdOf(TebTlsPtrSymbol)
  # `arkham.tlsindex.0` is an ordinary `.bss` global; `setupTlsWin` gives it its
  # slot once the layout is settled, and the PE TLS directory names its address.
  ctx.winTlsIndexSym = Symbol(name: ctx.symIdOf(TlsIndexSymbol), kind: skGvar,
                              typ: Type(kind: UIntT, bits: 64),
                              size: -1, offset: -1)
  scope.define(ctx.winTlsIndexSym)
  ctx.generatedSymbols.incl ctx.symIdOf(TlsIndexSymbol)
  # A COFF object's `.tls$` offset cell (`winTlsDelta`). No asm-NIF names it, so
  # it is not in scope; `setupWinCrtMain` gives it its slot.
  ctx.winTlsDeltaSym = Symbol(name: ctx.symIdOf("arkham.tlsdelta.0"), kind: skGvar,
                              typ: Type(kind: UIntT, bits: 64), size: -1, offset: -1)

  let mainModule = ctx.modules.getOrQuit(MainModuleName)   # a ref: its `buf` is not `ctx`'s
  var n1 = beginRead(mainModule.buf)
  pass1(n1, scope, ctx, MainModuleName, mainModule.buf)
  if imageBase != 0:
    # Only an executable ELF has a load address of its own choosing: a PE's is
    # the loader's to move, a firmware image's is the board's (`--flash`).
    if ctx.target.format != ImageFormat.Elf or ctx.emitObj:
      quit "nifasm: --image-base applies to an ELF executable only"
    ctx.target.imageBase = imageBase

  # x86-64: a thread-local is read/written as `FS:[sym.offset]` with the
  # displacement baked at the *reference* site (no relocation), so every tvar's
  # offset must be fixed before any code is generated — otherwise a reference
  # compiled before the tvar's lazy `generateSymbol` would capture the default 0.
  # (macOS/A64 resolves tvars through relocated descriptors and allocates lazily.)
  if ctx.target.cpu == Cpu.Amd64 and ctx.target.format != ImageFormat.MachO:
    var tn = beginRead(ctx.modules.getOrQuit(MainModuleName).buf)
    if tn.kind == TagLit and tn.tag == StmtsTagId:
      loopInto tn:
        if tn.kind == TagLit and tagToNifasmDecl(tn.tag) == TvarD:
          let start = tn
          inc tn                              # tvar tag
          if tn.kind == SymbolDef:
            let sym = scope.lookup(getSymId(tn))
            if sym != nil and sym.kind == skTvar and sym.name notin ctx.generatedSymbols:
              allocTlsSlotX64(ctx, sym, start)
              ctx.generatedSymbols.incl sym.name   # don't re-allocate in generateSymbol
          tn = start
        skip tn

  # Only an ELF executable relocates its globals at write time from `sym.size`
  # alone, so only it can lay the zero globals out last (see `placeZeroGvars`).
  ctx.sinkZeroGvars = ctx.target.format == ImageFormat.Elf and not ctx.emitObj

  # Update ctx with proper buffers for pass2
  ctx.buf = initBuffer()
  ctx.bssBuf = initBuffer()
  ctx.traceLabel = ctx.buf.createLabel()
  ctx.traceSym.offset = int(ctx.traceLabel)
  ctx.tlsSizeLabel = ctx.buf.createLabel()
  ctx.tlsSizeSym.offset = int(ctx.tlsSizeLabel)

  # Generate code for entry point (top-level instructions only)
  # This marks symbols as used via lookupWithAutoImport when they are referenced
  var n = beginRead(ctx.modules.getOrQuit(MainModuleName).buf)
  pass2(n, ctx)
  findOsHooks(ctx)

  # Process all pending symbols (both main module and foreign modules)
  # This generates code only for symbols that were actually referenced (dead code elimination)
  processReachableSymbols(ctx)

  # Now that every bundled tvar has an FS offset, reserve the unified TLS block and
  # synthesize the per-target entry stub: the FS base (x86-64), zeroed arguments
  # (Windows), the kernel's argument block (AArch64/Linux). At most one applies.
  appendTraceTable(ctx)
  appendTlsSize(ctx)
  if not ctx.emitObj:
    # A relocatable object has no entry stub: crt's `_start` calls `main`, and
    # libc, not nifasm, points the thread pointer at the static TLS block.
    setupTls(ctx)
    setupLinuxA64Entry(ctx)
    # Nor a TLS directory or a PE entry: on Windows the crt owns both (`_tls_used`,
    # `_tls_index`; `mainCRTStartup`), and the object supplies a `main` for it.
    setupTlsWin(ctx)
    setupWinEntry(ctx)
    setupEfiEntry(ctx)
    setupFreestandingEntry(ctx)
  else:
    setupWinCrtMain(ctx)

  if ctx.emitObj:
    # Relocatable object for the system linker (foreign `.o` / framework linking).
    # Standalone executable emission below is unaffected.
    case ctx.target.format
    of ImageFormat.MachO:
      writeMachOObject(ctx, outfile)
    of ImageFormat.Elf:
      try:
        writeElfObject(ctx, outfile)
      except:
        quit "nifasm: cannot write " & outfile
    of ImageFormat.Pe:
      try:
        writeCoffObject(ctx, outfile)
      except:
        quit "nifasm: cannot write " & outfile
    of ImageFormat.Firmware:
      quit "nifasm: --emit-obj is only supported for macOS arm64, Linux " &
           "x86-64 and arm64, and Windows x86-64"
  else:
    # A memory map describes a BOARD, and only the firmware target has one. Every
    # other arch is handed its address space by a loader, so honouring the flags
    # there is impossible and ignoring them silently is worse than saying so.
    if memMap.given and ctx.target.cpu != Cpu.CortexM:
      quit "nifasm: the memory-map flags apply to the cortex_m target only"
    case ctx.target.format
    of ImageFormat.Elf:
      try:
        writeElf(ctx, outfile)
      except:
        quit "nifasm: cannot write " & outfile
    of ImageFormat.MachO:
      writeMachO(ctx, outfile)
    of ImageFormat.Pe:
      writeExe(ctx, outfile.changeFileExt(if ctx.target.efiApp: "efi" else: "exe"))
    of ImageFormat.Firmware:
      writeFirmware(ctx, outfile, memMap)
  # Close all foreign-module readers
  # Close all foreign-module readers (the main module has no reader).
  for modname, module in ctx.modules.mpairs:
    let fm = module.foreign
    if modname != MainModuleName and fm != nil:
      nifreader.close(fm.r)
