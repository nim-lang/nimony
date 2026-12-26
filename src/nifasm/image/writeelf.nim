#
#           nifasm — the NIF assembler
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#

## The ELF64 executable writer: layout, the branch-relaxation passes, and the
## non-loaded tables a debugger reads.
##
## Everything is placed HERE and nowhere earlier — `threadJumps`,
## `invertCondJumps`, `shortenX64Jumps` and the alignment pass each move code,
## and each hands back an old->new position map that the unwind rows, the
## listing rows and the gvar/adrp patch sites are carried through. That is why
## the trace table is filled at the end rather than where it was reserved.

import std / [streams, os, tables, algorithm, strutils, syncio]
import nifcore
import "../core" / [context, sem, relocs, buffers, listing]
import "../x64/relax"                 # the rel32 -> rel8 shrink and the 16-byte pad
import elf, dwarf, writecommon, writelive

proc elfHeadersSize(a: GenContext): int =
  ## ELF header + the program headers (three, a dynamic executable has eight);
  ## `.text` byte 0 follows them, so a code offset `o` is the address
  ## `elfBase + elfHeadersSize + o` (0x400000 on Linux, see `context.elfBase`).
  64 + 56 * (if a.isDynamic: 8 else: 3)

include compat2   # canRaise

proc remapSites(a: var GenContext; map: seq[int]; extra: var seq[int]) =
  ## Carry every code byte-offset tracked outside `a.buf` through one layout pass:
  ## the gvar `lea`/`adrp` patch sites, the synthesized entry stub, the listing and
  ## unwind rows, and the caller's `extra` positions.
  for k in 0 ..< a.gvarSites.len:
    a.gvarSites[k] = (map[a.gvarSites[k][0]], a.gvarSites[k][1])
  if a.entryStubOffset >= 0:
    a.entryStubOffset = map[a.entryStubOffset]
  for k in 0 ..< extra.len:
    extra[k] = map[extra[k]]
  a.remapListing(map)
  a.remapUnwind(map)

proc layoutCode*(a: var GenContext; extra: var seq[int]) =
  ## The branch-relaxation passes both ELF writers run before `finalize`. Each
  ## moves code and hands back an old->new position map; `extra` is remapped with
  ## the rest (the relocatable object's thread-local operand sites).
  # Arch-agnostic jump threading + dead-jump prune runs FIRST (both arches): it removes
  # unconditional jumps to their own fall-through and threads branch chains, which also
  # exposes more rel8 opportunities for the x64 shortener below.
  remapSites(a, threadJumps(a.buf), extra)
  # `jcc L; jmp M; L:` ⇒ `jncc M` — folds a conditional branch and its fall-through
  # unconditional jump into one branch. Pattern detection is arch-agnostic (runs on
  # both arches); only the opcode flip inside is arch-specific.
  remapSites(a, invertCondJumps(a.buf), extra)
  if a.target.cpu == Cpu.Amd64:
    # Shorten x86 rel32 jumps to rel8 where they fit. Code-alignment candidates,
    # as LABEL IDS (stable across the layout passes): every generated proc's entry
    # + every loop head (= target of a backward jmp/jcc, collected now — after
    # shortening those jumps are patched inline and no longer tracked). The
    # shortener keeps any jump whose displacement a pad would change in rel32 form;
    # `alignCodeX64` then inserts the NOP pads so entries and loop heads start on a
    # 16-byte boundary (gcc pads ~2.7k NOPs into the same workload; nifasm
    # previously aligned nothing, which both costs fetch bandwidth on hot loop
    # heads and made wall-clock timings swing with incidental layout shifts).
    var alignLabels: seq[int] = @[]
    var syms = move a.rootScope.syms   # iterated as a local: it is reached through a `ref`
    for name, sym in syms:
      if sym.kind == skProc: alignLabels.add sym.offset
    a.rootScope.syms = move syms
    for id in backwardBranchTargets(a.buf): alignLabels.add id
    remapSites(a, shortenX64Jumps(a.buf, alignLabels), extra)
    remapSites(a, alignCodeX64(a.buf, alignLabels, base = elfHeadersSize(a)), extra)

proc rejectExternCall(name: string) {.noreturn.} =
  quit "nifasm: `" & name & "` is an external symbol, which a static " &
       "executable cannot bind; link with the system linker (--emit-obj; " &
       "`nimony n -d:useLibc` on Linux)"

proc rejectExternCalls(a: GenContext) =
  ## A static executable has no loader to bind an extern: a call to one (an
  ## `(extproc …)` that is not a syscall) needs the system linker, i.e. a
  ## relocatable object (`--emit-obj`). Left in, its `call [rip+slot]` (x86-64)
  ## would jump through a slot nothing ever fills, its `bl` (AArch64) to itself.
  for r in a.buf.relocs:
    if r.kind == rkIatCall:
      var name = "?"
      for ext in a.extProcs:
        if ext.gotSlot == int(r.target): name = ext.extName
      rejectExternCall(name)
  for ext in a.extProcs:
    if ext.callSites.len > 0: rejectExternCall(ext.extName)
  # Linux/AArch64 thread-locals are only declared for a program linked with libc
  # (whose thread pointer they are relative to); a static image has none.
  if a.target.cpu == Cpu.Arm64 and a.tlvSites.len > 0:
    quit "nifasm: a thread-local variable needs libc's TLS on linux_arm64 " &
         "(--emit-obj; `nimony n -d:useLibc`)"

proc placeGot(a: var GenContext): int64 =
  ## The offset in `.bss` of the slots the dynamic linker, or for a patch the
  ## runner, writes the addresses of the externs to.
  result = (a.bssOffset + 7) and not 7
  a.bssOffset = result + 8 * a.gotSlotCount

proc patchDisp(code: var Bytes; pos: int; value: int64) =
  let v = int32(value)
  for i in 0 ..< 4: code[pos + i] = byte((v shr (8 * i)) and 0xFF)

type
  DynamicPart = object
    ## What a dynamic executable has in addition: one more segment, with the
    ## tables of the dynamic linker and the initial thread-local block.
    data: seq[byte]
    interp, dynamic, tls: (int, int)      ## where in `data`, and how much

const ElfInterpreter = "/lib64/ld-linux-x86-64.so.2"
  ## glibc's, at the place the x86-64 psABI gives it.

proc addWord(dest: var seq[byte]; x: uint64) =
  for i in 0 ..< 8: dest.add byte((x shr (8 * i)) and 0xFF)

proc alignTo(dest: var seq[byte]; alignment: int) =
  while dest.len mod alignment != 0: dest.add 0'u8

proc tlsBlockSize(a: GenContext): int = (a.tlsOffset + 15) and not 15

proc dynamicPart(a: GenContext; vaddr, gotVaddr: uint64): DynamicPart =
  ## `vaddr`: where it is going to be.
  result = DynamicPart(data: @[], interp: (0, 0), dynamic: (0, 0), tls: (0, 0))
  for ch in ElfInterpreter: result.data.add byte(ch)
  result.data.add 0'u8
  result.interp = (0, result.data.len)
  let strtab = result.data.len
  result.data.add 0'u8
  var needed: seq[int] = @[]
  for lib in a.declaredLibs:
    needed.add result.data.len - strtab
    for ch in lib: result.data.add byte(ch)
    result.data.add 0'u8
  var names: seq[int] = @[]
  for ext in a.extProcs:
    names.add result.data.len - strtab
    for ch in ext.extName: result.data.add byte(ch)
    result.data.add 0'u8
  let strsz = result.data.len - strtab
  result.data.alignTo 8
  let symtab = result.data.len
  for i in 0 ..< 3: result.data.addWord 0'u64           # the null symbol
  for name in names:
    # st_name, st_info, and all else 0: undefined
    result.data.addWord uint64(name) or (uint64((STB_GLOBAL shl 4) or STT_FUNC) shl 32)
    result.data.addWord 0'u64
    result.data.addWord 0'u64
  let rela = result.data.len
  for i in 0 ..< a.extProcs.len:
    result.data.addWord gotVaddr + uint64(8 * a.extProcs[i].gotSlot)
    result.data.addWord (uint64(i + 1) shl 32) or uint64(R_X86_64_GLOB_DAT)
    result.data.addWord 0'u64
  let relasz = result.data.len - rela
  let dynamic = result.data.len
  for n in needed:
    result.data.addWord DT_NEEDED
    result.data.addWord uint64(n)
  for (tag, value) in [(DT_STRTAB, vaddr + uint64(strtab)), (DT_SYMTAB, vaddr + uint64(symtab)),
                       (DT_RELA, vaddr + uint64(rela)), (DT_RELASZ, uint64(relasz)),
                       (DT_RELAENT, uint64(sizeof(Elf64_Rela))), (DT_STRSZ, uint64(strsz)),
                       (DT_SYMENT, uint64(sizeof(Elf64_Sym))), (DT_DEBUG, 0'u64), (DT_NULL, 0'u64)]:
    result.data.addWord tag
    result.data.addWord value
  result.dynamic = (dynamic, result.data.len - dynamic)
  result.data.alignTo 16
  let tls = result.data.len
  if a.tlsInits.len > 0:
    for i in 0 ..< a.tlsBlockSize: result.data.add 0'u8
    for it in a.tlsInits:
      for i in 0 ..< it.size:
        result.data[tls + int(it.off) + i] = byte((it.val shr (8 * i)) and 0xFF)
  result.tls = (tls, result.data.len - tls)

proc placeZeroGvars(a: var GenContext) =
  ## Put the zero region (see `GenContext.sinkZeroGvars`) above every byte with
  ## an initial value, so the file can end at the last initialized one. Must run
  ## before anything turns a gvar's `sym.size` into an address.
  if a.bssZeroOffset == 0: return
  let align = max(a.bssZeroAlign, 1)
  let base = (a.bssOffset + align - 1) and not (align - 1)
  for sym in a.bssZeroSyms: sym.size += base
  a.bssOffset = base + a.bssZeroOffset
  a.bssZeroOffset = 0
  a.bssZeroSyms.setLen 0

proc partPhdr(typ: Elf64_Word; where: (int, int); fileOff, vaddr: uint64; memSize: int;
              flags: Elf64_Word; alignment: uint64): Elf64_Phdr =
  ## The header of a part of the segment that starts at `fileOff` and `vaddr`.
  result = initPhdr(fileOff + uint64(where[0]), vaddr + uint64(where[0]), uint64(where[1]),
                    uint64(memSize), flags)
  result.p_type = typ
  result.p_align = alignment

proc writeElf*(a: var GenContext; outfile: string) {.canRaise.} =
  var tlsSites: seq[int] = @[]
  if a.isDynamic: tlsSites = a.buf.data.tlsSites
  else: rejectExternCalls(a)
  layoutCode(a, tlsSites)
  when defined(arkhamDbgReloc):
    block validateRelocs:
      var defined = initHashSet[int]()
      var labelPos = initTable[int, int]()
      for ld in a.buf.labels: (defined.incl int(ld.id); labelPos[int(ld.id)] = ld.position)
      var idToName = initTable[int, string]()
      var procRows: seq[(int, string)]
      for name, sym in a.rootScope.syms:
        if sym.offset >= 0: idToName[sym.offset] = name
        if sym.kind == skProc and labelPos.hasKey(sym.offset):
          procRows.add (labelPos[sym.offset], name)
      procRows.sort(proc (x, y: (int, string)): int = cmp(x[0], y[0]))
      var bad = 0
      for r in a.buf.relocs:
        if not defined.contains(int(r.target)):
          inc bad
          var enc = "?"
          for (p, nm) in procRows:
            if p <= r.position: enc = nm else: break
          if bad <= 30:
            stderr.writeLine "MISSING LABEL: reloc pos=" & $r.position & " kind=" & $r.kind &
              " targetId=" & $int(r.target) & " targetName=" &
              idToName.getOrDefault(int(r.target), "<no-name>") & " in proc " & enc
      if bad > 0: stderr.writeLine "TOTAL MISSING LABELS: " & $bad
  finalize(a.buf)
  finalize(a.bssBuf)
  # `--symmap`: dump every generated proc's virtual address to stderr (the ELF
  # carries no symbol table), so a disassembler can locate a function by name.
  if a.symMap:
    var labelPos = initTable[int, int]()
    for ld in a.buf.labels: labelPos[int(ld.id)] = ld.position
    let hdrBytes = elfHeadersSize(a)
    var rows = default(seq[(int, string)])
    var syms = move a.rootScope.syms   # iterated as a local: it is reached through a `ref`
    for name, sym in syms:
      if sym.kind == skProc and labelPos.hasKey(sym.offset):
        rows.add (int(a.target.elfBase) + hdrBytes + labelPos[sym.offset], a.nameOf(name))
    a.rootScope.syms = move syms
    rows.sort(proc (x, y: (int, string)): int = cmp(x[0], y[0]))
    for (va, name) in rows: stderr.writeLine "0x" & toHex(va, 6) & "  " & name
  if a.listing:
    # `.text` byte 0 lands right after the ELF header + the three program headers,
    # the same arithmetic `--symmap` above does.
    a.writeListing(a.listingPath, int(a.target.elfBase) + elfHeadersSize(a))
  fillTraceTable(a)
  var code = a.buf.data
  let baseAddr = a.target.elfBase
  let headersSize = elfHeadersSize(a)
  let pageSize = 0x1000.uint64

  # Calculate addresses and sizes
  # The LOAD segment must start at file offset 0 to include headers
  # (some kernels like WSL require this for proper loading)
  let textOffset = 0.uint64  # Include headers in LOAD segment
  let textVaddr = baseAddr   # Segment starts at base address
  let textFileSize = headersSize.uint64 + code.len.uint64  # Headers + code
  let textMemSize = (textFileSize + pageSize - 1) and not (pageSize - 1)

  # Entry point is after the headers. When nifasm synthesized an entry stub — the
  # x86-64 FS-setup prologue (`setupTls`) or the AArch64 argc/argv/envp prologue
  # (`setupLinuxA64Entry`) — that stub is the real entry and tail-jumps to the
  # program's entry proc; otherwise the entry is the first byte of code (offset 0).
  let entryOff = if a.entryStubOffset >= 0: a.entryStubOffset.uint64 else: 0'u64
  let entryAddr = baseAddr + headersSize.uint64 + entryOff

  placeZeroGvars(a)
  let gotOffset = if a.isDynamic: placeGot(a) else: 0'i64
  # .bss section comes after .text in memory
  let bssVaddr = if a.live.patching: a.live.bssVaddr   # the running program's
                 else: textVaddr + textMemSize
  let bssSize = a.bssOffset.uint64

  # A dynamic executable's calls of externs go through the slots, and a thread-local's
  # displacement so far is its offset in the block, which ends where FS points to.
  if a.isDynamic:
    for r in a.buf.relocs:
      if r.kind == rkIatCall:
        let slot = bssVaddr + uint64(gotOffset) + 8 * uint64(int(r.target))
        patchDisp code, r.position + 2,
                  int64(slot) - int64(textVaddr + headersSize.uint64 + uint64(r.position) + 6)
    for pos in tlsSites:
      var off = 0'u32
      for i in 0 ..< 4: off = off or (uint32(code[pos + i]) shl (8 * i))
      patchDisp code, pos, int64(cast[int32](off)) - int64(a.tlsBlockSize)   # cast: the same 4 bytes, with a sign

  # Patch each global's address into the placeholder instruction(s) now that both
  # segments' virtual addresses are known. The gvar's .bss byte offset is `sym.size`.
  for (pos, sym) in a.gvarSites:
    let instrVaddr = textVaddr + headersSize.uint64 + pos.uint64
    let targetVaddr = bssVaddr + sym.size.uint64
    if a.target.cpu == Cpu.Arm64:
      # AArch64: a PC-relative `adrp rd, page` + `add rd, rd, #pageoff` pair (the
      # placeholder carries the dest reg with zero immediates, so OR them in). Same
      # encoding as the Mach-O backend's gvar patch.
      let pageDiff = int64(targetVaddr and not 0xFFF'u64) -
                     int64(instrVaddr and not 0xFFF'u64)
      let pageOff = targetVaddr and 0xFFF'u64
      let adrpImm = pageDiff shr 12
      let immlo = uint32(adrpImm and 0x03) shl 29
      let immhi = uint32((adrpImm shr 2) and 0x7FFFF) shl 5
      var adrp = uint32(code[pos]) or (uint32(code[pos+1]) shl 8) or
                 (uint32(code[pos+2]) shl 16) or (uint32(code[pos+3]) shl 24)
      adrp = adrp or immlo or immhi
      code[pos+0] = byte(adrp and 0xFF);          code[pos+1] = byte((adrp shr 8) and 0xFF)
      code[pos+2] = byte((adrp shr 16) and 0xFF); code[pos+3] = byte((adrp shr 24) and 0xFF)
      # pos+4 is `add rd, rd, #pageoff` (address-taking) OR a folded `ldr/str rt,
      # [x17, #pageoff]` (gload/gstore). Load/store unsigned-imm has bits[29:24]==0x39
      # and scales its imm12 by the access size (bits[31:30]); `add` uses the raw offset.
      var lo = uint32(code[pos+4]) or (uint32(code[pos+5]) shl 8) or
               (uint32(code[pos+6]) shl 16) or (uint32(code[pos+7]) shl 24)
      if ((lo shr 24) and 0x3F'u32) == 0x39'u32:
        let size = (lo shr 30) and 0x3'u32
        if (pageOff and ((1'u64 shl size) - 1)) != 0:
          quit "nifasm: gload/gstore: global page-offset not aligned to its access size"
        lo = lo or (uint32((pageOff shr size) and 0xFFF) shl 10)
      else:
        lo = lo or (uint32(pageOff and 0xFFF) shl 10)
      code[pos+4] = byte(lo and 0xFF);            code[pos+5] = byte((lo shr 8) and 0xFF)
      code[pos+6] = byte((lo shr 16) and 0xFF);   code[pos+7] = byte((lo shr 24) and 0xFF)
    else:
      # x86-64: a RIP-relative `lea` — 7 bytes with a disp32 at offset +3; RIP points
      # at the next instruction (+7).
      let disp = int32(int64(targetVaddr) - int64(instrVaddr + 7))
      code[pos + 3] = byte(disp and 0xFF)
      code[pos + 4] = byte((disp shr 8) and 0xFF)
      code[pos + 5] = byte((disp shr 16) and 0xFF)
      code[pos + 6] = byte((disp shr 24) and 0xFF)
  # Bake rodata symbol-address relocations (e.g. a vtable/RTTI const whose fields
  # are addresses of other consts or procs). The blob lives in `.text` at its
  # rodata label; write the resolved target vaddr into `code` at `label + blobOff`.
  # Same target-vaddr arithmetic as `bssSymInits`: a proc/rodata label sits at
  # `baseAddr + headers + labelPos`, a gvar at `bssVaddr + its .bss off`.
  var labelPos = initTable[int, int]()
  for ld in a.buf.labels: labelPos[int(ld.id)] = ld.position
  template symVaddr(sym: Symbol): uint64 =
    case sym.kind
    of skProc, skRodata:
      if labelPos.hasKey(sym.offset):
        baseAddr + headersSize.uint64 + labelPos.getOrQuit(sym.offset).uint64
      else: 0'u64
    of skGvar: bssVaddr + sym.size.uint64
    else: 0'u64
  if a.rodataSymInits.len > 0:
    for it in a.rodataSymInits:
      if not labelPos.hasKey(it.labelId): continue
      let sitePos = labelPos[it.labelId] + it.blobOff
      let targetVaddr = symVaddr(it.sym)
      for i in 0 ..< it.size:
        if sitePos + i < code.len:
          code[sitePos + i] = byte((targetVaddr shr (8 * i)) and 0xFF)
  if a.live.patching:
    # Not an image but the difference to a running one: the code, and the initial
    # bytes of the globals it does not have yet (the old ones record none).
    var writes = @[LiveBytes(vaddr: baseAddr + headersSize.uint64, data: newSeq[byte](code.len))]
    for i in 0 ..< code.len: writes[0].data[i] = code[i]
    template addInit(off, val: int64; size: int) =
      let v = val
      var data = newSeq[byte](size)
      for i in 0 ..< size: data[i] = byte((v shr (8 * i)) and 0xFF)
      writes.add LiveBytes(vaddr: bssVaddr + uint64(off), data: data)
    for it in a.bssInits: addInit(it.off, it.val, it.size)
    for it in a.bssSymInits: addInit(it.off, int64(symVaddr(it.sym)), it.size)
    var imports: seq[(uint64, string)] = @[]
    for ext in a.extProcs:
      if a.isDynamic: imports.add (bssVaddr + uint64(gotOffset) + 8 * uint64(ext.gotSlot), ext.extName)
    writeLivePatch(a, outfile, labelPos, baseAddr + headersSize.uint64, writes, imports)
    return
  if a.live.enabled:
    if a.isDynamic:
      for ext in a.extProcs:
        a.live.externs[ext.extName] = bssVaddr + uint64(gotOffset) + 8 * uint64(ext.gotSlot)
    recordLive(a, labelPos, baseAddr + headersSize.uint64, bssVaddr)
  let bssAlignedSize = if bssSize > 0: ((bssSize + pageSize - 1) and not (pageSize - 1)) else: 0.uint64

  let machine = case a.target.cpu
    of Cpu.Arm64: EM_AARCH64
    of Cpu.Amd64, Cpu.CortexM, Cpu.Avr, Cpu.Rv32:
      # The ELF32 firmware images have writers of their own; only x86-64 lands here.
      EM_X86_64

  # ── debug info: `.symtab` (proc names) and `.eh_frame` (unwind) ─────────────
  # Both are METADATA: nothing the program executes reads either, and they exist so a
  # debugger can name a frame and walk past it — arkham keeps no frame pointer, so
  # without CFI even GDB's prologue heuristic loses the chain after a frame or two
  # (measured: `#2 0x0000000000000000 in ?? ()`).
  #
  # `.symtab`/`.strtab` sit past the last PT_LOAD and cost the running image nothing.
  # `.eh_frame` is the exception: it is `SHF_ALLOC` in a read-only PT_LOAD of its own,
  # because valgrind will not accept CFI it cannot map (see the segment comment below).
  # The cost is a few demand-paged read-only KB no execution path touches.
  #
  # Everything they need is already known here: the proc's final code range (the
  # layout passes above have remapped it), its NIF name, and the CFA states its
  # prologue passes through. See dwarf.nim for why that is only a handful of
  # bytes per proc — SP is constant inside an arkham frame.
  let procVaddrBase = baseAddr + headersSize.uint64
  var ehFrame: seq[byte] = @[]
  var symtab: seq[byte] = @[]
  var strtab: seq[byte] = @[]
  if a.debugInfo:
    # The image's entry, and — when a synthesized stub holds it — the entry PROC
    # the stub tail-jumps to; both are "nothing called me" frames for the FDEs.
    var entryOffs = @[int(entryOff)]
    if a.entrySym != nil:
      for ld in a.buf.labels:
        if int(ld.id) == a.entrySym.offset: entryOffs.add ld.position
    ehFrame = buildEhFrame(a.unwind,
                           (if a.target.cpu == Cpu.Arm64: dwA64 else: dwX64),
                           procVaddrBase, entryOffs)
    strtab.add 0'u8                                   # index 0 is the empty name
    symtab.setLen sizeof(Elf64_Sym)                   # index 0 is the null symbol
    for p in a.unwind:
      if p.stop <= p.start: continue
      var sym = Elf64_Sym(st_name: Elf64_Word(strtab.len),
                          st_info: (STB_GLOBAL shl 4) or STT_FUNC,
                          st_other: 0, st_shndx: 1,   # section 1 is `.text`
                          st_value: procVaddrBase + uint64(p.start),
                          st_size: uint64(p.stop - p.start))
      for ch in p.name: strtab.add byte(ch)
      strtab.add 0'u8
      let at = symtab.len
      symtab.setLen at + sizeof(Elf64_Sym)
      copyMem(addr symtab[at], addr sym, sizeof(Elf64_Sym))

  var ehdr = initHeader(entryAddr, machine)
  if a.target.os == TargetOS.FreeBSD: ehdr.e_ident[EI_OSABI] = ELFOSABI_FREEBSD
  ehdr.e_phnum = Elf64_Half((headersSize - 64) div 56)   # .text, .bss, .eh_frame; what else a dynamic one has
  ehdr.e_phoff = 64  # Program headers start after ELF header

  # Build the initialized .bss image (constant static initializers — e.g. `stdout = 1`,
  # or a gvar's compile-time value) FIRST, so the data LOAD segment below can size its
  # file/mem extents to cover it. The on-disk image holds those bytes (the rest zero),
  # so the slots start initialized with no entry-time code (correct in a bundle).
  var bssImage = default(seq[byte])
  if (a.bssInits.len > 0 or a.bssSymInits.len > 0) and bssSize > 0:
    bssImage = newSeq[byte](bssSize.int)
    for it in a.bssInits:
      for i in 0 ..< it.size:
        if it.off.int + i < bssImage.len:
          bssImage[it.off.int + i] = byte((it.val shr (8 * i)) and 0xFF)
    # Bake symbol-address initializers (function-pointer hooks etc.). The target's
    # absolute vaddr is known now that `.text` is finalized: a proc/rodata label
    # sits at `baseAddr + headers + labelPos`; a gvar at `bssVaddr + its .bss off`.
    if a.bssSymInits.len > 0:
      for it in a.bssSymInits:
        let targetVaddr = symVaddr(it.sym)
        for i in 0 ..< it.size:
          if it.off.int + i < bssImage.len:
            bssImage[it.off.int + i] = byte((targetVaddr shr (8 * i)) and 0xFF)
  # Only the initialized prefix goes to the file: its HIGH-WATER MARK, the end
  # of the last non-zero constant or baked address. The loader zero-fills the
  # rest up to memsz, so a big zero global — a heap arena — costs nothing on
  # disk (#277). Zero globals sit above the mark by construction
  # (`placeZeroGvars`); what can still land below it is a zero-valued byte of an
  # aggregate initializer, written as the zero it already is.
  var dataHigh = 0
  for it in a.bssInits:
    if it.val != 0: dataHigh = max(dataHigh, int(it.off) + it.size)
  for it in a.bssSymInits:
    dataHigh = max(dataHigh, int(it.off) + it.size)
  if dataHigh < bssImage.len: bssImage.setLen dataHigh
  let bssFileSz = bssImage.len.uint64

  # THREE PT_LOADs, one per permission class:
  #
  #   R-X   headers + code       [0, textMemSize)
  #   RW-   data/bss             [textMemSize, +bssFileSz), zero-filled to bssAlignedSize
  #   R--   .eh_frame            page-aligned, so a debugger can MAP the unwind tables
  #
  # An earlier revision merged all three into ONE R+W+X segment, blaming the AArch64
  # kernel for applying the data segment's permissions to the whole range. That is no
  # longer reproducible (re-tested on Linux 6.12/AArch64: the split layout below loads
  # and runs correctly), and the merged shape cost two things worth having back.
  #
  # It gave up W^X: every code page was writable. And it made the image opaque to
  # valgrind, whose ELF reader classifies a mapping as the "text" map only when it is
  # R+X and *not* writable — so it skipped the object entirely and every frame of every
  # report came out as `???`, which is most of the value of running valgrind at all.
  #
  # `.eh_frame` gets its own read-only segment for the second half of that story:
  # valgrind refuses an `.eh_frame` whose section mapping it cannot place inside a
  # loaded segment ("Can't make sense of .eh_frame section mapping") and treats that as
  # a FATAL debug-info error, which takes `.symtab` down with it. So unlike `.symtab`
  # and `.strtab` — which stay in the unloaded tail, read from the file by section
  # header — the CFI has to be genuinely mapped. It costs a few demand-paged read-only
  # KB that nothing reads unless a debugger walks the stack.
  #
  # Each segment's p_offset is congruent to its p_vaddr modulo the page size, which is
  # what the kernel's mmap of the file requires: the first two are page multiples by
  # construction, and the third is page-aligned on both sides below.
  let ehSize = ehFrame.len.uint64
  var ehSegOff = (textMemSize + bssFileSz + pageSize - 1) and not (pageSize - 1)
  var ehVaddr = bssVaddr + bssAlignedSize
  # What a dynamic executable has in addition comes before it.
  let dynOff = ehSegOff
  let dynVaddr = ehVaddr
  var dyn = DynamicPart(data: @[], interp: (0, 0), dynamic: (0, 0), tls: (0, 0))
  if a.isDynamic:
    dyn = dynamicPart(a, dynVaddr, bssVaddr + uint64(gotOffset))
    let size = (uint64(dyn.data.len) + pageSize - 1) and not (pageSize - 1)
    ehSegOff += size
    ehVaddr += size

  var textPhdr = initPhdr(textOffset, textVaddr, textMemSize, textMemSize,
                          PF_R or PF_X)
  # `memsz > filesz` is the bss zero-fill tail; the segment is writable, so the kernel
  # accepts it.
  var bssPhdr = initPhdr(textMemSize, bssVaddr, bssFileSz, bssAlignedSize,
                         PF_R or PF_W)
  # Kept empty (filesz = memsz = 0) when there is no debug info: a PT_LOAD the kernel
  # ignores, so `e_phnum` — and with it `headersSize` — stays constant either way.
  var ehPhdr =
    if ehSize > 0: initPhdr(ehSegOff, ehVaddr, ehSize, ehSize, PF_R)
    else: initPhdr(0'u64, ehVaddr, 0'u64, 0'u64, PF_R)

  var f = newFileStream(outfile, fmWrite)
  defer: f.close()

  # Write ELF header
  f.write(ehdr)

  # Write program headers
  f.write(textPhdr)
  f.write(bssPhdr)
  f.write(ehPhdr)
  if a.isDynamic:
    let size = uint64(dyn.data.len)
    f.write(initPhdr(dynOff, dynVaddr, size, size, PF_R or PF_W))
    f.write(partPhdr(PT_INTERP, dyn.interp, dynOff, dynVaddr, dyn.interp[1], PF_R, 1))
    f.write(partPhdr(PT_DYNAMIC, dyn.dynamic, dynOff, dynVaddr, dyn.dynamic[1], PF_R or PF_W, 8))
    f.write(partPhdr(PT_TLS, dyn.tls, dynOff, dynVaddr, a.tlsBlockSize, PF_R, 16))
    f.write(partPhdr(PT_GNU_STACK, (0, 0), dynOff, dynVaddr, 0, PF_R or PF_W, 16))   # not an executable one

  # Write .text section (code)
  if code.len > 0:
    f.writeData(code.rawData, code.len)
    # Pad to page boundary
    let padding = int(textMemSize - textFileSize)
    if padding > 0:
      var zeros = newSeq[byte](padding)
      f.writeData(unsafeAddr zeros[0], padding)

  # Write the initialized .bss image (constant static initializers), if any. The
  # remaining memsz beyond its high-water mark is zero-filled by the loader.
  if bssImage.len > 0:
    f.writeData(unsafeAddr bssImage[0], bssImage.len)
  if dyn.data.len > 0:
    var pos = uint64(f.getPosition())
    while pos < dynOff:
      f.write 0'u8; inc pos
    f.writeData(addr dyn.data[0], dyn.data.len)

  if a.debugInfo:
    # `.text` and `.eh_frame` are `SHF_ALLOC` — they describe bytes that are LOADED
    # (the symbols point into the first, a debugger maps the second). `.symtab`,
    # `.strtab` and `.shstrtab` follow in the non-loaded tail, read straight from the
    # file by section header, then the section header table itself.
    var pos = uint64(f.getPosition())
    template pad8() =
      while (pos and 7) != 0:
        f.write 0'u8; inc pos
    # `.eh_frame` starts its own PT_LOAD, so it is padded to a PAGE, not to 8: the
    # kernel maps a segment from a page-aligned file offset, and `ehSegOff` above
    # computed that same boundary.
    while (pos and (pageSize - 1)) != 0:
      f.write 0'u8; inc pos
    let ehFrameOff = pos
    if ehFrameOff != ehSegOff:
      quit "nifasm: `.eh_frame` file offset disagrees with its PT_LOAD"
    if ehFrame.len > 0:
      f.writeData(unsafeAddr ehFrame[0], ehFrame.len); pos += ehFrame.len.uint64
    pad8()
    let symtabOff = pos
    if symtab.len > 0:
      f.writeData(unsafeAddr symtab[0], symtab.len); pos += symtab.len.uint64
    let strtabOff = pos
    if strtab.len > 0:
      f.writeData(unsafeAddr strtab[0], strtab.len); pos += strtab.len.uint64
    # `.shstrtab` — the section NAME strings, in the order the headers below use.
    var shstr: seq[byte] = @[]
    var shName: seq[uint32] = @[]
    shstr.add 0'u8
    for nm in [".text", ".eh_frame", ".symtab", ".strtab", ".shstrtab"]:
      shName.add uint32(shstr.len)
      for ch in nm: shstr.add byte(ch)
      shstr.add 0'u8
    let shstrOff = pos
    f.writeData(unsafeAddr shstr[0], shstr.len); pos += shstr.len.uint64
    pad8()
    let shoff = pos
    var shdrs: seq[Elf64_Shdr] = @[]
    shdrs.add initShdr(0, SHT_NULL, 0, 0, 0, 0, 0, 0, 0, 0)
    shdrs.add initShdr(shName[0], SHT_PROGBITS, SHF_ALLOC or SHF_EXECINSTR,
                       baseAddr + headersSize.uint64, headersSize.uint64,
                       code.len.uint64, 0, 0, 16, 0)
    shdrs.add initShdr(shName[1], SHT_PROGBITS, SHF_ALLOC, ehVaddr, ehFrameOff,
                       ehFrame.len.uint64, 0, 0, 8, 0)
    # `sh_link` of a symtab is its string table; `sh_info` is the index of the
    # first non-local symbol — every symbol here is global, so that is 1.
    shdrs.add initShdr(shName[2], SHT_SYMTAB, 0, 0, symtabOff,
                       symtab.len.uint64, 4, 1, 8, uint64(sizeof(Elf64_Sym)))
    shdrs.add initShdr(shName[3], SHT_STRTAB, 0, 0, strtabOff,
                       strtab.len.uint64, 0, 0, 1, 0)
    shdrs.add initShdr(shName[4], SHT_STRTAB, 0, 0, shstrOff,
                       shstr.len.uint64, 0, 0, 1, 0)
    for sh in shdrs: f.write(sh)
    # Re-write the ELF header now that the section table's offset is known.
    ehdr.e_shoff = shoff
    ehdr.e_shnum = Elf64_Half(shdrs.len)
    ehdr.e_shstrndx = Elf64_Half(shdrs.len - 1)
    f.setPosition(0)
    f.write(ehdr)

  let perms = {fpUserExec, fpGroupExec, fpOthersExec, fpUserRead, fpUserWrite}
  setFilePermissions(outfile, perms)
