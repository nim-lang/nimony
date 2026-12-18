# Nifasm - Relocation System
# A system for tracking and managing relocations in the instruction stream

import std/[tables, sets, algorithm, syncio]
import buffers

include compat2   # getOrQuit on host Nim

type
  # Label system for jump optimization
  LabelId* = distinct int

  # Label definition in the instruction stream
  LabelDef* = object
    id*: LabelId
    position*: int  # Position where label is defined

  # Types of instructions requiring relocation/patching
  # Since we intend to support mixed architectures ("fat binaries") we need to
  # combine x86 and ARM64 instruction types here for this to work out.
  RelocKind* = enum
    rkCall, rkJmp, rkJe, rkJne, rkJg, rkJl, rkJge, rkJle, rkJa, rkJb, rkJae, rkJbe,
    rkJo, rkJno, rkJs, rkJns, rkJp, rkJnp, rkLea, rkIatCall
    rkB, rkBL, rkBEQ, rkBNE, rkCBZ, rkCBNZ, rkTBZ, rkTBNZ, rkADR, rkADRP,
    rkADRADD
      ## AArch64 long-range address materialization: `adr rd, .+lo` followed by
      ## `add|sub rd, rd, #hi, lsl #12` — 8 bytes, reach ±16 MB. Plain `ADR` has a
      ## 21-bit signed field (±1 MB) and the patcher masked to it WITHOUT a range
      ## check, so a rodata reference from a proc further away silently wrapped and
      ## produced an address 2 MB (2^21) off. It stays a pure distance computation —
      ## `adr` supplies the PC — so unlike `adrp`+`add` it needs no page arithmetic
      ## and no knowledge of the section's final vaddr, which is why it can live here
      ## and serve Mach-O, ELF and PE alike.
    rkTB, rkTBL, rkTBcond, rkTADR, rkTMovwMovt, rkTMovwMovtFunc, rkTTbh,
    rkAvrRjmp, rkAvrRcall, rkAvrBrcond, rkAvrJmp, rkAvrCall, rkAvrLdiAddr,
      ## AVR. Flash is addressed in WORDS and everything `relocs` measures is in
      ## BYTES, so every displacement here is halved before it is encoded — a
      ## step with no analogue on the other targets, and one that fails silently
      ## if omitted, because a branch to half the intended distance still lands
      ## on a real instruction and runs.
      ##
      ## The PC is the NEXT word, so the displacement is `target - (pos + 2)`
      ## bytes. Reach is short and differs per form: `rkAvrRjmp`/`rkAvrRcall`
      ## carry 12 signed word bits (±4 KB), and `rkAvrBrcond` carries 7 (±128
      ## BYTES) — narrow enough that an ordinary loop body can outgrow it, which
      ## is why the selector must be prepared to invert the condition and branch
      ## over an `rjmp`. The condition itself is preserved from the word already
      ## in the buffer, so one kind covers all fourteen.
      ##
      ## `rkAvrJmp`/`rkAvrCall` are two words carrying an absolute 22-bit WORD
      ## address, which reaches all of flash and is therefore the default form.
      ##
      ## `rkAvrLdiAddr` is a pair of `ldi`s carrying a label's absolute DATA
      ## address, low half then high — the twin of `rkTMovwMovt`, fixed-size for
      ## the same reason: patching must never resize an instruction.

    rkRvJ, rkRvJal, rkRvBranch, rkRvAuipcAddi, rkRvLuiAddi
      ## RV32. Every one is a fixed 32-bit little-endian word (no C extension), and
      ## every PC-relative form measures from the instruction's OWN address — like
      ## AArch64, unlike Thumb (PC+4) and unlike x86 (end of instruction).
      ##
      ## `rkRvJ` and `rkRvJal` are the SAME `jal` encoding differing only in `rd`
      ## (`x0` discards the return address, `ra` keeps it), which is why they are
      ## two kinds rather than one: `isUncondJump` must say yes to the first and no
      ## to the second, exactly as it does for `rkB` against `rkBL`. Both reach
      ## ±1 MiB through J-type's scattered imm[20|10:1|11|19:12].
      ##
      ## `rkRvBranch` is B-type — ±4 KiB, imm[12|10:5|4:1|11] — and carries its
      ## condition in the `funct3` already sitting in the buffer, so one kind
      ## covers all six of `beq`/`bne`/`blt`/`bge`/`bltu`/`bgeu`. It is absent from
      ## `isInvertibleCond` for now: flipping a RISC-V branch is a single funct3
      ## bit, but nothing yet needs the optimization and a wrong flip is silent.
      ##
      ## `rkRvAuipcAddi` is the `auipc`+`addi` pair every PC-relative address goes
      ## through, and `rkRvLuiAddi` the `lui`+`addi` pair carrying an ABSOLUTE one
      ## (the RV32 twin of `rkTMovwMovt`, and like it usable only because a
      ## bare-metal image's load address is fixed). Both split a 32-bit value as
      ## `hi20 = (v + 0x800) shr 12` and `lo12 = v - (hi20 shl 12)`: the `addi`'s
      ## 12-bit field is SIGN-EXTENDED, so a `lo12` with bit 11 set subtracts
      ## 0x1000, and the `+ 0x800` is what pre-compensates for it. Dropping that
      ## round-up is the classic RISC-V relocation bug — it is correct for every
      ## address whose low 12 bits are under 0x800 and off by 4096 for the rest.
      ## Thumb-2 (Cortex-M). All four branch forms are 32-bit encodings stored as
      ## two little-endian HALFWORDS, high halfword first.
      ##
      ## Thumb's PC is `instruction_address + 4` regardless of the instruction's own
      ## width — two halfwords ahead, not one instruction ahead — so the displacement
      ## is `target - (pos + 4)`, matching NEITHER x86 (from the end of the
      ## instruction) nor AArch64 (from its start).
      ##
      ## `rkTB`/`rkTBL` reach ±16 MB via the S:I1:I2:imm10:imm11 encoding, where
      ## `I1 = NOT(J1 XOR S)` and `I2 = NOT(J2 XOR S)` — the sign-dependent J-bit
      ## inversion that makes these encodings notorious. `rkTBcond` spends four bits
      ## on the condition and so reaches only ±1 MB, and encodes S:J2:J1:imm6:imm11
      ## with NO inversion. The condition itself is preserved from the halfword
      ## already in the buffer, so one kind covers all 14 conditions.
      ##
      ## `rkTADR` is `ADD rd, PC, #imm12` against `Align(PC, 4)` (±4 KB, and the
      ## patcher swaps in the SUB form for a negative displacement). `rkTMovwMovt`
      ## is a MOVW+MOVT pair carrying a label's ABSOLUTE address — no reach limit,
      ## which a bare-metal image can rely on because its load address is fixed.
      ##
      ## `rkTMovwMovtFunc` is the same pair for a CODE address, and ORs in bit 0.
      ## That bit is the Thumb-state marker, not part of the address: `blx` to an
      ## even address switches the core to ARM state, which M-profile does not
      ## have, so the call takes a UsageFault — and with no handler installed the
      ## core simply locks up. A function pointer without it looks completely
      ## ordinary right up until it is called.

  # Relocation entry for optimization and patching
  RelocEntry* = object
    position*: int        # Position in buffer where instruction starts
    target*: LabelId      # Target label ID (or IAT slot index for rkIatCall)
    kind*: RelocKind      # Type of relocation/instruction
    originalSize*: int    # Original instruction size in bytes
    addend*: int          # Extra displacement added to the target distance

  # Buffer for accumulating instruction bytes
  Buffer* = object
    data*: Bytes
    relocs*: seq[RelocEntry]  # Track instructions needing relocation
    labels*: seq[LabelDef]    # Track label definitions
    nextLabelId*: int         # Next available label ID
    absBase*: uint32          # Added to every ABSOLUTE relocation's target. A
                              # PC-relative branch needs no such thing, but a
                              # MOVW+MOVT pair carries a real ADDRESS, so it has
                              # to know where the section will be loaded. Zero for
                              # every target that has no absolute relocation.
    fixedRanges*: seq[(int, int)] # [start, end) byte ranges whose LAYOUT is frozen:
                              # a `casejmp` computed-goto region (`jmp base + idx*N`)
                              # relies on every slot keeping its exact byte size, so
                              # the jump optimizers must not delete, invert or shrink
                              # instructions inside — only patch displacements.

# LabelId equality comparison
proc `==`*(a, b: LabelId): bool =
  int(a) == int(b)

proc initBuffer*(): Buffer =
  result = Buffer(data: initBytes(), relocs: @[], labels: @[], nextLabelId: 0)

# Label system functions
proc createLabel*(buf: var Buffer): LabelId =
  ## Create a new label ID
  result = LabelId(buf.nextLabelId)
  inc(buf.nextLabelId)

proc defineLabel*(buf: var Buffer; label: LabelId) =
  ## Define a label at the current position
  buf.labels.add(LabelDef(id: label, position: buf.data.len))

proc getLabelPosition*(buf: Buffer; label: LabelId): int =
  ## Get the position of a label definition. A linear scan, which is fine for the
  ## one-off callers; anything that resolves EVERY reloc's target must build a
  ## `labelPositions` table instead — see it for why.
  for labelDef in buf.labels:
    if labelDef.id == label:
      return labelDef.position
  quit("nifasm: Label not found")

proc labelPositions*(buf: Buffer): seq[int] =
  ## Every label's position, indexed by its id; `-1` for an id never defined (0 is a
  ## legal position — the first byte of the buffer — so the sentinel cannot be 0).
  ## `createLabel` hands ids out densely from 0, so this is an array, not a table.
  ##
  ## Exists because `getLabelPosition` is a linear scan over `buf.labels` and
  ## `updateRelocDisplacements` called it once per relocation: 106,810 relocs
  ## against 154,679 labels on a `nimsem` link, which was 40% of nifasm's entire
  ## run time. It is built at the point of use rather than cached in `Buffer`
  ## because the jump optimizers (`threadJumps`, `invertCondJumps`,
  ## `shortenX64Jumps`) rewrite label positions in place, and a stored table would
  ## have to be invalidated at each of them.
  ##
  ## FIRST definition wins, matching `getLabelPosition`'s scan order.
  var n = buf.nextLabelId
  for labelDef in buf.labels:                 # a buffer may carry ids minted elsewhere
    if int(labelDef.id) >= n: n = int(labelDef.id) + 1
  result = newSeq[int](n)
  for i in 0 ..< n: result[i] = -1
  for labelDef in buf.labels:
    let id = int(labelDef.id)
    if result[id] < 0: result[id] = labelDef.position

# Relocation helper functions
proc addReloc*(buf: var Buffer; position: int; target: LabelId; kind: RelocKind; size: int;
               addend = 0) =
  ## Add a relocation entry to the buffer
  buf.relocs.add(RelocEntry(
    position: position,
    target: target,
    kind: kind,
    originalSize: size,
    addend: addend
  ))

proc getCurrentPosition*(buf: Bytes): int =
  ## Get the current position in the buffer
  buf.len

proc calculateRelocDistance(fromPos: int; toPos: int; kind: RelocKind = rkJmp): int =
  ## Calculate the distance for a relative instruction
  ## For x86-64, the distance is calculated from after the entire instruction
  ## For ARM64, the distance is calculated from the start of the instruction
  case kind
  of rkCall, rkJmp: toPos - (fromPos + 5)  # x86: distance from after the complete instruction
  of rkLea: toPos - (fromPos + 7)  # LEA is 7 bytes: 48 8D xx disp32 (REX.W + opcode + ModRM + disp32)
  of rkIatCall: toPos - (fromPos + 6)  # IAT call is 6 bytes: FF 15 disp32
  of rkJe, rkJne, rkJg, rkJl, rkJge, rkJle, rkJa, rkJb, rkJae, rkJbe,
     rkJo, rkJno, rkJs, rkJns, rkJp, rkJnp: toPos - (fromPos + 6)
  of rkB, rkBL, rkBEQ, rkBNE, rkCBZ, rkCBNZ, rkTBZ, rkTBNZ, rkADR, rkADRP, rkADRADD:
    toPos - fromPos  # ARM64: distance from start of instruction (will be divided by 4 later)
  of rkTB, rkTBL, rkTBcond, rkTADR:
    toPos - (fromPos + 4)   # Thumb: PC reads two halfwords ahead of the instruction
  of rkTTbh:
    toPos - fromPos         # patcher adds `addend` (the entry's 2-byte offset)
  of rkTMovwMovt, rkTMovwMovtFunc:
    toPos                   # absolute: the patcher wants the target, not a distance
  of rkAvrRjmp, rkAvrRcall, rkAvrBrcond:
    toPos - (fromPos + 2)   # AVR: the PC is the next WORD; halved by the patcher
  of rkAvrJmp, rkAvrCall, rkAvrLdiAddr:
    toPos                   # absolute, like the Thumb pair above
  of rkRvJ, rkRvJal, rkRvBranch, rkRvAuipcAddi:
    toPos - fromPos         # RV32: PC-relative from the instruction's own address
  of rkRvLuiAddi:
    toPos                   # absolute, like the Thumb MOVW/MOVT pair

proc patchAvrWord(buf: var Bytes; at: int; keep, bits: uint16) =
  ## Rewrite one AVR word in place, preserving every bit outside `keep`'s
  ## complement. Reading the word back rather than rebuilding it is what lets a
  ## single relocation kind serve all fourteen branch conditions and both
  ## `ldi` halves.
  let old = uint16(buf[at]) or (uint16(buf[at + 1]) shl 8)
  let w = (old and keep) or bits
  buf[at] = byte(w and 0xFF)
  buf[at + 1] = byte((w shr 8) and 0xFF)

proc patchAvrReloc(buf: var Bytes; absBase: uint32; at: int; kind: RelocKind; distance: int) =
  ## Every AVR displacement is a WORD count, so the byte distance is halved
  ## here — the one step that has no analogue on the other targets.
  case kind
  of rkAvrRjmp, rkAvrRcall:
    if (distance and 1) != 0:
      quit("nifasm: AVR branch to an odd address: " & $distance)
    let off = distance div 2
    if off < -2048 or off > 2047:
      quit(
        "nifasm: AVR rjmp/rcall out of range: " & $distance & " bytes (limit ±4 KB); " &
        "the two-word `jmp`/`call` reaches all of flash")
    patchAvrWord(buf, at, 0xF000'u16, uint16(off) and 0x0FFF)
  of rkAvrBrcond:
    if (distance and 1) != 0:
      quit("nifasm: AVR branch to an odd address: " & $distance)
    let off = distance div 2
    if off < -64 or off > 63:
      quit(
        "nifasm: AVR conditional branch out of range: " & $distance &
        " bytes (limit ±128); invert the condition and branch over an `rjmp`")
    # bits 9:3 are the displacement; the condition (bits 2:0 and 10) stays.
    patchAvrWord(buf, at, 0xFC07'u16, (uint16(off) and 0x7F) shl 3)
  of rkAvrJmp, rkAvrCall:
    # An absolute 22-bit WORD address, scattered across both words: k21..k17 in
    # bits 8:4 of the first, k16 in its bit 0, and k15..k0 in the second.
    let target = distance + int(absBase)
    if (target and 1) != 0:
      quit("nifasm: AVR call to an odd address: " & $target)
    let k = target div 2
    if k < 0 or k > 0x3FFFFF:
      quit("nifasm: AVR jmp/call target out of flash: " & $target)
    patchAvrWord(buf, at, 0xFE0E'u16,
                 (uint16((k shr 17) and 0x1F) shl 4) or uint16((k shr 16) and 1))
    patchAvrWord(buf, at + 2, 0x0000'u16, uint16(k and 0xFFFF))
  of rkAvrLdiAddr:
    # Two `ldi`s carrying a DATA address: low half, then high. `absBase` is what
    # the image writer contributes once it knows where the section lands.
    let value = distance + int(absBase)
    proc kBits(v: int): uint16 =
      ((uint16(v) shr 4) and 0xF) shl 8 or (uint16(v) and 0xF)
    patchAvrWord(buf, at, 0xF0F0'u16, kBits(value and 0xFF))
    patchAvrWord(buf, at + 2, 0xF0F0'u16, kBits((value shr 8) and 0xFF))
  else:
    quit("nifasm: not an AVR relocation: " & $kind)

# Jump optimization functions
proc updateRelocDisplacements*(buf: var Buffer) =
  ## Update all relocation displacements based on current label positions
  let labelPos = buf.labelPositions()   # O(1) per lookup; see `labelPositions`
  for reloc in buf.relocs:
    # Skip IAT calls - they are patched later when IAT address is known
    if reloc.kind == rkIatCall:
      continue
    let currentPos = reloc.position
    let t = int(reloc.target)
    if t < 0 or t >= labelPos.len or labelPos[t] < 0:
      quit("nifasm: Label not found")   # as `getLabelPosition`
    let targetPos = labelPos[t]
    let distance = calculateRelocDistance(currentPos, targetPos, reloc.kind)

    # Convert to signed 32-bit for proper encoding
    let signedDistance = int32(distance)

    # Check if we have enough space in the buffer
    let requiredSize =
      case reloc.kind
      of rkCall, rkJmp: currentPos + 5
      of rkLea: currentPos + 7
      of rkIatCall, rkJe, rkJne, rkJg, rkJl, rkJge, rkJle, rkJa, rkJb, rkJae, rkJbe,
         rkJo, rkJno, rkJs, rkJns, rkJp, rkJnp:
        currentPos + 6
      of rkB, rkBL, rkBEQ, rkBNE, rkCBZ, rkCBNZ, rkTBZ, rkTBNZ, rkADR, rkADRP:
        currentPos + 4  # All ARM64 instructions are 4 bytes
      of rkADRADD:
        currentPos + 8  # `adr` + `add|sub` pair
      of rkTB, rkTBL, rkTBcond, rkTADR:
        currentPos + 4  # a 32-bit Thumb-2 encoding: two halfwords
      of rkTTbh:
        currentPos + 2  # one halfword table entry
      of rkTMovwMovt, rkTMovwMovtFunc:
        currentPos + 8  # MOVW + MOVT pair
      of rkAvrRjmp, rkAvrRcall, rkAvrBrcond:
        currentPos + 2  # one AVR word
      of rkAvrJmp, rkAvrCall, rkAvrLdiAddr:
        currentPos + 4  # two words: an absolute branch, or the `ldi` pair
      of rkRvJ, rkRvJal, rkRvBranch:
        currentPos + 4  # one 32-bit RV32 word
      of rkRvAuipcAddi, rkRvLuiAddi:
        currentPos + 8  # the two-instruction address pair

    if requiredSize > buf.data.len:
      continue  # Skip this relocation if buffer is too small

    if reloc.kind == rkIatCall:
      # IAT call uses FF 15 [rip+disp32] - 6 bytes total
      # The displacement is at offset 2-5
      buf.data[currentPos + 2] = byte(signedDistance and 0xFF)
      buf.data[currentPos + 3] = byte((signedDistance shr 8) and 0xFF)
      buf.data[currentPos + 4] = byte((signedDistance shr 16) and 0xFF)
      buf.data[currentPos + 5] = byte((signedDistance shr 24) and 0xFF)
      continue

    if reloc.kind == rkLea:
      # LEA instruction is 7 bytes: 48 8D 05 (ModRM=05) disp32
      # distance is from end of instruction.
      # RIP-relative: effective address = RIP + disp.
      # RIP is address of next instruction.
      # So distance calculation is correct (toPos - (currentPos + 7)).
      discard

    # Update the displacement in the instruction
    case reloc.kind
    of rkIatCall:
      # IAT call: FF 15 [rip+disp32] - displacement at offset 2-5
      buf.data[currentPos + 2] = byte(signedDistance and 0xFF)
      buf.data[currentPos + 3] = byte((signedDistance shr 8) and 0xFF)
      buf.data[currentPos + 4] = byte((signedDistance shr 16) and 0xFF)
      buf.data[currentPos + 5] = byte((signedDistance shr 24) and 0xFF)
    of rkLea:
      # LEA uses 32-bit displacement (little-endian) at offset 3
      buf.data[currentPos + 3] = byte(signedDistance and 0xFF)
      buf.data[currentPos + 4] = byte((signedDistance shr 8) and 0xFF)
      buf.data[currentPos + 5] = byte((signedDistance shr 16) and 0xFF)
      buf.data[currentPos + 6] = byte((signedDistance shr 24) and 0xFF)
    of rkCall:
      # CALL uses 32-bit displacement (little-endian)
      buf.data[currentPos + 1] = byte(signedDistance and 0xFF)
      buf.data[currentPos + 2] = byte((signedDistance shr 8) and 0xFF)
      buf.data[currentPos + 3] = byte((signedDistance shr 16) and 0xFF)
      buf.data[currentPos + 4] = byte((signedDistance shr 24) and 0xFF)
    of rkJmp:
      # JMP uses 32-bit displacement (little-endian)
      buf.data[currentPos + 1] = byte(signedDistance and 0xFF)
      buf.data[currentPos + 2] = byte((signedDistance shr 8) and 0xFF)
      buf.data[currentPos + 3] = byte((signedDistance shr 16) and 0xFF)
      buf.data[currentPos + 4] = byte((signedDistance shr 24) and 0xFF)
    of rkJe, rkJne, rkJg, rkJl, rkJge, rkJle, rkJa, rkJb, rkJae, rkJbe,
       rkJo, rkJno, rkJs, rkJns, rkJp, rkJnp:
      # Conditional jumps use 32-bit displacement (little-endian)
      # Conditional jumps have 2-byte opcode, so displacement starts at +2
      buf.data[currentPos + 2] = byte(signedDistance and 0xFF)
      buf.data[currentPos + 3] = byte((signedDistance shr 8) and 0xFF)
      buf.data[currentPos + 4] = byte((signedDistance shr 16) and 0xFF)
      buf.data[currentPos + 5] = byte((signedDistance shr 24) and 0xFF)
    of rkB, rkBL:
      # ARM64 B/BL: 26-bit signed immediate, offset in instructions (divide distance by 4)
      let offsetInInstructions = distance div 4
      let imm26 = uint32(int32(offsetInInstructions) and 0x03FFFFFF)
      # Read existing instruction, preserve opcode bits (bits 31:26)
      let baseInstr = uint32(buf.data[currentPos]) or
                      (uint32(buf.data[currentPos + 1]) shl 8) or
                      (uint32(buf.data[currentPos + 2]) shl 16) or
                      (uint32(buf.data[currentPos + 3]) shl 24)
      let instr = (baseInstr and 0xFC000000'u32) or imm26
      buf.data[currentPos] = byte(instr and 0xFF)
      buf.data[currentPos + 1] = byte((instr shr 8) and 0xFF)
      buf.data[currentPos + 2] = byte((instr shr 16) and 0xFF)
      buf.data[currentPos + 3] = byte((instr shr 24) and 0xFF)
    of rkBEQ, rkBNE:
      # ARM64 conditional branches: 19-bit signed immediate, offset in instructions
      let offsetInInstructions = distance div 4
      let imm19 = uint32(int32(offsetInInstructions) and 0x7FFFF)
      let baseInstr = uint32(buf.data[currentPos]) or
                      (uint32(buf.data[currentPos + 1]) shl 8) or
                      (uint32(buf.data[currentPos + 2]) shl 16) or
                      (uint32(buf.data[currentPos + 3]) shl 24)
      let instr = (baseInstr and 0xFF00001F'u32) or (imm19 shl 5)
      buf.data[currentPos] = byte(instr and 0xFF)
      buf.data[currentPos + 1] = byte((instr shr 8) and 0xFF)
      buf.data[currentPos + 2] = byte((instr shr 16) and 0xFF)
      buf.data[currentPos + 3] = byte((instr shr 24) and 0xFF)
    of rkCBZ, rkCBNZ:
      # ARM64 compare and branch: 19-bit signed immediate, offset in instructions
      let offsetInInstructions = distance div 4
      let imm19 = uint32(int32(offsetInInstructions) and 0x7FFFF)
      let baseInstr = uint32(buf.data[currentPos]) or
                      (uint32(buf.data[currentPos + 1]) shl 8) or
                      (uint32(buf.data[currentPos + 2]) shl 16) or
                      (uint32(buf.data[currentPos + 3]) shl 24)
      let instr = (baseInstr and 0xFF00001F'u32) or (imm19 shl 5)
      buf.data[currentPos] = byte(instr and 0xFF)
      buf.data[currentPos + 1] = byte((instr shr 8) and 0xFF)
      buf.data[currentPos + 2] = byte((instr shr 16) and 0xFF)
      buf.data[currentPos + 3] = byte((instr shr 24) and 0xFF)
    of rkTBZ, rkTBNZ:
      # ARM64 test bit and branch: 14-bit signed immediate, offset in instructions
      let offsetInInstructions = distance div 4
      let imm14 = uint32(int32(offsetInInstructions) and 0x3FFF)
      let baseInstr = uint32(buf.data[currentPos]) or
                      (uint32(buf.data[currentPos + 1]) shl 8) or
                      (uint32(buf.data[currentPos + 2]) shl 16) or
                      (uint32(buf.data[currentPos + 3]) shl 24)
      let instr = (baseInstr and 0xFFF8001F'u32) or (imm14 shl 5)
      buf.data[currentPos] = byte(instr and 0xFF)
      buf.data[currentPos + 1] = byte((instr shr 8) and 0xFF)
      buf.data[currentPos + 2] = byte((instr shr 16) and 0xFF)
      buf.data[currentPos + 3] = byte((instr shr 24) and 0xFF)
    of rkADRADD:
      # ARM64 long-range address: `adr rd, .+lo` ; `add|sub rd, rd, #hi, lsl #12`.
      # Split the displacement into a 4096-granular part carried by the shifted
      # `add`/`sub` immediate and a remainder |lo| < 4096 that always fits ADR's
      # 21-bit signed field. Purely a distance computation — `adr` contributes the
      # PC — so no page arithmetic and no final-vaddr knowledge is needed.
      var hi = distance div 4096
      var lo = distance - hi * 4096          # Nim `div` truncates toward zero, so
      if lo < 0: lo += 4096; dec hi          # normalize to 0 <= lo < 4096
      let neg = hi < 0
      let mag = if neg: -hi else: hi
      if mag > 0xFFF:
        quit(
          "nifasm: AArch64 address materialization out of range: " & $distance &
          " bytes (limit ±16 MB)")
      let imm21 = uint32(int32(lo) and 0x1FFFFF)
      var adrInstr = uint32(buf.data[currentPos]) or
                     (uint32(buf.data[currentPos + 1]) shl 8) or
                     (uint32(buf.data[currentPos + 2]) shl 16) or
                     (uint32(buf.data[currentPos + 3]) shl 24)
      adrInstr = (adrInstr and 0x9F00001F'u32) or
                 ((imm21 and 0x03'u32) shl 29) or ((imm21 shr 2) shl 5)
      for i in 0 ..< 4:
        buf.data[currentPos + i] = byte((adrInstr shr (8 * i)) and 0xFF)
      # ADD/SUB (immediate), 64-bit, with `sh` (bit 22) set for the LSL #12 form.
      # The placeholder carries `rd`/`rn`; bit 30 selects SUB, so a negative
      # displacement only flips that bit.
      var addInstr = uint32(buf.data[currentPos + 4]) or
                     (uint32(buf.data[currentPos + 5]) shl 8) or
                     (uint32(buf.data[currentPos + 6]) shl 16) or
                     (uint32(buf.data[currentPos + 7]) shl 24)
      addInstr = (addInstr and 0xBF0003FF'u32) or 0x00400000'u32 or
                 (uint32(mag) shl 10)
      if neg: addInstr = addInstr or 0x40000000'u32
      for i in 0 ..< 4:
        buf.data[currentPos + 4 + i] = byte((addInstr shr (8 * i)) and 0xFF)
    of rkTTbh:
      # TBH table entry: a 16-bit halfword offset from the table start, which
      # is `reloc.position - reloc.addend` (entry i sits at tableStart + 2i).
      let dist = distance + reloc.addend
      if dist < 0 or dist > 0x1FFFE or (dist and 1) != 0:
        quit("nifasm: TBH table entry out of range or misaligned: " & $dist)
      let off = uint16(dist shr 1)
      buf.data[currentPos] = byte(off and 0xFF)
      buf.data[currentPos + 1] = byte(off shr 8)
    of rkTB, rkTBL, rkTBcond:
      # Thumb-2 32-bit branches. Two little-endian HALFWORDS, high one first.
      #
      # B.W / BL share the S:I1:I2:imm10:imm11 layout with the sign-dependent
      # J-bit inversion (`I1 = NOT(J1 XOR S)`), so the J bits WRITTEN are
      # `J = NOT(I) XOR S`. B<cond>.W instead stores S:J2:J1:imm6:imm11 straight,
      # with no inversion and only ±1 MB of reach because four bits went to the
      # condition — which is read back out of the existing halfword here, so one
      # relocation kind serves all fourteen conditions.
      let wide = reloc.kind != rkTBcond
      let limit = if wide: 1 shl 24 else: 1 shl 20
      if distance < -limit or distance >= limit or (distance and 1) != 0:
        quit(
          "nifasm: Thumb branch out of range or misaligned: " & $distance &
          " bytes (limit ±" & $(limit div 1024 div 1024) & " MB)")
      let off = int32(distance) shr 1              # in halfwords
      let s0 = uint16((off shr 23) and 0x1)        # sign
      let imm11 = uint16(off and 0x7FF)
      var hi, lo: uint16
      if wide:
        let i1 = uint16((off shr 22) and 0x1)
        let i2 = uint16((off shr 21) and 0x1)
        let j1 = (not i1) and 0x1 xor s0
        let j2 = (not i2) and 0x1 xor s0
        let imm10 = uint16((off shr 11) and 0x3FF)
        hi = 0xF000'u16 or (s0 shl 10) or imm10
        lo = (if reloc.kind == rkTBL: 0xD000'u16 else: 0x9000'u16) or
             (j1 shl 13) or (j2 shl 11) or imm11
      else:
        let oldHi = uint16(buf.data[currentPos]) or (uint16(buf.data[currentPos + 1]) shl 8)
        let cond = (oldHi shr 6) and 0xF          # preserved from the placeholder
        let j1 = uint16((off shr 17) and 0x1)
        let j2 = uint16((off shr 18) and 0x1)
        let imm6 = uint16((off shr 11) and 0x3F)
        hi = 0xF000'u16 or (s0 shl 10) or (cond shl 6) or imm6
        lo = 0x8000'u16 or (j1 shl 13) or (j2 shl 11) or imm11
      buf.data[currentPos] = byte(hi and 0xFF)
      buf.data[currentPos + 1] = byte((hi shr 8) and 0xFF)
      buf.data[currentPos + 2] = byte(lo and 0xFF)
      buf.data[currentPos + 3] = byte((lo shr 8) and 0xFF)
    of rkTADR:
      # ADR rd, label => ADD/SUB rd, PC, #imm12 against Align(PC, 4). The
      # placeholder carries `rd` in the low halfword; a negative displacement
      # selects the SUB form (T2) rather than negating an immediate that has no
      # sign bit. The alignment matters: PC is `pos + 4`, which is only
      # 4-aligned when the instruction itself is, so the addend is measured from
      # the ALIGNED value and the difference folded into the immediate.
      let pcAligned = ((currentPos + 4) div 4) * 4
      let target = currentPos + 4 + distance
      let delta = target - pcAligned
      if delta < -4095 or delta > 4095:
        quit(
          "nifasm: Thumb ADR out of range: " & $delta & " bytes (limit ±4 KB)")
      let mag = uint32(if delta < 0: -delta else: delta)
      let i = uint16((mag shr 11) and 0x1)
      let imm3 = uint16((mag shr 8) and 0x7)
      let imm8 = uint16(mag and 0xFF)
      let oldLo = uint16(buf.data[currentPos + 2]) or (uint16(buf.data[currentPos + 3]) shl 8)
      let rd = (oldLo shr 8) and 0xF
      let hi = (if delta < 0: 0xF2AF'u16 else: 0xF20F'u16) or (i shl 10)
      let lo = (imm3 shl 12) or (rd shl 8) or imm8
      buf.data[currentPos] = byte(hi and 0xFF)
      buf.data[currentPos + 1] = byte((hi shr 8) and 0xFF)
      buf.data[currentPos + 2] = byte(lo and 0xFF)
      buf.data[currentPos + 3] = byte((lo shr 8) and 0xFF)
    of rkTMovwMovt, rkTMovwMovtFunc:
      # MOVW rd, #lo16 ; MOVT rd, #hi16 — the label's ABSOLUTE address. `distance`
      # is the target position (see `calculateRelocDistance`); the section's load
      # address is added later by the image writer, which knows it.
      #
      # A CODE address additionally carries bit 0, the Thumb-state marker. See
      # `rkTMovwMovtFunc` — omitting it produces a pointer that faults only when
      # called, and on a core with no fault handler that is a silent lockup.
      let thumbBit = if reloc.kind == rkTMovwMovtFunc: 1'u32 else: 0'u32
      buf.data.patchThumbMovwMovtPair(currentPos,
                                      uint32(distance) + buf.absBase + thumbBit)
    of rkAvrRjmp, rkAvrRcall, rkAvrBrcond, rkAvrJmp, rkAvrCall, rkAvrLdiAddr:
      patchAvrReloc(buf.data, buf.absBase, currentPos, reloc.kind, distance)
    of rkRvJ, rkRvJal:
      # RV32 J-type `jal rd, label`. The 20-bit field is scattered as
      # imm[20|10:1|11|19:12] and the low bit is IMPLICIT — a target address is
      # always even — so the reach is ±1 MiB, not ±512 KiB. `rd` is already in the
      # placeholder (`x0` for a jump, `ra` for a call), which is the whole
      # difference between the two kinds, so it is preserved rather than re-derived.
      if (distance and 1) != 0:
        quit("nifasm: RV32 jal to an odd address: " & $distance)
      if distance < -(1 shl 20) or distance >= (1 shl 20):
        quit(
          "nifasm: RV32 jal out of range: " & $distance & " bytes (limit ±1 MB)")
      let d = cast[uint32](int32(distance))
      var instr = uint32(buf.data[currentPos]) or
                  (uint32(buf.data[currentPos + 1]) shl 8) or
                  (uint32(buf.data[currentPos + 2]) shl 16) or
                  (uint32(buf.data[currentPos + 3]) shl 24)
      instr = instr and 0x0000_0FFF'u32           # keep rd and the opcode
      instr = instr or (((d shr 20) and 0x1'u32) shl 31)
      instr = instr or (((d shr 1) and 0x3FF'u32) shl 21)
      instr = instr or (((d shr 11) and 0x1'u32) shl 20)
      instr = instr or (((d shr 12) and 0xFF'u32) shl 12)
      buf.data[currentPos]     = byte(instr and 0xFF)
      buf.data[currentPos + 1] = byte((instr shr 8) and 0xFF)
      buf.data[currentPos + 2] = byte((instr shr 16) and 0xFF)
      buf.data[currentPos + 3] = byte((instr shr 24) and 0xFF)
    of rkRvBranch:
      # RV32 B-type. imm[12|10:5] in [31:25] and imm[4:1|11] in [11:7], with the
      # low bit implicit again — so ±4 KiB. Everything else in the word (funct3,
      # which IS the condition, and both source registers) is preserved.
      if (distance and 1) != 0:
        quit("nifasm: RV32 branch to an odd address: " & $distance)
      if distance < -4096 or distance > 4094:
        quit(
          "nifasm: RV32 branch out of range: " & $distance & " bytes (limit ±4 KB); " &
          "the selector must invert it over a `jal`")
      let d = cast[uint32](int32(distance))
      var instr = uint32(buf.data[currentPos]) or
                  (uint32(buf.data[currentPos + 1]) shl 8) or
                  (uint32(buf.data[currentPos + 2]) shl 16) or
                  (uint32(buf.data[currentPos + 3]) shl 24)
      instr = instr and 0x01FF_F07F'u32           # keep rs2, rs1, funct3, opcode
      instr = instr or (((d shr 12) and 0x1'u32) shl 31)
      instr = instr or (((d shr 5) and 0x3F'u32) shl 25)
      instr = instr or (((d shr 1) and 0xF'u32) shl 8)
      instr = instr or (((d shr 11) and 0x1'u32) shl 7)
      buf.data[currentPos]     = byte(instr and 0xFF)
      buf.data[currentPos + 1] = byte((instr shr 8) and 0xFF)
      buf.data[currentPos + 2] = byte((instr shr 16) and 0xFF)
      buf.data[currentPos + 3] = byte((instr shr 24) and 0xFF)
    of rkRvAuipcAddi, rkRvLuiAddi:
      # The two-instruction address pair. `auipc` adds its hi20 to the pair's OWN
      # address, so the value split here is a displacement; `lui` loads hi20
      # outright, so it is an absolute address and `absBase` applies — the same
      # split the Thumb MOVW/MOVT pair makes between its two kinds.
      #
      # `+ 0x800` before the shift is load-bearing: the `addi` field is
      # sign-extended, so a `lo12` at or above 0x800 reads as negative and
      # subtracts 0x1000 from the result. Rounding hi20 up cancels it exactly.
      let v = (if reloc.kind == rkRvLuiAddi: cast[uint32](int32(distance)) + buf.absBase
               else: cast[uint32](int32(distance)))
      let hi20 = (v + 0x800'u32) shr 12
      let lo12 = v - (hi20 shl 12)
      for half in 0 ..< 2:
        let o = currentPos + 4 * half
        var instr = uint32(buf.data[o]) or (uint32(buf.data[o + 1]) shl 8) or
                    (uint32(buf.data[o + 2]) shl 16) or (uint32(buf.data[o + 3]) shl 24)
        if half == 0:
          instr = (instr and 0x0000_0FFF'u32) or ((hi20 and 0xFFFFF'u32) shl 12)
        else:
          instr = (instr and 0x000F_FFFF'u32) or ((lo12 and 0xFFF'u32) shl 20)
        buf.data[o]     = byte(instr and 0xFF)
        buf.data[o + 1] = byte((instr shr 8) and 0xFF)
        buf.data[o + 2] = byte((instr shr 16) and 0xFF)
        buf.data[o + 3] = byte((instr shr 24) and 0xFF)
    of rkADR:
      # ARM64 ADR: 21-bit signed immediate, byte offset from PC
      if distance < -(1 shl 20) or distance >= (1 shl 20):
        quit(
          "nifasm: AArch64 ADR out of range: " & $distance & " bytes (limit ±1 MB)")
      let imm21 = uint32(int32(distance) and 0x1FFFFF)
      let baseInstr = uint32(buf.data[currentPos]) or
                      (uint32(buf.data[currentPos + 1]) shl 8) or
                      (uint32(buf.data[currentPos + 2]) shl 16) or
                      (uint32(buf.data[currentPos + 3]) shl 24)
      # ADR encoding: immhi:immlo at bits 30:29 and 23:5
      let immlo = (imm21 and 0x03'u32) shl 29
      let immhi = (imm21 shr 2) shl 5
      let instr = (baseInstr and 0x9F00001F'u32) or immlo or immhi
      buf.data[currentPos] = byte(instr and 0xFF)
      buf.data[currentPos + 1] = byte((instr shr 8) and 0xFF)
      buf.data[currentPos + 2] = byte((instr shr 16) and 0xFF)
      buf.data[currentPos + 3] = byte((instr shr 24) and 0xFF)
    of rkADRP:
      # ARM64 ADRP: 21-bit signed immediate (page address), offset in instructions
      # Page address = (offset_in_instructions * 4) and 0xFFFFF000
      let offsetInInstructions = distance div 4
      let pageOffset = (offsetInInstructions * 4) div 4096  # Page offset (12-bit aligned)
      let imm21 = uint32(int32(pageOffset) and 0x1FFFFF)
      let baseInstr = uint32(buf.data[currentPos]) or
                      (uint32(buf.data[currentPos + 1]) shl 8) or
                      (uint32(buf.data[currentPos + 2]) shl 16) or
                      (uint32(buf.data[currentPos + 3]) shl 24)
      # ADRP encoding: immhi:immlo at bits 30:29 and 23:5
      let immlo = (imm21 and 0x03'u32) shl 29
      let immhi = (imm21 shr 2) shl 5
      let instr = (baseInstr and 0x9F00001F'u32) or immlo or immhi
      buf.data[currentPos] = byte(instr and 0xFF)
      buf.data[currentPos + 1] = byte((instr shr 8) and 0xFF)
      buf.data[currentPos + 2] = byte((instr shr 16) and 0xFF)
      buf.data[currentPos + 3] = byte((instr shr 24) and 0xFF)

proc inFixedRange*(buf: Buffer; pos: int): bool {.inline.} =
  ## Whether byte position `pos` lies inside a layout-frozen `casejmp` region
  ## (see `fixedRanges`). Instructions there keep their exact size and position
  ## relative to the region start; the optimizers only patch their displacements.
  for (s, e) in buf.fixedRanges:
    if pos >= s and pos < e: return true
  false

proc isUncondJump(kind: RelocKind): bool {.inline.} =
  ## An unconditional PC-relative transfer that ALWAYS falls to its target and never
  ## returns: x86 `jmp` and AArch64 `b`. (Calls `rkCall`/`rkBL` return; conditional
  ## branches may fall through — neither is unconditional.)
  kind in {rkJmp, rkB, rkTB, rkRvJ}

proc isThreadableBranch(kind: RelocKind): bool {.inline.} =
  ## A control transfer whose *target label* we may retarget to skip a jump hop:
  ## every conditional/unconditional branch on both arches. NOT calls (`rkCall`/`rkBL`,
  ## which return to the following instruction) and NOT address materialization
  ## (`rkLea`/`rkADR`/`rkADRP`), whose "target" is a data/code address, not a hop.
  kind in {rkJmp, rkJe, rkJne, rkJg, rkJl, rkJge, rkJle, rkJa, rkJb, rkJae, rkJbe,
           rkJo, rkJno, rkJs, rkJns, rkJp, rkJnp,
           rkB, rkBEQ, rkBNE, rkCBZ, rkCBNZ, rkTBZ, rkTBNZ,
           rkTB, rkTBcond,
           rkRvJ, rkRvBranch}
  # RV32: `threadJumps` is only run from `writeelf`, never on the RV32 path, so
  # these two are inert today. Should threading reach RV32, `rkRvBranch` has no
  # relaxation — retargeting one past ±4 KiB fails in `patchRvBranch`.

proc prunePositions(buf: var Buffer; dead: seq[bool]): seq[int] =
  ## Delete the instruction of every reloc `i` with `dead[i]` (its `originalSize`
  ## bytes), then rebase every label and surviving reloc and drop the pruned
  ## relocs. Returns this step's old→new byte-position map (length
  ## `buf.data.len + 1`, indexed by the PRE-prune offset; a byte inside a deleted
  ## instruction maps to where its successor lands) so callers can compose it
  ## into a running map. Arch-agnostic: touches only positions.
  ##
  ## The code buffer is the whole program's, so the surviving bytes move span by
  ## span; the deleted instructions are few.
  var spans: seq[(int, int)] = @[]          # (position, size) of each deletion
  for i in 0 ..< buf.relocs.len:
    if dead[i]: spans.add (buf.relocs[i].position, buf.relocs[i].originalSize)
  spans.sort(proc (a, b: (int, int)): int = cmp(a[0], b[0]))   # positions are distinct
  let curLen = buf.data.len
  result = newSeq[int](curLen + 1)
  var src = 0
  var dst = 0
  for (pos, size) in spans:
    if pos < src: continue                  # a second reloc on a deleted instruction
    let keep = pos - src
    buf.data.compact(dst, src, keep)
    for k in 0 ..< keep: result[src + k] = dst + k
    dst += keep
    for k in pos ..< pos + size: result[k] = dst
    src = pos + size
  let keep = curLen - src
  buf.data.compact(dst, src, keep)
  for k in 0 ..< keep: result[src + k] = dst + k
  dst += keep
  result[curLen] = dst
  buf.data.setLen dst
  for k in 0 ..< buf.labels.len:
    buf.labels[k].position = result[buf.labels[k].position]
  for k in 0 ..< buf.fixedRanges.len:      # no deletion happens INSIDE a fixed range
    buf.fixedRanges[k] = (result[buf.fixedRanges[k][0]], result[buf.fixedRanges[k][1]])
  var kept = 0
  for i in 0 ..< buf.relocs.len:
    if dead[i]: continue
    var r = buf.relocs[i]
    r.position = result[r.position]
    buf.relocs[kept] = r
    inc kept
  buf.relocs.setLen kept

proc threadJumps*(buf: var Buffer): seq[int] =
  ## Architecture-agnostic jump optimization on the `(relocs, labels, data)` model —
  ## no x86/AArch64 encoding knowledge, only byte positions and label ids. Two effects,
  ## iterated to a fixpoint (a prune can expose a fresh fall-through; a retarget can
  ## expose a fresh dead jump):
  ##
  ##  1. THREADING — a branch whose target label sits exactly on an UNCONDITIONAL jump
  ##     is retargeted to that jump's ultimate destination (chain-followed through
  ##     `jmp → jmp → …`, cycle-guarded). Pure `reloc.target` rewrite, no bytes move.
  ##     `jcc L; L: jmp M`  ⇒  `jcc M` (same semantics: taking the branch reached L only
  ##     to immediately jump to M).
  ##  2. DEAD-JUMP PRUNE — an unconditional jump whose (possibly retargeted) destination
  ##     is its own fall-through (the immediately following byte) is removed entirely:
  ##     `jmp L; L: …`  ⇒  `L: …`. Bytes are deleted and every later position rebased.
  ##
  ## Returns an old→new byte-position map (length `buf.data.len + 1`, indexed by the
  ## ORIGINAL offset) so the caller can remap external code offsets (gvar/`lea` patch
  ## sites, TLS-prologue entry), exactly like `shortenX64Jumps`. Run this BEFORE
  ## `shortenX64Jumps` (compose the two position maps) — threading first exposes more
  ## short-jump opportunities and removes jumps the shortener would otherwise relax.
  let origLen = buf.data.len
  # Composed old→new map, updated after each prune iteration (identity to start).
  result = newSeq[int](origLen + 1)
  for i in 0 .. origLen: result[i] = i

  var changed = true
  var guard = 0
  # Scratch tables, allocated once and cleared each iteration (their contents are
  # rebuilt from scratch every pass; only the backing storage is reused).
  var labelPos = initTable[int, int]()      # label id → byte position
  var uncondAt = initTable[int, int]()      # byte position → reloc index
  var dead: seq[bool] = @[]                 # per reloc: a dead jump, pruned
  while changed and guard <= buf.relocs.len + 1:
    changed = false
    inc guard

    # Current label positions and the reloc index of any unconditional jump that
    # STARTS exactly at a given byte position (one instruction per position).
    labelPos.clear()
    for ld in buf.labels: labelPos[int(ld.id)] = ld.position
    uncondAt.clear()
    for i in 0 ..< buf.relocs.len:
      if isUncondJump(buf.relocs[i].kind):
        uncondAt[buf.relocs[i].position] = i

    # ── 1. THREADING: retarget every branch through unconditional-jump chains ──
    # `jcc L; L: jmp M`  ⇒  `jcc M`. Follow `jmp → jmp → …` to the ultimate target,
    # cycle-guarded (self-loop or hop count exceeding the reloc count = stop).
    for i in 0 ..< buf.relocs.len:
      if not isThreadableBranch(buf.relocs[i].kind): continue
      var dest = buf.relocs[i].target
      var hops = 0
      while hops <= buf.relocs.len:
        if not labelPos.hasKey(int(dest)): break
        let tp = labelPos.getOrQuit(int(dest))
        if not uncondAt.hasKey(tp): break
        let nxt = buf.relocs[uncondAt.getOrQuit(tp)].target
        if int(nxt) == int(dest): break        # self-loop: stop
        dest = nxt
        inc hops
      if int(dest) != int(buf.relocs[i].target):
        buf.relocs[i].target = dest
        # not a byte change; loop again so a newly-exposed dead jump is pruned

    # ── 2. PRUNE: collect unconditional jumps to their own fall-through ──
    dead.setLen 0
    dead.setLen buf.relocs.len
    var anyDead = false
    for i in 0 ..< buf.relocs.len:
      let r = buf.relocs[i]
      if isUncondJump(r.kind) and labelPos.hasKey(int(r.target)) and
         labelPos.getOrQuit(int(r.target)) == r.position + r.originalSize and
         not inFixedRange(buf, r.position):    # a casejmp slot keeps its exact size
        dead[i] = true
        anyDead = true
    if not anyDead: continue                  # threading may still have changed targets

    # Drop the dead-jump bytes and compose this step's map into the running one.
    let iterMap = prunePositions(buf, dead)
    for o in 0 .. origLen: result[o] = iterMap[result[o]]
    changed = true

proc isInvertibleCond(kind: RelocKind): bool {.inline.} =
  ## A conditional branch whose sense we can flip in place — every x86 `jcc` (`0F 8x`
  ## long form) and the AArch64 conditional/compare/test-bit branches. Excludes
  ## unconditional jumps, calls and address materialization.
  kind in {rkJe, rkJne, rkJg, rkJl, rkJge, rkJle, rkJa, rkJb, rkJae, rkJbe,
           rkJo, rkJno, rkJs, rkJns, rkJp, rkJnp,
           rkBEQ, rkBNE, rkCBZ, rkCBNZ, rkTBZ, rkTBNZ}

proc inverseCond(kind: RelocKind): RelocKind =
  ## The opposite-sense branch kind (RelocKind level; the encoded bytes are flipped by
  ## `invertCondBytes`). x86 pairs mirror the `0F 8x` opcode's low bit; AArch64 pairs
  ## mirror the B.cond `cond[0]` / CBZ·TBZ `op` bit.
  case kind
  of rkJe: rkJne
  of rkJne: rkJe
  of rkJg: rkJle
  of rkJle: rkJg
  of rkJl: rkJge
  of rkJge: rkJl
  of rkJa: rkJbe
  of rkJbe: rkJa
  of rkJb: rkJae
  of rkJae: rkJb
  of rkJo: rkJno
  of rkJno: rkJo
  of rkJs: rkJns
  of rkJns: rkJs
  of rkJp: rkJnp
  of rkJnp: rkJp
  of rkBEQ: rkBNE
  of rkBNE: rkBEQ
  of rkCBZ: rkCBNZ
  of rkCBNZ: rkCBZ
  of rkTBZ: rkTBNZ
  of rkTBNZ: rkTBZ
  else: kind                                    # unreachable (guarded by isInvertibleCond)

proc invertCondBytes(buf: var Buffer; pos: int; kind: RelocKind) =
  ## Arch-specific: flip the ENCODED condition of the branch at `pos` in place. The
  ## RelocKind carries the arch (x86 `rkJ*` vs AArch64 `rkB*`/`rkCB*`/`rkTB*`), so we
  ## dispatch on it — the only place in this pass that touches instruction encoding.
  case kind
  of rkJe, rkJne, rkJg, rkJl, rkJge, rkJle, rkJa, rkJb, rkJae, rkJbe,
     rkJo, rkJno, rkJs, rkJns, rkJp, rkJnp:
    # x86 long form `0F 8x disp32`: the condition is the opcode's low bit (`8x`).
    buf.data[pos + 1] = buf.data[pos + 1] xor 1'u8
  of rkBEQ, rkBNE:
    # AArch64 B.cond: `cond` in bits 3:0; invert bit 0 (EQ↔NE). Little-endian byte 0.
    buf.data[pos] = buf.data[pos] xor 1'u8
  of rkCBZ, rkCBNZ, rkTBZ, rkTBNZ:
    # AArch64 CBZ/CBNZ and TBZ/TBNZ: the `op` bit sits at bit 24 → byte 3, bit 0.
    buf.data[pos + 3] = buf.data[pos + 3] xor 1'u8
  else: discard                                 # unreachable (guarded by isInvertibleCond)

proc invertCondJumps*(buf: var Buffer): seq[int] =
  ## Branch-inversion companion to `threadJumps`: fold `jcc L; jmp M; L:` into `jncc M`.
  ## When a conditional branch's fall-through is exactly an unconditional jump and the
  ## branch's own target is the byte immediately after that jump, invert the branch's
  ## condition, retarget it to the jump's destination, and delete the now-redundant
  ## jump. Net: two control instructions become one, no change in semantics.
  ##
  ## Pattern detection is arch-agnostic (positions, kinds, label ids); only the opcode
  ## flip in `invertCondBytes` is arch-specific. Iterated to a fixpoint (removing a jump
  ## can expose a fresh pattern). Returns a composed old→new byte-position map like
  ## `threadJumps`/`shortenX64Jumps`. Run AFTER `threadJumps` and BEFORE the x64
  ## shortener (inversion drops a `jmp rel32`, one fewer jump for the shortener to size).
  let origLen = buf.data.len
  result = newSeq[int](origLen + 1)
  for i in 0 .. origLen: result[i] = i

  var changed = true
  var guard = 0
  while changed and guard <= buf.relocs.len + 1:
    changed = false
    inc guard

    var labelPos = initTable[int, int]()        # label id → position
    for ld in buf.labels: labelPos[int(ld.id)] = ld.position
    var labelAt = initHashSet[int]()            # positions that carry a label
    for ld in buf.labels: labelAt.incl ld.position
    var uncondAt = initTable[int, int]()        # byte position → reloc index of a `jmp`/`b`
    for i in 0 ..< buf.relocs.len:
      if isUncondJump(buf.relocs[i].kind):
        uncondAt[buf.relocs[i].position] = i

    var dead = newSeq[bool](buf.relocs.len)     # per reloc: a jump removed by inversion
    var deadCount = 0
    for i in 0 ..< buf.relocs.len:
      if not isInvertibleCond(buf.relocs[i].kind): continue
      let jccPos = buf.relocs[i].position
      if inFixedRange(buf, jccPos): continue    # a casejmp slot keeps its exact size
      let jmpPos = jccPos + buf.relocs[i].originalSize    # the branch's fall-through
      if not uncondAt.hasKey(jmpPos): continue            # fall-through is not a bare jump
      let j = uncondAt.getOrQuit(jmpPos)
      if dead[j]: continue                                 # jump already claimed this pass
      if inFixedRange(buf, jmpPos): continue               # jmp inside a frozen region
      let afterJmp = jmpPos + buf.relocs[j].originalSize
      # The branch must target exactly the instruction after the jump (label `L`)…
      if not labelPos.hasKey(int(buf.relocs[i].target)): continue
      if labelPos.getOrQuit(int(buf.relocs[i].target)) != afterJmp: continue
      # …and nothing may target the jump itself — else deleting it would silently
      # redirect that path to the fall-through instead of the jump's destination.
      if jmpPos in labelAt: continue
      # Flip the condition, steer the branch at the jump's target `M`, drop the jump.
      invertCondBytes(buf, jccPos, buf.relocs[i].kind)
      buf.relocs[i].kind = inverseCond(buf.relocs[i].kind)
      buf.relocs[i].target = buf.relocs[j].target
      dead[j] = true
      inc deadCount

    if deadCount == 0: break
    when defined(nifasmDbgInvert):
      stderr.writeLine "nifasmDbgInvert: folded " & $deadCount & " jcc-over-jmp site(s)"
    let iterMap = prunePositions(buf, dead)
    for o in 0 .. origLen: result[o] = iterMap[result[o]]
    changed = true

proc finalize*(buf: var Buffer) =
  ## Patch every remaining (long-form) jump/branch/lea displacement from the final
  ## label positions. The rel32→rel8 shortener (`shortenX64Jumps`) — when the
  ## backend runs it — rewrites the buffer and patches the short jumps inline
  ## *before* this, leaving only the long forms it re-tracked for us to patch here.
  buf.updateRelocDisplacements()
