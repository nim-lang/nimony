# Nifasm - x86_64 Binary Assembler
# A dependency-free x86_64 assembler that emits binary instruction bytes


import ../core/[buffers, relocs]

type
  # x86_64 64-bit general purpose registers
  Register* = enum
    RAX = 0, RCX = 1, RDX = 2, RBX = 3, RSP = 4, RBP = 5, RSI = 6, RDI = 7,
    R8 = 8, R9 = 9, R10 = 10, R11 = 11, R12 = 12, R13 = 13, R14 = 14, R15 = 15

  # Addressing modes for ModR/M byte
  SegOverride* = enum
    ## A legacy segment-override prefix. `segFs` is how the Linux/ELF target
    ## reaches arkham's own thread-local block (`FS_base + disp32`); `segGs` is
    ## how the Windows target reaches a FIXED field of the TEB — the loader's
    ## `ThreadLocalStoragePointer` at `gs:0x58`, which is where a PE image's
    ## static thread-locals are found. Both encode identically apart from the
    ## prefix byte.
    segNone = 0'u8
    segFs = 0x64'u8
    segGs = 0x65'u8

  AddressingMode* = enum
    amIndirect = 0b00,        # Indirect memory addressing
    amIndirectDisp8 = 0b01,   # Indirect with 8-bit displacement
    amIndirectDisp32 = 0b10,  # Indirect with 32-bit displacement
    amDirect = 0b11           # Direct register addressing

  # Memory operand
  MemoryOperand* = object
    base*: Register
    index*: Register
    scale*: int  # 1, 2, 4, or 8
    displacement*: int32
    hasIndex*: bool
    noBase*: bool        # `[index*scale + disp32]` with NO base register (SIB
                         # base=101 under mod=00). `base` must be left RAX so the
                         # emitters' REX.B-from-base computations stay silent.
    seg*: SegOverride    # segment-override prefix, if any (thread-local storage)
    tlsRel*: bool        # the displacement is a thread-local's offset that the
                         # SYSTEM linker must supply (`--emit-obj`): always
                         # encoded as a disp32, whose position is recorded in
                         # `Bytes.tlsSites`. Its value is the offset in nifasm's
                         # block, which becomes the relocation's addend.

# REX prefix encoding
type RexPrefix* = object
  w*: bool  # 64-bit operand size
  r*: bool  # Extension of ModR/M reg field
  x*: bool  # Extension of SIB index field
  b*: bool  # Extension of ModR/M r/m field

proc encodeRex(rex: RexPrefix): byte =
  result = 0x40  # Base REX prefix
  if rex.w: result = result or 0x08
  if rex.r: result = result or 0x04
  if rex.x: result = result or 0x02
  if rex.b: result = result or 0x01

proc needsRex(reg: Register): bool =
  int(reg) >= 8

# ModR/M byte encoding
proc encodeModRM(mode: AddressingMode; reg: int; rm: int): byte =
  byte((int(mode) shl 6) or ((reg and 0x07) shl 3) or (rm and 0x07))

# SIB byte encoding
proc encodeSIB(scale: int; index: int; base: int): byte =
  let scaleBits =
    case scale
    of 1: 0b00
    of 2: 0b01
    of 4: 0b10
    of 8: 0b11
    else: 0b00
  byte((scaleBits shl 6) or ((index and 0x07) shl 3) or (base and 0x07))

proc emitSegPrefix(dest: var Bytes; mem: MemoryOperand) =
  ## A legacy segment-override prefix (FS = 0x64 / GS = 0x65, for thread-local
  ## storage) must
  ## precede the REX prefix and opcode, so it is emitted by the instruction
  ## encoder *before* anything else — NOT inside `emitMem` (which runs last, after
  ## REX+opcode are already in `dest`, where the prefix byte would be misplaced).
  if mem.seg != segNone:
    dest.add(byte(mem.seg))

proc emitMem(dest: var Bytes; reg: int; mem: MemoryOperand) =
  # A segment-relative (thread-local) operand is displacement-only: the effective
  # address is `SEG_base + disp32`, with NO base/index register — otherwise a frame
  # pointer or any GPR left in `mem.base` would corrupt the address. Encode it as
  # ModRM mod=00 rm=100 (SIB form) + SIB base=101/index=100 (neither) + disp32.
  if mem.seg != segNone:
    dest.add(encodeModRM(amIndirect, reg, 0b100))   # mod=00, rm=100 → SIB follows
    dest.add(encodeSIB(1, 0b100, 0b101))            # index=none, base=none → [disp32]
    if mem.tlsRel: dest.tlsSites.add dest.getCurrentPosition()
    dest.addt32(mem.displacement)
    return
  if mem.noBase:
    # `[index*scale + disp32]`: mod=00 rm=100 → SIB, SIB.base=101 means "no base,
    # disp32 follows" under mod=00 — the disp32 is mandatory even when zero.
    dest.add(encodeModRM(amIndirect, reg, 0b100))
    dest.add(encodeSIB(mem.scale, int(mem.index), 0b101))
    dest.addt32(mem.displacement)
    return
  # Emit ModRM (and SIB/Disp) for memory operand
  var modb = 0
  var rmb = int(mem.base) and 7
  var sib = false
  var dispSize = 0 # 0, 1, 4

  if mem.hasIndex or mem.base == RSP or mem.base == R12:
    sib = true
    rmb = 4 # SIB follows

  # Determine Mod and DispSize
  if mem.tlsRel:
    modb = 0b10 # the linker writes the displacement: it needs all 32 bits
    dispSize = 4
  elif mem.displacement == 0 and (mem.base != RBP and mem.base != R13):
    modb = 0b00 # Indirect
  elif mem.displacement >= -128 and mem.displacement <= 127:
    modb = 0b01 # Indirect + Disp8
    dispSize = 1
  else:
    modb = 0b10 # Indirect + Disp32
    dispSize = 4

  dest.add(encodeModRM(AddressingMode(modb), reg, rmb))

  if sib:
    var index = 4 # None (RSP)
    if mem.hasIndex:
      index = int(mem.index)
    dest.add(encodeSIB(mem.scale, index, int(mem.base)))

  if dispSize == 1:
    dest.add(byte(mem.displacement and 0xFF))
  elif dispSize == 4:
    if mem.tlsRel: dest.tlsSites.add dest.getCurrentPosition()
    dest.addt32(mem.displacement)

# Core MOV instruction implementations
proc emitMov*(dest: var Bytes; a, b: Register) =
  ## Emit MOV instruction: MOV a, b (move from b to a)
  ## Opcode 0x89: MOV r/m64, r64 - reg field is source, r/m field is destination
  var rex = RexPrefix(w: true)

  # For 0x89: r/m is dest (a), reg is source (b)
  # REX.R extends reg (source), REX.B extends r/m (dest)
  if needsRex(b): rex.r = true  # source register extension
  if needsRex(a): rex.b = true  # destination register extension

  if rex.r or rex.b or rex.w:
    dest.add(encodeRex(rex))

  dest.add(0x89)  # MOV r/m64, r64 opcode
  dest.add(encodeModRM(amDirect, int(b), int(a)))  # reg=source(b), rm=dest(a)

proc emitMov*(dest: var Bytes; reg: Register; mem: MemoryOperand) =
  ## Emit MOV instruction: MOV reg, mem (load)
  emitSegPrefix(dest, mem)
  var rex = RexPrefix(w: true)
  if needsRex(reg): rex.r = true
  if needsRex(mem.base): rex.b = true
  if mem.hasIndex and needsRex(mem.index): rex.x = true

  if rex.r or rex.b or rex.x or rex.w:
    dest.add(encodeRex(rex))

  dest.add(0x8B) # MOV r64, r/m64
  dest.emitMem(int(reg), mem)

proc emitMov*(dest: var Bytes; mem: MemoryOperand; reg: Register) =
  ## Emit MOV instruction: MOV mem, reg (store)
  emitSegPrefix(dest, mem)
  var rex = RexPrefix(w: true)
  if needsRex(reg): rex.r = true
  if needsRex(mem.base): rex.b = true
  if mem.hasIndex and needsRex(mem.index): rex.x = true

  if rex.r or rex.b or rex.x or rex.w:
    dest.add(encodeRex(rex))

  dest.add(0x89) # MOV r/m64, r64
  dest.emitMem(int(reg), mem)

proc emitMovToMemSized*(dest: var Bytes; mem: MemoryOperand; reg: Register; bits: int) =
  ## Store the low `bits` of `reg` to `mem` (sized store; bits ∈ {8,16,32,64}), so
  ## a narrow store does not clobber the bytes of an adjacent field/element.
  if bits >= 64:
    emitMov(dest, mem, reg); return
  emitSegPrefix(dest, mem)
  if bits == 16: dest.add(0x66)                 # operand-size override → 16-bit
  var rex = RexPrefix(w: false)
  if needsRex(reg): rex.r = true
  if needsRex(mem.base): rex.b = true
  if mem.hasIndex and needsRex(mem.index): rex.x = true
  # An 8-bit store from SPL/BPL/SIL/DIL (regs 4..7) requires a REX prefix; without
  # one those encodings select AH/CH/DH/BH instead.
  let forceRex = bits == 8 and int(reg) in 4..7
  if rex.r or rex.b or rex.x or forceRex: dest.add(encodeRex(rex))
  dest.add(if bits == 8: 0x88'u8 else: 0x89)       # MOV r/m8,r8  /  MOV r/m(16|32),r
  dest.emitMem(int(reg), mem)

proc emitMovImmToMem*(dest: var Bytes; mem: MemoryOperand; imm: int32; bits = 64) =
  ## `mov r/m, imm` (C6 /0 for a byte, C7 /0 otherwise), SIZED to `bits` on the
  ## same rules as `emitAluImmMem`: REX.W only for a 64-bit operand (where the
  ## imm32 is sign-extended), 0x66 for 16-bit, imm8 for 8-bit. Storing a constant
  ## is otherwise two instructions and a scratch register — materialize into a
  ## register, then store it — which is what arkham emitted before the peephole
  ## that now folds the pair could rely on this form existing.
  emitSegPrefix(dest, mem)
  if bits == 16: dest.add(0x66)
  var rex = RexPrefix(w: bits == 64)
  if needsRex(mem.base): rex.b = true
  if mem.hasIndex and needsRex(mem.index): rex.x = true
  if rex.b or rex.x or rex.w:
    dest.add(encodeRex(rex))
  if bits == 8:
    dest.add(0xC6)
    dest.emitMem(0, mem)
    dest.add(byte(imm and 0xFF))
  else:
    dest.add(0xC7)
    dest.emitMem(0, mem)
    if bits == 16:
      dest.add(byte(imm and 0xFF)); dest.add(byte((imm shr 8) and 0xFF))
    else:
      dest.addt32(imm)

proc emitRegExt*(dest: var Bytes; d, s: Register; bits: int; signed: bool) =
  ## `d = extend(low `bits` of `s`)` into the full 64-bit `d` — the register-source
  ## twin of `emitLoadExt`, same opcodes with a register-direct ModR/M.
  ##
  ## The alternative arkham used before this existed is `shl #(64-bits); shr|sar
  ## #(64-bits)` on the destination: two instructions and 8 bytes where these are
  ## one and three or four.
  if bits >= 64:
    emitMov(dest, d, s); return
  if bits == 32 and not signed:
    # MOV r32, r/m32 zero-extends into the full 64-bit register (no REX.W). Note
    # this is the ONLY case that is not a 0F-escaped opcode.
    var rex = RexPrefix(w: false)
    if needsRex(s): rex.r = true
    if needsRex(d): rex.b = true
    if rex.r or rex.b: dest.add(encodeRex(rex))
    dest.add(0x89)                                # MOV r/m32, r32
    dest.add(encodeModRM(amDirect, int(s), int(d)))
    return
  var rex = RexPrefix(w: true)                    # extend into the 64-bit destination
  if needsRex(d): rex.r = true                    # `reg` field is the DESTINATION here
  if needsRex(s): rex.b = true                    # `r/m` field is the SOURCE
  dest.add(encodeRex(rex))
  # A byte source in SPL/BPL/SIL/DIL (regs 4..7) needs the REX prefix to select the
  # low byte rather than AH/CH/DH/BH — REX.W above already guarantees one is emitted.
  if bits == 32:                                  # MOVSXD r64, r/m32 (signed dword)
    dest.add(0x63)
  else:                                           # MOVSX/MOVZX r64, r/m(8|16)
    dest.add(0x0F)
    dest.add(byte(
      if bits == 8: (if signed: 0xBE else: 0xB6)
      else:         (if signed: 0xBF else: 0xB7)))
  dest.add(encodeModRM(amDirect, int(d), int(s)))

proc emitLoadExt*(dest: var Bytes; reg: Register; mem: MemoryOperand; bits: int; signed: bool) =
  ## Load `bits` from `mem` into the full 64-bit `reg`, sign- or zero-extended.
  if bits >= 64:
    emitMov(dest, reg, mem); return
  emitSegPrefix(dest, mem)
  if bits == 32 and not signed:
    # MOV r32, r/m32 zero-extends into the 64-bit register automatically (no REX.W).
    var rex = RexPrefix(w: false)
    if needsRex(reg): rex.r = true
    if needsRex(mem.base): rex.b = true
    if mem.hasIndex and needsRex(mem.index): rex.x = true
    if rex.r or rex.b or rex.x: dest.add(encodeRex(rex))
    dest.add(0x8B)
    dest.emitMem(int(reg), mem)
    return
  var rex = RexPrefix(w: true)                   # extend into the 64-bit destination
  if needsRex(reg): rex.r = true
  if needsRex(mem.base): rex.b = true
  if mem.hasIndex and needsRex(mem.index): rex.x = true
  dest.add(encodeRex(rex))
  if bits == 32:                                 # MOVSXD r64, r/m32 (signed dword)
    dest.add(0x63)
  else:                                          # MOVSX/MOVZX r64, r/m(8|16)
    dest.add(0x0F)
    dest.add(byte(
      if bits == 8: (if signed: 0xBE else: 0xB6)
      else:         (if signed: 0xBF else: 0xB7)))
  dest.emitMem(int(reg), mem)

proc emitMovImmToReg*(dest: var Bytes; reg: Register; imm: int64) =
  ## Emit MOV instruction: MOV reg, imm
  var rex = RexPrefix(w: true)

  if needsRex(reg): rex.b = true

  if rex.b or rex.w:
    dest.add(encodeRex(rex))

  # Use the special immediate-to-register MOV opcode
  let opcode = 0xB8 + (int(reg) and 0x07)
  dest.add(byte(opcode))

  # Add 64-bit immediate value
  dest.addt64(imm)

proc emitMovImmToReg32*(dest: var Bytes; reg: Register; imm: int32) =
  ## Emit MOV instruction: MOV reg, imm32 (sign-extended to 64-bit)
  var rex = RexPrefix(w: true)

  if needsRex(reg): rex.b = true

  if rex.b or rex.w:
    dest.add(encodeRex(rex))

  dest.add(0xC7)  # MOV r/m64, imm32 opcode
  dest.add(encodeModRM(amDirect, 0, int(reg)))  # /0 extension
  dest.addt32(imm)

# Arithmetic instructions
proc emitAdd*(dest: var Bytes; a, b: Register) =
  ## Emit ADD instruction: ADD a, b (a = a + b)
  ## Opcode 0x01: ADD r/m64, r64 - reg field is source, r/m field is destination
  var rex = RexPrefix(w: true)

  # For 0x01: r/m is dest (a), reg is source (b)
  if needsRex(b): rex.r = true  # source register extension
  if needsRex(a): rex.b = true  # destination register extension

  if rex.r or rex.b or rex.w:
    dest.add(encodeRex(rex))

  dest.add(0x01)  # ADD r/m64, r64 opcode
  dest.add(encodeModRM(amDirect, int(b), int(a)))  # reg=source(b), rm=dest(a)

proc emitAdd*(dest: var Bytes; reg: Register; mem: MemoryOperand) =
  ## Emit ADD instruction: ADD reg, mem
  emitSegPrefix(dest, mem)
  var rex = RexPrefix(w: true)
  if needsRex(reg): rex.r = true
  if needsRex(mem.base): rex.b = true
  if mem.hasIndex and needsRex(mem.index): rex.x = true

  if rex.r or rex.b or rex.x or rex.w:
    dest.add(encodeRex(rex))

  dest.add(0x03) # ADD r64, r/m64
  dest.emitMem(int(reg), mem)

proc emitSub*(dest: var Bytes; a, b: Register) =
  ## Emit SUB instruction: SUB a, b (a = a - b)
  ## Opcode 0x29: SUB r/m64, r64 - reg field is source, r/m field is destination
  var rex = RexPrefix(w: true)

  # For 0x29: r/m is dest (a), reg is source (b)
  if needsRex(b): rex.r = true  # source register extension
  if needsRex(a): rex.b = true  # destination register extension

  if rex.r or rex.b or rex.w:
    dest.add(encodeRex(rex))

  dest.add(0x29)  # SUB r/m64, r64 opcode
  dest.add(encodeModRM(amDirect, int(b), int(a)))  # reg=source(b), rm=dest(a)

proc emitSub*(dest: var Bytes; reg: Register; mem: MemoryOperand) =
  ## Emit SUB instruction: SUB reg, mem
  emitSegPrefix(dest, mem)
  var rex = RexPrefix(w: true)
  if needsRex(reg): rex.r = true
  if needsRex(mem.base): rex.b = true
  if mem.hasIndex and needsRex(mem.index): rex.x = true

  if rex.r or rex.b or rex.x or rex.w:
    dest.add(encodeRex(rex))

  dest.add(0x2B) # SUB r64, r/m64
  dest.emitMem(int(reg), mem)

proc emitImul*(dest: var Bytes; a, b: Register) =
  ## Emit IMUL instruction: IMUL a, b (a = a * b, signed multiply)
  ## Opcode 0x0F 0xAF: IMUL r64, r/m64 - reg field is destination, r/m field is source
  var rex = RexPrefix(w: true)

  # For IMUL r64, r/m64: reg is dest (a), r/m is source (b)
  if needsRex(a): rex.r = true  # destination register extension
  if needsRex(b): rex.b = true  # source register extension

  if rex.r or rex.b or rex.w:
    dest.add(encodeRex(rex))

  dest.add(0x0F)  # Two-byte opcode prefix
  dest.add(0xAF)  # IMUL r64, r/m64 opcode
  dest.add(encodeModRM(amDirect, int(a), int(b)))  # reg=dest(a), rm=source(b)

proc emitImul*(dest: var Bytes; reg: Register; mem: MemoryOperand) =
  ## Emit IMUL reg, mem (reg = reg * mem, signed): IMUL r64, r/m64 — same
  ## `0F AF /r` opcode as the register form, with the source folded from memory.
  emitSegPrefix(dest, mem)
  var rex = RexPrefix(w: true)
  if needsRex(reg): rex.r = true                 # dest (ModRM.reg)
  if needsRex(mem.base): rex.b = true
  if mem.hasIndex and needsRex(mem.index): rex.x = true

  if rex.r or rex.b or rex.x or rex.w:
    dest.add(encodeRex(rex))

  dest.add(0x0F)  # Two-byte opcode prefix
  dest.add(0xAF)  # IMUL r64, r/m64 opcode
  dest.emitMem(int(reg), mem)                     # reg=dest, r/m=memory source

proc emitImulImm*(dest: var Bytes; reg: Register; imm: int32) =
  ## Emit IMUL instruction: IMUL reg, reg, imm32 (opcode 0x69 /r id).
  ## ModRM.reg is the destination, ModRM.rm the source — both are `reg` here, so an
  ## extended register (r8–r15) needs BOTH REX.R (reg/dest field) and REX.B (rm/src
  ## field). Setting only REX.B drops the destination's high bit → e.g. r11 decodes
  ## as rbx, silently clobbering it.
  var rex = RexPrefix(w: true)

  if needsRex(reg):
    rex.r = true
    rex.b = true

  if rex.r or rex.b or rex.w:
    dest.add(encodeRex(rex))

  dest.add(0x69)  # IMUL r64, r/m64, imm32 opcode
  dest.add(encodeModRM(amDirect, int(reg), int(reg)))
  dest.addt32(imm)

proc emitImulImm3*(dest: var Bytes; dst, src: Register; imm: int32; bits: int) =
  ## Three-operand IMUL: dst = src * imm (0x69 /r id, 0x6B /r ib when the
  ## immediate fits a signed byte). `bits` 32 drops REX.W (result zero-extends).
  if bits == 16: dest.add(0x66)
  var rex = RexPrefix(w: bits >= 64)
  if needsRex(dst): rex.r = true
  if needsRex(src): rex.b = true
  if rex.r or rex.b or rex.w:
    dest.add(encodeRex(rex))
  if imm >= -128 and imm <= 127:
    dest.add(0x6B)
    dest.add(encodeModRM(amDirect, int(dst), int(src)))
    dest.add(byte(imm and 0xFF))
  else:
    dest.add(0x69)
    dest.add(encodeModRM(amDirect, int(dst), int(src)))
    if bits == 16:
      dest.add(byte(imm and 0xFF))
      dest.add(byte((imm shr 8) and 0xFF))
    else:
      dest.addt32(imm)

# Additional arithmetic operations
proc emitMul*(dest: var Bytes; reg: Register) =
  ## Emit MUL instruction: MUL reg (unsigned multiply)
  var rex = RexPrefix(w: true)

  if needsRex(reg): rex.b = true

  if rex.b or rex.w:
    dest.add(encodeRex(rex))

  dest.add(0xF7)  # MUL r/m64 opcode
  dest.add(encodeModRM(amDirect, 4, int(reg)))  # /4 extension

proc emitMul*(dest: var Bytes; mem: MemoryOperand) =
  ## Emit MUL instruction: MUL mem (unsigned multiply)
  emitSegPrefix(dest, mem)
  var rex = RexPrefix(w: true)
  if needsRex(mem.base): rex.b = true
  if mem.hasIndex and needsRex(mem.index): rex.x = true
  if rex.b or rex.x or rex.w: dest.add(encodeRex(rex))
  dest.add(0xF7)  # MUL r/m64 opcode
  dest.emitMem(4, mem)  # /4 extension

proc emitDiv*(dest: var Bytes; reg: Register) =
  ## Emit DIV instruction: DIV reg (unsigned divide)
  var rex = RexPrefix(w: true)

  if needsRex(reg): rex.b = true

  if rex.b or rex.w:
    dest.add(encodeRex(rex))

  dest.add(0xF7)  # DIV r/m64 opcode
  dest.add(encodeModRM(amDirect, 6, int(reg)))  # /6 extension

proc emitDiv*(dest: var Bytes; mem: MemoryOperand) =
  ## Emit DIV instruction: DIV mem (unsigned divide)
  emitSegPrefix(dest, mem)
  var rex = RexPrefix(w: true)
  if needsRex(mem.base): rex.b = true
  if mem.hasIndex and needsRex(mem.index): rex.x = true
  if rex.b or rex.x or rex.w: dest.add(encodeRex(rex))
  dest.add(0xF7)  # DIV r/m64 opcode
  dest.emitMem(6, mem)  # /6 extension

proc emitIdiv*(dest: var Bytes; reg: Register) =
  ## Emit IDIV instruction: IDIV reg (signed divide)
  var rex = RexPrefix(w: true)

  if needsRex(reg): rex.b = true

  if rex.b or rex.w:
    dest.add(encodeRex(rex))

  dest.add(0xF7)  # IDIV r/m64 opcode
  dest.add(encodeModRM(amDirect, 7, int(reg)))  # /7 extension

proc emitIdiv*(dest: var Bytes; mem: MemoryOperand) =
  ## Emit IDIV instruction: IDIV mem (signed divide)
  emitSegPrefix(dest, mem)
  var rex = RexPrefix(w: true)
  if needsRex(mem.base): rex.b = true
  if mem.hasIndex and needsRex(mem.index): rex.x = true
  if rex.b or rex.x or rex.w: dest.add(encodeRex(rex))
  dest.add(0xF7)  # IDIV r/m64 opcode
  dest.emitMem(7, mem)  # /7 extension

proc emitCqo*(dest: var Bytes) =
  ## Emit CQO: sign-extend RAX into RDX:RAX (the 64-bit dividend for IDIV).
  dest.add(0x48)  # REX.W
  dest.add(0x99)  # CQO

proc emitInc*(dest: var Bytes; reg: Register) =
  ## Emit INC instruction: INC reg (increment)
  var rex = RexPrefix(w: true)

  if needsRex(reg): rex.b = true

  if rex.b or rex.w:
    dest.add(encodeRex(rex))

  dest.add(0xFF)  # INC r/m64 opcode
  dest.add(encodeModRM(amDirect, 0, int(reg)))  # /0 extension

proc emitDec*(dest: var Bytes; reg: Register) =
  ## Emit DEC instruction: DEC reg (decrement)
  var rex = RexPrefix(w: true)

  if needsRex(reg): rex.b = true

  if rex.b or rex.w:
    dest.add(encodeRex(rex))

  dest.add(0xFF)  # DEC r/m64 opcode
  dest.add(encodeModRM(amDirect, 1, int(reg)))  # /1 extension

proc emitNeg*(dest: var Bytes; reg: Register) =
  ## Emit NEG instruction: NEG reg (negate)
  var rex = RexPrefix(w: true)

  if needsRex(reg): rex.b = true

  if rex.b or rex.w:
    dest.add(encodeRex(rex))

  dest.add(0xF7)  # NEG r/m64 opcode
  dest.add(encodeModRM(amDirect, 3, int(reg)))  # /3 extension

proc emitCmp*(dest: var Bytes; a, b: Register) =
  ## Emit CMP instruction: CMP a, b (compare a with b, i.e., compute a - b and set flags)
  ## Opcode 0x39: CMP r/m64, r64 - reg field is source, r/m field is destination
  var rex = RexPrefix(w: true)

  # For 0x39: r/m is first operand (a), reg is second operand (b)
  if needsRex(b): rex.r = true  # second operand register extension
  if needsRex(a): rex.b = true  # first operand register extension

  if rex.r or rex.b or rex.w:
    dest.add(encodeRex(rex))

  dest.add(0x39)  # CMP r/m64, r64 opcode
  dest.add(encodeModRM(amDirect, int(b), int(a)))  # reg=b, rm=a

proc emitCmp*(dest: var Bytes; reg: Register; mem: MemoryOperand) =
  ## Emit CMP instruction: CMP reg, mem
  emitSegPrefix(dest, mem)
  var rex = RexPrefix(w: true)
  if needsRex(reg): rex.r = true
  if needsRex(mem.base): rex.b = true
  if mem.hasIndex and needsRex(mem.index): rex.x = true

  if rex.r or rex.b or rex.x or rex.w:
    dest.add(encodeRex(rex))

  dest.add(0x3B) # CMP r64, r/m64
  dest.emitMem(int(reg), mem)

proc emitCmp*(dest: var Bytes; mem: MemoryOperand; reg: Register) =
  ## Emit CMP instruction: CMP mem, reg
  emitSegPrefix(dest, mem)
  var rex = RexPrefix(w: true)
  if needsRex(reg): rex.r = true
  if needsRex(mem.base): rex.b = true
  if mem.hasIndex and needsRex(mem.index): rex.x = true

  if rex.r or rex.b or rex.x or rex.w:
    dest.add(encodeRex(rex))

  dest.add(0x39) # CMP r/m64, r64
  dest.emitMem(int(reg), mem)

proc emitCmpSized*(dest: var Bytes; mem: MemoryOperand; reg: Register; bits: int) =
  ## CMP mem, reg sized to the MEMORY operand's width (`bits` ∈ {8,16,32,64}).
  ## A 64-bit `cmp` against a byte/word/dword memory operand over-reads the adjacent
  ## bytes — e.g. comparing one `char` of a `ptr UncheckedArray[char]` would read 8
  ## bytes and always mismatch. Mirrors `emitMovToMemSized` (the store counterpart).
  if bits >= 64: emitCmp(dest, mem, reg); return
  emitSegPrefix(dest, mem)
  if bits == 16: dest.add(0x66)                 # operand-size override → 16-bit
  var rex = RexPrefix(w: false)
  if needsRex(reg): rex.r = true
  if needsRex(mem.base): rex.b = true
  if mem.hasIndex and needsRex(mem.index): rex.x = true
  let forceRex = bits == 8 and int(reg) in 4..7  # SPL/BPL/SIL/DIL need REX (else AH/CH/DH/BH)
  if rex.r or rex.b or rex.x or forceRex: dest.add(encodeRex(rex))
  dest.add(if bits == 8: 0x38'u8 else: 0x39)       # CMP r/m8,r8 / CMP r/m(16|32),r
  dest.emitMem(int(reg), mem)

proc emitCmpSized*(dest: var Bytes; reg: Register; mem: MemoryOperand; bits: int) =
  ## CMP reg, mem sized to the MEMORY operand's width (RM form; see the MR overload).
  if bits >= 64: emitCmp(dest, reg, mem); return
  emitSegPrefix(dest, mem)
  if bits == 16: dest.add(0x66)
  var rex = RexPrefix(w: false)
  if needsRex(reg): rex.r = true
  if needsRex(mem.base): rex.b = true
  if mem.hasIndex and needsRex(mem.index): rex.x = true
  let forceRex = bits == 8 and int(reg) in 4..7
  if rex.r or rex.b or rex.x or forceRex: dest.add(encodeRex(rex))
  dest.add(if bits == 8: 0x3A'u8 else: 0x3B)       # CMP r8,r/m8 / CMP r,r/m(16|32)
  dest.emitMem(int(reg), mem)

# ---- sub-width (8/16/32-bit) register ALU --------------------------------
# One generic emitter per operand shape instead of a proc per instruction: the
# whole classic ALU family shares its encoding scheme (MR opcode pair for
# reg-reg, 0x80/0x81 /digit for reg-imm), differing only in the opcode bytes /
# digit the caller passes. 32-bit ops zero-extend the destination, 8/16-bit
# ops preserve its upper bits, flags are computed at the operation width —
# i.e. exactly the hardware's sub-width semantics, which is the point.

proc force8Rex(a: Register): bool {.inline.} =
  ## SPL/BPL/SIL/DIL need a REX prefix in 8-bit operand position (a REX-less
  ## encoding would address AH/CH/DH/BH instead).
  int(a) in 4..7

proc emitAluSizedRR*(dest: var Bytes; a, b: Register; opcMR8, opcMR: byte;
                     bits: int) =
  ## Sized reg-reg ALU in MR form: r/m = `a` (destination), reg = `b` (source).
  ## `bits` ∈ {8,16,32}; 64-bit callers use the classic unsized emitters.
  if bits == 16: dest.add(0x66)
  var rex = RexPrefix(w: false)
  if needsRex(b): rex.r = true
  if needsRex(a): rex.b = true
  if rex.r or rex.b or (bits == 8 and (force8Rex(a) or force8Rex(b))):
    dest.add(encodeRex(rex))
  dest.add(if bits == 8: opcMR8 else: opcMR)
  dest.add(encodeModRM(amDirect, int(b), int(a)))

proc emitAluImmSizedR*(dest: var Bytes; reg: Register; imm: int32; digit: int;
                       bits: int) =
  ## Sized reg-imm ALU: 0x80 (8-bit) / 0x81 (16/32-bit) /digit, with the
  ## sign-extended-imm8 shortcut 0x83 where the value allows it. The caller
  ## has range-checked `imm` against `bits`; only its low `bits` are encoded.
  if bits == 16: dest.add(0x66)
  var rex = RexPrefix(w: false)
  if needsRex(reg): rex.b = true
  if rex.b or (bits == 8 and force8Rex(reg)):
    dest.add(encodeRex(rex))
  if bits == 8:
    dest.add(0x80)
    dest.add(encodeModRM(amDirect, digit, int(reg)))
    dest.add(byte(imm and 0xFF))
  elif imm >= -128 and imm <= 127:
    dest.add(0x83)
    dest.add(encodeModRM(amDirect, digit, int(reg)))
    dest.add(byte(imm and 0xFF))
  else:
    dest.add(0x81)
    dest.add(encodeModRM(amDirect, digit, int(reg)))
    if bits == 16:
      dest.add(byte(imm and 0xFF))
      dest.add(byte((imm shr 8) and 0xFF))
    else:
      dest.addt32(imm)

proc emitBtxRR*(dest: var Bytes; a, b: Register; opc: byte; bits: int) =
  ## Bit-test family with a REGISTER bit index: 0F A3 (bt) / AB (bts) /
  ## B3 (btr) / BB (btc), r/m = `a` (the value), reg = `b` (the bit index,
  ## taken modulo the operand width).
  if bits == 16: dest.add(0x66)
  var rex = RexPrefix(w: bits >= 64)
  if needsRex(b): rex.r = true
  if needsRex(a): rex.b = true
  if rex.r or rex.b or rex.w:
    dest.add(encodeRex(rex))
  dest.add(0x0F)
  dest.add(opc)
  dest.add(encodeModRM(amDirect, int(b), int(a)))

proc emitAluSizedMR*(dest: var Bytes; mem: MemoryOperand; reg: Register;
                     opc8, opc: byte; bits: int) =
  ## Sized ALU with a MEMORY destination and register source (MR form).
  ## `bits` sizes the access — the sub-width twin of the already-sized
  ## `emitAddImm(mem, imm, bits)` family; 64 works too (REX.W).
  emitSegPrefix(dest, mem)
  if bits == 16: dest.add(0x66)
  var rex = RexPrefix(w: bits >= 64)
  if needsRex(reg): rex.r = true
  if needsRex(mem.base): rex.b = true
  if mem.hasIndex and needsRex(mem.index): rex.x = true
  if rex.r or rex.b or rex.x or rex.w or (bits == 8 and force8Rex(reg)):
    dest.add(encodeRex(rex))
  dest.add(if bits == 8: opc8 else: opc)
  dest.emitMem(int(reg), mem)

proc emitAluSizedRM*(dest: var Bytes; reg: Register; mem: MemoryOperand;
                     opc8, opc: byte; bits: int) =
  ## Sized ALU with a register destination and MEMORY source (RM form).
  emitSegPrefix(dest, mem)
  if bits == 16: dest.add(0x66)
  var rex = RexPrefix(w: bits >= 64)
  if needsRex(reg): rex.r = true
  if needsRex(mem.base): rex.b = true
  if mem.hasIndex and needsRex(mem.index): rex.x = true
  if rex.r or rex.b or rex.x or rex.w or (bits == 8 and force8Rex(reg)):
    dest.add(encodeRex(rex))
  dest.add(if bits == 8: opc8 else: opc)
  dest.emitMem(int(reg), mem)

proc emitTestSizedRR*(dest: var Bytes; a, b: Register; bits: int) =
  ## TEST has its own opcodes (0x84/0x85) but the same MR shape.
  emitAluSizedRR(dest, a, b, 0x84, 0x85, bits)

proc emitTestImmSizedM*(dest: var Bytes; mem: MemoryOperand; imm: int32; bits: int) =
  ## TEST mN, immN — 0xF6/0xF7 /0 with a memory operand.
  emitSegPrefix(dest, mem)
  if bits == 16: dest.add(0x66)
  var rex = RexPrefix(w: bits >= 64)
  if needsRex(mem.base): rex.b = true
  if mem.hasIndex and needsRex(mem.index): rex.x = true
  if rex.b or rex.x or rex.w: dest.add(encodeRex(rex))
  dest.add(if bits == 8: 0xF6'u8 else: 0xF7)
  dest.emitMem(0, mem)
  if bits == 8:
    dest.add(byte(imm and 0xFF))
  elif bits == 16:
    dest.add(byte(imm and 0xFF))
    dest.add(byte((imm shr 8) and 0xFF))
  else:
    dest.addt32(imm)

proc emitTestImmSizedR*(dest: var Bytes; reg: Register; imm: int32; bits: int) =
  ## TEST r/mN, immN — 0xF6/0xF7 /0; no imm8 shortcut exists for TEST.
  if bits == 16: dest.add(0x66)
  var rex = RexPrefix(w: false)
  if needsRex(reg): rex.b = true
  if rex.b or (bits == 8 and force8Rex(reg)):
    dest.add(encodeRex(rex))
  dest.add(if bits == 8: 0xF6'u8 else: 0xF7)
  dest.add(encodeModRM(amDirect, 0, int(reg)))
  if bits == 8:
    dest.add(byte(imm and 0xFF))
  elif bits == 16:
    dest.add(byte(imm and 0xFF))
    dest.add(byte((imm shr 8) and 0xFF))
  else:
    dest.addt32(imm)

proc emitShiftImmSizedR*(dest: var Bytes; reg: Register; count: int;
                         digit: int; bits: int) =
  ## Sized shift/rotate by immediate: 0xC0/0xC1 /digit (shl /4, shr /5, sar /7).
  ## The hardware masks the count to the operand width (mod 32 for 8/16/32).
  if bits == 16: dest.add(0x66)
  var rex = RexPrefix(w: false)
  if needsRex(reg): rex.b = true
  if rex.b or (bits == 8 and force8Rex(reg)):
    dest.add(encodeRex(rex))
  dest.add(if bits == 8: 0xC0'u8 else: 0xC1)
  dest.add(encodeModRM(amDirect, digit, int(reg)))
  dest.add(byte(count and 0xFF))

proc emitShiftClSizedR*(dest: var Bytes; reg: Register; digit: int; bits: int) =
  ## Sized shift/rotate by CL: 0xD2/0xD3 /digit.
  if bits == 16: dest.add(0x66)
  var rex = RexPrefix(w: false)
  if needsRex(reg): rex.b = true
  if rex.b or (bits == 8 and force8Rex(reg)):
    dest.add(encodeRex(rex))
  dest.add(if bits == 8: 0xD2'u8 else: 0xD3)
  dest.add(encodeModRM(amDirect, digit, int(reg)))

proc emitUnarySizedR*(dest: var Bytes; reg: Register; digit: int; bits: int) =
  ## Sized single-operand group 3: 0xF6/0xF7 /digit (NOT /2, NEG /3).
  if bits == 16: dest.add(0x66)
  var rex = RexPrefix(w: false)
  if needsRex(reg): rex.b = true
  if rex.b or (bits == 8 and force8Rex(reg)):
    dest.add(encodeRex(rex))
  dest.add(if bits == 8: 0xF6'u8 else: 0xF7)
  dest.add(encodeModRM(amDirect, digit, int(reg)))

proc emitUnarySizedM*(dest: var Bytes; mem: MemoryOperand; opc8, opc: byte;
                       digit: int; bits: int) =
  ## Sized single-operand op on MEMORY: 0xFE/0xFF (INC /0, DEC /1) or
  ## 0xF6/0xF7 (NOT /2, NEG /3); `bits` sizes the access like `emitAluSizedMR`.
  emitSegPrefix(dest, mem)
  if bits == 16: dest.add(0x66)
  var rex = RexPrefix(w: bits >= 64)
  if needsRex(mem.base): rex.b = true
  if mem.hasIndex and needsRex(mem.index): rex.x = true
  if rex.b or rex.x or rex.w: dest.add(encodeRex(rex))
  dest.add(if bits == 8: opc8 else: opc)
  dest.emitMem(digit, mem)

proc emitTest*(dest: var Bytes; a, b: Register) =
  ## Emit TEST instruction: TEST a, b (compute a AND b, set flags)
  ## Opcode 0x85: TEST r/m64, r64 - reg field is source, r/m field is destination
  ## Note: TEST is commutative, but we follow Intel convention
  var rex = RexPrefix(w: true)

  # For 0x85: r/m is first operand (a), reg is second operand (b)
  if needsRex(b): rex.r = true
  if needsRex(a): rex.b = true

  if rex.r or rex.b or rex.w:
    dest.add(encodeRex(rex))

  dest.add(0x85)  # TEST r/m64, r64 opcode
  dest.add(encodeModRM(amDirect, int(b), int(a)))  # reg=b, rm=a

# Arithmetic with immediate values
proc emitAluImmReg(dest: var Bytes; ext: int; reg: Register; imm: int32) =
  ## Group-1 `<alu> r/m64, imm`. `ext` is the ModRM.reg opcode-extension digit
  ## (ADD=0, OR=1, AND=4, SUB=5, XOR=6, CMP=7). An immediate that fits a
  ## sign-extended byte takes the short 0x83+imm8 form (4 bytes instead of 7 —
  ## `add reg, 1` is the most emitted ALU op there is); anything wider takes
  ## 0x81+imm32. NOT used for back-patched immediates (`(ssize)`), which need
  ## the fixed imm32 field — see `emitAddImm32`/`emitSubImm32`.
  var rex = RexPrefix(w: true)

  if needsRex(reg): rex.b = true

  if rex.b or rex.w:
    dest.add(encodeRex(rex))

  if imm >= -128 and imm <= 127:
    dest.add(0x83)  # group-1 r/m64, imm8 (sign-extended)
    dest.add(encodeModRM(amDirect, ext, int(reg)))
    dest.add(byte(imm and 0xFF))
  else:
    dest.add(0x81)  # group-1 r/m64, imm32
    dest.add(encodeModRM(amDirect, ext, int(reg)))
    dest.addt32(imm)

proc emitAddImm*(dest: var Bytes; reg: Register; imm: int32) =
  ## ADD reg, imm (imm8 short form when it fits)
  emitAluImmReg(dest, 0, reg, imm)

proc emitAddImm32*(dest: var Bytes; reg: Register; imm: int32) =
  ## ADD reg, imm32 — ALWAYS the 0x81 form with a full 4-byte immediate field,
  ## for `(ssize)` placeholders that are back-patched after frame layout.
  var rex = RexPrefix(w: true)
  if needsRex(reg): rex.b = true
  if rex.b or rex.w:
    dest.add(encodeRex(rex))
  dest.add(0x81)  # ADD r/m64, imm32 opcode
  dest.add(encodeModRM(amDirect, 0, int(reg)))  # /0 extension
  dest.addt32(imm)

proc emitSubImm*(dest: var Bytes; reg: Register; imm: int32) =
  ## SUB reg, imm (imm8 short form when it fits)
  emitAluImmReg(dest, 5, reg, imm)

proc emitSubImm32*(dest: var Bytes; reg: Register; imm: int32) =
  ## SUB reg, imm32 — ALWAYS the 0x81 form; see `emitAddImm32`.
  var rex = RexPrefix(w: true)
  if needsRex(reg): rex.b = true
  if rex.b or rex.w:
    dest.add(encodeRex(rex))
  dest.add(0x81)  # SUB r/m64, imm32 opcode
  dest.add(encodeModRM(amDirect, 5, int(reg)))  # /5 extension
  dest.addt32(imm)

proc emitAndImm*(dest: var Bytes; reg: Register; imm: int32) =
  ## AND reg, imm (imm8 short form when it fits)
  emitAluImmReg(dest, 4, reg, imm)

proc emitOrImm*(dest: var Bytes; reg: Register; imm: int32) =
  ## OR reg, imm (imm8 short form when it fits)
  emitAluImmReg(dest, 1, reg, imm)

proc emitXorImm*(dest: var Bytes; reg: Register; imm: int32) =
  ## XOR reg, imm (imm8 short form when it fits)
  emitAluImmReg(dest, 6, reg, imm)

proc emitCmpImm*(dest: var Bytes; reg: Register; imm: int32) =
  ## CMP reg, imm (imm8 short form when it fits)
  emitAluImmReg(dest, 7, reg, imm)

proc emitAluImmMem(dest: var Bytes; ext: int; mem: MemoryOperand; imm: int32; bits = 64) =
  ## `<alu> r/m, imm` with a MEMORY destination, SIZED to `bits` (8/16/32/64). `ext`
  ## is the ModRM.reg opcode-extension digit (ADD=0, OR=1, AND=4, SUB=5, XOR=6, CMP=7).
  ## Only a 64-bit operand gets REX.W; a 32-bit op omits it (else the read/write spans 8
  ## bytes — the sub-word-field over-read that made `cmp [u32field], 0` read the adjacent
  ## field); 16-bit takes the 0x66 prefix; 8-bit uses opcode 0x80 + imm8. Lets an ALU op
  ## run in place on a stack slot / a sized field (`add [rsp+n], imm`, `cmp [u32], 0`).
  emitSegPrefix(dest, mem)
  if bits == 16: dest.add(0x66)                  # operand-size override → 16-bit
  var rex = RexPrefix(w: bits == 64)             # REX.W ONLY for a 64-bit operand
  if needsRex(mem.base): rex.b = true            # ext (0..7) needs no REX.R
  if mem.hasIndex and needsRex(mem.index): rex.x = true
  if rex.b or rex.x or rex.w:
    dest.add(encodeRex(rex))
  if bits == 8:
    dest.add(0x80)                               # group-1 r/m8, imm8
    dest.emitMem(ext, mem)
    dest.add(byte(imm and 0xFF))
  elif imm >= -128 and imm <= 127:
    dest.add(0x83)                               # group-1 r/m{16,32,64}, imm8 (sign-extended)
    dest.emitMem(ext, mem)
    dest.add(byte(imm and 0xFF))
  else:
    dest.add(0x81)                               # group-1 r/m{16,32,64}, imm{16,32}
    dest.emitMem(ext, mem)                       # reg field = opcode extension
    if bits == 16:
      dest.add(byte(imm and 0xFF)); dest.add(byte((imm shr 8) and 0xFF))
    else:
      dest.addt32(imm)

proc emitCmpImm*(dest: var Bytes; mem: MemoryOperand; imm: int32; bits = 64) = emitAluImmMem(dest, 7, mem, imm, bits)
proc emitAddImm*(dest: var Bytes; mem: MemoryOperand; imm: int32; bits = 64) = emitAluImmMem(dest, 0, mem, imm, bits)
proc emitSubImm*(dest: var Bytes; mem: MemoryOperand; imm: int32; bits = 64) = emitAluImmMem(dest, 5, mem, imm, bits)
proc emitAndImm*(dest: var Bytes; mem: MemoryOperand; imm: int32; bits = 64) = emitAluImmMem(dest, 4, mem, imm, bits)
proc emitOrImm*(dest: var Bytes; mem: MemoryOperand; imm: int32; bits = 64)  = emitAluImmMem(dest, 1, mem, imm, bits)
proc emitXorImm*(dest: var Bytes; mem: MemoryOperand; imm: int32; bits = 64) = emitAluImmMem(dest, 6, mem, imm, bits)

# Add/subtract with carry: the steps after the first `add`/`sub` of a
# multi-word sum or difference. Same encodings as `add`/`sub` with the carry
# opcodes (ADC r/m64,r64 = 0x11, r64,r/m64 = 0x13, group-1 /2; SBB = 0x19,
# 0x1B, /3), 64-bit only: a multi-word number is made of machine words.
proc emitCarryRR(dest: var Bytes; opRM: byte; a, b: Register) =
  var rex = RexPrefix(w: true)
  if needsRex(b): rex.r = true
  if needsRex(a): rex.b = true
  dest.add(encodeRex(rex))
  dest.add(opRM)
  dest.add(encodeModRM(amDirect, int(b), int(a)))

proc emitCarryMem(dest: var Bytes; op: byte; reg: Register; mem: MemoryOperand) =
  emitSegPrefix(dest, mem)
  var rex = RexPrefix(w: true)
  if needsRex(reg): rex.r = true
  if needsRex(mem.base): rex.b = true
  if mem.hasIndex and needsRex(mem.index): rex.x = true
  dest.add(encodeRex(rex))
  dest.add(op)
  dest.emitMem(int(reg), mem)

proc emitAdc*(dest: var Bytes; a, b: Register) = emitCarryRR(dest, 0x11, a, b)
  ## ADC a, b: a = a + b + CF
proc emitAdc*(dest: var Bytes; reg: Register; mem: MemoryOperand) = emitCarryMem(dest, 0x13, reg, mem)
proc emitAdc*(dest: var Bytes; mem: MemoryOperand; reg: Register) = emitCarryMem(dest, 0x11, reg, mem)
proc emitAdcImm*(dest: var Bytes; reg: Register; imm: int32) = emitAluImmReg(dest, 2, reg, imm)
proc emitAdcImm*(dest: var Bytes; mem: MemoryOperand; imm: int32) = emitAluImmMem(dest, 2, mem, imm, 64)

proc emitSbb*(dest: var Bytes; a, b: Register) = emitCarryRR(dest, 0x19, a, b)
  ## SBB a, b: a = a - b - CF
proc emitSbb*(dest: var Bytes; reg: Register; mem: MemoryOperand) = emitCarryMem(dest, 0x1B, reg, mem)
proc emitSbb*(dest: var Bytes; mem: MemoryOperand; reg: Register) = emitCarryMem(dest, 0x19, reg, mem)
proc emitSbbImm*(dest: var Bytes; reg: Register; imm: int32) = emitAluImmReg(dest, 3, reg, imm)
proc emitSbbImm*(dest: var Bytes; mem: MemoryOperand; imm: int32) = emitAluImmMem(dest, 3, mem, imm, 64)

# Shift operations
proc emitShl*(dest: var Bytes; reg: Register; count: int) =
  ## Emit SHL instruction: SHL reg, count (shift left)
  var rex = RexPrefix(w: true)

  if needsRex(reg): rex.b = true

  if rex.b or rex.w:
    dest.add(encodeRex(rex))

  if count == 1:
    dest.add(0xD1)  # SHL r/m64, 1 opcode
    dest.add(encodeModRM(amDirect, 4, int(reg)))  # /4 extension
  else:
    dest.add(0xC1)  # SHL r/m64, imm8 opcode
    dest.add(encodeModRM(amDirect, 4, int(reg)))  # /4 extension
    dest.add(byte(count))

proc emitShr*(dest: var Bytes; reg: Register; count: int) =
  ## Emit SHR instruction: SHR reg, count (shift right)
  var rex = RexPrefix(w: true)

  if needsRex(reg): rex.b = true

  if rex.b or rex.w:
    dest.add(encodeRex(rex))

  if count == 1:
    dest.add(0xD1)  # SHR r/m64, 1 opcode
    dest.add(encodeModRM(amDirect, 5, int(reg)))  # /5 extension
  else:
    dest.add(0xC1)  # SHR r/m64, imm8 opcode
    dest.add(encodeModRM(amDirect, 5, int(reg)))  # /5 extension
    dest.add(byte(count))

proc emitSal(dest: var Bytes; reg: Register; count: int) =
  ## Emit SAL instruction: SAL reg, count (shift arithmetic left)
  var rex = RexPrefix(w: true)

  if needsRex(reg): rex.b = true

  if rex.b or rex.w:
    dest.add(encodeRex(rex))

  if count == 1:
    dest.add(0xD1)  # SAL r/m64, 1 opcode
    dest.add(encodeModRM(amDirect, 6, int(reg)))  # /6 extension
  else:
    dest.add(0xC1)  # SAL r/m64, imm8 opcode
    dest.add(encodeModRM(amDirect, 6, int(reg)))  # /6 extension
    dest.add(byte(count))

proc emitSar*(dest: var Bytes; reg: Register; count: int) =
  ## Emit SAR instruction: SAR reg, count (shift arithmetic right)
  var rex = RexPrefix(w: true)

  if needsRex(reg): rex.b = true

  if rex.b or rex.w:
    dest.add(encodeRex(rex))

  if count == 1:
    dest.add(0xD1)  # SAR r/m64, 1 opcode
    dest.add(encodeModRM(amDirect, 7, int(reg)))  # /7 extension
  else:
    dest.add(0xC1)  # SAR r/m64, imm8 opcode
    dest.add(encodeModRM(amDirect, 7, int(reg)))  # /7 extension
    dest.add(byte(count))

proc emitShiftCl*(dest: var Bytes; reg: Register; ext: int) =
  ## Shift `reg` by the count in CL: `D3 /ext` (REX.W for 64-bit). `ext` selects the
  ## operation (4=shl/sal, 5=shr, 7=sar). The count lives in CL by ISA mandate.
  var rex = RexPrefix(w: true)
  if needsRex(reg): rex.b = true
  if rex.b or rex.w: dest.add(encodeRex(rex))
  dest.add(0xD3)
  dest.add(encodeModRM(amDirect, ext, int(reg)))

proc emitShlCl*(dest: var Bytes; reg: Register) = emitShiftCl(dest, reg, 4)
proc emitShrCl*(dest: var Bytes; reg: Register) = emitShiftCl(dest, reg, 5)
proc emitSarCl*(dest: var Bytes; reg: Register) = emitShiftCl(dest, reg, 7)

# Rotate operations
proc emitRotSized*(dest: var Bytes; reg: Register; count: int; digit, bits: int) =
  ## A rotate by an immediate at `bits` (8/16/32): `digit` is the group-2
  ## extension (ROL /0, ROR /1). A 32-bit rotate wraps at bit 31 and zero-extends
  ## the register; 8/16-bit ones leave the upper bits alone. Not the 64-bit form
  ## with a narrower type — that rotates the upper half into the value.
  if bits == 16: dest.add(0x66)
  var rex = RexPrefix(w: false)
  if needsRex(reg): rex.b = true
  # an 8-bit access to rsp..rdi needs a REX prefix to mean spl..dil, not ah..bh
  if rex.b or (bits == 8 and int(reg) in 4..7):
    dest.add(encodeRex(rex))
  let one = count == 1
  dest.add(if bits == 8: (if one: 0xD0'u8 else: 0xC0'u8) else: (if one: 0xD1'u8 else: 0xC1'u8))
  dest.add(encodeModRM(amDirect, digit, int(reg)))
  if not one: dest.add(byte(count))

proc emitRol*(dest: var Bytes; reg: Register; count: int) =
  ## Emit ROL instruction: ROL reg, count (rotate left)
  var rex = RexPrefix(w: true)

  if needsRex(reg): rex.b = true

  if rex.b or rex.w:
    dest.add(encodeRex(rex))

  if count == 1:
    dest.add(0xD1)  # ROL r/m64, 1 opcode
    dest.add(encodeModRM(amDirect, 0, int(reg)))  # /0 extension
  else:
    dest.add(0xC1)  # ROL r/m64, imm8 opcode
    dest.add(encodeModRM(amDirect, 0, int(reg)))  # /0 extension
    dest.add(byte(count))

proc emitRor*(dest: var Bytes; reg: Register; count: int) =
  ## Emit ROR instruction: ROR reg, count (rotate right)
  var rex = RexPrefix(w: true)

  if needsRex(reg): rex.b = true

  if rex.b or rex.w:
    dest.add(encodeRex(rex))

  if count == 1:
    dest.add(0xD1)  # ROR r/m64, 1 opcode
    dest.add(encodeModRM(amDirect, 1, int(reg)))  # /1 extension
  else:
    dest.add(0xC1)  # ROR r/m64, imm8 opcode
    dest.add(encodeModRM(amDirect, 1, int(reg)))  # /1 extension
    dest.add(byte(count))

proc emitRcl*(dest: var Bytes; reg: Register; count: int) =
  ## Emit RCL instruction: RCL reg, count (rotate left through carry)
  var rex = RexPrefix(w: true)

  if needsRex(reg): rex.b = true

  if rex.b or rex.w:
    dest.add(encodeRex(rex))

  if count == 1:
    dest.add(0xD1)  # RCL r/m64, 1 opcode
    dest.add(encodeModRM(amDirect, 2, int(reg)))  # /2 extension
  else:
    dest.add(0xC1)  # RCL r/m64, imm8 opcode
    dest.add(encodeModRM(amDirect, 2, int(reg)))  # /2 extension
    dest.add(byte(count))

proc emitRcr*(dest: var Bytes; reg: Register; count: int) =
  ## Emit RCR instruction: RCR reg, count (rotate right through carry)
  var rex = RexPrefix(w: true)

  if needsRex(reg): rex.b = true

  if rex.b or rex.w:
    dest.add(encodeRex(rex))

  if count == 1:
    dest.add(0xD1)  # RCR r/m64, 1 opcode
    dest.add(encodeModRM(amDirect, 3, int(reg)))  # /3 extension
  else:
    dest.add(0xC1)  # RCR r/m64, imm8 opcode
    dest.add(encodeModRM(amDirect, 3, int(reg)))  # /3 extension
    dest.add(byte(count))

# Bit manipulation operations
proc emitNot*(dest: var Bytes; reg: Register) =
  ## Emit NOT instruction: NOT reg (bitwise not)
  var rex = RexPrefix(w: true)

  if needsRex(reg): rex.b = true

  if rex.b or rex.w:
    dest.add(encodeRex(rex))

  dest.add(0xF7)  # NOT r/m64 opcode
  dest.add(encodeModRM(amDirect, 2, int(reg)))  # /2 extension

proc emitBsf*(dest: var Bytes; destReg, srcReg: Register) =
  ## Emit BSF instruction: BSF destReg, srcReg (bit scan forward)
  var rex = RexPrefix(w: true)

  if needsRex(destReg): rex.r = true
  if needsRex(srcReg): rex.b = true

  if rex.r or rex.b or rex.w:
    dest.add(encodeRex(rex))

  dest.add(0x0F)  # Two-byte opcode prefix
  dest.add(0xBC)  # BSF r64, r/m64 opcode
  dest.add(encodeModRM(amDirect, int(destReg), int(srcReg)))

proc emitBsr*(dest: var Bytes; destReg, srcReg: Register) =
  ## Emit BSR instruction: BSR destReg, srcReg (bit scan reverse)
  var rex = RexPrefix(w: true)

  if needsRex(destReg): rex.r = true
  if needsRex(srcReg): rex.b = true

  if rex.r or rex.b or rex.w:
    dest.add(encodeRex(rex))

  dest.add(0x0F)  # Two-byte opcode prefix
  dest.add(0xBD)  # BSR r64, r/m64 opcode
  dest.add(encodeModRM(amDirect, int(destReg), int(srcReg)))

proc emitPopcnt*(dest: var Bytes; destReg, srcReg: Register; bits: int) =
  ## Emit POPCNT destReg, srcReg (`F3 0F B8 /r`). SSE4.2 / ABM; `bits` is 32 or 64
  ## and selects REX.W. Unlike BSF/BSR the zero case is defined (result 0).
  dest.add(0xF3)                       # mandatory prefix (this is what makes it POPCNT)
  var rex = RexPrefix(w: bits == 64)
  if needsRex(destReg): rex.r = true
  if needsRex(srcReg): rex.b = true
  if rex.w or rex.r or rex.b:
    dest.add(encodeRex(rex))
  dest.add(0x0F)
  dest.add(0xB8)
  dest.add(encodeModRM(amDirect, int(destReg), int(srcReg)))

proc emitBswap*(dest: var Bytes; reg: Register; bits: int) =
  ## Emit BSWAP reg (reverse byte order), encoded `0F C8+rd` with the register in the
  ## low opcode bits. `bits` is 32 or 64 (REX.W selects 64). A 16-bit byte-swap is NOT
  ## a BSWAP (x86 BSWAP r16 is officially undefined); the caller lowers `bswap16` to a
  ## `bswap32` followed by a 16-bit shift instead.
  var rex = RexPrefix(w: bits == 64)
  if needsRex(reg): rex.b = true
  if rex.w or rex.b:
    dest.add(encodeRex(rex))
  dest.add(0x0F)                       # two-byte opcode prefix
  dest.add(byte(0xC8 + (int(reg) and 0x07)))   # BSWAP r32/r64

proc emitBt*(dest: var Bytes; reg: Register; bit: int) =
  ## Emit BT instruction: BT reg, bit (bit test)
  var rex = RexPrefix(w: true)

  if needsRex(reg): rex.b = true

  if rex.b or rex.w:
    dest.add(encodeRex(rex))

  dest.add(0x0F)  # Two-byte opcode prefix
  dest.add(0xBA)  # BT r/m64, imm8 opcode
  dest.add(encodeModRM(amDirect, 4, int(reg)))  # /4 extension
  dest.add(byte(bit))

proc emitBtc*(dest: var Bytes; reg: Register; bit: int) =
  ## Emit BTC instruction: BTC reg, bit (bit test and complement)
  var rex = RexPrefix(w: true)

  if needsRex(reg): rex.b = true

  if rex.b or rex.w:
    dest.add(encodeRex(rex))

  dest.add(0x0F)  # Two-byte opcode prefix
  dest.add(0xBA)  # BTC r/m64, imm8 opcode
  dest.add(encodeModRM(amDirect, 7, int(reg)))  # /7 extension
  dest.add(byte(bit))

proc emitBtr*(dest: var Bytes; reg: Register; bit: int) =
  ## Emit BTR instruction: BTR reg, bit (bit test and reset)
  var rex = RexPrefix(w: true)

  if needsRex(reg): rex.b = true

  if rex.b or rex.w:
    dest.add(encodeRex(rex))

  dest.add(0x0F)  # Two-byte opcode prefix
  dest.add(0xBA)  # BTR r/m64, imm8 opcode
  dest.add(encodeModRM(amDirect, 6, int(reg)))  # /6 extension
  dest.add(byte(bit))

proc emitBts*(dest: var Bytes; reg: Register; bit: int) =
  ## Emit BTS instruction: BTS reg, bit (bit test and set)
  var rex = RexPrefix(w: true)

  if needsRex(reg): rex.b = true

  if rex.b or rex.w:
    dest.add(encodeRex(rex))

  dest.add(0x0F)  # Two-byte opcode prefix
  dest.add(0xBA)  # BTS r/m64, imm8 opcode
  dest.add(encodeModRM(amDirect, 5, int(reg)))  # /5 extension
  dest.add(byte(bit))

# Floating point operations
# x87 FPU registers (ST0-ST7)
type FpuRegister* = enum
  ST0 = 0, ST1 = 1, ST2 = 2, ST3 = 3, ST4 = 4, ST5 = 5, ST6 = 6, ST7 = 7

# SSE/AVX registers (XMM0-XMM15)
type XmmRegister* = enum
  XMM0 = 0, XMM1 = 1, XMM2 = 2, XMM3 = 3, XMM4 = 4, XMM5 = 5, XMM6 = 6, XMM7 = 7,
  XMM8 = 8, XMM9 = 9, XMM10 = 10, XMM11 = 11, XMM12 = 12, XMM13 = 13, XMM14 = 14, XMM15 = 15

proc needsRex(reg: XmmRegister): bool =
  int(reg) >= 8

# x87 FPU operations
proc emitFld(dest: var Bytes; reg: FpuRegister) =
  ## Emit FLD instruction: FLD reg (load floating point)
  dest.add(0xD9)  # FLD opcode
  dest.add(encodeModRM(amDirect, 0, int(reg)))  # /0 extension

proc emitFst(dest: var Bytes; reg: FpuRegister) =
  ## Emit FST instruction: FST reg (store floating point)
  dest.add(0xDD)  # FST opcode
  dest.add(encodeModRM(amDirect, 2, int(reg)))  # /2 extension

proc emitFstp(dest: var Bytes; reg: FpuRegister) =
  ## Emit FSTP instruction: FSTP reg (store floating point and pop)
  dest.add(0xDD)  # FSTP opcode
  dest.add(encodeModRM(amDirect, 3, int(reg)))  # /3 extension

proc emitFadd*(dest: var Bytes; reg: FpuRegister) =
  ## Emit FADD instruction: FADD reg (floating point add)
  dest.add(0xD8)  # FADD opcode
  dest.add(encodeModRM(amDirect, 0, int(reg)))  # /0 extension

proc emitFsub*(dest: var Bytes; reg: FpuRegister) =
  ## Emit FSUB instruction: FSUB reg (floating point subtract)
  dest.add(0xD8)  # FSUB opcode
  dest.add(encodeModRM(amDirect, 4, int(reg)))  # /4 extension

proc emitFmul*(dest: var Bytes; reg: FpuRegister) =
  ## Emit FMUL instruction: FMUL reg (floating point multiply)
  dest.add(0xD8)  # FMUL opcode
  dest.add(encodeModRM(amDirect, 1, int(reg)))  # /1 extension

proc emitFdiv*(dest: var Bytes; reg: FpuRegister) =
  ## Emit FDIV instruction: FDIV reg (floating point divide)
  dest.add(0xD8)  # FDIV opcode
  dest.add(encodeModRM(amDirect, 6, int(reg)))  # /6 extension

proc emitFcom(dest: var Bytes; reg: FpuRegister) =
  ## Emit FCOM instruction: FCOM reg (floating point compare)
  dest.add(0xD8)  # FCOM opcode
  dest.add(encodeModRM(amDirect, 2, int(reg)))  # /2 extension

proc emitFcomp(dest: var Bytes; reg: FpuRegister) =
  ## Emit FCOMP instruction: FCOMP reg (floating point compare and pop)
  dest.add(0xD8)  # FCOMP opcode
  dest.add(encodeModRM(amDirect, 3, int(reg)))  # /3 extension

proc emitFsin(dest: var Bytes) =
  ## Emit FSIN instruction: FSIN (sine)
  dest.add(0xD9)  # FSIN opcode
  dest.add(0xFE)  # /6 extension

proc emitFcos(dest: var Bytes) =
  ## Emit FCOS instruction: FCOS (cosine)
  dest.add(0xD9)  # FCOS opcode
  dest.add(0xFF)  # /7 extension

proc emitFsqrt(dest: var Bytes) =
  ## Emit FSQRT instruction: FSQRT (square root)
  dest.add(0xD9)  # FSQRT opcode
  dest.add(0xFA)  # /2 extension

proc emitFabs(dest: var Bytes) =
  ## Emit FABS instruction: FABS (absolute value)
  dest.add(0xD9)  # FABS opcode
  dest.add(0xE1)  # /4 extension

proc emitFchs(dest: var Bytes) =
  ## Emit FCHS instruction: FCHS (change sign)
  dest.add(0xD9)  # FCHS opcode
  dest.add(0xE0)  # /4 extension

# SSE operations
# ── SSE scalar float encoders ────────────────────────────────────────────────
# A mandatory prefix (66/F2/F3) is a *legacy* prefix and MUST precede REX, which
# must itself immediately precede the opcode — otherwise REX is ignored and an
# xmm8..15 / r8..15 operand is miscoded. `emitSseRR`/`emitSseRM` centralize that.

proc emitSseRR(dest: var Bytes; prefix, opcode: byte; r, rm: int; w = false) =
  ## `[prefix] [REX] 0F <opcode> /r`, two direct operands; `r` = ModRM.reg field,
  ## `rm` = ModRM.r/m field (each 0..15, REX-extended).
  if prefix != 0: dest.add(prefix)
  var rex = RexPrefix(w: w)
  if r >= 8: rex.r = true
  if rm >= 8: rex.b = true
  if rex.r or rex.b or rex.w: dest.add(encodeRex(rex))
  dest.add(0x0F); dest.add(opcode)
  dest.add(encodeModRM(amDirect, r, rm))

proc emitSseRM(dest: var Bytes; prefix, opcode: byte; reg: int; mem: MemoryOperand) =
  ## `[prefix] [REX] 0F <opcode>` with a memory operand (load/store form).
  emitSegPrefix(dest, mem)
  if prefix != 0: dest.add(prefix)
  var rex = RexPrefix()
  if reg >= 8: rex.r = true
  if needsRex(mem.base): rex.b = true
  if mem.hasIndex and needsRex(mem.index): rex.x = true
  if rex.r or rex.b or rex.x: dest.add(encodeRex(rex))
  dest.add(0x0F); dest.add(opcode)
  dest.emitMem(reg, mem)

proc emitMovss*(dest: var Bytes; destReg, srcReg: XmmRegister) = emitSseRR(dest, 0xF3, 0x10, int(destReg), int(srcReg))
proc emitMovsd*(dest: var Bytes; destReg, srcReg: XmmRegister) = emitSseRR(dest, 0xF2, 0x10, int(destReg), int(srcReg))
proc emitMovssLoad*(dest: var Bytes; destReg: XmmRegister; mem: MemoryOperand) = emitSseRM(dest, 0xF3, 0x10, int(destReg), mem)
proc emitMovsdLoad*(dest: var Bytes; destReg: XmmRegister; mem: MemoryOperand) = emitSseRM(dest, 0xF2, 0x10, int(destReg), mem)
proc emitMovssStore*(dest: var Bytes; mem: MemoryOperand; srcReg: XmmRegister) = emitSseRM(dest, 0xF3, 0x11, int(srcReg), mem)
proc emitMovsdStore*(dest: var Bytes; mem: MemoryOperand; srcReg: XmmRegister) = emitSseRM(dest, 0xF2, 0x11, int(srcReg), mem)
proc emitMovdqu*(dest: var Bytes; destReg, srcReg: XmmRegister) = emitSseRR(dest, 0xF3, 0x6F, int(destReg), int(srcReg))
proc emitMovdquLoad*(dest: var Bytes; destReg: XmmRegister; mem: MemoryOperand) = emitSseRM(dest, 0xF3, 0x6F, int(destReg), mem)
proc emitMovdquStore*(dest: var Bytes; mem: MemoryOperand; srcReg: XmmRegister) = emitSseRM(dest, 0xF3, 0x7F, int(srcReg), mem)
proc emitPunpcklqdq*(dest: var Bytes; destReg, srcReg: XmmRegister) = emitSseRR(dest, 0x66, 0x6C, int(destReg), int(srcReg))
proc emitMovqXmmToXmm*(dest: var Bytes; destReg, srcReg: XmmRegister) = emitSseRR(dest, 0xF3, 0x7E, int(destReg), int(srcReg))
proc emitMovapd*(dest: var Bytes; destReg, srcReg: XmmRegister) = emitSseRR(dest, 0x66, 0x28, int(destReg), int(srcReg))
proc emitMovapdLoad*(dest: var Bytes; destReg: XmmRegister; mem: MemoryOperand) = emitSseRM(dest, 0x66, 0x28, int(destReg), mem)
proc emitMovapdStore*(dest: var Bytes; mem: MemoryOperand; srcReg: XmmRegister) = emitSseRM(dest, 0x66, 0x29, int(srcReg), mem)
proc emitSseOpMem*(dest: var Bytes; prefix, opcode: byte; reg: XmmRegister; mem: MemoryOperand) =
  ## Generic `[prefix] 0F <opcode> xmm, m` — the folded-memory-source form of
  ## the scalar/packed SSE ALU family (same opcode bytes as the RR form).
  emitSseRM(dest, prefix, opcode, int(reg), mem)
proc emitMovupd*(dest: var Bytes; destReg, srcReg: XmmRegister) = emitSseRR(dest, 0x66, 0x10, int(destReg), int(srcReg))
proc emitMovupdLoad*(dest: var Bytes; destReg: XmmRegister; mem: MemoryOperand) = emitSseRM(dest, 0x66, 0x10, int(destReg), mem)
proc emitMovupdStore*(dest: var Bytes; mem: MemoryOperand; srcReg: XmmRegister) = emitSseRM(dest, 0x66, 0x11, int(srcReg), mem)
proc emitMovups*(dest: var Bytes; destReg, srcReg: XmmRegister) = emitSseRR(dest, 0x00, 0x10, int(destReg), int(srcReg))
proc emitMovupsLoad*(dest: var Bytes; destReg: XmmRegister; mem: MemoryOperand) = emitSseRM(dest, 0x00, 0x10, int(destReg), mem)
proc emitMovupsStore*(dest: var Bytes; mem: MemoryOperand; srcReg: XmmRegister) = emitSseRM(dest, 0x00, 0x11, int(srcReg), mem)
proc emitAddpd*(dest: var Bytes; destReg, srcReg: XmmRegister) = emitSseRR(dest, 0x66, 0x58, int(destReg), int(srcReg))
proc emitSubpd*(dest: var Bytes; destReg, srcReg: XmmRegister) = emitSseRR(dest, 0x66, 0x5C, int(destReg), int(srcReg))
proc emitMulpd*(dest: var Bytes; destReg, srcReg: XmmRegister) = emitSseRR(dest, 0x66, 0x59, int(destReg), int(srcReg))
proc emitPaddb*(dest: var Bytes; destReg, srcReg: XmmRegister) = emitSseRR(dest, 0x66, 0xFC, int(destReg), int(srcReg))
proc emitPaddw*(dest: var Bytes; destReg, srcReg: XmmRegister) = emitSseRR(dest, 0x66, 0xFD, int(destReg), int(srcReg))
proc emitPaddd*(dest: var Bytes; destReg, srcReg: XmmRegister) = emitSseRR(dest, 0x66, 0xFE, int(destReg), int(srcReg))
proc emitPaddq*(dest: var Bytes; destReg, srcReg: XmmRegister) = emitSseRR(dest, 0x66, 0xD4, int(destReg), int(srcReg))
proc emitAddps*(dest: var Bytes; destReg, srcReg: XmmRegister) = emitSseRR(dest, 0x00, 0x58, int(destReg), int(srcReg))
proc emitSubps*(dest: var Bytes; destReg, srcReg: XmmRegister) = emitSseRR(dest, 0x00, 0x5C, int(destReg), int(srcReg))
proc emitMulps*(dest: var Bytes; destReg, srcReg: XmmRegister) = emitSseRR(dest, 0x00, 0x59, int(destReg), int(srcReg))

# ── VEX encoders (AVX, AVX2, FMA3) ───────────────────────────────────────────
# VEX replaces the mandatory prefix, REX and the 0F escape with one 2- or 3-byte
# prefix: `C4 [R̄ X̄ B̄ mmmmm] [W v̄v̄v̄v̄ L pp]` (or `C5 [R̄ v̄v̄v̄v̄ L pp]` when X, B
# and W are clear and the map is 0F). R/X/B and vvvv are stored INVERTED.
# `pp` is the implied prefix (0 none, 1 = 66, 2 = F3, 3 = F2), `m` the opcode map
# (1 = 0F, 2 = 0F38, 3 = 0F3A), `L` the vector length (true = 256 bits), `vvvv`
# the extra (second source) register — 0 when the instruction has none, which
# encodes as the required 1111. A segment prefix still precedes VEX.

proc emitVexPrefix(dest: var Bytes; pp, m: int; w, l, r, x, b: bool; vvvv: int) =
  let tail = ((not vvvv) and 0xF) shl 3 or (if l: 4 else: 0) or pp
  if not x and not b and not w and m == 1:
    dest.add 0xC5'u8
    dest.add byte((if r: 0 else: 0x80) or tail)
  else:
    dest.add 0xC4'u8
    dest.add byte((if r: 0 else: 0x80) or (if x: 0 else: 0x40) or
                  (if b: 0 else: 0x20) or m)
    dest.add byte((if w: 0x80 else: 0) or tail)

proc emitVexRR(dest: var Bytes; pp, m: int; w, l: bool; opcode: byte;
               reg, vvvv, rm: int) =
  ## Register-direct form: ModRM.reg = `reg`, ModRM.rm = `rm`.
  emitVexPrefix(dest, pp, m, w, l, reg >= 8, false, rm >= 8, vvvv)
  dest.add opcode
  dest.add encodeModRM(amDirect, reg, rm)

proc emitVexRM(dest: var Bytes; pp, m: int; w, l: bool; opcode: byte;
               reg, vvvv: int; mem: MemoryOperand) =
  ## Memory form: ModRM.reg = `reg`, the r/m side is `mem`.
  emitSegPrefix(dest, mem)
  emitVexPrefix(dest, pp, m, w, l, reg >= 8,
                mem.hasIndex and needsRex(mem.index), needsRex(mem.base), vvvv)
  dest.add opcode
  dest.emitMem(reg, mem)

proc emitVmovupsY*(dest: var Bytes; destReg, srcReg: XmmRegister) =
  ## `vmovups ymm, ymm` — VEX.256.0F 10 /r, or the `11 /r` store form with the
  ## operands swapped when only the source is ymm8..15: that one has its high
  ## bit in VEX.R, which the 2-byte prefix can carry, where VEX.B cannot.
  if int(srcReg) >= 8 and int(destReg) < 8:
    emitVexRR(dest, 0, 1, false, true, 0x11, int(srcReg), 0, int(destReg))
  else:
    emitVexRR(dest, 0, 1, false, true, 0x10, int(destReg), 0, int(srcReg))
proc emitVmovupsLoadY*(dest: var Bytes; destReg: XmmRegister; mem: MemoryOperand) =
  ## `vmovups ymm, m256` — VEX.256.0F 10 /r
  emitVexRM(dest, 0, 1, false, true, 0x10, int(destReg), 0, mem)
proc emitVmovupsStoreY*(dest: var Bytes; mem: MemoryOperand; srcReg: XmmRegister) =
  ## `vmovups m256, ymm` — VEX.256.0F 11 /r
  emitVexRM(dest, 0, 1, false, true, 0x11, int(srcReg), 0, mem)
proc emitVPackedY*(dest: var Bytes; pp: int; opcode: byte; d, a, b: XmmRegister) =
  ## `v{add,sub,mul}p{s,d} ymmD, ymmA, ymmB` — VEX.256.{66|none}.0F op /r;
  ## `pp` = 1 for the double forms, 0 for the single ones.
  emitVexRR(dest, pp, 1, false, true, opcode, int(d), int(a), int(b))
proc emitVfmadd231Y*(dest: var Bytes; d, a, b: XmmRegister; double: bool) =
  ## `vfmadd231p{d,s} ymmD, ymmA, ymmB` (D = D + A*B) — VEX.256.66.0F38.W{1,0} B8 /r
  emitVexRR(dest, 1, 2, double, true, 0xB8, int(d), int(a), int(b))
proc emitVbroadcastY*(dest: var Bytes; d, s: XmmRegister; double: bool) =
  ## `vbroadcasts{d,s} ymmD, xmmS` (AVX2) — VEX.256.66.0F38.W0 {19,18} /r
  emitVexRR(dest, 1, 2, false, true, (if double: 0x19'u8 else: 0x18'u8),
            int(d), 0, int(s))
proc emitVextractf128*(dest: var Bytes; d, s: XmmRegister; imm: byte) =
  ## `vextractf128 xmmD, ymmS, imm8` — VEX.256.66.0F3A.W0 19 /r ib; the ymm
  ## source sits in ModRM.reg, the xmm destination in ModRM.rm.
  emitVexRR(dest, 1, 3, false, true, 0x19, int(s), 0, int(d))
  dest.add imm
proc emitVzeroupper*(dest: var Bytes) =
  ## `vzeroupper` — VEX.128.0F 77
  dest.add 0xC5'u8; dest.add 0xF8'u8; dest.add 0x77'u8
proc emitShufps*(dest: var Bytes; destReg, srcReg: XmmRegister; imm: byte) =
  emitSseRR(dest, 0x00, 0xC6, int(destReg), int(srcReg))
  dest.add(imm)
proc emitAddss*(dest: var Bytes; destReg, srcReg: XmmRegister) = emitSseRR(dest, 0xF3, 0x58, int(destReg), int(srcReg))
proc emitAddsd*(dest: var Bytes; destReg, srcReg: XmmRegister) = emitSseRR(dest, 0xF2, 0x58, int(destReg), int(srcReg))
proc emitSubss*(dest: var Bytes; destReg, srcReg: XmmRegister) = emitSseRR(dest, 0xF3, 0x5C, int(destReg), int(srcReg))
proc emitSubsd*(dest: var Bytes; destReg, srcReg: XmmRegister) = emitSseRR(dest, 0xF2, 0x5C, int(destReg), int(srcReg))
proc emitMulss*(dest: var Bytes; destReg, srcReg: XmmRegister) = emitSseRR(dest, 0xF3, 0x59, int(destReg), int(srcReg))
proc emitMulsd*(dest: var Bytes; destReg, srcReg: XmmRegister) = emitSseRR(dest, 0xF2, 0x59, int(destReg), int(srcReg))
proc emitDivss*(dest: var Bytes; destReg, srcReg: XmmRegister) = emitSseRR(dest, 0xF3, 0x5E, int(destReg), int(srcReg))
proc emitDivsd*(dest: var Bytes; destReg, srcReg: XmmRegister) = emitSseRR(dest, 0xF2, 0x5E, int(destReg), int(srcReg))
proc emitSqrtss*(dest: var Bytes; destReg, srcReg: XmmRegister) = emitSseRR(dest, 0xF3, 0x51, int(destReg), int(srcReg))
proc emitSqrtsd*(dest: var Bytes; destReg, srcReg: XmmRegister) = emitSseRR(dest, 0xF2, 0x51, int(destReg), int(srcReg))
proc emitRoundSse*(dest: var Bytes; destReg, srcReg: XmmRegister; single: bool; imm: byte) =
  ## SSE4.1 `roundsd`/`roundss`: `66 [REX] 0F 3A 0B|0A /r ib`. The three-byte
  ## opcode is why `emitSseRR` (one opcode byte after `0F`) does not fit.
  dest.add(0x66)
  var rex = RexPrefix()
  if int(destReg) >= 8: rex.r = true
  if int(srcReg) >= 8: rex.b = true
  if rex.r or rex.b: dest.add(encodeRex(rex))
  dest.add(0x0F); dest.add(0x3A); dest.add(if single: 0x0A'u8 else: 0x0B'u8)
  dest.add(encodeModRM(amDirect, int(destReg), int(srcReg)))
  dest.add(imm)
proc emitComiss*(dest: var Bytes; destReg, srcReg: XmmRegister) = emitSseRR(dest, 0x00, 0x2F, int(destReg), int(srcReg))
proc emitComisd*(dest: var Bytes; destReg, srcReg: XmmRegister) = emitSseRR(dest, 0x66, 0x2F, int(destReg), int(srcReg))
proc emitCvtss2sd*(dest: var Bytes; destReg, srcReg: XmmRegister) = emitSseRR(dest, 0xF3, 0x5A, int(destReg), int(srcReg))
proc emitCvtsd2ss*(dest: var Bytes; destReg, srcReg: XmmRegister) = emitSseRR(dest, 0xF2, 0x5A, int(destReg), int(srcReg))
proc emitCvtsi2ss*(dest: var Bytes; destReg: XmmRegister; srcReg: Register) = emitSseRR(dest, 0xF3, 0x2A, int(destReg), int(srcReg), w = true)
proc emitCvtsi2sd*(dest: var Bytes; destReg: XmmRegister; srcReg: Register) = emitSseRR(dest, 0xF2, 0x2A, int(destReg), int(srcReg), w = true)
proc emitCvtss2si(dest: var Bytes; destReg: Register; srcReg: XmmRegister) = emitSseRR(dest, 0xF3, 0x2D, int(destReg), int(srcReg), w = true)
proc emitCvtsd2si(dest: var Bytes; destReg: Register; srcReg: XmmRegister) = emitSseRR(dest, 0xF2, 0x2D, int(destReg), int(srcReg), w = true)
proc emitCvttss2si*(dest: var Bytes; destReg: Register; srcReg: XmmRegister) = emitSseRR(dest, 0xF3, 0x2C, int(destReg), int(srcReg), w = true)
proc emitCvttsd2si*(dest: var Bytes; destReg: Register; srcReg: XmmRegister) = emitSseRR(dest, 0xF2, 0x2C, int(destReg), int(srcReg), w = true)
proc emitMovqGprToXmm*(dest: var Bytes; destReg: XmmRegister; srcReg: Register) = emitSseRR(dest, 0x66, 0x6E, int(destReg), int(srcReg), w = true)
proc emitMovqXmmToGpr*(dest: var Bytes; destReg: Register; srcReg: XmmRegister) = emitSseRR(dest, 0x66, 0x7E, int(srcReg), int(destReg), w = true)
proc emitMovdGprToXmm*(dest: var Bytes; destReg: XmmRegister; srcReg: Register) = emitSseRR(dest, 0x66, 0x6E, int(destReg), int(srcReg))
proc emitMovdXmmToGpr*(dest: var Bytes; destReg: Register; srcReg: XmmRegister) = emitSseRR(dest, 0x66, 0x7E, int(srcReg), int(destReg))

# Atomic operations
# Lock prefix for atomic operations
proc emitLock*(dest: var Bytes) =
  ## Emit LOCK prefix for atomic operations
  dest.add(0xF0)

# Atomic exchange operations
proc emitXchg*(dest: var Bytes; a, b: Register) =
  ## Emit XCHG instruction: XCHG a, b (exchange)
  ## Opcode 0x87: XCHG r/m64, r64 - reg field is r64, r/m field is r/m64
  ## Note: XCHG is commutative, but we follow Intel convention
  var rex = RexPrefix(w: true)

  # For 0x87: r/m is first operand (a), reg is second operand (b)
  if needsRex(b): rex.r = true
  if needsRex(a): rex.b = true

  if rex.r or rex.b or rex.w:
    dest.add(encodeRex(rex))

  dest.add(0x87)  # XCHG r/m64, r64 opcode
  dest.add(encodeModRM(amDirect, int(b), int(a)))  # reg=b, rm=a

proc emitXchg*(dest: var Bytes; mem: MemoryOperand; reg: Register; bits = 64) =
  ## Emit XCHG mem, reg sized to `bits` (∈ {8,16,32,64}). REX.W only for 64-bit, the
  ## 0x66 prefix for 16-bit, and the byte opcode for 8-bit — so an atomic exchange on
  ## a sub-64-bit lock word does not access (and lock) the adjacent bytes.
  emitSegPrefix(dest, mem)
  if bits == 16: dest.add(0x66)
  var rex = RexPrefix(w: bits == 64)
  if needsRex(reg): rex.r = true
  if needsRex(mem.base): rex.b = true
  if mem.hasIndex and needsRex(mem.index): rex.x = true
  let forceRex = bits == 8 and int(reg) in 4..7
  if rex.r or rex.b or rex.x or rex.w or forceRex:
    dest.add(encodeRex(rex))

  dest.add(if bits == 8: 0x86'u8 else: 0x87)  # XCHG r/m8,r8  /  XCHG r/m(16|32|64),r
  dest.emitMem(int(reg), mem)

proc emitXadd*(dest: var Bytes; a, b: Register) =
  ## Emit XADD instruction: XADD a, b (exchange and add)
  ## Opcode 0x0F 0xC1: XADD r/m64, r64 - reg field is source, r/m field is destination
  var rex = RexPrefix(w: true)

  # For XADD: r/m is dest (a), reg is source (b)
  if needsRex(b): rex.r = true  # source register extension
  if needsRex(a): rex.b = true  # destination register extension

  if rex.r or rex.b or rex.w:
    dest.add(encodeRex(rex))

  dest.add(0x0F)  # Two-byte opcode prefix
  dest.add(0xC1)  # XADD r/m64, r64 opcode
  dest.add(encodeModRM(amDirect, int(b), int(a)))  # reg=source(b), rm=dest(a)

proc emitXadd*(dest: var Bytes; mem: MemoryOperand; reg: Register; bits = 64) =
  ## Emit XADD mem, reg sized to `bits` (∈ {8,16,32,64}) — see `emitXchg`.
  emitSegPrefix(dest, mem)
  if bits == 16: dest.add(0x66)
  var rex = RexPrefix(w: bits == 64)
  if needsRex(reg): rex.r = true
  if needsRex(mem.base): rex.b = true
  if mem.hasIndex and needsRex(mem.index): rex.x = true
  let forceRex = bits == 8 and int(reg) in 4..7
  if rex.r or rex.b or rex.x or rex.w or forceRex:
    dest.add(encodeRex(rex))

  dest.add(0x0F)
  dest.add(if bits == 8: 0xC0'u8 else: 0xC1)  # XADD r/m8,r8  /  XADD r/m(16|32|64),r
  dest.emitMem(int(reg), mem)

# Atomic compare and exchange
proc emitCmpxchg*(dest: var Bytes; a, b: Register) =
  ## Emit CMPXCHG instruction: CMPXCHG a, b (compare and exchange)
  ## Opcode 0x0F 0xB1: CMPXCHG r/m64, r64 - reg field is source, r/m field is destination
  var rex = RexPrefix(w: true)

  # For CMPXCHG: r/m is dest (a), reg is source (b)
  if needsRex(b): rex.r = true  # source register extension
  if needsRex(a): rex.b = true  # destination register extension

  if rex.r or rex.b or rex.w:
    dest.add(encodeRex(rex))

  dest.add(0x0F)  # Two-byte opcode prefix
  dest.add(0xB1)  # CMPXCHG r/m64, r64 opcode
  dest.add(encodeModRM(amDirect, int(b), int(a)))  # reg=source(b), rm=dest(a)

proc emitCmpxchg*(dest: var Bytes; mem: MemoryOperand; reg: Register; bits = 64) =
  ## Emit CMPXCHG mem, reg sized to `bits` (∈ {8,16,32,64}). The implicit accumulator
  ## (AL/AX/EAX/RAX) and the store width follow the same size — a 64-bit CMPXCHG on a
  ## `uint32` lock word would compare/WRITE 8 bytes and corrupt the next field.
  emitSegPrefix(dest, mem)
  if bits == 16: dest.add(0x66)
  var rex = RexPrefix(w: bits == 64)
  if needsRex(reg): rex.r = true
  if needsRex(mem.base): rex.b = true
  if mem.hasIndex and needsRex(mem.index): rex.x = true
  let forceRex = bits == 8 and int(reg) in 4..7
  if rex.r or rex.b or rex.x or rex.w or forceRex:
    dest.add(encodeRex(rex))

  dest.add(0x0F)
  dest.add(if bits == 8: 0xB0'u8 else: 0xB1)  # CMPXCHG r/m8,r8  /  CMPXCHG r/m(16|32|64),r
  dest.emitMem(int(reg), mem)

# Atomic compare and exchange with 8-byte operand
proc emitCmpxchg8b*(dest: var Bytes; reg: Register) =
  ## Emit CMPXCHG8B instruction: CMPXCHG8B reg (compare and exchange 8 bytes)
  var rex = RexPrefix(w: true)

  if needsRex(reg): rex.b = true

  if rex.b or rex.w:
    dest.add(encodeRex(rex))

  dest.add(0x0F)  # Two-byte opcode prefix
  dest.add(0xC7)  # CMPXCHG8B r/m64 opcode
  dest.add(encodeModRM(amDirect, 1, int(reg)))  # /1 extension

proc emitCmpxchg8b*(dest: var Bytes; mem: MemoryOperand) =
  ## Emit CMPXCHG8B instruction: CMPXCHG8B mem. No REX.W: with it, the same
  ## opcode is CMPXCHG16B (16 bytes, RDX:RAX, 16-byte alignment).
  emitSegPrefix(dest, mem)
  var rex = RexPrefix()
  if needsRex(mem.base): rex.b = true
  if mem.hasIndex and needsRex(mem.index): rex.x = true

  if rex.b or rex.x:
    dest.add(encodeRex(rex))

  dest.add(0x0F)
  dest.add(0xC7)
  dest.emitMem(1, mem) # /1 extension

# Atomic bit operations
proc emitBtsAtomic(dest: var Bytes; reg: Register; bit: int) =
  ## Emit atomic BTS instruction: LOCK BTS reg, bit (atomic bit test and set)
  dest.emitLock()
  dest.emitBts(reg, bit)

proc emitBtrAtomic(dest: var Bytes; reg: Register; bit: int) =
  ## Emit atomic BTR instruction: LOCK BTR reg, bit (atomic bit test and reset)
  dest.emitLock()
  dest.emitBtr(reg, bit)

proc emitBtcAtomic(dest: var Bytes; reg: Register; bit: int) =
  ## Emit atomic BTC instruction: LOCK BTC reg, bit (atomic bit test and complement)
  dest.emitLock()
  dest.emitBtc(reg, bit)


# Memory fence operations
proc emitMfence*(dest: var Bytes) =
  ## Emit MFENCE instruction: MFENCE (memory fence)
  dest.add(0x0F)  # Two-byte opcode prefix
  dest.add(0xAE)  # MFENCE opcode
  dest.add(0xF0)  # /6 extension

proc emitSfence*(dest: var Bytes) =
  ## Emit SFENCE instruction: SFENCE (store fence)
  dest.add(0x0F)  # Two-byte opcode prefix
  dest.add(0xAE)  # SFENCE opcode
  dest.add(0xF8)  # /7 extension

proc emitLfence*(dest: var Bytes) =
  ## Emit LFENCE instruction: LFENCE (load fence)
  dest.add(0x0F)  # Two-byte opcode prefix
  dest.add(0xAE)  # LFENCE opcode
  dest.add(0xE8)  # /5 extension

# Pause instruction for spin loops
proc emitPause*(dest: var Bytes) =
  ## Emit PAUSE instruction: PAUSE (pause for spin loops)
  dest.add(0xF3)  # PAUSE prefix
  dest.add(0x90)  # NOP opcode

# System instructions. Each has ONE encoding and no operand nifasm chooses —
# the implicit ones (`cpuid`'s four registers, `in`/`out`'s DX and AL) are
# fixed by the opcode — so most are byte strings.

proc emitFixed*(dest: var Bytes; code: openArray[byte]) =
  ## An instruction with no operand fields at all: the bytes ARE the encoding.
  for b in code: dest.add b

proc emitCrMove*(dest: var Bytes; toCr: bool; cr: int; reg: Register) =
  ## `mov r64, crN` (`0F 20 /r`) or `mov crN, r64` (`0F 22 /r`). ModRM.reg is the
  ## control register and ModRM.rm the GPR, in both directions. No REX.W: in long
  ## mode the operand size of a control-register move is 64 whatever it says.
  ## CR8 is `reg = 0` with REX.R — the one control register past the first eight.
  var rex = RexPrefix()
  if cr >= 8: rex.r = true
  if needsRex(reg): rex.b = true
  if rex.r or rex.b: dest.add(encodeRex(rex))
  dest.add(0x0F)
  dest.add(if toCr: 0x22'u8 else: 0x20'u8)
  dest.add(encodeModRM(amDirect, cr and 7, int(reg)))

proc emitLtr*(dest: var Bytes; reg: Register) =
  ## `ltr r/m16` = `0F 00 /3`. The selector is the register's low 16 bits; no
  ## operand-size prefix is needed, the instruction only ever reads 16.
  if needsRex(reg): dest.add(encodeRex(RexPrefix(b: true)))
  dest.add(0x0F)
  dest.add(0x00)
  dest.add(encodeModRM(amDirect, 3, int(reg)))

proc emitMovToSreg*(dest: var Bytes; sreg: int; reg: Register) =
  ## `mov Sreg, r/m16` = `8E /r`, ModRM.reg = the segment register (ES 0, CS 1,
  ## SS 2, DS 3, FS 4, GS 5). Written without the 0x66 prefix: the SDM recommends
  ## the 32-bit form, which reads the same 16 bits and is a byte shorter.
  if needsRex(reg): dest.add(encodeRex(RexPrefix(b: true)))
  dest.add(0x8E)
  dest.add(encodeModRM(amDirect, sreg, int(reg)))

# Memory ordering operations
proc emit0FGroupMem*(dest: var Bytes; opc: byte; digit: int; mem: MemoryOperand) =
  ## `0F opc /digit` on a memory operand: prefetch (0F 18), clflush (0F AE /7).
  emitSegPrefix(dest, mem)
  var rex = RexPrefix()
  if needsRex(mem.base): rex.b = true
  if mem.hasIndex and needsRex(mem.index): rex.x = true
  if rex.b or rex.x: dest.add(encodeRex(rex))
  dest.add(0x0F)
  dest.add(opc)
  dest.emitMem(digit, mem)

proc emit0FGroupMemW*(dest: var Bytes; opc: byte; digit: int; mem: MemoryOperand) =
  ## `REX.W 0F opc /digit` on a memory operand: the 64-bit `fxsave`/`fxrstor`
  ## (0F AE /0, /1), whose saved instruction and operand pointers are 64 bits.
  emitSegPrefix(dest, mem)
  var rex = RexPrefix(w: true)
  if needsRex(mem.base): rex.b = true
  if mem.hasIndex and needsRex(mem.index): rex.x = true
  dest.add(encodeRex(rex))
  dest.add(0x0F)
  dest.add(opc)
  dest.emitMem(digit, mem)

# Conditional set instructions
proc emitSetcc(dest: var Bytes; code: byte; reg: Register) =
  ## Emit SETcc reg (set byte if condition). The destination is an r/m8: to
  ## address SPL/BPL/SIL/DIL (reg 4..7) rather than the legacy AH/CH/DH/BH, a
  ## REX prefix MUST be present, so emit a (possibly bare) REX for any reg >= 4.
  var rex = RexPrefix()
  if needsRex(reg): rex.b = true
  if int(reg) >= 4: dest.add(encodeRex(rex))

  dest.add(0x0F)
  dest.add(code)
  dest.add(encodeModRM(amDirect, 0, int(reg))) # /0 extension not used but format needs reg in r/m field

proc emitSete*(dest: var Bytes; reg: Register) = dest.emitSetcc(0x94, reg)
proc emitSetne*(dest: var Bytes; reg: Register) = dest.emitSetcc(0x95, reg)
proc emitSetg*(dest: var Bytes; reg: Register) = dest.emitSetcc(0x9F, reg)
proc emitSetge*(dest: var Bytes; reg: Register) = dest.emitSetcc(0x9D, reg)
proc emitSetl*(dest: var Bytes; reg: Register) = dest.emitSetcc(0x9C, reg)
proc emitSetle*(dest: var Bytes; reg: Register) = dest.emitSetcc(0x9E, reg)
proc emitSeta*(dest: var Bytes; reg: Register) = dest.emitSetcc(0x97, reg)
proc emitSetae*(dest: var Bytes; reg: Register) = dest.emitSetcc(0x93, reg)
proc emitSetb*(dest: var Bytes; reg: Register) = dest.emitSetcc(0x92, reg)
proc emitSetbe*(dest: var Bytes; reg: Register) = dest.emitSetcc(0x96, reg)
proc emitSeto*(dest: var Bytes; reg: Register) = dest.emitSetcc(0x90, reg)
proc emitSets*(dest: var Bytes; reg: Register) = dest.emitSetcc(0x98, reg)
proc emitSetp*(dest: var Bytes; reg: Register) = dest.emitSetcc(0x9A, reg)

# Conditional move instructions
proc emitCmovcc(dest: var Bytes; code: byte; destReg, srcReg: Register) =
  ## Emit CMOVcc destReg, srcReg
  var rex = RexPrefix(w: true)
  if needsRex(destReg): rex.r = true
  if needsRex(srcReg): rex.b = true

  if rex.r or rex.b or rex.w:
    dest.add(encodeRex(rex))

  dest.add(0x0F)
  dest.add(code)
  dest.add(encodeModRM(amDirect, int(destReg), int(srcReg)))

proc emitCmovcc(dest: var Bytes; code: byte; destReg: Register; srcMem: MemoryOperand) =
  ## Emit CMOVcc destReg, mem
  emitSegPrefix(dest, srcMem)
  var rex = RexPrefix(w: true)
  if needsRex(destReg): rex.r = true
  if needsRex(srcMem.base): rex.b = true
  if srcMem.hasIndex and needsRex(srcMem.index): rex.x = true

  if rex.r or rex.b or rex.x or rex.w:
    dest.add(encodeRex(rex))

  dest.add(0x0F)
  dest.add(code)
  dest.emitMem(int(destReg), srcMem)

proc emitCmove*(dest: var Bytes; d, s: Register) = dest.emitCmovcc(0x44, d, s)
proc emitCmove*(dest: var Bytes; d: Register; s: MemoryOperand) = dest.emitCmovcc(0x44, d, s)

proc emitCmovne*(dest: var Bytes; d, s: Register) = dest.emitCmovcc(0x45, d, s)
proc emitCmovne*(dest: var Bytes; d: Register; s: MemoryOperand) = dest.emitCmovcc(0x45, d, s)

proc emitCmovg*(dest: var Bytes; d, s: Register) = dest.emitCmovcc(0x4F, d, s)
proc emitCmovg*(dest: var Bytes; d: Register; s: MemoryOperand) = dest.emitCmovcc(0x4F, d, s)

proc emitCmovge*(dest: var Bytes; d, s: Register) = dest.emitCmovcc(0x4D, d, s)
proc emitCmovge*(dest: var Bytes; d: Register; s: MemoryOperand) = dest.emitCmovcc(0x4D, d, s)

proc emitCmovl*(dest: var Bytes; d, s: Register) = dest.emitCmovcc(0x4C, d, s)
proc emitCmovl*(dest: var Bytes; d: Register; s: MemoryOperand) = dest.emitCmovcc(0x4C, d, s)

proc emitCmovle*(dest: var Bytes; d, s: Register) = dest.emitCmovcc(0x4E, d, s)
proc emitCmovle*(dest: var Bytes; d: Register; s: MemoryOperand) = dest.emitCmovcc(0x4E, d, s)

proc emitCmova*(dest: var Bytes; d, s: Register) = dest.emitCmovcc(0x47, d, s)
proc emitCmova*(dest: var Bytes; d: Register; s: MemoryOperand) = dest.emitCmovcc(0x47, d, s)

proc emitCmovae*(dest: var Bytes; d, s: Register) = dest.emitCmovcc(0x43, d, s)
proc emitCmovae*(dest: var Bytes; d: Register; s: MemoryOperand) = dest.emitCmovcc(0x43, d, s)

proc emitCmovb*(dest: var Bytes; d, s: Register) = dest.emitCmovcc(0x42, d, s)
proc emitCmovb*(dest: var Bytes; d: Register; s: MemoryOperand) = dest.emitCmovcc(0x42, d, s)

proc emitCmovbe*(dest: var Bytes; d, s: Register) = dest.emitCmovcc(0x46, d, s)
proc emitCmovbe*(dest: var Bytes; d: Register; s: MemoryOperand) = dest.emitCmovcc(0x46, d, s)

proc emitCmovo*(dest: var Bytes; d, s: Register) = dest.emitCmovcc(0x40, d, s)
proc emitCmovo*(dest: var Bytes; d: Register; s: MemoryOperand) = dest.emitCmovcc(0x40, d, s)

proc emitCmovno*(dest: var Bytes; d, s: Register) = dest.emitCmovcc(0x41, d, s)
proc emitCmovno*(dest: var Bytes; d: Register; s: MemoryOperand) = dest.emitCmovcc(0x41, d, s)

proc emitCmovs*(dest: var Bytes; d, s: Register) = dest.emitCmovcc(0x48, d, s)
proc emitCmovs*(dest: var Bytes; d: Register; s: MemoryOperand) = dest.emitCmovcc(0x48, d, s)

proc emitCmovns*(dest: var Bytes; d, s: Register) = dest.emitCmovcc(0x49, d, s)
proc emitCmovns*(dest: var Bytes; d: Register; s: MemoryOperand) = dest.emitCmovcc(0x49, d, s)

proc emitCmovp*(dest: var Bytes; d, s: Register) = dest.emitCmovcc(0x4A, d, s)
proc emitCmovp*(dest: var Bytes; d: Register; s: MemoryOperand) = dest.emitCmovcc(0x4A, d, s)

proc emitCmovnp*(dest: var Bytes; d, s: Register) = dest.emitCmovcc(0x4B, d, s)
proc emitCmovnp*(dest: var Bytes; d: Register; s: MemoryOperand) = dest.emitCmovcc(0x4B, d, s)

# Stack operations
proc emitPush*(dest: var Bytes; reg: Register) =
  ## Emit PUSH reg
  var rex = RexPrefix()
  if needsRex(reg): rex.b = true
  if rex.b: dest.add(encodeRex(rex))
  dest.add(byte(0x50 + (int(reg) and 7)))

proc emitPush*(dest: var Bytes; imm: int32) =
  ## Emit PUSH imm32
  if imm >= -128 and imm <= 127:
    dest.add(0x6A)
    dest.add(byte(imm and 0xFF))
  else:
    dest.add(0x68)
    dest.addt32(imm)

proc emitPop*(dest: var Bytes; reg: Register) =
  ## Emit POP reg
  var rex = RexPrefix()
  if needsRex(reg): rex.b = true
  if rex.b: dest.add(encodeRex(rex))
  dest.add(byte(0x58 + (int(reg) and 7)))

# Control flow instructions
proc emitRet*(dest: var Bytes) =
  ## Emit RET instruction
  dest.add(0xC3)

proc emitCall*(dest: var Buffer; target: LabelId) =
  ## Emit CALL instruction: CALL target (relative call)
  let pos = dest.data.getCurrentPosition()
  dest.data.add(0xE8)
  dest.data.addt32(0)  # Placeholder
  dest.addReloc(pos, target, rkCall, 5)  # 1 byte opcode + 4 bytes displacement

proc emitJmp*(dest: var Buffer; target: LabelId) =
  ## Emit JMP instruction: JMP target (relative jump)
  let pos = dest.data.getCurrentPosition()
  dest.data.add(0xE9)
  dest.data.addt32(0)  # Placeholder
  dest.addReloc(pos, target, rkJmp, 5)  # 1 byte opcode + 4 bytes displacement

# Conditional jump instructions
proc emitJe*(dest: var Buffer; target: LabelId) =
  ## Emit JE instruction: JE target (jump if equal)
  let pos = dest.data.getCurrentPosition()
  dest.data.add(0x0F)
  dest.data.add(0x84)
  dest.data.addt32(0)  # Placeholder
  dest.addReloc(pos, target, rkJe, 6)  # 2 bytes opcode + 4 bytes displacement

proc emitJne*(dest: var Buffer; target: LabelId) =
  ## Emit JNE instruction: JNE target (jump if not equal)
  let pos = dest.data.getCurrentPosition()
  dest.data.add(0x0F)
  dest.data.add(0x85)
  dest.data.addt32(0)  # Placeholder
  dest.addReloc(pos, target, rkJne, 6)  # 2 bytes opcode + 4 bytes displacement

proc emitJg*(dest: var Buffer; target: LabelId) =
  ## Emit JG instruction: JG target (jump if greater)
  let pos = dest.data.getCurrentPosition()
  dest.data.add(0x0F)
  dest.data.add(0x8F)
  dest.data.addt32(0)  # Placeholder
  dest.addReloc(pos, target, rkJg, 6)  # 2 bytes opcode + 4 bytes displacement

proc emitJl*(dest: var Buffer; target: LabelId) =
  ## Emit JL instruction: JL target (jump if less)
  let pos = dest.data.getCurrentPosition()
  dest.data.add(0x0F)
  dest.data.add(0x8C)
  dest.data.addt32(0)  # Placeholder
  dest.addReloc(pos, target, rkJl, 6)  # 2 bytes opcode + 4 bytes displacement

proc emitJge*(dest: var Buffer; target: LabelId) =
  ## Emit JGE instruction: JGE target (jump if greater or equal)
  let pos = dest.data.getCurrentPosition()
  dest.data.add(0x0F)
  dest.data.add(0x8D)
  dest.data.addt32(0)  # Placeholder
  dest.addReloc(pos, target, rkJge, 6)  # 2 bytes opcode + 4 bytes displacement

proc emitJle*(dest: var Buffer; target: LabelId) =
  ## Emit JLE instruction: JLE target (jump if less or equal)
  let pos = dest.data.getCurrentPosition()
  dest.data.add(0x0F)
  dest.data.add(0x8E)
  dest.data.addt32(0)  # Placeholder
  dest.addReloc(pos, target, rkJle, 6)  # 2 bytes opcode + 4 bytes displacement

proc emitJa*(dest: var Buffer; target: LabelId) =
  ## Emit JA instruction: JA target (jump if above, unsigned)
  let pos = dest.data.getCurrentPosition()
  dest.data.add(0x0F)
  dest.data.add(0x87)
  dest.data.addt32(0)  # Placeholder
  dest.addReloc(pos, target, rkJa, 6)  # 2 bytes opcode + 4 bytes displacement

proc emitJb*(dest: var Buffer; target: LabelId) =
  ## Emit JB instruction: JB target (jump if below, unsigned)
  let pos = dest.data.getCurrentPosition()
  dest.data.add(0x0F)
  dest.data.add(0x82)
  dest.data.addt32(0)  # Placeholder
  dest.addReloc(pos, target, rkJb, 6)  # 2 bytes opcode + 4 bytes displacement

proc emitJae*(dest: var Buffer; target: LabelId) =
  ## Emit JAE instruction: JAE target (jump if above or equal, unsigned)
  let pos = dest.data.getCurrentPosition()
  dest.data.add(0x0F)
  dest.data.add(0x83)
  dest.data.addt32(0)  # Placeholder
  dest.addReloc(pos, target, rkJae, 6)  # 2 bytes opcode + 4 bytes displacement

proc emitJbe*(dest: var Buffer; target: LabelId) =
  ## Emit JBE instruction: JBE target (jump if below or equal, unsigned)
  let pos = dest.data.getCurrentPosition()
  dest.data.add(0x0F)
  dest.data.add(0x86)
  dest.data.addt32(0)  # Placeholder
  dest.addReloc(pos, target, rkJbe, 6)  # 2 bytes opcode + 4 bytes displacement

proc emitJo*(dest: var Buffer; target: LabelId) =
  ## Emit JO instruction: JO target (jump if overflow, OF=1)
  let pos = dest.data.getCurrentPosition()
  dest.data.add(0x0F)
  dest.data.add(0x80)
  dest.data.addt32(0)  # Placeholder
  dest.addReloc(pos, target, rkJo, 6)  # 2 bytes opcode + 4 bytes displacement

proc emitJno*(dest: var Buffer; target: LabelId) =
  ## Emit JNO instruction: JNO target (jump if not overflow, OF=0)
  let pos = dest.data.getCurrentPosition()
  dest.data.add(0x0F)
  dest.data.add(0x81)
  dest.data.addt32(0)  # Placeholder
  dest.addReloc(pos, target, rkJno, 6)  # 2 bytes opcode + 4 bytes displacement

proc emitJs*(dest: var Buffer; target: LabelId) =
  ## Emit JS instruction: JS target (jump if sign)
  let pos = dest.data.getCurrentPosition()
  dest.data.add(0x0F)
  dest.data.add(0x88)
  dest.data.addt32(0)  # Placeholder
  dest.addReloc(pos, target, rkJs, 6)

proc emitJns*(dest: var Buffer; target: LabelId) =
  ## Emit JNS instruction: JNS target (jump if not sign)
  let pos = dest.data.getCurrentPosition()
  dest.data.add(0x0F)
  dest.data.add(0x89)
  dest.data.addt32(0)  # Placeholder
  dest.addReloc(pos, target, rkJns, 6)

proc emitJp*(dest: var Buffer; target: LabelId) =
  ## Emit JP instruction: JP target (jump if parity)
  let pos = dest.data.getCurrentPosition()
  dest.data.add(0x0F)
  dest.data.add(0x8A)
  dest.data.addt32(0)  # Placeholder
  dest.addReloc(pos, target, rkJp, 6)

proc emitJnp*(dest: var Buffer; target: LabelId) =
  ## Emit JNP instruction: JNP target (jump if not parity)
  let pos = dest.data.getCurrentPosition()
  dest.data.add(0x0F)
  dest.data.add(0x8B)
  dest.data.addt32(0)  # Placeholder
  dest.addReloc(pos, target, rkJnp, 6)

proc emitJmpReg*(dest: var Bytes; reg: Register) =
  ## Emit JMP instruction: JMP reg (indirect jump)
  var rex = RexPrefix()

  if needsRex(reg): rex.b = true

  if rex.b:
    dest.add(encodeRex(rex))

  dest.add(0xFF)  # JMP r/m64 opcode
  dest.add(encodeModRM(amDirect, 4, int(reg)))  # /4 extension

proc emitCallReg*(dest: var Bytes; reg: Register) =
  ## Emit CALL instruction: CALL reg (indirect call through register)
  var rex = RexPrefix()

  if needsRex(reg): rex.b = true

  if rex.b:
    dest.add(encodeRex(rex))

  dest.add(0xFF)  # CALL r/m64 opcode
  dest.add(encodeModRM(amDirect, 2, int(reg)))  # /2 extension

# Bit manipulation instructions
proc emitAnd*(dest: var Bytes; a, b: Register) =
  ## Emit AND instruction: AND a, b (a = a AND b)
  ## Opcode 0x21: AND r/m64, r64 - reg field is source, r/m field is destination
  var rex = RexPrefix(w: true)

  # For 0x21: r/m is dest (a), reg is source (b)
  if needsRex(b): rex.r = true  # source register extension
  if needsRex(a): rex.b = true  # destination register extension

  if rex.r or rex.b or rex.w:
    dest.add(encodeRex(rex))

  dest.add(0x21)  # AND r/m64, r64 opcode
  dest.add(encodeModRM(amDirect, int(b), int(a)))  # reg=source(b), rm=dest(a)

proc emitOr*(dest: var Bytes; a, b: Register) =
  ## Emit OR instruction: OR a, b (a = a OR b)
  ## Opcode 0x09: OR r/m64, r64 - reg field is source, r/m field is destination
  var rex = RexPrefix(w: true)

  # For 0x09: r/m is dest (a), reg is source (b)
  if needsRex(b): rex.r = true  # source register extension
  if needsRex(a): rex.b = true  # destination register extension

  if rex.r or rex.b or rex.w:
    dest.add(encodeRex(rex))

  dest.add(0x09)  # OR r/m64, r64 opcode
  dest.add(encodeModRM(amDirect, int(b), int(a)))  # reg=source(b), rm=dest(a)

proc emitXor*(dest: var Bytes; a, b: Register) =
  ## Emit XOR instruction: XOR a, b (a = a XOR b)
  ## Opcode 0x31: XOR r/m64, r64 - reg field is source, r/m field is destination
  var rex = RexPrefix(w: true)

  # For 0x31: r/m is dest (a), reg is source (b)
  if needsRex(b): rex.r = true  # source register extension
  if needsRex(a): rex.b = true  # destination register extension

  if rex.r or rex.b or rex.w:
    dest.add(encodeRex(rex))

  dest.add(0x31)  # XOR r/m64, r64 opcode
  dest.add(encodeModRM(amDirect, int(b), int(a)))  # reg=source(b), rm=dest(a)

# reg-destination, memory-SOURCE forms (`OP reg, [mem]`): the `0x0B/0x23/0x33`
# opcodes (reg field = destination). Mirror `emitAdd(reg, mem)`; used when arkham
# folds a memory operand as the source of an `and`/`or`/`xor`.
proc emitAndMem*(dest: var Bytes; reg: Register; mem: MemoryOperand) =
  emitSegPrefix(dest, mem)
  var rex = RexPrefix(w: true)
  if needsRex(reg): rex.r = true
  if needsRex(mem.base): rex.b = true
  if mem.hasIndex and needsRex(mem.index): rex.x = true
  if rex.r or rex.b or rex.x or rex.w: dest.add(encodeRex(rex))
  dest.add(0x23)
  dest.emitMem(int(reg), mem)

proc emitOrMem*(dest: var Bytes; reg: Register; mem: MemoryOperand) =
  emitSegPrefix(dest, mem)
  var rex = RexPrefix(w: true)
  if needsRex(reg): rex.r = true
  if needsRex(mem.base): rex.b = true
  if mem.hasIndex and needsRex(mem.index): rex.x = true
  if rex.r or rex.b or rex.x or rex.w: dest.add(encodeRex(rex))
  dest.add(0x0B)
  dest.emitMem(int(reg), mem)

proc emitXorMem*(dest: var Bytes; reg: Register; mem: MemoryOperand) =
  emitSegPrefix(dest, mem)
  var rex = RexPrefix(w: true)
  if needsRex(reg): rex.r = true
  if needsRex(mem.base): rex.b = true
  if mem.hasIndex and needsRex(mem.index): rex.x = true
  if rex.r or rex.b or rex.x or rex.w: dest.add(encodeRex(rex))
  dest.add(0x33)
  dest.emitMem(int(reg), mem)

# Atomic arithmetic operations
proc emitAddAtomic(dest: var Bytes; a, b: Register) =
  ## Emit atomic ADD instruction: LOCK ADD a, b (atomic add)
  dest.emitLock()
  dest.emitAdd(a, b)

proc emitSubAtomic(dest: var Bytes; a, b: Register) =
  ## Emit atomic SUB instruction: LOCK SUB a, b (atomic subtract)
  dest.emitLock()
  dest.emitSub(a, b)

proc emitAndAtomic(dest: var Bytes; a, b: Register) =
  ## Emit atomic AND instruction: LOCK AND a, b (atomic and)
  dest.emitLock()
  dest.emitAnd(a, b)

proc emitOrAtomic(dest: var Bytes; a, b: Register) =
  ## Emit atomic OR instruction: LOCK OR a, b (atomic or)
  dest.emitLock()
  dest.emitOr(a, b)

proc emitXorAtomic(dest: var Bytes; a, b: Register) =
  ## Emit atomic XOR instruction: LOCK XOR a, b (atomic xor)
  dest.emitLock()
  dest.emitXor(a, b)

# Atomic increment and decrement
proc emitIncAtomic(dest: var Bytes; reg: Register) =
  ## Emit atomic INC instruction: LOCK INC reg (atomic increment)
  dest.emitLock()
  dest.emitInc(reg)

proc emitDecAtomic(dest: var Bytes; reg: Register) =
  ## Emit atomic DEC instruction: LOCK DEC reg (atomic decrement)
  dest.emitLock()
  dest.emitDec(reg)

# System instructions
proc emitSyscall*(dest: var Bytes) =
  ## Emit SYSCALL instruction
  dest.add(0x0F)
  dest.add(0x05)

# NOP instruction
proc emitNop*(dest: var Bytes) =
  ## Emit NOP instruction
  dest.add(0x90)

# REP MOVS string copy instructions
proc emitRepStosb*(dest: var Bytes) =
  ## F3 AA — rep stosb: fill rcx bytes at [rdi] with al.
  dest.add(0xF3); dest.add(0xAA)

proc emitRepStosq*(dest: var Bytes) =
  ## F3 REX.W AB — rep stosq: fill rcx qwords at [rdi] with rax.
  dest.add(0xF3); dest.add(0x48); dest.add(0xAB)

proc emitRepMovsb*(dest: var Bytes) =
  ## Emit REP MOVSB instruction
  dest.add(0xF3)
  dest.add(0xA4)

proc emitRepMovsw*(dest: var Bytes) =
  ## Emit REP MOVSW instruction
  dest.add(0xF3)
  dest.add(0x66)
  dest.add(0xA5)

proc emitRepMovsd*(dest: var Bytes) =
  ## Emit REP MOVSD instruction
  dest.add(0xF3)
  dest.add(0xA5)

proc emitRepMovsq*(dest: var Bytes) =
  ## Emit REP MOVSQ instruction
  dest.add(0xF3)
  dest.add(0x48)
  dest.add(0xA5)


proc emitLea*(dest: var Buffer; reg: Register; target: LabelId) =
  ## Emit LEA instruction: LEA reg, [RIP + target]
  let pos = dest.data.getCurrentPosition()
  dest.data.add(encodeRex(RexPrefix(w: true, r: needsRex(reg)))) # REX.W (+REX.R for r8–r15)
  dest.data.add(0x8D) # LEA opcode
  dest.data.add(encodeModRM(amIndirect, int(reg), 5)) # Mod=00, Reg=reg, RM=101 (RIP-rel)
  dest.data.addt32(0) # Placeholder
  dest.addReloc(pos, target, rkLea, 7)

proc emitSseLoadRipLabel*(dest: var Buffer; prefix, opcode: byte; reg: XmmRegister;
                          target: LabelId) =
  ## `[prefix] [REX.R] 0F <opcode> xmm, [RIP + target]` — a scalar float load
  ## from a pooled constant. It rides on the `rkLea` relocation, which patches a
  ## disp32 at `position + 3` measured from `position + 7`: anchoring the reloc
  ## one byte (the prefix) or two (prefix + REX) into the instruction lines both
  ## up exactly — `0F op modrm disp32` is the `48 8D modrm disp32` shape.
  let start = dest.data.getCurrentPosition()
  dest.data.add(prefix)
  var anchor = start + 1
  if int(reg) >= 8:
    dest.data.add(encodeRex(RexPrefix(r: true)))
    anchor = start + 2
  dest.data.add(0x0F); dest.data.add(opcode)
  dest.data.add(encodeModRM(amIndirect, int(reg) and 7, 5)) # Mod=00, RM=101 (RIP-rel)
  dest.data.addt32(0)
  dest.addReloc(anchor, target, rkLea, 7)

proc emitLeaRipPlaceholder*(dest: var Buffer; reg: Register): int =
  ## Emit `LEA reg, [RIP + disp32]` with a zero placeholder displacement and NO
  ## relocation; returns the instruction's start position. Used for a global whose
  ## target lives in another segment (.bss): the ELF writer patches the disp32
  ## once both segments' virtual addresses are known. The disp32 field is at
  ## `result + 3` and RIP points at `result + 7`.
  result = dest.data.getCurrentPosition()
  dest.data.add(encodeRex(RexPrefix(w: true, r: needsRex(reg)))) # REX.W (+REX.R for r8–r15)
  dest.data.add(0x8D) # LEA opcode
  dest.data.add(encodeModRM(amIndirect, int(reg), 5)) # Mod=00, Reg=reg, RM=101 (RIP-rel)
  dest.data.addt32(0) # placeholder disp32, patched in writeElf

proc emitAddRipPlaceholder*(dest: var Buffer; reg: Register): int =
  ## Emit `ADD reg, [RIP + disp32]` (64-bit), laid out like `emitLeaRipPlaceholder`
  ## — disp32 at `result + 3`, RIP at `result + 7` — so it is a `gvarSites` entry
  ## like any global access.
  result = dest.data.getCurrentPosition()
  dest.data.add(encodeRex(RexPrefix(w: true, r: needsRex(reg))))
  dest.data.add(0x03) # ADD r64, r/m64
  dest.data.add(encodeModRM(amIndirect, int(reg), 5))
  dest.data.addt32(0)

proc emitMovRipPlaceholder*(dest: var Buffer; reg: Register; bits: int;
                            signed, isLoad: bool): int =
  ## Emit `mov reg, [RIP + disp32]` (load) or `mov [RIP + disp32], reg` (store) with a
  ## zero placeholder displacement and NO relocation; returns the instruction's start
  ## position. The gvar-folding twin of `emitLeaRipPlaceholder`, patched by the very
  ## same `gvarSites` loop in `writeElf` — which writes the disp32 at `pos + 3` and
  ## computes it against `pos + 7`.
  ##
  ## So this MUST be exactly SEVEN bytes, and that is the whole reason for the shape
  ## below: a 32-bit access carries a REX prefix (0x40) it does not otherwise need, so
  ## that it is the same length as the 64-bit form. An 8-bit store fits the same way
  ## (`0x88` under the pad REX), and an 8-bit unsigned load fits WITHOUT a REX
  ## (`0F B6` movzx: two-byte opcode, no prefix — 7 bytes, but only for low
  ## registers, whose extension needs no REX.R/B; a signed 8-bit load would need
  ## `movsbq`'s REX.W and lands at 8). 16-bit accesses cannot be made to fit — an
  ## operand-size prefix lands at 8 — so the caller refuses those and the
  ## address-then-deref form covers them.
  result = dest.data.getCurrentPosition()
  if isLoad and bits == 8:
    # MOVZX r32, m8: no REX (the caller refuses high registers, whose REX
    # would make this 8 bytes) — disp32 still lands at +3, RIP at +7.
    dest.data.add(0x0F'u8)
    dest.data.add(0xB6'u8)
    dest.data.add(encodeModRM(amIndirect, int(reg), 5))
    dest.data.addt32(0)                         # placeholder disp32, patched in writeElf
    return
  var rex = RexPrefix(w: bits >= 64 or (isLoad and bits == 32 and signed))
  if needsRex(reg): rex.r = true
  dest.data.add(encodeRex(rex))                 # ALWAYS emitted: the 7-byte pad
  dest.data.add(
    if not isLoad: (if bits == 8: 0x88'u8 else: 0x89'u8) # MOV r/m8|r64, r
    elif bits == 32 and signed: 0x63'u8         # MOVSXD r64, r/m32
    else: 0x8B'u8)                              # MOV r, r/m
  dest.data.add(encodeModRM(amIndirect, int(reg), 5)) # Mod=00, RM=101 → RIP-relative
  dest.data.addt32(0)                           # placeholder disp32, patched in writeElf

proc emitIatCall*(dest: var Buffer; iatSlot: int) =
  ## Emit indirect call through IAT: CALL [rip+disp32] where disp32 points to IAT entry
  ## The displacement will be patched later when IAT address is known
  let pos = dest.data.getCurrentPosition()
  dest.data.add(0xFF)  # CALL opcode
  dest.data.add(0x15)  # ModRM: [rip+disp32]
  dest.data.addt32(0)  # Placeholder displacement
  # Use LabelId to store IAT slot index (will be converted to IAT RVA later)
  dest.addReloc(pos, LabelId(iatSlot), rkIatCall, 6)

proc emitLea*(dest: var Bytes; reg: Register; mem: MemoryOperand) =
  ## Emit LEA instruction: LEA reg, mem
  ##
  ## An address that is a bare base register with no index and no displacement is
  ## not an address computation at all — `lea reg, [base]` is `mov reg, base`, and
  ## the two forms differ in what they COST: a register-to-register `mov` is
  ## resolved at rename on every current core and never reaches an execution port,
  ## while `lea` always occupies one. It is the same number of instructions, so an
  ## instruction count cannot see the difference; the wall clock can. (No FS
  ## override here: `fs:[0+off]` is a real address, and it always carries a
  ## displacement anyway.)
  if not mem.hasIndex and mem.displacement == 0 and mem.seg == segNone:
    if reg != mem.base: emitMov(dest, reg, mem.base)
    return
  emitSegPrefix(dest, mem)
  var rex = RexPrefix(w: true)
  if needsRex(reg): rex.r = true
  if needsRex(mem.base): rex.b = true
  if mem.hasIndex and needsRex(mem.index): rex.x = true

  if rex.r or rex.b or rex.x or rex.w:
    dest.add(encodeRex(rex))

  dest.add(0x8D) # LEA r64, m
  dest.emitMem(int(reg), mem)
