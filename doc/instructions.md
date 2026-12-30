# `nifasm` tag vocabulary

The complete tag set of the asm-NIF dialect `nifasm` reads: types, declarations,
addressing-mode expressions, registers, flags, and every machine instruction of
every target. See [nifasm.md](nifasm.md) for what the language *means*; this is
the authoritative list of what exists.

The `Enums` column names the Nim enums a tag becomes a member of, and thereby
which target it belongs to: `X64Inst` (x86-64), `A64Inst` (AArch64), `MInst`
(Thumb-2 / Cortex-M), `RvInst` (RV32IMAFD, plus the opt-in Zbb rows `cpop`,
`clz` and `ctz` and the 32-bit `rev`),
`AvrInst` (AVR / avr5), or several of them for the cross-target vocabulary. This table is the input to
`tools/gen_instructions.nim`, which generates `src/nifasm/core/tags.nim` (the tag
ids) and `src/nifasm/core/model.nim` (the enums). Both are generated — edit this file, not
them, and regenerate from the repository root:

```sh
nim c tools/gen_instructions.nim && ./tools/gen_instructions doc/instructions.md
```

## RV32 and the tags it does not have

RV32 mints no register spellings and, apart from the opt-in `(cpop …)` and
`(ctz …)`, no mnemonics: every shared `RvInst` and `RvReg` member above comes from a row that
already named another target. That is not thrift, it is the property that makes
the target cheap to add — a row gaining a *second* enum keeps its position in
`genTags`' ordering, so the whole table's tag ids are unmoved by this target's
existence. `(cpop …)` and `(ctz …)` are the RV32-only rows, which is why they
live at the end of the late block.

The register file is AArch64's, reinterpreted. `(x0)`..`(x30)` are RISC-V's
`x0`..`x30`, `(sp)` is `x2`, and `x31` is simply not mapped — 31 slots already
exceed what the allocator asks for, and the abstract `Reg` enum stops at `R30`.
The FP file is `(d0)`..`(d31)` and `(s0)`..`(s31)`, the same double/single views
of one register that AArch64 spells, and therefore the spelling `AsmBuf.freg`
already emits from a width. Deliberately **not** RISC-V's ABI names: `s0`..`s11`
are integer saved registers there, and one tag meaning two different register
*files* is a worse hazard than one meaning two machines.

`(cpop D S)`, `(ctz D S)` and the shared `(clz D S N)` / `(rev D S N)` rows are
gated: the default `embedded/riscv32` target is RV32IMAFD, and Arkham selects
the native instructions only when `--cpuExtension:zbb` says the target has
Zbb. Baseline RV32 uses the software fallbacks for the `__builtin_*` forms;
the assembler rows themselves are still opt-in Zbb encodings. The
rows still outstanding each wait on a decision the encoder has to make first
rather than on transcription. (Written as a list
and not as a table because `gen_instructions` reads *every* line beginning with
`|` as a tag row — a second table anywhere in this file is parsed as vocabulary.)

* **`(gload …)`, `(gstore …)`** — whether a global's address folds into the access
  that uses it. RISC-V spells the fold as an `auipc` carrying `%pcrel_hi` plus a
  load carrying `%pcrel_lo` *of a label pointing back at that `auipc`*, a
  relocation pairing nothing here does yet. Until then `PcRelGlobalFold` is
  absent and `(adr)` + `(ldr)` covers it.
* **`(ldar …)`, `(stlr …)`** — a plain load or store plus a `(dmb)` covers both,
  so RV32 needs no row of its own. (`(ldaxr …)`/`(stlxr …)` were the other half of
  this question and are answered: RV32 mints `(lrw …)`/`(scw …)` rather than
  reusing them, because a second enum on an `A64Inst`-only row lifts it out of the
  late block and shifts every shared id after it.)
* **`(rbit …)`** — Zbb, still outstanding: RV32I has no encoding for it, so
  this is a question about the baseline ISA rather than about a spelling.
  `(rev …)` is that same question answered: its shared row now names `RvInst`
  at 32 bits only, emitted only with `--cpuExtension:zbb` (the C builtin has
  a software fallback on the baseline), and `(ctz …)` joins `(cpop …)` as an
  RV32-only row at the end of the table.
* **`(csellt …)` and the `csel*`/`cset*` family** — Zicond, also absent from the
  baseline. So `CondSelect` stays absent and a select lowers to the branch
  diamond Cortex-M already ships on.
* **`(tailcall …)`, `(popframe)`** — deferred rather than blocked: `TailCall` is
  off for the first landing.
* **`(clrex)`** — RV32 has no counterpart; a reservation is broken implicitly, so
  the compare-exchange failure path simply omits it.

| Tag                    | Enums                       |   Description |
|------------------------|-----------------------------|---------------|
| `(bool)`               | NifasmType                  | boolean type |
| `(nil)`                | NifasmType                  | nil: the null-pointer value/type, compatible with any pointer |
| `(i N)`                | NifasmType                  | signed integer type of N bits |
| `(u N)`                | NifasmType                  | unsigned integer type of N bits |
| `(f N)`                | NifasmType                  | float type of N bits |
| `(ptr T)`              | NifasmType                  | pointer to single element |
| `(aptr T)`             | NifasmType                  | pointer to array of elements |
| `(array T N)`          | NifasmType                  | array type |
| `(type D ...)`         | NifasmDecl                  | type declaration |
| `(object ...)`         | NifasmType                  | object type definition |
| `(union ...)`          | NifasmType                  | union type definition |
| `(fld D T)`            | NifasmType                  | field definition |
| `(packed)`             | NifasmType                  | first child of an `(object ...)` / `(union ...)`: lay it out with NO padding — every field at the running byte sum, alignment 1, no tail padding. The C `__attribute__((packed))` / Nim `{.packed.}` layout. Absent means natural alignment |
| `(proc D ...)`         | NifasmDecl                  | proc declaration |
| `(params ...)`         | NifasmDecl                  | parameters block |
| `(param D L T)`        | NifasmDecl                  | parameter declaration |
| `(result D L T)`       | NifasmDecl                  | result value declaration |
| `(clobber ...)`        | NifasmDecl                  | clobbered registers list |
| `(var D L T)`          | NifasmDecl                  | variable declaration; a register `L` binds it, killing that register's prior tenant |
| `(layout ...)`         | NifasmDecl                  | Cortex-M: the board's memory layout, as arkham read it out of the `--layout:` file and forwarded. Children are the `flash`/`sram`/`stacks`/`heap`/`noinit`/`core` rows below. There is no row saying which region a section lives in: code and constants go where the image is, mutable storage goes where nothing is, and a row restating that would only be a chance to write it wrong. Supersedes the memory-map command-line flags |
| `(flash ...)`          | NifasmDecl                  | Cortex-M: the region the IMAGE SHIPS IN — code, constants, and the initializer image for globals — as a `(startAddress …)` and one size row. Named for the part rather than for a permission: whether the silicon is writable is beside the point (MPS2's region at 0 is ZBT SRAM), what matters is that its contents survive reset |
| `(sram ...)`           | NifasmDecl                  | Cortex-M: the region that holds NOTHING at reset — globals, stacks, heap — as a `(startAddress …)` and one size row. Everything in it is established by the startup code |
| `(startAddress N)`     | NifasmExpr                  | Cortex-M: a region's, or a peripheral's, first address. Spelled out rather than `origin` because a layout row holds two numbers and the reader should not have to remember which is which |
| `(bytes N)`            | NifasmExpr                  | Cortex-M: a size in bytes. NIF has no `4K` literal, so a size is a TAGGED quantity and the unit is never guessed from the number |
| `(kilobytes N)`        | NifasmExpr                  | Cortex-M: a size, times 1024 |
| `(megabytes N)`        | NifasmExpr                  | Cortex-M: a size, times 1024*1024 |
| `(stacks ...)`         | NifasmDecl                  | Cortex-M: the per-thread stack slots, in `sram` — a `(slots N)`, one size row for the SLOT, and a `(tvar …)`. The slot size must be a power of two: a thread reaches its own thread-locals by masking SP with it |
| `(slots N)`            | NifasmExpr                  | Cortex-M: how many stack slots the region holds |
| `(heap ...)`           | NifasmDecl                  | Cortex-M: the heap, in `sram` — one size row. This is what the allocator gets pages from; there is no array in the globals standing in for it |
| `(noinit ...)`         | NifasmDecl                  | Cortex-M: bytes at the TOP of `sram` that the startup code neither copies into nor zeroes — one size row. Everything else in `sram` is established at reset, which is exactly what a reboot counter or a crash record must NOT be: it is written by the run that failed and read by the run after it. Survives a WARM reset only; a part with battery-backed SRAM keeps its contents across power loss too, and that is a different guarantee |
| `(core N)`             | NifasmDecl                  | Cortex-M: which stack slot THIS image boots on. One image per core, so the number is a constant the author knows and not something read from a CPUID register — M-profile has no architectural core id |
| `(interrupts ...)`     | NifasmDecl                  | Cortex-M: the interrupt table, as `(irq N S)` children — handler `S` occupies architectural table slot `N`. Slots the module does not name stay zero. Slots 0 and 1 are the image writer's (initial MSP, reset) and may not appear |
| `(irq N S)`            | NifasmDecl                  | Cortex-M: one interrupt-table entry — slot number, then the handler symbol. Its address is baked with the Thumb bit, like every other code address on this target |
| `(arch x64/arm64)`     | NifasmDecl                  | architecture pragma: `x64`, `linux_arm64`, `arm64`, `win_x64`, `win_arm64`, `cortex_m`, `riscv32` |
| `(s)`                  | X64Flag                 | stack slot location tag |
| `(align N)`            | NifasmExpr                  | stack-slot alignment annotation (child of `(s)`) |
| `(ssize)` / `(ssize N)` | NifasmExpr                 | stack size expression; the optional `N` adds N bytes at THIS site only (the prologue folds its 16-alignment pad in) |
| `(csize)`              | NifasmExpr                  | call stack size expression |
| `(dataload)`           | NifasmExpr                  | Cortex-M: flash address the `.data` initializer image is loaded from |
| `(datavma)`            | NifasmExpr                  | Cortex-M: SRAM address `.data` occupies at run time |
| `(datasize)`           | NifasmExpr                  | Cortex-M: bytes to copy from `(dataload)` to `(datavma)` |
| `(heapstart)`          | NifasmExpr                  | Cortex-M: the address of the heap the board layout reserved. A link-time constant the runtime cannot compute — a firmware image has no OS to ask for pages |
| `(heapsize)`           | NifasmExpr                  | Cortex-M: how many bytes of it there are |
| `(noinitstart)`        | NifasmExpr                  | Cortex-M: the address of the region the board layout kept back from the startup code. A link-time constant for the same reason `(heapstart)` is: only the image writer knows where it landed |
| `(noinitsize)`         | NifasmExpr                  | Cortex-M: how many bytes of it there are |
| `(bsssize)`            | NifasmExpr                  | Cortex-M: bytes to zero immediately above `(datavma)` + `(datasize)` |
| `(arg S)`              | NifasmExpr                  | argument reference in prepare block |
| `(res S)`              | NifasmExpr                  | result reference in prepare block |
| `(lo S)`               | NifasmExpr | AVR: the LOW 8-bit half of a value bound to a register pair. Every ALU instruction on this machine works on one half, so a 16-bit add is `(add (lo d) (lo s))` then `(adc (hi d) (hi s))` — naming the halves is what lets that be written without spelling a raw register, which the binding table rejects for exactly the reason it exists |
| `(hi S)`               | NifasmExpr | AVR: the HIGH half of a pair-bound value. See `(lo S)` |
| `(prepare S ...)`      | X64Inst, A64Inst, MInst, RvInst, AvrInst | prepare block for function call |
| `(mov D S)`            | X64Inst, A64Inst, MInst, RvInst, AvrInst | move instruction |
| `(lea D S)`            | X64Inst, A64Inst, MInst, RvInst, AvrInst | load effective address |
| `(movzx D S N)`        | X64Inst                  | D = the low `N` bits of S, ZERO-extended into the full 64-bit D (`N` is 8, 16 or 32) |
| `(movsx D S N)`        | X64Inst                  | D = the low `N` bits of S, SIGN-extended into the full 64-bit D (`N` is 8, 16 or 32) |
| `(movapd D S)`         | X64Inst                  | move aligned packed double |
| `(movsd D S)`          | X64Inst                  | move scalar double |
| `(movdqu D S)`         | X64Inst                  | move unaligned 128 bits (xmm/mem both sides; the access is inherently 16 bytes — the mem operand's scalar type is not consulted, matching the hardware) |
| `(add D S)`            | X64Inst, A64Inst, MInst, RvInst, AvrInst | add instruction |
| `(sub D S)`            | X64Inst, A64Inst, MInst, RvInst, AvrInst | subtract instruction |
| `(mul S)`              | X64Inst, A64Inst, MInst, RvInst | unsigned multiply |
| `(imul D S)`           | X64Inst                  | signed multiply |
| `(imullea D S K)`      | X64Inst                  | D = S * K for K in {3, 5, 9}, encoded as `lea D, [S + S*(K-1)]`: a multiply by a small constant spelled as such, so the checker need not admit an `(at …)` whose base and index are the same register. Like `lea`, it defines D, may name a different register than S, and leaves the flags alone (no overflow test can follow it) |
| `(div D S R)`          | X64Inst                  | unsigned divide |
| `(idiv D S R)`         | X64Inst                  | signed divide |
| `(sdiv D S)`           | A64Inst, MInst, RvInst | signed divide |
| `(udiv D S)`           | A64Inst, MInst, RvInst | unsigned divide |
| `(smulh D S)`          | A64Inst                  | signed multiply high (top 64 bits of D*S) |
| `(umulh D S)`          | A64Inst                  | unsigned multiply high (top 64 bits of D*S) |
| `(umulh3 D A B)`       | A64Inst                  | 3-operand unsigned multiply high: D = the top 64 bits of A*B |
| `(add3 D A B)`         | A64Inst, MInst, RvInst | 3-operand add (D = A + B) |
| `(sub3 D A B)`         | A64Inst, MInst, RvInst | 3-operand subtract (D = A - B) |
| `(mul3 D A B)`         | A64Inst, MInst, RvInst | 3-operand multiply (D = A * B) |
| `(sltu D A B)`         | RvInst                 | set less than, unsigned: D = 1 if A < B, else 0 |
| `(mulhu D A B)`        | RvInst                 | multiply high, unsigned: D = the top 32 bits of A * B |
| `(and3 D A B)`         | A64Inst, MInst, RvInst | 3-operand bitwise and (D = A and B) |
| `(orr3 D A B)`         | A64Inst, MInst, RvInst | 3-operand bitwise or (D = A or B) |
| `(eor3 D A B)`         | A64Inst, MInst, RvInst | 3-operand bitwise xor (D = A xor B) |
| `(lsl3 D A B)`         | A64Inst, MInst, RvInst | 3-operand logical shift left (D = A shl B) |
| `(lsr3 D A B)`         | A64Inst, MInst, RvInst | 3-operand logical shift right (D = A shr B) |
| `(asr3 D A B)`         | A64Inst, MInst, RvInst | 3-operand arithmetic shift right (D = A sar B) |
| `(addw D S)`           | A64Inst, MInst, RvInst | 32-bit add (W-form, result zero-extended) |
| `(subw D S)`           | A64Inst, MInst, RvInst | 32-bit subtract (W-form, result zero-extended) |
| `(mulw D S)`           | A64Inst, MInst, RvInst | 32-bit multiply (W-form, result zero-extended) |
| `(addw3 D A B)`        | A64Inst, MInst, RvInst | 32-bit 3-operand add (D = A + B, W-form) |
| `(subw3 D A B)`        | A64Inst, MInst, RvInst | 32-bit 3-operand subtract (D = A - B, W-form) |
| `(mulw3 D A B)`        | A64Inst, MInst, RvInst | 32-bit 3-operand multiply (D = A * B, W-form) |
| `(madd D A B)`         | A64Inst, MInst              | 3-operand multiply-add (D = D + A * B) |
| `(msub D A B)`         | A64Inst, MInst              | 3-operand multiply-subtract (D = D - A * B) |
| `(maddw D A B)`        | A64Inst                     | 32-bit 3-operand multiply-add (D = D + A * B, W-form) |
| `(msubw D A B)`        | A64Inst                     | 32-bit 3-operand multiply-subtract (D = D - A * B, W-form) |
| `(gload D S)`          | X64Inst, A64Inst, MInst | load scalar from global S with the address folded into the access: AArch64 `adrp` + folded `ldr` (drops the address `add`), x86-64 a RIP-relative `mov` (drops the `lea`). x86-64 folds only a 4- or 8-byte integer/pointer global, so that the instruction is exactly the 7 bytes the gvar patcher assumes |
| `(gstore D S)`         | X64Inst, A64Inst, MInst | store scalar D to global S with the address folded into the access: AArch64 `adrp` + folded `str`, x86-64 a RIP-relative `mov`. Same 4-or-8-byte restriction as `(gload …)` |
| `(gpbase R)`           | A64Inst                  | data-base register for the rest of the proc: `adrp`+`add` R = start of the global data image; every later `(gload …)`, `(gstore …)` and `(adr …)` of a global whose offset fits becomes ONE `[R, #off]` access. R must be callee-saved and untouched until the proc ends |
| `(addsd D S)`          | X64Inst                  | add scalar double |
| `(subsd D S)`          | X64Inst                  | subtract scalar double |
| `(mulsd D S)`          | X64Inst                  | multiply scalar double |
| `(divsd D S)`          | X64Inst                  | divide scalar double |
| `(movss D S)`          | X64Inst                  | move scalar single |
| `(addss D S)`          | X64Inst                  | add scalar single |
| `(subss D S)`          | X64Inst                  | subtract scalar single |
| `(mulss D S)`          | X64Inst                  | multiply scalar single |
| `(divss D S)`          | X64Inst                  | divide scalar single |
| `(cvtsi2sd D S)`       | X64Inst                  | int -> scalar double convert |
| `(cvtsi2ss D S)`       | X64Inst                  | int -> scalar single convert |
| `(cvttsd2si D S)`      | X64Inst                  | scalar double -> int convert (truncating) |
| `(cvttss2si D S)`      | X64Inst                  | scalar single -> int convert (truncating) |
| `(cvtsd2ss D S)`       | X64Inst                  | scalar double -> scalar single convert |
| `(cvtss2sd D S)`       | X64Inst                  | scalar single -> scalar double convert |
| `(sqrtsd D S)`         | X64Inst                  | scalar double square root (D = sqrt(S)), correctly rounded |
| `(sqrtss D S)`         | X64Inst                  | scalar single square root (D = sqrt(S)), correctly rounded |
| `(roundsd D S N)`      | X64Inst                  | SSE4.1 scalar double round to integral (D = round(S)); immediate N is the mode: 9 floor, 10 ceil, 11 trunc (bit 3 suppresses the inexact exception) |
| `(roundss D S N)`      | X64Inst                  | SSE4.1 scalar single round to integral, immediate mode as `roundsd` |
| `(comisd D S)`         | X64Inst                  | compare scalar double, set EFLAGS |
| `(comiss D S)`         | X64Inst                  | compare scalar single, set EFLAGS |
| `(movfq D S)`          | X64Inst                  | move 64 bits between gpr and xmm; `(movfq (xmmD) (xmmS))` is SSE `movq xmm,xmm` — D.lo = S.lo with D's high lane ZEROED (gcc's lane sanitizer before packed ops) |
| `(movfd D S)`          | X64Inst                  | move 32 bits between gpr and xmm |
| `(and D S)`            | X64Inst, A64Inst, MInst, RvInst, AvrInst | bitwise and |
| `(or D S)`             | X64Inst, AvrInst | bitwise or |
| `(orr D S)`            | A64Inst, MInst, RvInst | bitwise or |
| `(xor D S)`            | X64Inst, AvrInst | bitwise xor |
| `(eor D S)`            | A64Inst, MInst, RvInst | bitwise xor |
| `(shl D S)`            | X64Inst                  | shift left |
| `(lsl D S)`            | A64Inst, MInst, RvInst | logical shift left |
| `(shr D S)`            | X64Inst                  | shift right |
| `(lsr D S)`            | A64Inst, MInst, RvInst | logical shift right |
| `(sal D S)`            | X64Inst                  | shift arithmetic left |
| `(sar D S)`            | X64Inst                  | shift arithmetic right |
| `(asr D S)`            | A64Inst, MInst, RvInst | arithmetic shift right |
| `(inc O)`              | X64Inst, AvrInst | increment |
| `(dec O)`              | X64Inst, AvrInst | decrement |
| `(neg O)`              | X64Inst, A64Inst, MInst, RvInst, AvrInst | negate |
| `(not O)`              | X64Inst, AvrInst | bitwise not |
| `(rol D S)`            | X64Inst                  | rotate left |
| `(ror D S)`            | X64Inst                  | rotate right |
| `(ror3 D A B)`         | A64Inst                  | 3-operand 64-bit rotate right: D = A rotated right by B (an immediate 0..63, `extr`, or a register, `rorv`) |
| `(rorw3 D A B)`        | A64Inst                  | 32-bit 3-operand rotate right (W-form, result zero-extended): an immediate 0..31 or a register |
| `(rcl D S)`            | X64Inst                  | rotate left through carry |
| `(rcr D S)`            | X64Inst                  | rotate right through carry |
| `(bsf D S)`            | X64Inst                  | bit scan forward |
| `(bsr D S)`            | X64Inst                  | bit scan reverse |
| `(bt D S)`             | X64Inst                  | bit test |
| `(bts D S)`            | X64Inst                  | bit test and set |
| `(btr D S)`            | X64Inst                  | bit test and reset |
| `(btc D S)`            | X64Inst                  | bit test and complement |
| `(cmp D S)`            | X64Inst, A64Inst, MInst, RvInst, AvrInst | compare |
| `(test D S)`           | X64Inst                  | test |
| `(sete D)`             | X64Inst                  | set byte if equal |
| `(setz D)`             | X64Inst                  | set byte if zero |
| `(setne D)`            | X64Inst                  | set byte if not equal |
| `(setnz D)`            | X64Inst                  | set byte if not zero |
| `(seta D)`             | X64Inst                  | set byte if above |
| `(setnbe D)`           | X64Inst                  | set byte if not below or equal |
| `(setae D)`            | X64Inst                  | set byte if above or equal |
| `(setnb D)`            | X64Inst                  | set byte if not below |
| `(setnc D)`            | X64Inst                  | set byte if not carry |
| `(setb D)`             | X64Inst                  | set byte if below |
| `(setnae D)`           | X64Inst                  | set byte if not above or equal |
| `(setc D)`             | X64Inst                  | set byte if carry |
| `(setbe D)`            | X64Inst                  | set byte if below or equal |
| `(setna D)`            | X64Inst                  | set byte if not above |
| `(setg D)`             | X64Inst                  | set byte if greater |
| `(setnle D)`           | X64Inst                  | set byte if not less or equal |
| `(setge D)`            | X64Inst                  | set byte if greater or equal |
| `(setnl D)`            | X64Inst                  | set byte if not less |
| `(setl D)`             | X64Inst                  | set byte if less |
| `(setnge D)`           | X64Inst                  | set byte if not greater or equal |
| `(setle D)`            | X64Inst                  | set byte if less or equal |
| `(setng D)`            | X64Inst                  | set byte if not greater |
| `(seto D)`             | X64Inst                  | set byte if overflow |
| `(sets D)`             | X64Inst                  | set byte if sign |
| `(setp D)`             | X64Inst                  | set byte if parity |
| `(cmove D S)`          | X64Inst                  | conditional move if equal |
| `(cmovz D S)`          | X64Inst                  | conditional move if zero |
| `(cmovne D S)`         | X64Inst                  | conditional move if not equal |
| `(cmovnz D S)`         | X64Inst                  | conditional move if not zero |
| `(cmova D S)`          | X64Inst                  | conditional move if above |
| `(cmovnbe D S)`        | X64Inst                  | conditional move if not below or equal |
| `(cmovae D S)`         | X64Inst                  | conditional move if above or equal |
| `(cmovnb D S)`         | X64Inst                  | conditional move if not below |
| `(cmovnc D S)`         | X64Inst                  | conditional move if not carry |
| `(cmovb D S)`          | X64Inst                  | conditional move if below |
| `(cmovnae D S)`        | X64Inst                  | conditional move if not above or equal |
| `(cmovc D S)`          | X64Inst                  | conditional move if carry |
| `(cmovbe D S)`         | X64Inst                  | conditional move if below or equal |
| `(cmovna D S)`         | X64Inst                  | conditional move if not above |
| `(cmovg D S)`          | X64Inst                  | conditional move if greater |
| `(cmovnle D S)`        | X64Inst                  | conditional move if not less or equal |
| `(cmovge D S)`         | X64Inst                  | conditional move if greater or equal |
| `(cmovnl D S)`         | X64Inst                  | conditional move if not less |
| `(cmovl D S)`          | X64Inst                  | conditional move if less |
| `(cmovnge D S)`        | X64Inst                  | conditional move if not greater or equal |
| `(cmovle D S)`         | X64Inst                  | conditional move if less or equal |
| `(cmovng D S)`         | X64Inst                  | conditional move if not greater |
| `(cmovo D S)`          | X64Inst                  | conditional move if overflow |
| `(cmovno D S)`         | X64Inst                  | conditional move if not overflow |
| `(cmovs D S)`          | X64Inst                  | conditional move if sign |
| `(cmovns D S)`         | X64Inst                  | conditional move if not sign |
| `(cmovp D S)`          | X64Inst                  | conditional move if parity |
| `(cmovnp D S)`         | X64Inst                  | conditional move if not parity |
| `(cmovpe D S)`         | X64Inst                  | conditional move if parity even (alias for p) |
| `(cmovpo D S)`         | X64Inst                  | conditional move if parity odd (alias for np) |
| `(jmp L)`              | X64Inst, AvrInst | unconditional jump |
| `(je L)`               | X64Inst                  | jump if equal |
| `(jz L)`               | X64Inst                  | jump if zero |
| `(jne L)`              | X64Inst                  | jump if not equal |
| `(jnz L)`              | X64Inst                  | jump if not zero |
| `(jg L)`               | X64Inst                  | jump if greater |
| `(jng L)`              | X64Inst                  | jump if not greater |
| `(jge L)`              | X64Inst                  | jump if greater or equal |
| `(jnge L)`             | X64Inst                  | jump if not greater or equal |
| `(ja L)`               | X64Inst                  | jump if above |
| `(jna L)`              | X64Inst                  | jump if not above |
| `(jae L)`              | X64Inst                  | jump if above or equal |
| `(jnae L)`             | X64Inst                  | jump if not above or equal |
| `(jl L)`               | X64Inst                  | jump if less |
| `(jle L)`              | X64Inst                  | jump if less or equal |
| `(jb L)`               | X64Inst                  | jump if below |
| `(jbe L)`              | X64Inst                  | jump if below or equal |
| `(jo L)`               | X64Inst                  | jump if overflow |
| `(jno L)`              | X64Inst                  | jump if not overflow |
| `(jp L)`               | X64Inst                  | jump if parity (unordered float compare) |
| `(call T ...)`         | X64Inst, A64Inst, MInst, RvInst, AvrInst | function call marker inside prepare |
| `(extcall)`            | X64Inst, A64Inst, MInst, RvInst, AvrInst | external call marker inside prepare |
| `(tailcall T ...)`     | X64Inst, A64Inst         | tail-call marker inside prepare: branch/jmp, no return address pushed |
| `(popframe)`           | X64Inst, A64Inst         | undo this proc's prologue (frame sub + saved registers) |
| `(iat S)`              | X64Inst                  | indirect call through IAT (Import Address Table) |
| `(ret)`                | X64Inst, A64Inst, MInst, RvInst, AvrInst | return instruction |
| `(push O)`             | X64Inst, AvrInst | push to stack |
| `(pop O)`              | X64Inst, AvrInst | pop from stack |
| `(nop)`                | X64Inst, A64Inst, MInst, RvInst, AvrInst | no operation |
| `(syscall)`            | X64Inst                  | system call |
| `(svc N)`              | A64Inst                  | supervisor call (system call) |
| `(adr D L)`            | A64Inst, MInst, RvInst, AvrInst | load address of label |
| `(ldr D S)`            | A64Inst, MInst, RvInst | load register |
| `(str D S)`            | A64Inst, MInst, RvInst | store register |
| `(stp D1 D2 S)`        | A64Inst                  | store pair |
| `(ldp D1 D2 S)`        | A64Inst                  | load pair |
| `(b L)`                | A64Inst, MInst, RvInst, AvrInst | branch (unconditional jump) |
| `(bl L)`               | A64Inst, MInst, RvInst, AvrInst | branch with link (function call) |
| `(beq L)`              | A64Inst, MInst, RvInst, AvrInst | branch if equal |
| `(bne L)`              | A64Inst, MInst, RvInst, AvrInst | branch if not equal |
| `(blt L)`              | A64Inst, MInst, RvInst, AvrInst | branch if less than (signed) |
| `(ble L)`              | A64Inst, MInst, RvInst, AvrInst | branch if less or equal (signed) |
| `(bgt L)`              | A64Inst, MInst, RvInst, AvrInst | branch if greater than (signed) |
| `(bge L)`              | A64Inst, MInst, RvInst, AvrInst | branch if greater or equal (signed) |
| `(blo L)`              | A64Inst, MInst, RvInst, AvrInst | branch if lower (unsigned <) |
| `(bls L)`              | A64Inst, MInst, RvInst, AvrInst | branch if lower or same (unsigned <=) |
| `(bhi L)`              | A64Inst, MInst, RvInst, AvrInst | branch if higher (unsigned >) |
| `(bhs L)`              | A64Inst, MInst, RvInst, AvrInst | branch if higher or same (unsigned >=) |
| `(cbz S L)`            | A64Inst, MInst, RvInst | branch to L if S is zero (no flags read) |
| `(cbnz S L)`           | A64Inst, MInst, RvInst | branch to L if S is non-zero (no flags read) |
| `(cseleq D S1 S2)`     | A64Inst                  | conditional select: D = if equal then S1 else S2 |
| `(cselne D S1 S2)`     | A64Inst                  | conditional select: D = if not equal then S1 else S2 |
| `(csellt D S1 S2)`     | A64Inst, MInst | conditional select: D = if less than (signed) then S1 else S2 |
| `(cselle D S1 S2)`     | A64Inst                  | conditional select: D = if less or equal (signed) then S1 else S2 |
| `(fcseleq D S1 S2)`    | A64Inst                  | fp conditional select: D = if equal (from `fcmp`) then S1 else S2 (`fcsel Dd, S1n, S2m, eq`) |
| `(fcselne D S1 S2)`    | A64Inst                  | fp conditional select: D = if not equal then S1 else S2 |
| `(fcsellt D S1 S2)`    | A64Inst                  | fp conditional select: D = if less than then S1 else S2 |
| `(fcselle D S1 S2)`    | A64Inst                  | fp conditional select: D = if less or equal then S1 else S2 |
| `(cselgt D S1 S2)`     | A64Inst                  | conditional select: D = if greater than (signed) then S1 else S2 |
| `(cselge D S1 S2)`     | A64Inst                  | conditional select: D = if greater or equal (signed) then S1 else S2 |
| `(csello D S1 S2)`     | A64Inst                  | conditional select: D = if lower (unsigned <) then S1 else S2 |
| `(csells D S1 S2)`     | A64Inst                  | conditional select: D = if lower or same (unsigned <=) then S1 else S2 |
| `(cselhi D S1 S2)`     | A64Inst                  | conditional select: D = if higher (unsigned >) then S1 else S2 |
| `(cselhs D S1 S2)`     | A64Inst                  | conditional select: D = if higher or same (unsigned >=) then S1 else S2 |
| `(cseteq D)`           | A64Inst                  | conditional set: D = if equal then 1 else 0 |
| `(csetne D)`           | A64Inst                  | conditional set: D = if not equal then 1 else 0 |
| `(csetlt D)`           | A64Inst                  | conditional set: D = if less than (signed) then 1 else 0 |
| `(csetle D)`           | A64Inst                  | conditional set: D = if less or equal (signed) then 1 else 0 |
| `(csetgt D)`           | A64Inst                  | conditional set: D = if greater than (signed) then 1 else 0 |
| `(csetge D)`           | A64Inst                  | conditional set: D = if greater or equal (signed) then 1 else 0 |
| `(csetlo D)`           | A64Inst                  | conditional set: D = if lower (unsigned <) then 1 else 0 |
| `(csetls D)`           | A64Inst                  | conditional set: D = if lower or same (unsigned <=) then 1 else 0 |
| `(csethi D)`           | A64Inst                  | conditional set: D = if higher (unsigned >) then 1 else 0 |
| `(cseths D)`           | A64Inst                  | conditional set: D = if higher or same (unsigned >=) then 1 else 0 |
| `(lab L)`              | X64Inst, A64Inst, MInst, RvInst, AvrInst | label definition |
| `(ite ...)`            | X64Inst, A64Inst, MInst, RvInst, AvrInst | if-then-else structure |
| `(loop ...)`           | X64Inst, A64Inst, MInst, RvInst, AvrInst | loop structure |
| `(stmts ...)`          | X64Inst, A64Inst, MInst, RvInst, AvrInst | statement block |
| `(cfvar D)`            | NifasmDecl                  | control flow variable declaration |
| `(jtrue ...)`          | X64Inst, A64Inst, MInst, RvInst, AvrInst | set control flow variable(s) to true |
| `(dot B F)`            | NifasmExpr                  | field access |
| `(at B I)`             | NifasmExpr                  | array index |
| `(mem ...)`            | NifasmExpr                  | memory reference: `(mem base)`, `(mem base disp)`, `(mem base index scale [disp])` (base/index are raw registers or register-homed locals/params), or the no-base scaled form `(mem 0 index scale [disp])` = `[index*scale + disp]` (x64: SIB base=101; the literal `0` base is unambiguous since a real base is never an immediate) |
| `(rodata L S)`         | NifasmDecl                  | read-only data (string/bytes) |
| `(gvar D L T)`         | NifasmDecl                  | global variable |
| `(tvar D L T)`; `(tvar SIZE)` | NifasmDecl, NifasmExpr | thread local variable. ONE tag, two readings, because both say the same thing at different scales: as a declaration it is one thread-local, and inside a Cortex-M `(stacks …)` it is the bytes reserved for ALL of them at the top of every stack slot, just below where SP starts. On x86-64 every module's thread-locals share one block reached through FS, and **offset 0 of that block is reserved**: it holds the block's own address (`arkham.tls.self.0`). x86-64 can load through FS but cannot `lea` against it, so `&threadvar` is compiled as `FS:[0] + offset` — the same slot, and the same reason, as the psABI's TCB pointer. Whoever creates a thread fills it; the entry stub fills the main thread's |
| `(imp S)`              | NifasmDecl                  | import dynamic library |
| `(extproc D S)`        | NifasmDecl                  | external proc from imported library |
| `(syproc D ...)`       | NifasmDecl                  | system-call proc declaration (proctype + clobbers + number) |
| `(kill S)`             | X64Inst, A64Inst, MInst, RvInst, AvrInst | kill variable |
| `(cast T E)`         | NifasmExpr                  | type cast; over a memory operand it retypes (and thereby sizes) the access; over a REGISTER operand of an x64 ALU instruction (add/sub/and/or/xor/cmp/test/shl/shr/sar/neg/not) an explicit sub-width int type (8/16/32 bits) sizes the OPERATION: 32-bit zero-extends the destination, 8/16-bit preserve its upper bits, flags and shift-count masking follow the width. Never inferred from a symbol's declared type, and `mov` still rejects a cast register destination |
| `(reloc O S)`          | NifasmExpr                  | rodata relocation: bake symbol S's address at byte offset O |
| `(lock I)`             | X64Inst                  | atomic lock prefix |
| `(xchg D S)`           | X64Inst                  | atomic exchange |
| `(cmpxchg D S)`        | X64Inst                  | atomic compare and exchange |
| `(xadd D S)`           | X64Inst                  | atomic exchange and add |
| `(cmpxchg8b D)`        | X64Inst                  | atomic compare and exchange 8 bytes |
| `(mfence)`             | X64Inst                  | memory fence |
| `(sfence)`             | X64Inst                  | store fence |
| `(lfence)`             | X64Inst                  | load fence |
| `(pause)`              | X64Inst                  | pause |
| `(clflush O)`          | X64Inst                  | cache line flush |
| `(clflushopt O)`       | X64Inst                  | optimized cache line flush |
| `(prefetcht0 O)`       | X64Inst                  | prefetch t0 |
| `(prefetcht1 O)`       | X64Inst                  | prefetch t1 |
| `(prefetcht2 O)`       | X64Inst                  | prefetch t2 |
| `(prefetchnta O)`      | X64Inst                  | prefetch non-temporal |
| `(rax)`              | X64Reg                   | register rax |
| `(rbx)`              | X64Reg                   | register rbx |
| `(rcx)`              | X64Reg                   | register rcx |
| `(rdx)`              | X64Reg                   | register rdx |
| `(rsi)`              | X64Reg                   | register rsi |
| `(rdi)`              | X64Reg                   | register rdi |
| `(rbp)`              | X64Reg                   | register rbp |
| `(rsp)`              | X64Reg                   | register rsp |
| `(r8)`               | X64Reg, MReg, AvrReg | register r8 |
| `(r9)`               | X64Reg, MReg, AvrReg | register r9 |
| `(r10)`              | X64Reg, MReg, AvrReg | register r10 |
| `(r11)`              | X64Reg, MReg, AvrReg | register r11 |
| `(r12)`              | X64Reg, MReg, AvrReg | register r12 |
| `(r13)`              | X64Reg, AvrReg | register r13 |
| `(r14)`              | X64Reg, AvrReg | register r14 |
| `(r15)`              | X64Reg, AvrReg | register r15 |
| `(r0)`               | X64Reg, MReg, AvrReg | register r0 (alias) |
| `(r1)`               | X64Reg, MReg, AvrReg | register r1 (alias) |
| `(r2)`               | X64Reg, MReg, AvrReg | register r2 (alias) |
| `(r3)`               | X64Reg, MReg, AvrReg | register r3 (alias) |
| `(r4)`               | X64Reg, MReg, AvrReg | register r4 (alias) |
| `(r5)`               | X64Reg, MReg, AvrReg | register r5 (alias) |
| `(r6)`               | X64Reg, MReg, AvrReg | register r6 (alias) |
| `(r7)`               | X64Reg, MReg, AvrReg | register r7 (alias) |
| `(xmm0)`             | X64Reg                   | register xmm0 |
| `(xmm1)`             | X64Reg                   | register xmm1 |
| `(xmm2)`             | X64Reg                   | register xmm2 |
| `(xmm3)`             | X64Reg                   | register xmm3 |
| `(xmm4)`             | X64Reg                   | register xmm4 |
| `(xmm5)`             | X64Reg                   | register xmm5 |
| `(xmm6)`             | X64Reg                   | register xmm6 |
| `(xmm7)`             | X64Reg                   | register xmm7 |
| `(xmm8)`             | X64Reg                   | register xmm8 |
| `(xmm9)`             | X64Reg                   | register xmm9 |
| `(xmm10)`            | X64Reg                   | register xmm10 |
| `(xmm11)`            | X64Reg                   | register xmm11 |
| `(xmm12)`            | X64Reg                   | register xmm12 |
| `(xmm13)`            | X64Reg                   | register xmm13 |
| `(xmm14)`            | X64Reg                   | register xmm14 |
| `(xmm15)`            | X64Reg                   | register xmm15 |
| `(x0)`               | A64Reg, RvReg | register x0 |
| `(x1)`               | A64Reg, RvReg | register x1 |
| `(x2)`               | A64Reg, RvReg | register x2 |
| `(x3)`               | A64Reg, RvReg | register x3 |
| `(x4)`               | A64Reg, RvReg | register x4 |
| `(x5)`               | A64Reg, RvReg | register x5 |
| `(x6)`               | A64Reg, RvReg | register x6 |
| `(x7)`               | A64Reg, RvReg | register x7 |
| `(x8)`               | A64Reg, RvReg | register x8 |
| `(x9)`               | A64Reg, RvReg | register x9 |
| `(x10)`              | A64Reg, RvReg | register x10 |
| `(x11)`              | A64Reg, RvReg | register x11 |
| `(x12)`              | A64Reg, RvReg | register x12 |
| `(x13)`              | A64Reg, RvReg | register x13 |
| `(x14)`              | A64Reg, RvReg | register x14 |
| `(x15)`              | A64Reg, RvReg | register x15 |
| `(x16)`              | A64Reg, RvReg | register x16 |
| `(x17)`              | A64Reg, RvReg | register x17 |
| `(x18)`              | A64Reg, RvReg | register x18 |
| `(x19)`              | A64Reg, RvReg | register x19 |
| `(x20)`              | A64Reg, RvReg | register x20 |
| `(x21)`              | A64Reg, RvReg | register x21 |
| `(x22)`              | A64Reg, RvReg | register x22 |
| `(x23)`              | A64Reg, RvReg | register x23 |
| `(x24)`              | A64Reg, RvReg | register x24 |
| `(x25)`              | A64Reg, RvReg | register x25 |
| `(x26)`              | A64Reg, RvReg | register x26 |
| `(x27)`              | A64Reg, RvReg | register x27 |
| `(x28)`              | A64Reg, RvReg | register x28 |
| `(x29)`              | A64Reg, RvReg | register x29 |
| `(x30)`              | A64Reg, RvReg | register x30 |
| `(sp)`               | A64Reg, MReg, RvReg | stack pointer |
| `(w0)`               | A64Reg                   | register w0 (32-bit) |
| `(w1)`               | A64Reg                   | register w1 (32-bit) |
| `(w2)`               | A64Reg                   | register w2 (32-bit) |
| `(w3)`               | A64Reg                   | register w3 (32-bit) |
| `(w4)`               | A64Reg                   | register w4 (32-bit) |
| `(w5)`               | A64Reg                   | register w5 (32-bit) |
| `(w6)`               | A64Reg                   | register w6 (32-bit) |
| `(w7)`               | A64Reg                   | register w7 (32-bit) |
| `(w8)`               | A64Reg                   | register w8 (32-bit) |
| `(w9)`               | A64Reg                   | register w9 (32-bit) |
| `(w10)`              | A64Reg                   | register w10 (32-bit) |
| `(w11)`              | A64Reg                   | register w11 (32-bit) |
| `(w12)`              | A64Reg                   | register w12 (32-bit) |
| `(w13)`              | A64Reg                   | register w13 (32-bit) |
| `(w14)`              | A64Reg                   | register w14 (32-bit) |
| `(w15)`              | A64Reg                   | register w15 (32-bit) |
| `(w16)`              | A64Reg                   | register w16 (32-bit) |
| `(w17)`              | A64Reg                   | register w17 (32-bit) |
| `(w18)`              | A64Reg                   | register w18 (32-bit) |
| `(w19)`              | A64Reg                   | register w19 (32-bit) |
| `(w20)`              | A64Reg                   | register w20 (32-bit) |
| `(w21)`              | A64Reg                   | register w21 (32-bit) |
| `(w22)`              | A64Reg                   | register w22 (32-bit) |
| `(w23)`              | A64Reg                   | register w23 (32-bit) |
| `(w24)`              | A64Reg                   | register w24 (32-bit) |
| `(w25)`              | A64Reg                   | register w25 (32-bit) |
| `(w26)`              | A64Reg                   | register w26 (32-bit) |
| `(w27)`              | A64Reg                   | register w27 (32-bit) |
| `(w28)`              | A64Reg                   | register w28 (32-bit) |
| `(w29)`              | A64Reg                   | register w29 (32-bit) |
| `(w30)`              | A64Reg                   | register w30 (32-bit) |
| `(wsp)`              | A64Reg                   | stack pointer (32-bit) |
| `(lr)`               | A64Reg, MReg             | link register (alias for x30) |
| `(fp)`               | A64Reg                   | frame pointer (alias for x29) |
| `(xzr)`              | A64Reg                   | zero register |
| `(of)`               | X64Flag                 | overflow flag |
| `(no)`               | X64Flag                 | no overflow flag |
| `(zf)`               | X64Flag                 | zero flag |
| `(nz)`               | X64Flag                 | not zero flag |
| `(sf)`               | X64Flag                 | sign flag |
| `(ns)`               | X64Flag                 | not sign flag |
| `(cf)`               | X64Flag                 | carry flag |
| `(nc)`               | X64Flag                 | not carry flag |
| `(pf)`               | X64Flag                 | parity flag |
| `(np)`               | X64Flag                 | not parity flag |
| `(repmovsb)`         | X64Inst                 | repeat move byte string |
| `(repmovsw)`         | X64Inst                 | repeat move word string |
| `(repmovsd)`         | X64Inst                 | repeat move doubleword string |
| `(repmovsq)`         | X64Inst                 | repeat move quadword string |
| `(c N)`              | NifasmType              | character type of N bits |
| `(void)`             | NifasmType              | void type |
| `(varargs)`          | NifasmType              | C varargs marker type |
| `(flexarray T)`      | NifasmType              | flexible array member |
| `(enum T ...)`       | NifasmType              | enum type (base type + fields) |
| `(efld D N)`         | NifasmType              | enum field declaration |
| `(proctype ...)`     | NifasmType              | procedure (function pointer) type |
| `(ldaxr D S)`        | A64Inst                 | load-acquire exclusive register |
| `(stlxr St D S)`     | A64Inst                 | store-release exclusive register (St = status) |
| `(ldar D S)`         | A64Inst                 | load-acquire register |
| `(stlr D S)`         | A64Inst                 | store-release register |
| `(dmb)`              | A64Inst, MInst, RvInst | data memory barrier: every access before it is observed before any after it. One row for both Arm profiles because it is one instruction — but it is load-bearing on only one of them: AArch64 folds ordering into `ldaxr`/`stlxr`, while ARMv7-M has no acquire/release form at all, so a Cortex-M atomic is a `dmb`-bracketed `ldrex`/`strex` pair and the barrier is a separate instruction the emitter places |
| `(clrex)`            | A64Inst, MInst          | clear exclusive monitor — abandon the claim the last exclusive load took. Emitted on every path that leaves a load-exclusive/store-exclusive pair WITHOUT the store, so a later unrelated exclusive store cannot succeed against a claim nobody still means |
| `(ldrex D S N)`      | MInst                   | ARMv7-M exclusive load: `D` ← the `N`-bit cell at `[S]`, taking the monitor's claim on that address. `N` is 8, 16 or 32 and selects `ldrexb`/`ldrexh`/`ldrex`; there is no 64-bit form on this profile (no `ldrexd`), which is why a 64-bit atomic is refused by name rather than split into halves — two claims are not one atom |
| `(strex St D S N)`   | MInst                   | ARMv7-M exclusive store: store the `N`-bit `D` into `[S]` if the claim still holds, and put the outcome in `St` (0 = stored, 1 = another agent won the line). `St` must differ from `D` and `S` — the architecture leaves it UNPREDICTABLE otherwise, and since the retry loop branches on `St`, getting it wrong is an infinite loop rather than a wrong value |
| `(yield)`            | A64Inst, MInst, RvInst | spin-wait hint (`hint #1`). One row for both Arm profiles because it is one instruction: `YIELD` is the same architectural hint on AArch64 and on ARMv7-M, and on both it is defined to execute as a `nop` where the implementation has nothing to do with it. That is what makes it safe to emit unconditionally — no feature test, no `when` at the call site |
| `(d0)`             | A64Reg, RvReg | fp register d0 |
| `(d1)`             | A64Reg, RvReg | fp register d1 |
| `(d2)`             | A64Reg, RvReg | fp register d2 |
| `(d3)`             | A64Reg, RvReg | fp register d3 |
| `(d4)`             | A64Reg, RvReg | fp register d4 |
| `(d5)`             | A64Reg, RvReg | fp register d5 |
| `(d6)`             | A64Reg, RvReg | fp register d6 |
| `(d7)`             | A64Reg, RvReg | fp register d7 |
| `(d8)`             | A64Reg, RvReg | fp register d8 |
| `(d9)`             | A64Reg, RvReg | fp register d9 |
| `(d10)`            | A64Reg, RvReg | fp register d10 |
| `(d11)`            | A64Reg, RvReg | fp register d11 |
| `(d12)`            | A64Reg, RvReg | fp register d12 |
| `(d13)`            | A64Reg, RvReg | fp register d13 |
| `(d14)`            | A64Reg, RvReg | fp register d14 |
| `(d15)`            | A64Reg, RvReg | fp register d15 |
| `(d16)`            | A64Reg, RvReg | fp register d16 |
| `(d17)`            | A64Reg, RvReg | fp register d17 |
| `(d18)`            | A64Reg, RvReg | fp register d18 |
| `(d19)`            | A64Reg, RvReg | fp register d19 |
| `(d20)`            | A64Reg, RvReg | fp register d20 |
| `(d21)`            | A64Reg, RvReg | fp register d21 |
| `(d22)`            | A64Reg, RvReg | fp register d22 |
| `(d23)`            | A64Reg, RvReg | fp register d23 |
| `(d24)`            | A64Reg, RvReg | fp register d24 |
| `(d25)`            | A64Reg, RvReg | fp register d25 |
| `(d26)`            | A64Reg, RvReg | fp register d26 |
| `(d27)`            | A64Reg, RvReg | fp register d27 |
| `(d28)`            | A64Reg, RvReg | fp register d28 |
| `(d29)`            | A64Reg, RvReg | fp register d29 |
| `(d30)`            | A64Reg, RvReg | fp register d30 |
| `(d31)`            | A64Reg, RvReg | fp register d31 |
| `(s0)`             | A64Reg, MReg, RvReg | fp register s0 |
| `(s1)`             | A64Reg, MReg, RvReg | fp register s1 |
| `(s2)`             | A64Reg, MReg, RvReg | fp register s2 |
| `(s3)`             | A64Reg, MReg, RvReg | fp register s3 |
| `(s4)`             | A64Reg, MReg, RvReg | fp register s4 |
| `(s5)`             | A64Reg, MReg, RvReg | fp register s5 |
| `(s6)`             | A64Reg, MReg, RvReg | fp register s6 |
| `(s7)`             | A64Reg, MReg, RvReg | fp register s7 |
| `(s8)`             | A64Reg, MReg, RvReg | fp register s8 |
| `(s9)`             | A64Reg, MReg, RvReg | fp register s9 |
| `(s10)`            | A64Reg, MReg, RvReg | fp register s10 |
| `(s11)`            | A64Reg, MReg, RvReg | fp register s11 |
| `(s12)`            | A64Reg, MReg, RvReg | fp register s12 |
| `(s13)`            | A64Reg, MReg, RvReg | fp register s13 |
| `(s14)`            | A64Reg, MReg, RvReg | fp register s14 |
| `(s15)`            | A64Reg, MReg, RvReg | fp register s15 |
| `(s16)`            | A64Reg, MReg, RvReg | fp register s16 |
| `(s17)`            | A64Reg, MReg, RvReg | fp register s17 |
| `(s18)`            | A64Reg, MReg, RvReg | fp register s18 |
| `(s19)`            | A64Reg, MReg, RvReg | fp register s19 |
| `(s20)`            | A64Reg, MReg, RvReg | fp register s20 |
| `(s21)`            | A64Reg, MReg, RvReg | fp register s21 |
| `(s22)`            | A64Reg, MReg, RvReg | fp register s22 |
| `(s23)`            | A64Reg, MReg, RvReg | fp register s23 |
| `(s24)`            | A64Reg, MReg, RvReg | fp register s24 |
| `(s25)`            | A64Reg, MReg, RvReg | fp register s25 |
| `(s26)`            | A64Reg, MReg, RvReg | fp register s26 |
| `(s27)`            | A64Reg, MReg, RvReg | fp register s27 |
| `(s28)`            | A64Reg, MReg, RvReg | fp register s28 |
| `(s29)`            | A64Reg, MReg, RvReg | fp register s29 |
| `(s30)`            | A64Reg, MReg, RvReg | fp register s30 |
| `(s31)`            | A64Reg, MReg, RvReg | fp register s31 |
| `(fmov D S)`        | A64Inst, MInst, RvInst | fp move (reg-reg / gpr<->fp bitcast) |
| `(fadd D S)`        | A64Inst, MInst, RvInst | fp add (D = D + S) |
| `(fsub D S)`        | A64Inst, MInst, RvInst | fp subtract (D = D - S) |
| `(fmul D S)`        | A64Inst, MInst, RvInst | fp multiply (D = D * S) |
| `(fdiv D S)`        | A64Inst, MInst, RvInst | fp divide (D = D / S) |
| `(fneg D)`          | A64Inst, MInst, RvInst | fp negate (D = -D) |
| `(fsqrt D S)`       | A64Inst                 | fp square root (D = sqrt(S)), correctly rounded |
| `(frintm D S)`      | A64Inst                 | fp round to integral toward minus infinity (floor) |
| `(frintp D S)`      | A64Inst                 | fp round to integral toward plus infinity (ceil) |
| `(frintz D S)`      | A64Inst                 | fp round to integral toward zero (trunc) |
| `(frinta D S)`      | A64Inst                 | fp round to integral, ties away from zero (round) |
| `(fcmp D S)`        | A64Inst, MInst, RvInst | fp compare |
| `(fldr D S)`        | A64Inst, MInst, RvInst | fp load register |
| `(fstr D S)`        | A64Inst, MInst, RvInst | fp store register |
| `(scvtf D S)`       | A64Inst, MInst, RvInst | signed int -> fp convert |
| `(ucvtf D S)`       | A64Inst, MInst, RvInst | unsigned int -> fp convert |
| `(fcvtzs D S)`      | A64Inst, MInst, RvInst | fp -> signed int convert (toward zero) |
| `(fcvtzu D S)`      | A64Inst, MInst, RvInst | fp -> unsigned int convert (toward zero) |
| `(fcvt D S)`        | A64Inst                 | fp precision convert (f32<->f64) |
| `(fstp D1 D2 S O)`  | A64Inst                 | fp store pair (pre-indexed) |
| `(fldp D1 D2 S O)`  | A64Inst                 | fp load pair (post-indexed) |
| `(ldrb D B I)`      | A64Inst, MInst, RvInst | load byte (zero-extend), register offset [B,I] |
| `(strb D B I)`      | A64Inst, MInst, RvInst | store low byte, register offset [B,I] |
| `(rebind D T S)`    | X64Inst, A64Inst, MInst, RvInst, AvrInst | bind a phys reg to a typed name, killing its prior tenant |
| `(withreg D T S ...)` | X64Inst, A64Inst, MInst, RvInst, AvrInst | block-scoped rebind; auto-killed at block end |
| `(regs ...)`          | NifasmDecl                  | multi-register param/result location: `(regs (rdi) (rsi))` |
| `(bswap D N)`         | X64Inst                     | reverse byte order of D in place; `N` is the operand size in bits (32 or 64) |
| `(scope ...)`         | X64Inst, A64Inst, MInst, RvInst, AvrInst | statement block with a reclaimable stack-slot arena: `(s)` locals declared inside are freed at scope end so sibling scopes reuse the frame bytes |
| `(popcnt D S N)`      | X64Inst                     | population count: D = number of set bits in S; `N` is the operand size in bits (32 or 64) |
| `(clz D S N)`         | A64Inst, MInst, RvInst | count leading zeros: D = number of leading zero bits of S; `N` is the operand size in bits (32 or 64). RV32 accepts only `N=32` and the Zbb encoding is selected only with `--cpuExtension:zbb` |
| `(rbit D S N)`        | A64Inst, MInst | reverse bit order of S into D (with `clz` this is a count-trailing-zeros); `N` is the operand size in bits |
| `(rev D S N)`         | A64Inst, MInst, RvInst | reverse byte order of S into D; `N` is the operand size in bits (32 or 64). RV32 accepts only `N=32` and the Zbb encoding is selected only with `--cpuExtension:zbb` |
| `(casejmp S T ...)`   | X64Inst, A64Inst, MInst, RvInst | computed-goto case dispatch: the `(stmts ...)` children are the branch bodies, NOP-padded to the measured uniform slot size N, so no lookup table and no memory load. S holds the 0-based slot index; S and T are destroyed. Every branch must end in a terminating jump (the pad NOPs are never executed) and must not define a label at its very end. Thumb uses `(casejmp S (stmts ...)+)` instead: `tbh` reads a halfword offset table that follows it, so there is no scratch and no padding |
| `(js L)`              | X64Inst                     | jump if sign (SF=1: the result was negative) |
| `(jns L)`             | X64Inst                     | jump if not sign (SF=0) |
| `(lenient)`           | NifasmDecl                  | proc pragma (after the clobber section): the body is MACHINE-PORTED code (e.g. distilled from gcc), so the structural disciplines are off for this one proc — backward jumps to labels are allowed (no `(loop)` required), registers may be used raw even when bound (params, r11), a bare `(call P)`/`(jmp P)` to a proc needs no `(prepare)`, and the type/clobber checks are skipped. The checks exist to catch code-GENERATOR bugs; ported code was already correct on the machine it came from |
| `(punpcklqdq D S)`    | X64Inst                     | interleave low quadwords: D = [D.lo, S.lo] (xmm registers only; `(punpcklqdq X X)` broadcasts X's low quadword to both halves) |
| `(movupd D S)`        | X64Inst                     | move unaligned packed double (xmm/mem either side; the access is inherently 16 bytes — the mem operand's scalar type is not consulted, matching the hardware) |
| `(movups D S)`        | X64Inst                     | move unaligned packed single (xmm/mem either side; 16-byte access like `movupd`) |
| `(addpd D S)`         | X64Inst                     | packed double add, 2 lanes (xmm registers only) |
| `(subpd D S)`         | X64Inst                     | packed double subtract, 2 lanes, `D = D - S` (xmm registers only) |
| `(mulpd D S)`         | X64Inst                     | packed double multiply, 2 lanes (xmm registers only) |
| `(addps D S)`         | X64Inst                     | packed single add, 4 lanes (xmm registers only) |
| `(subps D S)`         | X64Inst                     | packed single subtract, 4 lanes, `D = D - S` (xmm registers only) |
| `(mulps D S)`         | X64Inst                     | packed single multiply, 4 lanes (xmm registers only) |
| `(paddb D S)`         | X64Inst                     | packed 8-bit integer add, 16 lanes, wrapping (xmm registers only) |
| `(paddw D S)`         | X64Inst                     | packed 16-bit integer add, 8 lanes, wrapping (xmm registers only) |
| `(paddd D S)`         | X64Inst                     | packed 32-bit integer add, 4 lanes, wrapping (xmm registers only) |
| `(paddq D S)`         | X64Inst                     | packed 64-bit integer add, 2 lanes, wrapping (xmm registers only) |
| `(shufps D S N)`      | X64Inst                     | shuffle packed singles: each of D's 4 lanes picks a source lane by the 2-bit fields of immediate N (low two from D, high two from S); `(shufps X X 0)` broadcasts lane 0 to all 4 |
| `(vmovups D S)`       | X64Inst                     | AVX: move 256 unaligned bits, ymm/mem either side (`vmovups ymm, m256` / `m256, ymm` / `ymm, ymm`). Every AVX row here addresses the full 256-bit ymm register and spells it by its low half's xmm name: the width is the instruction's, as `movdqu`'s 16 bytes are |
| `(vaddpd D A B)`      | X64Inst                     | AVX: packed double add, 4 lanes, D = A + B (three ymm registers) |
| `(vsubpd D A B)`      | X64Inst                     | AVX: packed double subtract, 4 lanes, D = A - B |
| `(vmulpd D A B)`      | X64Inst                     | AVX: packed double multiply, 4 lanes, D = A * B |
| `(vaddps D A B)`      | X64Inst                     | AVX: packed single add, 8 lanes, D = A + B |
| `(vsubps D A B)`      | X64Inst                     | AVX: packed single subtract, 8 lanes, D = A - B |
| `(vmulps D A B)`      | X64Inst                     | AVX: packed single multiply, 8 lanes, D = A * B |
| `(vfmadd231pd D A B)` | X64Inst                     | FMA3: D = D + A * B, 4 double lanes, one rounding |
| `(vfmadd231ps D A B)` | X64Inst                     | FMA3: D = D + A * B, 8 single lanes, one rounding |
| `(vbroadcastsd D S)`  | X64Inst                     | AVX2: broadcast the low double of xmm S to all 4 lanes of ymm D |
| `(vbroadcastss D S)`  | X64Inst                     | AVX2: broadcast the low single of xmm S to all 8 lanes of ymm D |
| `(vextractf128 D S N)` | X64Inst                    | AVX: xmm D = 128-bit half N (0 low, 1 high) of ymm S |
| `(vzeroupper)`        | X64Inst                     | AVX: zero the upper 128 bits of every ymm register (before legacy-SSE code) |
| `(repstosb)`          | X64Inst                     | repeat store byte string: fills `rcx` bytes at `[rdi]` with `al`, advancing `rdi`; `rcx` ends 0 (DF=0 per SysV) |
| `(repstosq)`          | X64Inst                     | repeat store qword string: fills `rcx` qwords at `[rdi]` with `rax`, advancing `rdi`; `rcx` ends 0 |
| `(fldrq D S)`         | A64Inst                     | load a 128-bit q register from memory (`ldr Qt, [Xn, #imm]`, imm a multiple of 16). `D` is spelled as the register's d/s tag — the q width is the instruction's, exactly as `movdqu`'s 16-byte access is on x64 |
| `(fstrq D S)`         | A64Inst                     | store a 128-bit q register: `(fstrq <mem> <fpreg>)`, operand order as `fstr` |
| `(vfadd D A B)`       | A64Inst                     | vector fp add, lane-wise (D = A + B): arrangement `.2d` when the registers are d-spelled, `.4s` when s-spelled |
| `(vfsub D A B)`       | A64Inst                     | vector fp subtract, lane-wise (D = A - B), arrangement as `vfadd` |
| `(vfmul D A B)`       | A64Inst                     | vector fp multiply, lane-wise (D = A * B), arrangement as `vfadd` |
| `(vfmla D A B)`       | A64Inst                     | vector fp fused multiply-add, lane-wise (D = D + A * B), arrangement as `vfadd` |
| `(fmadd D A B)`       | A64Inst                     | scalar fp fused multiply-add (D = D + A * B), single rounding |
| `(fmsub D A B)`       | A64Inst                     | scalar fp fused multiply-subtract (D = D - A * B), single rounding |
| `(fnmsub D A B)`      | A64Inst                     | scalar fp fused multiply-subtract, negated addend (D = A * B - D), single rounding |
| `(vdup D S)`          | A64Inst                     | broadcast lane 0 of S to every lane of D (`dup Vd.2d, Vn.d[0]` when d-spelled, `.4s/.s[0]` when s-spelled) |
| `(veor D A B)`        | A64Inst                     | vector bitwise xor over all 16 bytes (`eor Vd.16b`); `(veor X X X)` zeroes X |
| `(vaddv D S)`         | A64Inst                     | horizontal fp add of S's lanes into the scalar D (`faddp Dd, Vn.2d` when d-spelled; `faddp Vd.4s, Vn.4s, Vn.4s` + `faddp Sd, Vd.2s` when s-spelled) |
| `(vpair8 D S)`       | A64Inst                     | pairwise widening add: D's u16 lanes become the sums of adjacent pairs of S's u8 lanes (`uaddlp Vd.8h, Vn.16b`) |
| `(vpadal16 D S)`     | A64Inst                     | pairwise widening add-accumulate: D's u32 lanes += the adjacent pairs of S's u16 lanes (`uadalp Vd.4s, Vn.8h`); D is both accumulator and result |
| `(vaddv32 D S)`      | A64Inst                     | horizontal u32 add of S's 4 lanes into the scalar D (`addv Sd, Vn.4s`) |
| `(vaddi D A B N)`    | A64Inst                     | integer lane add, wrapping: D = A + B, lanes of N (8, 16, 32 or 64) bits (`add Vd.T, Vn.T, Vm.T`) |
| `(vhadd64 D S)`      | A64Inst                     | horizontal 64-bit integer add of S's two lanes into the scalar D (`addp Dd, Vn.2d`) |
| `(vdupi D S)`        | A64Inst                     | broadcast the GPR S to every lane of D (`dup Vd.2d, Xn`) |
| `(vgreq D S)`         | A64Inst                     | valgrind client request: `S` holds the address of the 6-word request block (`request, arg1 .. arg5`), `D` receives valgrind's answer — 0 when nothing intercepted the request, which is what a program NOT running under valgrind always sees. Expands to the fixed instruction sequence valgrind's JIT recognizes (four `ror x12` totalling a full 64-bit rotation, then the `orr x10, x10, x10` marker — architecturally a no-op, hence the zero cost when unobserved), wrapped in the moves that stage x3/x4 around it and stage the answer back out |
| `(bkpt N)`           | MInst, AvrInst | breakpoint / semihosting call; `(bkpt 171)` is `bkpt #0xAB`, the ARM semihosting entry on M-profile (operation in r0, parameter block in r1, result back in r0) |
| `(bx D)`             | MInst                       | branch and exchange to the address in D; `(bx (lr))` is the ordinary Thumb return |
| `(blx D)`            | MInst                       | indirect call through the address in D |
| `(mvn D S)`          | MInst                       | bitwise NOT (D = not S) |
| `(bic3 D A B)`       | MInst                       | 3-operand bit clear (D = A and not B) |
| `(adds3 D A B)`      | MInst, A64Inst              | 3-operand add SETTING the flags — the low half of a multi-word add (Cortex-M: of a 64-bit add). AArch64: `adds`, at the width of D's type (`w` for 32 bits and below, `x` otherwise); B may be a register or a 12-bit immediate |
| `(adcs3 D A B)`      | MInst, A64Inst              | 3-operand add with carry, setting the flags — the next word of a multi-word add. AArch64: `adcs`, register operands only; `(xzr)` is the zero |
| `(subs3 D A B)`      | MInst, A64Inst              | 3-operand subtract setting the flags — the low half of a multi-word subtract. Arm's C after a subtract is NOT-borrow. AArch64: `subs`, register or 12-bit immediate B |
| `(sbcs3 D A B)`      | MInst, A64Inst              | 3-operand subtract with borrow (D = A - B - NOT C), setting the flags — the next word of a multi-word subtract. AArch64: `sbcs`, register operands only |
| `(mls D A B C)`      | MInst                       | multiply-subtract (D = C - A*B); ARMv7-M has no modulo, so `a mod b` is `sdiv` then `mls` |
| `(umull L H A B)`    | MInst                       | unsigned 64-bit product of A and B into the register pair L (low) / H (high) |
| `(smull L H A B)`    | MInst                       | signed 64-bit product of A and B into the register pair L (low) / H (high) |
| `(tst A B)`          | MInst                       | set the flags from A and B, discarding the result |
| `(uxtb D S)`         | MInst                       | zero-extend the low byte of S into D |
| `(sxtb D S)`         | MInst                       | sign-extend the low byte of S into D |
| `(uxth D S)`         | MInst                       | zero-extend the low halfword of S into D |
| `(sxth D S)`         | MInst                       | sign-extend the low halfword of S into D |
| `(ldrh D S)`         | MInst                       | load an unsigned halfword |
| `(strh D S)`         | MInst                       | store a halfword |
| `(ldrsb D S)`        | MInst                       | load a byte, sign-extended |
| `(ldrsh D S)`        | MInst                       | load a halfword, sign-extended |
| `(wfi)`              | MInst                       | wait for interrupt — the idle trap a bare-metal image ends on |
| `(dsb)`              | MInst                       | data synchronization barrier: nothing after it begins until every memory access before it has completed. Needed after writing a system register that changes how later instructions behave (CPACR, MPU) |
| `(isb)`              | MInst                       | instruction synchronization barrier: flush the pipeline so instructions fetched before a context-changing write are re-fetched. Required between enabling the FPU and the first floating-point instruction |
| `(csrw N S)`          | RvInst                      | RV32: write control/status register `N` from `S`, discarding its old value (`csrrw x0, N, S`). Needed before the first floating-point instruction and before the first trap: an RV32 core resets with `mstatus.FS` clear, and while it is clear every FP instruction raises an illegal-instruction exception — into an `mtvec` that has not been set either, so the image HANGS rather than faulting |
| `(csrs N S)`          | RvInst                      | RV32: set the bits of `S` in control/status register `N`, leaving the rest alone (`csrrs x0, N, S`). The read-modify-write form, which is what enabling one field of `mstatus` wants |
| `(mret)`              | RvInst                      | RV32: return from a machine-mode trap — restore the pre-trap privilege from `mstatus.MPP`, re-enable interrupts from `mstatus.MPIE`, and jump to `mepc`. An interrupt handler ends with this and NOT with `(ret)`: `ret` is `jalr x0, 0(ra)`, and `ra` in a handler holds whatever the interrupted code left there, not a return address the trap recorded |
| `(lrw D S)`           | RvInst                      | RV32: `lr.w D, (S)` — load-reserved word, taking a reservation on the address in `S`. The acquire half of an LL/SC pair; the `aq` bit is set, so the ordering rides along in the instruction as `AcqRelExclusives` promises. Only `.w` exists on RV32: the A extension has no byte or halfword form, which is why an 8- or 16-bit atomic is refused by name here rather than widened |
| `(scw St D S)`        | RvInst                      | RV32: `sc.w St, D, (S)` — store-conditional word, writing `D` to the address in `S` and setting `St` to zero on success, non-zero if the reservation was lost. `St` is the instruction's DESTINATION, which is why it comes first and why it must differ from `D`. Its own row rather than a spelling of `(stlxr …)`: those four A64-only rows would leave the late block the moment a second enum named them, shifting every shared tag id after them and pushing more of the cross-target vocabulary past 511 |
| `(semihost)`          | RvInst                      | RV32 semihosting call: the `slli x0,x0,0x1f` / `ebreak` / `srai x0,x0,7` triple (operation in `a0`, parameter block in `a1`, result back in `a0`). NOT a spelling of `(bkpt N)`: RISC-V's escape is three instructions rather than one, carries no immediate, and is recognized by its exact bytes — both surrounding words write `x0` and so are architecturally no-ops, which is what distinguishes this `ebreak` from an ordinary breakpoint. Same `SYS_*` numbers as ARM semihosting |
| `(other N ...)`       | -                           | escape header: the tag whose id no longer fits NIF's 9-bit tag field. `N` is an inline int carrying the real id out of nifcore's 28-bit escape space, and the remaining children are the node's own. Every row above that names EXACTLY ONE of `X64Inst`/`A64Inst` — i.e. one target's machine mnemonics, 282 of them — is spelled this way in the token buffer, which is what keeps the shared 511 for the cross-target vocabulary and makes a new target (Cortex-M, RISC-V) cost zero shared ids. Never written or read as text: `parse` folds `(movzx …)` into it and the serializers unfold it back, so both the NIF text and the binary token format are unchanged |
| `(r16)`                | AvrReg | AVR: register r16 |
| `(r17)`                | AvrReg | AVR: register r17 |
| `(r18)`                | AvrReg | AVR: register r18 |
| `(r19)`                | AvrReg | AVR: register r19 |
| `(r20)`                | AvrReg | AVR: register r20 |
| `(r21)`                | AvrReg | AVR: register r21 |
| `(r22)`                | AvrReg | AVR: register r22 |
| `(r23)`                | AvrReg | AVR: register r23 |
| `(r24)`                | AvrReg | AVR: register r24 |
| `(r25)`                | AvrReg | AVR: register r25 |
| `(r26)`                | AvrReg | AVR: register r26 |
| `(r27)`                | AvrReg | AVR: register r27 |
| `(r28)`                | AvrReg | AVR: register r28 |
| `(r29)`                | AvrReg | AVR: register r29 |
| `(r30)`                | AvrReg | AVR: register r30 |
| `(r31)`                | AvrReg | AVR: register r31 |
| `(rp0)`                | AvrReg | AVR: the register PAIR r1:r0 — one 16-bit logical register (`mul` writes it, so it is never allocated) |
| `(rp2)`                | AvrReg | AVR: the register PAIR r3:r2 — one 16-bit logical register |
| `(rp4)`                | AvrReg | AVR: the register PAIR r5:r4 — one 16-bit logical register |
| `(rp6)`                | AvrReg | AVR: the register PAIR r7:r6 — one 16-bit logical register |
| `(rp8)`                | AvrReg | AVR: the register PAIR r9:r8 — one 16-bit logical register |
| `(rp10)`               | AvrReg | AVR: the register PAIR r11:r10 — one 16-bit logical register |
| `(rp12)`               | AvrReg | AVR: the register PAIR r13:r12 — one 16-bit logical register |
| `(rp14)`               | AvrReg | AVR: the register PAIR r15:r14 — one 16-bit logical register |
| `(rp16)`               | AvrReg | AVR: the register PAIR r17:r16 — one 16-bit logical register |
| `(rp18)`               | AvrReg | AVR: the register PAIR r19:r18 — one 16-bit logical register |
| `(rp20)`               | AvrReg | AVR: the register PAIR r21:r20 — one 16-bit logical register |
| `(rp22)`               | AvrReg | AVR: the register PAIR r23:r22 — one 16-bit logical register |
| `(rp24)`               | AvrReg | AVR: the register PAIR r25:r24 — one 16-bit logical register |
| `(rp26)`               | AvrReg | AVR: the register PAIR r27:r26 — one 16-bit logical register — X, a pointer register |
| `(rp28)`               | AvrReg | AVR: the register PAIR r29:r28 — one 16-bit logical register — Y, a pointer register with a displaced form; the frame pointer |
| `(rp30)`               | AvrReg | AVR: the register PAIR r31:r30 — one 16-bit logical register — Z, a pointer register with a displaced form; the only indirect call target |
| `(ldi D K)`            | AvrInst | AVR: load an 8-bit immediate. The only way to materialize a constant, and it reaches r16..r31 only — a constant destined for a low register goes through a high one and `(mov)`/`(movw)` |
| `(movw D S)`           | AvrInst | AVR: copy a whole 16-bit PAIR in one instruction. Both operands are pair tags and both must be even. This is what makes a pair cheap enough to be the unit the allocator hands out |
| `(adc D S)`            | AvrInst, X64Inst | add with carry: D = D + S + CF. x86-64: the 64-bit `adc`, the step after the first `add` of a multi-word sum. AVR: add with carry — the HIGH half of a 16-bit add, whose low half is `(add)`. The two are separate tags because they are separate instructions; the carry between them is the reason neither is useful alone |
| `(sbc D S)`            | AvrInst | AVR: subtract with borrow — the high half of a 16-bit subtract |
| `(subi D K)`           | AvrInst | AVR: subtract an 8-bit immediate, r16..r31 only. There is no `addi` on this machine: adding a constant is subtracting its negation |
| `(sbci D K)`           | AvrInst | AVR: subtract an immediate with borrow — the high half of the above, and also the third instruction of a 16-bit negation (`(not)` high, `(neg)` low, `(sbci)` high by -1) |
| `(andi D K)`           | AvrInst | AVR: `(andi D K)`, and with an 8-bit immediate, r16..r31 only. RV32: `(andi D A K)`, three-operand with a 12-bit signed immediate. Same spelling, different machine — `(arch …)` decides, exactly as it does for `(r0)` and `(add D S)` |
| `(ori D K)`            | AvrInst | AVR: `(ori D K)`, or with an 8-bit immediate, r16..r31 only. RV32: `(ori D A K)`, three-operand with a 12-bit signed immediate. See `(andi …)` |
| `(cpi D K)`            | AvrInst | AVR: compare against an 8-bit immediate, r16..r31 only |
| `(cpc D S)`            | AvrInst | AVR: compare with carry — the high half of a 16-bit comparison, whose low half is `(cmp)` |
| `(cpse D S)`           | AvrInst | AVR: compare and skip the next INSTRUCTION if equal. It counts instructions, not statements: loading a 16-bit constant is two of them, so a `(cpse)` before an `(ldi)` pair skips only the low half |
| `(adiw D K)`           | AvrInst | AVR: add 0..63 to a whole pair in one instruction — on `rp24`, X, Y and Z only. Anywhere else the same effect is `(subi)`+`(sbci)` with the negation |
| `(sbiw D K)`           | AvrInst | AVR: subtract 0..63 from a pair, same four pairs |
| `(lsl1 D)`             | AvrInst | AVR: shift left ONE bit. Named for the count because that is the whole of it — there is no multi-bit shift on this machine, so a shift by n is n instructions and a variable shift is a loop, both of which arkham writes out |
| `(rol1 D)`             | AvrInst | AVR: rotate left through carry one bit — the high half of a 16-bit left shift, whose low half is `(lsl1)` |
| `(lsr1 D)`             | AvrInst | AVR: shift right one bit, zero into the top — the HIGH half of a 16-bit unsigned right shift |
| `(ror1 D)`             | AvrInst | AVR: rotate right through carry one bit — the low half of a 16-bit right shift, and emitted AFTER its high half so the carry is the bit that fell out |
| `(asr1 D)`             | AvrInst | AVR: arithmetic shift right one bit, sign preserved — the high half of a 16-bit signed right shift |
| `(swap D)`             | AvrInst | AVR: exchange the two nibbles of a byte |
| `(mulb D S)`           | AvrInst | AVR: 8x8 unsigned multiply. The product lands in the FIXED pair r1:r0, which is why `rp0` is never allocated, and it destroys r1 — so every use is followed by a `(xor (r1) (r1))` to restore the zero register |
| `(mulsb D S)`          | AvrInst | AVR: 8x8 signed multiply, both operands r16..r31, product in r1:r0 |
| `(ldb D S)`            | AvrInst | AVR: load ONE byte. The source is a stack slot, a pointer pair, or a direct address; the assembler picks `ld`, `ldd` or `lds` accordingly and refuses anything that is not one of them, since a wider access is not an instruction here |
| `(stb D S)`            | AvrInst | AVR: store one byte, same addressing |
| `(ldpi D P)`           | AvrInst | AVR: load a byte through pointer pair P and post-increment it. What a byte-at-a-time aggregate copy walks with |
| `(stpi P S)`           | AvrInst | AVR: store a byte through P and post-increment it |
| `(inb D A)`            | AvrInst | AVR: read I/O address A (0..63). SP and SREG live there and `in`/`out` are the only way to reach them |
| `(outb A S)`           | AvrInst | AVR: write I/O address A |
| `(sbrc S B)`           | AvrInst | AVR: skip the next instruction if bit B of S is clear |
| `(sbrs S B)`           | AvrInst | AVR: skip the next instruction if bit B of S is set |
| `(icall)`              | AvrInst | AVR: call the address in Z — the only indirect call, which is why Z is a bridge and never a value's home |
| `(ijmp)`               | AvrInst | AVR: jump to the address in Z |
| `(reti)`               | AvrInst | AVR: return from an interrupt handler, re-enabling interrupts |
| `(sei)`                | AvrInst | AVR: enable interrupts |
| `(cli)`                | X64Inst, AvrInst | disable interrupts (x86-64: clear IF; AVR: clear the I bit) |
| `(sleep)`              | AvrInst | AVR: enter the sleep mode the control register selects — the idle trap a bare-metal image ends on |
| `(wdr)`                | AvrInst | AVR: reset the watchdog timer |
| `(lpm D)`              | AvrInst | AVR: read the flash byte at Z. Program memory is a SEPARATE address space here, so this is not `(ldb)` with a different operand — it is the only instruction that can reach a constant left in flash |
| `(lpmpi D)`            | AvrInst | AVR: read the flash byte at Z and post-increment Z |
| `(sbb D S)`            | X64Inst | x86-64: subtract with borrow, D = D - S - CF — the step after the first `sub` of a multi-word difference. (AVR's spelling of the same idea is `(sbc)`; x86 calls it `sbb`, and the source name is the mnemonic.) |
| `(sti)`                | X64Inst | x86-64: enable interrupts (set IF). Takes effect after the NEXT instruction, which is why `sti; hlt` cannot lose a wakeup |
| `(hlt)`                | X64Inst | x86-64: halt the core until the next interrupt. Ring 0 only |
| `(int3)`               | X64Inst | x86-64: the one-byte breakpoint trap, vector 3 (`CC`) |
| `(ud2)`                | X64Inst | x86-64: the architecturally undefined instruction, vector 6 — a trap that can never be mistaken for a real one |
| `(cld)`                | X64Inst | x86-64: clear the direction flag. Both C ABIs require DF=0 at a call, and an interrupt may arrive with it set, so an interrupt handler clears it before its body runs |
| `(swapgs)`             | X64Inst | x86-64: exchange the GS base with `IA32_KERNEL_GS_BASE` — how a kernel entry reaches its per-CPU block |
| `(iretq)`              | X64Inst | x86-64: return from an interrupt: pop RIP, CS, RFLAGS, RSP and SS. An interrupt handler ends with this and NOT with `(ret)` |
| `(lretq)`              | X64Inst | x86-64: far return: pop RIP, then CS. The long-mode way to reload CS after `lgdt` — push the selector, push the return address, `lretq` |
| `(pushfq)`             | X64Inst | x86-64: push RFLAGS |
| `(popfq)`              | X64Inst | x86-64: pop RFLAGS — restores IF along with the arithmetic flags, which is what makes an irq-save section nest |
| `(cpuid)`              | X64Inst | x86-64: CPU identification. Reads EAX (leaf) and ECX (subleaf), writes EAX, EBX, ECX, EDX. The operands are fixed registers, so it is written in an `.assembler` body that names them |
| `(rdtsc)`              | X64Inst | x86-64: read the time-stamp counter into EDX:EAX |
| `(rdmsr)`              | X64Inst | x86-64: read the model-specific register ECX into EDX:EAX. Ring 0 only |
| `(wrmsr)`              | X64Inst | x86-64: write EDX:EAX to the model-specific register ECX. Ring 0 only |
| `(xgetbv)`             | X64Inst | x86-64: read the extended control register ECX into EDX:EAX (XCR0: which register state the OS saves) |
| `(xsetbv)`             | X64Inst | x86-64: write EDX:EAX to the extended control register ECX. Ring 0 only; how a kernel enables AVX state |
| `(in8)`                | X64Inst | x86-64: `in al, dx` — read one byte from the I/O port in DX. Spelled by width, not `inb`, because `(inb D A)` is AVR's and takes operands |
| `(in16)`               | X64Inst | x86-64: `in ax, dx` |
| `(in32)`               | X64Inst | x86-64: `in eax, dx` |
| `(out8)`               | X64Inst | x86-64: `out dx, al` — write one byte to the I/O port in DX |
| `(out16)`              | X64Inst | x86-64: `out dx, ax` |
| `(out32)`              | X64Inst | x86-64: `out dx, eax` |
| `(lgdt O)`             | X64Inst | x86-64: load the GDT register from the 10-byte descriptor (16-bit limit, 64-bit base) at memory operand O |
| `(lidt O)`             | X64Inst | x86-64: load the IDT register from the 10-byte descriptor at memory operand O |
| `(ltr S)`              | X64Inst | x86-64: load the task register with the TSS selector in register S |
| `(invlpg O)`           | X64Inst | x86-64: invalidate the TLB entry for the page that memory operand O addresses |
| `(fxsave O)`           | X64Inst | x86-64: save the x87/SSE state (512 bytes, 16-aligned) to memory operand O; the 64-bit form (`REX.W 0F AE /0`) |
| `(fxrstor O)`          | X64Inst | x86-64: load the x87/SSE state from the 512 bytes at memory operand O; the 64-bit form (`REX.W 0F AE /1`) |
| `(rdcr0 D)`            | X64Inst | x86-64: `mov D, cr0`. One tag per control register: which one is part of the encoding, not an operand |
| `(rdcr2 D)`            | X64Inst | x86-64: `mov D, cr2` — the faulting address of the last page fault |
| `(rdcr3 D)`            | X64Inst | x86-64: `mov D, cr3` — the root of the current page table |
| `(rdcr4 D)`            | X64Inst | x86-64: `mov D, cr4` |
| `(rdcr8 D)`            | X64Inst | x86-64: `mov D, cr8` — the task-priority register |
| `(wrcr0 S)`            | X64Inst | x86-64: `mov cr0, S` |
| `(wrcr3 S)`            | X64Inst | x86-64: `mov cr3, S` — switch page tables (and flush the non-global TLB entries) |
| `(wrcr4 S)`            | X64Inst | x86-64: `mov cr4, S` |
| `(wrcr8 S)`            | X64Inst | x86-64: `mov cr8, S` |
| `(wrds S)`             | X64Inst | x86-64: `mov ds, S` — load a data-segment selector |
| `(wres S)`             | X64Inst | x86-64: `mov es, S` |
| `(wrss S)`             | X64Inst | x86-64: `mov ss, S`. After a new GDT this one matters even in long mode: `iretq` reloads SS from the descriptor it names |
| `(wrfs S)`             | X64Inst | x86-64: `mov fs, S`. Loading a selector may reset the FS base, so it comes BEFORE a base is set, never after |
| `(wrgs S)`             | X64Inst | x86-64: `mov gs, S`. Same caveat as `(wrfs)` |
| `(vpopcnt D S)`        | A64Inst | AdvSIMD population count of S's 16 bytes, reduced to a scalar in D's low byte (`cnt Vd.16b, Vn.16b` + `addv Bd, Vd.16b`). Bytes above a staged 32/64-bit value are zero, so the result is that value's popcount |
| `(cpop D S)`           | RvInst | Zbb population count of S into D. Not part of the baseline RV32IMAFD target; Arkham emits it only when `--cpuExtension:zbb` is given |
| `(vmrun)`              | X64Inst | x86-64 (AMD SVM): run the guest whose VMCB is at the physical address in RAX, until a #VMEXIT. Ring 0 only. The host's RAX, RSP and RIP come back from the host save area; every other register is whatever the guest left, so it is written in an `.assembler` body that saves them |
| `(vmload)`             | X64Inst | x86-64 (AMD SVM): load FS, GS, TR, LDTR, KernelGsBase and the syscall/sysenter MSRs from the VMCB at the physical address in RAX. Ring 0 only |
| `(vmsave)`             | X64Inst | x86-64 (AMD SVM): store the state `(vmload)` loads into the VMCB at the physical address in RAX. Ring 0 only |
| `(clgi)`               | X64Inst | x86-64 (AMD SVM): clear the global interrupt flag: no interrupt, NMI or SMI is taken until `(stgi)`. Ring 0 only |
| `(stgi)`               | X64Inst | x86-64 (AMD SVM): set the global interrupt flag again |
| `(invlpga)`            | X64Inst | x86-64 (AMD SVM): invalidate the TLB entry for the guest-virtual address in RAX under the ASID in ECX. Ring 0 only |
| `(ctz D S)`            | RvInst | Zbb count trailing zeros of S into D. Not part of the baseline RV32IMAFD target; Arkham emits it only when `--cpuExtension:zbb` is given |
