#
#           Arkham — native code generator for Leng
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#

## What only Cortex-M (ARMv7E-M) has: the `ldrex`/`strex` atomics bracketed by
## `dmb`, the FPU enable a reset path owes an M4F, the interrupt table as slots
## of the ARMv7-M vector table, and the refusals — module-level and per pinned
## register — for what the profile lacks or reserves. The shared load/store emitter reaches these
## qualified — `cortexm.emitAtomic` — so the target is visible at the call site.

import std / syncio
import std / [assertions, tables]
import nifcore, nifcdecl
import "../core" / [asmslots, machinedesc, planner, programs, asmbuf,
                    context, diag, typeutil, mirrors, regbind]
import machine_a64 as machine
from machine_cortexm import nil
import emit

const
  CpacrAddr* = 0xE000ED88'i64
    ## The Coprocessor Access Control Register.
  CpacrFullAccessCp10Cp11* = 0x00F00000'i64
    ## Full access for CP10 and CP11 — the two coprocessor slots the FPU lives in.

proc emitEnableFpu*(g: var CodeGen) =
  ## Turn the FPU on, first thing in the entry proc.
  ##
  ## Cortex-M4F comes out of reset with the FPU DISABLED: CPACR grants no access
  ## to CP10/CP11, and the first VFP instruction takes a UsageFault (NOCP) —
  ## which, with no handler installed, is a lockup at the top of `main` with
  ## nothing to say why. Every image gets this, because whether it uses a float
  ## is not known when the entry proc is emitted, and twenty bytes once is not
  ## worth being clever about.
  ##
  ## The DSB/ISB pair is not decoration: CPACR changes how LATER instructions
  ## behave, so the write has to complete and the pipeline be re-fetched before
  ## the first floating-point instruction. QEMU forgives its absence; silicon
  ## does not.
  g.ab.tree MovA64: (g.ab.rawReg g.argReg(0); g.ab.intLit CpacrAddr)
  g.ab.tree LdrA64:
    g.ab.rawReg g.argReg(1)
    g.ab.tree MemX: (g.ab.rawReg g.argReg(0); g.ab.intLit 0)
  g.ab.tree OrrA64: (g.ab.rawReg g.argReg(1); g.ab.intLit CpacrFullAccessCp10Cp11)
  g.ab.tree StrA64:
    g.ab.tree MemX: (g.ab.rawReg g.argReg(0); g.ab.intLit 0)
    g.ab.rawReg g.argReg(1)
  g.ab.keyword DsbM
  g.ab.keyword IsbM

proc rejectUnsupported*(g: var CodeGen) =
  ## Everything the Cortex-M target does NOT have, refused by name at the module
  ## level before a single instruction is emitted. Each of these would otherwise
  ## reach an AArch64-shaped emitter and produce something plausible and wrong.
  if g.prog.tvars.len > 0 and not g.oneThread:
    # A board with more than one stack slot has more than one thread, and each
    # needs its own copy. The mechanism the layout was designed around is in
    # place on the nifasm side — `(stacks (slots N) (bytes S) (tvar (bytes T)))`
    # reserves T bytes at the top of every slot, and `S` is a power of two
    # precisely so a thread reaches its own by masking SP — but arkham does not
    # yet emit that masked base at a reference, and nifasm does not yet allocate
    # offsets within the reservation. Refusing here is the honest report; what is
    # missing is the addressing, not the target's ability to have threads.
    quit "arkham cortex-m: this board declares " & $g.board.slotCount &
         " stack slots, so a thread-local needs one copy per thread — and the " &
         "SP-masked thread-local base that would reach it is not implemented " &
         "yet. Declare `(stacks (slots 1) …)` for a single-core image, where a " &
         "thread-local IS a global."
  if g.prog.externOrder.len > 0:
    quit "arkham cortex-m: `importc` of \"" & g.prog.externOrder[0].extName &
         "\" cannot be satisfied — a firmware image has nothing to link against."

proc emitInterruptTable*(g: var CodeGen) =
  ## `(interrupts (irq <slot> <handler>)*)` — the ARMv7-M vector table, as slots
  ## rather than names. WHICH slot a name denotes is the machine model's answer
  ## (`machine_cortexm.interruptSlot`), and nifasm's job is to place an address in
  ## a word — so the name is resolved here and never leaves. It is a declaration
  ## and its position in the module carries no meaning.
  var handlers: seq[(int, SymId)] = @[]
  for info in g.prog.procs:
    if info.irqName.len == 0: continue
    let slot = machine_cortexm.interruptSlot(info.irqName)
    if slot < 0:
      quit "arkham cortex-m: `" & info.irqName & "` is not an interrupt of " &
           "this target. Expected one of NMI, HardFault, MemManage, BusFault, " &
           "UsageFault, SVCall, DebugMon, PendSV, SysTick, or IRQ<n>."
    for (s, other) in handlers:
      if s == slot:
        quit "arkham cortex-m: interrupt `" & info.irqName & "` is claimed by " &
             "both " & g.spelling(other) & " and " & g.spelling(info.asmName) &
             " — a table word holds one address."
    handlers.add (slot, info.asmName)
  if handlers.len > 0:
    g.ab.tree NifasmDecl.InterruptsD:
      for (slot, nm) in handlers:
        g.ab.tree NifasmDecl.IrqD:
          g.ab.intLit int64(slot)
          g.ab.sym nm

proc rejectReservedPin*(g: var CodeGen; at: Cursor; name: string; r: Reg) =
  ## The Cortex-M registers an `.assembler` body may not pin (`asmproc.asmPinReg`),
  ## each refused by the ROLE that already lives there.
  if r == g.md.linkReg:
    lengError at, "`lr` holds the return address, which every `bl` overwrites " &
              "and the epilogue reads back", g.asmInfo
  if r == machine_cortexm.IP:
    lengError at, "`r12` is the assembler's own scratch: nifasm folds an " &
              "out-of-range operand through it at sites this back end never " &
              "sees, so a value left there dies to an instruction nobody emitted",
              g.asmInfo
  if r == g.md.produceBridge:
    lengError at, "`r8` is arkham's produce bridge — the register it can " &
              "always take when a value has to be staged", g.asmInfo
  if r == g.md.indirectResultReg:
    lengError at, "`r9` carries `&result` for a callee returning an aggregate " &
              "too wide for registers", g.asmInfo
  if r in {g.md.bridgeRegs[0], g.md.bridgeRegs[1]}:
    lengError at, "`" & name & "` is one of arkham's two staging bridges " &
              "(r10/r11): a folded memory operand has to be loaded somewhere, " &
              "and this target has no spare volatile at all", g.asmInfo
