#
#           Arkham — native code generator for Leng
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#

## What only AArch64 has: the exclusive-access atomics (`ldaxr`/`stlxr`, which
## carry their own ordering), the Linux `(syproc …)` declarations, whose
## syscall numbers are the asm-generic ones, and the registers an `.assembler`
## body may not pin. The shared load/store emitter reaches
## these qualified — `a64.emitAtomic` — so the target is visible at the call site.

import std / [assertions, tables]
import nifcore, nifcdecl
import "../core" / [asmslots, machinedesc, planner, programs, asmbuf,
                    context, diag, typeutil, mirrors, regbind]
import machine_a64 as machine
import emit
from symparser import derivedName

proc emitSyproc*(g: var CodeGen; sp: SyscallProc) =
  ## Emit a `(syproc :name (params …) (result …)? NR)` decl for a Linux syscall:
  ## params in the syscall ABI registers (x0–x5, identical to AAPCS64's arg regs),
  ## result in x0, and the AArch64 syscall number. A `svc` preserves every register
  ## but x0, so no `(clobber …)` is emitted (the `(svc)` marker marks x0 itself).
  ## Invoked inline at call sites via the `(svc 0)` marker; emits no code.
  var c = sp.decl
  c.into:
    inc c                                        # name
    var pc = c; skip c                           # params slot; c → return type
    g.ab.tree SyprocD:
      g.ab.symDef sp.asmName
      var idx = 0
      g.ab.tree ParamsD:
        if pc.kind == TagLit:                    # (params (param …) …)
          pc.into:
            while pc.hasMore:
              pc.into:                           # (param :name pragmas type)
                inc pc                           # name → positional pN.0
                skip pc                          # pragmas
                if idx >= g.md.intArgRegs.len:
                  raiseAssert "arkham a64: syscall with too many arguments"
                g.ab.tree ParamD:
                  g.ab.symDef g.paramName(idx)
                  g.ab.rawReg g.md.intArgRegs[idx]
                  g.genTypeBody(pc)
                while pc.hasMore: skip pc
              inc idx
      g.ab.tree ResultD:                         # c at the return type
        if not retIsVoid(c):
          g.ab.symDef g.lengSym(synth("ret.0"))
          g.ab.rawReg g.md.intRetReg
          g.genTypeBody(c)
      if sp.sysNrA64 < 0:
        # A row whose AArch64 column is `-1` (a legacy call the asm-generic ABI
        # dropped: `open`, `stat`, `fork`, …). Emitting it anyway would trap with
        # x8 = -1, i.e. a silent ENOSYS that surfaces as `fileExists` always false
        # rather than as a build error. std/posix routes each of these through the
        # `*at`/`*2` form under `linuxA64Raw`; reaching here means one was missed.
        raiseAssert "arkham a64: no AArch64 syscall for " & g.spelling(sp.asmName)
      g.ab.intLit sp.sysNrA64.int64
    while c.hasMore: skip c                       # drain the importc decl's pragmas + body

proc rejectReservedPin*(g: var CodeGen; at: Cursor; name: string; r: Reg) =
  ## The AArch64 registers an `.assembler` body may not pin (`asmproc.asmPinReg`),
  ## each refused by the ROLE that already lives there.
  if r == g.md.linkReg:
    lengError at, "`x30` is the link register: every `bl` overwrites it and " &
              "the epilogue reads it back", g.asmInfo
  if r == g.md.framePtrReg:
    lengError at, "`x29` is the frame pointer, which addresses the caller's " &
              "stack arguments for the whole body", g.asmInfo
  if r == g.md.indirectResultReg:
    lengError at, "`x8` carries `&result` for a callee returning an aggregate " &
              "too wide for registers", g.asmInfo
  if r in {R16, R17}:
    lengError at, "`" & name & "` is an assembler veneer register (IP0/IP1); " &
              "the linker writes it in branch thunks this back end never sees",
              g.asmInfo
  if r == R18:
    lengError at, "`x18` is the platform register and belongs to the OS, not " &
              "to this program", g.asmInfo

proc variadicTarget*(g: var CodeGen; asmName: SymId; slots: openArray[AsmSlot];
                     fixed: int): SymId =
  ## The symbol a call to the `{.varargs.}` extern `asmName` goes through: the
  ## extern's own name with the variadic tail's SHAPE folded in, registered in
  ## `g.variadicExterns` so the driver declares it. Two calls with the same shape
  ## share one declaration. On Darwin the slots are 8-byte words on Apple's stack
  ## (a double, an integer or pointer, a ≤16B aggregate's words, a larger one's
  ## pointer), so that is all the shape records; on Linux the same classes pick
  ## the tail's registers (`emitSignature`).
  var key = ""
  for s in slots.toOpenArray(fixed, slots.len - 1):
    case s.kind
    of AFloat: key.add 'f'
    of AMem:
      if s.size > g.md.aggrByRefThreshold: key.add 'r'
      else: key.add 'a' & $((s.size + 7) div 8)
    else: key.add 'i'
  let ex = externOf(g.prog, asmName)
  assert ex.asmName != NoSymId, "arkham a64: a variadic call to an unknown extern " & g.spelling(asmName)
  result = g.lengSym(derivedName(g.prog.cNameOfAsmName(asmName) & ".0", "cva" & key) & "." &
                     thisModuleSuffix(g.prog))
  for v in g.variadicExterns:
    if v.asmName == result: return
  g.variadicExterns.add VariadicExtern(asmName: result, extName: ex.extName, decl: ex.decl,
                                       tail: @(slots.toOpenArray(fixed, slots.len - 1)))
