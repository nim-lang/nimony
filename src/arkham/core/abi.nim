#
#           Arkham — native code generator for Leng
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#

## THE one parameter/argument classifier (chibicc's `assign_lvar_offsets`):
## `planCall` walks a signature's slots left to right ONCE and returns a
## `CallPlan` stating where every argument travels and how much of the register
## file / stack-argument area the call occupies. The allocator (`allocCall` /
## `allocParams`) and both emitters (signature emission, prologue param moves,
## stack-param loads, call-site marshalling) all consume the SAME plan, so their
## register counting cannot drift — historically the ABI bug generator: one site
## forgetting the hidden result pointer, the eightbyte span of a by-value
## aggregate, or the skip rule reclassified a parameter and miscompiled the call.
##
## The plan serves both directions: the CALLER view (one slot per argument
## expression) and the CALLEE view (one slot per declared parameter) — they are
## the same classification by construction.
##
## `retByRef` is stated by the CALLER of `planCall`, not derived here: on x86-64
## a >16B aggregate result reserves the first integer arg register (rdi) for the
## hidden result pointer; on AArch64 the pointer travels in x8, off the argument
## file. (Note: `allocCall` currently reserves the first GPR for `hiddenPtr` on
## BOTH arches — harmless, marshalling reads the allocator's placement — and the
## plan reproduces whatever the site states, so such quirks stay site-local and
## visible instead of being silently re-derived differently in six places.)

import nifcore, nifcdecl
import "../../lib/intrinsics"  # `IntrinsicTarget`, for `md.arch` comparisons
import asmslots, machinedesc, programs

type
  ParamPlace* = object
    ## Where ONE parameter / argument is passed. An element of `CallPlan.args`.
    ord*: int            ## param NAME ordinal (decoupled from the register index)
    onStack*: bool       ## passed on the stack rather than in registers
    isFloat*: bool       ## a float (xmm / v-register if register-passed)
    isAgg*: bool         ## an aggregate (AMem slot)
    byRef*: bool         ## aggregate larger than the threshold → a single pointer
    words*: int          ## target WORDS occupied. 1 for a pointer, a float, or a
                         ## by-ref aggregate; ceil(size/word) for a by-value
                         ## aggregate AND for a scalar wider than one word (an
                         ## `(i 64)` on a 32-bit target — a register pair)
    gpFirst*: int        ## register-passed int/aggregate: first GPR index
                         ## (registers = intArgRegs[gpFirst ..< gpFirst+words])
    fpIndex*: int        ## register-passed float: SIMD register index
    byteOff*: int        ## stack-passed: byte offset within the stack-argument area
    floatBits*: bool     ## a Win64 VARIADIC double in a register position: it travels
                         ## as its bit pattern in the GPR `gpFirst` (the callee's
                         ## `va_arg` reads the integer register), so it is placed as an
                         ## integer word and `isFloat` is false

  CallPlan* = object
    ## One signature's complete ABI assignment, computed ONCE by `planCall` and
    ## consumed by the allocator and both emitters.
    args*: seq[ParamPlace]
    retByRef*: bool      ## the first integer arg register carries a hidden result
                         ## pointer (shifts every GPR index and name ordinal by one)
    gpUsed*: int         ## exclusive end of the `intArgRegs` slice holding incoming
                         ## values (the hidden pointer + every register-passed word)
    fpUsed*: int         ## SIMD argument registers consumed
    hasStackArgs*: bool  ## any argument is stack-passed
    stackBytes*: int     ## bytes of the stack-argument area (8-rounded slots)

proc withTail*(fixed: seq[AsmSlot]; tail: openArray[AsmSlot]): seq[AsmSlot] =
  ## `fixed` followed by a variadic call shape's `tail` — the argument list
  ## `planCall` classifies for a variadic signature.
  result = fixed
  for s in tail: result.add s

proc planCall*(md: MachineDesc; slots: openArray[AsmSlot]; retByRef: bool;
               variadicFrom = -1): CallPlan =
  ## Classify `slots` (caller: one per argument expression; callee: one per
  ## declared parameter) against the target's argument registers. An aggregate
  ## that does not fit in the REMAINING integer arg registers goes ENTIRELY on
  ## the stack. A later, smaller arg can still take a register it left free, except
  ## on AArch64, whose C convention closes the integer registers there. Stack
  ## offsets round each slot up to one target WORD, matching nifasm's `alignedSize`
  ## (so the callee's load offset == the caller's `(arg)`); on the 64-bit targets
  ## that word is the familiar eightbyte.
  let w = wordSize()
  result = CallPlan(retByRef: retByRef)
  var gp = if retByRef: 1 else: 0
  var fp = 0
  var stackOff = 0
  var ord = if retByRef: 1 else: 0
  var idx = 0
  if md.argBlock:
    # AVR (see `MachineDesc.argBlock`): one register per argument while they last;
    # past the file, the LAST register carries the address of the overflow block and
    # every remaining argument is a word of it — `byteOff` is its offset there.
    let overflow = slots.len + gp > md.intArgRegs.len
    let regCount = if overflow: md.intArgRegs.len - 1 else: md.intArgRegs.len
    for s in slots:
      var pp = ParamPlace(ord: ord, words: 1)
      pp.isAgg = s.kind == AMem
      pp.byRef = pp.isAgg and md.passesByRef(s.size)
      if gp < regCount:
        pp.gpFirst = gp; inc gp
      else:
        pp.onStack = true; pp.byteOff = stackOff; stackOff += w
        result.hasStackArgs = true
      result.args.add pp
      inc ord
    result.gpUsed = if overflow: md.intArgRegs.len else: gp
    result.stackBytes = stackOff
    return
  for s in slots:
    var pp = ParamPlace(ord: ord)
    if variadicFrom >= 0 and idx >= variadicFrom and not md.positionalArgs:
      # Darwin AArch64: every argument past a `{.varargs.}` proc's declared
      # parameters travels on the stack, 8-byte slotted, no matter how many
      # argument registers are still free. This is the one place Apple's ABI
      # departs from AAPCS64 (which would keep filling x0–x7), and the callee —
      # libc's `open`/`printf`, compiled against Apple's rule — reads them from
      # there. Passing them in registers leaves it reading whatever the stack
      # happened to hold: `open`'s mode came out as garbage permission bits.
      pp.isFloat = s.kind == AFloat
      pp.isAgg = s.kind == AMem
      pp.byRef = pp.isAgg and md.passesByRef(s.size)
      pp.words = if pp.byRef or pp.isFloat: 1
                 else: max(1, (s.size + w - 1) div w)
      pp.onStack = true
      pp.byteOff = stackOff
      stackOff += (if pp.byRef or pp.isFloat: w else: (s.size + w - 1) and not (w - 1))
      result.hasStackArgs = true
      result.args.add pp
      inc ord
      inc idx
      continue
    inc idx
    if md.positionalArgs:
      # Win64: one POSITION per argument, whichever register file it uses. A
      # float at position `i` takes xmm`i` and leaves the `i`-th GPR unused; an
      # aggregate is one word, by value or as a pointer; every stack slot is 8
      # bytes. `gp` counts positions, and it is what `gpFirst`/`fpIndex` read.
      pp.isFloat = s.kind == AFloat
      pp.isAgg = s.kind == AMem
      pp.byRef = pp.isAgg and md.passesByRef(s.size)
      pp.words = 1
      if gp < md.intArgRegs.len:
        if pp.isFloat and variadicFrom >= 0 and idx - 1 >= variadicFrom:
          pp.isFloat = false; pp.floatBits = true; pp.gpFirst = gp
        elif pp.isFloat: (pp.fpIndex = gp; fp = gp + 1)
        else: pp.gpFirst = gp
        inc gp
      else:
        pp.onStack = true; pp.byteOff = stackOff; stackOff += w
        result.hasStackArgs = true
      result.args.add pp
      inc ord
      continue
    if s.kind == AMem:
      pp.isAgg = true
      pp.byRef = md.passesByRef(s.size)
      pp.words = if pp.byRef: 1 else: (s.size + w - 1) div w
      if gp + pp.words <= md.intArgRegs.len:
        pp.gpFirst = gp; gp += pp.words
      else:
        # AAPCS64 rule C.13: no later argument takes a register that is left over.
        if md.arch == tgA64: gp = md.intArgRegs.len
        pp.onStack = true; pp.byteOff = stackOff
        stackOff += (if pp.byRef: w else: (s.size + w - 1) and not (w - 1))
    elif s.kind == AFloat:
      pp.isFloat = true; pp.words = 1
      if fp < md.floatArgRegs.len:
        pp.fpIndex = fp; inc fp
      else:
        pp.onStack = true; pp.byteOff = stackOff; stackOff += w
    else:                               # scalar int / pointer
      # A scalar WIDER than one word travels in consecutive registers, exactly
      # as a by-value aggregate of the same size does — an `(i 64)` on a 32-bit
      # target is a register PAIR. On the 64-bit targets no scalar exceeds the
      # word, so this is `words = 1` there and the arm is unchanged.
      pp.words = max(1, (s.size + w - 1) div w)
      if gp + pp.words <= md.intArgRegs.len:
        pp.gpFirst = gp; gp += pp.words
      else:
        pp.onStack = true; pp.byteOff = stackOff
        stackOff += (s.size + w - 1) and not (w - 1)
    if pp.onStack: result.hasStackArgs = true
    result.args.add pp
    inc ord
  result.gpUsed = gp
  result.fpUsed = fp
  result.stackBytes = stackOff

proc paramSlots*(prog: var Program; paramsSlot: Cursor): seq[AsmSlot] =
  ## The `AsmSlot` of every declared parameter, in order — the callee-side input
  ## to `planCall`. `paramsSlot` is the `(params (param :name pragmas T)…)` node
  ## (a DotToken for an empty signature → `@[]`).
  ##
  ## A `{.varargs.}` proc's trailing `(varargs …)` marker param is not a
  ## parameter — it says where the variadic tail begins (`fixedParamCount`) and
  ## has no slot; it is left out.
  result = @[]
  if paramsSlot.kind != TagLit: return
  var pc = paramsSlot
  pc.into:
    while pc.hasMore:
      pc.into:                          # (param :name pragmas type)
        inc pc; skip pc                 # name, pragmas
        if not (pc.kind == TagLit and pc.typeKind == VarargsT):
          result.add slotOf(prog, pc)
        while pc.hasMore: skip pc

proc isWideScalar*(pl: ParamPlace): bool {.inline.} =
  ## A non-aggregate that still spans several registers: a 64-bit integer on a
  ## 32-bit target. Passed like a by-value aggregate (consecutive words), but it
  ## is a VALUE — the emitters that ask `isAgg` to decide "copy bytes" must ask
  ## this too, and the ones that ask it to decide "how many registers" want
  ## `words` on its own.
  not pl.isAgg and not pl.isFloat and pl.words > 1

proc gprAt*(md: MachineDesc; pl: ParamPlace; k = 0): Reg {.inline.} =
  ## The k-th integer argument register of a register-passed place.
  md.intArgRegs[pl.gpFirst + k]

proc incomingGprs*(md: MachineDesc; plan: CallPlan): set[Reg] =
  ## The integer argument registers `plan` puts a value in: the hidden result
  ## pointer and every register-passed word. Not a prefix of `intArgRegs` under a
  ## positional convention, where a float argument leaves its position's GPR unused
  ## — which is why this is a set and not `gpUsed`.
  result = default(set[Reg])
  if plan.retByRef: result.incl md.intArgRegs[0]
  for pl in plan.args:
    if not pl.isFloat and not pl.onStack:
      for k in 0 ..< pl.words: result.incl md.gprAt(pl, k)
