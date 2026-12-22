#
#           Arkham — the emitter's transient-register budget
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#

## The accounting behind design.md, "Making the reservation a bound instead of a
## measurement". Both back ends have a small set of registers the ALLOCATOR never
## assigns, which the emitter draws transients from; what differs is only how the
## set is spelled and how much of it is GUARANTEED.
##
##  * the RISC targets reserve `md.bridgeRegs` outright — capacity and guarantee
##    are the same number, at least `EmitterBridgeDemand` (exactly that on RV32,
##    one more on both Arm targets);
##  * x86-64 reserves ONE (R11) and treats the ABI volatiles as extra capacity
##    when they happen to be free, so its capacity is dynamic and larger than its
##    guarantee.
##
## Neither number is a limit. A step that finds no register has the proc planned again
## (design.md, "Running out of registers"); what is checked here is that every step
## gives back what it took.

when defined(nimony):
  {.feature: "assumeSync".}  # single-threaded tool state

import std / assertions
import machinedesc, context

const BridgeCheck* = defined(arkhamStress) or defined(arkhamBridgeCheck) or
                     not defined(release)
  ## Whether the budget assertions are compiled in. ON in a debug build and in
  ## every `-d:arkhamStress` binary — the pool-dry pass is exactly where the
  ## margin is thin — and OFF in a shipped release build, where they would cost a
  ## register walk per recursive emit call for a property the stress pass has
  ## already established over the whole corpus.

var tightCompositions*: int = 0
  ## How many times a step was entered with less than its DECLARED worst case
  ## GUARANTEED. A declaration is static and demand is not, so this is "unproven",
  ## not "wrong" — made an error it would reject compositions that provably never
  ## bite, ignored it would hide the ones that eventually will.

proc bridgeScopePush*(g: var CodeGen; demand: BridgeDemand; what: string;
                      live, guaranteed: int) =
  ## Open a declared scope. A step entered with less than its declaration guaranteed
  ## is only COUNTED: it may not take that many on this path, and if it does and there
  ## is none, the proc is planned again (design.md, "Running out of registers").
  if live + ord(demand) > guaranteed:
    inc tightCompositions
  g.bridgeScopes.add (base: live, cap: ord(demand), what: what)

proc bridgeScopePop*(g: var CodeGen; live: int; held: string) =
  ## Close it, checking the step gave back exactly what it took. A LEAK is not a
  ## crash and never would be — the register stays bound and the next step
  ## silently runs with one fewer, until something far away asserts.
  let sc = g.bridgeScopes.pop()
  if g.ranDry: return      # placeholders: nothing of this proc is kept
  when not defined(nimony):
    # (Under Nimony `raiseAssert` quits rather than unwinds, so there is no
    # failure in flight to defer to.)
    if getCurrentException() != nil:
      # Unwinding already. A step abandoned mid-way has of course not released its
      # registers, so the leak below is a CONSEQUENCE of the failure in flight and
      # raising it here would replace the real diagnostic with a derived one —
      # which is exactly what it did on first use.
      return
  if live > sc.base:
    raiseAssert "arkham " & g.md.targetName & ": bridge leak — " & sc.what &
      " left " & $(live - sc.base) & " of its " & $sc.cap &
      " declared transient(s) still held (" & held & ") in proc " &
      g.curProcName & ". Every take needs its release on every path out."

proc bridgeRaise*(g: var CodeGen; demand: BridgeDemand; what: string;
                  guaranteed: int) =
  ## Widen the innermost declaration for the rest of the current step, for a
  ## demand a step only discovers as it runs. Not a new scope: the registers are
  ## taken by one proc and released by another, a lifetime that deliberately
  ## spans several and belongs to the enclosing step, so it is that step's
  ## declaration that has to grow — and it reverts when that step's scope pops.
  if g.bridgeScopes.len > 0 and ord(demand) > g.bridgeScopes[^1].cap:
    g.bridgeScopes[^1].cap = ord(demand)
    g.bridgeScopes[^1].what = what
    if g.bridgeScopes[^1].base + ord(demand) > guaranteed:
      inc tightCompositions
