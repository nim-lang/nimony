#
#           Arkham — planning a proc again
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this
#    distribution, for details about the copyright.
#

## The loop around a proc's allocation and emission, for both back ends: design.md,
## "Running out of registers".
##
## MODEL: proofs/replan.tla. `next` is its `Retry` action: the rollback, and the
## bounded counter that makes `Termination` hold.

when defined(nimony):
  {.feature: "assumeSync".}  # single-threaded tool state

import std / [assertions, tables, syncio]
import nifcore
import machinedesc, context
from stress import StressEnabled, stressAbandon

type
  AttemptMark* = object
    ## The module-level state emitting a proc can change. All other state in `CodeGen`
    ## is per proc, and set up again at the start of an attempt.
    rodata, labels, variadics: int

proc markAttempt*(g: CodeGen): AttemptMark =
  AttemptMark(rodata: g.rodata.len, labels: g.labelCount, variadics: g.variadicExterns.len)

proc rollback*(g: var CodeGen; m: AttemptMark) =
  ## An abandoned attempt leaves nothing behind: the next one emits what it would have
  ## emitted as the first. Its code needs nothing here, that was in a side buffer.
  for i in m.rodata ..< g.rodata.len:
    # A pooled constant whose blob goes away has to leave the pool as well, or the
    # next attempt names a blob nobody emits.
    var stale: seq[(int, int64)] = @[]
    for key, name in g.floatPool:
      if name == g.rodata[i][0]: stale.add key
    for key in stale: g.floatPool.del key
  g.rodata.shrink m.rodata
  g.variadicExterns.shrink m.variadics
  g.labelCount = m.labels

type
  Attempts* = object
    ## The attempts at one proc, see `next`.
    mark: AttemptMark
    round, limit: int

proc initAttempts*(g: var CodeGen): Attempts =
  let limit = when StressEnabled: g.md.withheldBound else: g.md.intCalleeSaved.len
  # `ARKHAM_STRESS_REPLAN` puts one abandoned attempt in front of the others.
  result = Attempts(mark: markAttempt(g), limit: limit,
                    round: if stressAbandon >= 0: -2 else: -1)
  g.ranDry = true

proc next*(g: var CodeGen; a: var Attempts): bool =
  ## Is another attempt needed? Then it is to withhold `a.reserve` registers.
  ##
  ## There are at most `limit + 1`: in the last one `canReplan` is false, and then
  ## `outOfRegs` fails instead of setting `ranDry`. Under stress the limit is what the
  ## machine promises to be enough, so a step that wants more is found although a
  ## shipped arkham would still have registers to give up.
  if not g.ranDry: return false
  rollback(g, a.mark)
  inc a.round
  assert a.round <= a.limit, "arkham: ran out of registers in the last attempt"
  when defined(arkhamReplanDbg):
    if a.round > 0: stderr.writeLine "REPLAN reserve=" & $a.round & " " & g.curProcName
  g.ranDry = false
  g.canReplan = a.round < a.limit
  g.abandonAfter = if a.round < 0: stressAbandon else: -1
  result = true

proc reserve*(a: Attempts): int {.inline.} = max(a.round, 0)

proc abandonStep*(g: var CodeGen) {.inline.} =
  ## `ARKHAM_STRESS_REPLAN`: run out at the statement it names.
  when StressEnabled:
    if g.abandonAfter > 0:
      dec g.abandonAfter
      if g.abandonAfter == 0: g.ranDry = true

proc abandonBody*(g: var CodeGen) {.inline.} =
  ## … or at the end of the body.
  when StressEnabled:
    if g.abandonAfter >= 0: g.ranDry = true
