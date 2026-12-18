## Dense-`case` shape detection shared by the computed-goto lowerings.

import std / algorithm
import nifcore, nifcdecl
import ./constdata

type
  CaseJmpShape* = object
    ## A `case` whose of-branches are one value each, covering `[lo, hi]`
    ## with no gap: slot `sel - lo` picks the branch.
    vals*: seq[(int64, Cursor)]   ## (branch value, body stmts), sorted by value
    lo*, hi*: int64
    hasElse*: bool
    elseAt*: Cursor

proc matchCaseJmp*(c: Cursor; minBranches: int; shape: var CaseJmpShape): bool =
  ## True when `c` is a dense `case` with at least `minBranches` of-branches,
  ## and fills `shape`. `minBranches` is the caller's break-even: the dispatch
  ## costs a fixed handful of instructions, a compare chain two per branch.
  var vals: seq[(int64, Cursor)] = @[]
  var elseAt = c
  var hasElse = false
  var probe = sub(c)
  skip probe
  while probe.hasMore:
    case probe.substructureKind
    of OfU:
      var b = sub(probe)
      var r = sub(b)
      var nvals = 0
      var v = 0'i64
      while r.hasMore:
        if r.kind == TagLit and r.substructureKind == RangeU:
          return false                       # a lo..hi range: not a single slot
        v = branchImm(r)
        inc nvals
      if nvals != 1:
        return false                         # `of 1, 3:` would need body duplication
      skip b                                 # past (ranges …) → the body stmts
      vals.add (v, b)
      skip probe
    of ElseU:
      hasElse = true; elseAt = probe; skip probe
    else: skip probe
  result = vals.len >= minBranches
  if result:
    vals.sort(proc (x, y: (int64, Cursor)): int = cmp(x[0], y[0]))
    for i in 1 ..< vals.len:                  # exactly dense: k, k+1, k+2, …
      if vals[i][0] != vals[i-1][0] + 1:
        result = false                       # a gap (or duplicate) breaks slot arithmetic
        break
  if result and (vals[0][0] < low(int32).int64 or vals[^1][0] > high(int32).int64):
    result = false                           # the rebase/compare fold imm32
  if result:
    shape = CaseJmpShape(vals: vals, lo: vals[0][0], hi: vals[^1][0],
                         hasElse: hasElse, elseAt: elseAt)
