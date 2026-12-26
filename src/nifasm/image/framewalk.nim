#
#           nifasm — which words of a stack are in use
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#

## The third reader of `dwarf.ProcUnwind`: `.eh_frame` is for a debugger and
## `tracetable` for the program itself, this is for `nifexec`, which stops a program
## and has to know what its calls in progress still refer to. It gets the facts as text,
## through the record of the running program (`core/livestate`).
##
## A stack is full of what earlier calls left in the parts of a frame that nothing was
## written to since. Of such a word nobody can tell whether it is still of use, except
## for a return address: those of the calls in progress are at places that follow from
## the size of each frame, so one that is anywhere else belongs to a call that is over.
##
## Unlike a stack trace, which starts at a call, this starts wherever a thread was
## stopped. So the prologue and the epilogue matter here, for the innermost proc.

import std / [tables, strutils, algorithm]
from "../core/livestate" import number

type
  FrameRow* = object
    at*: int                  ## from this byte of the proc on …
    cfaOff*: int              ## … its return address is at SP + this - 8; 0: not known
  StoppedStack* = object
    ## That of a stopped thread.
    pc*: uint64
    link*: uint64             ## the link register, 0 on a machine without one
    words*: seq[uint64]       ## from the stack pointer on
  FrameProc = object
    start, stop: uint64
    rows: seq[FrameRow]
  FrameTable* = object
    procs: seq[FrameProc]     ## by address
    known: Table[uint64, bool]

proc encode*(rows: seq[FrameRow]): string =
  result = ""
  for r in rows:
    if result.len > 0: result.add ' '
    result.add $r.at & ":" & $r.cfaOff

proc decode(rows: string): seq[FrameRow] =
  result = @[]
  for r in rows.splitWhitespace:
    let colon = r.find(':')
    result.add FrameRow(at: number(r.substr(0, colon - 1)), cfaOff: number(r.substr(colon + 1)))

proc add*(t: var FrameTable; start: uint64; size: int; rows: string) =
  ## A proc of the program, with its `encode`d rows. `finish` has to follow.
  if not t.known.hasKeyOrPut(start, true):
    t.procs.add FrameProc(start: start, stop: start + uint64(size), rows: decode(rows))

proc finish*(t: var FrameTable) =
  t.procs.sort(proc (a, b: FrameProc): int = cmp(a.start, b.start))

proc find(t: FrameTable; address: uint64): int =
  ## The proc `address` is in, or -1.
  var lo = 0
  var hi = t.procs.len
  while lo < hi:
    let mid = (lo + hi) div 2
    if t.procs[mid].start <= address: lo = mid + 1
    else: hi = mid
  if lo > 0 and address < t.procs[lo-1].stop: lo - 1 else: -1

proc isInside(t: FrameTable; address: uint64): bool =
  ## Whether it can only be a return address. The start of a proc can be the value of
  ## a variable.
  let i = find(t, address)
  result = i >= 0 and t.procs[i].start != address

proc cfaOff(t: FrameTable; pc: uint64; innermost: bool): int =
  ## 0: not known.
  result = 0
  # A call can be the last instruction of a proc, when it does not return. Then the
  # return address is in no proc or at the start of another one, and a new thread is
  # at the start of one, too. To tell those apart is not worth it.
  if not innermost and not isInside(t, pc): return
  let i = find(t, pc)
  if i < 0: return
  let at = int(pc - t.procs[i].start)
  for r in t.procs[i].rows:
    # What follows a call is not executed yet.
    if r.at < at or (innermost and r.at == at): result = r.cfaOff

proc wordsInUse*(t: FrameTable; s: StoppedStack): seq[uint64] =
  ## What the thread executes, returns to and may still use otherwise. From the first
  ## frame on that `t` does not know, that is every word there is.
  result = @[s.pc]
  if s.link != 0: result.add s.link
  var first = 0
  var pc = s.pc
  var innermost = true
  while true:
    let size = cfaOff(t, pc, innermost)
    if size < 8 or size mod 8 != 0 or first + size div 8 > s.words.len: break
    let last = first + size div 8 - 1
    for i in first ..< last:
      if not isInside(t, s.words[i]): result.add s.words[i]
    pc = s.words[last]
    result.add pc
    first = last + 1
    innermost = false
  for i in first ..< s.words.len: result.add s.words[i]
