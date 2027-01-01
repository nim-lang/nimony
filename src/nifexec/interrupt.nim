#
#           nifexec — stopping a loop that does not end
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#

## Ctrl-C in a REPL: the first thread leaves what it does and starts `replLoop` again.
##
## The program has no part in it, a loop that computes something never looks up. But a
## thread cannot leave just anywhere: in the middle of the allocator it would leave a
## broken heap behind. So there are two ways, and which one is possible the stack tells:
##
## * Only the user's own procs are being executed: the thread goes on in `replLoop`.
## * They have called something else, say `echo` or `sleep`: that is to be completed. The
##   address it returns to becomes that of `replLoop`.
##
## An assignment or a call that changes a container is to be completed as well, as far as
## one can see it: not directly after a hook or a proc that has to do with memory. That is
## no guarantee: what is being assigned at that moment can be lost.

import std / [monotimes, os, strutils, times, tables]
import oldcode
import "../nifasm/core" / livestate
when defined(linux) and defined(amd64): import child_linux
elif defined(macosx) and defined(arm64): import child_macos
elif defined(windows) and defined(amd64): import child_windows

const
  LoopProc* = "replLoop"
  StepProc* = "replStep"

type
  Region = object
    start, stop: uint64
    name, calls: string
    isOwn: bool               ## a proc of the user, not a hook or an instance of a generic one
  Place = enum
    Idle, Left, WillLeave, NotNow

proc regions(state, module: string; old: seq[OldCode]): seq[Region] =
  result = @[]
  proc region(name: string; start, stop: uint64; calls: string): Region =
    Region(start: start, stop: stop, name: name, calls: calls,
           isOwn: name.endsWith("." & module) and name.count('.') == 2 and name[0] != '=')
  for name, p in load(state).procs: result.add region(name, p.vaddr, p.vaddr + uint64(p.size), p.calls)
  for o in old: result.add region(o.name, o.start, o.stop, o.calls)

proc find(rs: seq[Region]; address: uint64): int =
  for i, r in rs:
    if address >= r.start and address < r.stop: return i
  result = -1

proc isMidway(name: string): bool =
  ## Is it a hook, an instance of a generic proc or one that has to do with memory? What
  ## it does is part of an assignment or of a change to a container.
  name.startsWith("=") or name.count('.') > 2 or "alloc" in name.toLowerAscii

proc isSettled(r: Region; address: uint64): bool =
  ## Is the call that comes last before `address` something that is complete by itself?
  ## The start of a loop is never in the middle of an assignment.
  var last = ""
  var at = -1
  for part in r.calls.split(' '):
    let colon = part.find(':')
    if colon > 0:
      let e = parseInt(part.substr(0, colon - 1))
      if e > at and uint64(e) <= address - r.start:
        at = e
        last = part.substr(colon + 1)
  if last.startsWith(">"): last = last.substr(1)
  result = not isMidway(last)

type
  Frame = object
    slot: int                 ## where the stack has the address `region` goes on at
    region: int
    called: int               ## the proc that is called there, -1 if it is not known

proc leadsTo(rs: seq[Region]; i: int; callee: string; depth = 0): bool =
  ## Whether a call of the proc `i` can run `callee` in its place, by way of tail calls.
  if rs[i].name == callee: return true
  result = false
  if depth < 8:
    for part in rs[i].calls.split(' '):
      let at = part.find(":>")
      if at > 0:
        let name = part.substr(at + 2)
        if name == callee: return true
        for k in 0 ..< rs.len:
          if rs[k].name == name and leadsTo(rs, k, callee, depth + 1): return true

proc callers(c: Child; rs: seq[Region]; t: FirstThread): seq[Frame] =
  ## From the inside out up to `replLoop`. A stack has old addresses in it, too: one
  ## counts if there is a call before it that leads to the proc the frame before is of.
  result = @[]
  let here = find(rs, t.pc)
  var callee = if here >= 0: rs[here].name else: ""
  for i in -1 ..< t.stack.len:
    let w = if i < 0: t.link else: t.stack[i]
    let k = find(rs, w)
    if k < 0 or w == rs[k].start: continue
    let (isCall, target) = callBefore(c, w)
    if not isCall: continue
    let called = if target == 0: -1 else: find(rs, target)
    # Of an indirect call and one of a system library the target is not known.
    if (if called >= 0: leadsTo(rs, called, callee) else: target == 0 or callee.len == 0):
      result.add Frame(slot: i, region: k, called: called)
      callee = rs[k].name
      if rs[k].isOwn and callee.startsWith(LoopProc & "."): return
  result.setLen 0

proc leave(c: Child; rs: seq[Region]): Place =
  ## One attempt; the child is stopped.
  let t = firstThread(c)
  let frames = callers(c, rs, t)
  if frames.len == 0: return NotNow
  var entry = 0'u64
  for r in rs:
    # The newest version comes first; the one that runs is mostly an older one.
    if r.isOwn and r.name.startsWith(LoopProc & "."):
      entry = r.start
      break
  let here = find(rs, t.pc)
  # Who is the last of the others, seen from the inside? -1: the one at `pc`.
  var other = if here >= 0 and rs[here].isOwn: -2 else: -1
  var inStep = here >= 0 and rs[here].isOwn and rs[here].name.startsWith(StepProc & ".")
  for i, f in frames:
    if not rs[f.region].isOwn: other = i
    elif rs[f.region].name.startsWith(StepProc & "."): inStep = true
    # `replStep` can have left its place to what it calls last.
    if f.called >= 0 and rs[f.called].isOwn and rs[f.called].name.startsWith(StepProc & "."): inStep = true
  if not inStep: return Idle
  if other == -2:
    if not isSettled(rs[here], t.pc): return NotNow
    goOnAt c, entry, (t.sp + uint64(frames[^1].slot) * 8) and not 15'u64
    return Left
  let name = if other >= 0: rs[frames[other].region].name
             elif here >= 0: rs[here].name
             else: ""
  let slot = frames[other + 1].slot
  if isMidway(name) or slot < 0: return NotNow
  var address = default(array[8, byte])
  for b in 0 .. 7: address[b] = byte((entry shr (8 * b)) and 0xFF)
  writeMem c, t.sp + uint64(slot) * 8, address
  result = WillLeave

proc interrupt*(c: var Child; state, mainNif: string; old: seq[OldCode]): bool =
  ## True if the program is back in its loop or on its way.
  let module = mainNif.extractFilename.split('.')[0]
  let rs = regions(state, module, old)
  let start = getMonoTime()
  while true:
    stopAll c
    if c.ended: return true
    let late = (getMonoTime() - start).inMilliseconds
    let place = leave(c, rs)
    resumeAll c
    if place != NotNow: return true
    if late > 2000: return false
    let next = getMonoTime() + initDuration(milliseconds = 1 + late mod 7)
    while getMonoTime() < next and not c.ended: discard serve(c)
