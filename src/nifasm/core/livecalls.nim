#
#           nifasm — the NIF assembler
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#

## Where the calls in a proc end and where its loops begin: what tells `nifexec` whether
## a thread is between the parts of an assignment when Ctrl-C is to stop it. This only
## takes labels, no code is generated for it.
##
## The record of a proc is `end:name` for every call, where `end` is behind it, and
## `start:` for every loop. A tail call is `end:>name`: who it calls returns to the caller of
## this proc, whose stack frame is gone. Positions are relative to the proc, separated by blanks.

import std / tables
import nifcore
import context, cursors, decls, relocs, tags, livestate

proc flush(ctx: var GenContext) =
  if not ctx.calls.isPending: return
  ctx.calls.isPending = false
  let here = ctx.buf.createLabel()
  ctx.buf.defineLabel(here)
  ctx.calls.procs.mgetOrPut(ctx.calls.id, @[]).add (int(here), ctx.calls.pending, ctx.calls.isTail)

proc beginCalls*(ctx: var GenContext; id: SymId) =
  ctx.calls.id = id
  ctx.calls.isPending = false
  ctx.calls.active = true

proc endCalls*(ctx: var GenContext) =
  flush ctx
  ctx.calls.active = false

proc noteCalls*(ctx: var GenContext; n: Cursor) =
  ## To be called before the code of `n` is generated.
  if not ctx.calls.active: return
  flush ctx                                     # the one before
  if n.kind != TagLit: return
  case n.tag
  of CallTagId, TailcallTagId, ExtcallTagId:
    ctx.calls.isPending = true
    ctx.calls.pending = ctx.callContext.target
    ctx.calls.isTail = n.tag == TailcallTagId
  of LoopTagId:
    ctx.calls.isPending = true
    ctx.calls.pending = SymId(0)
    ctx.calls.isTail = false
  else: discard

proc callsOf*(ctx: GenContext; id: SymId; labelPos: Table[int, int]; start: int): string =
  result = ""
  for (lab, target, isTail) in ctx.calls.procs.getOrDefault(id):
    if result.len > 0: result.add ' '
    result.add $(labelPos.getOrDefault(lab) - start) & ":"
    if isTail: result.add '>'
    if target != SymId(0): result.add liveName(ctx.nameOf(target))
