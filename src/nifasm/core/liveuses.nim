#
#           nifasm — the NIF assembler
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#

## Which globals, types and procs a proc still gets to see from a given place on:
## what decides whether a global may move while the proc is being executed.
##
## All jumps go forward but the back edges of `(loop …)`. So a proc stopped at P can
## only reach what comes after the start of the outermost loop around P, and the
## LAST mention of each name is all there is to record.
##
## The record of a proc is `loops|uses`: the outermost loops as `start:stop` and the
## names as `end:name`, where `end` is behind the last instruction that mentions it.
## All positions are relative to the proc, separated by blanks.

import std / [tables, strutils]
import nifcore, nifmodules
import context, cursors, decls, tags, diagnostics, livestate, relocs, sem, model

proc isGlobalName(ctx: var GenContext; id: SymId): bool =
  if ctx.uses.isGlobal.hasKey(id): return ctx.uses.isGlobal.getOrDefault(id)
  var dots = 0
  for c in ctx.nameOf(id):
    if c == '.': inc dots
  result = dots >= 2
  ctx.uses.isGlobal[id] = result

proc collect(ctx: var GenContext; n: Cursor; res: var seq[SymId]) =
  ## The global names in `n`, and those in the types of the locals in it. Not what
  ## is in a nested `(stmts …)`: its instructions are looked at one by one.
  case n.kind
  of Symbol, SymbolDef:
    let id = getSymId(n)
    if ctx.uses.locals.hasKey(id):
      for g in ctx.uses.locals.getOrDefault(id): res.add g
    elif isGlobalName(ctx, id): res.add id
  of TagLit:
    if n.tag == StmtsTagId: return
    var k = n
    k.into:
      while k.hasMore:
        collect ctx, k, res
        skip k
  else: discard

proc declareLocals(ctx: var GenContext; n: Cursor) =
  ## Every node that starts with a definition: its name stands for the types in it.
  if n.kind != TagLit: return
  var k = n
  var first = true
  k.into:
    while k.hasMore:
      if first and k.kind == SymbolDef and n.tag != ProcTagId:
        let id = getSymId(k)
        var types = ctx.uses.locals.getOrDefault(id)
        var last = n                            # only what follows on this level
        last.into:
          skip last
          while last.hasMore:
            if last.kind in {TagLit, Symbol}: collect ctx, last, types
            if n.tag == WithregTagId: break     # the type; its body follows
            skip last
          while last.hasMore: skip last
        ctx.uses.locals[id] = types
      first = false
      declareLocals ctx, k
      skip k

proc flush(ctx: var GenContext) =
  if ctx.uses.pending.len == 0: return
  let here = ctx.buf.createLabel()
  ctx.buf.defineLabel(here)
  for id in ctx.uses.pending: ctx.uses.current.last[id] = int(here)
  ctx.uses.pending.setLen 0

proc beginUses*(ctx: var GenContext; decl: Cursor; id: SymId) =
  ctx.uses.locals = initTable[SymId, seq[SymId]]()
  ctx.uses.current = ProcUses(last: initOrderedTable[SymId, int]())
  ctx.uses.pending.setLen 0
  ctx.uses.id = id
  ctx.uses.active = true
  declareLocals ctx, decl

proc endUses*(ctx: var GenContext; decl: Cursor) =
  flush ctx
  # What is passed in registers can be used without its name.
  var signature: seq[SymId] = @[]
  var d = decl
  d.into:
    skip d
    while d.hasMore:
      if d.kind == TagLit and d.tag in {ParamsTagId, ResultTagId}:
        collect ctx, d, signature
      skip d
  ctx.uses.pending = signature
  flush ctx
  let stop = ctx.buf.createLabel()
  ctx.buf.defineLabel(stop)
  if lenient(): ctx.uses.current.loops.add (-1, int(stop))
  ctx.uses.active = false
  ctx.uses.procs[ctx.uses.id] = move ctx.uses.current

proc noteUses*(ctx: var GenContext; n: Cursor) =
  ## To be called before the code of `n` is generated.
  if not ctx.uses.active: return
  flush ctx                                     # of the one before
  if n.kind != TagLit: return
  case n.tag
  of StmtsTagId, ScopeTagId, PrepareTagId, WithregTagId: discard "look at their parts"
  of CallTagId, TailcallTagId, ExtcallTagId:
    ctx.uses.pending.add ctx.callContext.target
  else:
    var names: seq[SymId] = @[]
    collect ctx, n, names
    ctx.uses.pending = names

proc ownValue*(ctx: var GenContext; dest: Cursor) =
  ## An address is about to be made under the name `dest`: whatever its register held
  ## for another name is gone, so `(kill dest)` may clear it.
  if ctx.live.enabled and dest.kind == Symbol:
    let sym = ctx.scope.lookup(getSymId(dest))
    if sym != nil and sym.kind == skVar and sym.reg != InvalidTagId: sym.ownsReg = true

proc isInnerLoop*(ctx: GenContext): bool =
  ## Whether the loop that begins here is in another one of the same proc.
  result = false
  for k in countdown(ctx.loops.len - 1, 0):
    if ctx.loops[k].owner.len > 0: break
    if ctx.loops[k].stop < 0: return true

template inLoop*(ctx: var GenContext; body: untyped) =
  let outermost = ctx.uses.active and ctx.uses.loopStart < 0
  if outermost:
    let start = ctx.buf.createLabel()
    ctx.buf.defineLabel(start)
    ctx.uses.loopStart = int(start)
  body
  if outermost:
    let stop = ctx.buf.createLabel()
    ctx.buf.defineLabel(stop)
    ctx.uses.current.loops.add (ctx.uses.loopStart, int(stop))
    ctx.uses.loopStart = -1

proc usesOf*(ctx: GenContext; id: SymId; labelPos: Table[int, int]; start: int): string =
  result = ""
  if not ctx.uses.procs.hasKey(id): return
  let u = ctx.uses.procs.getOrDefault(id)
  for (a, b) in u.loops:
    if result.len > 0: result.add ' '
    result.add $(if a < 0: 0 else: labelPos.getOrDefault(a) - start) & ":" &
               $(labelPos.getOrDefault(b) - start)
  result.add '|'
  var first = true
  for g, lab in u.last:
    if not first: result.add ' '
    first = false
    result.add $(labelPos.getOrDefault(lab) - start) & ":" & liveName(ctx.nameOf(g))
