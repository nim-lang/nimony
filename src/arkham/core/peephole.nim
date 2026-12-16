#
#           Arkham — native code generator for Leng
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#

## A peephole pass over the FINISHED asm-NIF, run between the emitters and
## `render`.
##
## Why here and not in the emitters: the shapes below are produced by half a
## dozen unrelated paths (a store's rhs, an argument's marshalling, a `(var …)`
## initializer), each of which asks for a value in a register because that is
## almost always what it needs. Teaching every one of them the exception is six
## edits and a seventh path tomorrow; recognising the finished shape is one.
##
## Why it is safe: the pass rewrites the very NIF that nifasm then type-checks.
## It cannot produce a silent miscompile of the kind a bit-level peephole can —
## an operand it types wrongly is an assembly-time ERROR, naming the proc and
## the node. Every rule below is therefore stated as "this node is exactly that
## node with one operand substituted", never as a machine-level equivalence.
##
## The value table follows `shoggoth/trackers.nim`: facts are recorded per
## symbol and INVALIDATED at every point that could change them, and nothing is
## carried across a boundary where control flow could rejoin. This pass is the
## degenerate (straight-line) case of that — it never merges branches — so a
## fact lives only inside one sibling list, and the liveness question it needs
## is answered from the whole proc, not from the window.
##
## "From the whole PROC" is load-bearing and was not free: the scratch names are
## `tmpN.0`, and the counter behind them RESTARTS in every proc, so one SymId is
## every proc's `tmp0.0` at once. Answered from the whole buffer, `deadAfter`
## reads the next proc's `(rebind :tmp0.0 …)` — a definition, therefore benign —
## as proof that THIS proc's `tmp0.0` is dead, and folds away a store the value
## is still read from. `procLimit` is what confines the answer; see it for what
## that miscompiled.

import std / [tables, assertions]
import nifcore
import "../../nifasm/core" / [tags, decls]

when defined(arkhamPeepDbg):
  import std / syncio
  var dbgCand*, dbgPair*: int

type
  Occ = object
    pos: int         ## token index of a mention of the symbol
    benign: bool     ## a `(kill …)` operand or a definition — i.e. NOT a read

  Occs = Table[SymId, seq[Occ]]

  Cfg* = object
    ## What the target can do, decided once by the caller.
    immAnyDest*: bool ## the target carries an immediate into ANY `mov`
                      ## destination
    fuseFlags*: bool  ## the target has condition flags a compare can be
                      ## folded into

const
  ZeroBranch = {BeqTagId, BneTagId}
    ## Branches that read only Z. `adds3`/`subs3` set Z from the same result
    ## word the `cmp 0` tested; every other condition also reads C/V/N, which
    ## the flag-setting arithmetic sets differently.
  FlagReader = {BeqTagId, BneTagId, BltTagId, BleTagId, BgtTagId, BgeTagId,
                BloTagId, BlsTagId, BhiTagId, BhsTagId,
                CseleqTagId, CselneTagId, CselleTagId, CselgtTagId, CselgeTagId,
                CselloTagId, CsellsTagId, CselhiTagId, CselhsTagId, CselltTagId,
                CseteqTagId, CsetneTagId, CsetltTagId, CsetleTagId, CsetgtTagId,
                CsetgeTagId, CsetloTagId, CsetlsTagId, CsethiTagId, CsethsTagId,
                IteTagId}
    ## Everything that reads the condition flags on the targets the fold runs
    ## on: a conditional branch, a condition-select/set, or an if-then-else on
    ## a hardware condition.

proc collectOccs(buf: var TokenBuf; c: var Cursor; parentIsKill: bool; occs: var Occs) =
  ## Every mention of every symbol, in token order, tagged with whether it is a
  ## READ. `(kill x)` and a definition are not reads, and they are what lets a
  ## value be declared dead without a liveness analysis of our own: arkham kills
  ## each scratch binding at its last use, so the kill IS the liveness statement.
  case c.kind
  of Symbol:
    occs.mgetOrPut(c.symId, @[]).add Occ(pos: cursorToPosition(buf, c), benign: parentIsKill)
    inc c
  of SymbolDef:
    occs.mgetOrPut(c.symId, @[]).add Occ(pos: cursorToPosition(buf, c), benign: true)
    inc c
  of TagLit:
    let isKill = c.tag == KillTagId
    c.loopInto:
      collectOccs(buf, c, isKill, occs)
  else:
    inc c

proc deadAfter(occs: Occs; s: SymId; pos, limit: int): bool =
  ## Is `s` dead after token `pos`, asking only up to `limit` (the end of the
  ## enclosing proc)? True when its next mention there is not a read.
  ## Conservative by construction: an unknown symbol, one whose next mention is
  ## a plain operand, and one with no further mention IN THIS PROC all answer
  ## false.
  let lst = occs.getOrDefault(s)
  for o in lst:
    if o.pos > pos: return o.pos < limit and o.benign
  false                       # nothing follows: the binding outlives the proc's
                              # view here, so do not assume it is dead

proc movImmDest(c: Cursor; dst: var SymId; imm: var Cursor): bool =
  ## Is `c` a `(mov <symbol> <immediate>)`? `imm` is left at the value node so the
  ## caller can copy it verbatim — an `(intlit)`, or `(nil)`, whose *type* is the
  ## whole point of copying rather than re-synthesizing it.
  if c.kind != TagLit or c.tag != MovTagId: return false
  var b = sub(c)
  if not b.hasMore or b.kind != Symbol: return false
  dst = b.symId
  skip b
  if not b.hasMore: return false
  if b.kind in {IntLit, UIntLit} or (b.kind == TagLit and b.tag == NilTagId):
    imm = b
    skip b
    result = not b.hasMore   # exactly two children
  else:
    result = false

proc immFoldable(imm: Cursor): bool =
  ## x86 carries an immediate into MEMORY only as a sign-extended imm32
  ## (`mov r/m64, imm32`), and whether a destination IS memory is not readable
  ## from the node: a bare symbol is a stack slot or a register home depending on
  ## a `(var …)` far above. So the width rule is applied unconditionally — a
  ## 64-bit constant keeps its materializing `mov`, which is one instruction
  ## either way. (Learned from nifasm: "Immediate too large for memory move".)
  case imm.kind
  of IntLit: imm.intVal >= low(int32).int64 and imm.intVal <= high(int32).int64
  of UIntLit: imm.intVal >= 0 and imm.intVal <= high(int32).int64
  else: true                       # `(nil)` is a zero

proc movFromSym(c: Cursor; src: SymId; destNode: var Cursor): bool =
  ## Is `c` a `(mov <anything> src)` whose SOURCE is exactly the symbol `src`?
  ## `destNode` is left at the destination operand. "Exactly" matters: a source
  ## wrapped in a `(cast …)` is a different node and is left alone.
  if c.kind != TagLit or c.tag != MovTagId: return false
  var b = sub(c)
  if not b.hasMore: return false
  destNode = b
  skip b
  if not b.hasMore or b.kind != Symbol or b.symId != src: return false
  skip b
  result = not b.hasMore

proc cmpZero(c: Cursor; d: SymId): bool =
  ## Is `c` `(cmp d 0)`?
  if c.kind != TagLit or c.tag != CmpTagId: return false
  var b = sub(c)
  if not b.hasMore or b.kind != Symbol or b.symId != d: return false
  skip b
  if not b.hasMore or b.kind != IntLit or b.intVal != 0: return false
  skip b
  not b.hasMore

proc zBranch(c: Cursor): bool =
  ## A branch on the zero flag. `adds`/`subs` set Z exactly like the `cmp 0`
  ## they replace; the other conditions also read C/V/N, which differ.
  c.kind == TagLit and c.tag in ZeroBranch

type
  FlagFate = enum
    ffUnknown,  ## the scan ran out of instructions before deciding
    ffDead,     ## a flag write or a merge point: the old flags are unreadable
    ffRead      ## something reads the flags the fold would change

const
  FlagWriter = {CmpTagId, Adds3TagId, Adcs3TagId, Subs3TagId, Sbcs3TagId}
    ## The AArch64 instructions that define NZCV.
  FlagMerge = {LabTagId, LoopTagId, IteTagId, JtrueTagId, CasejmpTagId,
               BTagId, BlTagId, BxTagId, BlxTagId, RetTagId, JmpTagId,
               CallTagId, ExtcallTagId, TailcallTagId, SvcTagId}
    ## Control flow after which the flags no longer follow from the code above:
    ## a merge point, a jump, or a call (the AArch64 ABI does not preserve NZCV).

proc scanFlags(c: Cursor): FlagFate =
  ## What becomes of the flags along the instructions starting at `c`: read,
  ## overwritten (or merged away), or the list ends first. Follows the token
  ## order into nested nodes, which is the order the instructions run in.
  var c = c
  while c.hasMore:
    if c.kind == TagLit:
      let t = c.tag
      if t in FlagReader: return ffRead
      if t in FlagWriter or t in FlagMerge: return ffDead
      var inner = c
      var r = ffUnknown
      inner.peekInto:
        r = scanFlags(inner)
      if r != ffUnknown: return r
    skip c
  ffUnknown

proc as3Operand(c: Cursor): bool =
  ## What `adds3`/`subs3` can take as their second source: a register, or an
  ## immediate AArch64's 12-bit field encodes.
  case c.kind
  of Symbol: true
  of IntLit: c.intVal in 0'i64 .. 4095
  of UIntLit: uintVal(c) <= 4095'u64
  else: false

proc matchArithZero(c: Cursor; dst: var Cursor; rhs: var Cursor;
                    isSub: var bool): bool =
  ## Is `c` a destructive `(add d K)` / `(sub d K)` immediately followed by
  ## `(cmp d 0)`? `dst`/`rhs` are left at the arithmetic's operands.
  if c.kind != TagLit: return false
  let t = c.tag
  if t != AddTagId and t != SubTagId: return false
  var b = sub(c)
  if not b.hasMore or b.kind != Symbol: return false
  dst = b
  skip b
  if not b.hasMore: return false
  rhs = b
  skip b
  if b.hasMore or not as3Operand(rhs): return false
  isSub = t == SubTagId
  var cmp = c
  skip cmp
  # `skip` past the end of the sibling list lands on the parent's next node
  # with `rem == 0`; the compare must be a real sibling, not that.
  if not cmp.hasMore: return false
  cmpZero(cmp, dst.symId)

type
  FlagFold = object
    ## A matched `arith + cmp 0 + b<z>` window, ready to emit.
    dst, rhs: Cursor
    isSub: bool

proc matchFlagFold(arith, branch, after: Cursor; fold: var FlagFold): bool =
  ## Is `arith` `(add|sub d K)` followed by `(cmp d 0)`, `branch` a `b<z>`, and
  ## nothing after it reads the flags? Z survives the rewrite exactly; C/V/N
  ## are what a later reader could see differently.
  matchArithZero(arith, fold.dst, fold.rhs, fold.isSub) and
    zBranch(branch) and scanFlags(after) != ffRead

proc emitFlagFold(dest: var TokenBuf; fold: FlagFold) =
  ## `(adds3|subs3 d d K)` -- the flag-setting form of the arithmetic the
  ## compare was testing.
  dest.openTag(TagId(ord(if fold.isSub: Subs3TagId else: Adds3TagId)))
  dest.addSubtree fold.dst
  dest.addSubtree fold.dst
  dest.addSubtree fold.rhs
  dest.closeTag()

proc trList(buf: var TokenBuf; c: var Cursor; dest: var TokenBuf; occs: Occs;
            limit: int; folded: var int; cfg: Cfg)

proc trNode(buf: var TokenBuf; c: var Cursor; dest: var TokenBuf; occs: Occs;
            limit: int; folded: var int; cfg: Cfg)

proc foldMovImm(buf: var TokenBuf; c: var Cursor; dest: var TokenBuf;
                occs: Occs; limit: int; folded: var int): bool =
  ## `(mov D imm)` + `(mov X D)` with D dead ⇒ `(mov X imm)`. The scratch
  ## register's `(rebind …)` above stays: it is a naming directive, costs no
  ## machine code, and its `(kill …)` below still balances it.
  var dst = SymId(0)
  var immNode = c
  if not movImmDest(c, dst, immNode): return false
  when defined(arkhamPeepDbg): inc dbgCand
  var la = c
  skip la
  var destNode = la
  when defined(arkhamPeepDbg):
    if la.hasMore and movFromSym(la, dst, destNode): inc dbgPair
  if not (la.hasMore and movFromSym(la, dst, destNode) and
          immFoldable(immNode) and
          # PAST the consumer, not at it: the consumer's own source operand is a
          # mention of `dst`, and asking from its start position finds that one.
          deadAfter(occs, dst, cursorToPosition(buf, la) + subtreeWidth(la) - 1,
                    limit)):
    return false
  dest.openTag la.cursorTagId
  dest.addSubtree destNode
  dest.addSubtree immNode
  dest.closeTag()
  inc folded
  skip c                 # the materializing mov
  skip c                 # the consumer
  true

proc foldSiblingFlags(buf: var TokenBuf; c: var Cursor; dest: var TokenBuf;
                      occs: Occs; limit: int; folded: var int;
                      cfg: Cfg): bool =
  ## `(add|sub d K) (cmp d 0) (b<z>)` -> `(adds3|subs3 d d K) (b<z>)`.
  var br = c
  skip br                 # the compare
  skip br                 # the branch
  if not br.hasMore: return false   # the compare was the list's last sibling
  var after = br
  skip after
  var fold = FlagFold(dst: c, rhs: c)
  if not matchFlagFold(c, br, after, fold): return false
  emitFlagFold(dest, fold)
  skip c                  # the arithmetic
  skip c                  # the compare
  trNode(buf, c, dest, occs, limit, folded, cfg)
  inc folded
  true

proc foldLoopFlags(buf: var TokenBuf; c: var Cursor; dest: var TokenBuf;
                   occs: Occs; limit: int; folded: var int;
                   cfg: Cfg): bool =
  ## `(loop (stmts … (add|sub d K) (cmp d 0)) (b<z>))` -- the rotated loop,
  ## whose back-edge branch reads the compare's flags. Same rewrite, same
  ## argument as `foldSiblingFlags`.
  if c.kind != TagLit or c.tag != LoopTagId: return false
  var body = c
  var branch = c
  var n = 0
  var it = c
  it.loopInto:
    if n == 0: body = it
    elif n == 1: branch = it
    inc n
    skip it
  if n != 2 or body.kind != TagLit or body.tag != StmtsTagId: return false
  var prev = body
  var last = body
  var cnt = 0
  var bw = body
  bw.loopInto:
    prev = last
    last = bw
    inc cnt
    skip bw
  if cnt < 2: return false
  var after = c
  skip after
  var fold = FlagFold(dst: body, rhs: body)
  if not matchFlagFold(prev, branch, after, fold): return false
  # A reader at the top of the body sees the PREVIOUS iteration's flags.
  if scanFlags(body) == ffRead: return false
  dest.openTag c.cursorTagId
  dest.openTag body.cursorTagId
  var rem = cnt - 2
  var emitBody = body
  emitBody.into:
    while rem > 0:
      trList(buf, emitBody, dest, occs, limit, folded, cfg)
      dec rem
    while emitBody.hasMore: skip emitBody
  emitFlagFold(dest, fold)
  dest.closeTag()                            # the body
  trNode(buf, branch, dest, occs, limit, folded, cfg)
  dest.closeTag()                            # the loop
  skip c                                     # the whole loop is consumed
  inc folded
  true

proc trNode(buf: var TokenBuf; c: var Cursor; dest: var TokenBuf; occs: Occs;
            limit: int; folded: var int; cfg: Cfg) =
  if c.kind == TagLit:
    # A `(proc …)` head is where the scratch-name counter restarts, so it is
    # also where the liveness question has to stop looking: everything inside
    # this subtree asks about `tmp0.0` and means THIS proc's.
    let inner =
      if c.tag == ProcTagId:
        cursorToPosition(buf, c) + subtreeWidth(c)
      else: limit
    dest.openTag c.cursorTagId
    c.loopInto:
      trList(buf, c, dest, occs, inner, folded, cfg)
    dest.closeTag()
  else:
    dest.addSubtree c
    inc c

proc trList(buf: var TokenBuf; c: var Cursor; dest: var TokenBuf; occs: Occs;
            limit: int; folded: var int; cfg: Cfg) =
  ## One step of a sibling walk, with the lookahead the rules need.
  if cfg.immAnyDest and foldMovImm(buf, c, dest, occs, limit, folded): return
  if cfg.fuseFlags:
    if foldLoopFlags(buf, c, dest, occs, limit, folded, cfg): return
    if foldSiblingFlags(buf, c, dest, occs, limit, folded, cfg): return
  trNode(buf, c, dest, occs, limit, folded, cfg)

proc peephole*(buf: var TokenBuf; cfg: Cfg): int =
  ## Rewrite `buf` in place; returns the number of instructions removed.
  ##
  ## `cfg.immAnyDest` states that the target can carry an immediate into ANY
  ## `mov` destination. x86-64 can (`mov r/m, imm32`); AArch64 cannot — a store
  ## there is `str <reg>, [addr]` with no immediate form, so the constant has to
  ## reach a register regardless and folding would only move the work, not
  ## remove it. Since a bare-symbol destination is a stack slot or a register
  ## home depending on a `(var …)` far above, the two cannot be told apart HERE;
  ## the target answers for both.
  var occs = initTable[SymId, seq[Occ]]()
  block:
    var c = beginRead(buf)
    while c.hasMore:
      collectOccs(buf, c, false, occs)
    endRead c
  var res = createTokenBuf(buf.len, buf.pool, buf.tags)
  result = 0
  block:
    var c = beginRead(buf)
    while c.hasMore:
      trList(buf, c, res, occs, buf.len, result, cfg)
    endRead c
  buf = ensureMove res
  when defined(arkhamPeepDbg):
    stderr.writeLine "PEEP cand=" & $dbgCand & " pair=" & $dbgPair & " folded=" & $result
