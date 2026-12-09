#
#
#           Hexer Compiler
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this
#    distribution, for details about the copyright.
#

## ARC-specific optimizer.
##
## Elides `=wasMoved(x); =destroy(x)` pairs when analysis can prove that
## all relevant paths move the same location before destruction.

import std / [assertions, intsets, tables]
when defined(nimony):
  {.feature: "lenientnils".}
include ".." / lib / nifprelude
include ".." / lib / compat2
import ".." / nimony / [nimony_model, programs]
from ".." / lengc / leng_model import takeProcDecl
# `lab`/`jmp` are Leng-only tags, so `nimony_model.stmtKind` reports `NoStmt`
# for them. Compare raw tag ids instead of routing them through a `StmtKind`.
# Qualified-only: `LengStmt` shares field names such as `CallS` with
# `NimonyStmt`, so an unqualified import would be ambiguous.
from ".." / models / leng_tags import nil
import ".." / lib / symparser
import passes

type
  BasicBlockKind = enum
    BbOther, BbWhileStmt, BbBlockStmt

  BasicBlock = object
    wasMoved: Table[SymId, seq[int]]
      ## The positions of the pending `=wasMoved` calls, by the local each one
      ## moves. Only a whole local is tracked (see `analyse`), so a question
      ## about a location is one lookup of its symbol. A list of them was
      ## scanned at every symbol instead, which made a constructor of n
      ## elements, whose n moved temps stay pending to its end, quadratic.
    kind: BasicBlockKind
    hasReturn: bool
    label: SymId
    parent: ptr BasicBlock
    symToDel: seq[Cursor]

  Con = object
    somethingTodo: bool
    inFinally: int
    toDelete: IntSet
    jmpTargets: IntSet
    source: ptr TokenBuf

const
  NoLabel = SymId(0)

proc getAttachedOp(symId: SymId; attachedOp: var AttachedOp): bool =
  var name = pool.symBasename(symId)
  # A specialized hook is minted by `lifter.generateHookName` as
  # `=<hookName>_<typeKey>`, so cut the type key off. `hookName` also spells
  # the op in lower case, hence the second spelling of `wasmoved`/`sinkh`
  # below. Without both, every specialized hook was invisible here.
  var i = 0
  while i < name.len and name[i] != '_': inc i
  if i < name.len: name.setLen i

  attachedOp = case name
    of "=destroy": attachedDestroy
    of "=wasMoved", "=wasmoved": attachedWasMoved
    of "=trace": attachedTrace
    of "=copy": attachedCopy
    of "=sink", "=sinkh": attachedSink
    of "=dup": attachedDup
    else: return false
  result = true

func peelComparableArg(n: Cursor): Cursor =
  result = n
  while result.isTagLit:
    case result.exprKind
    of ExprX:
      var it = result
      it = sub(it)  # throwaway copy; bounds the walk under vpr
      while it.hasMore:
        if isLastSon(it):
          result = it
          break
        skip it
    of ConvKinds:
      inc result
      skip result # type argument
    of HaddrX, AddrX:
      inc result
    else:
      break

func nestedBlock(parent: var BasicBlock; kind = BbOther): BasicBlock =
  BasicBlock(
    wasMoved: default(Table[SymId, seq[int]]),
    kind: kind,
    hasReturn: false,
    label: NoLabel,
    parent: addr(parent),
    symToDel: @[]
  )

proc forgetPending(b: var BasicBlock) =
  ## Drops the pending `=wasMoved` calls of `b`. A fresh table rather than
  ## `clear`: `clear` costs the table's capacity, which never shrinks, and
  ## this runs at every `jmp` and at every label a `jmp` targets, for the
  ## block and every block around it. Dropping a table costs its capacity
  ## once; the new one grows only with what is added to it.
  if b.wasMoved.len > 0:
    b.wasMoved = default(Table[SymId, seq[int]])

proc returnStmt(b: var BasicBlock) =
  b.hasReturn = true
  var it = addr(b)
  while it != nil:
    it[].forgetPending()
    it = it.parent

proc joinStmt(b: var BasicBlock) =
  ## A label that some `jmp` targets is a join: the other predecessors need
  ## not have run the pending `=wasMoved` calls, so nothing survives it.
  var it = addr(b)
  while it != nil:
    it[].forgetPending()
    it = it.parent

proc labelOf(n: Cursor): SymId =
  ## The label of a `(lab :L)` or the target of a `(jmp L)`.
  result = NoLabel
  if n.isTagLit:
    var it = n
    it = sub(it)  # throwaway copy; bounds the peek under vpr
    if it.kind in {Symbol, SymbolDef}:
      result = it.symId

proc collectJmpTargets(targets: var IntSet; n: var Cursor) =
  case n.kind
  of TagLit:
    if n.cursorTagId == TagId(leng_tags.JmpS):
      let lab = labelOf(n)
      if lab != NoLabel: targets.incl int(lab)
      skip n
    else:
      n.into:
        while n.hasMore and n.kind != EofToken:
          collectJmpTargets(targets, n)
  else:
    inc n

proc addWasMoved(b: var BasicBlock; local: SymId; callPos: int) =
  b.wasMoved.mgetOrPut(local, newSeq[int]()).add callPos

proc addWasMoved(b: var BasicBlock; moved: Table[SymId, seq[int]]) =
  for local, calls in moved:
    for callPos in calls: b.addWasMoved(local, callPos)

proc invalidateWasMoved(c: var BasicBlock; x: Cursor) =
  ## Forgets the pending moves of the local the location `x` is; only one that
  ## peels to a symbol can be a tracked local.
  let loc = peelComparableArg(x)
  if loc.kind == Symbol:
    c.wasMoved.del loc.symId

proc mergeBasicBlockInfo(parent: var BasicBlock; this: BasicBlock) {.inline.} =
  if this.hasReturn:
    parent.forgetPending()
    parent.hasReturn = true
  elif this.symToDel.len > 0:
    parent.symToDel = this.symToDel
    for i in this.symToDel:
      invalidateWasMoved(parent, i)

proc intersect(summary: var Table[SymId, seq[int]]; branch: Table[SymId, seq[int]]) =
  ## The locals moved on both paths, each with the calls of both.
  var both = default(Table[SymId, seq[int]])
  for local, calls in summary:
    if branch.hasKey(local):
      var all = calls
      for callPos in branch.getOrQuit(local): all.add callPos
      both[local] = ensureMove(all)
  summary = ensureMove(both)

func isExhaustive(n: Cursor; exhaustiveKind: SubstructureKind): bool =
  var it = n
  if not it.isTagLit:
    return false
  it = sub(it)  # throwaway copy; bounds the walk under vpr
  var lastKind = NoSub
  while it.hasMore:
    lastKind = it.substructureKind
    skip it
  result = lastKind == exhaustiveKind

proc getCallInfo(n: Cursor; attachedOp: var AttachedOp; arg: var Cursor): bool =
  if not n.isTagLit:
    return false
  if n.exprKind notin CallKinds and n.stmtKind notin {CallS, CmdS, HcallS, CallstrlitS, InfixS, PrefixS}:
    return false
  var it = n
  it = sub(it)  # throwaway copy; bounds the peek under vpr
  if it.kind != Symbol:
    return false
  if not getAttachedOp(it.symId, attachedOp):
    return false
  inc it
  if not it.hasMore:
    return false
  arg = it
  result = true

proc wasMovedDestroyPair(c: var Con; b: var BasicBlock; d, darg: Cursor) =
  let loc = peelComparableArg(darg)
  if loc.kind == Symbol and b.wasMoved.hasKey(loc.symId):
    for callPos in b.wasMoved.getOrQuit(loc.symId):
      c.toDelete.incl callPos
    c.toDelete.incl cursorToPosition(c.source[], d)
    c.somethingTodo = true
    b.wasMoved.del loc.symId

proc analyse(c: var Con; b: var BasicBlock; n: var Cursor)

proc analyseChildren(c: var Con; b: var BasicBlock; n: var Cursor) =
  assert n.isTagLit
  n.into:
    while n.hasMore and n.kind != EofToken:
      let before = cursorToPosition(c.source[], n)
      analyse(c, b, n)
      if n.hasMore and n.kind != EofToken and cursorToPosition(c.source[], n) == before:
        skip n

proc analyse(c: var Con; b: var BasicBlock; n: var Cursor) =
  case n.kind
  of Symbol:
    b.invalidateWasMoved n
    b.symToDel.add n
    inc n
  of TagLit:
    if n.stmtKind in {ProcS, FuncS, ConverterS, MethodS, IteratorS, MacroS, TemplateS} or
        isDeclarative(n):
      skip n
      return

    var op = attachedDestroy
    var callArg = default(Cursor)
    var reverse = false
    if getCallInfo(n, op, callArg):
      case op
      of attachedWasMoved:
        # Only a whole local is tracked: the duplifier's pairs move and
        # destroy full variables, and a mention of the symbol in between is
        # what the `Symbol` case sees as a use. A path (a field, an element,
        # a coroutine frame slot) can be reached in between without naming
        # it, and a global by any call.
        let target = peelComparableArg(callArg)
        if target.kind == Symbol and isLocalName(pool.syms[target.symId]):
          b.addWasMoved(target.symId, cursorToPosition(c.source[], n))
        # Do not descend into the children of `=wasMoved`/`=destroy`. Their
        # argument *is* the location being tracked, and the `Symbol` case
        # counts every occurrence as a use and calls `invalidateWasMoved` —
        # so descending deleted the entry that was just added, one line above,
        # and no pair could ever be found.
        skip n
        return
      of attachedDestroy:
        if c.inFinally > 0 and b.hasReturn:
          discard
        else:
          c.wasMovedDestroyPair b, n, callArg
        skip n
        return
      of attachedSink:
        reverse = true
      of attachedDup, attachedCopy, attachedTrace:
        discard

    # `jmp`/`lab` carry the control flow that `try`/`return`/`break` had before
    # Leng lowering. They are Leng-only tags, so the `stmtKind` dispatch below
    # sees `NoStmt` and would walk them as plain statements — which lets a
    # `=wasMoved` pair with a `=destroy` that a jump can reach without it.
    let tag = n.cursorTagId
    if tag == TagId(leng_tags.JmpS):
      returnStmt(b)
      skip n
      return
    if tag == TagId(leng_tags.LabS):
      if c.jmpTargets.contains(int(labelOf(n))):
        joinStmt(b)
      skip n
      return
    if tag == TagId(leng_tags.IteS):
      # `(ite C T E|.)`: `IfS` below with one condition. The condition is not a
      # branch of its own; with a real else-branch the two arms are exhaustive.
      var wasMovedSet = default(Table[SymId, seq[int]])
      n.into:
        if n.hasMore: analyse(c, b, n)        # the condition
        var thenB = nestedBlock(b)
        if n.hasMore: analyse(c, thenB, n)
        mergeBasicBlockInfo(b, thenB)
        if n.hasMore and n.kind != DotToken:
          var elseB = nestedBlock(b)
          analyse(c, elseB, n)
          mergeBasicBlockInfo(b, elseB)
          wasMovedSet = move(thenB.wasMoved)
          wasMovedSet.intersect(elseB.wasMoved)
        while n.hasMore: skip n
      b.addWasMoved(wasMovedSet)
      return
    if tag == TagId(leng_tags.LoopS):
      # `(loop (stmts … (continue .X)))`: `WhileS` below; the `continue`'s
      # condition is read inside the body.
      n.into:
        if n.hasMore:
          var loopBody = nestedBlock(b, BbWhileStmt)
          analyse(c, loopBody, n)
          mergeBasicBlockInfo(b, loopBody)
        while n.hasMore: skip n
      return

    case n.stmtKind
    of AsgnS:
      n.into:
        var le = n
        skip n
        if n.hasMore:
          # analyse the rhs (advancing `n` so the scope is consumed) before
          # the lhs, mirroring evaluation order for wasMoved tracking.
          analyse(c, b, n)
          analyse(c, b, le)
    of IfS:
      let exhaustive = isExhaustive(n, ElseU)
      var wasMovedSet = default(Table[SymId, seq[int]])
      n.into:
        var i = 0
        while n.hasMore:
          var branch = nestedBlock(b)
          analyse(c, branch, n)
          mergeBasicBlockInfo(b, branch)
          if exhaustive:
            if i == 0:
              wasMovedSet = move(branch.wasMoved)
            else:
              wasMovedSet.intersect(branch.wasMoved)
          inc i
      b.addWasMoved(wasMovedSet)
    of CaseS:
      let exhaustive = isExhaustive(n, ElseU)
      var wasMovedSet = default(Table[SymId, seq[int]])
      n.into:
        if n.hasMore:
          analyse(c, b, n) # selector
        var i = 0
        while n.hasMore:
          var branch = nestedBlock(b)
          analyse(c, branch, n)
          mergeBasicBlockInfo(b, branch)
          if exhaustive:
            if i == 0:
              wasMovedSet = move(branch.wasMoved)
            else:
              wasMovedSet.intersect(branch.wasMoved)
          inc i
      b.addWasMoved(wasMovedSet)
    of TryS:
      n.into:
        while n.hasMore:
          var body = nestedBlock(b)
          analyse(c, body, n)
          mergeBasicBlockInfo(b, body)
    of WhileS:
      n.into:
        if n.hasMore:
          analyse(c, b, n) # cond
        if n.hasMore:
          var loopBody = nestedBlock(b, BbWhileStmt)
          analyse(c, loopBody, n)
          mergeBasicBlockInfo(b, loopBody)
    of BlockS:
      var blockBody = nestedBlock(b, BbBlockStmt)
      n.into:
        if n.kind == SymbolDef:
          blockBody.label = n.symId
        skip n
        if n.hasMore:
          analyse(c, blockBody, n)
          mergeBasicBlockInfo(b, blockBody)
    of BreakS:
      raiseAssert "BUG: `break` in Leng output: lengcgen never emits one"
    of RetS, RaiseS:
      analyseChildren(c, b, n)
      returnStmt(b)
    else:
      if n.substructureKind == FinU:
        inc c.inFinally
        analyseChildren(c, b, n)
        dec c.inFinally
      elif reverse:
        var sons: seq[Cursor] = @[]
        n.into:
          while n.hasMore:
            sons.add n
            skip n
        for i in countdown(sons.high, 0):
          var son = sons[i]
          analyse(c, b, son)
      else:
        analyseChildren(c, b, n)
  else: # atoms and suffix kinds; classic: also a physical ParRi
    inc n

proc opt(c: Con; n: var Cursor; dest: var TokenBuf; inList = false) =
  ## `inList`: `n` is a child of a `(stmts …)`/`(scope …)`. A deleted statement
  ## there simply goes — Leng lists carry no `.` holes. Anywhere else the node
  ## fills a fixed slot, and a `.` keeps the arity.
  case n.kind
  of TagLit:
    let pos = cursorToPosition(c.source[], n)
    if c.toDelete.contains(pos):
      if not inList: dest.addDotToken(n.info)
      skip n
    else:
      let isList = n.stmtKind in {StmtsS, ScopeS}
      takeInto dest, n:
        while n.hasMore:
          opt(c, n, dest, isList)
  else:
    dest.takeTree n

proc optimizeArc*(pass: var Pass) =
  var c = Con(
    somethingTodo: false,
    inFinally: 0,
    toDelete: initIntSet(),
    jmpTargets: initIntSet(),
    source: addr pass.buf
  )
  var targetScan = pass.n
  collectJmpTargets(c.jmpTargets, targetScan)
  var b = BasicBlock(
    wasMoved: default(Table[SymId, seq[int]]),
    kind: BbOther,
    hasReturn: false,
    label: NoLabel,
    parent: nil,
    symToDel: @[]
  )

  var analysis = pass.n
  analyse(c, b, analysis)

  var n = pass.n
  opt(c, n, pass.dest)

proc runArcoptBody(buf: var TokenBuf; moduleSuffix = ""; bits = 0) =
  var input = createTokenBuf(buf.len)
  swap(input, buf)
  var pass = initPass(ensureMove(input), moduleSuffix, "arcopt", bits)
  optimizeArc(pass)
  pass.finishPass()
  buf = ensureMove(pass.dest)

proc runArcoptTree(dest: var TokenBuf; n: var Cursor; moduleSuffix: string; bits: int) =
  case n.kind
  of TagLit:
    let tag = n.cursorTagId
    let info = n.info
    if n.stmtKind == ProcS:
      let d = takeProcDecl(n)
      dest.addParLe(tag, info)
      dest.addSubtree d.name
      dest.addSubtree d.params
      dest.addSubtree d.returnType
      dest.addSubtree d.pragmas
      if d.body.isTagLit and not hasPragma(d.pragmas, AssemblerP):
        # (an `{.assembler.}` body is machine code: nothing to optimize, and
        # its `while`/`break` are the back end's)
        var body = createTokenBuf(64)
        var b = d.body
        body.addSubtree b
        runArcoptBody(body, moduleSuffix, bits)
        var rb = beginRead(body)
        dest.addSubtree rb
      else:
        dest.addSubtree d.body
      dest.addParRi()
    else:
      dest.addParLe(n.cursorTagId, n.info)
      n.into:
        while n.hasMore:
          runArcoptTree(dest, n, moduleSuffix, bits)
      dest.addParRi()
  else:
    dest.takeTree n

proc runArcopt*(buf: var TokenBuf; moduleSuffix = ""; bits = 0) =
  ## Direct entry point for already generated NIFC buffers.
  var n = beginRead(buf)
  var dest = createTokenBuf(buf.len)
  runArcoptTree(dest, n, moduleSuffix, bits)
  buf = ensureMove(dest)
