#
#
#           Hexer Compiler
#        (c) Copyright 2025 Andreas Rumpf
#
#    See the file "license.txt", included in this
#    distribution, for details about the copyright.
#

##[
Move analyser: "is this read of a location its *last* read?".

The analysis runs **directly on the Final IR** (`doc/final_ir.md`) — the form
every hexer pass reads and writes — instead of translating the module into a
second, goto-based representation first.

What that translation used to cost: `controlflow.nim` built a whole parallel
`TokenBuf` for the module, plus a `srcMap` side-channel mapping every CF token
back to the source token it came from, plus a `FindStartIndex` that inverted
`srcMap` so the query expression could be *found again* in the copy. Three data
structures whose only job was to undo the translation — and the side-channel
reached into the CF builder itself, which had to keep it aligned through every
buffer it moved or truncated.

None of that is needed once the walk happens on the analysed buffer itself: the
query is already a cursor into it, so its position is the answer `findStart`
used to compute. Final IR is close enough to a flat instruction stream that the
one thing the goto form really provided — "what runs next" — is recovered from a
single `parents` array (token position -> position of the enclosing tag), built
once per module:

- `(stmts …)` / `(scope …)`  — the next sibling, else whatever follows the block
- `(ite cond then else)`     — the condition forks into both branches
- `(loop body)`              — falling off the body is the back-edge
- `(continue .)`             — the back-edge, taken explicitly
- `(jmp L)` / `(lab L)`      — forward and scoped, so a walk up the chain
- `(case sel (of …)* (else …)?)` — the selector forks into the branches
- `(try body (except …)* (fin …)?)` — body and handlers are all successors
- `(ret v)` / `(raise v)`    — read `v`, then the path ends
- `(corofor call body…)`     — `call` once, then `body` zero or more times;
                               `cps` lowers it, so it is still here for the
                               duplifier and the destroyer

Reasoning about the same tree the duplifier rewrites also removes a whole class
of bug: the goto form could impose an evaluation order that a later pass then
contradicted (see the `AndX`/`OrX` note in `xelim.isComplex`).
]##

import std / [assertions, intsets, tables]

include ".." / lib / nifprelude
include ".." / lib / compat2
import ".." / nimony / [nimony_model, decls, programs]
import ".." / finalir / finalir_model

type
  RootOfMode* = enum
    CanFollowDerefs, CannotFollowDerefs, CanFollowCalls

  MoverContext* = object
    ## Per-pass context. `parents` is built once, lazily, from the buffer the
    ## pass is reading; it does not change while the pass runs.
    parents: seq[int32]
      ## `parents[i]` is the position of the tag whose subtree directly
      ## contains token `i`, or -1 for the root. This is what makes "what runs
      ## after this subtree" answerable from any position in the middle of the
      ## tree, which is what a flat goto stream gave for free.
    occurrenceSlot: Table[uint64, int32]
      ## A name's entry in `occurrences`, by `nameKey`.
    occurrences: seq[seq[int32]]
      ## The positions of the `Symbol` tokens of each name, ascending.
      ## `containsRoot` finds a read only at a token that names the root, so a
      ## range of tokens that names no root needs no scan. Without it a query
      ## scanned every operand after its read: each of the n elements of a
      ## constructor, one statement, scanned all those after it.
    labelSlot: Table[uint64, int32]
      ## A label name's entry in `labels`, by `nameKey`.
    labels: seq[seq[int32]]
      ## The positions of the `(lab L)` statements of each label name,
      ## ascending: what `jmpLanding` looks a `(jmp L)` up in.
    stopSlot: Table[int32, int32]
      ## A routine's entry in `walkStops`, by the routine's position (-1 for
      ## the code outside every routine).
    walkStops: seq[seq[int32]]
      ## For each routine, the positions, ascending, of the tags whose
      ## innermost enclosing routine it is and at which `execStmt` would stop
      ## a walk without having found a read, were it to run one: a `jmp` that
      ## does not resolve, and the `LoweredStmts`, which it crashes on. Not
      ## every entry can be reached (a `LoweredStmts` tag in an expression,
      ## or under another one, is never run as a statement); every tag a walk
      ## can stop at is one. `readsNothingFrom` does not skip a walk that
      ## could reach one.
    built: bool

proc rootTokenOf(n: Cursor; mode = CanFollowDerefs): Cursor =
  ## The token `rootOf` reads the root from: a `Symbol` when the location has
  ## a root, anything else when it has none.
  var n = n
  while true:
    case n.exprKind
    of DerefX, HderefX, PatX:
      if mode == CannotFollowDerefs:
        break
      inc n
    of DotX, TupatX, AtX, ArratX, AddrX, HaddrX:
      inc n
    of ConvKinds:
      inc n
      skip n # type part
    of BaseobjX:
      inc n
      skip n # type part
      skip n # skip intlit
    of CallKinds:
      if mode == CanFollowCalls:
        inc n
        skip n # skip fn and continue with the first argument.
        # This is exactly what we want for `addr mgetorPut(table, key)` so
        # that we can mark `table` as aliased.
      else:
        break
    of NoExpr, ErrX, SufX, ParX, NilX, InfX, NeginfX, NanX, FalseX, TrueX,
       AndX, OrX, XorX, NotX, NegX, SizeofX, CanFormCyclesX, SupportsCopyMemX, AlignofX, OffsetofX, OconstrX,
       AconstrX, BracketX, CurlyX, CurlyatX, KvX, OvfX, AddX, SubX, SuccX, PredX, MulX,
       DivX, ModX, ShrX, ShlX, BitandX, BitorX, BitxorX, BitnotX, EqX, NeqX,
       LeX, LtX, CchoiceX, OchoiceX, PragmaxX, QuotedX, DdotX, NewrefX,
       NewobjX, TupX, TupconstrX, SetconstrX, TabconstrX, AshrX, CompilesX, StaticX,
       DeclaredX, DefinedX, AstToStrX, BindSymX, BindSymNameX, InstanceofX,
       HighX, LowX, TypeofX, UnpackX, FieldsX, FieldpairsX, EnumtostrX,
       IsmainmoduleX, InstantiationinfoX, DefaultobjX, DefaulttupX,
       DefaultdistinctX, Delay0X, SuspendX, ExprX, DoX, PlussetX, MinussetX,
       MulsetX, XorsetX, EqsetX, LesetX, LtsetX, InsetX, CardX, EmoveX,
       DestroyX, DupX, CopyX, WasmovedX, SinkhX, TraceX, InternalTypeNameX,
       InternalFieldPairsX, FailedX, IsX, EnvpX, ToClosureX, PluginCallX:
      break
  result = n

proc rootOf*(n: Cursor; mode = CanFollowDerefs): SymId =
  let n = rootTokenOf(n, mode)
  if n.kind == Symbol:
    result = n.symId
  else:
    result = NoSymId

proc nameKey(n: Cursor): uint64 {.inline.} =
  ## The name the `Symbol`/`SymbolDef` token `n` spells, as a key that tokens
  ## of one buffer agree on exactly when their names do: the token's payload.
  ## nifcore writes a spelling as one payload only (inline up to
  ## `StrInlineMaxLen` bytes, a pool id beyond; `internedSymToken`), so equal
  ## payloads mean equal `symId`s. Unlike `symId` this does not add an inline
  ## name to the pool. The order in which names enter the pool numbers every
  ## `SymId` created after them, and later passes emit tables keyed by `SymId`
  ## in an order that follows the numbers (`emitVTables`, the coroutine frames):
  ## an index that interned every name of the module up front changed their
  ## output.
  combinedPayload(n)

proc sameTreesIgnoreArrayIndexes*(a, b: Cursor): bool =
  var a = a
  var b = b
  if a.kind != b.kind: return false
  case a.kind
  of TagLit:
    if a.cursorTagId != b.cursorTagId: return false
    if a.exprKind in {PatX, ArratX}:
      # compare the accessed object only, not the array indexes:
      inc a
      inc b
      result = sameTreesIgnoreArrayIndexes(a, b)
    else:
      a = sub(a)
      b = sub(b)
      while true:
        if a.hasMore != b.hasMore: return false
        if not a.hasMore: break
        if not sameTreesIgnoreArrayIndexes(a, b): return false
        skip a
        skip b
      result = true
  of Symbol, SymbolDef:
    result = a.symId == b.symId
  of IntLit:
    result = a.intVal == b.intVal
  of UIntLit:
    result = a.uintVal == b.uintVal
  of FloatLit:
    result = a.floatVal == b.floatVal
  of StrLit, Ident:
    result = a.strId == b.strId
  of CharLit:
    result = a.uoperand == b.uoperand
  of DotToken:
    result = true
  else:
    # ParRi/close (classic) or a stray suffix (nifcore); unreachable in a walk.
    result = true

proc accessDepth(n: Cursor; r: SymId): int =
  ## How many `dot`/`tupat` accessors `n` chains off the bare root `r`; -1 for
  ## any other shape (a deref, an index, a call, a different root, ...).
  ##
  ## Both `(dot OBJ FIELD …)` and `(tupat OBJ INDEX)` lay out as: the accessor
  ## tag, then OBJ, then the selector (the field symbol, or the index literal),
  ## so one `inc` steps from an accessor to its OBJ.
  var n = n
  result = 0
  while n.kind == TagLit and n.exprKind in {DotX, TupatX}:
    inc result
    inc n
  if n.kind != Symbol or n.symId != r: result = -1

func accessorAt(n: Cursor; depth, level: int): Cursor =
  ## The accessor `level` steps out from the root in a chain of `depth`.
  result = n
  for _ in 0 ..< depth - 1 - level: inc result

proc disjointDirectField(tree: Cursor; r: SymId; x: Cursor): bool =
  ## True if `tree` and `x` are field/index paths off the moved root `r` that
  ## are statically disjoint: walking out from `r`, the first accessor where
  ## they differ names a different field (`dot`) or tuple index (`tupat`). So
  ## `(dot r other)` vs `(dot r field)`, and equally the nested
  ## `(tupat (tupat r 1) 1)` vs `(tupat (tupat r 1) 0)` that unpacking a
  ## raising call's `(ErrorCode, (A, B))` result produces. Such a location can
  ## never alias `x`, so the scan may skip it whole. A path that is a prefix of
  ## the other, or anything through a deref or an array index, returns false,
  ## so the conservative scan still runs (and still catches whole-object reads
  ## and deref-of-root).
  result = false
  if tree.kind != TagLit or x.kind != TagLit: return
  let td = accessDepth(tree, r)
  let xd = accessDepth(x, r)
  if td <= 0 or xd <= 0: return
  for level in 0 ..< min(td, xd):
    let a = accessorAt(tree, td, level)
    let b = accessorAt(x, xd, level)
    if a.exprKind != b.exprKind: return false
    var sa = a
    inc sa
    skip sa                     # accessor -> OBJ -> selector
    var sb = b
    inc sb
    skip sb
    # An `if` chain rather than a `case`, for the reason `xelim.trExprToLabel`
    # gives: an accessor whose selector is not static stays "may alias".
    if a.exprKind == DotX:
      if sa.kind != Symbol or sb.kind != Symbol: return false
      if sa.symId != sb.symId: return true
    else:
      if sa.kind != IntLit or sb.kind != IntLit: return false
      if sa.intVal != sb.intVal: return true

proc containsRoot(tree: var Cursor; x: Cursor): bool =
  ## True if `tree` contains a read whose location can alias `x` (the location
  ## being moved out of): the whole root `r`, the exact field, a sub-path, or a
  ## read through a deref of `r`. Statically-disjoint sibling fields/indices of
  ## `r` are skipped — they cannot alias `x` (see `disjointDirectField`).
  let r = rootOf(x)
  # scan also correct for `r == NoSymId`:
  result = false
  case tree.kind
  of Symbol:
    if tree.symId == r:
      result = true
    inc tree
  of TagLit:
    if disjointDirectField(tree, r, x):
      # A sibling field/index that cannot alias `x`: skip the whole subtree.
      skip tree
    elif tree.exprKind == DotX:
      tree.into:
        if containsRoot(tree, x):
          result = true
        while tree.hasMore:
          skip tree
    elif tree.substructureKind == KvU:
      tree.into:
        skip tree # key ignored for object construction!
        while tree.hasMore:
          if containsRoot(tree, x):
            result = true
    else:
      tree.loopInto:
        if containsRoot(tree, x):
          result = true
  else:
    inc tree

# ------------------- navigating the Final IR ---------------------------

type
  NodeClass = enum
    ## How a node's children relate to control flow. Only this much of the
    ## grammar matters for "what runs next".
    ncOther      ## an expression, or a statement whose operands all run
    ncStmtList   ## `stmts`/`scope`: children are consecutive statements
    ncRoutine    ## a routine: its body is a control-flow boundary
    ncLoop       ## `(loop body)`: falling off `body` is the back-edge
    ncCorofor    ## `(corofor call body…)`: after `call` and after the body,
                 ## the body may run (again) or the loop may end
    ncIte        ## `(ite cond then else)` / `(itec …)`
    ncCase       ## `(case sel (of …)* (else …)?)`
    ncTry        ## `(try body (except …)* (fin …)?)`
    ncBranch     ## `of`/`else`/`except`/`fin`: the body is the last child
    ncExit       ## `ret`/`raise`: evaluating the operand is the last thing
                 ## that happens on this path

const
  StmtListKinds = {StmtsS, ScopeS, UnpackdeclS, StaticstmtS}
  BlockLikeKinds = StmtListKinds + {PragmaxS}
    ## `pragmax` joins them for `classify` only: its children are statements, so
    ## a child that completes continues with the next one. `execStmt` still
    ## enters it past the pragma list.
  RoutineKinds = {ProcS, FuncS, IteratorS, ConverterS, MethodS, MacroS, TemplateS}
  BranchKinds = {OfU, ElseU, ExceptU, FinU}
  LoweredStmts = {IfS, WhenS, WhileS, ForS, BlockS, BreakS, AsmS, DeferS}
    ## What `finalir.nim` lowered (its header lists the forms that remain): a
    ## pass that leaves one behind regressed the normal form, and `execStmt`
    ## crashes on it.
  SelectorOnlyExprs = {DotX, DdotX, TupatX, BaseobjX}
    ## Accessors whose trailing operands are a field name, a tuple index or an
    ## inheritance depth — never a read. `containsRoot` skips them for the same
    ## reason; the sibling scan in `afterNode` must too.

func classify(n: Cursor): NodeClass =
  case n.stmtKind
  of BlockLikeKinds, AlwaysS: result = ncStmtList
  of RoutineKinds: result = ncRoutine
  of CaseS: result = ncCase
  of TryS: result = ncTry
  of RetS, RaiseS: result = ncExit
  of NoStmt:
    case n.finalIrKind
    of IteV: result = ncIte
    of LoopV: result = ncLoop
    else:
      if n.substructureKind in BranchKinds: result = ncBranch
      else: result = ncOther
  of CallS, CmdS, GvarS, TvarS, VarS, ConstS, ResultS, GletS, TletS, LetS,
     CursorS, PatternvarS, TypeS, EmitS, AsgnS, ContinueS, LabS, JmpS, YldS,
     PragmasS, InclS, ExclS, IncS, DecS, IncludeS, ImportS, ImportasS, FromimportS,
     ImportexceptS, ExportS, ExportexceptS, CommentS, DiscardS, AssumeS,
     AssertS, InvariantS, CallstrlitS, InfixS, PrefixS, HcallS, BindS, MixinS, UsingS:
    # Nothing here forks or joins: whatever follows the node follows the
    # statement. `jmp`/`lab`/`continue` are transfers `execStmt` resolves by
    # name, not by where they sit, so they need no class of their own.
    result = ncOther
  of CoroforS: result = ncCorofor
  of LoweredStmts:
    # `execStmt` `bug`s on one; until then it is a node like any other.
    result = ncOther

proc at(base: Cursor; pos: int32): Cursor {.inline.} = base +! int(pos)

proc endOf(base: Cursor; pos: int32): int32 {.inline.} =
  pos + int32(subtreeWidth(at(base, pos)))

proc firstChild(base: Cursor; pos: int32): int32 {.inline.} =
  pos + int32(tokenWidth(at(base, pos)))

proc lastChild(base: Cursor; pos: int32): int32 =
  ## -1 when the tag at `pos` has no children at all, so a caller never reads
  ## past the subtree.
  let fin = endOf(base, pos)
  result = -1
  var p = firstChild(base, pos)
  while p < fin:
    result = p
    p = endOf(base, p)

proc enclosingLoop(m: MoverContext; base: Cursor; pos: int32): int32 =
  ## The `(loop …)` or `(corofor …)` a `(continue .)` at `pos` belongs to,
  ## or -1.
  result = -1
  var child = pos
  while true:
    let par = m.parents[child]
    if par < 0: break
    let p = at(base, par)
    if p.finalIrKind == LoopV or p.stmtKind == CoroforS:
      result = par
      break
    if p.stmtKind in RoutineKinds: break
    child = par

proc firstAtOrAfter(s: openArray[int32]; pos: int32): int =
  ## The index of the first entry of the ascending `s` that is `pos` or more.
  var lo = 0
  var hi = s.len
  while lo < hi:
    let mid = (lo + hi) div 2
    if s[mid] < pos: lo = mid + 1
    else: hi = mid
  result = lo

proc jmpLanding(m: MoverContext; base: Cursor; jmpPos: int32): int32 =
  ## Where the `(jmp L)` at `jmpPos` lands, or -1. `jmp` is forward-only and
  ## scoped (the header of `finalir.nim`), so its `(lab L)` is a *later direct
  ## child* of one of the enclosing statement lists — the same guarantee
  ## `destroyer.collectLabels` relies on. Resolving it this way rather than
  ## through a module-wide name->position table is what keeps two routines
  ## that mint the same label name apart; `labels` only narrows the search to
  ## the labels of that name.
  result = -1
  let target = at(base, firstChild(base, jmpPos))
  if target.kind != Symbol: return
  let slot = m.labelSlot.getOrDefault(nameKey(target), -1'i32)
  if slot < 0: return
  var child = jmpPos
  while true:
    let par = m.parents[child]
    if par < 0: break
    let p = at(base, par)
    if classify(p) == ncStmtList:
      let fin = endOf(base, par)
      var i = firstAtOrAfter(m.labels[slot], endOf(base, child))
      while i < m.labels[slot].len and m.labels[slot][i] < fin:
        if m.parents[m.labels[slot][i]] == par:
          return m.labels[slot][i]
        inc i
    if p.stmtKind in RoutineKinds: break
    child = par

proc pushHandlers(m: MoverContext; base: Cursor; tryPos: int32;
                  pcs: var seq[int32]) =
  ## Push the `(except …)`/`(fin …)` children of the `(try …)` at `tryPos`.
  let fin = endOf(base, tryPos)
  var b = endOf(base, firstChild(base, tryPos)) # past the protected body
  while b < fin:
    pcs.add b
    b = endOf(base, b)

proc pushEnclosingHandlers(m: MoverContext; base: Cursor; pos: int32;
                           pcs: var seq[int32]) =
  ## A query that sits *inside* a `try` can still be followed by that `try`'s
  ## handlers: the walk never passed the `(try …)` itself, so nothing pushed
  ## them. (The goto form modelled this edge only for a walk that entered the
  ## `try` from outside.)
  var child = pos
  while true:
    let par = m.parents[child]
    if par < 0: break
    let p = at(base, par)
    if p.stmtKind in RoutineKinds: break
    if p.stmtKind == TryS and at(base, child).substructureKind != FinU:
      pushHandlers(m, base, par, pcs)
    child = par

proc mayName(m: MoverContext; x: Cursor; a, b: int32): bool =
  ## False when no token in `[a, b)` names the root of `x`: then `containsRoot`
  ## finds no read of `x` there, and the range needs no scan.
  let r = rootTokenOf(x)
  if r.kind != Symbol: return true # `containsRoot` decides
  let slot = m.occurrenceSlot.getOrDefault(nameKey(r), -1'i32)
  if slot < 0: return false
  let i = firstAtOrAfter(m.occurrences[slot], a)
  result = i < m.occurrences[slot].len and m.occurrences[slot][i] < b

proc afterNode(m: MoverContext; base: Cursor; pos: int32; x: Cursor;
               pcs: var seq[int32]; otherUsage: var Cursor): bool =
  ## `pos` has just been evaluated: push where control goes next. While walking
  ## out of the enclosing *expression* the operands that still run as part of
  ## the same statement are scanned — `f(a, g(a))` reads `a` twice. Returns
  ## false (and sets `otherUsage`) as soon as a read of `x` is found.
  result = true
  var child = pos
  while true:
    let par = m.parents[child]
    if par < 0: return                # ran off the buffer: nothing follows
    let p = at(base, par)
    let parEnd = endOf(base, par)
    let childEnd = endOf(base, child)
    case classify(p)
    of ncStmtList:
      if childEnd < parEnd:
        pcs.add childEnd              # the next statement of the block
        return
      child = par                     # block finished: continue after it
    of ncRoutine:
      return                          # a routine body ends the walk
    of ncLoop:
      pcs.add firstChild(base, par)   # the back-edge
      return
    of ncCorofor:
      let bodyPos = endOf(base, firstChild(base, par))
      if child != firstChild(base, par) and childEnd < parEnd:
        pcs.add childEnd              # the next statement of the body
        return
      # the iterator call or a pass through the body is over: the iterator
      # may yield again (run the body) or finish (continue after the loop)
      if bodyPos < parEnd: pcs.add bodyPos
      child = par
    of ncIte:
      if childEnd >= parEnd:
        child = par                   # nothing follows the arm
      elif child == firstChild(base, par):
        # the condition has been evaluated: both arms are successors
        pcs.add childEnd              # then-part
        let elsePos = endOf(base, childEnd)
        if elsePos < parEnd and not at(base, elsePos).isDotToken:
          pcs.add elsePos
          return
        child = par                   # no else-part: fall through
      else:
        child = par                   # an arm finished: continue after the ite
    of ncCase:
      if child == firstChild(base, par):
        var b = childEnd
        var exhaustive = false
        while b < parEnd:
          if at(base, b).substructureKind == ElseU: exhaustive = true
          pcs.add b
          b = endOf(base, b)
        if exhaustive: return
        child = par                   # no else-part: the case may fall through
      else:
        child = par
    of ncTry:
      if at(base, child).substructureKind == FinU:
        child = par                   # the cleanup ran: continue after the try
      else:
        let fin = lastChild(base, par)
        if fin >= 0 and at(base, fin).substructureKind == FinU:
          pcs.add firstChild(base, fin)
          return
        child = par
    of ncExit:
      # The operand of a `(ret v)`/`(raise v)` the query sat in: control leaves
      # here, so nothing lexically after it runs. (A `raise`'s handlers were
      # already scheduled by `pushEnclosingHandlers`.) Walking on would follow
      # the *fall-through* of the enclosing `ite` instead — which is how a
      # `return` inside an early-exit arm used to look like a later use.
      return
    of ncBranch:
      child = par                     # a branch body finished
    of ncOther:
      let isAsgn = p.stmtKind == AsgnS
      if (isAsgn or p.exprKind in CallKinds) and
          mayName(m, x, firstChild(base, par), child):
        # A location the node writes only after all its operands are read: an
        # assignment's partial LHS, a call's `var` argument (`haddr`). In
        # `x.f = x` and `add(x.s, x)` that write through `x` follows the read,
        # like a later `x.f = v` (see `execStmt`).
        var q = firstChild(base, par)
        while q < child:
          var t = at(base, q)
          let isStore = if isAsgn: t.kind != Symbol and not sameTrees(t, x)
                        else: t.exprKind == HaddrX
          if isStore and containsRoot(t, x):
            otherUsage = at(base, q)
            return false
          q = endOf(base, q)
      if p.exprKind notin SelectorOnlyExprs and mayName(m, x, childEnd, parEnd):
        var q = childEnd
        while q < parEnd:
          var t = at(base, q)
          let nxt = endOf(base, q)
          if containsRoot(t, x):
            otherUsage = at(base, q)
            return false
          q = nxt
      child = par

proc scanAt(m: MoverContext; base: Cursor; pos: int32; x: Cursor;
            otherUsage: var Cursor): bool =
  ## True if the subtree at `pos` reads the location `x` stands for.
  result = false
  if mayName(m, x, pos, endOf(base, pos)):
    var t = at(base, pos)
    result = containsRoot(t, x)
    if result: otherUsage = at(base, pos)

proc execStmt(m: MoverContext; base: Cursor; pc: int32; x: Cursor; root: SymId;
              pcs: var seq[int32]; otherUsage: var Cursor): bool =
  ## Run one Final IR statement through the analysis and schedule its
  ## successors. Returns false when a read of `x` is found: then this is not
  ## the last read and the whole query is answered.
  ##
  ## It returns false nowhere else but at a `jmp` that does not resolve, and
  ## it crashes on the `LoweredStmts`; every read it finds is at a token that
  ## names the root of `x` (`containsRoot`). `readsNothingFrom` relies on
  ## exactly this: keep it in step with any new way to stop a walk.
  let n = at(base, pc)
  case n.stmtKind
  of StmtListKinds, AlwaysS:
    let fc = firstChild(base, pc)
    if fc < endOf(base, pc):
      pcs.add fc
      result = true
    else:
      result = afterNode(m, base, pc, x, pcs, otherUsage)
  of PragmaxS:
    # `(pragmax pragmas stmt…)`: the pragmas evaluate nothing, the rest are
    # ordinary statements — `classify` calls it a statement list so that
    # falling off the last one continues past the `pragmax`.
    let body = endOf(base, firstChild(base, pc))
    if body < endOf(base, pc):
      pcs.add body
      result = true
    else:
      result = afterNode(m, base, pc, x, pcs, otherUsage)
  of RetS, RaiseS:
    # the operand is read here; afterwards this path is over (a `raise` that
    # lands in a handler is covered: entering the `try` pushed them).
    let v = firstChild(base, pc)
    result = v >= endOf(base, pc) or not scanAt(m, base, v, x, otherUsage)
  of JmpS:
    let landing = jmpLanding(m, base, pc)
    if landing >= 0:
      pcs.add landing
      result = true
    else:
      result = false # unresolvable transfer: assume the location is still live
  of LabS:
    result = afterNode(m, base, pc, x, pcs, otherUsage)
  of ContinueS:
    let loop = enclosingLoop(m, base, pc)
    if loop < 0:
      result = true
    elif at(base, loop).stmtKind == CoroforS:
      # the iterator steps: the body runs again, or the loop ends
      let bodyPos = endOf(base, firstChild(base, loop))
      if bodyPos < endOf(base, loop): pcs.add bodyPos
      result = afterNode(m, base, loop, x, pcs, otherUsage)
    else:
      pcs.add firstChild(base, loop)
      result = true
  of AsgnS:
    let lhsPos = firstChild(base, pc)
    let lhs = at(base, lhsPos)
    let lhsRedefinesRoot = (lhs.kind == Symbol and lhs.symId == root) or
                           sameTrees(lhs, x)
    if not lhsRedefinesRoot:
      # A *partial* write — `x.field = v`, `x[i] = v`, `x[] = v` — still reads
      # the base `x`: for a `ref` it dereferences the pointer, for a value
      # object it keeps the object live. `containsRoot` skips statically
      # disjoint sibling fields, so `a.other = v` after a move of `a.field`
      # still sinks.
      if scanAt(m, base, lhsPos, x, otherUsage): return false
    # The RHS is evaluated *before* the store, so a read of the old value here
    # (as in `x = f(x)`) means the earlier occurrence is not the last use —
    # even when the LHS fully redefines `root`. This must be checked before the
    # redefinition case below.
    let rhsPos = endOf(base, lhsPos)
    if rhsPos < endOf(base, pc) and scanAt(m, base, rhsPos, x, otherUsage):
      return false
    if lhsRedefinesRoot:
      result = true # old value overwritten unread: this path is done
    else:
      result = afterNode(m, base, pc, x, pcs, otherUsage)
  of VarS, LetS, CursorS, PatternvarS, ConstS, ResultS, GvarS, TvarS, GletS, TletS:
    let namePos = firstChild(base, pc)
    let name = at(base, namePos)
    let value = lastChild(base, pc) # name, export marker, pragmas, type, value
    if root != NoSymId and name.kind == SymbolDef and name.symId == root:
      result = true # the declaration itself: the location gets a new value
    elif value >= 0 and scanAt(m, base, value, x, otherUsage):
      result = false
    else:
      result = afterNode(m, base, pc, x, pcs, otherUsage)
  of CaseS:
    let selPos = firstChild(base, pc)
    if scanAt(m, base, selPos, x, otherUsage):
      result = false
    else:
      result = afterNode(m, base, selPos, x, pcs, otherUsage)
  of TryS:
    pcs.add firstChild(base, pc)
    pushHandlers(m, base, pc, pcs)
    result = true
  of NoStmt:
    case n.finalIrKind
    of IteV:
      let condPos = firstChild(base, pc)
      if scanAt(m, base, condPos, x, otherUsage):
        result = false
      else:
        result = afterNode(m, base, condPos, x, pcs, otherUsage)
    of LoopV:
      pcs.add firstChild(base, pc)
      result = true
    of KillV, UnknownV:
      result = afterNode(m, base, pc, x, pcs, otherUsage) # facts, not code
    else:
      if n.substructureKind in BranchKinds:
        pcs.add lastChild(base, pc) # `of`/`else`/`except`/`fin`: run the body
        result = true
      elif scanAt(m, base, pc, x, otherUsage): # a bare expression statement
        result = false
      else:
        result = afterNode(m, base, pc, x, pcs, otherUsage)
  of CallS, CmdS, CallstrlitS, InfixS, PrefixS, HcallS, DiscardS, EmitS,
     InclS, ExclS, IncS, DecS, YldS:
    # `(yld .)` from the closure-iter rewrite carries no operand; scanning it
    # is harmless and keeps the shape uniform.
    if scanAt(m, base, pc, x, otherUsage):
      result = false
    else:
      result = afterNode(m, base, pc, x, pcs, otherUsage)
  of RoutineKinds + {TypeS,
     AssumeS, AssertS, InvariantS, CommentS, PragmasS, IncludeS, ImportS,
     ImportasS, FromimportS, ImportexceptS, ExportS, ExportexceptS, BindS,
     MixinS, UsingS}:
    # declarative junk we don't care about: it evaluates nothing
    result = afterNode(m, base, pc, x, pcs, otherUsage)
  of CoroforS:
    # The iterator call runs first; `afterNode` schedules the body from there.
    let callPos = firstChild(base, pc)
    if scanAt(m, base, callPos, x, otherUsage):
      result = false
    else:
      result = afterNode(m, base, callPos, x, pcs, otherUsage)
  of LoweredStmts:
    bug "statement not eliminated: " & $n.stmtKind

proc readsNothingFrom(m: MoverContext; base: Cursor; pc: int32; x: Cursor): bool =
  ## True when the walk from the statement `pc` cannot answer "not the last
  ## read": then it need not be taken. Without this every query walked to the
  ## end of its routine, and the n elements of a literal, n statements of
  ## temps declared before it, each did.
  ##
  ## Let `fin` be the end of `pc`'s routine (of the buffer outside every
  ## routine). When no ancestor of `pc` below the routine is a loop, a
  ## `corofor` or an expression (`ncOther`), everything the walk from `pc`
  ## visits or scans lies in `[pc, fin)`:
  ##
  ## * `afterNode` from a position in `[pc, fin)` climbs ancestors that are
  ##   either ancestors of `pc`, which by the condition only push what follows
  ##   the child it came from, or nodes that start at `pc` or later, whose
  ##   scans and pushes stay inside them; it stops at the routine.
  ## * A back-edge (a `loop`'s, a `continue`'s, a `corofor`'s) leads to the
  ##   start of a loop around its source; that loop is not an ancestor of `pc`,
  ##   so it starts at `pc` or later.
  ## * A `jmp` that resolves lands on a later `lab` inside the same routine
  ##   (`jmpLanding`); `try` pushes its own children.
  ##
  ## Nor does the walk run any statement of a routine nested in `pc`'s: the
  ## only pushes that go down the tree are a statement's own parts (a list's
  ## first statement, an arm, a body, a handler), and `execStmt` passes over
  ## a routine declaration without pushing any (`afterNode`); every climb
  ## (`afterNode`, `enclosingLoop`, `jmpLanding`, `pushEnclosingHandlers`)
  ## stops at the routine it starts in. So every statement the walk runs has
  ## `pc`'s routine as its innermost one.
  ##
  ## `execStmt` answers false only at a read, which is at a token naming the
  ## root of `x`, or at a `jmp` that does not resolve, and crashes only on the
  ## `LoweredStmts`. So with no token naming the root in `[pc, fin)`, and no
  ## entry of `pc`'s routine's `walkStops` there, the walk would return true
  ## from everywhere it goes, and leave `otherUsage` alone. The stops of the
  ## routines nested in it do not count: a template or a generic routine
  ## keeps its `if`s and `for`s until it is instantiated, and one declared
  ## after a literal would otherwise keep every walk before it, to the end
  ## of the module, from being skipped. Skipping it does not change the answer of the
  ## query either: what it would have visited (and marked) is reached from no
  ## statement that can answer false, so the walk visits those statements in
  ## the same order with or without it.
  ##
  ## A statement in a loop body is not skipped: the back-edge leads to the
  ## loop's start, before `pc`, where the query's own read usually is.
  ##
  ## The climb below costs what `afterNode`'s climb from `pc` costs.
  result = false
  var fin = int32(m.parents.len)
  var routine = -1'i32
  var child = pc
  while true:
    let par = m.parents[child]
    if par < 0: break
    case classify(at(base, par))
    of ncRoutine:
      fin = endOf(base, par)
      routine = par
      break
    of ncLoop, ncCorofor, ncOther:
      return false
    else:
      child = par
  if mayName(m, x, pc, fin): return false
  let slot = m.stopSlot.getOrDefault(routine, -1'i32)
  if slot < 0:
    result = true
  else:
    let i = firstAtOrAfter(m.walkStops[slot], pc)
    result = i >= m.walkStops[slot].len or m.walkStops[slot][i] >= fin

proc isLastReadImpl(m: MoverContext; buf: TokenBuf; xPos: int32; x: Cursor;
                    otherUsage: var Cursor): bool =
  let base = readonlyCursorAt(buf, 0)
  let root = rootOf(x)
  var pcs: seq[int32] = @[]
  # The rest of the statement `x` sits in is evaluated right after it; from
  # there the ordinary statement walk takes over.
  if not afterNode(m, base, xPos, x, pcs, otherUsage): return false
  pushEnclosingHandlers(m, base, xPos, pcs)
  var marks = initIntSet()
  while pcs.len > 0:
    let pc = pcs.pop()
    if pc < 0 or marks.containsOrIncl(int pc) or readsNothingFrom(m, base, pc, x):
      continue
    if not execStmt(m, base, pc, x, root, pcs, otherUsage): return false
  result = true

proc addTo[K: Keyable](slots: var Table[K, int32]; lists: var seq[seq[int32]];
              key: K; pos: int32) =
  let slot = slots.getOrDefault(key, -1'i32)
  if slot < 0:
    slots[key] = int32(lists.len)
    lists.add @[pos]
  else:
    lists[slot].add pos

proc build(m: var MoverContext; buf: TokenBuf) =
  ## One scan over the module recording each token's enclosing tag. nifcore
  ## materialises no closing token, so a tag's extent comes from `subtreeWidth`
  ## and is tracked on a stack of last-content indexes. The same scan indexes
  ## the names (`occurrences`), the labels and the candidate `walkStops`.
  m.parents = newSeq[int32](buf.len)
  # The stack of tags still open at `i`, as three parallel columns: where the
  # tag sits, the index of its last content token, and the innermost routine
  # among the tag and those around it (-1 for none).
  var openAt: seq[int32] = @[]
  var openLast: seq[int32] = @[]
  var openRoutine: seq[int32] = @[]
  # `jmp`s and `LoweredStmts`, ascending, with their innermost enclosing
  # routine; a `jmp` can be resolved only once every label is known.
  var stopCandidates: seq[(int32, int32)] = @[]
  for i in 0 ..< buf.len:
    while openLast.len > 0 and openLast[openLast.len-1] < int32(i):
      discard openAt.pop()
      discard openLast.pop()
      discard openRoutine.pop()
    if openAt.len > 0:
      m.parents[i] = openAt[openAt.len-1]
    else:
      m.parents[i] = -1'i32
    if buf[i].kind == TagLit:
      let c = readonlyCursorAt(buf, i)
      let k = c.stmtKind
      let routine = if openRoutine.len > 0: openRoutine[openRoutine.len-1]
                    else: -1'i32
      openAt.add int32(i)
      openLast.add int32(i + subtreeWidth(c) - 1)
      openRoutine.add(if k in RoutineKinds: int32(i) else: routine)
      if k == JmpS or k in LoweredStmts:
        stopCandidates.add (int32(i), routine)
      elif k == LabS:
        let name = childCursor(c)
        if name.kind in {Symbol, SymbolDef}:
          addTo(m.labelSlot, m.labels, nameKey(name), int32(i))
    elif buf[i].kind == Symbol:
      addTo(m.occurrenceSlot, m.occurrences,
            nameKey(readonlyCursorAt(buf, i)), int32(i))
  let base = readonlyCursorAt(buf, 0)
  for (pos, routine) in stopCandidates:
    if at(base, pos).stmtKind != JmpS or jmpLanding(m, base, pos) < 0:
      addTo(m.stopSlot, m.walkStops, routine, pos)
  m.built = true

proc isLastUse*(n: Cursor; buf: var TokenBuf;
                otherUsage: var NifLineInfo;
                mover: var MoverContext): bool =
  if not mover.built:
    build(mover, buf)
  let idx = cursorToPosition(buf, n)
  assert idx >= 0
  var other = default Cursor
  result = isLastReadImpl(mover, buf, int32(idx), n, other)
  if other.cursorIsNil or not other.hasCurrentToken:
    # `other` can sit at a scope's end; there is no token to read info from.
    otherUsage = NoLineInfo
  else:
    otherUsage = other.info

when isMainModule:
  proc findX(n: Cursor): Cursor =
    var n = n
    linearScan n:
      if n.exprKind == EmoveX:
        result = n
        inc result
        return result
    bug "no 'ensureMove' found"

  proc walkSpared(m: MoverContext; buf: TokenBuf; n: Cursor;
                  answer: var bool): bool =
    ## `isLastReadImpl`'s walk, step for step, telling also whether
    ## `readsNothingFrom` spared a statement of it. `answer` is the walk's
    ## answer; `test` checks that it is `isLastUse`'s.
    let base = readonlyCursorAt(buf, 0)
    let x = n
    let root = rootOf(x)
    var otherUsage = default(Cursor)
    var pcs: seq[int32] = @[]
    result = false
    answer = afterNode(m, base, int32(cursorToPosition(buf, n)), x, pcs, otherUsage)
    if not answer: return
    pushEnclosingHandlers(m, base, int32(cursorToPosition(buf, n)), pcs)
    var marks = initIntSet()
    while pcs.len > 0:
      let pc = pcs.pop()
      if pc < 0 or marks.containsOrIncl(int pc): continue
      if readsNothingFrom(m, base, pc, x):
        result = true
        continue
      if not execStmt(m, base, pc, x, root, pcs, otherUsage):
        answer = false
        return

  proc test(s: string; expected: bool; skips = false) =
    ## `skips`: the walk from a statement after the query is spared
    ## (`readsNothingFrom`), which is what keeps a long routine linear.
    var input = parseFromBuffer(s, "")
    var otherUsage = NoLineInfo
    let n = findX(beginRead(input))
    var mover = MoverContext()
    let res = isLastUse(n, input, otherUsage, mover)
    if res != expected:
      echo "FAILED Test case: ", s
    var answer = false
    let spared = walkSpared(mover, input, n, answer)
    if answer != res:
      echo "FAILED Test case (the test's walk answers otherwise): ", s
    if spared != skips:
      echo "FAILED Test case (", (if skips: "no walk spared" else: "a walk spared"), "): ", s

  const BasicTest1 = """(stmts
  (let :my.var . . (array (i +8) +6) .)
  (var :i.0 . . (i -1) +0)
  (asgn (arrat my.var i.0) +56)

  (discard (emove my.var))
  (call use my.var)

  )
  """

  const BasicTest2 = """(stmts
  (let :my.var . . (array (i +8) +6) .)
  (var :i.0 . . (i -1) +0)
  (asgn (arrat my.var i.0) +56)

  (discard (emove my.var))

  )
  """

  test BasicTest1, false
  test BasicTest2, true

  # Final IR spells a loop as `(loop …)` with an explicit `(continue .)`
  # back-edge; there is no condition slot.
  const LoopTest = """(stmts
    (var :my.var . . (array (i +8) +6) .)
    (loop (scope
      (discard (emove my.var))
      (continue .)))

  )"""
  test LoopTest, false

  const LoopTestB = """(stmts
    (loop (scope
      (var :my.var . . (array (i +8) +6) .)
      (discard (emove my.var))
      (continue .)))

  )"""
  test LoopTestB, true

  # `(ite cond then else)`: a use in either arm defeats the move, a
  # redefinition in both arms does not.
  const IteUseTest = """(stmts
    (var :my.var . . (array (i +8) +6) .)
    (discard (emove my.var))
    (ite (true)
      (scope (call use my.var))
      (scope (discard +1)))

  )"""
  test IteUseTest, false, skips = true

  const IteRedefTest = """(stmts
    (var :my.var . . (array (i +8) +6) .)
    (discard (emove my.var))
    (ite (true)
      (scope (asgn my.var +4))
      (scope (asgn my.var +5)))
    (call use my.var)

  )"""
  test IteRedefTest, true

  # A missing else-part is a fall-through edge, so the use after the `ite`
  # is still reachable.
  const IteNoElseTest = """(stmts
    (var :my.var . . (array (i +8) +6) .)
    (discard (emove my.var))
    (ite (true)
      (scope (asgn my.var +4)).)
    (call use my.var)

  )"""
  test IteNoElseTest, false

  # `(jmp L)` skips the use in between and lands on `(lab L)`.
  const JmpTest = """(stmts
    (var :my.var . . (array (i +8) +6) .)
    (discard (emove my.var))
    (jmp L.0)
    (call use my.var)
    (lab :L.0)

  )"""
  test JmpTest, true, skips = true

  # A `case` forks into every branch.
  const CaseTest = """(stmts
    (var :my.var . . (array (i +8) +6) .)
    (var :i.0 . . (i -1) +0)
    (discard (emove my.var))
    (case i.0
      (of (ranges +0) (scope (discard +1)))
      (else (scope (call use my.var))))

  )"""
  test CaseTest, false

  # The statements after the query name neither the moved local nor a stop:
  # nothing after it reads it, and that walk is spared.
  const LaterStmtsTest = """(stmts
    (var :my.var . . (array (i +8) +6) .)
    (var :other.var . . (array (i +8) +6) .)
    (discard (emove my.var))
    (call use other.var)
    (asgn other.var +1)

  )"""
  test LaterStmtsTest, true, skips = true

  # The same in a loop body: the back-edge leads to the query again.
  const LaterStmtsLoopTest = """(stmts
    (var :my.var . . (array (i +8) +6) .)
    (var :other.var . . (array (i +8) +6) .)
    (loop (stmts
      (discard (emove my.var))
      (call use other.var)
      (continue .)))

  )"""
  test LaterStmtsLoopTest, false

  # A `jmp` with no label to land on: the location is assumed live.
  const UnresolvedJmpTest = """(stmts
    (var :my.var . . (array (i +8) +6) .)
    (discard (emove my.var))
    (call use other.var)
    (jmp L.9)

  )"""
  test UnresolvedJmpTest, false

  # A label of that name in another routine does not resolve it.
  const OtherRoutineLabelTest = """(stmts
    (proc :p.1 . . . . . . . (stmts
      (var :my.var . . (array (i +8) +6) .)
      (discard (emove my.var))
      (jmp L.0)))
    (proc :p.2 . . . . . . . (stmts
      (lab :L.0)))

  )"""
  test OtherRoutineLabelTest, false

  # A `jmp` that resolves lands later in the routine, so it does not keep the
  # walk from being spared: the lowered `for`, `while`, `and`, `or` and
  # `break` after a literal are all such `jmp`s.
  const ResolvedJmpTest = """(stmts
    (var :my.var . . (array (i +8) +6) .)
    (discard (emove my.var))
    (ite (call cond)
      (stmts (call use other.var) (jmp L.0))
      (stmts (call use other.var)))
    (call use other.var)
    (lab :L.0)
    (call use other.var)

  )"""
  test ResolvedJmpTest, true, skips = true

  # The same `jmp` taken by a walk that cannot be spared: the redefinition
  # after the label ends the path.
  const ResolvedJmpWalkTest = """(stmts
    (var :my.var . . (array (i +8) +6) .)
    (discard (emove my.var))
    (jmp L.0)
    (call use my.var)
    (lab :L.0)
    (asgn my.var +3)
    (call use my.var)

  )"""
  test ResolvedJmpWalkTest, true

  # A call writes through a `var` argument only after reading every operand.
  const StoreBeforeTest = """(stmts
    (var :my.var . . (array (i +8) +6) .)
    (call add (haddr my.var) (emove my.var))

  )"""
  test StoreBeforeTest, false

  # Names of up to three bytes sit inside their tokens rather than in the
  # pool; a later read through one is found all the same.
  const InlineNameTest = """(stmts
    (var :a.0 . . (array (i +8) +6) .)
    (discard (emove a.0))
    (call use b.0)
    (call use a.0)

  )"""
  test InlineNameTest, false

  const InlineNameSkipTest = """(stmts
    (var :a.0 . . (array (i +8) +6) .)
    (discard (emove a.0))
    (call use b.0)
    (call use b.1)

  )"""
  test InlineNameSkipTest, true, skips = true

  # A template keeps its `if` until it is instantiated. The walk never runs a
  # statement of a routine nested in the query's, so that `if` does not keep
  # the walk from the statements before it from being spared.
  const LaterTemplateTest = """(stmts
    (var :my.var . . (array (i +8) +6) .)
    (discard (emove my.var))
    (call use other.var)
    (template :t.1 . . . . . . . (stmts
      (if (elif (call cond) (stmts (call use other.var))))))

  )"""
  test LaterTemplateTest, true, skips = true

  # The same with the query in a routine and the template declared in it.
  const LaterLocalTemplateTest = """(stmts
    (proc :p.1 . . . . . . . (stmts
      (var :my.var . . (array (i +8) +6) .)
      (discard (emove my.var))
      (call use other.var)
      (template :t.1 . . . . . . . (stmts
        (if (elif (call cond) (stmts (jmp L.3))))))))

  )"""
  test LaterLocalTemplateTest, true, skips = true

  # A label of that name later in the routine, but inside another statement
  # (here an arm) rather than in a list around the `jmp`, does not resolve
  # it: the `jmp` stops the walk, and the walk before it is not spared.
  const NestedLabelTest = """(stmts
    (var :my.var . . (array (i +8) +6) .)
    (discard (emove my.var))
    (call use other.var)
    (jmp L.0)
    (ite (call cond) (stmts (lab :L.0)) .)

  )"""
  test NestedLabelTest, false

  # A statement inside an expression is not spared: the expression around it
  # may still read the location once the statement has run. Here the call
  # writes through `haddr my.var` after its operands are evaluated.
  const InExpressionTest = """(stmts
    (var :my.var . . (array (i +8) +6) .)
    (call add (haddr my.var)
      (expr (stmts (discard (emove my.var)) (call use other.var)) +1))

  )"""
  test InExpressionTest, false
