#
#
#           Hexer Compiler
#        (c) Copyright 2025 Andreas Rumpf
#
#    See the file "license.txt", included in this
#    distribution, for details about the copyright.
#

##[
Exception lowering. Nimony's exceptions are checked returns, and this is the
one pass that implements them.

- `proc p(params): T {.raises.}` returns `(ErrorCode, T)` — or a bare
  `ErrorCode` when `T` is void.
- A raising call becomes a temp plus a check: `var tmp = rcall(args)` and
  `if tmp[0] != Success: raise (tmp[0], result)`. The expression the call
  stood for becomes `tmp[1]`.
- `let/var local = rcall(args)` retypes `local` to the success tuple and gets
  that same check; every other use of `local` projects onto `local[1]`.
- `result[0] = Success` is set once, at `result`'s declaration: every path
  that changes the code half leaves the routine right away. So `result = x`,
  like any other use of `result` (and of a retyped local, whose check has
  passed), is simply `result[1] = x`. Rebuilding the whole tuple there would
  nest `x` one level deep, which hides a `.passive` call from `cps`: it ends
  a state only where a suspension point is the root of the value.
- `return x` builds the tuple. `result` itself is the tuple already, so
  `return result` needs no rebuild — and must not get one, see `trRet`.
- `raise e` becomes `raise (e, result)`.

**Doing the whole job here is the point.** The control-flow half (the temps
and their checks) and the value half (the types) used to be two passes with
the destroyer wedged between them, on the grounds that introducing
`(ErrorCode, T)` early makes the lifter synthesise a hook per success tuple
that only delegates to `T`'s. Those hooks are cheap now and the inliner prunes
them, and keeping the halves apart cost more than it saved: `cps` had grown
its own copy of the value half's knowledge, because it lifts a local that
outlives a state into the coroutine frame, and after that there is no
declaration left to retype and no symbol left to project.

Downstream consequences of it all happening here:

- The destroyer sees a tuple-typed temp like any other local, and `cps` sees a
  coroutine that happens to return a tuple. Neither has to know about this
  pass.
- A pass that runs later and still needs to signal an error must emit the
  finished form, because nothing lowers raises after this point. The
  duplifier's out-of-memory check is the only such case; it goes through
  `builtintypes.addRaisedCode`.

`try` is lowered here too, to the flat `lab`/`jmp` form (see `trTry`), and a
`finally` is replicated onto every way out — the raises, the `break`s and the
`return`s that leave it. **No `try` and no catchable `raise` survives this
pass.** What that removed elsewhere:

- The destroyer no longer knows what a `try` is. It kept two `ScopeKind`s, a
  `finallySection` per scope and a fresh-variable cloner purely to replicate
  `finally` bodies; a `raise` is now an ordinary routine exit, and a `jmp` to a
  handler unwinds through the same scope walk a `break` always did.
- `lengcgen` no longer has an `except` label stack. Its `trTry` handles only
  the handler-less `try`/`finally` that `cps` builds for the `corofor`
  trampoline, and its `trRaise` only ever emits a `return`.

The one `raise` that still reaches codegen is the kind a later pass emits for
an unrecoverable failure — the duplifier's out-of-memory check — which no
handler catches and which builds its payload with
`builtintypes.addRaisedCode`.
]##

import std / [sets, tables, hashes, assertions, syncio]

include ".." / lib / nifprelude
include ".." / lib / compat2
import ".." / nimony / [nimony_model, decls, programs, typenav, sizeof, typeprops,
                        builtintypes, reporters]
import ".." / models / tags
import ".." / finalir / finalir_model
import passes, closuretypes
include ".." / nimony / nif_annotations

type
  Context = object
    ptrSize, tmpCounter: int
    typeCache: TypeCache
    hoisted: TokenBuf
      ## Statements that must run *before* the statement currently being
      ## emitted: the `canRaise` temp of a raising call plus its check.
      ## Emitting them here — instead of wrapping them into an
      ## `(expr (stmts ...) tmp)` in expression position — is what keeps this
      ## pass's output statement-based, so no follow-up `xelim` run is needed
      ## to flatten it again (see `doc/final_ir.md`).
    tupleVars: HashSet[SymId]
      ## Locals whose type this pass widened to a success tuple, so a plain
      ## use of one has to project onto its value half. Filled as the
      ## declarations go by: a local is only ever used after it is declared,
      ## so a single forward pass sees every declaration before every use.
    loopVarCalls: Table[SymId, Cursor]
      ## The loop variable of every `corofor` in the routine being translated
      ## (the module level statements for the outermost context), mapped to
      ## that loop's iterator call. Per routine: local ids are only unique
      ## within one. A raising `.passive` iterator yields into an
      ## `(ErrorCode, T)` slot, so its loop variable is widened like a raising
      ## call's temp — and the declaration comes before the loop that decides
      ## it. See `trCoroFor`.
    canRaise: bool
      ## Does the routine being translated raise? Decides whether `result` and
      ## the returns carry a tuple.
    inCoroIter: bool
      ## Is it a `.closure` or `.passive` iterator? See `refuseInFinally`.
    isClosureIter: bool
      ## Is it a `.closure` iterator? See `emitDroppedCheck`.
    resultSym: SymId
    retType: Cursor
      ## The routine's source-level return type, i.e. before
      ## `addSuccessTupleType` is applied to it.
    exits: seq[ExitScope]
      ## The constructs a `raise`/`break`/`return` has to unwind through,
      ## innermost last. See `ExitScope`.
    returned: TokenBuf
      ## What the `return`s that owe a `finally` hand back once it has run:
      ## the location of `result`, or a `.`. The same for all of a routine, see
      ## `trRet`.
    errorCodeType: TokenBuf
      ## `ErrorCode`, the type of a synthesized handler binding: it has to
      ## outlive the `TypeCache` entries that point into it.

  ExitKind = enum
    TryExit     ## the body of a `try` (never its handler or its finally:
                ## those are translated with the frame already popped, so a
                ## raise in them propagates past this `try`, as it must)
    BlockExit   ## a `block`/`while`/`corofor` that a `break` can target
    LabelScope  ## a replicated `finally` body: it declares labels of its own
                ## and nothing else, so a `jmp` inside it leaves no region

  WayOutKind = enum
    ToLabel     ## a `jmp` to a `(lab)` outside the `try`
    ToHandler   ## a raise on its way to an enclosing `try`'s handler
    ToReturn    ## a `return`
    ToCaller    ## a raise that leaves the routine

  WayOut = object
    ## Where control goes once every `finally` in between has run.
    kind: WayOutKind
    target: SymId
      ## The label, for the kinds that have one.
    pad: SymId
      ## `(lab)` behind the `try` where this way out runs the `finally`.

  ExitScope = object
    kind: ExitKind
    label: SymId
      ## `BlockExit`: the block's label, `NoSymId` for an anonymous one.
      ## `TryExit`: the handler label — `NoSymId` when the `try` has no
      ## `except` arm and therefore catches nothing.
    exceptVar: SymId
      ## `except E as e` binding of this `try`, if it has one. The frame that
      ## CATCHES is the one that gets the code, which is why this lives on the
      ## frame instead of on a separate stack: an inner `except:` with no
      ## binding must not hand the value to an outer `except e:`.
    reraise: SymId
      ## The handler of a `try`: the variable holding the code that reached
      ## it, which a bare `raise` in the handler raises again.
    fin: Cursor
      ## This `try`'s `(fin ...)` body, to replicate on every way out.
    waysOut: seq[WayOut]
      ## The ways out of this `try` met so far that owe its `fin`; `trTry`
      ## emits a pad for each, see `leaveBy`.
    leaving: SymId
      ## The variable that hands the code of a `ToCaller` raise to its pad.
    labels: HashSet[SymId]
      ## `TryExit`: the `(lab)`s declared inside the region. A `(jmp L)` to
      ## any other label leaves the region and owes its `finally`.

proc hoistTail(c: var Context; dest: var TokenBuf; pos: int) =
  ## Move `dest[pos ..< ^0]` — a sequence of complete statements — in front of
  ## the statement currently being translated.
  if dest.len <= pos: return
  var tail = cursorAt(dest, pos)
  while tail.hasMore:
    takeTree c.hoisted, tail
  endRead tail
  dest.shrink pos

when not defined(nimony):
  proc tr(c: var Context; dest: var TokenBuf; n: var Cursor)
    {.ensuresNif: addedAny(dest).}

proc callCanRaise*(typeCache: var TypeCache; n: Cursor): bool =
  var fnType = skipProcTypeToParams(getType(typeCache, n.childCursor))
  if fnType.tagEnum != ParamsTagId:
    raiseAssert "BUG eraiser callCanRaise: callee type not params at " & infoToStr(n.info) &
         ": " & toString(getType(typeCache, n.childCursor), false)
  skip fnType # params
  skip fnType # return type
  # now pragmas follow:
  result = hasPragma(fnType, RaisesP)

func loopVarArg(call: Cursor): Cursor =
  ## The `(haddr forLoopVar)` of a corofor's `(call iter args...
  ## (haddr forLoopVar) (haddr cell))`: the second to last argument, a
  ## structural invariant of the corofor producers (iterinliner and
  ## lambdalifting's `trPassiveCoroFor`). `nil` when there is none.
  result = default(Cursor)
  var prev = default(Cursor)
  var n = call
  n = sub(n)   # peek only, never left
  skip n       # the callee
  while n.hasMore:
    result = prev
    prev = n
    skip n

proc loopVarOf(call: Cursor): SymId =
  let arg = loopVarArg(call)
  if not cursorIsNil(arg) and arg.exprKind == HaddrX and
      arg.childCursor.kind == Symbol:
    result = arg.childCursor.symId
  else:
    result = NoSymId

proc collectLoopVars(n: Cursor; dest: var Table[SymId, Cursor]) =
  ## Fills `Context.loopVarCalls`. A nested routine has a table of its own.
  var n = n
  if n.stmtKind in {ProcS, FuncS, MethodS, ConverterS, IteratorS}:
    return
  if n.stmtKind == CoroforS:
    let call = n.childCursor
    if call.exprKind in CallKinds:
      let v = loopVarOf(call)
      if v != NoSymId: dest[v] = call
  if n.isTagLit:
    n = sub(n)   # peek only, never left
    while n.hasMore:
      collectLoopVars n, dest
      skip n

# -------------------- the success tuple ------------------------------------

proc produceSuccessTuple(c: var Context; dest: var TokenBuf; typ: Cursor;
                         info: NifLineInfo): bool =
  ## Open `(tupconstr (tuple ErrorCode T) Success` — the caller appends the
  ## value and closes. Answers whether anything was opened at all: a routine
  ## that returns nothing has only the code to hand back.
  if isVoidType(typ):
    result = false
  else:
    dest.addParLe TupconstrX, info
    dest.addParLe TupleT, info
    dest.addSymUse pool.symId(ErrorCodeName), info
    dest.addSubtree typ
    dest.addParRi()
    dest.addSymUse pool.symId(SuccessName), info
    result = true

proc produceRaiseTuple(c: var Context; dest: var TokenBuf; typ: Cursor; info: NifLineInfo) =
  ## As `produceSuccessTuple`, but the code is the caller's to append too.
  ## Pair with `finishRaiseTuple`.
  if not isVoidType(c.retType):
    dest.addParLe TupconstrX, info
    dest.addParLe TupleT, info
    dest.addSymUse pool.symId(ErrorCodeName), info
    dest.addSubtree typ
    dest.addParRi()

proc finishRaiseTuple(c: var Context; dest: var TokenBuf; info: NifLineInfo) =
  ## Close a `produceRaiseTuple` by pairing the code with whatever the result
  ## slot holds so far.
  if not isVoidType(c.retType):
    if c.resultSym != SymId(0):
      copyIntoKind dest, TupatX, info:
        dest.addSymUse c.resultSym, info
        dest.addIntLit 1, info
    dest.addParRi()

proc addErrorCodeOf(c: var Context; dest: var TokenBuf; target: SymId;
                    isVoidCall: bool; info: NifLineInfo) =
  ## The error code sitting in a raising call's temp. A void call's temp holds
  ## only the code, so it is the code itself.
  if isVoidCall:
    dest.addSymUse target, info
  else:
    copyIntoKind dest, TupatX, info:
      dest.addSymUse target, info
      dest.addIntLit 0, info

# -------------------- unwinding --------------------------------------------

proc collectLabels(n: Cursor; labels: var HashSet[SymId]) =
  ## Every `(lab :L)` declared anywhere in `n`.
  var n = n
  if n.stmtKind == LabS:
    let l = n.childCursor
    if l.kind == SymbolDef: labels.incl l.symId
  elif n.isTagLit:
    n = sub(n)   # peek only, never left
    while n.hasMore:
      collectLabels n, labels
      skip n

proc freshVars(n: var Cursor; newVars: var Table[SymId, SymId]; idgen: var int;
               dest: var TokenBuf) =
  ## Copy a subtree, renaming every local and label it declares: a `finally`
  ## body is replicated once per exit and the copies cannot share declarations.
  ## Labels are renamed up front (`emitFinCopy`) since their `jmp`s come first.
  case n.kind
  of Symbol:
    let repl = newVars.getOrDefault(n.symId, n.symId)
    dest.addSymUse(repl, n.info)
    inc n
  of TagLit:
    let isLocalDecl = n.stmtKind in {VarS, LetS, CursorS, PatternvarS, BlockS}
    let isLab = n.stmtKind == LabS
    # a field shares its symbol with a local of the same name, not its
    # identity: the selector of a `dot`/`ddot` and the key of a `kv` stay
    let isSel = n.exprKind in {DotX, DdotX}
    let isKey = n.substructureKind == KvU
    copyInto dest, n:
      if isSel:
        freshVars(n, newVars, idgen, dest) # the object
        while n.hasMore: dest.takeTree n # selector, depth, access token
      elif isKey:
        dest.takeTree n # the field name
      if isLocalDecl and n.isSymbolDef:
        let repl = pool.symId("`ffv." & $idgen)
        newVars[n.symId] = repl
        dest.addSymDef(repl, n.info)
        inc idgen
        inc n
      elif isLab and n.isSymbolDef:
        dest.addSymDef(newVars.getOrDefault(n.symId, n.symId), n.info)
        inc n
      while n.hasMore:
        freshVars(n, newVars, idgen, dest)
  of UIntLit, StrLit, IntLit, FloatLit, CharLit, SymbolDef, UnknownToken,
     EofToken, ParLe, ParRi, ExtendedSuffix, LineInfoLit, DotToken, Ident:
    dest.addSubtree n
    inc n
  else:
    raiseAssert "BUG: unexpected ParRi in eraiser.freshVars" # classic ParRi only

proc freshLabel(c: var Context; prefix: string): SymId =
  result = pool.symId(prefix & $c.tmpCounter)
  inc c.tmpCounter

proc emitFinCopy(c: var Context; dest: var TokenBuf; fin: Cursor) =
  ## Emit one copy of a `finally` body, its locals renamed. The normal end of
  ## the body, that of each handler and every pad (`emitWaysOut`) get a copy of
  ## their own; exits with the same target share a pad and so its copy.
  if cursorIsNil(fin): return
  var copied = createTokenBuf(30)
  var newVars = initTable[SymId, SymId]()
  var labels = initHashSet[SymId]()
  collectLabels fin, labels
  var copyLabels = initHashSet[SymId]()
  for l in labels:
    let repl = pool.symId("`ffl." & $c.tmpCounter)
    inc c.tmpCounter
    newVars[l] = repl
    copyLabels.incl repl
  var src = fin
  # `tmpCounter` rather than a counter per copy: two replications in one
  # routine must not both call their first local `ffv.0`.
  freshVars(src, newVars, c.tmpCounter, copied)
  var n = beginRead(copied)
  c.exits.add ExitScope(kind: LabelScope, label: NoSymId, exceptVar: NoSymId,
                        fin: default(Cursor), labels: ensureMove copyLabels)
  # `(always …)` marks the copy as "runs on this path whatever happened"
  # once the `try` it came from is gone; see `doc/tags.md`.
  copyIntoKind dest, AlwaysS, fin.info:
    tr c, dest, n
  discard c.exits.pop()
  endRead n

func catchingFrame(c: Context): int =
  ## Index of the `try` whose handler catches a raise thrown here, or -1 when
  ## nothing does and the raise leaves the routine.
  result = -1
  var i = c.exits.len - 1
  while i >= 0:
    if c.exits[i].kind == TryExit and c.exits[i].label != NoSymId:
      return i
    dec i

proc refuseInFinally(c: Context; stopAt: int; what: string; info: NifLineInfo) =
  ## An iterator whose loop is left early returns from its `yield`, which runs
  ## its `finally` sections: nobody is there to take a value from them, and a
  ## jump would keep the iterator from returning. `stopAt`: the scopes that
  ## `what` leaves.
  if c.inCoroIter:
    for i in stopAt ..< c.exits.len:
      if c.exits[i].kind == LabelScope:
        refuse info, "cannot " & what & " a `finally` section of a `.closure` or `.passive` iterator, which also runs when the iterator is closed"

proc trRetOperand(c: var Context; dest: var TokenBuf; n: var Cursor) =
  ## What a `ret` that leaves the routine returns for `n`.
  if not c.canRaise:
    tr c, dest, n
  elif n.kind == DotToken:
    if c.resultSym != SymId(0) and not isVoidType(c.retType):
      # A `.passive` iterator's bare `return`: `result` is the slot its
      # loop variable lives in, already the success tuple, and it says
      # `Success` unless a raise left first.
      dest.addSymUse c.resultSym, n.info
    else:
      dest.addSymUse pool.symId(SuccessName), n.info
    inc n
  elif n.kind == Symbol and n.symId == c.resultSym:
    # `(ret result)` — the trailing return every value-returning routine
    # ends with. `result` is the success tuple already, and its code half
    # is `Success` on every path that reaches here (a raising path returns
    # its own tuple and never falls through), so hand it back untouched.
    #
    # Rebuilding it as `(Success, result[1])` would be correct but is a
    # read of the payload, and the duplifier — which runs after this pass —
    # rightly answers a read in owned position with a `=dup`, so the
    # rebuild leaked the value it was supposed to be returning.
    dest.addSymUse n.symId, n.info
    inc n
  else:
    let retType = c.retType
    let maybeClose = produceSuccessTuple(c, dest, retType, n.info)
    tr c, dest, n
    if maybeClose:
      dest.addParRi() # tuple constructor

func finallyOnWayOut(c: Context; w: WayOut): int =
  ## Index of the innermost `try` that `w` leaves and whose `finally` it owes,
  ## or -1. A `jmp` is forward-only, so it leaves exactly the regions that do
  ## not declare its label.
  result = -1
  for i in countdown(c.exits.len - 1, 0):
    case w.kind
    of ToLabel:
      if c.exits[i].kind in {TryExit, LabelScope} and w.target in c.exits[i].labels: return -1
    of ToHandler:
      if c.exits[i].kind == TryExit and c.exits[i].label == w.target: return -1
    of ToReturn, ToCaller: discard
    if not cursorIsNil(c.exits[i].fin): return i

proc leaveBy(c: var Context; dest: var TokenBuf; w: WayOut; code: TokenBuf;
             info: NifLineInfo) =
  ## Leave the current position by `w`. The `finally` a way out owes runs once
  ## the scopes of the `try` have been left, their locals destroyed: so the exit
  ## becomes a `jmp` to a pad behind those scopes, and the pad runs the
  ## `finally` and goes on from there. `code`: the error of a `ToCaller`.
  let i = finallyOnWayOut(c, w)
  if i >= 0:
    if w.kind == ToCaller:
      if c.exits[i].leaving == NoSymId:
        let leaving = freshLabel(c, "`leaving.")
        c.exits[i].leaving = leaving
      copyIntoKind dest, AsgnS, info:
        dest.addSymUse c.exits[i].leaving, info
        dest.add code
    var pad = NoSymId
    for known in c.exits[i].waysOut:
      if known.kind == w.kind and known.target == w.target: pad = known.pad
    if pad == NoSymId:
      pad = freshLabel(c, "`finlab.")
      c.exits[i].waysOut.add WayOut(kind: w.kind, target: w.target, pad: pad)
    copyIntoKind dest, JmpS, info:
      dest.addSymUse pad, info
    return
  case w.kind
  of ToLabel, ToHandler:
    copyIntoKind dest, JmpS, info:
      dest.addSymUse w.target, info
  of ToReturn:
    copyIntoKind dest, RetS, info:
      if c.returned.len == 0:
        dest.addDotToken()
      else:
        var returned = createTokenBuf(8)
        returned.add c.returned
        var operand = beginRead(returned)
        trRetOperand c, dest, operand
        endRead operand
  of ToCaller:
    if not isVoidType(c.retType) and c.resultSym != SymId(0):
      # `result` is the tuple already: set its code half and hand it back
      # whole. Rebuilding it as `(code, result[1])` reads the payload, which
      # the duplifier must answer with a `=dup` — see `trRet`.
      copyIntoKind dest, AsgnS, info:
        copyIntoKind dest, TupatX, info:
          dest.addSymUse c.resultSym, info
          dest.addIntLit 0, info
        dest.add code
      copyIntoKind dest, RetS, info:
        dest.addSymUse c.resultSym, info
    else:
      let retType = c.retType
      copyIntoKind dest, RetS, info:
        produceRaiseTuple c, dest, retType, info
        dest.add code
        finishRaiseTuple c, dest, info

proc emitWaysOut(c: var Context; dest: var TokenBuf; t: ExitScope; info: NifLineInfo) =
  ## The pads of the `try` `t`, whose frame is off the stack: a raise in its
  ## `finally` must propagate, and what the pad goes on to is outside of it.
  ##
  ## A `ref` error in flight lives in the threadvar `exc`, which a `finally` is
  ## free to use itself: a `raise` in it overwrites `exc` and an `except` there
  ## resets it to nil (#3371). So the error is moved out of `exc` while it runs
  ## and back in afterwards. If it raises instead, the new error wins and the
  ## saved one dies with the scope.
  for w in t.waysOut:
    copyIntoKind dest, LabS, info:
      dest.addSymDef w.pad, info
    # a scope: the other ways out jump past what the copy declares
    copyIntoKind dest, ScopeS, info:
      if w.kind in {ToHandler, ToCaller}:
        let saved = freshLabel(c, "`savedExc.")
        addExcMoveOut dest, saved, info
        emitFinCopy c, dest, t.fin
        addExcMoveBack dest, saved, info
      else:
        emitFinCopy c, dest, t.fin
    var code = createTokenBuf(1)
    if w.kind == ToCaller: code.addSymUse t.leaving, info
    leaveBy c, dest, WayOut(kind: w.kind, target: w.target), code, info

proc emitUnwind(c: var Context; dest: var TokenBuf; code: TokenBuf;
                info: NifLineInfo) =
  ## The whole way out for one raise: hand the code to the catching handler's
  ## binding if it has one, then leave — to the handler, or clean out of the
  ## routine.
  let target = catchingFrame(c)
  if target >= 0:
    if c.exits[target].exceptVar != NoSymId:
      copyIntoKind dest, AsgnS, info:
        dest.addSymUse c.exits[target].exceptVar, info
        dest.add code
    leaveBy c, dest, WayOut(kind: ToHandler, target: c.exits[target].label), code, info
  else:
    leaveBy c, dest, WayOut(kind: ToCaller), code, info

proc addPropagationCheck(c: var Context; dest: var TokenBuf; target: SymId;
                         isVoidCall: bool; info: NifLineInfo) =
  ## `if tmp[0] != Success: <unwind with tmp[0]>` — a callee's error
  ## travelling on.
  var code = createTokenBuf(8)
  addErrorCodeOf c, code, target, isVoidCall, info
  # Emitted directly in the Final IR: nothing lowers this pass's output.
  copyIntoKind dest, IteV, info:
    addErrorCodeOf c, dest, target, isVoidCall, info
    copyIntoKind dest, StmtsS, info:
      emitUnwind c, dest, code, info
    dest.addDotToken()

# -------------------- declarations -----------------------------------------

proc takeRaisingHeader(c: var Context; dest: var TokenBuf; decl: Cursor;
                       n: var Cursor): bool =
  ## `typenav.takeRoutineHeader`. The signature stays nimsem's: a `.raises`
  ## routine still returns `T` and says so with the pragma, like the imported
  ## routines every later pass reads from the index. Whoever needs the success
  ## tuple derives it with `addLengReturnType` (#2642).
  result = true # assume concrete
  let sym = n.symId
  for i in 0..<BodyPos:
    if i == ParamsPos:
      c.typeCache.registerParams(sym, decl, n)
      takeTree dest, n
    elif i == TypevarsPos:
      result = n.substructureKind != TypevarsU
      takeTree dest, n
    else:
      takeTree dest, n

proc takeLocalHeader(c: var TypeCache; dest: var TokenBuf; n: var Cursor;
                     kind: SymKind; isTuple: bool) =
  ## The local is registered with its source-level type even when the emitted
  ## declaration widens to a tuple: every use of it is projected onto the value
  ## half, so the source-level type is what a type query about a use must
  ## answer.
  let name = n.symId
  takeTree dest, n # name
  takeTree dest, n # export marker
  takeTree dest, n # pragmas
  c.registerLocal(name, kind, n)
  if isVoidType(n) and isTuple:
    dest.addSymUse pool.symId(ErrorCodeName), n.info
    skip n
  else:
    if isTuple:
      dest.addParLe TupleT, n.info
      dest.addSymUse pool.symId(ErrorCodeName), n.info
    takeTree dest, n # type
    if isTuple:
      dest.addParRi()

# -------------------- calls ------------------------------------------------

proc trCall(c: var Context; dest: var TokenBuf; n: var Cursor; targetIsTuple: bool) =
  ## `targetIsTuple` says the destination this call's value flows into already
  ## has the success-tuple shape — a retyped local, or `result`. Then the
  ## call's result travels there whole and needs neither a temp nor a wrapper.
  let head = n.load()
  let info = n.info
  let callStart = n
  n = sub(n)
  var fnType = skipProcTypeToParams(getType(c.typeCache, n))
  if fnType.tagEnum != ParamsTagId:
    raiseAssert "BUG eraiser trCall: callee type not params at " & infoToStr(info) &
         ": " & toString(getType(c.typeCache, n), false)
  skip fnType # params
  let retType = fnType
  skip fnType # return type
  # now pragmas follow:
  let canRaise = hasPragma(fnType, RaisesP)

  if canRaise and not targetIsTuple:
    let isVoid = retType.isDotToken or retType.typeKind == VoidT
    let hoistPos = dest.len
    # A void raising call is already in statement position, so its temp and
    # check stay put, wrapped in a `(stmts ...)`. A value-returning one is an
    # operand: its statements are hoisted in front of the enclosing statement
    # and only the value projection is left behind.
    if isVoid:
      dest.addParLe(StmtsS, info)
    block:
      let symId = pool.symId("`canRaise." & $c.tmpCounter)
      inc c.tmpCounter
      # The temp holds the call's return value — an owned, freshly
      # constructed value — so it must be an owning local. As a CursorS the
      # duplifier could only `=dup` out of it (a cursor is a borrow) and the
      # destroyer never released it: every `dest = raisingCall()` leaked the
      # entire returned value once per call.
      copyIntoKind dest, VarS, info:
        addSymDef dest, symId, info
        dest.addEmpty2 info # export marker, pragma
        addSuccessTupleType dest, retType, info
        # value is the call expression:
        dest.addParLe(head.tagId, info)
        while n.hasMore:
          tr c, dest, n
        dest.addParRi(n.endInfo)
        n = callStart; skip n, SkipFull
      addPropagationCheck(c, dest, symId, isVoid, info)
      if isVoid:
        dest.addParRi()
      else:
        hoistTail(c, dest, hoistPos)
        copyIntoKind dest, TupatX, info:
          dest.addSymUse symId, info
          dest.addIntLit 1, info
  else:
    # A non-raising call feeding a tuple-shaped destination is the mirror
    # case: the value is fine, it just has to arrive wrapped.
    var needsTuple = targetIsTuple and not canRaise
    if needsTuple:
      needsTuple = produceSuccessTuple(c, dest, retType, info)
    dest.addParLe(head.tagId, info)
    while n.hasMore:
      tr c, dest, n
    dest.addParRi(n.endInfo)
    n = callStart; skip n, SkipFull
    if needsTuple:
      dest.addParRi() # TupconstrX

proc trLocal(c: var Context; dest: var TokenBuf; n: var Cursor) =
  let kind = n.symKind
  copyInto dest, n:
    let target = n.symId
    # Look ahead at the initialiser before emitting the type: a raising call
    # makes this local hold the success tuple, and the type is the next thing
    # we write down.
    var val = n
    skip val # name
    skip val # export marker
    skip val # pragmas
    skip val # type
    let cr = val.exprKind in CallKinds and callCanRaise(c.typeCache, val)
    # The variable a raising iterator yields into: its slot is the success
    # tuple too. The loop checks it once it ends, see `trCoroFor`.
    let loopCall = c.loopVarCalls.getOrDefault(target)
    let loopVar = not cr and not cursorIsNil(loopCall) and
                  callCanRaise(c.typeCache, loopCall)
    if cr or loopVar:
      c.tupleVars.incl target
    c.typeCache.takeLocalHeader(dest, n, kind, cr or loopVar)
    if n.exprKind in CallKinds:
      trCall c, dest, n, cr
    else:
      tr c, dest, n
  if cr:
    addPropagationCheck(c, dest, target, false, n.endInfo)

proc trResultDecl(c: var Context; dest: var TokenBuf; n: var Cursor) =
  let info = n.info
  copyInto dest, n:
    c.resultSym = n.symId
    c.typeCache.takeLocalHeader(dest, n, ResultY, c.canRaise)
    tr(c, dest, n)
  # produce `result[0] = Success` statement for initialization:
  if c.canRaise:
    copyIntoKind dest, AsgnS, info:
      copyIntoKind dest, TupatX, info:
        dest.addSymUse c.resultSym, info
        dest.addIntLit 0, info
      dest.addSymUse pool.symId(SuccessName), info

# -------------------- statements -------------------------------------------

proc trStmtsInto(c: var Context; dest: var TokenBuf; n: var Cursor) =
  ## The statement-insertion loop, into a statement list that is already open:
  ## whatever `trCall` collected in `c.hoisted` while translating one
  ## statement goes in front of it. An enclosing statement's own hoists are
  ## parked across the descent.
  var outerHoisted = createTokenBuf(16)
  swap(outerHoisted, c.hoisted)
  while n.hasMore:
    let stmtStart = dest.len
    tr c, dest, n
    if c.hoisted.len > 0:
      # `stmtStart` is past every still-open tag, so the splice cannot
      # invalidate an enclosing scope's bookkeeping.
      dest.insert(c.hoisted, stmtStart)
      c.hoisted.shrink 0
  swap(c.hoisted, outerHoisted)

proc trStmtList(c: var Context; dest: var TokenBuf; n: var Cursor) =
  ## Both `(stmts ...)` and `(scope ...)` are statement lists, so both must
  ## land the hoists here: a `scope` that only recursed would push its
  ## children's temps out to the enclosing `stmts`, in front of the very
  ## locals they read ("could not find symbol").
  copyInto dest, n:
    trStmtsInto c, dest, n

proc trScope(c: var Context; dest: var TokenBuf; n: var Cursor) =
  c.typeCache.openScope()
  trStmtList c, dest, n
  c.typeCache.closeScope()

proc replicateFin(c: var Context; dest: var TokenBuf; idx: int) =
  ## `emitFinCopy` for an exit scope, with frames `idx..^1` taken off the
  ## stack for the duration: the copy runs once they have been left, so a
  ## `raise`/`return`/`break` inside it unwinds only the frames outside them.
  ## Frame `idx` still on the stack would catch a raise in its own handler and
  ## replicate its own body forever; an inner frame would run its `finally`
  ## twice.
  let fin = c.exits[idx].fin
  if cursorIsNil(fin): return
  var left: seq[ExitScope] = @[]
  while c.exits.len > idx: left.add c.exits.pop()
  emitFinCopy c, dest, fin
  while left.len > 0: c.exits.add left.pop()

proc closesLoop(fin: Cursor): bool =
  ## Is it the `finally` that lambdalifting puts around a loop over a `.closure`
  ## iterator (`emitWhileEnd`)?
  result = false
  if not cursorIsNil(fin) and fin.stmtKind == StmtsS:
    let call = fin.childCursor
    if call.hasMore and call.exprKind in CallKinds:
      let callee = call.childCursor
      result = callee.kind == Symbol and
               callee.symId == pool.symId("finalizeCoroutine.0." & SystemModuleSuffix)

proc emitDroppedCheck(c: var Context; dest: var TokenBuf; info: NifLineInfo) =
  ## An iterator's body runs only while a loop drives it: the loop variable it
  ## yields into and the arguments it borrows belong to that loop. A value that
  ## is dropped while parked has no loop, so no statement of the body runs
  ## anymore, no `finally` either: it closes the iterators of its own loops and
  ## returns, which destroys the locals.
  var leave = createTokenBuf(16)
  for i in countdown(c.exits.len - 1, 0):
    if closesLoop(c.exits[i].fin): replicateFin c, leave, i
  copyIntoKind leave, RetS, info:
    leave.addDotToken()
  emitIterCheck dest, "`iterDropped." & $c.tmpCounter, "iterDropped", leave, info
  inc c.tmpCounter

proc trProcDecl(c: var Context; dest: var TokenBuf; n: var Cursor) =
  let decl = n
  var r = asRoutine(n)
  var c2 = Context(ptrSize: c.ptrSize, typeCache: move(c.typeCache),
                   hoisted: createTokenBuf(16), returned: createTokenBuf(4),
                   tupleVars: initHashSet[SymId](),
                   canRaise: hasPragma(r.pragmas, RaisesP),
                   inCoroIter: r.kind == IteratorY,
                   isClosureIter: r.kind == IteratorY and hasPragma(r.pragmas, ClosureP),
                   retType: r.retType, resultSym: SymId(0),
                   errorCodeType: move(c.errorCodeType),
                   loopVarCalls: initTable[SymId, Cursor]())

  # An `{.assembler.}` body is machine code, passed through verbatim.
  let isAsm = hasPragma(r.pragmas, AssemblerP)
  copyInto(dest, n):
    let isConcrete = takeRaisingHeader(c2, dest, decl, n)
    if isConcrete and not isAsm:
      let symId = r.name.symId
      if isLocalDecl(symId):
        c2.typeCache.registerLocal(symId, r.kind, decl)
    if isConcrete and not isAsm and n.kind != DotToken:
      # No body (`.`): an importc or forward declaration stays bodyless.
      c2.typeCache.openScope()
      collectLoopVars n, c2.loopVarCalls
      let info = n.info
      copyIntoKind dest, StmtsS, info:
        if n.stmtKind == StmtsS:
          n.into:
            trStmtsInto c2, dest, n
        else:
          tr c2, dest, n
        if c2.canRaise and isVoidType(r.retType):
          # A void raising routine returns its code and nothing else, so it
          # needs a trailing "nothing went wrong".
          copyIntoKind dest, RetS, info:
            dest.addSymUse pool.symId(SuccessName), info
      c2.typeCache.closeScope()
    else:
      takeTree dest, n
  c.typeCache = move(c2.typeCache)
  c.errorCodeType = move(c2.errorCodeType)

proc trRet(c: var Context; dest: var TokenBuf; n: var Cursor) =
  let info = n.info
  let way = WayOut(kind: ToReturn)
  if finallyOnWayOut(c, way) >= 0:
    # The value is read here, the `finally` may change it, and may change
    # `result`: `return x` is `result = x; return result`. A captured `result`
    # is a field by now and `lambdalifting` has written that assignment.
    var operand = n.childCursor
    if operand.kind != DotToken and c.resultSym != SymId(0) and
        not (operand.kind == Symbol and operand.symId == c.resultSym):
      var asgn = createTokenBuf(16)
      copyIntoKind asgn, AsgnS, info:
        asgn.addSymUse c.resultSym, info
        asgn.addSubtree operand
      var a = beginRead(asgn)
      tr c, dest, a
      endRead a
      if c.returned.len == 0: c.returned.addSymUse c.resultSym, info
    else:
      if operand.kind == TagLit and operand.exprKind != DotX:
        bug "`return` with a value in front of a `finally`", n
      if c.returned.len == 0: c.returned.addSubtree operand
      elif not sameTrees(operand, readonlyCursorAt(c.returned, 0)):
        bug "`return`s of different locations in one routine", n
    leaveBy c, dest, way, createTokenBuf(1), info
    skip n
  else:
    copyInto dest, n:
      trRetOperand c, dest, n

proc trRaise(c: var Context; dest: var TokenBuf; n: var Cursor) =
  ## A `raise` written in the source. The ones this pass produces for a failing
  ## call are built by `addPropagationCheck` and never come back through here.
  let info = n.info
  if n.childCursor.kind == DotToken:
    # Bare `(raise .)`: raise again the code that reached the innermost
    # handler — for a `ref` exception that is `Failure`, the exception itself
    # stays in the threadvar `exc`. Outside a raises proc and outside any
    # `try` there is no error channel, so we degrade to a bare `(ret .)`.
    skip n # the whole bare `(raise .)`
    var reraise = NoSymId
    for i in countdown(c.exits.len - 1, 0):
      if c.exits[i].reraise != NoSymId:
        reraise = c.exits[i].reraise
        break
    if c.canRaise or catchingFrame(c) >= 0:
      var code = createTokenBuf(2)
      if reraise != NoSymId: code.addSymUse reraise, info
      else: code.addSymUse pool.symId(FailureName), info
      emitUnwind c, dest, code, info
    else:
      leaveBy c, dest, WayOut(kind: ToReturn), createTokenBuf(1), info
    return

  var code = createTokenBuf(8)
  n.into:
    tr c, code, n
  emitUnwind c, dest, code, info

proc trScopeOf(c: var Context; dest: var TokenBuf; n: var Cursor; info: NifLineInfo) =
  ## Translate one body — a `try` body or an `except` body — into a `(scope)`.
  ## It has to be a `scope` and not a `stmts`: the construct that used to make
  ## it a destructor scope is being dissolved here, and the destroyer only
  ## treats `(scope)` as one.
  c.typeCache.openScope()
  copyIntoKind dest, ScopeS, info:
    if n.stmtKind == StmtsS:
      n.into:
        trStmtsInto c, dest, n
    else:
      tr c, dest, n
  c.typeCache.closeScope()

proc trTry(c: var Context; dest: var TokenBuf; n: var Cursor) =
  ## Lower `try` to the flat goto form — the shape `lengcgen` used to build at
  ## the very end, now built here, so nothing downstream has to know what a
  ## `try` is:
  ##
  ##   <except binding>      # declared up front, the raise sites assign to it
  ##   (scope <body>)        # a raise inside became a `jmp` to `exlab`
  ##   <finally>             # the fall-through path's copy
  ##   (jmp `exend.N)
  ##   (lab :`exlab.N)
  ##   (scope <handler>)
  ##   <finally>             # the caught path's copy
  ##   (jmp `exend.N)
  ##   (lab :`finlab.N)      # a pad: one for each target of the exits that
  ##   (scope <finally>)     # leave the body or a handler and owe the finally
  ##   <go on to the target>
  ##   (lab :`exend.N)
  ##
  ## The labels are direct children of the enclosing statement list on purpose:
  ## `destroyer.collectLabels` scans direct children only, and a label it
  ## cannot see is a jump whose scope exits run no destructors.
  ##
  ## The handler skips the fall-through path's finally and gets its own copy,
  ## because the raise that reached it did not run this `try`'s finally — an
  ## exception caught here has its cleanup owed at the end of the handler, the
  ## same ordering the destroyer used to produce.
  let info = n.info
  let tryStart = n
  let destStart = dest.len
  var body = sub(n)
  var probe = body
  skip probe                 # -> first `except`, or the `fin`, or nothing
  let hasExcept = probe.substructureKind == ExceptU
  var q = probe
  while q.substructureKind == ExceptU: skip q
  let fin = if q.substructureKind == FinU: q.childCursor else: default(Cursor)

  let handlerLab = if hasExcept: freshLabel(c, "`exlab.") else: NoSymId
  let endLab = freshLabel(c, "`exend.")

  # `except E as e:` — the binding is declared in front of the `try`, because
  # the sites that assign to it are inside the body.
  var excVar = NoSymId
  if hasExcept:
    var h = probe
    inc h
    if h.stmtKind == LetS:
      copyInto dest, h:
        excVar = h.symId
        c.typeCache.takeLocalHeader(dest, h, LetY)
        assert h.isDotToken
        dest.addSubtree h
        inc h
    else:
      # No binding, but a bare `raise` in the handler still needs the code.
      excVar = pool.symId("`exc." & $c.tmpCounter)
      inc c.tmpCounter
      let errorCode = pool.symId(ErrorCodeName)
      copyIntoKind dest, VarS, info:
        dest.addSymDef excVar, info
        dest.addEmpty2 info # export marker, pragmas
        dest.addSymUse errorCode, info
        dest.addDotToken()
      c.typeCache.registerLocal(excVar, VarY, cursorAt(c.errorCodeType, 0))

  # --- the guarded body, and the fall-through path ----------------------
  var bodyLabels = initHashSet[SymId]()
  collectLabels body, bodyLabels
  c.exits.add ExitScope(kind: TryExit, label: handlerLab, exceptVar: excVar,
                        fin: fin, labels: ensureMove bodyLabels)
  trScopeOf c, dest, body, info
  # The frame comes off before the finally: a raise inside it propagates out of
  # this `try`, and must not replicate the body it is already running.
  var frame = c.exits.pop()
  # Emitted after the scope, so a body local's destructor runs before the
  # finally — which is well defined precisely because a `try` body is a real
  # scope and its finally can never name what it declares.
  emitFinCopy c, dest, fin

  if hasExcept:
    copyIntoKind dest, JmpS, info:
      dest.addSymUse endLab, info
    copyIntoKind dest, LabS, info:
      dest.addSymDef handlerLab, info

    var h = probe
    var first = true
    while h.substructureKind == ExceptU:
      let hinfo = h.info
      if not first:
        copyIntoKind dest, JmpS, hinfo:
          dest.addSymUse endLab, hinfo
      first = false
      var hh = sub(h)
      skip hh                # the `E as e` binding or the matched type
      # A raise inside the handler propagates out of this `try` — it is not
      # caught by the handler it is raised in — but still owes this `try`'s
      # finally, so the frame stays on the stack without a catch label.
      var handlerLabels = initHashSet[SymId]()
      collectLabels hh, handlerLabels
      c.exits.add ExitScope(kind: TryExit, label: NoSymId, exceptVar: NoSymId,
                            reraise: excVar, fin: fin,
                            labels: ensureMove handlerLabels,
                            waysOut: move frame.waysOut, leaving: frame.leaving)
      trScopeOf c, dest, hh, hinfo
      frame = c.exits.pop()
      emitFinCopy c, dest, fin
      skip h

  if frame.waysOut.len > 0:
    copyIntoKind dest, JmpS, info:
      dest.addSymUse endLab, info
    emitWaysOut c, dest, frame, info
  if hasExcept or frame.waysOut.len > 0:
    copyIntoKind dest, LabS, info:
      dest.addSymDef endLab, info
  if frame.leaving != NoSymId:
    # `dest` was at a statement boundary at `destStart`
    var decl = createTokenBuf(8)
    copyIntoKind decl, VarS, info:
      decl.addSymDef frame.leaving, info
      decl.addEmpty2 info # export marker, pragmas
      decl.addSymUse pool.symId(ErrorCodeName), info
      decl.addDotToken()
    dest.insert decl, destStart

  n = tryStart
  skip n

proc trJmp(c: var Context; dest: var TokenBuf; n: var Cursor) =
  let target = n.childCursor.symId
  var i = c.exits.len - 1
  while i >= 0 and not (c.exits[i].kind in {TryExit, LabelScope} and target in c.exits[i].labels): dec i
  refuseInFinally c, i + 1, "jump out of", n.info
  leaveBy c, dest, WayOut(kind: ToLabel, target: target), createTokenBuf(1), n.info
  skip n

proc trCoroForCall(c: var Context; dest: var TokenBuf; n: var Cursor) =
  ## The iterator call of a `corofor` is not a call whose value can be put
  ## into a temp: it is the loop, `cps` expands it. Its arguments are
  ## ordinary operands, except the loop variable's address, which hands the
  ## iterator the whole slot — the success tuple, for a raising iterator.
  var argCount = 0
  var a = n
  a = sub(a)   # peek only, never left
  skip a       # the callee
  while a.hasMore:
    inc argCount
    skip a
  copyInto dest, n:
    tr c, dest, n # the callee
    var i = 0
    while n.hasMore:
      if i == argCount - 2:
        takeTree dest, n # `(haddr forLoopVar)`, see `loopVarArg`
      else:
        tr c, dest, n
      inc i

proc trCoroFor(c: var Context; dest: var TokenBuf; n: var Cursor) =
  ## `(corofor (call iter args... (haddr forLoopVar) (haddr cell)) BODY)`.
  ## A raising `.passive` iterator writes its error code into the loop
  ## variable's first half and ends, so once the loop is over the code is
  ## checked like a raising call's temp. A `break` jumps past the check;
  ## the code is `Success` on every other way out of the loop, since the
  ## iterator's `result[0] = Success` runs on its first step.
  let info = n.info
  var loopVar = NoSymId
  c.exits.add ExitScope(kind: BlockExit, label: NoSymId, exceptVar: NoSymId,
                        fin: default(Cursor))
  copyInto dest, n:
    if n.exprKind in CallKinds:
      let v = loopVarOf(n)
      if v != NoSymId and c.tupleVars.contains(v): loopVar = v
      trCoroForCall c, dest, n
    while n.hasMore: tr c, dest, n
  discard c.exits.pop()
  if loopVar != NoSymId:
    addPropagationCheck(c, dest, loopVar, false, info)

proc trLoopOrBlock(c: var Context; dest: var TokenBuf; n: var Cursor) =
  ## `block`/`while`/`corofor`: a `break` inside lands here, so the unwinder
  ## has to be able to stop at it.
  var label = NoSymId
  if n.stmtKind == BlockS:
    let l = n.childCursor
    if l.kind in {Symbol, SymbolDef}: label = l.symId
  c.exits.add ExitScope(kind: BlockExit, label: label, exceptVar: NoSymId,
                        fin: default(Cursor))
  copyInto dest, n:
    while n.hasMore: tr c, dest, n
  discard c.exits.pop()

proc trPragmaBlock(c: var Context; dest: var TokenBuf; n: var Cursor) =
  ## `(pragmax <pragmas> <body>)`: the pragmas are opaque here — the overflow
  ## and cast blocks are `constparams`' business — but the body is ordinary
  ## code and may raise.
  copyInto dest, n:
    dest.takeTree n # pragmas
    while n.hasMore: tr c, dest, n

proc trObjConstr(c: var Context; dest: var TokenBuf; n: var Cursor) =
  takeInto dest, n:
    takeTree dest, n # type
    while n.hasMore:
      if n.substructureKind == KvU:
        takeInto dest, n:
          takeTree dest, n # key
          tr c, dest, n
          if n.hasMore:
            # optional inheritance
            takeTree dest, n
      else:
        # V-Table:
        takeTree dest, n

proc tr(c: var Context; dest: var TokenBuf; n: var Cursor) =
  case n.kind
  of Symbol:
    if (n.symId == c.resultSym and c.canRaise) or c.tupleVars.contains(n.symId):
      let info = n.info
      copyIntoKind dest, TupatX, info:
        dest.addSymUse n.symId, info
        dest.addIntLit 1, info
    else:
      dest.addSubtree n
    inc n
  of SymbolDef, Ident, IntLit, UIntLit, FloatLit, CharLit, StrLit, UnknownToken, DotToken, EofToken:
    takeTree dest, n
  of TagLit:
    let ek = n.exprKind
    case ek
    of CallKinds:
      trCall c, dest, n, false
    of TypeofX:
      takeTree dest, n
    of PragmaxX:
      trPragmaBlock c, dest, n
    of DotX:
      takeInto dest, n:
        tr c, dest, n
        while n.hasMore:
          dest.takeTree n
    of OconstrX, NewobjX:
      # A `ref` object's constructor has the shape of an object's: a field's key shares its symbol with a
      # local of the same name and is not that local.
      trObjConstr c, dest, n
    else:
      case n.stmtKind
      of ProcS, FuncS, MethodS, ConverterS:
        trProcDecl c, dest, n
      of IteratorS:
        # A `.passive` or `.closure` iterator is a coroutine like any other: a
        # raising one yields into an `(ErrorCode, T)` slot, see `trCoroFor`.
        let pragmas = asRoutine(n).pragmas
        if hasPragma(pragmas, PassiveP) or hasPragma(pragmas, ClosureP):
          trProcDecl c, dest, n
        else:
          copyInto dest, n:
            while n.hasMore:
              tr c, dest, n
      of LocalDecls - {ResultS}:
        trLocal c, dest, n
      of ResultS:
        trResultDecl c, dest, n
      of YldS:
        let info = n.info
        refuseInFinally c, 0, "`yield` in", info
        copyInto dest, n:
          while n.hasMore:
            tr c, dest, n
        if c.isClosureIter: emitDroppedCheck c, dest, info
      of ScopeS:
        trScope c, dest, n
      of StmtsS, AlwaysS:
        trStmtList c, dest, n
      of RetS:
        trRet c, dest, n
      of RaiseS:
        trRaise c, dest, n
      of TryS:
        trTry c, dest, n
      of BreakS:
        bug "`break` reached Hexer: the Final IR lowers every `break` to a `jmp`", n
      of JmpS:
        trJmp c, dest, n
      of BlockS, WhileS:
        trLoopOrBlock c, dest, n
      of CoroforS:
        trCoroFor c, dest, n
      of MacroS, TemplateS, TypeS:
        takeTree dest, n
      of AsgnS, CallS, CmdS, EmitS, IfS, WhenS,
         ContinueS, ForS, CaseS,
         PragmasS, PragmaxS, InclS, ExclS, IncS, DecS, IncludeS, ImportS, ImportasS,
         FromimportS, ImportexceptS, ExportS, ExportexceptS, CommentS,
         DiscardS, UnpackdeclS, AssumeS, AssertS, InvariantS, CallstrlitS,
         InfixS, PrefixS, HcallS, StaticstmtS, BindS, MixinS, UsingS,
         AsmS, DeferS, LabS, NoStmt:
        # generic container: copy the head and recurse into the children
        copyInto dest, n:
          while n.hasMore:
            tr c, dest, n
  else:
    raiseAssert "BUG: unexpected ParRi in eraiser.tr" # classic ParRi only

proc injectRaisingCalls*(pass: var Pass; ptrSize: int) =
  var n = pass.n  # Extract cursor locally
  var c = Context(ptrSize: ptrSize, typeCache: createTypeCache(pass.bits),
                  hoisted: createTokenBuf(16), returned: createTokenBuf(4), tupleVars: initHashSet[SymId](),
                  errorCodeType: createTokenBuf(1))
  c.errorCodeType.addSymUse pool.symId(ErrorCodeName), NoLineInfo
  c.retType = c.typeCache.builtins.voidType
  collectLoopVars n, c.loopVarCalls # skips the routines, they have their own
  c.typeCache.openScope()
  tr(c, pass.dest, n)  # Write to pass.dest
  c.typeCache.closeScope()
