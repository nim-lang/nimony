## For-loop plugin backing `std/parfor`'s `||<` iterator.
##
## Rewrites `for i in a ||< b: BODY` into a worker-pool fan-out plus a structured
## join. The emitted shape (nifler "nim-parsed" dialect, re-sem'd in place):
##
##   (stmts
##     (call ensureParPool)
##     (var pforA … <a>) (var pforB … <b>)
##     (var pforStep … <step>) (var pforChunkSize … <chunkSize>) (var pforWorkload … <workload>)
##     (var pforJ … (call default ParJoin))
##     (var pforIters … (call parIterCount pforA pforB pforStep))
##     (var pforGrain … (call parGrain pforIters pforChunkSize))
##     (var pforTotal … (call parChunkCount pforIters pforGrain))
##     (call parBegin pforJ pforTotal)
##     (proc pforChunk … {.passive, closure.} (params pforLo pforHi)
##       (stmts
##         (var pforIt … pforLo)
##         (while (infix < pforIt pforHi)
##           (stmts
##             (let pforI . (pragmas (used)) . (infix + pforA (infix * pforIt pforStep)))
##             (pragmas (call linearObligation X pforI "reason"))*
##             <BODY[i→pforI]> (asgn pforIt (infix + pforIt 1))))
##         (call parChunkDone (call addr pforJ))))
##     (var pforK … 0)
##     (while (infix < pforK pforTotal)
##       (stmts
##         (let pforLo2 … (call parChunkLo pforGrain pforK))
##         (let pforHi2 … (call parChunkHi pforIters pforGrain pforK))
##         (call parSubmit (call delay (call pforChunk pforLo2 pforHi2)) pforK)
##         (asgn pforK (infix + pforK 1))))
##     (call parWait pforJ pforWorkload))
##
## `pforLo`/`pforHi` chunk the *iteration index* space `[0, pforIters)`; the
## runner maps each index back to `pforA + j*pforStep`. The body is spliced
## typed; the loop variable (a resolved `Symbol`) is substituted by the fresh
## ident `pforI`. Outer reads (`input`) and the disjoint output (`x[i]`) are
## captured by the closure. `X` is every outer variable the body names; see
## "shared variables" below for what `derefs` then checks.

import plugins

# ── input navigation ───────────────────────────────────────────────────────

proc loopVarSym(n: NifCursor): SymId =
  ## The resolved loop-variable symbol, from `(unpackflat (let (symdef i) …))`.
  var vars = forLoopVars(n)
  if vars.kind == TagLit and vars.otherKind == UnpackflatU:
    vars = firstChild(vars)          # (let …)
    if vars.kind == TagLit:
      vars = firstChild(vars)        # (symdef i)
    if vars.kind == SymbolDef:
      return vars.symId
  result = default(SymId)

proc collectArgs(n: NifCursor): seq[NifCursor] =
  result = @[]
  var c = forLoopCallArgs(n)
  c.into:
    while c.hasMore:
      result.add c
      skip c

# ── shared variables ─────────────────────────────────────────────────────────
# The plugin does not decide what the body writes: in its typed input nothing
# says which arguments a call takes by `var`, which calls return a location or
# which accessors are `.linear`. It emits `{.linearObligation(x, pforI, …).}`
# for every outer variable `x` the body names instead, and `derefs`, which
# knows all of that, holds the body to the rule: `x` is written only
# element-wise, at `x[i]` or `x[i ± const]` with one offset, through built-in
# indexing or a `.linear` accessor; once written, no other element of it is
# read. Chunks then write disjoint elements, and read only what they write or
# what nobody writes.

proc has(s: seq[SymId]; x: SymId): bool =
  for y in s:
    if y == x: return true
  false

proc displayName(s: SymId): string =
  ## Source name of `s` for an error message, without the `.N.module` suffix.
  result = symBasename(s)

type BodyScope = enum parallelBody, innerLoop, innerRoutine

proc collectLocals(locals: var seq[SymId]; n: var NifCursor; scope: BodyScope): NifCursor =
  ## Return the first invalid exit, or an exhausted cursor on success.
  result = default(NifCursor)
  if n.kind == SymbolDef:
    locals.add n.symId
    skip n
  elif n.kind == TagLit:
    let kind = n.stmtKind
    var childScope = scope
    if scope != innerRoutine:
      # `continue` skips the increment; `return` and `raise` can skip parChunkDone.
      case kind
      of ProcS, FuncS, IteratorS, ConverterS, MethodS, MacroS, TemplateS:
        childScope = innerRoutine
      of ContinueS:
        if scope == parallelBody: return n
      of RetS, RaiseS: return n
      else: discard
    n.into:
      var i = 0
      while n.hasMore:
        # Only the body, not the iterator or condition, targets the inner loop.
        if scope == parallelBody and ((kind == ForS and i == 2) or (kind == WhileS and i == 1)):
          childScope = innerLoop
        result = collectLocals(locals, n, childScope)
        if result.hasMore: return
        inc i
  else:
    skip n

proc collectShared(n: var NifCursor; loopSym: SymId; locals: seq[SymId];
                   shared: var seq[SymId]) =
  ## The outer symbols the body names, except the loop variable and the
  ## body's own locals. `derefs` drops an obligation on what is not a variable
  ## (a constant, a routine, a type).
  if n.kind == Symbol:
    let s = n.symId
    if s != loopSym and not has(locals, s) and not has(shared, s):
      shared.add s
    skip n
  elif n.kind == TagLit:
    # a field name is no variable: `(dot x field depth)`, `(kv field value)`
    let fieldPos = if n.exprKind in {DotX, DdotX}: 1
                   elif n.otherKind == KvU: 0
                   else: -1
    var i = 0
    n.into:
      while n.hasMore:
        if i == fieldPos: skip n
        else: collectShared(n, loopSym, locals, shared)
        inc i
  else:
    skip n

# ── body rewriting ──────────────────────────────────────────────────────────

proc emitBody(o: var NifBuilder; n: var NifCursor; loopSym: SymId) =
  ## Copy the typed body, replacing each use of `loopSym` with `(ident pforI)`.
  if n.kind == TagLit:
    o.copyInto(n):
      while n.hasMore:
        emitBody(o, n, loopSym)
  elif n.kind == Symbol and n.symId == loopSym:
    o.addIdent("pforI")
    skip n
  else:
    o.addSubtree(n)
    skip n

# ── builder helpers (nifler "nim-parsed" dialect) ────────────────────────────

proc beginCall(o: var NifBuilder; fn: string) =
  ## Opens `(call <fn>`; the caller emits arguments and closes the tree.
  o.openTree("call")
  o.addIdent(fn)

proc beginVar(o: var NifBuilder; tag, name: string) =
  ## Opens `(<tag> <name> . . .` (a `var`/`let` decl) — caller emits the
  ## initializer expression and closes the tree.
  o.openTree(tag)
  o.addIdent(name)
  o.addEmptyNode3()   # exported, pragmas, type

proc emitInfix(o: var NifBuilder; op, lhs, rhs: string) =
  o.openTree("infix")
  o.addIdent(op)
  o.addIdent(lhs)
  o.addIdent(rhs)
  o.closeTree()

proc emitIncr(o: var NifBuilder; name: string) =
  ## `(asgn name (infix + name 1))`
  o.openTree("asgn")
  o.addIdent(name)
  o.openTree("infix")
  o.addIdent("+")
  o.addIdent(name)
  o.addIntLit(1)
  o.closeTree()
  o.closeTree()

# ── transform ────────────────────────────────────────────────────────────────

proc transform(n: NifCursor): NifBuilder =
  let info = n.info
  result = createTree()

  let loopSym = loopVarSym(n)
  if loopSym == default(SymId):
    return errorTree("`||<` parallel-for: could not resolve the loop variable", info)

  # Overload resolution fills the `step`/`chunkSize`/`workload` defaults and
  # normalises any named args into declaration order, so a resolved `||<` always
  # arrives with all five positional args (a, b, step, chunkSize, workload) —
  # the plugin needs no default-handling logic of its own.
  let args = collectArgs(n)
  if args.len < 5:
    return errorTree("`||<` parallel-for expects `a || b` (optionally with step / chunkSize / workload)", info)

  var locals: seq[SymId] = @[]
  var lb = forLoopBody(n)
  let invalid = collectLocals(locals, lb, parallelBody)
  if invalid.hasMore:
    let keyword = if invalid.stmtKind == RetS: "return" else: invalid.tagText
    return errorTree("`" & keyword & "` is not allowed in a `||<` loop body", invalid)
  var shared: seq[SymId] = @[]
  var sb = forLoopBody(n)
  collectShared(sb, loopSym, locals, shared)
  let reason = "is shared by the chunks of a `||<` loop over `" &
    displayName(loopSym) & "`"

  # Wrap in a `block` so the helper locals (pforA, pforJ, pforChunk, …) get a
  # fresh scope -- several `||<` loops can then coexist in one routine.
  result.openTree("block")
  result.addDotToken()
  result.withTree StmtsS, info:
    # ensureParPool()
    result.beginCall("ensureParPool"); result.closeTree()

    # var pforA = <a>; pforB = <b>; pforStep = <step>; pforChunkSize = <chunkSize>; pforWorkload = <workload>
    result.beginVar("var", "pforA"); result.addSubtree(args[0]); result.closeTree()
    result.beginVar("var", "pforB"); result.addSubtree(args[1]); result.closeTree()
    result.beginVar("var", "pforStep"); result.addSubtree(args[2]); result.closeTree()
    result.beginVar("var", "pforChunkSize"); result.addSubtree(args[3]); result.closeTree()
    result.beginVar("var", "pforWorkload"); result.addSubtree(args[4]); result.closeTree()

    # var pforJ = default(ParJoin)
    result.beginVar("var", "pforJ")
    result.beginCall("default"); result.addIdent("ParJoin"); result.closeTree()
    result.closeTree()

    # var pforIters = parIterCount(pforA, pforB, pforStep)
    result.beginVar("var", "pforIters")
    result.beginCall("parIterCount")
    result.addIdent("pforA"); result.addIdent("pforB"); result.addIdent("pforStep")
    result.closeTree()
    result.closeTree()

    # var pforGrain = parGrain(pforIters, pforChunkSize)
    result.beginVar("var", "pforGrain")
    result.beginCall("parGrain")
    result.addIdent("pforIters"); result.addIdent("pforChunkSize")
    result.closeTree()
    result.closeTree()

    # var pforTotal = parChunkCount(pforIters, pforGrain)
    result.beginVar("var", "pforTotal")
    result.beginCall("parChunkCount")
    result.addIdent("pforIters"); result.addIdent("pforGrain")
    result.closeTree()
    result.closeTree()

    # parBegin(pforJ, pforTotal)
    result.beginCall("parBegin")
    result.addIdent("pforJ"); result.addIdent("pforTotal")
    result.closeTree()

    # proc pforChunk(pforLo, pforHi: int) {.passive, closure.} = ...
    result.openTree("proc")
    result.addIdent("pforChunk")
    result.addEmptyNode3()              # exported, pattern, generics
    result.openTree("params")
    block:
      result.openTree("param"); result.addIdent("pforLo")
      result.addEmptyNode2(); result.addIdent("int"); result.addDotToken()
      result.closeTree()
      result.openTree("param"); result.addIdent("pforHi")
      result.addEmptyNode2(); result.addIdent("int"); result.addDotToken()
      result.closeTree()
    result.closeTree()                   # /params
    result.addDotToken()                # return type (void)
    result.openTree("pragmas")
    result.addIdent("passive"); result.addIdent("closure")
    result.closeTree()
    result.addDotToken()                # effects
    result.withTree StmtsS, info:
      # pforLo/pforHi are iteration indices; map each back to `pforA + j*pforStep`.
      # var pforIt = pforLo
      result.beginVar("var", "pforIt"); result.addIdent("pforLo"); result.closeTree()
      # while pforIt < pforHi:
      #   let pforI = pforA + pforIt * pforStep; <body>; pforIt = pforIt + 1
      result.openTree("while")
      result.emitInfix("<", "pforIt", "pforHi")
      result.withTree StmtsS, info:
        # let pforI = pforA + pforIt * pforStep
        # `(used)`: a body that never reads the loop variable leaves it
        # without a reference, as an ordinary `for` variable may be
        result.openTree("let")
        result.addIdent("pforI")
        result.addDotToken()             # exported
        result.openTree("pragmas"); result.addIdent("used"); result.closeTree()
        result.addDotToken()             # type
        result.openTree("infix"); result.addIdent("+"); result.addIdent("pforA")
        result.openTree("infix"); result.addIdent("*")
        result.addIdent("pforIt"); result.addIdent("pforStep")
        result.closeTree()               # /inner infix
        result.closeTree()               # /outer infix
        result.closeTree()               # /let
        for x in shared:
          result.openTree("pragmas")
          result.openTree("call")
          result.addIdent("linearObligation")
          result.addSymUse(x, info)
          result.addIdent("pforI")
          result.addStrLit(reason)
          result.closeTree()
          result.closeTree()
        var body = forLoopBody(n)
        emitBody(result, body, loopSym)
        result.emitIncr("pforIt")
      result.closeTree()                 # /while
      # parChunkDone(addr pforJ)
      result.beginCall("parChunkDone")
      result.beginCall("addr"); result.addIdent("pforJ"); result.closeTree()
      result.closeTree()
    result.closeTree()                   # /proc

    # var pforK = 0
    result.beginVar("var", "pforK"); result.addIntLit(0); result.closeTree()

    # while pforK < pforTotal:
    #   let pforLo2 = parChunkLo(pforGrain, pforK)
    #   let pforHi2 = parChunkHi(pforIters, pforGrain, pforK)
    #   parSubmit(delay(pforChunk(pforLo2, pforHi2)), pforK)   -- pforK spreads
    #     chunks across stripes; submit-all-then-`parWait` is the structured join.
    #   pforK = pforK + 1
    result.openTree("while")
    result.emitInfix("<", "pforK", "pforTotal")
    result.withTree StmtsS, info:
      result.beginVar("let", "pforLo2")
      result.beginCall("parChunkLo")
      result.addIdent("pforGrain"); result.addIdent("pforK")
      result.closeTree(); result.closeTree()
      result.beginVar("let", "pforHi2")
      result.beginCall("parChunkHi")
      result.addIdent("pforIters"); result.addIdent("pforGrain"); result.addIdent("pforK")
      result.closeTree(); result.closeTree()
      result.beginCall("parSubmit")
      result.beginCall("delay")
      result.beginCall("pforChunk")
      result.addIdent("pforLo2"); result.addIdent("pforHi2")
      result.closeTree()                 # /pforChunk
      result.closeTree()                 # /delay
      result.addIdent("pforK")
      result.closeTree()                 # /parSubmit
      result.emitIncr("pforK")
    result.closeTree()                   # /while

    # parWait(pforJ, pforWorkload)
    result.beginCall("parWait")
    result.addIdent("pforJ"); result.addIdent("pforWorkload")
    result.closeTree()
  result.closeTree()                     # /block

let input = loadPluginInput()
saveTree transform(input)
