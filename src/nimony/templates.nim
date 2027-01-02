#       Nimony Compiler
# (c) Copyright 2024 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

## This module implements the template expansion mechanism.
##
## Formerly textually `include`d into sem.nim; now a separate module. Template
## expansion is purely a token-substitution pass — it does not re-enter the sem
## dispatcher — so this module needs no callbacks into the core.

when defined(nimony):
  {.feature: "lenientnils".}
  {.feature: "untyped".}
import std / [tables, sets, assertions]
include ".." / lib / nifprelude
include ".." / lib / compat2
import ".." / lib / symparser
import ".." / models / tags
import nimony_model, symtabs, decls, programs,
  semdata, sembasics, semos, semuntyped

type
  ExpansionContext = object
    newVars: Table[SymId, SymId]
    formalParams, typevars: Table[SymId, Cursor]
    firstVarargMatch: Cursor
    varargsCount: int ## the arguments in the varargs slot, from `firstVarargMatch` on
    inferred: ptr Table[SymId, Cursor]
    checkedParams: HashSet[SymId] ## parameters whose argument was semchecked
                                  ## before the expansion: all but `untyped` ones
    usedParams: HashSet[SymId]    ## the `checkedParams` already substituted once
    freshSyms: seq[SymId]         ## what renamed copies of an argument declare

type
  ArgPosition = enum
    KeepsScope  ## module scope, or an argument of a call that decides later
    OpensScope  ## nested in a construct that has a scope of its own

proc isModuleVar(n: Cursor): bool =
  ## A variable that is a global only because module scope declares globals.
  result = n.stmtKind in {GvarS, GletS} and not hasPragma(asLocal(n).pragmas, GlobalP)

proc collectDefs(c: var SemContext; n: Cursor; newDefs: var Table[SymId, SymId];
                 toLocals, all: bool) =
  ## Maps the symbols that `n` declares to fresh ones: with `toLocals` its module
  ## variables, which become locals, and with `all` everything else too. Field
  ## names are numbered per object and stay as they are.
  var n = n
  if n.isTagLit:
    let isField = n.substructureKind in {FldU, GfldU}
    let toLocal = toLocals and isModuleVar(n)
    n.into:
      while n.hasMore:
        if not n.isSymbolDef:
          collectDefs c, n, newDefs, toLocals, all
        elif toLocal:
          var name = pool.symBasename(n.symId)
          c.makeLocalSym(name)
          newDefs[n.symId] = pool.symId(name)
        elif all and not isField:
          newDefs[n.symId] = newSymId(c, n.symId)
        skip n

proc copyRenamed(dest: var TokenBuf; n: Cursor; newDefs: Table[SymId, SymId];
                 toLocals: bool) =
  ## Copies `n` with the symbols `collectDefs` found renamed.
  var n = n
  case n.kind
  of Symbol, SymbolDef:
    let s = newDefs.getOrDefault(n.symId)
    if s == SymId(0):
      dest.addSubtree n
    elif n.isSymbolDef:
      dest.addSymDef(s, n.info)
    else:
      dest.addSymUse(s, n.info)
  of TagLit:
    if toLocals and isModuleVar(n):
      dest.addParLe(if n.stmtKind == GletS: LetS else: VarS, n.info)
    else:
      dest.addParLe(n.cursorTagId, n.info)
    n.into:
      while n.hasMore:
        copyRenamed dest, n, newDefs, toLocals
        skip n
      dest.addParRi(n.endInfo)
  else:
    dest.addSubtree n

proc substituteArg(c: var SemContext; dest: var TokenBuf; e: var ExpansionContext;
                   param: SymId; arg: Cursor; pos: ArgPosition) =
  ## Emits the argument `arg` for a use of `param`. What a semchecked argument
  ## declares is already bound to symbols, so
  ##
  ## * every further copy of it needs symbols of its own, and
  ## * a variable it declares at module scope is a global, but has to be a local
  ##   when the template puts the argument into a scope, as in `block: body`. A
  ##   global would be initialized before the program runs and never destroyed.
  if param in e.checkedParams:
    let toLocals = pos == OpensScope and c.currentScope.kind == ToplevelScope
    let isCopy = e.usedParams.containsOrIncl(param)
    var newDefs = initTable[SymId, SymId]()
    if toLocals or isCopy:
      collectDefs c, arg, newDefs, toLocals, all = isCopy
    if newDefs.len == 0:
      dest.addSubtree arg
    else:
      copyRenamed dest, arg, newDefs, toLocals
      for _, s in newDefs: e.freshSyms.add s
  else:
    dest.addSubtree arg

proc expandTemplateImpl(c: var SemContext; dest: var TokenBuf;
                        e: var ExpansionContext; body: Cursor;
                        atToplevel: bool; pos = KeepsScope) =
  ## Expands a single tree/token of the template body into `dest`.
  ##
  ## `atToplevel` says that what lands here lands at module scope: the call site
  ## is toplevel and nothing between the body root and this node opened a scope.
  ## It decides the layout of a name the body declares. A template's own body is
  ## semchecked in the template's scope, so everything it declares that is not
  ## routine-like got a local name there (`identToSym`), and `newSymId` keeps
  ## whatever layout it copies — so `template t() = (let x = 1)` expanded at
  ## module scope produced `x.1`, a local-layout name on a module-level `gvar`.
  ## Such a decl is not indexed (`nifcoreparse.toModuleString` indexes by the
  ## name's shape), so the module compiles and cannot be imported: nifasm reads
  ## a foreign module's decls through that index and fails with "Unknown symbol"
  ## on the module init that reads it.
  var body = body
  case body.kind
  of UnknownToken, EofToken, ParLe, ParRi, ExtendedSuffix, LineInfoLit, DotToken, Ident:
    dest.addSubtree body
  of Symbol:
    let s = body.symId
    let arg = e.formalParams.getOrDefault(s)
    if arg != default(Cursor):
      substituteArg c, dest, e, s, arg, pos
    else:
      let nv = e.newVars.getOrDefault(s)
      if nv != SymId(0):
        dest.addSymUse(nv, body.info)
      else:
        let tv = e.inferred[].getOrDefault(s)
        if tv != default(Cursor):
          dest.addSubtree tv
        else:
          dest.addSubtree body # keep Symbol as it was
  of SymbolDef:
    let s = body.symId
    # One fresh symbol per template symbol and expansion. The same one can be
    # declared more than once: in the branches of a `when` (see
    # `semuntyped.WhenFrame`), of which only one survives.
    var newDef = e.newVars.getOrDefault(s)
    if newDef == SymId(0):
      newDef = newSymId(c, s, forceGlobal = atToplevel)
      e.newVars[s] = newDef
    dest.addSymDef(newDef, body.info)
  of StrLit, CharLit, IntLit, UIntLit, FloatLit:
    dest.addSubtree body
  of TagLit:
    let forStmt = asForStmt(body)
    if forStmt.kind == ForS and forStmt.iter.exprKind == UnpackX:
      # the loop body is expanded once per matched vararg; the `(for …)`
      # tree itself produces no output
      assert forStmt.vars.substructureKind == UnpackflatU
      var arg = e.firstVarargMatch
      var fv = forStmt.vars
      inc fv
      inc fv
      let vid = fv.symId
      if e.varargsCount > 0 and not arg.isDotToken:
        # every copy of the body declares its locals afresh
        let outerVars = e.newVars
        for _ in 0 ..< e.varargsCount:
          e.newVars = outerVars
          e.formalParams[vid] = arg
          expandTemplateImpl c, dest, e, forStmt.body, atToplevel, pos
          skip arg
    elif body.exprKind == UnpackX:
      var un = body
      un = sub(un) # bounded: `kind` is ParRi for a bare `unpack()`
      var arg = e.firstVarargMatch
      if not un.hasMore:
        # `unpack()` variant:
        for _ in 0 ..< e.varargsCount:
          dest.takeTree arg
      else:
        # `unpack(fn)` variant:
        for _ in 0 ..< e.varargsCount:
          dest.addParLe CallX, arg.info
          dest.copyTree un # fn
          dest.takeTree arg
          dest.addParRi()
    else:
      dest.addParLe(body.cursorTagId, body.info)
      # Module scope survives a `(stmts …)` list, the branches of a `when` (only
      # one survives, and it declares into the enclosing scope), and the name of
      # a declaration sitting in one. Everything else — a routine body, a
      # `block`, the branches of an `if` — is a scope of its own in `identToSym`'s
      # eyes, so a name declared under it keeps the local layout it already has.
      # An `elif`/`else` passes module scope on only when its parent did, which
      # of the three constructs owning them is `when` alone.
      let listy = body.stmtKind in {StmtsS, WhenS} or
                  body.substructureKind in {ElifU, ElseU}
      # A local declared in the body may have been typed `untyped` when the
      # template's own body was checked — `let n = call` can be nothing else
      # there. That type must not travel into the expansion: here the
      # initializer is typed, and a local claiming `untyped` over a real value
      # makes the next thing to read it (`return n`, an assignment, a call that
      # has to pick an overload) report a mismatch nobody can act on. Blanking
      # the slot is what the source said, and the expansion is semchecked
      # again, so the type is inferred from the value where it can be known.
      #
      # In the body's own tree it has to stay: that check needs *a* type for
      # `n` or every use of it fails. Only what is emitted here is real code.
      let localy = body.stmtKind in LocalDecls
      let childPos =
        if listy or body.exprKind in CallKinds + {ExprX}: pos
        else: OpensScope
      var child = 0
      var first = true
      body.into:
        while body.hasMore:
          if localy and child == LocalTypePos and body.typeKind == UntypedT:
            dest.addDotToken(body.info)
          else:
            expandTemplateImpl c, dest, e, body,
                               atToplevel and (listy or (first and body.kind == SymbolDef)),
                               childPos
          inc child
          first = false
          skip body
        dest.addParRi(body.endInfo)
  else:
    discard "ParRi/close (classic) or stray suffix (nifcore)"

proc forgeExpansionInfo*(c: var SemContext; dest: var TokenBuf; start: int;
                         origin: SymId; declInfo: NifLineInfo;
                         callInfo: NifLineInfo) =
  ## Mark what `dest` gained from `start` onward as the result of expanding
  ## `origin` (#1987), by forging the line-info filename of the *first expanded
  ## node's head token* - and only that one. An expansion is a single value (a
  ## `(stmts …)` for a statement template, one expression otherwise), so that
  ## head covers the whole body. A head whose file is `foo.nim` becomes
  ## `__crucial\0<origin>\1<declfile>\1<declline>\0foo.nim`; the debug backend
  ## pushes the origin onto a stack when its tree walk enters such a head and
  ## pops it when the walk leaves, so every instruction inside gets the DWARF
  ## inlined frame while the tokens themselves keep their real positions.
  ## Every other consumer sees `realFile()` and is unaffected.
  ##
  ## Nesting composes through the walk: an inner template's expansion sits
  ## inside the outer one's subtree and carries its own forged head. Only when
  ## the two heads are the *same token* - a body that is nothing but a call to
  ## another template - does a chain form, by prepending onto the head's
  ## existing entries. Outermost first, which is what nesting `inlinedAt`
  ## needs.
  ##
  ## When that head sits at exactly the call's position it is substituted
  ## *argument* code, written by the caller and belonging to the caller's
  ## frame, so it keeps its info and nothing is marked. That is why `callInfo`
  ## is passed in rather than derived here. Comparing only the *file* would be
  ## wrong for a template declared in the file it is called from - the common
  ## case, and the one `tests/llvmdebug/ttemplate_locals.nim` covers.
  # The declaration site travels in the entry because it cannot be recovered
  # downstream: a template decl does not survive into Leng, and the expanded
  # code's own info points at whatever file the body came from.
  ## Off unless `--inlineframes:on`: every template expansion would otherwise
  ## pay for it, and only a debug build reads the result.
  if not c.g.config.inlineFrames: return
  if start >= dest.len: return
  let originSym = pool.symString(origin)
  let originDeclFile =
    if declInfo.file.isValid: realFile(pool.filenames[declInfo.file]) else: ""

  # Info rides as a trailing `LineInfoLit` whose width can change with the
  # `FileId`, so the head cannot be patched in place - the range is re-emitted.
  var src = createTokenBuf(dest.len - start)
  for i in start ..< dest.len: src.add dest[i]
  shrink dest, start

  var n = beginRead(src)
  let li = n.info
  var forge = li.isValid and li.file.isValid
  if forge and li.file == callInfo.file and li.line == callInfo.line and
     li.col == callInfo.col:
    forge = false
  if forge and n.kind == TagLit and cursorTagId(n) == nifpools.ErrT:
    # An `(err <orig> <instantiation-dots> <msg>)` is already-reported
    # diagnostic state, not code: its dots are the error contexts
    # `reporters` prints as `Trace: instantiation from here`. Marking it
    # duplicates the trace for a template that errors inside another
    # expansion (`tests/nimony/templates/tinvalidrecursion.nim`).
    forge = false
  if forge:
    # Prepend, not append: this head's existing chain (if any) is the inner
    # levels, expanded before us. Outermost first is what the debug backend
    # needs to nest `inlinedAt` correctly.
    var forged = CrucialPrefix
    forged.addCrucialInfo(originSym, originDeclFile, declInfo.line)
    forged.add crucialTail(pool.filenames[li.file])
    let info = NifLineInfo(file: pool.filenames.getOrIncl(forged),
                           line: li.line, col: li.col, comment: li.comment)
    case n.kind
    of TagLit:
      dest.addParLe(cursorTagId(n), info)
      n.into:
        while n.hasMore:
          dest.addSubtree n
          skip n
      dest.addParRi()
    of IntLit:    dest.addIntLit(intVal(n), info); inc n
    of UIntLit:   dest.addUIntLit(uintVal(n), info); inc n
    of FloatLit:  dest.addFloatLit(floatVal(n), info); inc n
    of CharLit:   dest.addCharLit(charLit(n), info); inc n
    of StrLit:    dest.addStrLit(strVal(n), info); inc n
    of Symbol:    dest.addSymUse(n.symId, info); inc n
    of SymbolDef: dest.addSymDef(n.symId, info); inc n
    of DotToken:  dest.addDotToken(info); inc n
    else:
      # An Ident carries no rewritable info; nothing to mark.
      dest.addSubtree n
      skip n
  # Whatever was not re-emitted above (an unforgeable head, or a second value
  # if one ever appears) is copied through unchanged.
  while n.hasMore:
    dest.addSubtree n
    skip n

type
  PluginOutcome* = enum
    NoPluginRan       ## the template carries no `.plugin` pragma
    PluginExpanded    ## the plugin produced a replacement tree
    PluginDeferred    ## the plugin answered `(deferexpansion)`: it cannot decide
                      ## while the arguments still contain type variables
    PluginFailed      ## the exchange broke down; `errMsg` says how. Reported by
                      ## the caller against the call site — an `(err …)` written
                      ## into the plugin's own output buffer is re-checked as an
                      ## expression and its message lost

const MaxPluginRounds = 32
  ## Backstop only: `(needtypes …)` already has to name a symbol it was not given,
  ## so a well-formed exchange terminates after at most one round per level of
  ## type nesting. This catches a plugin that finds new symbols to ask about
  ## forever (a cyclic decl walked without a `seen` set, say).

proc appendDecl(s: SymId; dest: var TokenBuf): bool =
  ## Appends `s`'s declaration — a type *or* a type variable — and says whether
  ## there was one. Type variables are shipped too, so that a plugin can tell
  ## "this is a `T` still to be substituted" from "this is a type" positively,
  ## rather than guessing from what is absent.
  result = false
  let res = tryLoadSym(s)
  if res.status != LacksNothing: return
  if res.decl.symKind notin {TypeY, TypevarY, StaticTypevarY}: return
  dest.addSubtree res.decl
  result = true

proc buildTypeDefsInput(decls: var TokenBuf; info: NifLineInfo): TokenBuf =
  ## Wrap the declarations gathered so far as `(stmts <decl>*)`. A template
  ## plugin always gets this second input, empty on the first round, so
  ## `loadTypeDefinitions()` is safe to call unconditionally.
  result = createTokenBuf(decls.len + 4)
  result.addParLe StmtsS, info
  if decls.len > 0:
    var d = beginRead(decls)
    while d.hasMore:
      result.addSubtree d
      skip d
    endRead d
  result.addParRi()

proc readRequestedSyms(dest: var TokenBuf; outputStart: int; syms: var seq[SymId]) =
  ## Reads the symbols out of a `(needtypes …)` output.
  var o = readonlyCursorAt(dest, outputStart)
  o.into:
    while o.hasMore:
      if o.isSymbol: syms.add o.symId
      skip o
  endRead o

proc expandPlugin(c: var SemContext; dest: var TokenBuf; temp: Routine, args: Cursor;
                  callInfo: NifLineInfo; errMsg: var string): PluginOutcome =
  result = NoPluginRan
  var p = temp.pragmas
  if not p.isTagLit:
    return
  var path = StrId(0)
  var pathInfo = p.endInfo # a degenerate/empty pragma list still needs an info
  p.into:  # (pragmas …)
    while p.hasMore:
      if p.pragmaKind == PluginP:
        p.into PluginP:
          # `.plugin: "path"` — single-string form only.
          if p.isStringLit:
            path = p.strId
            pathInfo = p.info
          while p.hasMore: skip p
      else:
        skip p
  if path == StrId(0):
    return

  # Declarations the plugin has asked for so far. Nothing is shipped up front:
  # a plugin that does not inspect types never pays for the lookup, and one that
  # does gets exactly the symbols it names rather than a transitive closure.
  var decls = createTokenBuf(0)
  var provided = initHashSet[SymId]()
  var rounds = 0

  # A zero-argument call's `args` sits at a scope's end and has no valid info
  # of its own: anchor the plugin's input at the call site instead.
  let inputInfo = if args.endInfo.isValid: args.endInfo else: callInfo
  while true:
    inc rounds
    var b = createTokenBuf(30)
    b.addParLe StmtsS, inputInfo
    # Pass the invoked template's name as the first child of the input
    # so a single shared plugin can dispatch on which template was
    # called. The plugin reads it with `pluginName` and skips to
    # the real call-site arguments with `callArgs`.
    b.addIdent(symToIdent(temp.name.symId), inputInfo)
    var a = args
    while a.hasMore:
      b.takeTree a
    b.addParRi()

    var types = buildTypeDefsInput(decls, inputInfo)
    let outputStart = dest.len
    runPlugin(c, dest, pathInfo, pool.strings[path], b, types)

    var marker = NoSub
    if dest.len > outputStart:
      var o = readonlyCursorAt(dest, outputStart)
      marker = o.substructureKind
      endRead o

    case marker
    of DeferexpansionU:
      # The marker is a signal, not a tree: drop it and let the caller keep the
      # call itself, to be re-driven once instantiation has substituted.
      dest.shrink outputStart
      return PluginDeferred
    of NeedtypesU:
      var wanted: seq[SymId] = @[]
      readRequestedSyms(dest, outputStart, wanted)
      dest.shrink outputStart
      var progress = false
      for s in wanted:
        if not provided.containsOrIncl(s):
          progress = true
          discard appendDecl(s, decls)
      if not progress:
        errMsg = "plugin '" & pool.strings[path] &
          "' asked again for declarations it was already given"
        return PluginFailed
      if rounds >= MaxPluginRounds:
        errMsg = "plugin '" & pool.strings[path] &
          "' kept asking for declarations (" & $rounds & " rounds)"
        return PluginFailed
    else:
      return PluginExpanded

proc isRoutineSym*(fnId: SymId): bool =
  ## True when `fnId` denotes a routine rather than a type. Used by `semInvoke`
  ## to tell a deferred plugin call, parked as `(at <template> <args>…)`, apart
  ## from a real generic type instantiation.
  let res = tryLoadSym(fnId)
  result = res.status == LacksNothing and res.decl.symKind in RoutineKinds

proc pluginCallToCall*(n: var Cursor; info: NifLineInfo): TokenBuf =
  ## Turn a parked `(pluginCall <template> <args>…)` back into a `(call …)` so
  ## the ordinary call path drives the plugin again -- including a second
  ## deferral, which parks it here once more. `n` is left after the node.
  let start = n
  n = sub(n)
  result = createTokenBuf(16)
  result.addParLe(CallX, info)
  while n.hasMore:
    result.addSubtree n
    skip n
  result.addParRi()
  n = start; skip n

proc pluginReturnsType*(fnId: SymId): bool =
  ## True when the routine `fnId` declares a `typedesc` result. A plugin
  ## template that stands for a type has to say so -- `std/typetraits` spells
  ## `distinctBase` as `[T](t: typedesc[T]): typedesc`. Anything else, `untyped`
  ## included, stands for a value: `untyped` is the result category a template
  ## body would have resolved on expansion, and a plugin may not quietly widen
  ## it to "maybe a typedesc".
  let res = tryLoadSym(fnId)
  result = false
  if res.status == LacksNothing and res.decl.symKind in RoutineKinds:
    var rt = asRoutine(res.decl).retType
    # a bare `typedesc` result is sem-checked into the type class
    # `(typekind (typedesc))` by `tryTypeClass`; `typedesc[T]` stays `(typedesc T)`
    if rt.typeKind == TypekindT: rt = rt.childCursor
    result = rt.typeKind == TypedescT

proc addTemplFormalsToScope(c: var SemContext; buf: TokenBuf; at: int) =
  ## Put a promoted template's own typevars and params on the parameter scope.
  ##
  ## `semTemplBody` resolves a body `Ident` through `getIdentReplaceParams`,
  ## which asks `buildSymChoice` (`InnerMost`) for a symbol and substitutes it
  ## only when that SymId is a formal of this template (`isTemplParam`, i.e.
  ## `ctx.params`). Lazy promotion runs inside the caller's live scope, so
  ## without this the innermost `T` is the caller's homonymous typevar — not one
  ## of our formals, so the ident stays an `Ident`, is re-sem'd at the expansion
  ## site against yet another `T`, and yields the bogus `got: T but wanted: T`
  ## (issue #2181). Registering our formals in the inner parameter scope makes
  ## `InnerMost` pick ours and the substitution happen.
  ##
  ## Phase 3 gets all this for free: `semGenericParams` / `semParams` `addSym`
  ## every formal as they check it. Promotion starts from an already-sem'd
  ## published decl and skips both, so it has to re-attach them here.
  var p = readonlyCursorAt(buf, at)
  if p.substructureKind in {ParamsU, TypevarsU}:
    p.into:
      while p.hasMore:
        let param = asLocal(p)
        if param.name.isSymbolDef:
          var nameStr = pool.symBasename(param.name.symId)
          if nameStr.len > 0:
            # `param.kind` is the decl's own `ParamY` / `TypevarY`, so the two
            # call sites cannot disagree with the structure they pass.
            addOverloadable(c.currentScope, pool.strings.getOrIncl(nameStr),
                            Sym(kind: param.kind, name: param.name.symId, pos: 0))
        skip p

proc tryPromoteTemplateBody*(c: var SemContext; sym: SymId): bool =
  ## On-demand upgrade of a verbatim-published template body. Phase 2's
  ## `semProcImpl` takes the template body verbatim via `takeTree` and
  ## publishes it with `phase = SemcheckSignatures`. That body is still
  ## in Ident form: `(stmts x)` rather than `(stmts x.0)`, because
  ## phase-2 `checkSignatures` skipped body sem entirely. But
  ## `expandTemplateImpl` substitutes formal parameters by SymId — a
  ## bare `Ident x` never matches the table — so any caller that hits a
  ## phase-2-published template (notably `const` initializers, which
  ## `constGuard` already evaluates in phase 2) sees an unsubstitutable
  ## body and produces `undeclared identifier: x`.
  ##
  ## Closing the gap eagerly in phase 2 is too aggressive (typed
  ## templates' bodies routinely reference symbols declared later in
  ## the file — e.g. lib/std/system.nim's `incl` template). Instead,
  ## upgrade lazily here: when `semTemplateCall` is about to expand a
  ## template whose published phase still says Signatures, run the
  ## existing lazy `semTemplBody` pass — it resolves param idents to
  ## Symbols while leaving everything else as Idents to be re-sem'd at
  ## expansion site. The phase 3 typed-body publish later overwrites
  ## this entry, so non-`const` consumers continue to get the fully
  ## typed body.
  ##
  ## Regression: `tests/nimony/templates/tconst_template.nim`.
  ## See also `fixed_const_template_param_subst.md`.
  if not prog.mem.inSignatureCheck(sym):
    return false

  # Walk the published decl and copy everything except the body into a
  # fresh buffer; then run `semTemplBody` over the body and append the
  # closing paren.
  var oldHead = readonlyCursorAt(prog.mem[sym].buffer, 0)
  if oldHead.symKind != TemplateY: return false

  var newBuf = createTokenBuf(prog.mem[sym].buffer.len + 16)
  newBuf.addParLe(oldHead.cursorTagId, oldHead.info)          # `(template`
  oldHead.into:
    newBuf.takeTree oldHead     # name (SymbolDef)
    newBuf.takeTree oldHead     # exported marker
    newBuf.takeTree oldHead     # pattern
    let typevarsAt = newBuf.len
    newBuf.takeTree oldHead     # typevars
    let paramsAt = newBuf.len
    newBuf.takeTree oldHead     # params
    newBuf.takeTree oldHead     # return type
    newBuf.takeTree oldHead     # pragmas
    newBuf.takeTree oldHead     # effects
    # oldHead is now positioned at the body.

    let oldRoutine = c.routine
    c.routine = createSemRoutine(TemplateY, c.routine)
    # Mirror `semProcImpl`'s template setup so the lazy body sem matches
    # what phase 3 would do.
    inc c.routine.inLoop
    inc c.routine.inGeneric
    inc c.inGenericDefinition
    c.openScope()  # parameter scope
    c.openScope()  # body scope

    var ctx = createUntypedContext(addr c, UntypedTemplate, dirty = false)
    addParams(ctx, newBuf, typevarsAt)
    addParams(ctx, newBuf, paramsAt)

    # `addParams` populates `ctx.params`, but that is only half of it — see
    # `addTemplFormalsToScope`.
    addTemplFormalsToScope(c, newBuf, typevarsAt)
    addTemplFormalsToScope(c, newBuf, paramsAt)

    semTemplBody ctx, newBuf, oldHead
    # `oldHead` is now past the body, at the template's (possibly elided) close.

    c.closeScope()  # body scope
    c.closeScope()  # parameter scope
    dec c.inGenericDefinition
    c.routine = oldRoutine

    # Closing `)` for the template
    newBuf.addParRi(oldHead.endInfo)

  prog.mem[sym].buffer = newBuf
  prog.mem[sym].phase = SemcheckBodies
  result = true

proc tryTypeObjectEarly(c: var SemContext; sym: SymId; target: SemPhase): bool =
  ## An object type of this module is checked when a phase reaches its
  ## declaration. A use before that point needs it now: run that phase's visit
  ## of the declaration early, at the module's top scope; the in-order visit
  ## later produces the same tree. Bodies: a construction (in a `const`, a
  ## parameter default, an earlier proc body, a generic instance) needs the
  ## typed field defaults (`semFieldDefaults`). Signatures: `object of Base`
  ## before `Base` in a type section needs `Base`'s checked declaration, and
  ## so does `concept of Parent` before `Parent`.
  result = false
  let before = if target == SemcheckBodies: SemcheckSignatures else: SemcheckTopLevelSyms
  let earlyKinds = if target == SemcheckBodies: {ObjectT} else: {ObjectT, ConceptT}
  if prog.mem.hasKey(sym) and prog.mem[sym].phase == before and
      pool.symModule(sym) == c.thisModuleSuffix and
      readonlyCursorAt(prog.mem[sym].buffer, 0).stmtKind == TypeS and
      asTypeDecl(readonlyCursorAt(prog.mem[sym].buffer, 0)).body.typeKind in earlyKinds:
    # copied: publishing the typed declaration replaces this buffer
    var decl = createTokenBuf(prog.mem[sym].buffer.len)
    decl.add prog.mem[sym].buffer
    let oldScope = c.currentScope
    var routine = createSemRoutine(NoSym, nil)
    var inGenericDefinition = 0
    var typesInProgress: seq[SymId] = @[]
    var phase = target
    while c.currentScope.up != nil:
      c.currentScope = c.currentScope.up
    swap c.routine, routine
    swap c.inGenericDefinition, inGenericDefinition
    swap c.typesInProgress, typesInProgress
    swap c.phase, phase
    try:
      var typed = createTokenBuf(decl.len)
      var n = beginRead(decl)
      c.semStmtCB(c, typed, n, false)
      # The in-order visit copies the published declaration, not `typed`:
      # the `anum` of a sum type that precedes it is emitted at module end.
      var extra = beginRead(typed)
      while extra.hasMore:
        if extra.stmtKind == TypeS and asTypeDecl(extra).body.typeKind == AnumT:
          c.pendingSumtypes.takeTree extra
        else:
          skip extra
      result = true
    finally:
      swap c.phase, phase
      swap c.typesInProgress, typesInProgress
      swap c.inGenericDefinition, inGenericDefinition
      swap c.routine, routine
      c.currentScope = oldScope

proc loadSymWithPhase*(c: var SemContext; symId: SymId; targetPhase: SemPhase): LoadResult =
  ## Drive `symId` toward `targetPhase` on demand, then load it. This is the
  ## single entry point for cross-phase symbol resolution: today the
  ## registered drivers are template-body promotion (Signatures -> Bodies, see
  ## `tryPromoteTemplateBody`) and the early check of an object or concept
  ## type (to Signatures or Bodies, `tryTypeObjectEarly`); as more of the
  ## phased passes become on-demand, additional drivers hang off here rather
  ## than being invoked ad hoc at each consumption site (toward
  ## nim-lang/nimony#2064's phase de-rigidification).
  if targetPhase >= SemcheckBodies:
    discard tryPromoteTemplateBody(c, symId)
  if targetPhase >= SemcheckSignatures:
    discard tryTypeObjectEarly(c, symId, min(targetPhase, SemcheckBodies))
  if ensurePhase(symId, targetPhase) == PhaseCycle:
    return LoadResult(status: LacksOffset)  # cycle detected
  result = tryLoadSym(symId)

proc expandTemplate*(c: var SemContext; dest: var TokenBuf;
                     templateDecl, args, firstVarargMatch: Cursor; varargsCount: int;
                     inferred: ptr Table[SymId, Cursor];
                     info: NifLineInfo; errMsg: var string): PluginOutcome =
  var templ = asRoutine(templateDecl, SkipInclBody)

  result = expandPlugin(c, dest, templ, args, info, errMsg)
  if result != NoPluginRan:
    return

  var e = ExpansionContext(
    newVars: initTable[SymId, SymId](),
    formalParams: initTable[SymId, Cursor](),
    firstVarargMatch: firstVarargMatch,
    varargsCount: varargsCount,
    inferred: inferred)

  var a = args
  var f = templ.params
  if not f.isDotToken:
    assert f.isParamsTag
    f.into ParamsU:
      while f.hasMore and a.hasMore:
        var param = f
        inc param
        assert param.isSymbolDef
        e.formalParams[param.symId] = a
        let paramType = asLocal(f).typ.typeKind
        if paramType != UntypedT: e.checkedParams.incl param.symId
        if paramType == VarargsT:
          for _ in 0 ..< varargsCount: skip a # the slot's arguments
        else:
          skip a
        skip f
      while f.hasMore: skip f  # mop-up if a ran out first

  if templ.body.isDotToken:
    c.buildErr dest, info, "cannot expand template from prototype; possibly a recursive template call"
  else:
    expandTemplateImpl c, dest, e, templ.body,
                       atToplevel = c.currentScope.kind == ToplevelScope

  for _, newVar in e.newVars:
    c.freshSyms.incl newVar
  for s in e.freshSyms:
    c.freshSyms.incl s
