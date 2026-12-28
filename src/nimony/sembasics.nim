#       Nimony
# (c) Copyright 2024 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

## Lots of basic helpers for semantic checking.

import std / [tables, sets, hashes, syncio, formatfloat, assertions]
include ".." / lib / nifprelude
include ".." / lib / compat2
import nimony_model, symtabs, builtintypes, decls, asthelpers,
  programs, sigmatch, magics, reporters, nifconfig,
  intervals, xints, features,
  semdata, semos, expreval
import ".." / lib / [symparser, nifindexes]

import ".." / gear2 / modnames

# -------------- symbol lookups -------------------------------------

type
  ChoiceOption* = enum
    FindAll, FindOverloads, InnerMost

template buildTree*(dest: var TokenBuf; kind: StmtKind|ExprKind|TypeKind|SymKind|NimonyOther;
                    info: NifLineInfo; body: untyped) =
  addParLe(dest, kind, info)
  body
  dest.addParRi()

func markLookedUp*(c: var SemContext; s: SymId) {.inline.} =
  c.lookedUpLocals.incl s

proc considerImportedSymbols(c: var SemContext; dest: var TokenBuf; name: StrId; info: NifLineInfo;
                             marker: var HashSet[SymId]; option = FindAll): int =
  result = 0
  let ignoreStyle = IgnoreStyleFeature in c.features
  for realName in stylesOfImport(c.importTab, name, ignoreStyle):
    for moduleId in c.importTab.getOrDefault(realName):
      let iface = addr c.importedModules.getOrQuit(moduleId).iface
      for foreignName in stylesOfIface(iface[], realName, ignoreStyle):
        let candidates = addr iface[].getOrQuit(foreignName)
        for defId in candidates[]:
          # when resolving a caller `fn`, keep re-exported modules out of the
          # sym choice so `foo[...]` binds the proc, not a same-named module
          # (nim-lang/nimony#2130):
          var callable = true
          if option == FindOverloads:
            let res = tryLoadSym(defId)
            if res.status == LacksNothing:
              callable = isValidFnHead(res.decl.symKind)
          if callable and not marker.containsOrIncl(defId):
            inc result
            dest.addSymUse(defId, info)

proc addSymUse*(dest: var TokenBuf; s: Sym; info: NifLineInfo) =
  dest.addSymUse(s.name, info)

proc buildSymChoiceForDot(c: var SemContext; dest: var TokenBuf; identifier: StrId; info: NifLineInfo) =
  # not used yet
  var count = 0
  let oldLen = dest.len
  let ignoreStyle = IgnoreStyleFeature in c.features
  dest.buildTree OchoiceX, info:
    var it = c.currentScope
    while it != nil:
      for k in stylesOfScope(it, identifier, ignoreStyle):
        for sym in it.tab.getOrDefault(k):
          if sym.kind in {ProcY, FuncY, ConverterY, MethodY, TemplateY, MacroY, IteratorY, TypeY}:
            dest.addSymUse sym, info
            inc count
      it = it.up
    var marker = initHashSet[SymId]()
    inc count, considerImportedSymbols(c, dest, identifier, info, marker)

  # if the sym choice is empty, create an ident node:
  if count == 0:
    dest.shrink oldLen
    dest.addIdent(identifier, info)

func isNonOverloadable*(t: SymKind): bool {.inline.} =
  t in {LetY, VarY, ParamY, StaticParamY, TypevarY, StaticTypevarY, ConstY, TypeY, ResultY, FldY, GfldY, CursorY, PatternvarY, BlockY, GletY, TletY, GvarY, TvarY}

proc buildSymChoiceForSelfModule*(c: var SemContext; dest: var TokenBuf;
                                  identifier: StrId; info: NifLineInfo): int =
  result = 0
  let oldLen = dest.len
  let ignoreStyle = IgnoreStyleFeature in c.features
  dest.buildTree OchoiceX, info:
    # add symbols from top scope:
    var it = c.currentScope
    while it.up != nil: it = it.up
    for k in stylesOfScope(it, identifier, ignoreStyle):
      for sym in it.tab.getOrDefault(k):
        dest.addSymUse sym, info
        inc result
  # if the sym choice is empty, create an ident node:
  if result == 0:
    dest.shrink oldLen
    dest.addIdent(identifier, info)

iterator topLevelSyms*(c: var SemContext; identifier: StrId): SymId {.sideEffect.} =
  let ignoreStyle = IgnoreStyleFeature in c.features
  var it = c.currentScope
  while it.up != nil: it = it.up
  for k in stylesOfScope(it, identifier, ignoreStyle):
    for sym in it.tab.getOrDefault(k):
      yield sym.name

proc rawBuildSymChoiceForForeignModule(c: var SemContext; dest: var TokenBuf; module: SymId;
                                       identifier: StrId; info: NifLineInfo;
                                       marker: var HashSet[SymId]): int =
  result = 0
  if marker.containsOrIncl(module): return # cyclic modules can export each other
  let m = addr c.importedModules.getOrQuit(module)
  let ignoreStyle = IgnoreStyleFeature in c.features
  for k in stylesOfIface(m[].iface, identifier, ignoreStyle):
    let candidates = m[].iface.getOrDefault(k)
    for defId in candidates:
      if not marker.containsOrIncl(defId):
        dest.addSymUse(defId, info)
      inc result
  for forward, filter in m[].exports:
    if filterAllows(filter, identifier):
      inc result, rawBuildSymChoiceForForeignModule(c, dest, forward, identifier, info, marker)

proc buildSymChoiceForForeignModule*(c: var SemContext; dest: var TokenBuf; module: SymId;
                                     identifier: StrId; info: NifLineInfo): int =
  let oldLen = dest.len
  dest.buildTree OchoiceX, info:
    var marker = initHashSet[SymId]()
    result = rawBuildSymChoiceForForeignModule(c, dest, module, identifier, info, marker)
  # if the sym choice is empty, create an ident node:
  if result == 0:
    dest.shrink oldLen
    dest.addIdent(identifier, info)

proc rawBuildSymChoice(c: var SemContext; dest: var TokenBuf; identifier: StrId; info: NifLineInfo;
                       option: ChoiceOption; nearestIsUnique: var bool): int =
  ## Gathers every candidate for `identifier` into `dest`, innermost level
  ## first. A module's own toplevel scope and everything imported into it are
  ## the same, outermost level: `import` is not a shadowing boundary, it is the
  ## `Scope` / `ImportScope` distance that overload resolution already ranks by
  ## (see "Identifier lookup" and "Module-of-origin" in doc/language.md).
  ##
  ## `nearestIsUnique` reports whether the nearest level that contributed
  ## anything contributed exactly one candidate; that is what lets a consumer
  ## fall back to scope distance once type information has had its say.
  ##
  ## A symbol is a candidate once, however many ways it is visible: a module
  ## imported directly and re-exported by another is one module, not an
  ## ambiguity between two.
  result = 0
  var nearest = -1
  var marker = initHashSet[SymId]()
  let ignoreStyle = IgnoreStyleFeature in c.features
  var it = c.currentScope
  while it != nil:
    var nonOverloadable = 0
    let before = result
    for k in stylesOfScope(it, identifier, ignoreStyle):
      for sym in it.tab.getOrDefault(k):
        # An object field is only reachable through `obj.field`; it is added
        # to its object's scope purely so a duplicate field name is caught by
        # `addNonOverloadable`, and (unlike every other local) it is never
        # `publish`ed (see `semLocal`). Do not hand it out as a bare-identifier
        # candidate: a field can otherwise shadow an outer type of the same
        # name while its own sibling fields are still being sem-checked
        # (`type Holder = object; seq: int; items: seq[Item]`), and the field
        # symbol's position is meaningless outside its `(fld ...)` — resolving
        # it as a value crashes `declToCursor`'s local-type skip instead of
        # just being the "undeclared identifier" a bare field name is in Nim.
        #
        # when resolving a caller `fn`, keep the module symbol out of the sym
        # choice so `foo[...]` binds a same-named proc (nim-lang/nimony#2130):
        if sym.kind notin {FldY, GfldY} and
            (option != FindOverloads or isValidFnHead(sym.kind)) and
            not marker.containsOrIncl(sym.name):
          dest.addSymUse sym, info
          markLookedUp c, sym.name
          inc result
          if sym.kind.isNonOverloadable:
            inc nonOverloadable
    if nearest < 0 and result > before: nearest = result - before
    # A lone non-overloadable declaration (let, var, const, type, param, …)
    # shadows: nothing further out is visible. Overloadable ones — routines
    # and enum fields — never shadow; they accumulate, and context plus scope
    # distance sort them out later. `FindAll` wants everything regardless.
    if result == 1 and nonOverloadable == 1 and option != FindAll:
      nearestIsUnique = true
      return
    it = it.up
  let beforeImports = result
  inc result, considerImportedSymbols(c, dest, identifier, info, marker, option)
  if nearest < 0 and result > beforeImports: nearest = result - beforeImports
  nearestIsUnique = nearest == 1

proc buildSymChoice*(c: var SemContext; dest: var TokenBuf; identifier: StrId; info: NifLineInfo;
                    option: ChoiceOption; nearestIsUnique: var bool): int =
  let oldLen = dest.len
  dest.buildTree OchoiceX, info:
    result = rawBuildSymChoice(c, dest, identifier, info, option, nearestIsUnique)
  # if the sym choice is empty, create an ident node:
  if result == 0:
    dest.shrink oldLen
    dest.addIdent(identifier, info)

proc buildSymChoice*(c: var SemContext; dest: var TokenBuf; identifier: StrId; info: NifLineInfo;
                    option: ChoiceOption): int =
  var nearestIsUnique = false
  result = buildSymChoice(c, dest, identifier, info, option, nearestIsUnique)

proc addSymChoiceSyms*(c: var SemContext; dest: var TokenBuf; identifier: StrId; marker: var HashSet[SymId]; info: NifLineInfo) =
  # like rawBuildSymChoice but adds to an existing symchoice, ignoring duplicates
  let ignoreStyle = IgnoreStyleFeature in c.features
  var it = c.currentScope
  while it != nil:
    for k in stylesOfScope(it, identifier, ignoreStyle):
      for sym in it.tab.getOrDefault(k):
        if not marker.containsOrIncl(sym.name):
          dest.addSymUse sym, info
          markLookedUp c, sym.name
    it = it.up
  # mirror considerImportedSymbols:
  for realName in stylesOfImport(c.importTab, identifier, ignoreStyle):
    for moduleId in c.importTab.getOrDefault(realName):
      let iface = addr c.importedModules.getOrQuit(moduleId).iface
      for foreignName in stylesOfIface(iface[], realName, ignoreStyle):
        let candidates = addr iface[].getOrQuit(foreignName)
        for defId in candidates[]:
          if not marker.containsOrIncl(defId):
            dest.addSymUse(defId, info)

proc isDeclared*(c: var SemContext; name: StrId): bool =
  let ignoreStyle = IgnoreStyleFeature in c.features
  var scope = c.currentScope
  while scope != nil:
    for k in stylesOfScope(scope, name, ignoreStyle):
      if k in scope.tab: return true
    scope = scope.up
  for k in stylesOfImport(c.importTab, name, ignoreStyle):
    if k in c.importTab: return true
  result = false

func openScope*(c: var SemContext) =
  c.currentScope = Scope(tab: initTable[StrId, seq[Sym]](), up: c.currentScope, kind: NormalScope)

func closeScope*(c: var SemContext) =
  c.currentScope = c.currentScope.up

template withNewScope*(c: var SemContext; body: untyped) =
  openScope(c)
  try:
    body
  finally:
    closeScope(c)

# -------------------------- error handling -------------------------

func pushErrorContext*(c: var SemContext; info: NifLineInfo) = c.instantiatedFrom.add info
func popErrorContext(c: var SemContext) = discard c.instantiatedFrom.pop

template withErrorContext*(c: var SemContext; info: NifLineInfo; body: untyped) =
  pushErrorContext(c, info)
  try:
    body
  finally:
    popErrorContext(c)

proc buildErr*(c: var SemContext; dest: var TokenBuf; info: NifLineInfo; msg: string; orig: Cursor) =
  ## Call this proc when you find compile errors.
  ## Adds `ErrT` node on `dest` and `msg` is printed with `info` later.
  ## `orig` points to the node causing the compile error.
  ## If there is any `Err` node in `orig`,  `orig` and `msg` in the child node is used.
  ##
  ## There are nodes that have a specific number of children.
  ## You should avoid making a node with wrong number of children with this proc.
  ##
  ## Errors in `ErrT` are printed in `reportErrors` proc in `nimony/reporters.nim`.
  when defined(debugBuildErr):
    if not c.debugAllowErrors:
      writeStackTrace()
      for instFrom in items(c.instantiatedFrom):
        echo "instantiated from: ", infoToStr(instFrom)

      echo infoToStr(info) & " Error: " & msg
      if not orig.isDotToken:
        echo "Source: ", toString(orig, false)
      quit 1
  var n = orig
  var hasErr = false
  if n.isTagLit:
    if n.cursorTagId == nifpools.ErrT:
      hasErr = true
    else:
      n.linearScan:
        if n.cursorTagId == nifpools.ErrT:
          hasErr = true
          break
  let info = if hasErr: n.info else: info
  dest.buildTree ErrT, info:
    if hasErr:
      inc n
      dest.takeTree n
    else:
      dest.addSubtree orig
    for instFrom in items(c.instantiatedFrom):
      dest.addDotToken(instFrom)
    if hasErr:
      while n.isDotToken: inc n
      dest.takeTree n
    else:
      dest.addStrLit(msg, info)

proc buildErr*(c: var SemContext; dest: var TokenBuf; info: NifLineInfo; msg: string) =
  var orig = createTokenBuf(1)
  orig.addDotToken()
  c.buildErr dest, info, msg, cursorAt(orig, 0)

proc buildErrAt*(c: var SemContext; dest: var TokenBuf; pos: int; msg: string) =
  ## Builds ErrT node on the existing node at `pos` and it becomes the origin of the error.
  ## If the node at `pos` is a tag node, it must be closed.
  ## e.g:
  ## input:
  ## content of `dest`: (tagX (tagY a) (tagZ b))
  ## `pos`:                   ^
  ## output:
  ## content of `dest`: (tagX (err (tagY a) ...) (tagZ b))
  assert dest.len > pos
  var tmpBuf = createTokenBuf()
  block:
    let n = readonlyCursorAt(dest, pos)
    buildErr c, tmpBuf, n.info, msg, n
  let errAt = beginRead(tmpBuf)
  replace dest, errAt, pos

proc combineErr*(c: var SemContext; dest: var TokenBuf; pos: int; info: NifLineInfo; msg: string; orig: Cursor) =
  ## Builds an ErrT node and combines it with the node at `pos` so that what
  ## spans from `pos` on is still a single node.
  ##
  ## That is the entire contract, and it is not cosmetic. A caller that had
  ## emitted one child of the node it is building must still have emitted one
  ## child afterwards, or the enclosing node silently grows an arity nobody
  ## reading it expects — an `(elif cond body)` becomes `(elif cond err body)`,
  ## and the next pass to walk it takes `err` for the body and `body` for
  ## nothing at all.
  ##
  ## Assumes the node at `pos` is the last node in `dest`.
  if dest.len <= pos:
    # Nothing was emitted at all, so the error node *is* the node.
    buildErr c, dest, info, msg, orig
  elif dest[pos].stmtKind == StmtsS:
    # A statement list can hold the error as one more child of itself.
    dest.reopenLastTree pos
    buildErr c, dest, info, msg, orig
    dest.addParRi
  else:
    # Anything else gets wrapped, so one node stays one node. The node at
    # `pos` becomes the error's origin, which is also the better diagnostic:
    # it is the expression that was actually wrong, where `orig` is a dot at
    # every call site there is.
    buildErrAt c, dest, pos, msg

proc bodyAsList*(n: Cursor; list: var TokenBuf): Cursor =
  ## A statement body is a statement list. Inside parentheses the parser
  ## returns a one-line body bare (`(while c: inc t)`), and a macro or plugin
  ## can too: such a body is read as the `(stmts X)` the indented form gives.
  if n.stmtKind in {StmtsS, ScopeS}:
    result = n
  else:
    list.addParLe(StmtsS, n.info)
    list.addSubtree n
    list.addParRi()
    result = beginRead(list)

proc combineErr*(c: var SemContext; dest: var TokenBuf; pos: int; info: NifLineInfo; msg: string) =
  var orig = createTokenBuf(1)
  orig.addDotToken()
  c.combineErr dest, pos, info, msg, cursorAt(orig, 0)

proc buildLocalErr*(dest: var TokenBuf; info: NifLineInfo; msg: string; orig: Cursor) =
  when defined(debug):
    if true: # not c.debugAllowErrors: - c not given
      writeStackTrace()
      echo infoToStr(info) & " Error: " & msg
      quit msg
  dest.buildTree ErrT, info:
    dest.addSubtree orig
    dest.addStrLit(msg, info)

proc buildLocalErr*(dest: var TokenBuf; info: NifLineInfo; msg: string) =
  var orig = createTokenBuf(1)
  orig.addDotToken()
  dest.buildLocalErr info, msg, cursorAt(orig, 0)

# -------------------------- type handling ---------------------------

proc ptrTypeOf*(c: var SemContext; dest: var TokenBuf; typ: TypeCursor): TypeCursor =
  let typeBegin = dest.len
  dest.addParLe PtrT, typ.info
  dest.addSubtree typ.skipModifier
  # Mirror `semLocalTypeImpl`'s PtrT/RefT path: under `{.feature: "lenientnils".}`
  # an implicit `ptr T` is unchecked, otherwise it defaults to notnil.
  if LenientNilsFeature in c.features:
    dest.addParPair UncheckedU, typ.info
  else:
    dest.addParPair NotnilU, typ.info
  dest.addParRi()
  result = typeToCursor(c, dest, typeBegin)
  dest.shrink typeBegin

proc declToCursor*(c: var SemContext; dest: var TokenBuf; s: Sym): LoadResult =
  if knowsSym(s.name) or s.pos == ImportedPos:
    result = tryLoadSym(s.name)
  elif s.pos > 0 and s.pos <= dest.len:
    # `pos` is an offset into the buffer the declaration was emitted into; a
    # scratch `dest` (a type expression, say) that is shorter cannot hold it,
    # e.g. a routine named inside its own still unfinished signature
    var buf = createTokenBuf(10)
    # XXX optimize this for non-generic procs. No need to
    # copy their bodies here.
    let decl = cursorAt(dest, s.pos - 1)
    buf.addSubtree decl
    result = LoadResult(status: LacksNothing, decl: cursorAt(buf, 0))
    programs.publish s.name, buf, c.phase
  else:
    result = LoadResult(status: LacksPosition)

# --------------------- symbol name creation -------------------------

proc makeGlobalSym*(c: var SemContext; result: var string) =
  var counter = addr c.globals.mgetOrPut(result, -1)
  counter[] += 1
  result.add '.'
  result.addInt counter[]
  result.add '.'
  result.add c.thisModuleSuffix

proc makeFieldSym*(c: var SemContext; result: var string) =
  # Fields are scoped to their owning object type, so they are not numbered with
  # a global running counter (which made the same field diverge — `a.0` vs `a.2`
  # — depending on semcheck order). Within a type a field is `.0`; the number is
  # only bumped when an ancestor type already declares the same field name.
  # `c.fieldCounts` holds the seed counts for the object currently being
  # declared (set up and torn down by `semObjectType`).
  var counter = addr c.fieldCounts.mgetOrPut(result, 0)
  let n = counter[]
  counter[] += 1
  result.add '.'
  result.addInt n

proc makeLocalSym*(c: var SemContext; result: var string) =
  var counter = addr c.locals.mgetOrPut(result, -1)
  counter[] += 1
  result.add '.'
  result.addInt counter[]

proc newSymId*(c: var SemContext; s: SymId; forceGlobal = false): SymId =
  ## A fresh name for a copy of `s`, keeping its layout — `forceGlobal` promotes
  ## a local-layout one because the copy lands at module scope where the original
  ## did not (a template body declares in the template's scope; expanding it at
  ## toplevel puts the declaration in the module). See `expandTemplateImpl`.
  let isGlobal = not pool.symIsLocal(s)
  var name = pool.symBasename(s)
  if isGlobal or forceGlobal:
    c.makeGlobalSym(name)
  else:
    c.makeLocalSym(name)
  result = pool.symId(name)

func classifyType*(c: var SemContext; n: Cursor): TypeKind =
  result = typeKind(n)

proc hasErrorSince*(dest: TokenBuf; start: int): bool =
  ## True when `dest[start..]` already contains an `(err ...)` node. Used to
  ## avoid stacking a redundant follow-up error on top of one semExpr already
  ## produced (e.g. `auto`-typed expression from an undeclared identifier).
  let errTag = globalTags.registerTag("err")
  var i = start
  result = false
  while i < dest.len:
    if dest[i].kind == TagLit and dest[i].tagId == errTag:
      result = true
      break
    inc i

const RoutineLikeSyms* = {TypevarY, StaticTypevarY, ProcY, FuncY, ConverterY,
                          MethodY, TemplateY, MacroY, IteratorY, TypeY, EfldY,
                          ConstY}
  ## The kinds that get global symbol layout wherever they are written, because
  ## the backends lift every one of them out to module scope regardless of the
  ## scope it was declared in (a const: `finalir.toFinalIr`). `identToSym` and `makeTemplateSym` must agree on
  ## this set or the same declaration is named two different ways depending on
  ## whether a template introduced it.

proc makeTemplateSym*(c: var SemContext; result: var string; kind: SymKind) =
  ## Make a fresh symbol for a name introduced by a template body. Templates
  ## need a separate mechanism from `makeLocalSym` so that cross-module
  ## interference can be addressed without promoting the sym to global
  ## layout — i.e. without mangling in `c.thisModuleSuffix`.
  ##
  ## Except for the kinds that are module-level declarations no matter where
  ## they are written. A gensym'd `proc` inside an untyped template used to come
  ## out as `helper.1`, a local-layout name, on a declaration the backends emit
  ## at module scope: `nifcoreparse.toModuleString` indexes a decl only when its
  ## name says global, so nothing named it in the module's `(.index …)`, and the
  ## module was fine to compile and impossible to import — nifasm resolves a
  ## foreign module's decls through that index and reported "Unknown symbol:
  ## helper.1" in the importer. A local name on a module-level decl is also two
  ## modules' `helper.1` in one link, which is the same bug waiting for a name
  ## collision.
  if kind in RoutineLikeSyms:
    c.makeGlobalSym(result)
  else:
    var counter = addr c.locals.mgetOrPut(result, -1)
    counter[] += 1
    result.add '.'
    result.addInt counter[]

type
  SymStatus* = enum
    ErrNoIdent, ErrRedef, OkNew, OkExisting, OkExistingFresh

  DelayedSym* = object
    status*: SymStatus
    lit*: StrId
    s*: Sym
    info*: NifLineInfo

proc identToSym*(c: var SemContext; str: sink string; kind: SymKind): SymId =
  var name = str
  # Replace dots with spaces to avoid conflicts with NIF symbol format
  when false:
    # XXX activate this later!
    for i in 0..<name.len:
      if name[i] == '.': name[i] = ' '
  if kind in {FldY, GfldY}:
    c.makeFieldSym(name)
  elif c.currentScope.kind == ToplevelScope or
      kind in RoutineLikeSyms:
    c.makeGlobalSym(name)
  else:
    c.makeLocalSym(name)
  result = pool.symId(name)

proc identToSym*(c: var SemContext; lit: StrId; kind: SymKind): SymId =
  result = identToSym(c, pool.strings[lit], kind)

proc symToIdent*(s: SymId): StrId =
  when false:
    # XXX activate this later!
    var name = pool.symBasename(s)
    for i in 0..<name.len:
      if name[i] == ' ': name[i] = '.'
  result = pool.symNameId(s)

proc declareSym*(c: var SemContext; dest: var TokenBuf; it: var Item; kind: SymKind): SymStatus =
  let info = it.n.info
  if it.n.isSymbolDef:
    if not c.freshSyms.missingOrExcl(it.n.symId):
      result = OkExistingFresh
    else:
      result = OkExisting
    inc it.n
  else:
    let lit = takeIdent(it.n)
    if lit == StrId(0):
      c.buildErr dest, info, "identifier expected"
      result = ErrNoIdent
    else:
      let s = Sym(kind: kind, name: identToSym(c, lit, kind),
                  pos: dest.len)
      if addNonOverloadable(c.currentScope, lit, s) == Conflict:
        c.buildErr dest, info, "attempt to redeclare: " & pool.strings[lit]
        result = ErrRedef
      else:
        dest.addSymDef(s.name, info)
        result = OkNew

proc declareOverloadableSym*(c: var SemContext; dest: var TokenBuf; it: var Item; kind: SymKind): (SymId, SymStatus) =
  let info = it.n.info
  if it.n.isSymbolDef:
    var status = OkExisting
    if not c.freshSyms.missingOrExcl(it.n.symId):
      status = OkExistingFresh
    result = (it.n.symId, status)
    dest.takeTree it.n
  else:
    let lit = takeIdent(it.n)
    if lit == StrId(0):
      c.buildErr dest, info, "identifier expected"
      result = (SymId(0), ErrNoIdent)
    else:
      result = (identToSym(c, lit, kind), OkNew)
      let s = Sym(kind: kind, name: result[0],
                  pos: dest.len)
      addOverloadable(c.currentScope, lit, s)
      dest.addSymDef(s.name, info)

func success*(s: SymStatus): bool {.inline.} = s in {OkNew, OkExisting, OkExistingFresh}
func success*(s: DelayedSym): bool {.inline.} = success s.status

proc markSymInProgress*(c: var SemContext; s: SymId)  # forward decl

proc handleSymDef*(c: var SemContext; dest: var TokenBuf; n: var Cursor; kind: SymKind): DelayedSym =
  let info = n.info
  if n.isIdent:
    let lit = n.strId
    if kind in {LetY, VarY, GletY, GvarY, TletY, TvarY} and
        c.currentScope.kind == ToplevelScope and
        c.onDemandResolved.hasKey(lit):
      # #1974: this toplevel let/var was already resolved on demand in the
      # signature phase (for a `when` condition). Reuse that symbol so the
      # body phase neither redeclares it nor shifts its global-counter name.
      # `getOrDefault` (not `[]`) because nimony rejects the raising `Table.[]`
      # in effect-checked code; presence is already guaranteed by `hasKey` above.
      let def = c.onDemandResolved.getOrDefault(lit, SymId(0))
      c.onDemandResolved.del lit # only one declaration may take it
      let s = Sym(kind: kind, name: def, pos: dest.len)
      result = DelayedSym(status: OkExistingFresh, lit: lit, s: s, info: info)
      dest.addSymDef(def, info)
      inc n
    else:
      let def = identToSym(c, lit, kind)
      let s = Sym(kind: kind, name: def,
                  pos: dest.len)
      result = DelayedSym(status: OkNew, lit: lit, s: s, info: info)
      dest.addSymDef(def, info)
      inc n
  elif n.isSymbolDef:
    discard "ok, and no need to re-add it to the symbol table ... or is there?"
    let status =
      if c.phase == SemcheckBodies and kind in {ParamY, StaticParamY, TypevarY, StaticTypevarY}: OkNew
      elif not c.freshSyms.missingOrExcl(n.symId): OkExistingFresh
      else: OkExisting

    let s = Sym(kind: kind, name: n.symId, pos: dest.len)
    result = DelayedSym(status: status, lit: symToIdent(s.name), s: s, info: info)
    dest.takeTree n
    # Mark toplevel declarations as InProgress for cycle detection
    if kind in {TypeY, ProcY, FuncY, IteratorY, ConverterY, MethodY, TemplateY, MacroY}:
      markSymInProgress(c, s.name)
  elif n.isDotToken:
    var name = "`anon"
    c.makeLocalSym(name)
    let symId = pool.symId(name)
    let s = Sym(kind: kind, name: symId, pos: dest.len)
    result = DelayedSym(status: OkExisting, s: s, info: info)
    dest.addSymDef(symId, info)
    inc n
  else:
    let lit = takeIdent(n)
    if lit == StrId(0):
      c.buildErr dest, info, "identifier expected"
      result = DelayedSym(status: ErrNoIdent, info: info)
    else:
      let def = identToSym(c, lit, kind)
      let s = Sym(kind: kind, name: def,
                  pos: dest.len)
      result = DelayedSym(status: OkNew, lit: lit, s: s, info: info)
      dest.addSymDef(def, info)

proc addSymForwardError*(c: var SemContext; s: DelayedSym): bool =
  if s.status == OkNew:
    if c.currentScope.kind == ToplevelScope:
      # A toplevel declaration named like this module shadows the implicit
      # self-module symbol, as in Nim (and as an import of that name does).
      c.currentScope.removeOverloadable(s.lit, c.selfModuleSym)
    result = addNonOverloadable(c.currentScope, s.lit, s.s) == Conflict
  else:
    result = false

proc addSym*(c: var SemContext; dest: var TokenBuf; s: DelayedSym) =
  if addSymForwardError(c, s):
    c.buildErr dest, s.info, "attempt to redeclare: " & pool.strings[s.lit]

proc markSymInProgress*(c: var SemContext; s: SymId) =
  ## Mark a symbol as being processed (for cycle detection in phase 2/3)
  if s != SymId(0) and prog.mem.hasKey(s):
    if c.phase == SemcheckSignatures:
      prog.mem[s].phase = SemcheckSignaturesInProgress
    elif c.phase == SemcheckBodies:
      prog.mem[s].phase = SemcheckBodiesInProgress

proc publish*(c: var SemContext; dest: var TokenBuf; s: SymId; start: int) =
  assert s != SymId(0)
  var buf = createTokenBuf(dest.len - start + 1)
  for i in start..<dest.len:
    buf.add dest[i]
  programs.publish s, buf, c.phase

# -------------------------------------------------------------------------------------------------

proc addToPragmas*(dest: var TokenBuf; pragmasAt: int; pragma: var TokenBuf; info: NifLineInfo) =
  if dest[pragmasAt].kind == DotToken:
    var tmp = createTokenBuf(4)
    tmp.buildTree PragmasU, info:
      tmp.addSubtree cursorAt(pragma, 0)
    dest.replace cursorAt(tmp, 0), pragmasAt
  else:
    var n = cursorAt(dest, pragmasAt)
    assert n.substructureKind == PragmasU
    n = sub(n)
    while n.hasMore: skip n
    let insertPos = cursorToPosition(dest, n)
    let before = dest.len
    dest.insert pragma, insertPos
    widenSealed(dest, pragmasAt, dest.len - before)

iterator callArgs*(arg: Cursor): Cursor =
  ## The arguments in `arg`, one tree of a matched call: those of a varargs
  ## slot, a `(callargs …)`, or `arg` itself.
  if arg.substructureKind == CallargsU:
    var it = sub(arg)
    while it.hasMore:
      yield it
      skip it
  else:
    yield arg

proc addCallArgs*(dest: var TokenBuf; arg: Cursor) =
  for a in callArgs(arg): dest.addSubtree a

proc wantDot*(c: var SemContext; dest: var TokenBuf; n: var Cursor; msg: string) =
  if n.isDotToken:
    dest.takeTree n
  else:
    buildErr c, dest, n.info, msg
    skip n
