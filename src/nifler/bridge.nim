#       Nifler
# (c) Copyright 2024 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

## Implements the mapping from Nim AST -> NIF.

when defined(nifBench):
  import std / monotimes

import "../lib/codeblock"
import std / [assertions, syncio, os]

import compiler / [ast, options, pathutils, renderer, lineinfos, syntaxes, llstream, idents, msgs]

import ".." / lib / nifbuilder
import ".." / models / nifler_tags

proc nodeKindTranslation(k: TNodeKind): NiflerKind =
  # many of these kinds are never returned by the parser.
  case k
  of nkCommand: CmdL
  of nkCall: CallL
  of nkCallStrLit: CallstrlitL
  of nkInfix: InfixL
  of nkPrefix: PrefixL
  of nkHiddenCallConv: ErrL
  of nkExprEqExpr: VvL
  of nkExprColonExpr: KvL
  of nkPar: ParL
  of nkObjConstr: OconstrL
  of nkCurly: CurlyL
  of nkCurlyExpr: CurlyatL
  of nkBracket: BracketL
  of nkBracketExpr: AtL
  of nkPragmaBlock, nkPragmaExpr: PragmaxL
  of nkDotExpr: DotL
  of nkAsgn, nkFastAsgn: AsgnL
  of nkIfExpr, nkIfStmt: IfL
  of nkWhenStmt, nkRecWhen: WhenL
  of nkWhileStmt: WhileL
  of nkCaseStmt, nkRecCase: CaseL
  of nkForStmt: ForL
  of nkDiscardStmt: DiscardL
  of nkBreakStmt: BreakL
  of nkReturnStmt: RetL
  of nkElifExpr, nkElifBranch: ElifL
  of nkElseExpr, nkElse: ElseL
  of nkOfBranch: OfL
  of nkCast: CastL
  of nkLambda: ProcL
  of nkAccQuoted: QuotedL
  of nkTableConstr: TabconstrL
  of nkStmtListType, nkStmtListExpr, nkStmtList, nkRecList, nkArgList: StmtsL
  of nkBlockStmt, nkBlockExpr, nkBlockType: BlockL
  of nkStaticStmt: StaticstmtL
  of nkBind, nkBindStmt: BindL
  of nkMixinStmt: MixinL
  of nkAddr: AddrL
  of nkGenericParams: TypevarsL
  of nkFormalParams: ParamsL
  of nkImportAs: ImportasL
  of nkRaiseStmt: RaiseL
  of nkContinueStmt: ContinueL
  of nkYieldStmt: YldL
  of nkProcDef: ProcL
  of nkFuncDef: FuncL
  of nkMethodDef: MethodL
  of nkConverterDef: ConverterL
  of nkMacroDef: MacroL
  of nkTemplateDef: TemplateL
  of nkIteratorDef: IteratorL
  of nkExceptBranch: ExceptL
  of nkTypeOfExpr: TypeofL
  of nkFinally: FinL
  of nkTryStmt: TryL
  of nkImportStmt: ImportL
  of nkImportExceptStmt: ImportexceptL
  of nkIncludeStmt: IncludeL
  of nkExportStmt: ExportL
  of nkExportExceptStmt: ExportexceptL
  of nkFromStmt: FromimportL
  of nkPragma: PragmasL
  of nkAsmStmt: AsmL
  of nkDefer: DeferL
  of nkUsingStmt: UsingL
  of nkCommentStmt: CommentL
  of nkObjectTy: ObjectL
  of nkTupleTy, nkTupleClassTy: TupleL
  of nkTypeClassTy: ConceptL
  of nkStaticTy: StaticL
  of nkRefTy: RefL
  of nkPtrTy: PtrL
  of nkVarTy: MutL
  of nkDistinctTy: DistinctL
  of nkIteratorTy: ItertypeL
  of nkEnumTy: EnumL
  #of nkEnumFieldDef: EnumFieldDecl
  of nkTupleConstr: TupL
  of nkOutTy: OutL
  else: ErrL

template addTree(b: var Builder; tag: NiflerKind) = b.addTree $tag

template withTree(b: var Builder; tag: NiflerKind; body: CodeBlock) =
  b.addTree tag
  body
  b.endTree()

type
  TranslationContext = object
    conf: ConfigRef
    section: NiflerKind
    b, deps: Builder
    portablePaths: bool
    depsEnabled, lineInfoEnabled, preserveDocs: bool
    whenCondStack: seq[tuple[cond: PNode, negated: bool]]
      ## Conjunction of `when`-branch conditions covering the current AST
      ## traversal point. Pushed when entering an elif branch's body, popped
      ## on exit. Imports emitted while this stack is non-empty get the
      ## conditions written into their `(when ...)` marker in the deps file
      ## so the dep analyzer can evaluate them and skip dead branches.
      ## `negated` entries (an `else` branch carries the negation of every
      ## prior elif condition) are wrapped in `(prefix not ...)` at emission.
    nested: bool
      ## Inside a routine or a block: a `{.*define.}` const is a guard input of
      ## the dependency scanner only at module level.

proc lineInfoPath(i: TLineInfo; c: TranslationContext): string =
  ## Relative to the current directory with `--portablePaths`, else absolute;
  ## with `/` on every OS either way.
  result = toFullPath(c.conf, i.fileIndex)
  if c.portablePaths:
    result = relativePath(result, getCurrentDir(), '/')
  else:
    when defined(windows):
      for ch in mitems(result):
        if ch == '\\': ch = '/'

proc absLineInfo(i: TLineInfo; c: var TranslationContext) =
  c.b.addLineInfo int32(i.col), int32(i.line), lineInfoPath(i, c)

proc relLineInfo(n, parent: PNode; c: var TranslationContext;
                 emitSpace = false) =
  if not c.lineInfoEnabled: return
  let i = n.info
  if parent == nil:
    absLineInfo i, c
    return
  let p = parent.info
  if i.fileIndex != p.fileIndex:
    absLineInfo i, c
    return

  let colDiff = int32(i.col) - int32(p.col)
  let lineDiff = int32(i.line) - int32(p.line)
  c.b.addLineInfo colDiff, lineDiff, ""

proc docCommentOf(n: PNode): string =
  ## Find the `##` doc comment that conventionally documents `n`. Nim's parser
  ## may stash it in `n.comment`, or as the first `nkCommentStmt` inside a
  ## routine body, or as the first `nkCommentStmt` of a top-level / scope
  ## stmt-list (module-level docs). Returns empty if none.
  if n.comment.len > 0:
    return n.comment
  case n.kind
  of nkProcDef, nkFuncDef, nkConverterDef, nkMacroDef, nkTemplateDef,
     nkIteratorDef, nkMethodDef:
    if n.len > bodyPos:
      let body = n[bodyPos]
      if body.kind == nkStmtList and body.len > 0 and body[0].kind == nkCommentStmt:
        return body[0].comment
  of nkStmtList, nkStmtListExpr, nkStmtListType:
    if n.len > 0 and n[0].kind == nkCommentStmt:
      return n[0].comment
  else: discard
  return ""

proc attachDocComment(n: PNode; c: var TranslationContext) =
  ## When `--docs` is on, emit the node's `##` doc comment as a NIF27
  ## `#…#` annotation on whatever line-info / tag was last written.
  if not c.preserveDocs: return
  let doc = docCommentOf(n)
  if doc.len > 0:
    c.b.attachComment doc

proc lineInfoArgs(n, parent: PNode; c: var TranslationContext): (int32, int32, string) =
  ## Compute (col, line, file) suitable for inline-info builder calls. Mirrors
  ## the file-vs-diff logic of `relLineInfo`. Returns zeros when line-info
  ## emission is disabled.
  if not c.lineInfoEnabled: return (0'i32, 0'i32, "")
  let i = n.info
  if parent == nil or i.fileIndex != parent.info.fileIndex:
    return (int32(i.col), int32(i.line), lineInfoPath(i, c))
  let p = parent.info
  return (int32(i.col) - int32(p.col), int32(i.line) - int32(p.line), "")

proc addIntLit*(b: var Builder; u: BiggestInt; suffix: string;
                col: int32 = 0; line: int32 = 0; file = "") =
  assert suffix.len > 0
  b.addTree SufL
  if col != 0 or line != 0 or file.len > 0:
    b.attachLineInfo(col, line, file)
  b.addIntLit u
  b.addStrLit suffix
  b.endTree()

proc addUIntLit*(b: var Builder; u: BiggestUInt; suffix: string;
                 col: int32 = 0; line: int32 = 0; file = "") =
  assert suffix.len > 0
  b.addTree SufL
  if col != 0 or line != 0 or file.len > 0:
    b.attachLineInfo(col, line, file)
  b.addUIntLit u
  b.addStrLit suffix
  b.endTree()

proc addFloatLit*(b: var Builder; u: BiggestFloat; suffix: string;
                  col: int32 = 0; line: int32 = 0; file = "") =
  assert suffix.len > 0
  b.addTree SufL
  if col != 0 or line != 0 or file.len > 0:
    b.attachLineInfo(col, line, file)
  b.addFloatLit u
  b.addStrLit suffix
  b.endTree()

type IdentDefName = object
  name, visibility, pragma: PNode

proc splitIdentDefName(n: PNode): IdentDefName =
  result = IdentDefName(visibility: nil, pragma: nil)
  if n.kind == nkPragmaExpr:
    result.pragma = n[1]
    if n[0].kind == nkPostfix:
      result.visibility = n[0][0]
      result.name = n[0][1]
    else:
      result.name = n[0]
  elif n.kind == nkPostfix:
    result.visibility = n[0]
    result.name = n[1]
  else:
    result.name = n

proc toNif*(n, parent: PNode; c: var TranslationContext; allowEmpty = false)

template withDepsStream(c: var TranslationContext; body: CodeBlock) =
  ## Run `body` with `c.b` pointing at the deps file instead of the parsed
  ## output, with line infos off and deps emission disabled so that nested
  ## `toNif` calls (e.g. of a `when` condition) write plain trees.
  let oldLineInfoEnabled = c.lineInfoEnabled
  c.lineInfoEnabled = false
  let oldDepsEnabled = c.depsEnabled
  swap c.b, c.deps
  c.depsEnabled = false
  body
  c.depsEnabled = oldDepsEnabled
  swap c.b, c.deps
  c.lineInfoEnabled = oldLineInfoEnabled

proc emitWhenMarker(c: var TranslationContext) =
  ## Conditional dependency: emit `(when COND...)` so the dep analyzer can
  ## evaluate the conditions against the active set of `defined(...)` symbols
  ## and skip the entry when the branch is statically dead. Nothing is
  ## emitted outside of a `when`.
  if c.whenCondStack.len > 0:
    c.b.addTree "when"
    for entry in c.whenCondStack:
      if entry.negated:
        c.b.addTree "prefix"
        c.b.addIdent "not"
        toNif(entry.cond, nil, c)
        c.b.endTree()
      else:
        toNif(entry.cond, nil, c)
    c.b.endTree()

proc toVarTuple(v: PNode, n: PNode; c: var TranslationContext) =
  c.b.addTree(UnpacktupL)
  for i in 0..<v.len-1: # ignores typedesc
    c.b.addTree(LetL)

    toNif(v[i], n, c) # name

    c.b.addEmpty 4 # export marker, pragmas, type, value
    c.b.endTree() # LetDecl
  c.b.endTree() # UnpackIntoTuple

proc handleCaseIdentDefs(n, parent: PNode; c: var TranslationContext) =
  if n.kind == nkIdentDefs and n.len > 3:
    # multiple ident defs, we need to add StmtsL
    c.b.addTree(StmtsL)
    toNif(n, parent, c)
    c.b.endTree()
  else:
    toNif(n, parent, c)

proc defineKind(key, typ: PNode): string =
  ## `booldefine`, `intdefine` or `strdefine` for such a pragma, the generic
  ## `define` taking its kind from the declared type; "" otherwise.
  result = ""
  if key.kind == nkIdent:
    case key.ident.s
    of "booldefine", "intdefine", "strdefine": result = key.ident.s
    of "define":
      if typ.kind == nkIdent:
        case typ.ident.s
        of "bool": result = "booldefine"
        of "int": result = "intdefine"
        of "string": result = "strdefine"
        else: discard
    else: discard

proc pragmaKey(it: PNode): PNode =
  if it.kind in nkPragmaCallKinds and it.len > 0: it[0] else: it

proc addDefineDefault(c: var TranslationContext; value: PNode) =
  ## The default only when it is a literal.
  case value.kind
  of nkStrLit..nkTripleStrLit: c.b.addStrLit value.strVal
  of nkIntLit: c.b.addIntLit value.intVal
  of nkIdent:
    if value.ident.s in ["true", "false"]: c.b.addIdent value.ident.s
    else: c.b.addEmpty
  else: c.b.addEmpty

proc emitDefineConst(c: var TranslationContext; name, pragma, typ, value: PNode) =
  ## `const x {.strdefine.} = "a"` at module level decides `when x == "b":
  ## import y` before sem. Record such consts in the deps file as
  ## `(define (when ...)? x (strdefine "defineName"?) default)`: the define
  ## name only when the pragma gives one, the default only when it is a
  ## literal. Ordinary consts would bloat every deps file and need sem anyway.
  if not c.nested and name.kind == nkIdent:
    var i = 0
    while i < pragma.len and defineKind(pragmaKey(pragma[i]), typ).len == 0:
      inc i
    if i < pragma.len:
      let it = pragma[i]
      let isCall = pragmaKey(it) != it
      if not isCall or (it.len == 2 and it[1].kind in {nkStrLit..nkTripleStrLit}):
        withDepsStream c:
          c.b.addTree "define"
          emitWhenMarker c
          c.b.addIdent name.ident.s
          c.b.addTree defineKind(pragmaKey(it), typ)
          if isCall: c.b.addStrLit it[1].strVal
          c.b.endTree()
          addDefineDefault c, value
          c.b.endTree()

template nestedScope(c: var TranslationContext; body: CodeBlock) =
  let oldNested = c.nested
  c.nested = true
  body
  c.nested = oldNested

proc toNif*(n, parent: PNode; c: var TranslationContext; allowEmpty = false) =
  case n.kind
  of nkNone:
    assert false, "unexpected nkNone"
  of nkEmpty:
    assert allowEmpty, "unexpected nkEmpty in parent " &
      (if parent != nil: $parent.kind & " at " & $parent.info.line & ":" &
        $parent.info.col else: "nil")
    c.b.addEmpty 1
  of nkNilLit:
    c.b.addTree "nil"
    relLineInfo(n, parent, c)
    c.b.endTree()
  of nkStrLit:
    c.b.addStrLit n.strVal
    relLineInfo(n, parent, c)
  of nkRStrLit:
    let (col, line, file) = lineInfoArgs(n, parent, c)
    c.b.addStrLit(n.strVal, "R", col, line, file)
  of nkTripleStrLit:
    let (col, line, file) = lineInfoArgs(n, parent, c)
    c.b.addStrLit(n.strVal, "T", col, line, file)
  of nkCharLit:
    c.b.addCharLit char(n.intVal)
    relLineInfo(n, parent, c)
  of nkIntLit:
    c.b.addIntLit n.intVal
    relLineInfo(n, parent, c, true)
  of nkInt8Lit:
    let (col, line, file) = lineInfoArgs(n, parent, c)
    c.b.addIntLit(n.intVal, "i8", col, line, file)
  of nkInt16Lit:
    let (col, line, file) = lineInfoArgs(n, parent, c)
    c.b.addIntLit(n.intVal, "i16", col, line, file)
  of nkInt32Lit:
    let (col, line, file) = lineInfoArgs(n, parent, c)
    c.b.addIntLit(n.intVal, "i32", col, line, file)
  of nkInt64Lit:
    let (col, line, file) = lineInfoArgs(n, parent, c)
    c.b.addIntLit(n.intVal, "i64", col, line, file)
  of nkUIntLit:
    c.b.addUIntLit cast[BiggestUInt](n.intVal)
    relLineInfo(n, parent, c, true)
  of nkUInt8Lit:
    let (col, line, file) = lineInfoArgs(n, parent, c)
    c.b.addUIntLit(cast[BiggestUInt](n.intVal), "u8", col, line, file)
  of nkUInt16Lit:
    let (col, line, file) = lineInfoArgs(n, parent, c)
    c.b.addUIntLit(cast[BiggestUInt](n.intVal), "u16", col, line, file)
  of nkUInt32Lit:
    let (col, line, file) = lineInfoArgs(n, parent, c)
    c.b.addUIntLit(cast[BiggestUInt](n.intVal), "u32", col, line, file)
  of nkUInt64Lit:
    let (col, line, file) = lineInfoArgs(n, parent, c)
    c.b.addUIntLit(cast[BiggestUInt](n.intVal), "u64", col, line, file)
  of nkFloatLit:
    let (col, line, file) = lineInfoArgs(n, parent, c)
    c.b.addFloatLit(n.floatVal, col, line, file)
  of nkFloat32Lit:
    let (col, line, file) = lineInfoArgs(n, parent, c)
    c.b.addFloatLit(n.floatVal, "f32", col, line, file)
  of nkFloat64Lit:
    let (col, line, file) = lineInfoArgs(n, parent, c)
    c.b.addFloatLit(n.floatVal, "f64", col, line, file)
  of nkFloat128Lit:
    let (col, line, file) = lineInfoArgs(n, parent, c)
    c.b.addFloatLit(n.floatVal, "f128", col, line, file)
  of nkIdent:
    c.b.addIdent n.ident.s
    relLineInfo(n, parent, c, true)
  of nkTypeDef:
    c.b.addTree TypeL
    relLineInfo(n, parent, c)
    attachDocComment(n, c)
    let split = splitIdentDefName(n[0])

    toNif(split.name, n, c)

    if split.visibility != nil:
      c.b.addRaw " x"
    else:
      c.b.addEmpty

    toNif(n[1], n, c, allowEmpty = true) # generics

    if split.pragma != nil:
      toNif(split.pragma, n, c)
    else:
      c.b.addEmpty

    for i in 2..<n.len:
      toNif(n[i], n, c, allowEmpty = true)
    c.b.endTree()

  of nkTypeSection:
    for i in 0..<n.len:
      toNif(n[i], parent, c)

  of nkVarSection:
    c.section = VarL
    for i in 0..<n.len:
      toNif(n[i], parent, c)
  of nkLetSection:
    c.section = LetL
    for i in 0..<n.len:
      toNif(n[i], parent, c)
  of nkConstSection:
    c.section = ConstL
    for i in 0..<n.len:
      toNif(n[i], parent, c)
  of nkUsingStmt:
    c.section = FldL
    c.b.addTree(UsingL)
    relLineInfo(n, parent, c)
    attachDocComment(n, c)
    for i in 0..<n.len:
      toNif(n[i], n, c)
    c.b.endTree()

  of nkFormalParams:
    # A proc type can sit inside another section (a field's type, a `var`'s
    # type): restore that section's tag, or the declarations after this one
    # are written as `(param ...)`.
    let oldSection = c.section
    c.section = ParamL
    c.b.addTree(ParamsL)
    relLineInfo(n, parent, c)
    for i in 1..<n.len:
      toNif(n[i], n, c)
    c.b.endTree()
    # put return type outside of `(params)`:
    toNif(n[0], n, c, allowEmpty = true)
    c.section = oldSection
  of nkGenericParams:
    c.section = TypevarL
    c.b.addTree(TypevarsL)
    relLineInfo(n, parent, c)
    for i in 0..<n.len:
      toNif(n[i], n, c)
    c.b.endTree()

  of nkIdentDefs, nkConstDef:
    # multiple ident defs are annoying so we remove them here:
    assert c.section != NiflerKind.None
    let last = n.len-1
    for i in 0..last - 2:
      c.b.addTree(c.section)
      relLineInfo(n[i], parent, c)
      # Doc-comment lives on the outer ident-def, not the inner name node.
      attachDocComment(n, c)
      # flatten it further:
      let split = splitIdentDefName(n[i])

      toNif(split.name, n[i], c, allowEmpty = true) # name; empty for sum type discriminator

      if split.visibility != nil:
        c.b.addRaw " x"
      else:
        c.b.addEmpty

      if split.pragma != nil:
        toNif(split.pragma, n[i], c)
        if c.depsEnabled and n.kind == nkConstDef:
          emitDefineConst(c, split.name, split.pragma, n[last-1], n[last])
      else:
        c.b.addEmpty

      toNif(n[last-1], n[i], c, allowEmpty = true) # type

      toNif(n[last], n[i], c, allowEmpty = true) # value
      c.b.endTree()
  of nkDo:
    c.b.addTree(DoL)
    relLineInfo(n, parent, c)
    nestedScope c:
      toNif(n[paramsPos], n, c, allowEmpty = true)
      toNif(n[bodyPos], n, c)
    c.b.endTree()
  of nkLambda:
    c.b.addTree(ProcL)
    relLineInfo(n, parent, c)
    c.b.addEmpty # adds name placeholder
    nestedScope c:
      for i in 0..<n.len:
        toNif(n[i], n, c, allowEmpty = true)
    c.b.endTree()
  of nkOfInherit:
    if n.len == 1:
      toNif(n[0], parent, c)
    else:
      c.b.addTree(ParL)
      relLineInfo(n, parent, c)
      for i in 0..<n.len:
        toNif(n[i], n, c)
      c.b.endTree()
  of nkOfBranch:
    c.b.addTree(OfL)
    relLineInfo(n, parent, c)
    c.b.addTree(RangesL)
    for i in 0..<n.len-1:
      toNif(n[i], n, c)
    c.b.endTree()
    handleCaseIdentDefs(n[n.len-1], n, c)
    c.b.endTree()
  of nkElse:
    c.b.addTree(ElseL)
    relLineInfo(n, parent, c)
    handleCaseIdentDefs(n[n.len-1], n, c)
    c.b.endTree()

  of nkStmtListType, nkStmtListExpr:
    c.b.addTree(ExprL)
    c.b.addTree(StmtsL)
    relLineInfo(n, parent, c)
    for i in 0..<n.len-1:
      toNif(n[i], n, c)
    c.b.endTree()
    if n.len > 0:
      toNif(n[n.len-1], n, c)
    else:
      c.b.addEmpty
    c.b.endTree()

  of nkProcTy, nkIteratorTy:
    if n.kind == nkProcTy:
      c.b.addTree(ProctypeL)
    else:
      c.b.addTree(ItertypeL)
    relLineInfo(n, parent, c)

    if n.len == 0:
      # it's a type class
      c.b.endTree()
      return

    c.b.addEmpty 4 # 0: name
    # 1: export marker
    # 2: pattern
    # 3: generics

    if n.len > 0:
      toNif n[0], n, c, allowEmpty = true  # 4: params
    else:
      c.b.addEmpty

    if n.len > 1:
      toNif n[1], n, c, allowEmpty = true  # 5: pragmas
    else:
      c.b.addEmpty

    c.b.addEmpty 2 # 6: exceptions
    # 7: body
    c.b.endTree()

  of nkEnumTy:
    # EnumField
    #   SymDef "x"
    #   Empty      # export marker (always empty)
    #   Empty      # pragmas
    #   EnumType
    #   (Integer value, "string value")
    if n.len == 0:
      # typeclass, compiles to identifier for nimony
      c.b.addIdent "enum"
      relLineInfo(n, parent, c)
    else:
      c.b.addTree(EnumL)
      relLineInfo(n, parent, c)
      assert n[0].kind == nkEmpty
      c.b.addEmpty # base type
      for i in 1..<n.len:
        # a pragma statement on the line after the enum leaves the last field
        # wrapped with an empty pragma
        let it = if n[i].kind == nkPragmaExpr and n[i][1].kind == nkEmpty: n[i][0]
                 else: n[i]

        var name: PNode
        var val: PNode
        var pragma: PNode

        if it.kind == nkEnumFieldDef:
          let first = it[0]
          if first.kind == nkPragmaExpr:
            name = first[0]
            pragma = first[1]
          else:
            name = it[0]
            pragma = nil
          val = it[1]
        elif it.kind == nkPragmaExpr:
          name = it[0]
          pragma = it[1]
          val = nil
        else:
          name = it
          pragma = nil
          val = nil

        c.b.addTree(EfldL)

        relLineInfo(it, n, c)

        toNif name, it, c
        c.b.addEmpty # export marker

        if pragma == nil:
          c.b.addEmpty
        else:
          toNif(pragma, it, c)

        c.b.addEmpty # type (filled by sema)

        if val == nil:
          c.b.addEmpty
        else:
          toNif(val, it, c)
        c.b.endTree()

      c.b.endTree()

  of nkProcDef, nkFuncDef, nkConverterDef, nkMacroDef, nkTemplateDef, nkIteratorDef, nkMethodDef:
    c.b.addTree(nodeKindTranslation(n.kind))
    relLineInfo(n, parent, c)
    attachDocComment(n, c)

    if n[0].kind == nkEmpty:
      # Anonymous routine expression: `(func(x: int): bool = ...)` parses as
      # nkFuncDef with an empty name (unlike `proc` lambdas -> nkLambda);
      # same for anonymous iterators
      c.b.addEmpty # name placeholder
      nestedScope c:
        for i in 0..<n.len:
          toNif(n[i], n, c, allowEmpty = true)
      c.b.endTree()
    else:
      var name: PNode
      var visibility: PNode = nil
      if n[0].kind == nkPostfix:
        visibility = n[0][0]
        name = n[0][1]
      else:
        name = n[0]

      toNif(name, n, c)
      if visibility != nil:
        c.b.addRaw " x"
      else:
        c.b.addEmpty

      nestedScope c:
        for i in 1..<n.len:
          toNif(n[i], n, c, allowEmpty = true)
      c.b.endTree()

  of nkVarTuple:
    c.b.addTree(UnpackdeclL)
    relLineInfo(n, parent, c)
    toNif(n[n.len-1], n, c, allowEmpty = true)

    c.b.addTree(UnpacktupL)
    for i in 0..<n.len-2:
      if n[i].kind == nkVarTuple:
        toNif(n[i], n, c)
      else:
        c.b.addTree(c.section)
        let split = splitIdentDefName(n[i])
        toNif(split.name, n, c) # name

        if split.visibility != nil:
          c.b.addRaw " x"
        else:
          c.b.addEmpty

        if split.pragma != nil:
          toNif(split.pragma, n, c)
        else:
          c.b.addEmpty

        c.b.addEmpty 2 # type, value
        c.b.endTree()
    c.b.endTree()
    if n[n.len-2].kind != nkEmpty:
      toNif(n[n.len-2], n, c) # `let (a, b): T = x`
    c.b.endTree()

  of nkForStmt:
    c.b.addTree(ForL)
    relLineInfo(n, parent, c)

    toNif(n[n.len-2], n, c) # iterator

    if n.len == 3 and n[0].kind == nkVarTuple:
      toVarTuple(n[0], n, c)
    else:
      c.b.addTree(UnpackflatL)
      for i in 0..<n.len-2:
        if n[i].kind == nkVarTuple:
          toVarTuple(n[i], n, c)
        else:
          c.b.addTree(LetL)

          # A loop variable may carry a pragma (e.g. `for x {.inject.} in s`,
          # as used by `mapIt` & friends). Split it out like a regular ident-def
          # so the pragma lands in the `let`'s pragmas slot rather than staying
          # wrapped as a `pragmax` in the name slot.
          let split = splitIdentDefName(n[i])

          toNif(split.name, n, c) # name

          if split.visibility != nil:
            c.b.addRaw " x"
          else:
            c.b.addEmpty # export marker

          if split.pragma != nil:
            toNif(split.pragma, n, c)
          else:
            c.b.addEmpty # pragmas

          c.b.addEmpty 2 # type, value
          c.b.endTree() # LetDecl
      c.b.endTree() # UnpackIntoFlat

    # for-loop-body:
    toNif(n[n.len-1], n, c)
    c.b.endTree()

  of nkRefTy, nkPtrTy:
    c.b.addTree(nodeKindTranslation(n.kind))
    relLineInfo(n, parent, c)
    for i in 0..<n.len:
      toNif(n[i], n, c)
    c.b.endTree()

  of nkObjectTy:
    let kind = nodeKindTranslation(n.kind)
    c.section = FldL
    c.b.addTree(kind)
    relLineInfo(n, parent, c)
    for i in 0..<n.len-3:
      toNif(n[i], n, c, allowEmpty = true)
    # n.len-3: pragmas: must be empty (it is deprecated anyway)
    if n.len == 0:
      # object typeclass, has no children
      discard
    else:
      if n[n.len-3].kind != nkEmpty:
        c.b.addTree ErrL
        c.b.endTree()

      toNif(n[n.len-2], n, c, allowEmpty = true)
      let last {.cursor.} = n[n.len-1]
      if last.kind == nkRecList:
        for child in last:
          c.section = FldL
          toNif(child, n, c)
      elif last.kind != nkEmpty:
        toNif(last, n, c)
    c.b.endTree()

  of nkTupleTy, nkTupleClassTy:
    c.b.addTree(nodeKindTranslation(n.kind))
    relLineInfo(n, parent, c)
    for i in 0..<n.len:
      assert n[i].kind == nkIdentDefs
      let def = n[i]
      let last = def.len - 1
      for j in 0..last - 2:
        c.b.addTree(KvL)
        relLineInfo(def[j], parent, c)
        let split = splitIdentDefName(def[j])

        toNif(split.name, def[j], c) # name

        toNif(def[last-1], def[j], c, allowEmpty = true) # type

        c.b.endTree()
    c.b.endTree()

  of nkImportStmt, nkFromStmt, nkExportStmt, nkExportExceptStmt, nkImportAs, nkImportExceptStmt, nkIncludeStmt:
    # the usual recursion:
    c.b.addTree(nodeKindTranslation(n.kind))
    relLineInfo(n, parent, c)
    for i in 0..<n.len:
      toNif(n[i], n, c)
    c.b.endTree()

    if c.depsEnabled:
      withDepsStream c:
        c.b.addTree(nodeKindTranslation(n.kind))
        relLineInfo(n, nil, c)
        emitWhenMarker c
        for i in 0..<n.len:
          toNif(n[i], nil, c)
        c.b.endTree()
  of nkPragma:
    c.b.addTree(nodeKindTranslation(n.kind))
    relLineInfo(n, parent, c)
    attachDocComment(n, c)
    for i in 0..<n.len:
      toNif(n[i], n, c)
    c.b.endTree()

    if c.depsEnabled:
      # `{.plugin: "name".}` names a program the build has to produce before
      # this module -- or any module importing it -- can be semchecked. Listed
      # in the deps file so the dependency scanner can make the plugin a node
      # of the build graph, the way it does for imports.
      for i in 0..<n.len:
        let it = n[i]
        if it.kind == nkExprColonExpr and it.len == 2 and
            it[0].kind == nkIdent and it[0].ident.s == "plugin" and
            it[1].kind in {nkStrLit..nkTripleStrLit}:
          withDepsStream c:
            c.b.addTree "plugin"
            emitWhenMarker c
            c.b.addStrLit it[1].strVal
            c.b.endTree()
        elif it.kind == nkIdent and it.ident.s == "enableTrace":
          # `{.enableTrace.}` in a memory management runtime's `nimTraceRef`:
          # the runtime collects cycles, which the build has to know before
          # it can write the `nimsem`/`hexer` command lines (`deps.processDep`).
          withDepsStream c:
            c.b.addTree "enableTrace"
            emitWhenMarker c
            c.b.endTree()
  of nkCallKinds:
    let oldDepsEnabled = c.depsEnabled
    if n.len > 0 and n[0].kind == nkIdent and n[0].ident.s == "runnableExamples":
      c.depsEnabled = false
    c.b.addTree(nodeKindTranslation(n.kind))
    relLineInfo(n, parent, c)
    for i in 0..<n.len:
      toNif(n[i], n, c)
    c.b.endTree()
    c.depsEnabled = oldDepsEnabled
  of nkBlockStmt, nkBlockExpr:
    c.b.addTree(nodeKindTranslation(n.kind))
    relLineInfo(n, parent, c)
    nestedScope c:
      for i in 0..<n.len:
        toNif(n[i], n, c, allowEmpty = true)
    c.b.endTree()
  of nkDiscardStmt, nkBreakStmt, nkContinueStmt, nkReturnStmt, nkRaiseStmt,
      nkYieldStmt, nkBlockType, nkAsmStmt:
    c.b.addTree(nodeKindTranslation(n.kind))
    relLineInfo(n, parent, c)
    for i in 0..<n.len:
      toNif(n[i], n, c, allowEmpty = true)
    c.b.endTree()

  of nkTypeClassTy:
    c.b.addTree(ConceptL)
    relLineInfo(n, parent, c)
    for i in 0..3:
      if i < n.len:
        toNif(n[i], n, c, allowEmpty = true)
      else:
        c.b.addEmpty
    c.b.endTree()

  of nkExceptBranch:
    c.b.addTree(nodeKindTranslation(n.kind))
    relLineInfo(n, parent, c)
    if n.len == 1:
      c.b.addEmpty 1
    for i in 0..<n.len:
      toNif(n[i], n, c)
    c.b.endTree()
  of nkWhenStmt:
    c.b.addTree(nodeKindTranslation(n.kind))
    relLineInfo(n, parent, c)
    # Walk children manually so we can push each branch's condition onto
    # `whenCondStack` before recursing into the body. Imports nested in the
    # body then carry the condition into the deps file. An `else` branch
    # carries the negation of every prior elif condition: emitting its
    # imports unguarded ("conservative") schedules platform-dead modules
    # for compilation — chronicles' `when not defined(js): ... else: import
    # jsconsole` made the build compile jsconsole, which refuses to compile
    # on C targets.
    var priorConds: seq[PNode] = @[]
    for i in 0..<n.len:
      let branch = n[i]
      case branch.kind
      of nkElifBranch, nkElifExpr:
        c.b.addTree(nodeKindTranslation(branch.kind))
        relLineInfo(branch, n, c)
        if branch.len >= 2:
          toNif(branch[0], branch, c)  # condition (also serialised here)
          c.whenCondStack.add (branch[0], false)
          toNif(branch[1], branch, c)  # body
          discard c.whenCondStack.pop()
          priorConds.add branch[0]
          for j in 2 ..< branch.len:
            toNif(branch[j], branch, c)
        else:
          for j in 0 ..< branch.len:
            toNif(branch[j], branch, c)
        c.b.endTree()
      else:
        for cond in priorConds:
          c.whenCondStack.add (cond, true)
        toNif(branch, n, c)
        for cond in priorConds:
          discard c.whenCondStack.pop()
    c.b.endTree()
  of nkCast:
    c.b.addTree(nodeKindTranslation(n.kind))
    relLineInfo(n, parent, c)
    toNif(n[0], n, c, allowEmpty = true)
    for i in 1..<n.len:
      toNif(n[i], n, c)
    c.b.endTree()
  else:
    c.b.addTree(nodeKindTranslation(n.kind))
    relLineInfo(n, parent, c)
    attachDocComment(n, c)
    for i in 0..<n.len:
      toNif(n[i], n, c)
    c.b.endTree()

proc initTranslationContext*(conf: ConfigRef; outfile: string; portablePaths, depsEnabled: bool;
                              depsOnly = false; preserveDocs = false): TranslationContext =
  result = TranslationContext(conf: conf,
    portablePaths: portablePaths, depsEnabled: depsEnabled or depsOnly, lineInfoEnabled: not depsOnly,
    preserveDocs: preserveDocs)
  # Always written, even when a re-parse comes out byte-identical: these are
  # not interface files, so a fresh mtime only re-runs this module's `nimsem`,
  # whose `.s.idx.nif` then spares the importers (doc/internals/ic.md).
  if depsOnly:
    # Memory-only builder for main output (will be discarded)
    result.b = nifbuilder.open(1024)
    result.deps = nifbuilder.open(outfile)
  else:
    result.b = nifbuilder.open(outfile)
    if depsEnabled:
      result.deps = nifbuilder.open(outfile.changeFileExt(".deps.nif"))

proc close*(c: var TranslationContext; depsOnly = false) =
  if depsOnly:
    discard "discard main output"
  else:
    c.b.close()
  if c.depsEnabled:
    c.deps.endTree()
    c.deps.close()

proc moduleToIr*(n: PNode; c: var TranslationContext) =
  c.b.addHeader "Nifler", "nim-parsed"
  if c.depsEnabled:
    c.deps.addHeader "Nifler", "nim-deps"
    c.deps.addTree StmtsL
  toNif(n, nil, c)

proc createConf(): ConfigRef =
  result = newConfigRef()
  #result.notes.excl hintLineTooLong
  result.errorMax = 1000

template bench(task, body) =
  when defined(nifBench):
    let t0 = getMonoTime()
    body
    echo task, " TOOK ", getMonoTime() - t0
  else:
    body

proc parseFile*(thisfile, outfile: string; portablePaths, depsEnabled, depsOnly: bool;
                preserveDocs: bool = false) =
  let stream = llStreamOpen(AbsoluteFile thisfile, fmRead)
  if stream == nil:
    quit "cannot open file: " & thisfile
  else:
    var conf = createConf()
    let fileIdx = fileInfoIdx(conf, AbsoluteFile thisfile)
    var parser: Parser = default(Parser)
    syntaxes.openParser(parser, fileIdx, stream, newIdentCache(), conf)
    bench "parseAll":
      let fullTree = parseAll(parser)

    if conf.errorCounter > 0:
      closeParser(parser)
      quit QuitFailure

    var tc = initTranslationContext(conf, outfile, portablePaths, depsEnabled, depsOnly, preserveDocs)

    bench "moduleToIr":
      moduleToIr(fullTree, tc)
    closeParser(parser)
    tc.close(depsOnly)
