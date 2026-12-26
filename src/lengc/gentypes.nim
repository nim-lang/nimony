#
#
#           Leng Compiler
#        (c) Copyright 2024 Andreas Rumpf
#
#    See the file "license.txt", included in this
#    distribution, for details about the copyright.
#

# included from codegen.nim

## Generates C types from Leng types.

type
  TypeList = object
    processed: IntSet
    s: seq[(Cursor, PredefinedToken)]

# Deliberately a proc: host `--experimental:strictFuncs` treats mutating a
# `var` parameter as a side effect, while Nimony's effect model accepts it.
proc add(dest: var TypeList; elem: Cursor; decl: PredefinedToken) =
  if not containsOrIncl(dest.processed, elem.toUniqueId()):
    dest.s.add (elem, decl)

type
  TypeOrder = object
    forwardedDecls, ordered: TypeList
    lookedAt: IntSet
    lookedAtBodies: HashSet[SymId]

proc traverseObjectBody(m: var MainModule; o: var TypeOrder; t: Cursor)
proc traverseProctypeBody(m: var MainModule; o: var TypeOrder; t: Cursor)

func usesHeader(pragmas: Cursor): bool =
  if pragmas.kind == TagLit:
    var p = pragmas
    p.into:
      while p.hasMore:
        case p.pragmaKind
        of HeaderP, NodeclP:
          return true
        else:
          discard
        skip p
  return false

proc recordDependencyImpl(m: var MainModule; o: var TypeOrder; parent, child: Cursor;
                          viaPointer: var bool; typeDecl: Cursor = default(Cursor)) =
  # `typeDecl` is the enclosing named `(type …)` declaration whose body `child`
  # is — threaded down from the caller (the Symbol branch / top level) to stand
  # in for the nifcursors-only `tracebackTypeC`, which walked the buffer
  # backwards (impossible with forward-only nifcore cursors).
  var ch = child
  while true:
    case ch.typeKind
    of AptrT, PtrT:
      viaPointer = true
      ch = elementType(ch)
    of FlexarrayT:
      viaPointer = false
      ch = elementType(ch)
    else:
      break

  case ch.typeKind
  of ObjectT, UnionT:
    let decl = if ch.typeKind == ObjectT: TypedefStruct else: TypedefUnion
    let obj = ch
    if viaPointer:
      o.forwardedDecls.add parent, decl
    else:
      if not containsOrIncl(o.lookedAt, obj.toUniqueId()):
        traverseObjectBody(m, o, obj)
      o.ordered.add typeDecl, decl
  of ArrayT:
    if viaPointer:
      o.forwardedDecls.add parent, TypedefStruct
    else:
      if not containsOrIncl(o.lookedAt, ch.toUniqueId()):
        var viaPointer = false
        recordDependencyImpl m, o, ch, ch.firstSon, viaPointer, typeDecl
      o.ordered.add typeDecl, TypedefStruct
  of EnumT:
    # enums do not depend on anything so always safe to generate them
    o.ordered.add typeDecl, TypedefKeyword
  of ProctypeT:
    # Function-pointer typedefs in C don't have a separate "forward
    # declaration" form: `typedef X X;` is just a self-typedef and the
    # real `typedef R (*X)(args)` is required for the type to be usable
    # at all. So emit the full definition regardless of `viaPointer`;
    # the existing `lookedAt` guard already prevents repeated traversal
    # of the same proc-type, and `traverseProctypeBody` deliberately
    # recurses into params with `viaPointer = true` so cycles stay
    # bounded. Surfaced 2026-05-01 by self-host work on `sdl3.nim`,
    # where dynlib procs taking other proc types as parameters produced
    # `typedef X60Qt_… X60Qt_…;` lines that gcc rightly rejected.
    if not containsOrIncl(o.lookedAt, ch.toUniqueId()):
      traverseProctypeBody(m, o, ch)
    o.ordered.add typeDecl, TypedefKeyword
  else:
    if ch.kind == Symbol:
      # follow the symbol to its definition:
      let id = ch.symId
      let def = m.getDeclOrNil(id)
      if def == nil:
        error m, "undeclared symbol: ", ch
      else:
        var n = def.pos
        let decl = asTypeDecl(n)
        let alreadyFullyProcessed = decl.name.symId in o.lookedAtBodies
        if not alreadyFullyProcessed and usesHeader(decl.pragmas):
          # we need to fake a forward decl here so that
          #   SysThread {.importc: "pthread_t",
          #        header: "<sys/types.h>" .} = distinct culong
          # Will trigger the header include!
          o.forwardedDecls.add def.pos, TypedefKeyword

        if viaPointer:
          # For `viaPointer` we must traverse it (possibly again), in a shallow manner or
          # else we might miss crucial forward declarations. This case is triggered
          # by the `Continuation` type.
          recordDependencyImpl m, o, n, decl.body, viaPointer, n
        elif not alreadyFullyProcessed:
          # First time seeing this type for full processing (not via pointer).
          # Mark it as fully processed before recursing to handle cycles.
          o.lookedAtBodies.incl decl.name.symId
          recordDependencyImpl m, o, n, decl.body, viaPointer, n
    else:
      discard "uninteresting type as we only focus on the required struct declarations"

proc recordDependency(m: var MainModule; o: var TypeOrder; parent, child: Cursor) =
  var viaPointer = false
  recordDependencyImpl m, o, parent, child, viaPointer

proc traverseObjectBody(m: var MainModule; o: var TypeOrder; t: Cursor) =
  let kind = t.typeKind
  var n = t
  n.into:  # enter (object …) | (union …)
    if kind == ObjectT:
      if n.kind == Symbol:
        # inheritance
        recordDependency m, o, t, n
        inc n
      elif n.kind == DotToken:
        inc n
      else:
        error m, "expected `Symbol` or `.` for inheritance but got: ", n
    while n.hasMore:
      case n.kind:
      of TagLit:
        if n.substructureKind == FldU:
          let decl = takeFieldDecl(n)
          recordDependency m, o, t, decl.typ
        elif n.typeKind in {ObjectT, UnionT}: # anonymous object/union
          traverseObjectBody(m, o, n)  # recurse into the anonymous subtree
          skip n                        # advance past it
        elif isUnionBranch(n):          # discriminated union branch
          let b = asUnionBranch(n)
          if b.body.typeKind == ObjectT:
            traverseObjectBody(m, o, b.body)
          skip n
        else:
          error m, "unexpected node inside object: ", n
          skip n
      else:
        error m, "unexpected token inside object: ", n
        inc n

proc traverseProctypeBody(m: var MainModule; o: var TypeOrder; t: Cursor) =
  var n = t
  let procType = takeProcType(n)
  var param = procType.params
  # we only have weak deps to the param types:
  var viaPointer = true
  if param.kind == TagLit:
    param.into:
      while param.hasMore:
        let paramDecl = takeParamDecl(param)
        recordDependencyImpl m, o, t, paramDecl.typ, viaPointer
  recordDependencyImpl m, o, t, procType.returnType, viaPointer

proc traverseTypes(m: var MainModule; o: var TypeOrder) =
  var i = 0
  # m.types can actually grow while we are traversing it, so we need to use a while loop:
  while i < m.types.len:
    let n = m.types[i]
    let decl = asTypeDecl(n)
    let t = decl.body
    case t.typeKind
    of ObjectT:
      traverseObjectBody m, o, t
      o.ordered.add n, TypedefStruct
    of UnionT:
      traverseObjectBody m, o, t
      o.ordered.add n, TypedefUnion
    of ArrayT:
      recordDependency m, o, t, t.firstSon
      o.ordered.add n, TypedefStruct
    of ProctypeT:
      traverseProctypeBody m, o, t
      o.ordered.add n, TypedefKeyword
    of EnumT:
      o.ordered.add n, TypedefKeyword
    else:
      # An imported scalar such as `Handle {.importc: "HANDLE", header:
      # "<windef.h>".} = distinct int` has no body to order, but its header
      # still has to be included — a proc signature or a local may be its
      # only use in this module.
      if usesHeader(decl.pragmas):
        o.forwardedDecls.add n, TypedefKeyword
    inc i

func integralBits(t: Cursor): string {.inline.} =
  let res = intVal(t)
  if res == -1:
    result = ""
  else: # 8, 16, 32, 64 etc.
    result = $res

proc genProcTypePragma(c: var GeneratedCode; n: Cursor) =
  # ProcTypePragma ::= CallingConvention | Attribute
  case n.pragmaKind
  of AttrP:
    c.add " __attribute__((" & toString(n.firstSon, false) & "))"
  else:
    if n.callConvKind != NoCallConv:
      discard "already handled"
    else:
      error c.m, "invalid proc type pragma: ", n

proc genProcTypePragmas(c: var GeneratedCode; n: var Cursor) =
  if n.kind == DotToken:
    inc n
  elif n.substructureKind == PragmasU:
    n.loopInto:
      genProcTypePragma(c, n)
      skip n
  else:
    error c.m, "expected proc type pragmas but got: ", n

proc genWasPragma(c: var GeneratedCode; n: var Cursor) =
  n.into:
    c.add "/* " & toString(n, false) & " */"
    skip n
    while n.hasMore: skip n

proc genFieldPragmas(c: var GeneratedCode; n: var Cursor; bits: var BiggestInt) =
  # CommonPragma ::= (align Number) | (was Identifier) | Attribute
  # FieldPragma ::= CommonPragma | (bits Number)
  if n.kind == DotToken:
    inc n
  elif n.substructureKind == PragmasU:
    n.loopInto:
      case n.pragmaKind
      of AlignP:
        n.into:
          c.add " NIM_ALIGN(" & $intVal(n) & ")"
          skip n
          while n.hasMore: skip n
      of WasP:
        genWasPragma c, n
      of AttrP:
        n.into:
          c.add " __attribute__((" & toString(n, false) & "))"
          skip n
          while n.hasMore: skip n
      of BitsP:
        n.into:
          bits = intVal(n)
          skip n
          while n.hasMore: skip n
      of ExportcP, ImportcP, ImportcppP, NodeclP:
        skip n
      else:
        error c.m, "invalid field pragma: ", n
  else:
    error c.m, "expected field pragmas but got: ", n

proc getPtrQualifier(c: var GeneratedCode; n: Cursor; isCppRef: var bool): string =
  case n.typeQual
  of RoQ:
    result = "const "
  of AtomicQ:
    if c.m.config.backend == backendC:
      result = "_Atomic "
    else:
      # TODO: cpp doesn't support _Atomic
      result = ""
  of RestrictQ:
    result = "restrict "
  of CpprefQ:
    if c.m.config.backend == backendCpp:
      isCppRef = true
    result = ""
  of NoQualifier:
    error c.m, "expected pointer qualifier but got: ", n

proc genType(c: var GeneratedCode; n: var Cursor; name = ""; isConst = false)

template maybeAddName(c: var GeneratedCode; name: string; isConst: bool) =
  if isConst:
    c.add Space
    c.add "const"
  if name != "":
    c.add Space
    c.add name

template atom(c: var GeneratedCode; s, name: string; isConst: bool) =
  c.add s
  maybeAddName(c, name, isConst)

proc atomNumber(c: var GeneratedCode; n: var Cursor; typeName, name: string; isConst: bool) =
  var s: string
  n.into:
    # Empty type tags like `(bool)` have no children — guard with hasMore
    # before peeking, otherwise we'd read the next sibling.
    if n.hasMore and n.kind == IntLit:
      s = typeName & integralBits(n)
      inc n
    else:
      s = typeName
    while n.hasMore:
      case n.typeQual
      of RoQ:
        c.add "const "
        skip n
      of AtomicQ:
        if c.m.config.backend == backendC:
          c.add "_Atomic "
        else:
          # TODO: cpp doesn't support _Atomic
          discard
        skip n
      of RestrictQ, CpprefQ:
        error c.m, "expected number qualifier but got: ", n
      of NoQualifier:
        case n.pragmaKind
        of HeaderP:
          n.into:
            if n.kind == StrLit:
              inclHeader c, n.litId
              inc n
            else:
              error c.m, "header pragma requires a string literal but got: ", n
            while n.hasMore: skip n
        of ImportcP, ImportcppP:
          n.into:
            if n.kind == StrLit:
              s = c.m.pool.strings[n.litId]
              inc n
            else:
              error c.m, "importc/importcpp type requires a string literal but got: ", n
            while n.hasMore: skip n
        of NodeclP:
          skip n
        else:
          error c.m, "expected number qualifier but got: ", n
  atom(c, s, name, isConst)

proc atomPointer(c: var GeneratedCode; n: var Cursor; name: string; isConst: bool) =
  var elem: Cursor
  var isCppRef = false
  n.into:
    elem = n
    skip n # element type
    while n.hasMore:
      if n.pragmaKind notin {ImportcP, ImportcppP, HeaderP}: # see `genSigType`
        c.add getPtrQualifier(c, n, isCppRef)
      skip n
  if elem.typeKind == FlexarrayT:
    # `ptr (flexarray T)` must use the parenthesised declarator form
    # `T (*name)[]`. The naive `genType elem; *; name` would produce
    # `T[] *name`, which C parses as "array of pointers" — a type error
    # at the decl site, or worse, silently wrong.
    var inner = elem
    inner.into:
      genType c, inner
      while inner.hasMore: skip inner
    c.add Space
    c.add ParLe
    if isCppRef: c.add "&" else: c.add Star
    maybeAddName(c, name, isConst)
    c.add ParRi
    c.add BracketLe
    c.add BracketRi
  else:
    genType c, elem
    if isCppRef:
      c.add "&"
    else:
      c.add Star
    maybeAddName(c, name, isConst)

func isImportedPointer(t: Cursor): bool =
  ## `(ptr T (importc …) …)` or `(aptr T (importc …) …)`.
  result = false
  if t.typeKind in {PtrT, AptrT}:
    var attr = t.firstSon
    skip attr
    result = attr.hasMore and attr.pragmaKind in {ImportcP, ImportcppP}

proc genSigType(c: var GeneratedCode; n: var Cursor; name = "") =
  ## A parameter or return type. Only here does an imported pointer
  ## (`const char*`) go by its C name, for C prototypes to match. Everywhere
  ## else it is the pointer its Leng type states: Nimony takes the alias and
  ## its base type for one type, C has no conversion from `const char**` to
  ## `NC8**`, and a `char` of C may be signed.
  if isImportedPointer(n):
    n.into:
      skip n # element type
      while n.hasMore:
        if n.pragmaKind == HeaderP: inclHeader c, n.firstSon.litId
        else:
          let cname = c.m.pool.strings[n.firstSon.litId]
          atom(c, cname, name, false)
        skip n
  else:
    genType c, n, name

proc genProcType(c: var GeneratedCode; n: var Cursor; name = ""; isConst = false) =
  let decl = takeProcType(n)
  var lastCallConv = NoCallConv
  if decl.pragmas.kind == TagLit:
    var p = decl.pragmas
    p.into:
      while p.hasMore:
        let cc = p.callConvKind
        if cc != NoCallConv:
          lastCallConv = cc
        skip p
  if lastCallConv != NoCallConv:
    c.add callingConvToStr(lastCallConv)
    c.add "_PTR"
    c.add ParLe
    if decl.returnType.kind == DotToken:
      c.add "void"
    else:
      var ret = decl.returnType
      genSigType c, ret
    c.add Comma
    var pragmas = decl.pragmas
    genProcTypePragmas c, pragmas
    maybeAddName(c, name, isConst)
    c.add ParRi
  else:
    if decl.returnType.kind == DotToken:
      c.add "void"
    else:
      var ret = decl.returnType
      genSigType c, ret
    c.add Space
    c.add ParLe
    var pragmas = decl.pragmas
    genProcTypePragmas c, pragmas
    c.add Star # "(*fn)"
    maybeAddName(c, name, isConst)
    c.add ParRi
  c.add ParLe
  var i = 0
  if decl.params.kind == TagLit:
    var p = decl.params
    p.into:
      while p.hasMore:
        var param = takeParamDecl(p)
        if i > 0: c.add Comma
        genSigType c, param.typ
        inc i

  if i == 0:
    c.add "void"
  c.add ParRi

proc mangleSym(c: var GeneratedCode; s: SymId): string =
  let x = c.m.getDeclOrNil(s)
  if x != nil and x.extern != StrId(0):
    if x.kind == ProcY and x.bareImport:
      # A bare-importc proc keeps its mangled C identifier; its prototype
      # carries an `__asm__` label binding it to the real symbol (see
      # `genProcDecl`). Using the libc identifier here would collide with a
      # header prototype whenever a splice moves the reference into a module
      # that includes that header.
      result = mangleToC(c.m.pool.symString(s))
    else:
      result = c.m.pool.strings[x.extern]
  else:
    result = mangleToC(c.m.pool.symString(s))

proc genType(c: var GeneratedCode; n: var Cursor; name = ""; isConst = false) =
  case n.typeKind
  of VoidT:
    atom(c, "void", name, isConst)
    skip n
  of IT:
    atomNumber(c, n, "NI", name, isConst)
  of UT:
    atomNumber(c, n, "NU", name, isConst)
  of FT:
    atomNumber(c, n, "NF", name, isConst)
  of BoolT:
    atomNumber(c, n, "NB8", name, isConst)
  of CT:
    atomNumber(c, n, "NC", name, isConst)
  of NoType:
    if n.kind == Symbol:
      atom(c, mangleSym(c, n.symId), name, isConst)
      inc n
    else:
      error c.m, "node is not a type: ", n
  of PtrT, AptrT:
    atomPointer(c, n, name, isConst)
  of FlexarrayT:
    n.into:
      genType c, n
      maybeAddName(c, name, isConst)
      c.add BracketLe
      c.add BracketRi
      while n.hasMore: skip n
  of ProctypeT:
    genProcType(c, n, name, isConst)
  of VarargsT:
    c.add "..."
  of ParamsT, UnionT, ObjectT, EnumT, ArrayT:
    error c.m, "nominal type not allowed here: ", n

proc fieldName(c: var GeneratedCode; s: SymId; ownerIsImported: bool): string =
  ## The C name of field `s` when it has no `importc`/`exportc` of its own.
  ## A field of an imported type keeps its Nim name (as in Nim 2), whether a
  ## header declares the struct or Nimony writes it. A field the hexer adds
  ## (the vtable `vt.00`) has no Nim name and is mangled like any other.
  result = if ownerIsImported: c.m.pool.symBasename(s) else: ""
  if result.len == 0:
    result = mangleToC(c.m.pool.symString(s))

proc mangleField(c: var GeneratedCode; s: SymId; pragmas: Cursor; skipDecl: var bool;
                 ownerIsImported = false): string =
  if pragmas.kind == TagLit:
    var p = pragmas
    result = ""
    p.into:
      while p.hasMore:
        case p.pragmaKind
        of ImportcP, ImportcppP:
          let litId = externName(s, p)
          result = c.m.pool.strings[litId] # but keep looping to detect HeaderP
        of ExportcP:
          let litId = externName(s, p)
          result = c.m.pool.strings[litId]
        of HeaderP, NodeclP:
          skipDecl = true
        else:
          discard
        skip p
    if result.len > 0: return result
  result = fieldName(c, s, ownerIsImported)

proc mangleDecl(c: var GeneratedCode; n, pragmas: Cursor; skipDecl: var bool;
                ownerIsImported = false): string =
  if n.kind == SymbolDef:
    result = mangleField(c, n.symId, pragmas, skipDecl, ownerIsImported)
  else:
    result = "InvalidFieldName"
    error c.m, "declaration must have a SymbolDef, but got: ", n

proc genObjectOrUnionBody(c: var GeneratedCode; n: var Cursor; isImported: bool) =
  ## `isImported`: the body is that of an `importc`/`importcpp` type, so its
  ## fields keep their Nim names (see `fieldName`).
  let kind = n.typeKind
  n.into:
    if kind == ObjectT:
      if n.kind == DotToken:
        inc n
      elif n.kind == Symbol:
        genType c, n, "Q"
        c.add Semicolon
      else:
        error c.m, "expected `Symbol` or `.` for inheritance but got: ", n

    while n.hasMore:
      case n.kind:
      of TagLit:
        if n.substructureKind == FldU:
          var decl = takeFieldDecl(n)
          var skipDecl = false
          let f = mangleDecl(c, decl.name, decl.pragmas, skipDecl, isImported)
          if not skipDecl:
            var bits = 0'i64
            genFieldPragmas c, decl.pragmas, bits
            genType c, decl.typ, f
            if bits > 0:
              c.add " : "
              c.add $bits
            c.add Semicolon
        elif n.typeKind == ObjectT:
          c.add AnonStruct
          c.add CurlyLe
          genObjectOrUnionBody(c, n, isImported)  # recurse; consumes the anon scope
          c.add CurlyRi
          c.add Semicolon
        elif n.typeKind == UnionT:
          c.add AnonUnion
          c.add CurlyLe
          genObjectOrUnionBody(c, n, isImported)
          c.add CurlyRi
          c.add Semicolon
        elif isUnionBranch(n):
          # A discriminated-union branch. C has no variant concept, so the
          # `(ranges ...)` are ignored and only the payload is emitted - the
          # same anonymous struct this branch produced before the branches
          # were tagged. A field-less branch emits nothing, as before.
          let b = asUnionBranch(n)
          if b.body.typeKind == ObjectT:
            var body = b.body
            c.add AnonStruct
            c.add CurlyLe
            genObjectOrUnionBody(c, body, isImported)
            c.add CurlyRi
            c.add Semicolon
          skip n
        else:
          error c.m, "expected `fld` but got: ", n
          skip n
      else:
        error c.m, "expected `fld` but got: ", n
        inc n

proc genEnumDecl(c: var GeneratedCode; n: var Cursor; name: string) =
  # (efld SymbolDef Expr)
  # EnumDecl ::= (enum Type EnumFieldDecl+)
  n.into:
    c.add TypedefKeyword
    let baseType = n
    c.genType n
    c.add Space
    c.add name
    c.add Semicolon
    c.add NewLine

    while n.hasMore:
      if n.substructureKind == EfldU:
        n.into:
          if n.kind == SymbolDef:
            let enumFieldName = mangleToC(c.m.pool.symString(n.symId))
            inc n
            c.add "#define "
            c.add enumFieldName
            c.add Space
            c.add ParLe
            c.add ParLe
            var base = baseType
            c.genType base
            c.add ParRi
            case n.kind
            of IntLit:
              c.genIntLit intVal(n)
              inc n
            of UIntLit:
              c.genUIntLit uintVal(n)
              inc n
            else:
              error c.m, "expected `Number` but got: ", n
            c.add ParRi
            c.add NewLine
          else:
            error c.m, "expected `SymbolDef` but got: ", n
          while n.hasMore: skip n
      else:
        error c.m, "expected `efld` but got: ", n
        skip n  # avoid infinite loop on unexpected input

proc parseTypePragmas(c: var GeneratedCode; n: Cursor): set[LengPragma] =
  result = {}
  var n = n
  if n.substructureKind == PragmasU:
    n.loopInto:
      let pk = n.pragmaKind
      case pk
      of PackedP, ImportcP, ImportcppP, NodeclP:
        result.incl pk
        skip n
      of HeaderP:
        n.into:
          if n.kind != StrLit:
            error c.m, "expected string literal in header pragma but got: ", n
          else:
            inclHeader(c, n.litId)
            inc n
          while n.hasMore: skip n
      of ExportcP:
        skip n
      else:
        error c.m, "got unexpected type pragma: ", n
  elif n.kind != DotToken:
    error c.m, "expected type pragmas but got: ", n

proc generateTypes(c: var GeneratedCode; o: TypeOrder) =
  for (d, declKeyword) in o.forwardedDecls.s:
    var n = d
    let decl = takeTypeDecl(n)
    var skipDecl = false
    let s = mangleDecl(c, decl.name, decl.pragmas, skipDecl)
    if not skipDecl:
      c.add declKeyword
      c.add s
      c.add Space
      c.add s
      c.add Semicolon
    else:
      # do not miss a `.header` pragma:
      discard parseTypePragmas(c, decl.pragmas)

  for (d, declKeyword) in o.ordered.s:
    var n = d
    var decl = takeTypeDecl(n)
    if not c.generatedTypes.containsOrIncl(decl.name.symId):
      var skipDecl = false
      let s = mangleDecl(c, decl.name, decl.pragmas, skipDecl)
      if skipDecl:
        # do not miss a `.header` pragma:
        discard parseTypePragmas(c, decl.pragmas)
        continue
      case decl.body.typeKind
      of ArrayT:
        c.add declKeyword
        c.add s
        c.add CurlyLe
        var n = decl.body.firstSon
        genType c, n, "a"
        c.add BracketLe
        case n.kind
        of IntLit: c.genIntLit intVal(n)
        of UIntLit: c.genUIntLit uintVal(n)
        else: error c.m, "array size must be an int literal, but got: ", n
        c.add BracketRi
        c.add Semicolon
        c.add CurlyRi
        c.add s
        c.add Semicolon
      of EnumT:
        genEnumDecl c, decl.body, s
      of ProctypeT:
        c.add TypedefKeyword
        genType c, decl.body, s
        c.add Semicolon
      else:
        let prag = parseTypePragmas(c, decl.pragmas)
        c.add declKeyword
        if PackedP in prag:
          # `alignas` is in C23 standard but `alignas(1)` doesn't reduce minimum alignment and
          # work like `packed` attribute.
          # `[[gnu::packed]]` is not supported by MSVC and old GCC/Clang.
          # `#pragma pack(push, 1)` is supported by GCC, Clang and MSVC, but a not in C standard
          # and `aligned (x)` attribute in struct fields are ignored.
          # `__attribute__ ((__packed__))` is not supported by MSVC.
          c.add "__attribute__ ((__packed__)) "
        c.add s
        c.add CurlyLe
        # XXX generate attributes and pragmas here
        c.genObjectOrUnionBody decl.body, {ImportcP, ImportcppP} * prag != {}
        c.add CurlyRi
        c.add s
        c.add Semicolon
