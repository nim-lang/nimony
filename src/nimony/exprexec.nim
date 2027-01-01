#       Nimony
# (c) Copyright 2024 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

## Can run arbitrary expressions at compile-time by using `selfExec`.

include ".." / lib / nifprelude
include ".." / lib / compat2
import ".." / lib / nifchecksums
from std / os import `/`
import std / [assertions, sets, tables, hashes, syncio]
import ".." / models / tags
import nimony_model, decls, programs, xints, semdata, renderer, builtintypes, typeprops,
  typenav, typekeys, expreval, semos, derefs, sembasics
import ".." / lib / symparser

const
  ParamSymName = "`dest.0" # unspellable: the program is re-checked from
                           # idents beside the user's declarations
  WriteNifAlias = "`writenif" # unspellable alias of `std/writenif`; the
                              # program calls its routines through it

when false:
  proc addSubtreeAndSyms(result: var TokenBuf; c: Cursor; stack: var seq[SymId]) =
    assert c.hasMore, "cursor at end?"
    if not c.isTagLit:
      # atom:
      result.add c.load
    else:
      var c = c
      var nested = 0
      while true:
        let item = c.load
        result.addSubtree item
        if not item.hasMore:
          dec nested
          if nested == 0: break
        elif item.isTagLit: inc nested
        elif item.isSymbol: stack.add item.symId
        inc c

type
  GenProcRequest = object
    sym: SymId
    typ: TypeCursor

  SynthesizeSerializerCtx = object
    dest: TokenBuf
    info: NifLineInfo
    routineKind: SymKind
    hookNames: Table[string, int]
    thisModuleSuffix, newModuleSuffix: string
    bits: int
    structuralTypeToProc: Table[string, SymId]
    requests: seq[GenProcRequest]
    usedModules: HashSet[string]
    errorMsg: string
    indexVars: int           # counter for `newIndexVar`
    semCtx: ptr SemContext   # used to resolve `InvokeT` types via sem's
                             # `instantiateType` (kept as a ptr so this
                             # struct stays trivially-copyable; the SemContext
                             # outlives `executeExpr`'s whole call).

proc skipFieldSym(n: var Cursor) =
  ## Skips the field a `dot` or a constructor's `kv` names. A field is numbered
  ## within its type (`makeFieldSym`), so its symbol can also be the one of an
  ## unrelated local: it must not be looked up.
  if n.isSymbol and pool.symIsLocal(n.symId): inc n

proc collectSyms(n: var Cursor; stack: var seq[SymId]) =
  ## Collects every `Symbol` in the subtree at `n` but the field names,
  ## advancing `n` past it.
  if not n.isTagLit:
    # atom:
    if n.isSymbol: stack.add n.symId
    inc n
  else:
    let ek = n.exprKind
    n.into:
      if ek in {DotX, DdotX}:
        collectSyms(n, stack)
        skipFieldSym n
      while n.hasMore:
        if ek in {OconstrX, NewobjX} and n.substructureKind == KvU:
          n.into:
            skipFieldSym n
            while n.hasMore: collectSyms(n, stack)
        else:
          collectSyms(n, stack)

proc instantiationTypevars(sym: SymId): Cursor =
  ## Returns the instantiated proc/type decl's `typevars` slot if `sym`
  ## is a generic instance (typevars is an `InvokeT` recording the origin
  ## and the type args). Returns `default(Cursor)` otherwise. Procs use
  ## counter-based names that don't match `symIsInstantiation`, so this
  ## decl-based check is the reliable cross-kind detector.
  result = default(Cursor)
  let res = tryLoadSym(sym)
  if res.status == LacksNothing:
    let decl = res.decl
    if isRoutine(decl.symKind):
      let tv = asRoutine(decl).typevars
      if tv.typeKind == InvokeT:
        result = tv
    elif decl.symKind == TypeY:
      let tv = asTypeDecl(decl).typevars
      if tv.typeKind == InvokeT:
        result = tv

proc emitSymAsIdent(buf: var TokenBuf; sym: SymId; info: NifLineInfo;
                    thisMod: string)

proc emitTreeAsIdents(buf: var TokenBuf; n: var Cursor; thisMod: string) =
  ## Copies the subtree at `n`, rewriting every `Symbol` to an ident (or
  ## `(at ...)` form for instantiations) via `emitSymAsIdent`.
  case n.kind
  of Symbol:
    emitSymAsIdent(buf, n.symId, n.info, thisMod)
    inc n
  of TagLit:
    buf.addParLe(n.cursorTagId, n.info)
    n.into:
      while n.hasMore:
        emitTreeAsIdents(buf, n, thisMod)
    buf.addParRi()
  else:
    buf.addSubtree n
    inc n

proc emitSymAsIdent(buf: var TokenBuf; sym: SymId; info: NifLineInfo;
                    thisMod: string) =
  ## Strip an instantiated/non-instantiated Symbol to its basename Ident.
  ## For an instantiated Symbol, also emit the surrounding `(at <basename>
  ## <typeArgs>)` so the sub-compile can re-instantiate from the generic
  ## origin. The type args themselves may contain instantiated Symbols;
  ## those are rewritten recursively (an arg subtree is walked and each
  ## Symbol inside passes through this same path).
  ##
  ## *Foreign type Symbols* are kept verbatim as Symbol tokens — Symbol
  ## references in NIF resolve via direct pool lookup in the sub-compile
  ## (no ident-name resolution, so no visibility check). That lets the
  ## generated serializer reference private types from other modules
  ## (e.g. `HashEntry` in `std/tables`) without those libraries needing
  ## to re-export them just for the const-eval machinery.
  ##
  ## `std/writenif`'s symbols are the program's own calls into its reporting
  ## routines, plain non-generic procs: they become idents without a look at
  ## their declarations, as the program's build is what builds that module
  ## (it is an import, see `semos.runEval`) and it may not exist yet. They
  ## are qualified with the module's unspellable alias, so a routine of the
  ## user's with the same name cannot take the call.
  if pool.symModule(sym) == writeNifModuleSuffix:
    buf.addParLe(DotX, info)
    buf.addIdent(WriteNifAlias, info)
    buf.addIdent(pool.strings.getOrIncl(pool.symBasename(sym)), info)
    buf.addParRi()
    return
  let typevars = instantiationTypevars(sym)
  if not cursorIsNil(typevars):
    buf.addParLe(AtX, info)
    var tv = typevars
    tv.into: # past `invok` tag
      # Origin sym → recurse (it may also be instantiated, e.g. nested generics).
      emitSymAsIdent(buf, tv.symId, info, thisMod)
      inc tv
      # Type args: each arg is a subtree (may contain Symbols).
      while tv.hasMore:
        var argCur = tv
        emitTreeAsIdents(buf, argCur, thisMod)
        skip tv
    buf.addParRi()
    return
  let owner = pool.symModule(sym)
  if owner.len > 0 and owner != thisMod:
    let res = tryLoadSym(sym)
    if res.status == LacksNothing and res.decl.symKind == TypeY:
      # Foreign type — keep as Symbol so visibility is bypassed.
      buf.addSymUse(sym, info)
      return
  var basename = pool.symBasename(sym)
  buf.addIdent(pool.strings.getOrIncl(basename), info)

proc rewriteTreeToIdents(newDest: var TokenBuf; n: var Cursor; thisMod: string) =
  case n.kind
  of Symbol:
    emitSymAsIdent(newDest, n.symId, n.info, thisMod)
    inc n
  of SymbolDef:
    # SymbolDefs only appear at decl sites; always strip to basename
    # so the sub-compile creates fresh decls via re-semchecking.
    var basename = pool.symBasename(n.symId)
    newDest.addIdent(pool.strings.getOrIncl(basename), n.info)
    inc n
  of TagLit:
    if n.exprKind in {OchoiceX, CchoiceX}:
      # eliminate the choice: keep only its first alternative, rewritten
      n.peekInto:
        if n.isSymbol:
          emitSymAsIdent(newDest, n.symId, n.info, thisMod)
        else:
          rewriteTreeToIdents(newDest, n, thisMod)
    elif n.exprKind in {DotX, DdotX}:
      # The sub-compile runs under a synthesized module suffix, so a private
      # field's access token can no longer name a module the check would
      # recognise. Replace it with `AlreadyChecked`: this access was validated
      # before serialization and must stay accepted. The token follows the
      # object and the field, so a string literal object (`"ab".f`) stays.
      newDest.addParLe(n.cursorTagId, n.info)
      n.into:
        rewriteTreeToIdents(newDest, n, thisMod)
        while n.hasMore:
          if n.isStringLit:
            newDest.addStrLit(AlreadyChecked, n.info)
            inc n
          else:
            rewriteTreeToIdents(newDest, n, thisMod)
      newDest.addParRi()
    else:
      newDest.addParLe(n.cursorTagId, n.info)
      n.into:
        while n.hasMore:
          rewriteTreeToIdents(newDest, n, thisMod)
      newDest.addParRi()
  else:
    newDest.addSubtree n
    inc n

proc rewriteSymsToIdents*(c: var SynthesizeSerializerCtx) =
  ## Convert all Symbols and SymbolDefs to Idents so that the semchecker can resolve them fresh.
  ## Also eliminates choice nodes (ochoice, cchoice) by turning them back to idents.
  ## For instantiated Symbols, emit `(at <basename> <typeArgs>)` so the
  ## sub-compile can re-instantiate (header-only stubs don't cross the
  ## boundary; the generic origin is in the imported scope).
  ## This allows the compiled code to go through the full nimony pipeline.
  var newDest = createTokenBuf(c.dest.len)
  var n = beginRead(c.dest)
  rewriteTreeToIdents(newDest, n, c.thisModuleSuffix)
  c.dest = ensureMove newDest

proc generateName(c: var SynthesizeSerializerCtx; key: string): string =
  result = "`toNif" & "_" & key
  var counter = addr c.hookNames.mgetOrPut(result, -1)
  counter[] += 1
  result.add '.'
  result.addInt counter[]
  result.add '.'
  result.add c.thisModuleSuffix # will later be rewired to use `c.newModuleSuffix`

proc genProcHeader(c: var SynthesizeSerializerCtx; dest: var TokenBuf; sym: SymId; typ: TypeCursor) =
  # Leaves the declaration open at the position of the body.
  dest.addParLe ProcS, c.info
  addSymDef dest, sym, c.info
  dest.addEmpty3 c.info # export marker, pattern, generics
  copyIntoKind dest, ParamsU, c.info:
    copyIntoKind dest, ParamY, c.info:
      addSymDef dest, pool.symId(ParamSymName), c.info
      dest.addEmpty2 c.info # export marker, pragmas
      copyTree dest, typ
      dest.addEmpty c.info # value
  dest.addEmpty() # void return type
  dest.addEmpty() # pragmas
  dest.addEmpty c.info # exc

proc requestProc(c: var SynthesizeSerializerCtx; t: TypeCursor): SymId =
  let key = mangle(t, Frontend, c.bits)
  result = c.structuralTypeToProc.getOrDefault(key)
  if result == SymId(0):
    let name = generateName(c, key)
    result = pool.symId(name)
    c.requests.add GenProcRequest(sym: result, typ: t)
    c.structuralTypeToProc[key] = result

    var header = createTokenBuf(30)
    genProcHeader(c, header, result, t)
    header.addEmpty() # body is empty
    header.addParRi() # close ProcS declaration
    programs.publish(result, header)

when not defined(nimony):
  proc unravel(c: var SynthesizeSerializerCtx; orig: TypeCursor; param: TokenBuf)
  proc entryPoint(c: var SynthesizeSerializerCtx; orig: TypeCursor; arg: Cursor)
  proc unravelPtrUarrayField(c: var SynthesizeSerializerCtx; fieldType: Cursor; param: TokenBuf)

proc genStringCall(c: var SynthesizeSerializerCtx; name, arg: string) =
  c.dest.copyIntoKind CallS, c.info:
    c.dest.addSymUse pool.symId(name & ".0." & writeNifModuleSuffix), c.info
    c.dest.addStrLit arg, c.info

proc genTypeCall(c: var SynthesizeSerializerCtx; t: TypeCursor) =
  ## Emits `t` as a raw atom. Like every atom it needs a leading space: a
  ## type that is just a symbol (`Dur.0.m`) would otherwise fuse with the
  ## tag in front of it, `(convDur.0.m …` (#2926).
  genStringCall(c, "writeNifRaw", " " & toString(t, false))

proc genParRiCall(c: var SynthesizeSerializerCtx) =
  c.dest.copyIntoKind CallS, c.info:
    c.dest.addSymUse pool.symId("writeNifParRi.0." & writeNifModuleSuffix), c.info

proc accessObjField(c: var SynthesizeSerializerCtx; obj: TokenBuf; name: Cursor; needsDeref: bool; depth = 0): TokenBuf =
  assert name.isSymbolDef
  let nameSym = name.symId
  result = createTokenBuf(4)
  copyIntoKind(result, DotX, c.info):
    if needsDeref:
      result.addParLe HderefX, c.info
    copyTree result, obj
    if needsDeref:
      result.addParRi()
    copyIntoSymUse result, nameSym, c.info
    result.addIntLit(depth, c.info)
    # trailing access-token: tells the dot-expression sem-check to bypass
    # field visibility so private fields can be read by the synthesized
    # serializer that runs in a separate sub-compile module.
    result.addStrLit "x", c.info

proc accessTupField(c: var SynthesizeSerializerCtx; tup: TokenBuf; idx: int): TokenBuf =
  result = createTokenBuf(4)
  copyIntoKind(result, TupatX, c.info):
    copyTree result, tup
    result.addIntLit(idx, c.info)

proc unravelObjField(c: var SynthesizeSerializerCtx; n: var Cursor; param: TokenBuf; needsDeref: bool; depth: int) =
  let r = takeLocal(n, SkipFinalParRi)
  assert r.kind in {FldY, GfldY}
  # create `paramA.field` because we need to do `paramA.field = paramB.field` etc.
  let fieldType = r.typ

  genStringCall(c, "writeNifParLe", "kv")
  genStringCall(c, "writeNifRaw", " ")
  genStringCall(c, "writeNifSymbol", pool.symString(r.name.symId))

  # ptr-to-nif special case: a `ptr UncheckedArray[T]` field can't be
  # serialised structurally — there's no pointer value that survives the
  # sub-compile boundary. Instead, dump the pointed-to data by iterating
  # the parent through `len`/`[]`, emitting an aconstr with type slot
  # `(ptr (uarray T))` which nifcgen hoists to a static.
  var isPtrUarray = false
  if fieldType.typeKind == PtrT:
    var inner = fieldType
    inc inner
    if inner.typeKind == UarrayT:
      isPtrUarray = true
  if isPtrUarray:
    unravelPtrUarrayField(c, fieldType, param)
  else:
    let a = accessObjField(c, param, r.name, needsDeref, depth = depth)
    entryPoint(c, fieldType, readonlyCursorAt(a, 0))
  if depth > 0:
    genStringCall(c, "writeNifRaw", " " & $depth)
  genParRiCall c

proc unravelObjFields(c: var SynthesizeSerializerCtx; n: var Cursor; param: TokenBuf; needsDeref: bool; depth: int) =
  while n.hasMore:
    case n.substructureKind
    of CaseU:
      let info = n.info
      n.into:
        var selector = n
        unravelObjField c, selector, param, needsDeref, depth

        var selectorField = takeLocal(n, SkipFinalParRi)
        let sel = accessObjField(c, param, selectorField.name, needsDeref)

        # A sum type's branch fields are guarded; the `case` on the
        # discriminator above already guards each access:
        # `{.cast(uncheckedAccess).}: case ...`
        c.dest.addParLe PragmaxS, info
        c.dest.copyIntoKind PragmasU, info:
          c.dest.copyIntoKind CastP, info:
            c.dest.addDotToken()
            c.dest.addIdent "uncheckedAccess", info
        c.dest.addParLe StmtsS, info
        c.dest.addParLe CaseU, info
        c.dest.add sel

        while n.hasMore:
          case n.substructureKind
          of OfU:
            copyInto c.dest, n:
              c.dest.takeTree(n)
              assert n.stmtKind == StmtsS
              copyInto c.dest, n:
                unravelObjFields c, n, param, needsDeref, depth
          of ElseU:
            copyInto c.dest, n:
              assert n.stmtKind == StmtsS
              copyInto c.dest, n:
                unravelObjFields c, n, param, needsDeref, depth
          else:
            error "expected `of` or `else` inside `case`"

      c.dest.addParRi() # end of case
      c.dest.addParRi() # stmts
      c.dest.addParRi() # pragmax

    of FldU, GfldU:
      unravelObjField c, n, param, needsDeref, depth
    of NilU:
      skip n
    else:
      error "illformed AST inside object: ", n


proc unravelObjAndParents(c: var SynthesizeSerializerCtx; obj: Cursor; param: TokenBuf; needsDeref: bool; depth: int) =
  ## The fields of `obj`, after those of its ancestors. They stay flat, an
  ## inherited field's `kv` carrying its depth, as in sem's object constructors.
  var n = sub(obj) # bound the field walk; `n` is a copy
  if not n.isDotToken:
    var parent = n
    if parent.typeKind in {RefT, PtrT}:
      inc parent
    unravelObjAndParents c, toTypeImpl(parent), param, needsDeref, depth+1
  skip n # inheritance is gone
  unravelObjFields c, n, param, needsDeref, depth

proc unravelObj(c: var SynthesizeSerializerCtx; orig: Cursor; param: TokenBuf) =
  genStringCall(c, "writeNifParLe", "oconstr")
  # we simply generate the type as a raw string:
  genTypeCall(c, orig)

  var n = orig
  let needsDeref = n.typeKind in {RefT, PtrT}
  if n.typeKind in {RefT, PtrT}:
    inc n
  assert n.typeKind == ObjectT
  unravelObjAndParents c, n, param, needsDeref, 0
  genParRiCall c

proc unravelTuple(c: var SynthesizeSerializerCtx;
                  orig: Cursor; param: TokenBuf) =
  assert orig.typeKind == TupleT
  genStringCall(c, "writeNifParLe", "tupconstr")
  # we simply generate the type as a raw string:
  genTypeCall(c, orig)

  var n = orig
  var idx = 0
  n.into:  # (tuple …)
    while n.hasMore:
      let fieldType = getTupleFieldType(n)
      skip n

      let a = accessTupField(c, param, idx)
      unravel c, fieldType, a
      inc idx
  genParRiCall c


proc accessArrayAt(c: var SynthesizeSerializerCtx; arr: TokenBuf; indexVar: SymId;
                   first: xint): TokenBuf =
  ## `indexVar` counts from 0, the array's index type from `first`.
  result = createTokenBuf(4)
  copyIntoKind result, ArratX, c.info:
    copyTree result, arr
    var err = false
    let f = asSigned(first, err)
    if err: c.errorMsg = "unsupported array index type for compile-time evaluation"
    copyIntoKind result, AddX, c.info:
      copyIntoKind result, IntT, c.info:
        result.addIntLit(c.bits, c.info)
      copyIntoSymUse result, indexVar, c.info
      result.addIntLit(f, c.info)

proc indexVarLowerThanArrayLen(c: var SynthesizeSerializerCtx; indexVar: SymId; arrayLen: xint) =
  copyIntoKind c.dest, LtX, c.info:
    copyIntoKind c.dest, IntT, c.info:
      c.dest.addIntLit(c.bits, c.info)
    copyIntoSymUse c.dest, indexVar, c.info
    var err = false
    let alen = asSigned(arrayLen, err)
    # the index is an `int`: no `int` holds the bound of a set of `int64`, say
    if err: c.errorMsg = "unsupported type for compile-time evaluation"
    c.dest.addIntLit(alen, c.info)

proc addIntType(c: var SynthesizeSerializerCtx) =
  copyIntoKind c.dest, IntT, c.info:
    c.dest.addIntLit(c.bits, c.info)

proc incIndexVar(c: var SynthesizeSerializerCtx; indexVar: SymId) =
  copyIntoKind c.dest, AsgnS, c.info:
    copyIntoSymUse c.dest, indexVar, c.info
    copyIntoKind c.dest, AddX, c.info:
      addIntType c
      copyIntoSymUse c.dest, indexVar, c.info
      c.dest.addIntLit(+1, c.info)

proc newIndexVar(c: var SynthesizeSerializerCtx): SymId =
  ## A fresh index variable for one serializer loop. The program is
  ## re-checked from idents (`rewriteSymsToIdents`), so the loops of one
  ## routine, nested (an array of arrays) or in sequence (a tuple of
  ## arrays), must differ by basename, not only by symbol.
  result = pool.symId("`idx" & $c.indexVars & ".0")
  inc c.indexVars

proc declareIndexVar(c: var SynthesizeSerializerCtx; indexVar: SymId; start = 0'i64) =
  copyIntoKind c.dest, VarY, c.info:
    addSymDef c.dest, indexVar, c.info
    c.dest.addEmpty2 c.info # not exported, no pragmas
    addIntType c
    c.dest.addIntLit(start, c.info)

proc unravelArray(c: var SynthesizeSerializerCtx;
                  orig: Cursor; param: TokenBuf) =
  assert orig.typeKind == ArrayT
  let arrayLen = getArrayLen(orig)
  var n = orig
  inc n
  let baseType = n
  skip n
  let first = firstOrd(c.semCtx[], n)

  let indexVar = newIndexVar(c)
  declareIndexVar c, indexVar

  genStringCall(c, "writeNifParLe", "aconstr")
  # we simply generate the type as a raw string:
  genTypeCall(c, orig)

  copyIntoKind c.dest, WhileS, c.info:
    indexVarLowerThanArrayLen c, indexVar, arrayLen
    copyIntoKind c.dest, StmtsS, c.info:
      let a = accessArrayAt(c, param, indexVar, first)
      unravel c, baseType, a

      incIndexVar c, indexVar
  genParRiCall c

proc unravelPtrUarrayField(c: var SynthesizeSerializerCtx;
                            fieldType: Cursor; param: TokenBuf) =
  ## ptr-to-nif for a `ptr UncheckedArray[T]` field. Emits runtime code
  ## that writes `(addr (aconstr (uarray T) e1 ... eN))` to NIF — the
  ## aconstr is the inline array data and `addr` lifts it to a pointer,
  ## matching how `addr` of a literal would compose naturally. The
  ## length comes from `len(param)` and elements from `param[i]` at
  ## runtime; both must resolve in the sub-compile (true for seq and
  ## string). Hexer's nifcgen pass hoists the aconstr to an anon
  ## module-level static and rewrites `addr` to point at it.
  var ft = fieldType
  inc ft # past ptr tag
  assert ft.typeKind == UarrayT
  let uarrayType = ft # (uarray T) — used as the aconstr's type slot
  inc ft # past uarray tag
  let baseType = ft

  let indexVar = newIndexVar(c)
  declareIndexVar c, indexVar

  genStringCall(c, "writeNifParLe", "addr")
  genStringCall(c, "writeNifParLe", "aconstr")
  genTypeCall(c, uarrayType)

  copyIntoKind c.dest, WhileS, c.info:
    # while idx < len(param):
    copyIntoKind c.dest, LtX, c.info:
      addIntType c
      copyIntoSymUse c.dest, indexVar, c.info
      copyIntoKind c.dest, CallS, c.info:
        c.dest.addIdent "len", c.info
        c.dest.add param
    copyIntoKind c.dest, StmtsS, c.info:
      # entryPoint(baseType, param[idx]) — emitted as `(call [] param idx)`
      # so the sub-compile resolves it against the user-defined `[]`
      # overload. Using `(arrat …)` would only work for raw arrays, not
      # for objects (seq, string, …) that route subscript through `[]`.
      var elemAccess = createTokenBuf(8)
      copyIntoKind elemAccess, CallS, c.info:
        elemAccess.addIdent "[]", c.info
        copyTree elemAccess, param
        copyIntoSymUse elemAccess, indexVar, c.info
      entryPoint(c, baseType, readonlyCursorAt(elemAccess, 0))
      incIndexVar c, indexVar

  genParRiCall c # close aconstr
  genParRiCall c # close addr

proc unravelSet(c: var SynthesizeSerializerCtx; orig: TypeCursor; param: TokenBuf) =
  assert orig.typeKind == SetT
  let baseType = orig.childCursor
  # the base type's values `first .. last`: the bitset's other bits are
  # never set and are no values of the base type
  let first = firstOrd(c.semCtx[], baseType)
  let maxValue = lastOrd(c.semCtx[], baseType) + createXint(1'i64)
  genStringCall(c, "writeNifParLe", "setconstr")
  genTypeCall(c, orig)

  let indexVar = newIndexVar(c)
  var err = false
  declareIndexVar c, indexVar, asSigned(first, err)
  # the element is our int indexVar, converted back to the set's base type
  var indexVarAsBuf = createTokenBuf(4)
  copyIntoKind indexVarAsBuf, ConvX, c.info:
    indexVarAsBuf.addSubtree baseType
    indexVarAsBuf.addSymUse indexVar, c.info

  copyIntoKind c.dest, WhileS, c.info:
    indexVarLowerThanArrayLen c, indexVar, maxValue
    copyIntoKind c.dest, StmtsS, c.info:
      copyIntoKind c.dest, IfS, c.info:
        copyIntoKind c.dest, ElifU, c.info:
          copyIntoKind c.dest, InsetX, c.info:
            c.dest.addSubtree orig
            c.dest.add param # param is the set, so it comes first
            c.dest.add indexVarAsBuf
          copyIntoKind c.dest, StmtsS, c.info:
           unravel c, baseType, indexVarAsBuf

      incIndexVar c, indexVar
  genParRiCall c

proc unravelEnum(c: var SynthesizeSerializerCtx; orig: TypeCursor; param: TokenBuf) =
  c.dest.addParLe CaseS, c.info
  c.dest.add param
  var enumDecl = orig
  enumDecl.into:  # (enum baseType field1 field2 …)
    skip enumDecl, SkipType  # base type
    if orig.typeKind == AnumT:
      skip enumDecl  # owner object type sym (or dot)
    while enumDecl.hasMore:
      let enumDeclInfo = enumDecl.info
      c.dest.copyIntoKind OfU, enumDeclInfo:
        c.dest.copyIntoKind RangesU, enumDeclInfo:
          let enumField = takeLocal(enumDecl, SkipFinalParRi)
          let esym = enumField.name.symId
          c.dest.addSymUse esym, enumDeclInfo
        c.dest.copyIntoKind StmtsS, enumDeclInfo:
          genStringCall(c, "writeNifSymbol", pool.symString(esym))
  c.dest.addParRi() # case

proc primitiveCall(c: var SynthesizeSerializerCtx; name: string; arg: Cursor) =
  c.dest.copyIntoKind CallS, c.info:
    c.dest.addSymUse pool.symId(name & ".0." & writeNifModuleSuffix), c.info
    c.dest.addSubtree arg

proc entryPoint(c: var SynthesizeSerializerCtx; orig: TypeCursor; arg: Cursor) =
  if isStringType(orig):
    primitiveCall(c, "writeNifStr", arg)
    return
  elif orig.typeKind == CstringT:
    primitiveCall(c, "writeNifCstr", arg)
    return

  let typ = toTypeImpl orig
  case typ.typeKind
  of DistinctT, RangetypeT:
    # do not lose the type:
    genStringCall(c, "writeNifParLe", "conv")
    # we simply generate the type as a raw string:
    genTypeCall(c, orig)
    let baseType = typ.childCursor
    if typ.typeKind == DistinctT:
      # the serializers only accept the base type and a distinct type does
      # not convert to it implicitly, so unwrap `arg` (#2926):
      var baseArg = createTokenBuf(8)
      copyIntoKind baseArg, ConvX, c.info:
        baseArg.addSubtree baseType
        baseArg.addSubtree arg
      entryPoint(c, baseType, readonlyCursorAt(baseArg, 0))
    else:
      # a range converts to its base type implicitly
      entryPoint(c, baseType, arg)
    genParRiCall c
  of IT:
    primitiveCall(c, "writeNifInt", arg)
  of UT:
    primitiveCall(c, "writeNifUInt", arg)
  of CT:
    primitiveCall(c, "writeNifChar", arg)
  of FloatT:
    primitiveCall(c, "writeNifFloat", arg)
  of BoolT:
    primitiveCall(c, "writeNifBool", arg)
  else:
    let procId = requestProc(c, orig)
    c.dest.copyIntoKind CallS, c.info:
      c.dest.addSymUse procId, c.info
      c.dest.addSubtree arg

proc unravel(c: var SynthesizeSerializerCtx; orig: TypeCursor; param: TokenBuf) =
  if isSomeStringType(orig):
    entryPoint(c, orig, readonlyCursorAt(param, 0))
    return

  var typ = toTypeImpl orig
  # `(invok Base arg1 arg2 …)` — generic instantiation. Resolve via sem's
  # own `instantiateType` callback, which substitutes typevars and
  # canonicalises the result. Routing through sem keeps the substitution
  # rule in one place (rather than re-implementing it here).
  var instBuf: TokenBuf
  if typ.typeKind == InvokeT and c.semCtx != nil and
      c.semCtx.semInstantiateType != nil:
    # `(invok Base arg1 arg2 …)` → ask sem to resolve it. `semLocalType`
    # (inside `instantiateType`) routes through the eager-instantiation
    # path in `semtypes.semInvoke`, producing a fresh Symbol that points
    # at the materialised object/tuple body. We then `toTypeImpl` to
    # follow that Symbol to the body for the walk below.
    let emptyBindings = initTable[SymId, Cursor]()
    let inst = c.semCtx.semInstantiateType(c.semCtx[], typ, emptyBindings)
    instBuf = createTokenBuf(8)
    instBuf.addSubtree inst
    typ = toTypeImpl(beginRead(instBuf))
  case typ.typeKind
  of ObjectT:
    if orig.isSymbol and hasRtti(orig.symId):
      c.routineKind = MethodY
    unravelObj c, typ, param
  of TupleT:
    unravelTuple c, typ, param
  of ArrayT:
    unravelArray c, typ, param
  of IT, UT, FT, CT, BoolT, DistinctT, RangetypeT:
    entryPoint(c, typ, readonlyCursorAt(param, 0))
  of EnumT, OnumT, AnumT:
    unravelEnum c, typ, param
  of SetT:
    unravelSet c, typ, param
  of NoType, ErrT, AtT, AndT, OrT, NotT, ProcT, FuncT, IteratorT, ConverterT, MethodT, MacroT, TemplateT,
     ProctypeT,  VoidT, PtrT, VarargsT, StaticT,
     RefT, MutT, OutT, LentT, SinkT, OwnedT, NiltT, ConceptT, ItertypeT, UarrayT, AutoT,
     SymkindT, TypekindT, TypedescT, UntypedT, TypedT, CstringT, PointerT, OrdinalT,
     ClosureTupleT, PluginCallT:
    c.errorMsg = "unsupported type for compile-time evaluation: " & asNimCode(orig)

proc genProcDecl(c: var SynthesizeSerializerCtx; sym: SymId; typ: TypeCursor) =
  let paramA = pool.symId(ParamSymName)
  var paramTreeA = createTokenBuf(4)
  copyIntoSymUse paramTreeA, paramA, c.info

  let procStart = c.dest.len
  var headerBuf = move c.dest
  genProcHeader(c, headerBuf, sym, typ)
  c.dest = move headerBuf

  copyIntoKind(c.dest, StmtsS, c.info):
    let beforeUnravel = c.dest.len
    unravel(c, typ, paramTreeA)
    if c.dest.len == beforeUnravel:
      # `unravel`'s unsupported-type case sets `c.errorMsg` instead of
      # emitting anything; `executeExpr` propagates that to the caller
      # as a proper error message. Anything *else* getting us here is a
      # real bug — assert only when `errorMsg` is still empty so the
      # user-facing error path stays unblocked.
      assert c.errorMsg.len > 0, "empty serializer created"

  c.dest.addParRi() # close ProcS declaration
  # tell vtables.nim we need dynamic binding here:
  if c.routineKind == MethodY:
    var mtok = c.dest[procStart]
    setTag(mtok, TagId(MethodS))
    c.dest[procStart] = mtok
proc genMissingProcs*(c: var SynthesizeSerializerCtx) =
  # remember that genProcDecl does mutate c.requests so be robust against that:
  while c.requests.len > 0:
    let reqs = move(c.requests)
    for i in 0 ..< reqs.len:
      c.routineKind = ProcY
      genProcDecl(c, reqs[i].sym, reqs[i].typ)

proc collectSymDefsAux(n: var Cursor; defs: var HashSet[SymId]) =
  if n.isTagLit:
    let isField = n.symKind in {FldY, GfldY}
    n.into:
      if isField: skip n # no local, though it can share a local's symbol
      while n.hasMore: collectSymDefsAux(n, defs)
  else:
    if n.isSymbolDef: defs.incl n.symId
    inc n

proc collectSymDefs(n: Cursor; defs: var HashSet[SymId]) =
  ## Walks `n` and records every `SymbolDef` token. Used by
  ## `collectUsedSymsFromExpr` to avoid pulling in top-level decls for
  ## symbols that are actually defined inline in the expression itself
  ## (local `var`s, nested procs, etc.).
  var n = n
  collectSymDefsAux(n, defs)

proc collectTopLevelIdents(s: var SemContext; n: var Cursor; stack: var seq[SymId]) =
  ## A same-module routine whose body is still unchecked (consts are
  ## evaluated during the signature phase) refers to its callees by
  ## `Ident`. Resolve those against the module's top-level scope.
  if not n.isTagLit:
    if n.isIdent:
      for sym in topLevelSyms(s, n.strId): stack.add sym
    inc n
  else:
    n.loopInto:
      collectTopLevelIdents(s, n, stack)

proc emitUsedDecls(c: var SynthesizeSerializerCtx; s: var SemContext; stack: var seq[SymId];
                   handledSyms, inlineDefs: var HashSet[SymId]) =
  ## Emits the decls of the symbols in `stack` in dependency order: a decl's
  ## own dependencies are emitted before it, because the sub-compile
  ## semchecks the decls top-down (`newCamera` must follow `normalize`).
  while stack.len > 0:
    let sym = stack.pop()
    if sym in inlineDefs: continue
    if not handledSyms.containsOrIncl(sym):
      let typevars = instantiationTypevars(sym)
      if not cursorIsNil(typevars):
        # Re-instantiation needs the generic origin and its type arguments
        var deps = newSeq[SymId]()
        var tv = typevars
        collectSyms(tv, deps)
        emitUsedDecls(c, s, deps, handledSyms, inlineDefs)
        continue
      if pool.symIsInstantiation(sym):
        # Instantiated generic procs/types don't cross sub-compile
        # boundaries — they're stored header-only here. After
        # `rewriteSymsToIdents` the call becomes an ident lookup; the
        # sub-compile finds the generic original in its imported scopes
        # and re-instantiates on its own. Inlining the header-only stub
        # would miscompile (e.g. an instantiated `@` with empty body
        # returns garbage and the loop iterates billions of times).
        continue
      let res = tryLoadSym(sym)
      if res.status == LacksNothing and s.inGenericDefinition == 0 and res.decl.symKind in
          {GvarY, GletY, TvarY, TletY, VarY, LetY, CursorY, ParamY, ResultY}:
        c.errorMsg = "cannot evaluate at compile time: " & pool.symBasename(sym) # run-time value only
        continue
      let owner = pool.symModule(sym)
      if owner == c.thisModuleSuffix:
        # A field / enum field resolves to a symbol of its own, but its decl
        # is a part of the type's, which travels with the type. An enum field
        # can be used without its type (`(block: eb)`): push the enum, which
        # it names as its own type.
        if res.status == LacksNothing and res.decl.symKind == EfldY:
          let typ = asLocal(res.decl).typ
          if typ.kind == Symbol: stack.add typ.symId
        # A module is imported by the sub-compile, never declared (an ident
        # `system` also finds the module).
        elif res.status == LacksNothing and res.decl.symKind notin {FldY, ModuleY}:
          var deps = newSeq[SymId]()
          collectSymDefs(res.decl, inlineDefs)
          var d = res.decl
          collectSyms(d, deps)
          d = res.decl
          collectTopLevelIdents(s, d, deps)
          emitUsedDecls(c, s, deps, handledSyms, inlineDefs)
          c.dest.addSubtree res.decl
      elif owner.len > 0:
        c.usedModules.incl(s.g.config.nifcachePath / owner)

proc collectUsedSymsFromExpr(c: var SynthesizeSerializerCtx; s: var SemContext; expr: Cursor) =
  ## Like `collectUsedSyms` but seeded from the symbols referenced *in the
  ## expression itself* rather than a routine. Used by `executeExpr` to set
  ## up the sub-compile when the const initializer is e.g. a `block:` rather
  ## than a call. Symbols defined inline by the expression (local vars,
  ## nested procs) are skipped — they would otherwise be re-emitted as
  ## top-level decls and clash with their inline definitions.
  var stack = newSeq[SymId]()
  var handledSyms = initHashSet[SymId]()
  var inlineDefs = initHashSet[SymId]()
  collectSymDefs(expr, inlineDefs)
  var e = expr
  collectSyms(e, stack)
  c.usedModules.incl(s.g.config.nifcachePath / SystemModuleSuffix)
  emitUsedDecls(c, s, stack, handledSyms, inlineDefs)

proc executeExpr*(s: var SemContext; expr: Cursor; expectedType: TypeCursor;
                  dest: var TokenBuf; info: NifLineInfo): string {.nimcall.} =
  ## Sub-compile and run an arbitrary expression (typically a `block:` whose
  ## body is too complex for `expreval.eval` — local `var`s, nested procs,
  ## `for` loops, etc.). The result is serialised to NIF in `dest` using the
  ## same `entryPoint` machinery that `executeCall` uses.
  var c = SynthesizeSerializerCtx(dest: createTokenBuf(150), info: info,
    routineKind: ProcY, bits: s.g.config.bits, errorMsg: "",
    thisModuleSuffix: s.thisModuleSuffix,
    newModuleSuffix: s.thisModuleSuffix.substr(0, 2) &
      computeChecksum(mangle(expr, Frontend, s.g.config.bits)),
    semCtx: addr s)

  c.dest.addParLe StmtsS, info

  c.dest.copyIntoKind ImportS, info:
    c.dest.copyIntoKind InfixX, info: # std/writenif as `writenif
      c.dest.addIdent "as", info
      c.dest.copyIntoKind InfixX, info:
        c.dest.addIdent "/", info
        c.dest.addIdent "std", info
        c.dest.addIdent "writenif", info
      c.dest.addIdent WriteNifAlias, info

  if s.importSnippets.len > 0:
    # buffer-level `add` keeps the seals intact; a token-by-token `add`
    # loop would push open tags whose closes are elided under vpr:
    c.dest.add s.importSnippets

  c.dest.copyIntoKind CallS, info:
    c.dest.addSymUse pool.symId("setup.0." & writeNifModuleSuffix), info
    c.dest.addStrLit toAbsolutePath(evalOutputFile(evalCacheDir(s), c.newModuleSuffix)), info

  var retTypeBuf = createTokenBuf(4)
  if cursorIsNil(expectedType):
    retTypeBuf.addSubtree s.types.autoType
  else:
    retTypeBuf.addSubtree expectedType
  var retType = cursorAt(retTypeBuf, 0)

  c.dest.copyIntoKind StmtsS, info:
    collectUsedSymsFromExpr c, s, expr
    if isVoidType(retType):
      c.dest.addSubtree expr
    else:
      # Const-eval snippets may call `.raises` stdlib (e.g. `readFile`). A
      # catch-all `except` arm gives the body `CanRaise` in NJVL/derefs; it
      # fails the program, which has written no result.
      c.dest.copyIntoKind TryS, info:
        c.dest.copyIntoKind StmtsS, info:
          entryPoint(c, retType, expr)
        c.dest.copyIntoKind ExceptU, info:
          c.dest.addDotToken()
          c.dest.copyIntoKind StmtsS, info:
            c.dest.copyIntoKind CallS, info:
              c.dest.addSymUse pool.symId("raised.0." & writeNifModuleSuffix), info

  c.dest.copyIntoKind CallS, info:
    c.dest.addSymUse pool.symId("teardown.0." & writeNifModuleSuffix), info

  genMissingProcs c
  c.dest.addParRi() # StmtsS

  rewriteSymsToIdents c

  if c.errorMsg.len > 0:
    result = ensureMove c.errorMsg
  else:
    let sourceDir = absoluteParentDir(getFile(info))
    result = runEval(s, dest, c.newModuleSuffix, c.dest, c.usedModules, sourceDir)

