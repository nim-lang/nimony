#       Nimony
# (c) Copyright 2024 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

import std / [assertions, tables]

include ".." / lib / nifprelude
include ".." / lib / compat2
import nimony_model, decls, programs, xints, semdata, expreval, typeprops

func align(address, alignment: int): int {.inline.} =
  result = (address + (alignment - 1)) and not (alignment - 1)

type
  SizeofValue* = object
    size, maxAlign: int   # when maxAlign == 0, it is packed and fields of the object are placed without paddings.
    overflow, strict: bool

func update(c: var SizeofValue; size, align: int) =
  if c.maxAlign == 0:
    c.size += size
  else:
    c.maxAlign = max(c.maxAlign, align)
    c.size = align(c.size, align) + size

func combine(c: var SizeofValue; inner: SizeofValue) =
  if c.maxAlign != 0:
    c.maxAlign = max(c.maxAlign, inner.maxAlign)
  c.size = c.size + inner.size
  c.overflow = c.overflow or inner.overflow

func combineCaseObject(c: var SizeofValue; inner: SizeofValue) =
  c.maxAlign = max(c.maxAlign, inner.maxAlign)
  c.size = max(c.size, inner.size)
  c.overflow = c.overflow or inner.overflow

func createSizeofValue(strict: bool, packed = false): SizeofValue =
  SizeofValue(size: 0, maxAlign: if packed: 0 else: 1, overflow: false, strict: strict)

func finish(c: var SizeofValue) =
  if c.maxAlign != 0:
    c.size = align(c.size, c.maxAlign)

#[Structs and tuples currently share the same layout algorithm, noted as the "Universal" layout algorithm in the compiler implementation.
The algorithm is as follows:

Start with a size of 0 and an alignment of 1.

Iterate through the fields, in element order for tuples, or in var declaration order for structs. For each field:
Update size by rounding up to the alignment of the field, that is, increasing it to the least value greater or
equal to size and evenly divisible by the alignment of the field.
Assign the offset of the field to the current value of size.
Update size by adding the size of the field.
Update alignment to the max of alignment and the alignment of the field.
The final size and alignment are the size and alignment of the aggregate.
The stride of the type is the final size rounded up to alignment.]#

type
  TypePragmas = object
    pragmas: set[NimonyPragma]

proc parseTypePragmas(n: Cursor): TypePragmas =
  result = default TypePragmas
  var n = n
  if n.substructureKind == PragmasU:
    n.into PragmasU:
      while n.hasMore:
        case n.pragmaKind:
        of {PackedP, UnionP, InheritableP, IncompleteStructP}:
          result.pragmas.incl n.pragmaKind
          skip n
        else:
          skip n
  elif not n.isDotToken:
    error "illformed AST inside type section: ", n

func `<`(x: xint; b: int64): bool = x < createXint(b)

proc getSize(c: var SizeofValue; cache: var Table[SymId, SizeofValue]; n: Cursor; ptrSize: int)

proc getSizeObject(c: var SizeofValue; cache: var Table[SymId, SizeofValue]; iter: var ObjFieldIter; n: var Cursor; ptrSize: int; pragmas: TypePragmas): bool =
  result = nextField(iter, n, keepCase = true)
  if result:
    if n.substructureKind == CaseU:
      assert UnionP notin pragmas.pragmas, "Case objects cannot work with union pragma."
      var cCase = createSizeofValue(c.strict)
      n.into CaseU:
        # selector
        let field = takeLocal(n, SkipFinalParRi)
        getSize c, cache, field.typ, ptrSize
        while n.hasMore:
          case n.substructureKind
          of OfU:
            n.into OfU:
              # ranges
              skip n
              var cOf = createSizeofValue(c.strict)
              n.into StmtsU:
                while n.hasMore:
                  if n.substructureKind == NilU:
                    skip n # empty branch body
                  else:
                    discard getSizeObject(cOf, cache, iter, n, ptrSize, pragmas)
              finish cOf
              combineCaseObject(cCase, cOf)
              while n.hasMore: skip n
          of ElseU:
            n.into ElseU:
              var cElse = createSizeofValue(c.strict)
              n.into StmtsU:
                while n.hasMore:
                  if n.substructureKind == NilU:
                    skip n # empty branch body
                  else:
                    discard getSizeObject(cElse, cache, iter, n, ptrSize, pragmas)
              finish cElse
              combineCaseObject(cCase, cElse)
              while n.hasMore: skip n
          else:
            error "illformed AST inside case object: ", n
            skip n  # avoid infinite loop on unexpected
      combine(c, cCase)
    else:
      let field = takeLocal(n, SkipFinalParRi)
      if UnionP in pragmas.pragmas:
        var c2 = createSizeofValue(c.strict)
        getSize c2, cache, field.typ, ptrSize
        combineCaseObject(c, c2)
      else:
        getSize c, cache, field.typ, ptrSize

proc getSize(c: var SizeofValue; cache: var Table[SymId, SizeofValue]; n: Cursor; ptrSize: int) =
  var counter = 20
  var n = n
  let cacheKey = if n.isSymbol: n.symId else: NoSymId
  var pragmas = default(TypePragmas)
  while counter > 0 and n.isSymbol:
    dec counter
    if cache.hasKey(n.symId):
      # `hasKey` just returned true, so `getOrQuit` will not quit.
      let c2 = cache.getOrQuit(n.symId)
      combine c, c2
      return
    let sym = tryLoadSym(n.symId)
    if sym.status == LacksNothing:
      var local = asTypeDecl(sym.decl)
      if local.kind == TypeY:
        n = local.body
        if n.kind != Symbol:
          pragmas = parseTypePragmas local.pragmas
    else:
      bug "could not load: " & pool.symString(n.symId)

  case n.typeKind
  of IntT, UIntT, FloatT:
    let bits = typebits(n.childCursor.load)
    let s = int(if bits != -1: bits div 8 else: ptrSize)
    update c, s, s
  of CharT, BoolT:
    update c, 1, 1
  of RoutineTypes:
    # A closure is a {fn, env} pair: two pointers. Sizing it as one made the
    # module that lowers it and the module that imports the still-unlowered
    # type disagree about whether an object holding it is "big", so constparams
    # gave the object's `=destroy` a pointer parameter on one side while the
    # other side passed the value. See `tclosure_xmod_destroy`.
    if procHasPragma(n, ClosureP):
      update c, 2 * ptrSize, ptrSize
    else:
      update c, ptrSize, ptrSize
  of RefT, PtrT, MutT, OutT, NiltT, CstringT, PointerT, LentT:
    update c, ptrSize, ptrSize
  of SinkT, OwnedT, DistinctT:
    getSize c, cache, n.childCursor, ptrSize
  of EnumT, HoleyEnumT, AnumT:
    let base = n.childCursor
    if not base.isDotToken:
      # sem chose it from the `size` pragma or the field values
      getSize c, cache, base, ptrSize
    else:
      # an enum declared later in the type section: not checked yet
      let b = enumBounds(n)
      if b.lo < 0:
        update c, 4, 4 # always int32
      else:
        if b.hi < (1 shl 8):
          update c, 1, 1
        elif b.hi < (1 shl 16):
          update c, 2, 2
        elif b.hi < (1'i64 shl 32):
          update c, 4, 4
        else:
          update c, 8, 8
  of ObjectT:
    if c.strict or (IncompleteStructP in pragmas.pragmas):
      # mark as invalid as we pretend to not to know the alignment the backend ends up using etc.
      c.overflow = true
    var n = n
    n = sub(n) # bound the field walk, `n` is a copy
    var c2 = createSizeofValue(c.strict, PackedP in pragmas.pragmas)
    if not n.isDotToken:  # base type
      getSize(c2, cache, n, ptrSize)
    elif InheritableP in pragmas.pragmas:
      # No explicit base, but inheritable: account for the RTTI pointer in
      # `c2` so the *cached* size matches the actual size. Updating `c`
      # directly works for the immediate caller but stores size=0 for an
      # inheritable empty-base object in the cache, poisoning every later
      # lookup (and every derived type's base-size computation).
      update c2, ptrSize, ptrSize

    skip n
    var iter = initObjFieldIter()
    while getSizeObject(c2, cache, iter, n, ptrSize, pragmas):
      discard
    finish c2
    if cacheKey != NoSymId: cache[cacheKey] = c2
    combine c, c2

  of ArrayT:
    var elem = createSizeofValue(c.strict)
    getSize(elem, cache, n.childCursor, ptrSize)
    let al1 = asSigned(getArrayLen(n), c.overflow)
    var arr = createSizeofValue(c.strict)
    if elem.overflow or elem.size <= 0 or al1 >= high(int) div elem.size:
      arr.overflow = true
    else:
      update arr, int(al1 * elem.size), elem.maxAlign
      arr.overflow = elem.overflow
    if cacheKey != NoSymId: cache[cacheKey] = arr
    combine c, arr

  of SetT:
    let size0 = bitsetSizeInBytes(n.childCursor)
    let size1 = int asSigned(size0, c.overflow)
    update c, size1, 1
  of ClosureTupleT:
    # The lowered (fn, env) pair. Its fn slot keeps the `closure` pragma but is
    # a bare function pointer (`closuretypes.addClosureTuple`), so walking the
    # slot as a `.closure` proctype would count the pair as three words and
    # disagree with the still-unlowered spelling (two words) that an importing
    # module sees: the defining module would pass an object holding the pair
    # to its `=destroy` by pointer and the importer by value.
    if c.strict: c.overflow = true
    update c, 2 * ptrSize, ptrSize
  of TupleT:
    if c.strict:
      # mark as invalid as we pretend to not to know the alignment the backend ends up using etc.
      c.overflow = true
    var n = n
    var c2 = createSizeofValue(c.strict)
    n.into:  # (tuple …)
      while n.hasMore:
        getSize c2, cache, getTupleFieldType(n), ptrSize
        skip n
    finish c2
    if cacheKey != NoSymId: cache[cacheKey] = c2
    combine c, c2
  of RangetypeT:
    getSize c, cache, n.childCursor, ptrSize
  of NoType, ErrT, VoidT, VarargsT, OrT, AndT, NotT,
     ConceptT, StaticT, InvokeT, UarrayT,
     AutoT, SymkindT, TypekindT, TypedescT, UntypedT, TypedT, OrdinalT,
     PluginCallT:
    c.overflow = true

type
  SizeofCache* = Table[SymId, SizeofValue]
    ## Long-lived size-by-symbol memoization, shared across many `getSize`
    ## calls. Internal recursion already keys on `SymId`, but the public
    ## entrypoint used to throw the table away after each call. Pass a
    ## context-owned cache in to amortize the size walk across all the type
    ## queries a single hexer pass performs.

proc getSize*(n: Cursor; ptrSize: int; cache: var SizeofCache; strict=false): xint =
  var c = createSizeofValue(strict)
  getSize(c, cache, n, ptrSize)
  if not c.overflow:
    result = createXint(c.size)
  else:
    result = createNaN()

proc getSize*(n: Cursor; ptrSize: int; strict=false): xint =
  var cache = initTable[SymId, SizeofValue]()
  result = getSize(n, ptrSize, cache, strict)

proc typeIsBig*(n: Cursor; ptrSize: int; cache: var SizeofCache): bool {.inline.} =
  let s = getSize(n, ptrSize, cache)
  result = s > createXint(24'i64)

proc typeIsBig*(n: Cursor; ptrSize: int): bool {.inline.} =
  let s = getSize(n, ptrSize)
  result = s > createXint(24'i64)

proc typeSectionMode(n: Cursor): PragmaKind =
  var n = n
  var counter = 20
  while counter > 0 and n.isSymbol:
    dec counter
    let sym = tryLoadSym(n.symId)
    if sym.status == LacksNothing:
      var local = asTypeDecl(sym.decl)
      if local.kind == TypeY:
        if hasPragma(local.pragmas, BycopyP):
          return BycopyP
        elif hasPragma(local.pragmas, ByrefP):
          return ByrefP
        n = local.body
  return NoPragma

proc passByConstRef*(typ, pragmas: Cursor; ptrSize: int; cache: var SizeofCache): bool =
  let k = typ.typeKind
  if k in {SinkT, MutT, OutT, TypekindT, UntypedT, TypedT, VarargsT, TypedescT, StaticT}:
    result = false
  elif typeIsBig(typ, ptrSize, cache):
    result = not hasPragma(pragmas, BycopyP) and typeSectionMode(typ) != BycopyP
  else:
    result = hasPragma(pragmas, ByrefP) or typeSectionMode(typ) == ByrefP

proc passByConstRef*(typ, pragmas: Cursor; ptrSize: int): bool =
  var cache = initTable[SymId, SizeofValue]()
  result = passByConstRef(typ, pragmas, ptrSize, cache)

proc passesAddress*(typ, pragmas: Cursor; ptrSize: int; cache: var SizeofCache): bool =
  ## Does a by-value parameter of type `typ` arrive as an address?
  result = passByConstRef(typ, pragmas, ptrSize, cache) or isInheritable(typ, false)

type
  ArgRole* = enum
    argPlain        ## nothing to do here beyond walking into it
    argConstRef     ## has to arrive as an address
    argCompileTime  ## `typedesc`/`static`: a value with no runtime existence

  ArgWalker* = object
    ## Walks the formal parameters of a call's callee in step with its actuals.
    formals: Cursor   ## the formals not consumed yet
    byRefFirst: bool  ## the next formal is the first one and the routine
                      ## returns a location in it (`firstParamPassedByRef`)

proc initArgWalker*(params: Cursor): ArgWalker =
  ## `params` is the `(params …)` of the callee's type. It is only peeked
  ## into, never left.
  ArgWalker(formals: sub(params), byRefFirst: firstParamPassedByRef(params))

proc nextArgRole*(w: var ArgWalker; ptrSize: int; cache: var SizeofCache): ArgRole =
  ## Classify the next actual against the formal parameter list, advancing
  ## past the formal it consumed.
  ##
  ## Answers "how does this actual reach the callee?" — and `argConstRef` is
  ## the interesting one: the callee gets an address, so the actual needs
  ## storage to have an address of.
  ##
  ## Two walkers need this and must agree exactly, because both walk formals
  ## and actuals in step: `constparams.trCall`, and `coro_transform`'s lifetime
  ## extension, which asks the same question a pass earlier to find out what a
  ## coroutine has to keep in its frame. A rule one of them has and the other
  ## lacks does not fail — it silently pairs an argument with the wrong
  ## parameter from that point on. So the rules live here once: a `varargs`
  ## formal serves every remaining actual and must not be advanced past; a
  ## closure's environment actual has no formal at all; the first parameter of
  ## a routine returning a location in it (`var T`, `lent T`, a view) arrives
  ## by reference; and the const-ref question is asked before the
  ## compile-time one. What the two walkers *do*
  ## with a role is where they are allowed to differ.
  if w.formals.hasMore:
    assert w.formals.isTagLit
    let previousFormalParam = w.formals
    let param = takeLocal(w.formals, SkipFinalParRi)
    let pk = param.typ.typeKind
    let forced = w.byRefFirst
    w.byRefFirst = false
    if forced:
      result = argConstRef
    elif pk in {MutT, OutT, LentT}:
      result = argPlain
    elif pk == VarargsT:
      w.formals = previousFormalParam
      result = argPlain
    elif passesAddress(param.typ, param.pragmas, ptrSize, cache):
      result = argConstRef
    elif pk in {TypedescT, StaticT}:
      result = argCompileTime
    else:
      result = argPlain
  else:
    result = argPlain

when isMainModule:
  setupProgramForTesting("", "", "")

  proc testSizeof(srcNif: string; expectedSize: int) =
    let symId = block:
      var srcBuf = parseFromBuffer(srcNif, "<invalid>")
      var n = beginRead srcBuf
      assert n.stmtKind == TypeS
      inc n
      assert n.isSymbolDef
      let result = n.symId
      endRead n
      publish result, srcBuf, SemcheckBodies
      result
    var symBuf = createTokenBuf(1)
    symBuf.add symToken(symId)
    var n = beginRead symBuf
    var sz = getSize(n, 8)
    endRead n
    var err = false
    let size = sz.asSigned(err)
    assert size == expectedSize, "expected " & $expectedSize & " but got " & $size

  # type names in the following test Nif must be unique
  testSizeof("""
   (type :IntObj.0.mod123abc . . .
    (object .
     (fld :x.0.mod123abc . .
      (i 64) .)))""", 8)

  testSizeof("""
   (type :IntIntObj.0.mod123abc . . .
    (object .
     (fld :x.0.mod123abc . .
      (i 64) .)
     (fld :y.0.mod123abc . .
      (i 64) .)))""", 16)

  testSizeof("""
   (type :CharObj.0.mod123abc . . .
    (object .
     (fld :x.0.mod123abc . .
      (c 8) .)))""", 1)

  testSizeof("""
   (type :CharIntObj.0.mod123abc . . .
    (object .
     (fld :x.0.mod123abc . .
      (c 8) .)
     (fld :y.0.mod123abc . .
      (i 64) .)))""", 16)

  testSizeof("""
   (type :IntCharObj.0.mod123abc . . .
    (object .
     (fld :x.0.mod123abc . .
      (i 64) .)
     (fld :y.0.mod123abc . .
      (c 8) .)))""", 16)

  testSizeof("""
   (type :IntIntObjPacked.0.mod123abc . .
    (pragmas
     (packed))
    (object .
     (fld :x.1.mod123abc . .
      (i 64) .)
     (fld :y.1.mod123abc . .
      (i 64) .)))""", 16)

  testSizeof("""
   (type :IntCharObjPacked.0.mod123abc . .
    (pragmas
     (packed))
    (object .
     (fld :x.1.mod123abc . .
      (i 64) .)
     (fld :y.1.mod123abc . .
      (c 8) .)))""", 9)

  testSizeof("""
   (type :CharIntObjPacked.0.mod123abc . .
    (pragmas
     (packed))
    (object .
     (fld :x.1.mod123abc . .
      (c 8) .)
     (fld :y.1.mod123abc . .
      (i 64) .)))""", 9)

  testSizeof("""
   (type :CharPackedFieldObj.0.mod123abc . . .
    (object .
     (fld :x.1.mod123abc . .
      (c 8) .)
     (fld :y.1.mod123abc . .
      IntIntObjPacked.0.mod123abc .)))""", 17)

  testSizeof("""
   (type :PackedFieldCharObj.0.mod123abc . . .
    (object .
     (fld :x.1.mod123abc . .
      IntIntObjPacked.0.mod123abc .)
     (fld :y.1.mod123abc . .
      (c 8) .)))""", 17)

  testSizeof("""
   (type :CharIntObjPackedNested.0.mod123abc . .
    (pragmas
     (packed))
    (object .
     (fld :x.1.mod123abc . .
      (c 8) .)
     (fld :y.1.mod123abc . .
      IntIntObj.0.mod123abc .)))""", 17)

  testSizeof("""
   (type :IntUnion.0.mod123abc . .
    (pragmas
     (union))
    (object .
     (fld :y.0.mod123abc . .
      (i 64) .)))""", 8)

  testSizeof("""
   (type :CharIntUnion.0.mod123abc . .
    (pragmas
     (union))
    (object .
     (fld :x.0.mod123abc . .
      (c 8) .)
     (fld :y.0.mod123abc . .
      (i 64) .)))""", 8)

  testSizeof("""
   (type :IntObjFloatUnion.0.mod123abc . .
    (pragmas
     (union))
    (object .
     (fld :x.0.mod123abc . .
      (i 64) .)
     (fld :y.0.mod123abc . .
      IntIntObj.0.mod123abc .)
     (fld :z.0.mod123abc . .
      (f 32) .)))""", 16)

  testSizeof("""
   (type :XYEnum.0.mod123abc . . .
    (enum
     (u 8)
     (efld :X.0.mod123abc . . E.0.mod123abc
      (tup 0 "X"))
     (efld :Y.0.mod123abc . . E.0.mod123abc
      (tup 1 "Y"))))""", 1)

  testSizeof("""
   (type :CharCharCaseObj.0.mod123abc . . .
    (object .
     (case
      (fld :k.0.mod123abc . . XYEnum.0.mod123abc .)
      (of
       (ranges X.0.mod123abc)
       (stmts
        (fld :c.0.mod123abc . .
         (c 8) .)))
      (of
       (ranges Y.0.mod123abc)
       (stmts
        (fld :x.0.mod123abc . .
         (c 8) .))))))""", 2)

  testSizeof("""
   (type :IntCharCaseObj.0.mod123abc . . .
    (object .
     (case
      (fld :k.0.mod123abc . . XYEnum.0.mod123abc .)
      (of
       (ranges X.0.mod123abc)
       (stmts
        (fld :c.0.mod123abc . .
         (i 64) .)))
      (of
       (ranges Y.0.mod123abc)
       (stmts
        (fld :x.0.mod123abc . .
         (c 8) .))))))""", 16)
