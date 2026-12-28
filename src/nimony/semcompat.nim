#       Nimony
# (c) Copyright 2026 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

## Nim 2 compatibility shims.
##
## Local helpers — *not* a post-sem pass. The responsibilities below
## hook into the sites in sem that naturally emit the affected tokens, so
## the rest of the buffer is never re-walked.
##
## Responsibilities:
##
## - **Parameter types.** `lowerVarargsParam` runs inside `semLocal` after a
##   parameter's type has been emitted and turns `varargs[T, conv]` into
##   `openArray[T]` with the pragma `(varargs conv?)`, except for templates
##   and macros.
##
## - **The parameter as a value.** In the body its type is `varargs[T]` again
##   (`varargsValueType`), as overload resolution needs to know. It is the type
##   of an expression only: `refuseVarargsValue`.
##
## - **Call-site bundling.** `addVarargsSlot` turns the arguments of a typed
##   varargs slot into a single
##   `(hcall toOpenArray.0[I,T] (aconstr (array T (rangetype int 0 N-1)) e₁ … eₙ))`,
##   so derefs/hexer/lengc see the same shape sem produces for `f([1, 2, 3])`
##   against an `openArray[int]` formal. Empty case yields an empty range
##   `0..-1`. A template gets the arguments themselves, for `unpack()`; any
##   varargs calls in the *expanded* body are resolved and bundled there.
##
## Bare `(varargs)` — the `{.varargs.}` pragma form on C importc procs —
## is left untouched; Leng's `...` ellipsis handles it.
##
## Included from sem.nim because the helpers need access to
## `semLocalType` and the existing instantiation machinery
## (`c.procRequests`, `c.typeInstDecls`).

# included from sem.nim

proc compatOpenArrayInstance(c: var SemContext; elemType: Cursor;
                             info: NifLineInfo): TypeCursor =
  ## Build `(invoke openArray elemType)` and instantiate it. Returns the
  ## resolved Symbol cursor for `openArray[T]`. Idempotent for repeated
  ## calls with the same `elemType` — `semLocalType` consults the type
  ## instantiation cache via the canonical-form key, so duplicate calls
  ## hand back the same instance Symbol.
  var invokeBuf = createTokenBuf(8)
  invokeBuf.addParLe(InvokeT, info)
  invokeBuf.addSymUse(pool.symId(OpenArrayHeadName), info)
  invokeBuf.addSubtree elemType
  invokeBuf.addParRi()
  var scratch = createTokenBuf(16)
  var src = cursorAt(invokeBuf, 0)
  result = semLocalType(c, scratch, src)

proc toOpenArraySym(): SymId = pool.symId("toOpenArray.0." & SystemModuleSuffix)

proc compatToOpenArrayTypevars(): (SymId, SymId) =
  ## Return the SymIds of `toOpenArray.0[I, T]`'s typevars in declaration
  ## order. Mirrors `openarrays.nim`'s `converter toOpenArray*[I, T]…`.
  result = (SymId(0), SymId(0))
  let origin = toOpenArraySym()
  let res = tryLoadSym(origin)
  if res.status == LacksNothing:
    let routine = asRoutine(res.decl)
    var tv = routine.typevars
    if tv.substructureKind == TypevarsU:
      tv = sub(tv)
      if tv.hasMore and tv.isTagLit and tv.symKind == TypevarY:
        var inner = tv
        inc inner
        result[0] = inner.symId
        skip tv
      if tv.hasMore and tv.isTagLit and tv.symKind == TypevarY:
        var inner = tv
        inc inner
        result[1] = inner.symId

proc lowerVarargsParam*(c: var SemContext; dest: var TokenBuf; pragmasAt, typeAt: int) =
  ## A parameter `xs: varargs[T, conv]` is an `openArray[T]` with the pragma
  ## `(varargs conv?)`: only overload resolution reads the pragma, every later
  ## stage sees the `openArray`. Not for a template or macro, whose parameter
  ## stands for the arguments, nor for the bare `(varargs)`, C's `...`.
  let typ = cursorAt(dest, typeAt)
  if typ.typeKind != VarargsT or not sub(typ).hasMore: return
  let elem = sub(typ)
  let info = typ.info
  var pragma = createTokenBuf(8)
  var conv = elem
  skip conv
  pragma.buildTree VarargsP, info:
    if conv.hasMore: pragma.addSubtree conv
  let inst = compatOpenArrayInstance(c, elem, info)
  dest.replace inst, typeAt
  addToPragmas dest, pragmasAt, pragma, info

proc varargsValueType(c: var SemContext; param, typ: Cursor): TypeCursor =
  ## The type of the parameter `param` as a value: `varargs[T]` for a
  ## `lowerVarargsParam`, so that overload resolution can tell it from an
  ## `openArray[T]`. No declaration or constructor gets this type, see
  ## `refuseVarargsValue`.
  result = typ
  let local = asLocal(param)
  if not cursorIsNil(varargsPragma(local)):
    var buf = createTokenBuf(4)
    buf.buildTree VarargsT, typ.info:
      buf.addSubtree varargsElem(local)
    result = typeToCursor(c, buf, 0)

proc refuseVarargsValue(c: var SemContext; dest: var TokenBuf; it: Item; start: int) =
  ## The value of a `varargs` parameter can be used and passed on, but a
  ## variable, tuple or array whose type is inferred cannot hold it. The
  ## `varargs[untyped]` of a template is no value yet.
  let bad = checkTypeAllowed(it.typ, PosElem, c.routine.kind).bad
  if not cursorIsNil(bad) and bad.typeKind == VarargsT and
      sub(bad).typeKind notin {UntypedT, TypedT}:
    let info = readonlyCursorAt(dest, start).info
    dest.shrink start
    c.buildErr dest, info, "a variable, tuple or array cannot get its type from a `varargs` parameter"

proc addVarargsSlot(c: var SemContext; dest: var TokenBuf; m: Match; param, slot: Cursor) =
  ## Adds the arguments that fill the varargs parameter `param`, the children
  ## of `slot`: as `slot` itself for a template, whose expansion takes them
  ## apart, as they are for C's `...`, and as one `openArray` otherwise. One
  ## argument that is an `openArray` already fills the slot as it is.
  let elem = varargsElem(asLocal(param))
  if m.fn.kind == TemplateY:
    dest.addSubtree slot
  elif not elem.hasMore or m.bundledVarargs or m.fn.kind == MacroY:
    dest.addCallArgs slot
  else:
    let info = slot.info
    var count = 0
    for _ in callArgs(slot): inc count
    var rangeBuf = createTokenBuf(8)
    rangeBuf.buildTree RangetypeT, info:
      rangeBuf.addSubtree c.types.intType
      rangeBuf.addIntLit 0, info
      rangeBuf.addIntLit count - 1, info
    let rangeType = typeToCursor(c, rangeBuf, 0)
    let elemType = instantiateType(c, elem, m.inferred)
    let (iSym, tSym) = compatToOpenArrayTypevars()
    var inferred = initTable[SymId, Cursor]()
    inferred[iSym] = rangeType
    inferred[tSym] = elemType
    var typeArgs = createTokenBuf(8)
    typeArgs.addSubtree rangeType
    typeArgs.addSubtree elemType
    dest.buildTree HcallX, info:
      if c.inGenericDefinition == 0:
        dest.addSymUse c.requestRoutineInstance(toOpenArraySym(), typeArgs, inferred, info).targetSym, info
      else:
        # in generics, cannot instantiate yet (as in `addArgsInstConverters`)
        dest.buildTree AtX, info:
          dest.addSymUse toOpenArraySym(), info
          dest.add typeArgs
      dest.buildTree AconstrX, info:
        dest.buildTree ArrayT, info:
          dest.addSubtree elemType
          dest.addSubtree rangeType
        dest.addCallArgs slot
