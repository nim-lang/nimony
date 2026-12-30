#       Nimony
# (c) Copyright 2026 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

## Nim 2 compatibility shims.
##
## Local helpers — *not* a post-sem pass. The two responsibilities below
## hook into the sites in sem that naturally emit the affected tokens, so
## the rest of the buffer is never re-walked.
##
## Responsibilities:
##
## - **Param-type annotation.** `compatAnnotateVarargsParam` runs inside
##   `semLocal` after a param's type has been emitted. If the type is
##   `(varargs T conv?)` it rewrites it in place to
##   `(varargs T conv? "openArray.0.I<key>.<mod>")` — the trailing string
##   literal names the openArray instance Sym for hexer to resolve at
##   codegen time. sem instantiates the openArray[T] instance as a side
##   effect, so the hint always resolves to a real decl in `.s.nif`.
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

func compatVarargsHasHint(paramType: Cursor): bool =
  ## True if `(varargs T conv? "hint")` already carries the openArray
  ## mangle hint that `compatAnnotateVarargsParam` injects. Keeps the
  ## annotation idempotent across template re-sem / generic re-instantiation.
  result = false
  if paramType.typeKind == VarargsT:
    var c = paramType
    loopInto c:
      if c.isStringLit: result = true
      skip c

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

proc compatAnnotateVarargsParam*(c: var SemContext; dest: var TokenBuf;
                                 typeStart: int) =
  ## After `semLocalType` emits a param's type at `dest[typeStart…]`,
  ## inspect it; if it's `(varargs T conv?)` without the hint, splice in
  ## `(varargs T conv? "openArray.0.I<key>.<mod>")`. No-op otherwise (the
  ## type isn't varargs, the bare `{.varargs.}` form has no element type
  ## to instantiate, or the hint is already present).
  if typeStart >= dest.len: return
  let typeCursor = cursorAt(dest, typeStart)
  if typeCursor.typeKind != VarargsT or compatVarargsHasHint(typeCursor):
    discard
  else:
    let info = typeCursor.info
    var elem = typeCursor
    elem = sub(elem)
    if elem.hasMore and elem.typeKind in {UntypedT, TypedT}:
      # `varargs[untyped]` / `varargs[typed]` are METAPROGRAMMING slots: the
      # arguments reach a template or plugin as trees and never become a
      # runtime container. Instantiating `openArray[untyped]` for them puts a
      # `(uarray (untyped))` object into the module, which is not a type any
      # backend can lower — hexer rejects it with "type expected but got:
      # (untyped)". Nothing bundles these slots either (`varargsMatch`
      # short-circuits on both), so the hint has no reader.
      discard
    elif elem.hasMore and containsGenericParams(elem):
      # generic `varargs[T]`: the openArray instance is only known once T
      # is; the instance's params come through here again, substituted
      discard
    elif elem.hasMore:
      # Capture children of the original `(varargs …)` into a fresh buffer so
      # the in-place `replace` can read its source without aliasing `dest`.
      # `loopInto` is required: under `-d:virtualParRi` the closing `)` is
      # elided when sealed, so a bare `while c.hasMore` walks past the
      # varargs subtree into adjacent param-decl tokens.
      var rebuilt = createTokenBuf(16)
      rebuilt.addParLe(VarargsT, info)
      var inner = typeCursor
      loopInto inner:
        takeTree rebuilt, inner

      var elemCursor = cursorAt(rebuilt, 0)
      inc elemCursor    # past `(varargs` to the element type
      let inst = compatOpenArrayInstance(c, elemCursor, info)
      let hintStr =
        if inst.isSymbol: pool.symString(inst.symId)
        else: ""
      rebuilt.addStrLit hintStr, info
      rebuilt.addParRi()

      dest.replace beginRead(rebuilt), typeStart
    else:
      # bare `(varargs)` — nothing to instantiate
      discard

proc addVarargsSlot(c: var SemContext; dest: var TokenBuf; m: Match; param, slot: Cursor) =
  ## Adds the arguments that fill the varargs parameter `param`, the children
  ## of `slot`: as `slot` itself for a template, whose expansion takes them
  ## apart, as they are for C's `...`, and as one `openArray` otherwise. One
  ## argument that is an `openArray` already fills the slot as it is.
  let elem = sub(asLocal(param).typ)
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
    let inst = c.requestRoutineInstance(toOpenArraySym(), typeArgs, inferred, info)
    dest.buildTree HcallX, info:
      dest.addSymUse inst.targetSym, info
      dest.buildTree AconstrX, info:
        dest.buildTree ArrayT, info:
          dest.addSubtree elemType
          dest.addSubtree rangeType
        dest.addCallArgs slot
