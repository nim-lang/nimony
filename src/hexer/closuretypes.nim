#
#
#           Hexer Compiler
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this
#    distribution, for details about the copyright.
#

## The single description of what a lowered closure *value* looks like.
##
## Nimsem's type for a closure is `(proctype … (pragmas closure))`: a proc that
## also carries an environment. Hexer's `lambdalifting` turns the values of that
## type into the `(closureTuple <fn proctype> (ref RootObj))` pair the back end
## lays out, and rewrites the proctypes it walks along with them — but it only
## walks this module. The type of a foreign decl (a field of an imported
## object, an imported global, an imported proc's result) is answered by
## `typenav` straight from its semchecked declaration and keeps the nimsem
## spelling. Hexer therefore meets both spellings of one type and has to agree
## with itself about them: `isClosureProcType` recognizes the un-rewritten one
## and `loweredClosureType` produces the lowered one.
##
## `typenav` is nimsem's type system and stays that way: it answers what a
## declaration says, not what hexer lowered it to. The lowering — a
## lengc-facing shape — is hexer's, so it lives here, below `lifter`, which is
## the lowest pass that needs it and cannot import the passes above it.
##
## `lambdalifting`'s `toProcType` is the same lowering for the values it does
## rewrite; it differs only in recursing through `tre` (its capture-rewriting
## walk) instead of plain copying, and the two must keep producing identical
## trees, because the structural key of the type (hook names, C type names) is
## what makes a foreign decl's closure field and its defining module's agree.

import std / assertions

include ".." / lib / nifprelude
include ".." / lib / compat2
import ".." / lib / symparser
import ".." / nimony / [nimony_model, typenav, builtintypes, decls]
import ".." / finalir / finalir_model
include ".." / nimony / nif_annotations

export BareRootObjName  # the env slot's type; declared with `RootObj` itself

const
  ClosureEnvParamName* = "`ep.0"
    ## The env param appended to a lowered closure signature. Distinct from
    ## the coroutine's own env param (`coro_transform.EnvParamName`).
  ResultParamName* = "`result.0"
    ## An iterator wrapper's result-slot param (`emitIterTupleType`).
  CallerParamName* = "`caller.0"
    ## An iterator wrapper's caller-continuation param.

proc addRootRef*(dest: var TokenBuf; info: NifLineInfo)
  {.ensuresNif: addedType(dest).} =
  ## The `(ref RootObj)` env slot of a lowered closure tuple.
  dest.copyIntoKind RefT, info:
    dest.addSymUse pool.symId(BareRootObjName), info

proc addClosureEnvParam*(dest: var TokenBuf; info: NifLineInfo; envTyp: SymId) =
  ## Emit the trailing env `(param)` of a lowered closure signature. `envTyp == 0`
  ## uses the generic `(ref RootObj)` slot shared with iter values; a concrete env
  ## type uses a `(ptr)` (NIFC needs the pointer type here, with a cast in the body).
  dest.copyIntoKind ParamU, info:
    dest.addSymDef pool.symId(ClosureEnvParamName), info
    dest.addDotToken() # no export marker
    dest.addDotToken() # no pragmas
    if envTyp == SymId(0):
      addRootRef dest, info
    else:
      # to keep NIFC's type system happy we need a ptr type here
      # and then a cast in the body!
      dest.copyIntoKind PointerT, info: discard
    dest.addDotToken() # no default value

template withResultParam*(dest: var TokenBuf; info: NifLineInfo; typ: untyped) =
  ## The result-slot param of a coroutine's wrapper; `typ` emits the slot's type.
  dest.copyIntoKind ParamU, info:
    dest.addSymDef pool.symId(ResultParamName), info
    dest.addDotToken() # export
    dest.addDotToken() # pragmas
    dest.copyIntoKind PtrT, info:
      typ
    dest.addDotToken() # default value

proc addCallerParam*(dest: var TokenBuf; info: NifLineInfo) =
  ## The caller-continuation param of a coroutine's wrapper, always the last one.
  dest.copyIntoKind ParamU, info:
    dest.addSymDef pool.symId(CallerParamName), info
    dest.addDotToken() # export
    dest.addDotToken() # pragmas
    dest.addSymUse pool.symId(ContinuationName), info
    dest.addDotToken() # default value

# ---------------------------------------------------------------------
# Predicates
# ---------------------------------------------------------------------

func isLiftedClosureTuple*(n: Cursor): bool {.inline.} =
  ## `(closureTuple <proctype …> (ref RootObj))` is the shape both closure
  ## procs and closure-iter values get lifted to. If we encounter one
  ## while walking, it's already lifted — recursing into it would
  ## re-trigger the proctype rewrite and produce nested tuples.
  ##
  ## The tag alone answers this, because every producer — `coro_transform`'s
  ## `emitIterTupleType*`, lambdalifting's `toProcType` / closure-sym path, cps's
  ## `trProctype` and `addClosureTuple` below — emits `ClosureTupleT`. This used
  ## to probe a plain `(tuple …)` for "exactly a proctype then a ref", which
  ## answered a question about *layout* where the callers all ask about
  ## *provenance*: an ordinary `(proc (), ref RootObj)` tuple written by the
  ## user answered yes, and any drift in the lifted element shape would
  ## silently answer no.
  n.typeKind == ClosureTupleT

proc isClosureProcType*(typ: Cursor): bool {.inline.} =
  ## A `.closure` proctype that lambdalifting did not rewrite: the type of a
  ## foreign decl, answered from its semchecked declaration. Its runtime
  ## representation is the `(closureTuple …)` pair all the same (`sizeof`
  ## sizes it as two pointers), so every pass below lambdalifting has to
  ## treat it as that pair: hook it like one (`lifter`) and lay it out like
  ## one (`lengcgen`).
  typ.typeKind == ProctypeT and procHasPragma(typ, ClosureP)

proc isClosureIterType*(typ: Cursor): bool {.inline.} =
  ## A `.closure` itertype: its values are the iterator-value tuple
  ## (`emitIterTupleType`). A `.passive` one lowers to a bare wrapper
  ## proctype in cps instead.
  typ.typeKind == ItertypeT and procHasPragma(typ, ClosureP)

proc isClosureValueType*(typ: Cursor): bool =
  ## The (fn, env) pair in any of its spellings: the lowered `ClosureTupleT`, a
  ## `.closure` proctype whose decl has not been rewritten yet, or a `.closure`
  ## iterator. A `.passive` iterator is not one — it lowers to a bare wrapper
  ## proctype.
  isLiftedClosureTuple(typ) or isClosureProcType(typ) or
    (typ.typeKind == ItertypeT and not procHasPragma(typ, PassiveP))

proc containsClosureProcType*(typ: Cursor): bool =
  ## Is there an un-rewritten `.closure` proctype or itertype anywhere in `typ`'s
  ## structure — the type itself, a tuple/array element, a param? Symbols
  ## are not followed: a nominal type's layout is its own decl's business.
  ## An already lowered `(closureTuple …)` counts as done.
  var n = typ
  if n.isTagLit:
    if isClosureProcType(n) or isClosureIterType(n): return true
    if isLiftedClosureTuple(n): return false
    n = sub(n) # throwaway copy; bounds the walk under vpr
    while n.hasMore:
      if containsClosureProcType(n): return true
      skip n
  result = false

# ---------------------------------------------------------------------
# The lowering
# ---------------------------------------------------------------------

proc lowerClosureProcTypes(dest: var TokenBuf; n: var Cursor)
proc emitIterTupleTypeFromParams*(dest: var TokenBuf; n: var Cursor; info: NifLineInfo)

proc addClosureTuple(dest: var TokenBuf; n: var Cursor) =
  ## Consume the `.closure` proctype at `n`; emit the `(closureTuple
  ## (proctype . (params <params> <env>) <ret> <pragmas>) (ref RootObj))`
  ## lambdalifting's `toProcType` would have made of it. Params and return
  ## type are lowered recursively, as `toProcType` does through `tre`: a
  ## closure whose own parameter is a closure takes that parameter as a
  ## tuple too.
  let info = n.info
  dest.copyIntoKind ClosureTupleT, info:
    dest.copyIntoKind ProctypeT, info:
      dest.addDotToken() # nilability tag
      n.into:
        skip n # nilability tag
        dest.copyIntoKind ParamsU, info:
          if n.kind == DotToken:
            inc n
          else:
            n.into:
              while n.hasMore:
                lowerClosureProcTypes(dest, n)
          addClosureEnvParam dest, info, SymId(0)
        lowerClosureProcTypes(dest, n) # return type
        dest.takeTree n # pragmas
    addRootRef dest, info

proc lowerClosureProcTypes(dest: var TokenBuf; n: var Cursor) =
  ## Copy the tree at `n`, replacing every un-rewritten `.closure` proctype
  ## or itertype in it by its tuple. An already lowered `(closureTuple …)` is
  ## copied as is: its fn slot keeps the `closure` pragma and must stay a bare
  ## proctype.
  if n.isTagLit:
    if isClosureProcType(n):
      addClosureTuple(dest, n)
    elif isClosureIterType(n):
      emitIterTupleTypeFromParams(dest, n, n.info)
    elif isLiftedClosureTuple(n):
      dest.takeTree n
    else:
      takeInto dest, n:
        while n.hasMore:
          lowerClosureProcTypes(dest, n)
  else:
    dest.takeTree n # an atom, with its line info

proc loweredClosureType*(typ: Cursor): TokenBuf =
  ## A copy of `typ` with every un-rewritten `.closure` proctype or itertype
  ## in it replaced by the (fn, env) tuple it stands for — the same shape
  ## lambdalifting gives the values of the type it does lower, so the
  ## structural keys (hook names, C type names) agree with them.
  result = createTokenBuf(32)
  var n = typ
  lowerClosureProcTypes(result, n)

proc closureValueType*(typ: Cursor): Cursor =
  ## `typ`, unless it holds an un-rewritten `.closure` proctype somewhere:
  ## then the lowered copy, so that a local declared with the result gets
  ## the tuple's layout in C rather than a bare function pointer — also
  ## inside a tuple of closures, or an array of them.
  if containsClosureProcType(typ):
    var buf = loweredClosureType(typ)
    result = cursorAt(buf, 0)
  else:
    result = typ

# ---------------------------------------------------------------------
# The iterator-value tuple
# ---------------------------------------------------------------------

proc emitIterTupleType*(dest: var TokenBuf; params, retType, pragmas: Cursor;
                       info: NifLineInfo) =
  ## Emit
  ##   `(closureTuple (proctype . (params <orig>... (param result ptr T) (param caller Continuation)) Continuation <pragmas>) (ref RootObj))`
  ## for an iterator with these params and this return type. `params` is the
  ## `(params ...)` tree or a dot token; all cursors are read-only peeks.
  ## `pragmas` are the iterator's own (nil when there are none): a `.raises`
  ## iterator's slot is its success tuple, the very mapping its init wrapper's
  ## signature gets from `patchParamList`.
  ##
  ## Parameter and return types are lowered as `loweredClosureType` lowers
  ## them, as `preLowerIter` has them: a `.closure` proctype or itertype
  ## among them becomes its tuple too.
  dest.copyIntoKind ClosureTupleT, info:
    dest.copyIntoKind ProctypeT, info:
      dest.addDotToken() # nilability tag
      dest.copyIntoKind ParamsU, info:
        if params.isTagLit:
          var p = params
          p = sub(p) # peek walk, never left
          while p.hasMore:
            assert isParamLike(p.substructureKind)
            takeInto dest, p:     # param tag
              dest.takeTree p       # name
              dest.takeTree p       # exported
              dest.takeTree p       # pragmas
              dest.add loweredClosureType(p) # type, as `preLowerIter` has it
              skip p
              dest.takeTree p       # default value
        # result becomes a ptr parameter (skipped when return type is void):
        if not (retType.isDotToken or retType.typeKind == VoidT):
          withResultParam dest, info:
            var ret = loweredClosureType(retType)
            if cursorIsNil(pragmas):
              dest.add ret
            else:
              addLengReturnType(dest, beginRead(ret), pragmas, info)
        # caller parameter is always last:
        addCallerParam dest, info
      dest.addSymUse pool.symId(ContinuationName), info
      # Pragmas: always emit `(pragmas (closure))` regardless of whether
      # the source itertype was `.closure` or `.passive`. Two reasons:
      #  (a) cps's `trProctype` re-walks types and treats ProctypeT with
      #      `(pragmas (passive))` as an unlifted passive proctype — it
      #      would wrap our already-lifted proctype in another result-ptr
      #      + caller-Continuation param pair, corrupting the type sym.
      #  (b) `(closure)` is the canonical "this is a closure-shaped fn
      #      pointer" marker used by `isClosure`, cps's `HconvX` path,
      #      etc. Both `.closure` and `.passive` iter values share the
      #      same tuple ABI, so they share the same lifted-tuple shape.
      dest.copyIntoKind PragmasU, info:
        dest.copyIntoKind ClosureP, info: discard
    addRootRef dest, info

proc emitIterTupleTypeFromParams*(dest: var TokenBuf; n: var Cursor; info: NifLineInfo) =
  ## `emitIterTupleType` for the `(itertype ...)` tree at `n`, which is
  ## consumed: the cursor is left past its closing ParRi.
  let leading = if n.typeKind == IteratorT: 4 else: 1 # a literal's declaration
  assert n.typeKind in {ItertypeT, IteratorT}
  var params = default(Cursor)
  var retType = default(Cursor)
  var pragmas = default(Cursor)
  n.into: # past itertype tag
    for _ in 1..leading:
      if n.hasMore: skip n # past nilability tag (name .. generics)
    assert n.hasMore, "itertype without params"
    params = n
    skip n
    assert n.hasMore, "itertype without a return type"
    retType = n
    skip n
    if n.hasMore:
      pragmas = n
    # the pragmas only decide the slot's type; drop them and anything else
    # (effects/body slots)
    while n.hasMore: skip n
  emitIterTupleType(dest, params, retType, pragmas, info)

proc emitIterCheck*(dest: var TokenBuf; name, check: string; action: TokenBuf;
                    info: NifLineInfo) =
  ## `let answer = check(); if answer: action`, `check` being a question about
  ## the iterator's frame that `system` answers. `cps` passes the frame.
  let answer = pool.symId(name)
  dest.copyIntoKind LetS, info:
    dest.addSymDef answer, info
    dest.addDotToken() # exported
    dest.addDotToken() # pragmas
    dest.addParPair BoolT, info
    dest.copyIntoKind CallX, info:
      dest.addSymUse pool.symId(check & ".0." & SystemModuleSuffix), info
  dest.copyIntoKind IteV, info:
    dest.addSymUse answer, info
    dest.copyIntoKind StmtsS, info:
      dest.add action
    dest.addDotToken() # no else
