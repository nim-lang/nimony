#
#
#           NIFC Loop Facts (nifcore)
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this
#    distribution, for details about the copyright.
#

## What the loop transforms (`memidioms`, `vectorizer`) must know before they
## evaluate something once that the loop evaluated in every iteration: which
## locals no store through a pointer can reach, and whether a value or a
## location is the same in every iteration of a loop.
##
## **Invariance.** A value is loop-invariant when nothing in it is written by
## the loop itself (the induction variable, the locals its body assigns) and
## no store of the loop can change what it reads. A value rooted at a local
## whose address is never taken cannot be reached by a store through a
## pointer. A load in it (a field behind a `deref`, a global) is protected by
## type-based aliasing (`storeMayWrite`).
##
## **The type-safety contract.** Type-based aliasing here assumes more than C
## does, because Nim code is type safe unless it casts:
##
## * Whoever holds a pointer to a `T` holds a pointer to a real `T`. A cast
##   in a callee is taken to be a low-level operation that restores type
##   safety before it returns (`alloc`, a float's bits as an integer).
## * Then a store reaches only locations of its own scalar type. The types
##   are told apart exactly: signedness matters (`int32` and `uint32` do not
##   alias), `char`, `bool` and `uint8` are three types, and unlike in C a
##   one-byte store is not special.
## * And an array element store (`(at A i)`, `(pat P i)` of a scalar type,
##   `ssElem`) reaches only array elements: without a cast there is no way to
##   index a pointer that aims at a plain field or variable. What it can still
##   reach is another element, or whatever a pointer points to, as
##   `addr a[i]` points to an element.
##
## An access whose address comes from a *punning cast* (`accessPunned`) loses
## the element rule: for it, and for the store if the store's address does,
## only the scalar types decide. A punning cast is a cast to a pointer type
## from an integer (address arithmetic) or from a pointer to another type. Two
## casts to a pointer keep the contract (`benignPointerCast`): an untyped
## `pointer` given its type (what `alloc` returns), and an array, or one of
## its elements, seen as an `UncheckedArray` of its own element type
## (`toOpenArray`).
##
## Provenance is followed through the body's locals (`Facts.punned`), inlined
## callees included, so a punning string routine inlined into a cast-free
## proc still has its own loops judged without the element rule. A pointer
## that travels through memory — stored into a heap object, loaded back — is
## trusted; so is what a call returns. What the contract gives up is the
## caller that type-puns (`cast[ptr UncheckedArray[byte]](addr obj)`) and
## hands both the pointer and `obj` to a proc that does not.
##
## An unresolved type aliases everything; all pointers alias each other.

import std / [tables, sets]
import ".." / ".." / "lib" / nifcoreparse   # re-exports nifcore
import ".." / ".." / "lib" / nifcdecl        # stmtKind/exprKind/typeKind/substructureKind
from ".." / ".." / "lib" / lengaa import lvalueRoot
import ".." / nifmodules                      # MainModule
import ".." / typenav                         # getType / navigateToObjectBody
from vmrewriter import subtreeEqual

when defined(nimony):
  type AssignedSet* = nil ptr HashSet[SymId]   ## nil: the loop writes only `iv`
else:
  type AssignedSet* = ptr HashSet[SymId]

type
  LeafKind* = enum
    ## The scalar types type-based aliasing distinguishes: width and
    ## signedness both matter, and no one-byte type is special.
    lkI8, lkU8, lkChar, lkBool, lkI16, lkU16, lkI32, lkU32, lkI64, lkU64,
    lkF32, lkF64, lkPtr, lkUnknown

  Leaves* = set[LeafKind]

  Facts* = object
    ## Proc-wide facts, gathered in one walk over the body first.
    locals*: HashSet[SymId]           ## params and every `var` the body declares
    addrTaken*: HashSet[SymId]        ## locals whose location escapes (`addr`/`haddr`)
    jumpedTo*: HashSet[SymId]         ## labels some `jmp` names
    writes*: HashSet[SymId]           ## locals some whole-symbol assignment writes
    inits*: Table[SymId, int]         ## a `var`'s initializer, by position
    punned*: HashSet[SymId]           ## locals that may hold, or contain, a
                                      ## pointer a punning cast made

  StoreShape* = enum
    ## Where the loop's stores go, for the type-safe rules.
    ssAny                             ## fields, whole objects, anything
    ssElem                            ## scalar array elements only

  Invariance* = object
    ## What one loop can change, for `invariantValue`/`invariantLoc`, which
    ## read it together with the `Facts` of the proc the loop is in.
    m*: ptr MainModule                ## the type context, scope at the loop
    iv*: SymId                        ## the induction variable
    assigned*: AssignedSet            ## every local the loop writes; nil when
                                      ## that is only `iv`
    stored*: Leaves                   ## what the loop's stores write
    storeShape*: StoreShape           ## and where
    storePunned*: bool                ## the store's address comes from a punning
                                      ## cast (`accessPunned`)

# ---- proc-wide facts -------------------------------------------------------

type
  Gatherer = object
    ## The walk's own state: `typenav` has no scope for the body's locals
    ## while the facts are gathered, so the walk keeps their declared types.
    m: ptr MainModule                 ## resolves named types
    declTypes: Table[SymId, Cursor]   ## params and the locals declared so far
    flows: seq[Flow]                  ## every value a local receives

  Flow = object
    ## `dest` receives `src` (an initializer or an assignment to `dest` or to
    ## part of it); `direct`: `src` contains a punning cast itself.
    dest: SymId
    src: Cursor
    direct: bool

proc bodyOf(g: Gatherer; t: Cursor): Cursor =
  ## The structural type behind `t`; `default(Cursor)` for an unknown type
  ## (`typeOf`'s answer).
  if not t.hasMore or t.kind == TagLit: t
  else: navigateToObjectBody(g.m[], t)

func isTypeTag(t: Cursor; kinds: set[LengType]): bool {.inline.} =
  t.hasMore and t.kind == TagLit and t.typeKind in kinds

proc typeOf(g: Gatherer; n: Cursor): Cursor =
  ## The type of `n` as far as the walk knows it: `default(Cursor)` if not.
  result = default(Cursor)
  case n.kind
  of Symbol:
    if g.declTypes.hasKey(n.symId): result = g.declTypes.getOrDefault(n.symId)
    else: result = getType(g.m[], n)
  of TagLit:
    case n.exprKind
    of ConvC, CastC: result = n.childCursor
    of ParC: result = typeOf(g, n.childCursor)
    of AtC, PatC, DerefC:
      # the element / pointee type comes first in an array / pointer type
      let t = typeOf(g, n.childCursor)
      if t.hasMore:
        let b = bodyOf(g, t)
        if isTypeTag(b, {ArrayT, FlexarrayT, PtrT, AptrT}):
          result = b.childCursor
    else:
      result = getType(g.m[], n)
  else: discard

proc isPointerType(g: Gatherer; t: Cursor): bool =
  ## An unresolved type might be a pointer.
  let b = bodyOf(g, t)
  result = not (b.hasMore and b.kind == TagLit) or b.typeKind in {PtrT, AptrT}

proc benignPointerCast(g: Gatherer; n: Cursor): bool =
  ## `(cast T x)` with `T` a pointer type keeps the type-safety contract: `x`
  ## is an untyped `pointer` (raw memory getting its type), or `T` is
  ## `(aptr E)` / `(ptr E)` and `x` is the address of an `E` element of an
  ## array or of a whole `array[…, E]`. `(ptr E)` of any `E` location is what
  ## `addr` gives anyway.
  var c = n.childCursor
  let target = bodyOf(g, c)
  skip c
  result = false
  if isTypeTag(target, {PtrT, AptrT}) and c.hasMore:
    let elem = target.childCursor
    let src = bodyOf(g, typeOf(g, c))
    if isTypeTag(src, {PtrT}) and isTypeTag(src.childCursor, {VoidT}):
      result = true                           # `pointer`
    elif c.kind == TagLit and c.exprKind in {AddrC, HaddrC}:
      let x = c.childCursor
      let xt = typeOf(g, x)
      if xt.hasMore:
        let isElem = x.kind == TagLit and x.exprKind in {AtC, PatC}
        if subtreeEqual(xt, elem):
          result = target.typeKind == PtrT or isElem
        else:
          let xb = bodyOf(g, xt)
          result = isTypeTag(xb, {ArrayT}) and subtreeEqual(xb.childCursor, elem)

proc hasPunningCast(g: Gatherer; n: Cursor): bool =
  ## Does the value `n` contain a cast that makes a pointer breaking the
  ## contract?
  result = false
  if n.kind == TagLit:
    if n.exprKind == CastC and isPointerType(g, n.childCursor) and
       not benignPointerCast(g, n):
      result = true
      when defined(loopFactsDbg):
        var db = createTokenBuf(8, n.pool, n.tags)
        db.addSubtree n
        echo "loopfacts: punning cast: ", toString(db)
    else:
      var c = n
      c.loopInto:
        if not result: result = hasPunningCast(g, c)
        skip c

proc addFlow(g: var Gatherer; dest: SymId; src: Cursor) =
  if dest != SymId(0):
    g.flows.add Flow(dest: dest, src: src, direct: hasPunningCast(g, src))

proc gather(f: var Facts; g: var Gatherer; buf: TokenBuf; n: Cursor) =
  if n.kind != TagLit: return
  case n.stmtKind
  of JmpS:
    let l = n.childCursor
    if l.kind == Symbol: f.jumpedTo.incl l.symId
  of AsgnS, KeepovfS:
    let lhs = n.childCursor
    if lhs.kind == Symbol: f.writes.incl lhs.symId
    var rhs = lhs
    skip rhs
    if rhs.hasMore: addFlow(g, lvalueRoot(lhs), rhs)
  of VarS:
    var c = n
    let decl = takeVarDecl(c)
    if decl.name.kind == SymbolDef:
      f.locals.incl decl.name.symId
      if decl.typ.kind != DotToken: g.declTypes[decl.name.symId] = decl.typ
      if decl.value.kind != DotToken:
        f.inits[decl.name.symId] = cursorToPosition(buf, decl.value)
        addFlow(g, decl.name.symId, decl.value)
  else:
    if n.exprKind in {AddrC, HaddrC}:
      let r = lvalueRoot(n.childCursor)
      if r != SymId(0): f.addrTaken.incl r
  var it = n
  it.into:
    while it.hasMore:
      gather(f, g, buf, it)
      skip it

proc mentionsAny(n: Cursor; syms: HashSet[SymId]): bool =
  case n.kind
  of Symbol: result = n.symId in syms
  of TagLit:
    result = false
    var c = n
    c.loopInto:
      if not result: result = mentionsAny(c, syms)
      skip c
  else: result = false

proc gatherFacts*(buf: var TokenBuf; params: Cursor; m: ptr MainModule): Facts =
  ## The facts of the proc body `buf` with the parameter list `params`
  ## (`default(Cursor)` when the caller has none to give). `m` resolves the
  ## named types casts go to.
  result = Facts()
  var g = Gatherer(m: m)
  if params.hasMore and params.kind == TagLit:
    var p = params
    p.loopInto:
      if p.substructureKind == ParamU:
        let d = takeParamDecl(p)
        if d.name.kind == SymbolDef:
          result.locals.incl d.name.symId
          if d.typ.kind != DotToken: g.declTypes[d.name.symId] = d.typ
      else:
        skip p
  var n = beginRead(buf)
  gather(result, g, buf, n)
  endRead n
  # provenance: a local is punned once any value it receives is
  for fl in g.flows:
    if fl.direct: result.punned.incl fl.dest
  var changed = result.punned.len > 0
  while changed:
    changed = false
    for fl in g.flows:
      if fl.dest notin result.punned and mentionsAny(fl.src, result.punned):
        result.punned.incl fl.dest
        changed = true

proc pointerPunned(f: Facts; e: Cursor): bool =
  ## May the pointer value `e` come from a punning cast? A cast spelled inside
  ## `e` is taken for one: without the declared types of the walk, benign casts
  ## cannot be told apart here.
  case e.kind
  of Symbol: result = e.symId in f.punned
  of TagLit:
    if e.exprKind == CastC:
      let t = e.childCursor
      result = t.kind != TagLit or t.typeKind in {PtrT, AptrT, NoType}
    else:
      result = false
    var c = e
    c.loopInto:
      if not result: result = pointerPunned(f, c)
      skip c
  else: result = false

proc accessPunned*(f: Facts; n: Cursor): bool =
  ## Does the address of the location `n` come from a punning cast? A
  ## variable, a field of one, and an element of an array in one are reached
  ## directly; a location behind a pointer as the pointer was made.
  case n.kind
  of Symbol: result = false
  of TagLit:
    case n.exprKind
    of DotC, ParC, AtC: result = accessPunned(f, n.childCursor)
    of DerefC, PatC: result = pointerPunned(f, n.childCursor)
    else: result = true                       # a reinterpreted lvalue, or unknown
  else: result = true

func safeLocal*(f: Facts; sym: SymId): bool {.inline.} =
  ## A param or local whose address is never taken: no store through a
  ## pointer reaches it.
  sym in f.locals and sym notin f.addrTaken

# ---- types -----------------------------------------------------------------

proc leavesOf*(m: ptr MainModule; t: Cursor; depth = 0): Leaves =
  ## The scalar classes a value of type `t` consists of.
  if depth > 16: return {lkUnknown}
  let b = navigateToObjectBody(m[], t)
  if b.kind != TagLit: return {lkUnknown}
  case b.typeKind
  of CT: {lkChar}
  of IT, UT:
    let bits = b.childCursor
    if bits.kind != IntLit: return {lkUnknown}
    let signed = b.typeKind == IT
    case intVal(bits)
    of 8: (if signed: {lkI8} else: {lkU8})
    of 16: (if signed: {lkI16} else: {lkU16})
    of 32: (if signed: {lkI32} else: {lkU32})
    of 64: (if signed: {lkI64} else: {lkU64})
    else:                                     # `(i -1)`: the target's word
      (if signed: {lkI32, lkI64} else: {lkU32, lkU64})
  of BoolT: {lkBool}
  of FT:
    let bits = b.childCursor
    if bits.kind == IntLit and intVal(bits) == 32: {lkF32}
    elif bits.kind == IntLit and intVal(bits) == 64: {lkF64}
    else: {lkUnknown}
  of PtrT, AptrT, ProctypeT: {lkPtr}
  of EnumT, ArrayT, FlexarrayT:               # the base / element type comes first
    leavesOf(m, b.childCursor, depth + 1)
  of ObjectT, UnionT:
    var res: Leaves = {}
    var c = b.childCursor
    if b.typeKind == ObjectT and c.hasMore:
      if c.kind != DotToken: res.incl leavesOf(m, c, depth + 1)   # the base object
      skip c
    while c.hasMore:
      if c.kind == TagLit and c.substructureKind == FldU:
        var f = c.childCursor
        skip f                                # name
        if f.hasMore: skip f                  # pragmas
        if f.hasMore: res.incl leavesOf(m, f, depth + 1)
        else: res.incl lkUnknown
      elif c.kind != DotToken:
        res.incl lkUnknown                    # a case-object branch: not modelled
      skip c
    res
  else: {lkUnknown}

func mayClobber*(stored, loaded: Leaves): bool {.inline.} =
  ## Can a store of `stored` change a location of type `loaded`? Only when
  ## they share a scalar type. A loop that stores nothing (`stored == {}`, a
  ## pure reduction) changes nothing.
  stored != {} and
    (lkUnknown in stored + loaded or stored * loaded != {})

proc elemStoreReaches(n: Cursor): bool =
  ## Can an array element store write the location `n`, neither of them
  ## punned?
  ## Only when `n` is an element itself or is reached through a pointer; a
  ## plain variable or an object's field is never an element of an array of
  ## scalars.
  var c = n
  while c.kind == TagLit and c.exprKind == ParC: c = c.childCursor
  result = c.kind == TagLit and c.exprKind in {AtC, PatC, DerefC}

proc storeMayWrite*(f: Facts; v: Invariance; n: Cursor): bool =
  ## Can one of the loop's stores change the location `n`? The type-safety
  ## contract in the module header says which rules apply.
  if v.storeShape == ssElem and not v.storePunned and
     not elemStoreReaches(n) and not accessPunned(f, n):
    result = false
  else:
    result = mayClobber(v.stored, leavesOf(v.m, getType(v.m[], n)))

# ---- loop invariance -------------------------------------------------------

func isVariant(v: Invariance; sym: SymId): bool {.inline.} =
  result = sym == v.iv
  if not result:
    let a = v.assigned
    if a != nil: result = sym in a[]

proc invariantValue*(f: Facts; v: Invariance; n: Cursor): bool
proc invariantLoc*(f: Facts; v: Invariance; n: Cursor): bool =
  ## The address of location `n` is the same in every iteration.
  case n.kind
  of Symbol: not v.isVariant(n.symId)
  of TagLit:
    case n.exprKind
    of DotC, ParC: invariantLoc(f, v, n.childCursor)
    of AtC:
      var c = n.childCursor
      let base = c
      skip c
      invariantLoc(f, v, base) and invariantValue(f, v, c)
    of DerefC: invariantValue(f, v, n.childCursor)
    of PatC:
      var c = n.childCursor
      let base = c
      skip c
      invariantValue(f, v, base) and invariantValue(f, v, c)
    else: false
  else: false

proc invariantValue*(f: Facts; v: Invariance; n: Cursor): bool =
  ## The value of `n` is the same in every iteration: nothing in it is written
  ## by the loop, and no store of the loop can change what it reads.
  case n.kind
  of IntLit, UIntLit, CharLit, FloatLit: true
  of Symbol:
    let sym = n.symId
    if v.isVariant(sym): false
    elif f.safeLocal(sym): true
    else:
      # A global, a proc, or a local whose address escaped: a store reaches
      # it only if the types allow it.
      not storeMayWrite(f, v, n)
  of TagLit:
    case n.exprKind
    of SufC, ParC: invariantValue(f, v, n.childCursor)
    of ConvC, CastC:
      var c = n.childCursor
      skip c                                  # the type
      invariantValue(f, v, c)
    of AddC, SubC, MulC, DivC, ModC, ShlC, ShrC, BitandC, BitorC, BitxorC,
       NegC, BitnotC:
      var c = n.childCursor
      skip c                                  # the type
      var res = true
      while res and c.hasMore:
        res = invariantValue(f, v, c)
        skip c
      res
    of AddrC, HaddrC: invariantLoc(f, v, n.childCursor)
    of DotC, AtC, DerefC, PatC:
      # A load. Its address must not move, and the stores must not be able to
      # write what it reads — unless it reads a local's own storage, which no
      # store through a pointer reaches.
      let r = lvalueRoot(n)
      invariantLoc(f, v, n) and
        ((r != SymId(0) and f.safeLocal(r) and n.exprKind in {DotC, AtC}) or
         not storeMayWrite(f, v, n))
    else: false
  else: false
