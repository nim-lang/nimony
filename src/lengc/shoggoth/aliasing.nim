#
#
#        Lengc intra-procedural alias analysis
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this
#    distribution, for details about the copyright.
#

## Field-insensitive intra-procedural alias analysis for a single Leng proc
## body, over **nifcore** cursors. A copy joins may-alias classes when the
## transferred value can carry a pointer — including through a field or deref:
## after `x.obj = y` with `obj` a pointer, `x.obj.a = 3` mutates `y`, so `x`
## and `y` must be in the same class. Pointer-free copies (`obj.b = true`,
## `outparam.x = boolParam`) do not join: those write the dest object without
## making the source an alias of it. Two memory accesses may-alias iff the
## base symbols of their access paths land in the same class.
##
## This is the intra-procedural counterpart of the inter-procedural alias
## information carried by `(smry …)` function summaries; value-CSE uses both to
## invalidate only the cached loads a store or call can actually affect, instead
## of dropping the whole cache.
##
## **Type precision.** An assignment only needs to join the two sides when the
## value it transfers can carry a pointer; copying a `bool` creates no path
## between the two graphs. An integer can carry one: `cast[uint](p)` is still
## `p` to whoever casts it back. So `connect` consults the type navigator
## (`typenav.getType`) for the transferred value's type and skips the union for
## types that hold neither a pointer nor an integer. An unresolved/unknown type
## counts as pointer-bearing. Over-merging only loses CSE; under-merging misses
## an invalidation. Known gap: a `float` can carry a pointer's bits too
## (`cast[float](cast[uint](p))`), and copying one does not join.
##
## **`cast` vs `conv`.** `(conv)` is a typed conversion of the same value and
## is always unwrapped. `(cast)` is bit reinterpretation: pointer-to-pointer
## (and `addr` → ptr) still names the same graph, so those follow the inner
## like `conv`. A cast *to* a pointer-bearing type *from* a value that does
## not carry pointer identity (`cast[ptr T](4000)`, `cast[ptr T](intParam)`)
## forges a pointer to untracked memory. That sets `forged`: through-pointer
## stores in this body are treated as unknown (same as `writesGlobal` on the
## summary). Narrowing casts (`cast[byte](v)`) and ptr punning are not
## forging — marking every proc that uses `cast` would poison string/alloc.

import std / [tables, sets]
import ".." / ".." / "lib" / nifcoreparse   # re-exports nifcore
import ".." / ".." / "lib" / nifcdecl        # stmtKind/exprKind, tag enums
import ".." / nifmodules                      # MainModule (type context)
import ".." / typenav                         # getType / navigateToObjectBody / scopes

type
  Aliasing* = object
    parent: Table[SymId, SymId]   ## union-find; a symbol absent here is its own root
    forged*: bool                 ## a pointer-forging `cast` appears in the body
    foreign*: HashSet[SymId]      ## symbols bound from a call or an `instr`: a
                                  ## pointer whose origin the body does not show,
                                  ## which can name whatever a parameter or a
                                  ## global can

func firstChild(c: Cursor): Cursor {.inline.} =
  result = c
  inc result

# ---- type-based pointer test ----------------------------------------------

proc pointerBearing(m: ptr MainModule; typ: Cursor; ints: bool; depth = 0): bool =
  ## True if a value of `typ` may hold a pointer, so copying it can create
  ## aliasing. Pointer-free scalars return false; an unresolved/unknown type
  ## returns true (conservative — never miss an alias). `m == nil` skips
  ## named-type resolution (Symbol → true). `ints`: does an integer count, which
  ## may hold a pointer that some `cast` put there?
  if depth > 12 or cursorIsNil(typ): return true
  case typ.typeKind
  of IT, UT:
    result = ints
  of FT, CT, BoolT, EnumT, VoidT:
    result = false
  of PtrT, AptrT, ProctypeT, FlexarrayT:
    result = true
  of ArrayT:
    result = pointerBearing(m, firstChild(typ), ints, depth+1)   # element type
  of ObjectT, UnionT:
    result = false
    var body = typ
    body.into:
      if typ.typeKind == ObjectT and body.kind == Symbol:   # base type
        if pointerBearing(m, body, ints, depth+1): return true
        inc body
      while body.hasMore:
        if body.substructureKind == FldU:
          let fld = takeFieldDecl(body)
          if pointerBearing(m, fld.typ, ints, depth+1): return true
        elif isUnionBranch(body):
          # A discriminated-union branch holds its fields in a payload object.
          # Skipping it would report a variant whose only pointer lives in a
          # branch as pointer-free - an *under*-merge, which is exactly the
          # unsound direction for this analysis (a missed invalidation).
          let b = takeUnionBranch(body)
          if b.body.typeKind == ObjectT and pointerBearing(m, b.body, ints, depth+1):
            return true
        elif body.typeKind in {ObjectT, UnionT}:
          # Anonymous object/union nested in this body. Same reasoning: the
          # `skip` below would hide any pointer inside it.
          if pointerBearing(m, body, ints, depth+1): return true
          skip body
        else:
          skip body
  of NoType:
    if typ.kind == Symbol:
      if m == nil: return true
      let nb = navigateToObjectBody(m[], typ)
      result = nb.kind == Symbol or pointerBearing(m, nb, ints, depth+1)  # unresolved -> true
    else:
      result = true
  else:
    result = true   # err / params / anything unexpected -> conservative

proc sourceMayBePointer(m: ptr MainModule; n: Cursor): bool =
  ## True unless `n` is provably a pointer-free value. `(cast[uint](p))` and
  ## `(add (cast[uint](p)) n)` still carry `p`'s identity, even though their
  ## static type is an integer — pointer arithmetic is not forging.
  var n = n
  while n.kind == TagLit and n.exprKind == ParC:
    n = firstChild(n)
  case n.kind
  of Symbol, SymbolDef:
    if m != nil: result = pointerBearing(m, getType(m[], n), ints = false)
    else: result = true                 # no types: a symbol might be a pointer
  of IntLit, UIntLit, FloatLit, CharLit, StrLit:
    result = false
  of TagLit:
    case n.exprKind
    of AddrC, HaddrC, DerefC, PatC, NilC, CallC, InstrC:
      # `InstrC` for the same reason as `CallC`: a `volatileLoad` of a `ptr ptr T`
      # cell yields a pointer, and nothing about the node says otherwise.
      result = true
    of TrueC, FalseC, InfC, NeginfC, NanC, SizeofC, AlignofC, OffsetofC:
      result = false
    of ConvC, CastC:
      var inner = n
      inc inner
      skip inner                        # type; bits may still be a pointer
      result = sourceMayBePointer(m, inner)
    of DotC, AtC:
      if m != nil: result = pointerBearing(m, getType(m[], n), ints = false)
      else: result = sourceMayBePointer(m, firstChild(n))
    of AddC, SubC, BitandC, BitorC, BitxorC:
      result = false
      var r = n
      var idx = 0
      r.loopInto:
        # idx 0 is the result type; only operands can carry pointer identity.
        if idx > 0 and not result and sourceMayBePointer(m, r): result = true
        inc idx
        skip r
    else:
      if m != nil: result = pointerBearing(m, getType(m[], n), ints = false)
      else: result = true
  else:
    result = false

proc isForgingCast(m: ptr MainModule; c: Cursor): bool =
  ## `cast[ptr T](non-pointer)`: the pointee is outside every tracked graph.
  if c.kind != TagLit or c.exprKind != CastC: return false
  var t = firstChild(c)
  var inner = t
  skip inner
  result = pointerBearing(m, t, ints = false) and not sourceMayBePointer(m, inner)

func find*(a: var Aliasing; x: SymId): SymId =
  var r = x
  while true:
    let p = a.parent.getOrDefault(r, r)
    if p == r: break
    r = p
  var i = x                       # path compression
  while true:
    let p = a.parent.getOrDefault(i, i)
    if p == i or p == r: break
    a.parent[i] = r
    i = p
  result = r

func union*(a: var Aliasing; x, y: SymId) =
  let rx = find(a, x)
  let ry = find(a, y)
  if rx != ry: a.parent[rx] = ry

func mayAlias*(a: var Aliasing; x, y: SymId): bool {.inline.} =
  find(a, x) == find(a, y)

iterator members*(a: Aliasing): SymId =
  ## Every symbol an assignment joined with another; the rest are singletons.
  for x, p in a.parent.pairs:
    yield x
    yield p

# ---- access roots ---------------------------------------------------------

proc collectRoots(c: Cursor; roots: var seq[SymId]; called: var bool) =
  ## The base symbols whose memory the value/location at `c` may be rooted at.
  ## Memory accesses contribute their base; calls/constructors the union of
  ## their operands; an index expression does not contribute (it selects within
  ## the base, not a separate object). A forging `cast` contributes the
  ## inner integer, which may hold a pointer; `forged` covers the case that it
  ## came from elsewhere. `called` is set when the value comes from, or passes
  ## through, a call or an `instr`.
  case c.kind
  of Symbol, SymbolDef:
    roots.add symId(c)
  of TagLit:
    case c.exprKind
    of DotC, AtC, DerefC, PatC, AddrC, HaddrC:
      collectRoots(firstChild(c), roots, called)  # the base / addressed lvalue
    of ConvC, CastC:
      var r = c
      inc r
      skip r                                    # type
      collectRoots(r, roots, called)
    of BaseobjC:
      var r = c
      inc r
      skip r                                    # type
      skip r                                    # inheritance-depth intlit
      collectRoots(r, roots, called)
    of CallC, InstrC:
      called = true
      # An intrinsic's pointer operand escapes exactly as a call's does — that is
      # what `volatileStore(dest, x)` is.
      var r = c
      r.into:                                   # bounded to the call's children
        if r.hasMore: skip r                    # callee
        while r.hasMore:
          collectRoots(r, roots, called)
          skip r
    else:
      # constructors / aggregates / arithmetic: union of operand roots.
      var r = c
      r.loopInto:
        collectRoots(r, roots, called)
        skip r
  else:
    discard

proc accessRoots*(c: Cursor; roots: var seq[SymId]) =
  ## See `collectRoots`.
  var called = false
  collectRoots(c, roots, called)

# ---- build ----------------------------------------------------------------

proc noteForging(a: var Aliasing; m: ptr MainModule; n: Cursor) =
  if n.kind != TagLit: return
  if isForgingCast(m, n): a.forged = true
  var c = n
  c.loopInto:
    noteForging(a, m, c)
    skip c

proc connect(a: var Aliasing; m: ptr MainModule; destStart, srcStart: Cursor) =
  # Skip the union when the transferred value provably carries no pointer.
  # A pointer-bearing copy joins even through a field/deref: `x.obj = y`
  # (obj a pointer) makes `x.obj.a = 3` a write of `y`. Skipping those
  # dests was the value-copy rule, and it is unsound once a pointer flows.
  # A forging cast sets `forged` for the stores; it joins like any other copy,
  # because the inner integer may have been a pointer.
  noteForging(a, m, destStart)
  noteForging(a, m, srcStart)
  if m != nil and not pointerBearing(m, getType(m[], srcStart), ints = true):
    return
  var dr, sr: seq[SymId] = @[]
  accessRoots(destStart, dr)
  var called = false
  collectRoots(srcStart, sr, called)
  if called:
    for x in dr: a.foreign.incl x
  for x in dr:
    for y in sr: union(a, x, y)

proc walk(a: var Aliasing; m: ptr MainModule; n: var Cursor) =
  if not n.hasMore: return
  if n.kind != TagLit:
    inc n
    return
  case n.stmtKind
  of AsgnS:                        # (asgn dest src)
    var c = n
    var destStart, srcStart: Cursor
    c.into:
      destStart = c
      skip c
      srcStart = c
      while c.hasMore: skip c
    connect(a, m, destStart, srcStart)
    skip n
  of VarS, GvarS, TvarS, ConstS:   # (var name pragmas type init)
    var c = n
    var nameStart: Cursor
    var typeStart = default(Cursor)
    var initStart = default(Cursor)
    var haveInit = false
    c.into:
      nameStart = c
      skip c                       # name
      if c.hasMore: skip c         # pragmas
      if c.hasMore:
        typeStart = c
        skip c                     # type
      if c.hasMore:
        initStart = c
        haveInit = true
        while c.hasMore: skip c
    # Register the local's type so later `getType` can resolve uses of it
    # (mirrors how the C backend drives the typenav scopes).
    if m != nil and nameStart.kind == SymbolDef and not cursorIsNil(typeStart):
      m[].registerLocal(nameStart.symId, typeStart)
    if haveInit: connect(a, m, nameStart, initStart)
    skip n
  of ScopeS:                       # explicit lexical scope
    if m != nil: m[].openScope()
    n.loopInto:
      walk(a, m, n)
    if m != nil: m[].closeScope()
  else:
    if isForgingCast(m, n): a.forged = true
    n.loopInto:
      walk(a, m, n)

proc computeAliasing*(buf: var TokenBuf; m: ptr MainModule = nil): Aliasing =
  ## Build the alias partition for a proc body (flow-insensitive single pass).
  ## `m` is the module type context (with the proc's params already registered
  ## in the current scope by the caller); pass `nil` to fall back to the coarse,
  ## type-agnostic partition.
  result = Aliasing(parent: initTable[SymId, SymId](), forged: false,
                    foreign: initHashSet[SymId]())
  var n = beginRead(buf)
  walk(result, m, n)

# ---- self-tests ----------------------------------------------------------

when isMainModule:
  import std / assertions

  proc aliased(decls: string): bool =
    ## Are `a.0` and `b.0` in one class after these declarations?
    var buf = parseFromBuffer("(stmts " & decls & ")", "M", 100,
                              sharedTags = createLengTagPool())
    var m = MainModule(pool: buf.pool, tags: buf.tags,
                       builtinTypes: initTable[string, Cursor](),
                       current: TypeScope(locals: initTable[SymId, Cursor]()))
    var aa = computeAliasing(buf, addr m)
    result = mayAlias(aa, buf.pool.symId("a.0"), buf.pool.symId("b.0"))

  const pointerA = "(var :a.0 . (ptr (i 64)) .) "

  doAssert aliased(pointerA & "(var :b.0 . (ptr (i 64)) a.0)")
  # an integer made from a pointer, its copies, and a pointer made from it
  doAssert aliased(pointerA & "(var :b.0 . (u 64) (cast (u 64) a.0))")
  doAssert aliased(pointerA & "(var :u.0 . (u 64) (cast (u 64) a.0)) " &
    "(var :b.0 . (u 64) (add (u 64) u.0 8))")
  doAssert aliased("(var :a.0 . (u 64) .) " &
    "(var :b.0 . (ptr (i 64)) (cast (ptr (i 64)) a.0))")
  doAssert not aliased("(var :a.0 . (bool) .) (var :b.0 . (bool) a.0)")

  echo "aliasing.nim: all self-tests passed"
