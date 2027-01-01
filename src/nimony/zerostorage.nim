#       Nimony
# (c) Copyright 2026 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

## Whether zeroed memory is a value of a type. `contracts_fir` asks this about a global
## that has no initial value.

import std / [assertions, tables]

include ".." / lib / nifprelude
include ".." / lib / compat2

import nimony_model, programs, decls, typenav, xints

func markedAs*(t: Cursor; mark: NimonyOther): bool =
  # Look through value-passing wrappers like `sink`/`mut`/`lent`/`out`:
  # they don't change a value's nilability, only how it's passed. Without
  # this, a `sink (ref T notnil)` parameter looked nilable, and NJ asked
  # for a non-nil proof on a value the type system already guarantees.
  var t = t
  while t.typeKind in {SinkT, MutT, LentT, OutT, OwnedT}:
    inc t
  result = false
  case t.typeKind
  of PtrT, RefT:
    var e = t.childCursor
    skip e # base type
    if e.hasMore and e.substructureKind == mark:
      result = true
  of CstringT, PointerT:
    let e = t.childCursor
    # no base type
    if e.hasMore and e.substructureKind == mark:
      result = true
  of ProctypeT, ItertypeT:
    # `(proctype <NilTag> (params) RetType <Pragmas>)`. The nilability marker is
    # at slot 0, and `(itertype ...)` mirrors that shape exactly (doc/tags.md):
    # a first-class closure-iterator value is a pointer pair like any other
    # closure, so it is not-nil by default the same way.
    let e = t.childCursor
    if e.substructureKind == mark:
      result = true
  else:
    discard

proc staticRangeBounds*(typ: Cursor; lo, hi: var xint): bool =
  ## Extract the statically-known integer bounds of a `range[lo..hi]` type,
  ## resolving a named range type (a `Symbol`) to its definition. Returns false
  ## for non-range or non-static ranges (which the caller leaves untouched).
  var t = typ
  var guard = 0
  while t.isSymbol and guard < 8:
    let s = tryLoadSym(t.symId)
    if s.status != LacksNothing or s.decl.symKind != TypeY: return false
    t = asTypeDecl(s.decl).body
    inc guard
  if t.typeKind != RangetypeT: return false
  var r = t
  inc r        # skip rangetype tag
  skip r       # skip base type
  case r.kind
  of IntLit: lo = createXint(r.intVal)
  of UIntLit: lo = createXint(r.uintVal)
  else: return false
  inc r
  case r.kind
  of IntLit: hi = createXint(r.intVal)
  of UIntLit: hi = createXint(r.uintVal)
  else: return false
  result = lo <= hi

proc typeDeclBody(moduleTypes: Table[SymId, Cursor]; s: SymId): Cursor =
  ## The body of the `type` section `s` names, or a nil cursor when it cannot
  ## be reached. A type declared in the module under analysis is not written
  ## out yet, so `tryLoadSym` cannot see it -- `collectAccessors` of `contracts_fir` put it in
  ## `moduleTypes` for exactly this reason.
  if moduleTypes.hasKey(s):
    result = asTypeDecl(moduleTypes.getOrQuit(s)).body
  else:
    let decl = tryLoadSym(s)
    if decl.status == LacksNothing and decl.decl.symKind == TypeY:
      result = asTypeDecl(decl.decl).body
    else:
      result = default(Cursor)

func isEmptyArrayRange(idx: Cursor): bool =
  ## `array[0, T]` holds no element, so it has a default value whatever `T`
  ## says -- its index range is written `lo .. lo-1`, the one range with no
  ## members. Only literal bounds are read: a range that has to be folded is
  ## not worth an answer here, and answering "not empty" only ever keeps the
  ## caller asking about the element type.
  var r = idx
  if r.typeKind != RangetypeT: return false
  r = sub(r)
  skip r # the base type
  if not r.isIntLit: return false
  let lo = r.intVal
  skip r
  if not r.isIntLit: return false
  result = r.intVal < lo

type
  ZeroedStorage* = enum
    ## What zeroed storage of a type reads as.
    IsAValue       ## a value of the type
    IsNil          ## `nil` in a not-nil pointer
    IsOutOfRange   ## 0 in a `range` that excludes it
    IsNoEnumValue  ## an ordinal 0 that no field of the enum has

func enumHasZero(body: Cursor): bool =
  let edecl = asEnumDecl(body)
  var field = edecl.body
  result = false
  field.into:
    skip field # base type
    if edecl.kind == AnumT:
      skip field # owner type sym
    while field.hasMore:
      if field.substructureKind == EfldU:
        var val = asLocal(field).val
        inc val # skip tuple tag
        if (val.kind == IntLit and val.intVal == 0) or
           (val.kind == UIntLit and val.uintVal == 0'u64):
          return true
      skip field

proc zeroedStorage*(moduleTypes: Table[SymId, Cursor]; typ: Cursor; depth = 0): ZeroedStorage =
  ## Does zeroed memory spell a value of `typ`? A not-nil pointer reads as
  ## `nil`, a `range[1..3]` as 0, an enum whose fields start at 1 as an
  ## ordinal no field has: each is a value its type rules out, and the engine
  ## trusts the type (a value of `range[1..3]` indexes `a[x - 1]` unchecked).
  ## Everything built out of one inherits the answer -- an array element, a
  ## tuple slot, an object field -- so `array[8, NotNilRef]` states eight
  ## non-nil refs and zeroed storage gives eight nils.
  ##
  ## Unreachable and over-deep types answer `IsAValue`: the question is asked
  ## to report a violation, and a type we could not read is not evidence of one.
  result = IsAValue
  if depth > 20: return
  var t = typ
  while t.typeKind in {MutT, LentT, SinkT, OutT, OwnedT}:
    inc t
  var guard = 0
  while t.isSymbol and guard < 8:
    let body = typeDeclBody(moduleTypes, t.symId)
    if cursorIsNil(body): return
    t = body
    inc guard
  case t.typeKind
  of RefT, PtrT, CstringT, PointerT, ProctypeT, ItertypeT:
    # The pointee is not walked: what the storage holds is the pointer, and
    # `nil` is a fine default for one that is allowed to be nil. (`markedAs`
    # does not read an `itertype`'s marker yet, so an iterator value answers
    # "has a default" here whatever it says; listing the tag keeps the two in
    # step for when it does.)
    if markedAs(t, NotnilU): result = IsNil
  of RangetypeT:
    var lo = zero()
    var hi = zero()
    if staticRangeBounds(t, lo, hi) and (zero() < lo or hi < zero()):
      result = IsOutOfRange
  of EnumT, HoleyEnumT, AnumT:
    if not enumHasZero(t): result = IsNoEnumValue
  of ArrayT:
    # `(array T IndexT)`.
    var e = t
    e = sub(e)
    var idx = e
    skip idx
    if isEmptyArrayRange(idx): return
    result = zeroedStorage(moduleTypes, e, depth+1)
  of DistinctT:
    var e = t
    e = sub(e)
    result = zeroedStorage(moduleTypes, e, depth+1)
  of ClosureTupleT:
    # What hexer makes of a closure. It does not say any more whether it may be nil.
    result = IsNil
  of TupleT:
    var f = t
    f = sub(f)
    while f.hasMore:
      result = zeroedStorage(moduleTypes, getTupleFieldType(f), depth+1)
      if result != IsAValue: return
      skip f
  of ObjectT:
    var f = t
    f = sub(f)
    var base = f
    if base.typeKind in {RefT, PtrT}: inc base
    skip f # the inheritance slot
    if base.kind != DotToken:
      result = zeroedStorage(moduleTypes, base, depth+1)
      if result != IsAValue: return
    var iter = initObjFieldIter()
    while nextField(iter, f):
      let field = takeLocal(f, SkipFinalParRi)
      if field.kind in {FldY, GfldY}:
        # A field's declared default (`x: R = 2`) does not count: a global
        # without an initializer is zeroed, field defaults included. A variant
        # object is walked branch by branch, which over-reports rather than
        # under-reports -- the branch that is not taken still occupies the
        # storage.
        result = zeroedStorage(moduleTypes, field.typ, depth+1)
        if result != IsAValue: return
      else:
        skip f
  else:
    discard

func reason*(z: ZeroedStorage): string =
  ## What to tell about a type whose zeroed storage is not a value of it.
  result = case z
    of IsNil: "it contains a not-nil pointer"
    of IsOutOfRange: "it contains a range that excludes 0"
    of IsNoEnumValue: "it contains an enum without a field of ordinal 0"
    of IsAValue: ""
