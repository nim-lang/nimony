#       Nimony
# (c) Copyright 2025 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

import std/assertions
include ".." / lib / nifprelude
import ".." / nimony / [nimony_model, decls, sigmatch]
import ".." / lib / [treemangler, symparser]

type
  MangleMode* = enum
    Backend, Frontend


proc mangleProctype(b: var Mangler; n: var Cursor; mm: MangleMode): string

proc hasLiteralBounds(r: Cursor): bool =
  ## Whether the range type `r` has folded bounds. A routine instance's stub
  ## signature is only substituted, not checked, so an array length such as
  ## `S.len + 1` can still be an expression there; that range is mangled as
  ## written instead.
  var r = r
  inc r # rangetype
  skip r # base type
  result = r.isIntLit
  if result:
    inc r
    result = r.isIntLit

proc mangleImpl(b: var Mangler; c: var Cursor; mm: MangleMode) =
  ## Mangles the single tree/token at `c` and advances past it.
  case c.kind
  of TagLit:
    let tag {.cursor.} = globalTags.tags[c.cursorTagId]
    if c.substructureKind in {FldU, GfldU}:
      c.into:
        skip c, SkipName # name
        skip c, SkipExport # export marker
        skip c, SkipPragmas # pragmas
        mangleImpl b, c, mm # type is interesting
        skip c, SkipValue # value
    elif c.substructureKind == ParamU:
      # a parameter's name is not part of a proc type (#366)
      b.addTree(tag)
      c.into:
        skip c, SkipName # name
        while c.hasMore:
          mangleImpl b, c, mm
      b.endTree()
    elif c.typeKind == ArrayT:
      b.addTree tag
      c.into:
        mangleImpl b, c, mm # type is interesting
        if c.isTagLit and c.typeKind == RangetypeT and hasLiteralBounds(c):
          var first, last: int64
          c.into:
            skip c # type is irrelevant, we care about the length
            first = c.intVal
            inc c
            last = c.intVal
            inc c
          b.addIntLit(last - first + 1)
        while c.hasMore:
          mangleImpl b, c, mm
      b.endTree()
    elif c.typeKind in TupleTypes:
      b.addTree(tag)
      c.into:
        while c.hasMore:
          if c.substructureKind == KvU:
            c.into KvU:
              skip c, SkipName # name
              mangleImpl b, c, mm # type is interesting
              while c.hasMore: skip c, SkipFull
          else:
            mangleImpl b, c, mm
      b.endTree()
    elif c.typeKind in {UIntT, IntT, FloatT}:
      b.addTree(tag)
      c.into:
        # normalize bits
        assert c.isIntLit
        let bits = c.intVal
        if bits < 0 and b.bits >= 0:
          b.addIntLit(b.bits)
        else:
          b.addIntLit(bits)
        inc c
        while c.hasMore:
          mangleImpl b, c, mm
      b.endTree()
    elif mm == Backend and c.typeKind in {RefT, PtrT, CstringT, PointerT}:
      b.addTree(tag)
      c.into:
        # mangle children except nil annotations:
        while c.hasMore:
          if isNilAnnotation(c):
            skip c
          else:
            mangleImpl b, c, mm
      b.endTree()
    elif mm == Backend and c.typeKind in RoutineTypes:
      b.addRaw mangleProctype(b, c, mm)
    elif isNilAnnotation(c):
      # skip nil/notnil/unchecked annotations in type keys
      skip c
    else:
      b.addTree(tag)
      c.into:
        while c.hasMore:
          mangleImpl b, c, mm
      b.endTree()
  of Symbol:
    # Strip the owning module's suffix from nested generic-instance
    # symbols (`Foo.0.I<hash>.modname`). Two modules that instantiate
    # the same generic with the same arguments would otherwise produce
    # mangle keys that differ only in the inner instance's owning
    # module — and the `c.newTypes` cache + `genericTypeName` (used by
    # lengcgen.trAsNamedType *and* duplifier.injectDup) would mint a
    # separate `(type :\`t.0.I<key>...)` per importer. The strip applies
    # in both `Frontend` and `Backend` modes because the two callers
    # disagree about which mode they pass — keeping the names aligned
    # across them is the whole point.
    if pool.symIsInstantiation(c.symId):
      b.addSymbol(pool.symWithoutModule(c.symId))
    else:
      b.addSymbol(pool.symString(c.symId))
    inc c
  of SymbolDef:
    if pool.symIsInstantiation(c.symId):
      b.addSymbolDef(pool.symWithoutModule(c.symId))
    else:
      b.addSymbolDef(pool.symString(c.symId))
    inc c
  of StrLit:
    b.addStrLit(pool.strings[c.strId])
    inc c
  of IntLit:
    b.addIntLit(c.intVal)
    inc c
  of UIntLit:
    b.addUIntLit(c.uintVal)
    inc c
  of FloatLit:
    b.addFloatLit(c.floatVal)
    inc c
  of DotToken:
    b.addEmpty()
    inc c
  of CharLit:
    b.addCharLit(char c.uoperand)
    inc c
  of Ident:
    b.addIdent(pool.strings[c.strId])
    inc c
  of UnknownToken:
    b.addIdent "!unknown!"
    inc c
  of EofToken:
    b.addIdent "!eof!"
    inc c
  else:
    # ParRi/close (classic) or a stray suffix (nifcore); unreachable in a
    # well-formed walk since children are visited via `hasMore`.
    b.addIdent "!?!"
    inc c

proc takeMangle*(c: var Cursor; mm: MangleMode; bits = -1): string =
  var b = createMangler(30, bits)
  mangleImpl b, c, mm
  result = b.extract()

proc mangle*(c: Cursor; mm: MangleMode; bits = -1): string =
  var c = c
  takeMangle c, mm, bits

proc mangle*(b: var Mangler; c: Cursor; mm: MangleMode) =
  var c = c
  mangleImpl b, c, mm

proc mangleProctype(b: var Mangler; n: var Cursor; mm: MangleMode): string =
  let kind = n.typeKind
  var b = createMangler(60)
  n.into:
    skipRoutinePrefix n, kind
    if not n.isDotToken:
      n.into:  # (params …)
        while n.hasMore:
          let pa = takeLocal(n, SkipFinalParRi)
          assert isParamLike(pa.kind)
          mangle b, pa.typ, mm
    else:
      inc n, AnyType  # the `.` placeholder for missing params
    # also add return type:
    mangle b, n, Backend
    skip n
    # handle pragmas:
    let props = extractProcProps(n)
    b.addKeyw $props.cc
    b.addKeyw $props.usesRaises
    b.addKeyw $props.usesClosure
    result = b.extract()
    if n.hasMore:
      skip n # effects
      if n.hasMore:
        skip n # body
    if n.hasMore:
      bug "expected ')', but got: ", n
