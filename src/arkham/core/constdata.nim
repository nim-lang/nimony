#
#           Arkham — native code generator for Leng
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#


## Constants that become DATA rather than instructions.
##
## A `const` blob, a global’s initializer, a float literal’s exact bits. The
## interesting cases are the ones that cannot be bytes yet: a pointer field
## inside a blob names a symbol whose address is a layout fact, so it is emitted
## as a relocation for nifasm to bake in.

import std / [assertions, tables]

import nifcore, nifcdecl
import asmslots, programs
import asmbuf, context
import diag


# ── static constant data layout (shared) ───────────────────────────────────
# Lower a Leng compile-time constant (`scalar` / `(oconstr …)` / `(aconstr …)` /
# string) to the raw little-endian bytes of its in-memory representation, so a
# backend can emit it as one read-only `(rodata …)` blob instead of zeroing
# `.bss` and running an initialiser at entry. Arch-neutral: the layout follows
# the same `typeSizeAlign` the ABI uses.

proc specialFloatBits*(ek: LengExpr; bits: int): int64 =
  ## IEEE-754 bit pattern of `(inf)` / `(-inf)` / `(nan)` at `bits` width. Both
  ## backends materialize these through a GPR: the exponent-all-ones patterns are
  ## outside what either ISA's float immediate encoding reaches (a64's `fmov`
  ## 8-bit immediate covers normal values only; x64 has no float immediate at
  ## all). `nan` is the quiet NaN — the sign bit is clear and the payload is the
  ## leading quiet bit, matching what every other backend emits for it.
  if bits == 32:
    case ek
    of InfC: 0x7F80_0000'i64
    of NeginfC: 0xFF80_0000'i64
    else: 0x7FC0_0000'i64
  else:
    case ek
    of InfC: 0x7FF0_0000_0000_0000'i64
    of NeginfC: cast[int64](0xFFF0_0000_0000_0000'u64)
    else: 0x7FF8_0000_0000_0000'i64

proc constLitBits*(c: Cursor): uint64 =
  ## Raw bits of a scalar literal, unwrapping `(suf value "type")` / `(par …)` and
  ## reinterprets `(cast Type value)` (e.g. `cast[ptr CFile](1)` collapses to the bits
  ## of `1`). A `(conv Type value)` is value-preserving for a same-class conversion, but
  ## a class-CHANGING conversion — int↔float — is a NUMERIC conversion (`(conv (f 64) 123)`
  ## ⇒ the bits of `123.0`, NOT of the integer `123`), so the outermost conv's target
  ## class is tracked and applied to the base literal.
  var v = c
  var convTargetFloat = -1                             # -1 unknown / 0 int-class / 1 float-class
  while v.kind == TagLit and v.exprKind in {SufC, ParC, CastC, ConvC}:
    if v.exprKind == ConvC:
      var t = v; inc t                                 # → target type
      if convTargetFloat < 0:                          # remember the OUTERMOST conv's target class
        convTargetFloat = (if t.kind == TagLit and t.typeKind == FT: 1 else: 0)
      skip t; v = t                                    # → the wrapped value
    elif v.exprKind == CastC: (inc v; skip v)          # bit-reinterpret: past tag + target type
    else: inc v                                        # suf/par: descend to the wrapped value
  var rawFloat = false
  case v.kind
  of IntLit:   result = cast[uint64](intVal(v))
  of UIntLit:  result = uintVal(v)
  of CharLit:  result = uint64(ord(charLit(v)))
  of FloatLit: (result = cast[uint64](floatVal(v)); rawFloat = true)
  of TagLit:
    case v.exprKind
    of TrueC:  result = 1'u64
    of FalseC: result = 0'u64
    of NilC:   result = 0'u64
    of NegC:   (inc v; result = cast[uint64](-cast[int64](constLitBits(v))))
    of InfC, NeginfC, NanC:
      # Always the f64 pattern; the FT case of `constToBytes` narrows it when the
      # constant's type is `(f 32)`, exactly as it does for a plain float literal.
      result = cast[uint64](specialFloatBits(v.exprKind, 64)); rawFloat = true
    else: raiseAssert "arkham const: unsupported scalar " & $v.exprKind
  else: raiseAssert "arkham const: unsupported literal kind " & $v.kind
  # Apply a class-changing int↔float conversion against the base literal's class.
  if convTargetFloat == 1 and not rawFloat:
    result = cast[uint64](float64(cast[int64](result)))   # int → float (123 ⇒ 123.0)
  elif convTargetFloat == 0 and rawFloat:
    result = cast[uint64](int64(cast[float64](result)))   # float → int (truncating)

proc branchImm*(c: var Cursor): int64 =
  ## A Leng `BranchValue` for a `case`: a Number / CharLiteral / `(true)` / `(false)`
  ## or a typed/wrapped constant `(suf 3 +Enum)` / `(cast …)` / `(neg …)`. Advance
  ## past it. (Symbol branch values — enum consts — are not yet supported.) Shared
  ## by both backends; wrapped forms unwrap through `constLitBits`.
  case c.kind
  of IntLit:  result = intVal(c); inc c
  of UIntLit: result = cast[int64](uintVal(c)); inc c
  of CharLit: result = int64(ord(charLit(c))); inc c
  of TagLit:
    case c.exprKind
    of TrueC:  result = 1; skip c
    of FalseC: result = 0; skip c
    of SufC, ParC, CastC, ConvC, NegC:                  # typed/wrapped enum-or-int
      result = cast[int64](constLitBits(c)); skip c     # `(suf 3 +Enum)` → 3
    else: raiseAssert "arkham: unsupported case branch value: " & $c.exprKind
  else: raiseAssert "arkham: unsupported case branch value kind: " & $c.kind

proc isConstScalarInit*(c: Cursor): bool =
  ## Whether an initializer is a compile-time-constant SCALAR — a literal, a
  ## bool/nil literal, or a (negate / cast / conv / suf / par) wrapping one. Such a
  ## gvar initializer can be laid out as static data (see the backend `genGlobal`),
  ## so it is correct even for a FOREIGN module's gvar in a bundle, where the
  ## module's entry-time initializer code never runs. (Aggregate constructors and
  ## address-of initializers — which need a relocation — are NOT covered here.)
  var v = c
  while v.kind == TagLit and v.exprKind in {SufC, ParC, CastC, ConvC, NegC}:
    if v.exprKind in {CastC, ConvC}: (inc v; skip v)   # past the tag + target type
    else: inc v                                        # descend to the wrapped value
  case v.kind
  of IntLit, UIntLit, CharLit, FloatLit: true
  of TagLit: v.exprKind in {TrueC, FalseC, NilC, InfC, NeginfC, NanC}
  else: false

# ── what a symbol in static data means ──────────────────────────────────────
#
# A symbol means its VALUE, in static data exactly as in code. Two kinds of
# symbol have a value that is known before anything runs:
#
#  * a proc: its value is its code address, a link-time constant (a reloc);
#  * a `const`: its value is its own initializer, laid out in place.
#
# Anything else (a gvar, a tvar) has a value only at run time, so it is not
# static data. An ADDRESS is always spelled `(addr sym)`: there is no "a symbol in
# a pointer-typed slot means its address" rule, because an array never decays to
# a pointer in Leng.

proc constValue(p: var Program; s: SymId): Cursor =
  ## The initializer of `s` if it names a module-level `const` with a value — this
  ## module's or a foreign one; else a nil cursor.
  result = default(Cursor)
  var d = default(Cursor)
  if p.globals.hasKey(s):
    d = p.globals.getOrQuit(s)
  elif p.tvars.hasKey(s) or p.callTarget.hasKey(s):
    return
  else:
    var found = false
    d = lookupForeignDecl(p, s, found)
    if not found: return
  if d.kind != TagLit or d.stmtKind != ConstS: return
  inc d; skip d; skip d; skip d                      # const: tag, name, pragmas, type
  if d.kind != ParRi and d.kind != DotToken: result = d

proc isProcSym(p: var Program; s: SymId): bool =
  ## Does `s` name a proc (this module's, an importc one, or a foreign one)?
  if p.callTarget.hasKey(s): return not p.callTarget.getOrQuit(s).indirect
  if p.globals.hasKey(s) or p.tvars.hasKey(s): return false
  var found = false
  let d = lookupForeignDecl(p, s, found)
  result = found and d.stmtKind == ProcS

proc peelWrappers(c: Cursor): Cursor =
  ## Past `suf`/`par`, and past `cast`/`conv` to the operand: none of them
  ## changes what a symbol denotes.
  result = c
  while result.kind == TagLit and result.exprKind in {SufC, ParC, CastC, ConvC}:
    if result.exprKind in {CastC, ConvC}: (inc result; skip result)
    else: inc result

proc resolveConsts(p: var Program; c: Cursor): Cursor =
  ## `c`, with a `const` symbol (under `suf`/`par`) replaced by the const's own
  ## initializer, repeatedly.
  result = c
  while true:
    var v = result
    while v.kind == TagLit and v.exprKind in {SufC, ParC}: inc v
    if v.kind != Symbol: return
    let cv = constValue(p, v.symId)
    if cursorIsNil(cv): return
    result = cv

proc peelAggrConv(p: var Program; c: Cursor): Cursor =
  ## An aggregate constant under a `(conv T …)`: sem wraps a constructor in the
  ## conversion to its own (instantiated) type — `let b = some(10)` for a
  ## generic sum type. A conversion between object types moves no bytes, so
  ## the constant is the constructor inside. A `const` symbol is its value here
  ## as everywhere (`resolveConsts`).
  result = resolveConsts(p, c)
  while result.kind == TagLit and result.exprKind == ConvC:
    var v = result
    inc v; skip v                              # past the tag + target type
    v = resolveConsts(p, v)
    if v.kind == TagLit and v.exprKind in {AconstrC, OconstrC, ConvC}: result = v
    else: break

proc staticAddrSym(p: var Program; c: Cursor): SymId =
  ## The symbol whose link-time address IS the value of `c`, or `NoSymId`:
  ## `(addr sym)` (of a global, const or proc — `(addr strlit.0)` is the
  ## canonical case), a proc symbol, or a const whose own value is one of those.
  ## A function-pointer hook (`var gExitFlush = nimNoopFlush`) is the canonical
  ## proc case. Either way nifasm bakes the resolved address into the slot, so it is
  ## correct even for a FOREIGN module's gvar in a bundle whose entry-time
  ## initializer code never runs.
  result = NoSymId
  var v = peelWrappers(c)
  if v.kind == TagLit and v.exprKind in AddrKinds:
    inc v                                              # past the (addr tag
    v = peelWrappers(v)
    if v.kind == Symbol: result = v.symId
  elif v.kind == Symbol:
    if isProcSym(p, v.symId): result = v.symId
    else:
      let cv = constValue(p, v.symId)
      if not cursorIsNil(cv): result = staticAddrSym(p, cv)

proc isStaticConstInit(p: var Program; c: Cursor): bool =
  ## Whether an initializer is a compile-time constant that `constToBytes` can lay
  ## out as raw bytes: a scalar literal, a static address, a string, a `const`
  ## whose value is one of these, or an `(aconstr …)`/`(oconstr …)` built
  ## recursively out of those.
  ##
  ## This is the IR CONTRACT for a `gvar`'s value. Anything else is code, and code
  ## is not arkham's to schedule: hexer lowers a runtime initializer to an `(asgn …)`
  ## in the module's init proc (`lengcgen`'s `trToplevel`), which reaches arkham as
  ## an ordinary statement. `genGlobal` rejects a violation rather than guessing.
  let v = resolveConsts(p, c)
  if v.kind == StrLit: return true
  if isConstScalarInit(v): return true
  if staticAddrSym(p, v) != NoSymId: return true
  let c = peelAggrConv(p, v)
  if c.kind == TagLit and c.exprKind in {AconstrC, OconstrC}:
    result = true
    var vc = c
    vc.into:
      skip vc                                  # the constructed type
      while vc.hasMore:
        if vc.kind == TagLit and vc.substructureKind == KvU:
          var kv = vc
          kv.into:
            inc kv                             # field name
            if kv.hasMore and not isStaticConstInit(p, kv): result = false
            while kv.hasMore: skip kv
        elif not isStaticConstInit(p, vc):
          result = false
        skip vc
  else:
    result = false

proc appendLE(buf: var string; bits: uint64; size: int) =
  for i in 0 ..< size: buf.add char((bits shr (8 * i)) and 0xFF'u64)

proc constScalarBits(p: var Program; typ, val: Cursor): uint64 =
  ## `constLitBits`, narrowed to the width of the DECLARED type. `constLitBits`
  ## speaks f64 throughout, so an `(f 32)` constant needs its value ROUNDED to
  ## single precision: truncating the double bits to four bytes yields 0 for
  ## every literal whose mantissa fits in a double's low word — i.e. all of them.
  result = constLitBits(val)
  let rt = resolveType(p, typ)
  if rt.kind == TagLit and rt.typeKind == FT and typeSizeAlign(p, rt)[0] == 4:
    result = uint64(cast[uint32](float32(cast[float64](result))))

proc constToBytes*(g: var CodeGen; typ, val: Cursor; buf: var string;
                   relocs: var seq[(int, SymId)]) =
  ## Append the in-memory bytes of constant `val` (of Leng type `typ`) to `buf`.
  ## A pointer/proc field whose value is a *symbol address* (e.g. a vtable/RTTI
  ## const pointing at another const or a proc — `(addr Foo.0.vt)`, or a method's
  ## proc symbol) cannot be baked at compile time; record `(blob-offset, symbol)` in `relocs` and
  ## reserve one WORD of placeholder bytes. The backend emits these as `(reloc off sym)`
  ## children of the `(rodata …)` blob and nifasm bakes the resolved address into
  ## `.text` in `writeElf`. `relocs` offsets are relative to the blob start, so the
  ## top-level caller must pass a `buf` that begins empty (the blob).
  ##
  ## A string literal in a pointer slot (a `cstring` element or field) is the address
  ## of its characters, which get a blob of their own (`strLitBlob`).
  let rt = resolveType(g.prog, typ)
  if rt.kind != TagLit: raiseAssert "arkham const: unresolved type"
  let val = peelAggrConv(g.prog, val)
  let core = peelWrappers(val)
  if core.kind == Symbol and not isProcSym(g.prog, core.symId):
    let name = symString(g.prog.pool, core.symId)
    if cursorIsNil(constValue(g.prog, core.symId)):
      lengError core, "`" & name & "` is a variable: its value is not known before " &
        "the program runs, so it cannot be static data. For its address write `(addr " &
        name & ")`"
    elif staticAddrSym(g.prog, val) == NoSymId:
      # `resolveConsts` already replaced a bare const by its value, so this one sits
      # under a cast/conv of a scalar — which hexer folds (it inlines scalar consts).
      lengError core, "a `cast`/`conv` of the const `" & name & "` in static data is " &
        "not folded here; write the value, or `(addr " & name & ")` for its address"
  case rt.typeKind
  of IT, UT, CT, BoolT, FT, EnumT:
    let (sz, _) = typeSizeAlign(g.prog, rt)
    appendLE(buf, constScalarBits(g.prog, rt, val), sz)
  of PtrT, AptrT, ProctypeT:
    let addrSym = staticAddrSym(g.prog, val)
    if addrSym != NoSymId:
      relocs.add (buf.len, addrSym)          # link-time address (baked by nifasm)
      for i in 0 ..< wordSize(): buf.add '\0'  # placeholder for the address
    elif core.kind == StrLit:
      relocs.add (buf.len, g.strLitBlob(strVal(core)))
      for i in 0 ..< wordSize(): buf.add '\0'
    else:
      appendLE(buf, constLitBits(val), wordSize())  # nil / integer-encoded address
  of FlexarrayT:
    var et = rt; inc et                      # element type
    if val.kind == StrLit:
      buf.add strVal(val)
    else:
      var vc = val                           # (aconstr T elem*)
      vc.into:
        skip vc                              # the constructed type
        while vc.hasMore: (constToBytes(g, et, vc, buf, relocs); skip vc)
  of ArrayT:
    var et = rt; inc et                      # element type
    let elemType = et
    skip et                                  # past element type → length
    let n = if et.kind == IntLit: int(intVal(et)) else: 0
    let (esz, _) = typeSizeAlign(g.prog, elemType)
    var count = 0
    var vc = val                             # (aconstr T elem*)
    vc.into:
      skip vc                                # the constructed type
      while vc.hasMore: (constToBytes(g, elemType, vc, buf, relocs); skip vc; inc count)
    for k in count ..< n:                    # zero-fill trailing elements
      for i in 0 ..< esz: buf.add '\0'
  of ObjectT:
    # Each `(kv field value)` is written at that field's offset in the runtime
    # layout (`aggrLayout`), found by NAME: a variant's constructor names only the
    # active branch's fields, so position says nothing. Fields it omits stay zero.
    # A trailing `flexarray` field (size 0) extends the bytes past the fixed part.
    let startLen = buf.len
    let lay = aggrLayout(g.prog, typ.symId)  # an object type is always named
    for i in 0 ..< typeSizeAlign(g.prog, typ)[0]: buf.add '\0'
    var vc = val
    vc.into:
      skip vc                                # the constructed type
      var posIdx = 0
      while vc.hasMore:
        var value = vc
        var valueType: Cursor
        var at = startLen
        if vc.kind == TagLit and vc.exprKind == OconstrC:
          # A nested constructor initializes the base subobject at offset zero
          valueType = sub(rt)
          if valueType.kind != Symbol or sub(vc).kind != Symbol or
              resolveType(g.prog, sub(vc)).toUniqueId != resolveType(g.prog, valueType).toUniqueId:
            raiseAssert "arkham: nested object constant does not construct its base"
        else:
          var idx = posIdx
          if vc.kind == TagLit and vc.substructureKind == KvU:
            value = sub(vc)                  # (kv field value [depth])
            let field = value.symId
            inc value
            idx = 0
            while idx < lay.len and lay[idx].name != field: inc idx
          else:
            # A bare initializer names the next field in flattened layout order
            inc posIdx
          if idx >= lay.len: raiseAssert "arkham: no such field in object constant"
          at += lay[idx].off
          valueType = fieldType(g.prog, rt, lay[idx].name)
        var fbuf = ""
        var frel: seq[(int, SymId)] = @[]
        constToBytes(g, valueType, value, fbuf, frel)
        while buf.len < at + fbuf.len: buf.add '\0'
        for i in 0 ..< fbuf.len: buf[at + i] = fbuf[i]
        for (o, s) in frel: relocs.add (at + o, s)
        skip vc
  of UnionT:
    # A union CONSTANT names at most one member — `defaultvalues` skips the
    # siblings on purpose, because members share storage and a second designated
    # initializer would zero the first back out. So: emit the named member's
    # bytes at offset 0 and zero-fill to the union's size.
    #
    # Reached by any global of a `{.union.}` type, `std/posix/io_uring`'s `Sqe`
    # being the case in hand: `var s = default(Sqe)` is a gvar whose initializer
    # is one of these, and without this arm arkham refused the module outright.
    let startLen = buf.len
    let (usz, _) = typeSizeAlign(g.prog, rt)
    var vals: seq[Cursor] = @[]
    var vc = val
    vc.into:
      skip vc                                # the constructed type
      while vc.hasMore:
        vc.into:                             # (kv field value)
          inc vc                             # skip field name (atom → no pool)
          vals.add vc
          while vc.hasMore: skip vc
    if vals.len > 0:
      # The member's own type, found positionally like the object arm does. A
      # union constant that names a LATER member than the first still writes at
      # offset 0 — members overlap — so only the type has to be the right one.
      var mc = rt
      var mi = 0
      var memberType = default(Cursor)
      mc.into:
        while mc.hasMore:
          if mi == 0 and mc.kind == TagLit and mc.substructureKind == FldU:
            var f = mc
            f.into:
              inc f; skip f                  # name, field pragmas
              memberType = f
              while f.hasMore: skip f
            inc mi
          skip mc
      if memberType != default(Cursor):
        constToBytes(g, memberType, vals[0], buf, relocs)
    while (buf.len - startLen) < usz: buf.add '\0'
  else:
    raiseAssert "arkham const: unsupported const type " & $rt.typeKind

proc genGlobalInitValue*(g: var CodeGen; name: SymId; typ, val: Cursor; hasValue: bool) =
  ## Emit a gvar's initial VALUE into the open `(gvar :name <type> …)` as STATIC
  ## data: nifasm prefills the (writable) slot from the on-disk image, so the value
  ## is there before any code runs — correct for a foreign module's gvar in a bundle
  ## just as much as for the main module's.
  ##
  ## Three shapes, cheapest first: a scalar's raw bits; a symbol whose address only
  ## the final layout knows, which nifasm bakes into the slot; and an object / array
  ## / string constant, laid out by `constToBytes` as bytes plus one `(reloc off
  ## sym)` per address-valued field.
  ##
  ## A value that is NOT a compile-time constant is a contract violation, not a case
  ## to fall back on: hexer lowers a runtime initializer to an `(asgn …)` in the
  ## module's init proc (`lengcgen`'s `trToplevel`), so it reaches arkham as an
  ## ordinary statement and never as a gvar value. Say so rather than guess.
  if not hasValue: return
  if (let z = peelAggrConv(g.prog, val); z.kind == TagLit and z.exprKind in {AconstrC, OconstrC} and isZeroConst(z)):
    return                                   # all zero (an empty aconstr): stays `.bss`
  if isConstScalarInit(val):
    g.ab.intLit cast[int64](constScalarBits(g.prog, typ, val))
  else:
    let addrSym = staticAddrSym(g.prog, val)
    if addrSym != NoSymId:
      g.ab.sym addrSym
    elif isStaticConstInit(g.prog, val):
      var bytes = ""
      var relocs: seq[(int, SymId)] = @[]
      constToBytes(g, typ, val, bytes, relocs)
      g.ab.str bytes
      for (off, sym) in relocs:
        g.ab.tree RelocX:
          g.ab.intLit off
          g.ab.sym sym
    else:
      lengError val, "the initializer of the global `" & g.spelling(name) & "` is not a compile-time " &
        "constant. Runtime initialization belongs in the module\'s init proc as an " &
        "assignment, which is where hexer lowers it"