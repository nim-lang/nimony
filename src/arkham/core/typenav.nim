#
#           Arkham — Leng type navigation (shared)
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#

## The single source of truth for "what is the type/slot of this value?", shared
## by BOTH the register allocator (`planner`) and the emitters
## (`x64/`, `risc/` via `core/context`). It used to live on
## `CodeGen` — i.e. inside the emitter — so the allocator could not reach it and
## grew a degraded shadow (`isFloatVal`, hand-rolled form-ladders). Lifting it
## here, below both, lets every pass call the same `getType` / `exprSlot`.
##
## A `TypeCtx` is a lightweight *view* — pointers into whoever owns the symbol
## tables (the `CodeGen`). It carries no storage of its own and is cheap to copy.

import std / assertions
import std / syncio
import std / tables
import nifcore, nifcdecl
import asmslots, programs
include compat2   # getOrQuit on host Nim

when defined(fieldDebug):
  import nifcoreparse

type
  SymCat* = enum
    scNone                      ## not a module-level symbol (a function-local)
    scGlobal                    ## ordinary .bss/.data global or const
    scTvar                      ## thread-local (macOS TLV)
    scProc                      ## a proc — as a value it is its code address
  SymInfo* = object
    cat*: SymCat
    decl*: Cursor               ## scGlobal/scTvar: the `(gvar|tvar|const :name pragmas type …)`
    asmName*: SymId             ## scProc: the asm symbol whose address the proc denotes

  TypeCtx* = object
    ## A view over the symbol tables `getType` consults. The fields are `ptr`s
    ## into the owner's storage (the `CodeGen`), so a `TypeCtx` is a cheap handle
    ## both the allocator and the emitter can hold over the same tables.
    prog*: ptr Program                         ## the whole program (cross-module type env)
    callTarget*: ptr Table[SymId, CallTarget]  ## call symbol → signature (for a call's result type)
    globals*: ptr Table[SymId, Cursor]         ## global var symbol → its decl cursor
    tvars*: ptr Table[SymId, Cursor]           ## thread-local var symbol → its decl cursor
    symType*: ptr Table[SymId, Cursor]         ## local/param symbol → its Leng type cursor

proc lookupSym*(tc: TypeCtx; nm: SymId): SymInfo =
  ## The one place a module-level symbol resolves to its kind + declaration:
  ## a main-module global/tvar/proc, or a cross-module symbol loaded lazily from
  ## its owning module's index. Callers (`getType`/`srcWidthSigned`/`asLoc`/
  ## `genVal`) classify on the result rather than re-deciding local-vs-foreign.
  result = default(SymInfo)
  if tc.globals[].hasKey(nm): return SymInfo(cat: scGlobal, decl: tc.globals[].getOrQuit(nm))
  if tc.tvars[].hasKey(nm): return SymInfo(cat: scTvar, decl: tc.tvars[].getOrQuit(nm))
  if tc.callTarget[].hasKey(nm) and not tc.callTarget[].getOrQuit(nm).indirect:
    # An `indirect` entry is the cached call path THROUGH a fn-ptr variable —
    # the symbol itself is a global/tvar, not a proc. Emitting such a call
    # first must not make a later `(asgn sym …)` (or any lvalue use) classify
    # the variable as a proc, so fall through to the decl lookups for it.
    return SymInfo(cat: scProc, asmName: tc.callTarget[].getOrQuit(nm).asmName)
  var found = false
  let d = lookupForeignDecl(tc.prog[], nm, found)
  if found:
    case d.stmtKind
    of ProcS: return SymInfo(cat: scProc, asmName: nm)  # foreign proc: its own NIF symbol
    of TvarS:
      # A FOREIGN thread-local is classified exactly as its OWNING module
      # classified its own, on every target: `collect` emits a `(tvar …)`
      # everywhere now, so reading one back as a global here would address the
      # main thread's copy — the very bug the Windows demotion used to cause.
      return SymInfo(cat: scTvar, decl: d)
    else: return SymInfo(cat: scGlobal, decl: d)

proc isIndirectCallTarget*(tc: TypeCtx; targetCur: Cursor): bool =
  ## A call is INDIRECT (dispatched through a fn-ptr value, not a `(prepare sym …)`)
  ## when its target is NOT a Symbol (a vtable / closure-field expression), OR a
  ## Symbol naming a proc-typed function LOCAL/parameter — `lookupSym` returns
  ## `scNone` for a function-local, vs `scProc` for a module/foreign proc decl (and
  ## `scGlobal`/`scTvar` for a proc-VAR, which the emitter dispatches via its own
  ## symbol-indirect path). Without this, a bare-Symbol call through a proc-typed
  ## param/local was mis-sent to the foreign-proc resolver (`foreignCallTarget`
  ## asserts "not a foreign proc").
  targetCur.kind != Symbol or tc.lookupSym(targetCur.symId).cat == scNone

proc getType*(tc: TypeCtx; c: Cursor): Cursor =
  ## The structural Leng type cursor of expression `c` (arkham's analog of
  ## `typenav.getType`). Symbols resolve through `symType` / the global/tvar
  ## decls; `dot`/`at`/`deref` navigate into the base's object/array/pointer
  ## type; typed nodes (arith, conv, cast, call) read their carried type. This is
  ## the single source of truth for "is this float?" — no per-form special cases.
  case c.kind
  of Symbol:
    let nm = c.symId
    if tc.symType[].hasKey(nm): return tc.symType[].getOrQuit(nm)
    let si = tc.lookupSym(nm)
    case si.cat
    of scProc:
      # A proc as a VALUE → its SIGNATURE `(proctype …)`, so a call's result type is
      # uniformly the return type of the callee's proctype (no static-vs-indirect branch
      # in `CallC`). Cache a foreign proc's target on first sight (the same lazy resolution
      # the emitter does). Falls back to the generic code-pointer if the signature is unknown.
      if not tc.callTarget[].hasKey(nm) and isForeignSym(tc.prog[], nm):
        tc.callTarget[][nm] = foreignCallTarget(tc.prog[], nm)
      let ct = tc.callTarget[].getOrDefault(nm)
      result = if not cursorIsNil(ct.sigType): ct.sigType else: tc.prog[].procPtr
    of scGlobal, scTvar:
      var d = si.decl
      d.into:
        inc d; skip d                         # name, pragmas
        result = d                            # the declared type (a copy)
        while d.hasMore: skip d
    of scNone: raiseAssert "arkham: getType — unknown symbol " & symString(tc.prog[].pool, nm)
  of TagLit:
    case c.exprKind
    of AddC, SubC, MulC, DivC, ModC, ShlC, ShrC, BitandC, BitorC, BitxorC,
       BitnotC, NegC, ConvC, CastC, OconstrC, AconstrC:
      var t = c
      t.into:
        result = t                            # the carried result/target type
        while t.hasMore: skip t
    of DotC:
      var t = c
      t.into:
        let objTy = resolveType(tc.prog[], tc.getType(t)); skip t  # past the base subtree
        when defined(fieldDebug):
          if not (objTy.kind == TagLit and objTy.typeKind == ObjectT):
            echo "BAD DOT: ", toString(c, includeLineInfo = false)
        result = fieldType(tc.prog[], objTy, t.symId); inc t
        while t.hasMore: skip t
    of AtC, PatC:
      # `(at array idx)` indexes an array, `(pat ptr idx)` a pointer; either way
      # the result is the element/pointee type, which `innerType` yields for
      # `array`/`ptr`/`aptr` alike.
      var t = c
      t.into:
        let arrTy = resolveType(tc.prog[], tc.getType(t)); skip t  # past the base subtree
        result = innerType(tc.prog[], arrTy)
        while t.hasMore: skip t
    of DerefC:
      var t = c
      t.into:
        let ptrTy = resolveType(tc.prog[], tc.getType(t))          # pointer type
        result = innerType(tc.prog[], ptrTy)
        while t.hasMore: skip t
    of CallC:
      # The type of a call is the RETURN TYPE OF THE CALLEE — always. The callee `fn` is
      # just an expression whose type is a proctype (a proc symbol carries its signature
      # via `getType`; a fn-ptr local/param/global, a vtable `(cast Proctype …)`, a closure
      # field carry theirs as their value type). Peel a `(ptr proctype)`, take the 3rd
      # child. ONE rule — no static-vs-indirect, no `callTarget` lookup special case.
      var t = c
      t.into:
        var proctype = resolveType(tc.prog[], tc.getType(t))
        if proctype.kind == TagLit and proctype.typeKind != ProctypeT:
          var inner = proctype; inc inner              # peel `(ptr proctype)` → proctype
          proctype = resolveType(tc.prog[], inner)
        var q = proctype                               # (proctype Empty Params RetType Pragmas)
        q.into:
          skip q; skip q                               # the Empty (name) slot, the params
          result = q                                   # the return type
          while q.hasMore: skip q
        while t.hasMore: skip t
    of InstrC:
      # `(instr SYM …)` is typed exactly like a call — the callee's return type —
      # but the callee is never a value, so it has no proctype to peel: the row
      # recorded the declared return type directly.
      var t = c; inc t
      result = instrTargetOf(tc.prog[], t.symId).retType
    of NilC:
      # `(nil T? X?)`: `T` is the pointer type the nil stands for, and the frontend
      # types every `ptr`/`ref` nil, so honor it; only a nil a later pass
      # synthesized is bare and means the generic pointer. Typing every nil as
      # `(ptr (void))` broke a `(deref (nil (ptr T)))` — dead code, but typed
      # before it is eliminated — that inlining a proc at its `f(nil)` call site
      # leaves behind: the field access on the `(void)` base asserted (measured:
      # tests/nimony/arc/tinheritable).
      result = tc.prog[].voidPtr
      var t = c
      t.into:
        if t.hasMore and (t.kind == TagLit or t.kind == Symbol):
          result = t
        while t.hasMore: skip t
    of InfC, NeginfC, NanC:                    # +inf / -inf / NaN float-value nodes
      result = tc.prog[].floatType
    of TrueC, FalseC,                         # bool literals & bool-valued operators
       EqC, NeqC, LtC, LeC, AndC, OrC, NotC, OvfC:   # `(not operand)` carries NO type child
      result = tc.prog[].boolType
    of AddrC, HaddrC:                         # &lvalue → (ptr <type-of-lvalue>)
      var t = c; inc t
      result = tc.prog[].ptrTypeOf(tc.getType(t))
    of SufC, ParC:                            # wrappers → the inner value's type
      var t = c; inc t
      result = tc.getType(t)
    of BaseobjC:                              # `(baseobj BaseType depth value)` → the base type
      var t = c; inc t                        # → the base type (first child)
      result = t
    of SizeofC, AlignofC:                     # `sizeof`/`alignof` → an integer constant
      # An integer constant (the byte size / alignment). `exprSlot` already classes
      # these as `AInt size 8`; the matching type is the synthesized `(i 64)`.
      result = tc.prog[].intType
    else: raiseAssert "arkham: getType — unsupported expression " & $c.exprKind
  of IntLit:   result = tc.prog[].intType     # a bare literal's natural type
  of UIntLit:  result = tc.prog[].uintType
  of CharLit:  result = tc.prog[].charType
  of FloatLit: result = tc.prog[].floatType
  of StrLit:   result = tc.prog[].strLitType  # a string literal is a `cstring`
  else: raiseAssert "arkham: getType — literal has no stored type"

proc exprSlot*(tc: TypeCtx; c: Cursor): AsmSlot =
  ## The classified slot of any expression — `getType` for structural forms,
  ## with literals/`addr` (which carry no type cursor) handled directly.
  case c.kind
  of FloatLit: defaultFloatSlot()   # the widest float this target has; refined by context
  of IntLit, UIntLit: AsmSlot(cls: AInt, size: wordSize(), align: wordAlign())
  of CharLit: AsmSlot(cls: AUInt, size: 1, align: 1)
  of StrLit: addrSlot()                                   # a pointer
  of Symbol: slotOf(tc.prog[], tc.getType(c))
  of TagLit:
    case c.exprKind
    of AddrC, HaddrC: slotOf(tc.prog[], tc.getType(c))               # &lvalue → precise (ptr <elem>)
    of NilC: AsmSlot(cls: AUInt, size: wordSize(), align: wordAlign(),
                     typ: tc.prog[].nilLit)                        # nil → the `(nil)` type
    of TrueC, FalseC: AsmSlot(cls: AUInt, size: 1, align: 1)        # a bool
    of SizeofC, AlignofC: AsmSlot(cls: AInt, size: wordSize(), align: wordAlign())
    of ParC:                                                         # wrapper → the inner value
      var t = c; inc t
      tc.exprSlot(t)
    of SufC:
      # `(suf 1.0 "f32")` — the SUFFIX is where a literal's width lives, and for a
      # float it is the only place it lives: a bare `FloatLit` above defaults to
      # f64 and leaves the width "to be refined by context". Recursing straight
      # into the value threw the suffix away, so every consumer saw f64.
      #
      # For a float that is not a harmless approximation, because the width picks
      # the literal's BIT PATTERN rather than just a register class. A `float32`
      # argument literal was materialized as the double pattern and passed in
      # `v0`; the callee read the low half with `fmov s, s` and got the zero
      # mantissa tail, so `a[0] = 1.0'f32` on a `seq[float32]` stored 0.0.
      #
      # Integer suffixes are deliberately NOT honoured here: arkham's canonical
      # form for an integer is a full register with the width carried by explicit
      # extends (see `ScalarSlot`), so narrowing the slot would change a
      # representation the rest of the backend depends on. A float has no such
      # convention — `s` and `d` are different registers.
      var t = c; inc t
      let inner = tc.exprSlot(t)
      if inner.cls == AFloat:
        var sfx = t
        skip sfx
        if sfx.kind == StrLit and strVal(sfx) == "f32":
          AsmSlot(cls: AFloat, size: 4, align: 4)
        else:
          inner                    # `f64`, or a suffix that names no float width
      else:
        inner
    else: slotOf(tc.prog[], tc.getType(c))
  else: AsmSlot(cls: AMem)
