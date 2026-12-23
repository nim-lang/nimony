#
#
#           Leng Compiler
#        (c) Copyright 2024 Andreas Rumpf
#
#    See the file "license.txt", included in this
#    distribution, for details about the copyright.
#

# included from codegen.nim

proc genx(c: var GeneratedCode; n: var Cursor)

proc typedBinOp(c: var GeneratedCode; n: var Cursor; opr: string) =
  n.into:
    c.add ParLe
    c.add ParLe
    genType c, n
    c.add ParRi
    c.add ParLe
    genx c, n
    c.add opr
    genx c, n
    c.add ParRi
    c.add ParRi
    while n.hasMore: skip n

proc literalDivisor(n: Cursor; bits: int; val: var int64): bool =
  ## Is `n` an integer literal (bare, `(suf N "...")` or `(conv T N)`) whose
  ## value a `bits`-bit signed integer holds unchanged? Its value in `val`.
  ## `(conv (i 8) 255)` is -1, so a literal that does not fit is not one.
  var v = n
  if v.kind == TagLit and v.exprKind in {SufC, ConvC}:
    let isConv = v.exprKind == ConvC
    inc v
    if isConv: skip v # the target type
  if v.kind != IntLit: return false
  val = intVal(v)
  result = bits == 64 or
      (val >= -(1'i64 shl (bits - 1)) and val < (1'i64 shl (bits - 1)))

proc divModOp(c: var GeneratedCode; n: var Cursor; opr, helper: string) =
  ## A signed `div`/`mod` is total: `low(T) div -1` is `low(T)` and
  ## `low(T) mod -1` is 0. C's `/` and `%` are undefined there, so the
  ## division goes through the prelude's `_Qlengc_sdiv<bits>`/`_Qlengc_smod<bits>`
  ## unless the divisor is a literal other than -1.
  var t = n
  inc t # the type
  if t.typeKind in {UT, FT, CT, BoolT}:
    typedBinOp c, n, opr
    return
  var bits = 0
  if t.typeKind == IT:
    var b = t
    inc b
    if b.kind == IntLit:
      bits = int(intVal(b))
      if bits == -1: bits = c.bits
  if bits notin [8, 16, 32, 64]:
    error c.m, "expected a signed integer type of 8, 16, 32 or 64 bits for `div`/`mod` but got: ", t
  var rhs = t
  skip rhs # the type
  skip rhs # the dividend
  var dval = 0'i64
  if literalDivisor(rhs, bits, dval) and dval != -1:
    typedBinOp c, n, opr
    return
  n.into:
    c.add ParLe
    c.add ParLe
    genType c, n
    c.add ParRi
    c.add helper & $bits
    c.add ParLe
    genx c, n
    c.add Comma
    genx c, n
    c.add ParRi
    c.add ParRi
    while n.hasMore: skip n

proc genOperand(c: var GeneratedCode; n: var Cursor) =
  ## An operand whose signedness decides the result. Leng's `(c 8)` is unsigned,
  ## but storage declared in C (an imported type, field, global or function
  ## result, or what they point to) holds a `char`, which C may sign-extend.
  if n.kind != CharLit and getType(c.m, n).typeKind == CT:
    c.add "(NC8)"
  genx c, n

proc cmpOp(c: var GeneratedCode; n: var Cursor; opr: string) =
  n.into:
    c.add ParLe
    genOperand c, n
    c.add opr
    genOperand c, n
    c.add ParRi
    while n.hasMore: skip n

proc unOp(c: var GeneratedCode; n: var Cursor; opr: string) =
  n.into:
    c.add ParLe
    c.add opr
    genx c, n
    c.add ParRi
    while n.hasMore: skip n

proc typedUnOp(c: var GeneratedCode; n: var Cursor; opr: string) =
  n.into:
    c.add ParLe
    c.add ParLe
    genType c, n
    c.add ParRi
    c.add opr
    # a negative literal operand -- `abs(-3.0)` once the inliner substitutes
    # the constant into `-y` -- must not glue onto `-` as C's `--`
    if opr == "-":
      c.add " "
    genOperand c, n
    c.add ParRi
    while n.hasMore: skip n

proc genCall(c: var GeneratedCode; n: var Cursor) =
  genCLineDir(c, info(n))
  n.into:
    let isCfn = isImportC(c.m, n)
    genx c, n
    c.add ParLe
    var i = 0
    while n.hasMore:
      if i > 0: c.add Comma
      if isCfn:
        c.flags.incl gfInCallImportC
      genx c, n
      inc i
    c.add ParRi

proc intrinsicOfCallee(c: var GeneratedCode; callee: Cursor;
                       bits: var int): IntrinsicOp {.inline.} =
  intrinsicOfCallee(c.m, callee, bits)

proc genInstr(c: var GeneratedCode; n: var Cursor) =
  ## `(instr SYM X*)` — an intrinsic application. Selection-final: the opcode
  ## the source named is the one emitted, so this never falls back to a call.
  genCLineDir(c, info(n))
  let start = n
  n.into:
    var bits = 0
    let op = intrinsicOfCallee(c, n, bits)
    if op == VolatileLoadOp or op == VolatileStoreOp:
      # NB: no early `return` from inside `n.into:` — its epilogue drains the
      # scope, and skipping that left the statement generator closing a brace it
      # had not opened.
      # Not a builtin call: C spells a volatile access as a cast, which is also
      # how Nim's own `std/volatile` emits it. `__typeof__` keeps this free of any
      # type rendering — the pointee's type is whatever the operand already has,
      # and naming it again is a chance to name it differently.
      #
      # An assignment is an expression in C, so the store needs no separate
      # statement form and both arms compose wherever `(instr …)` may appear.
      skip n                                # the callee symbol
      c.add ParLe
      c.add "*(volatile __typeof__(*("
      var p0 = n
      genx c, p0
      c.add ")) *)("
      genx c, n                             # the pointer operand
      c.add ")"
      c.add ParRi
      if op == VolatileStoreOp:
        c.add " = "
        c.add ParLe
        genx c, n                           # the value
        c.add ParRi
      while n.hasMore: skip n
    elif op.isMemOp:
      # The operands are locations: the written one spelled `(haddr L)` (rendered
      # `&L`) like any intrinsic's `var` operand, the read ones bare lvalues, whose
      # address is taken here. The byte count is optional: absent, it is the size
      # of the first operand.
      template genLocAddr(n: var Cursor) =
        if n.exprKind == HaddrC:
          genx c, n
        else:
          c.add "&("
          genx c, n
          c.add ")"
      skip n                                # the callee symbol
      c.add cBuiltinFor(op, bits)
      c.add ParLe
      let first = n
      for i in 0 ..< memLocOperands(op):
        if i > 0: c.add Comma
        genLocAddr n
        if i == 0 and op == ZeroMemOp: c.add ", 0"
      c.add Comma
      if n.hasMore:
        genx c, n                           # the explicit byte count
      else:
        c.add "sizeof(*("
        var f = first
        genLocAddr f
        c.add "))"
      c.add ParRi
      while n.hasMore: skip n
    else:
     var builtin = ""
     if op == NoIntrinsicOp:
       error c.m, "callee of (instr ...) carries no instruction/intrinsic pragma: ", start
     else:
       builtin = cBuiltinFor(op, bits)
       if builtin.len == 0:
         let row = IntrinsicRows[op]
         if row.isFlagRead or row.isFlagWrite or row.isAssemblerOnly:
           # No portable form exists or ever will: C has no notion of a condition
           # code, and what makes a flag usable at all — that nothing runs between
           # its definition and its read — is exactly what a C compiler will not
           # promise. Say that, rather than suggesting `{.intrinsic.}`.
           errorAt c.m, "`" & IntrinsicNames[op] & "` is a machine flag " &
             "instruction; C has no condition codes, so it is only available " &
             "inside an `{.assembler.}` proc compiled by arkham", start
         elif row.inoutOperand >= 0:
           # A two-address row. C has no destructive-operand form, and suggesting
           # `{.intrinsic.}` would be wrong advice: the portable spelling of
           # `add(d, s)` is not another intrinsic, it is `d = d + s`.
           errorAt c.m, "`" & IntrinsicNames[op] & "` is a two-address machine " &
             "instruction; C has no such form, so write `d = d " &
             "<op> s` for the portable path or guard the call with a `when`", start
         else:
           error c.m, "the C backend has no lowering for the target-pinned instruction `" &
             IntrinsicNames[op] & "`; use the portable `{.intrinsic: ....}` form " &
             "or guard the call with a `when`: ", start
     c.add builtin
     skip n                                  # the callee symbol
     c.add ParLe
     var i = 0
     while n.hasMore:
       if i > 0: c.add Comma
       genx c, n
       inc i
     c.add ParRi

proc genCallCanRaise(c: var GeneratedCode; n: var Cursor) =
  genCLineDir(c, info(n))
  n.into:
    skip n # skip error action
    let isCfn = isImportC(c.m, n)
    genx c, n
    c.add ParLe
    var i = 0
    while n.hasMore:
      if i > 0: c.add Comma
      if isCfn:
        c.flags.incl gfInCallImportC
      genx c, n
      inc i
    c.add ParRi

proc genDeref(c: var GeneratedCode; n: var Cursor) =
  n.into:
    c.add ParLe
    let starAt = c.code.len
    c.add "*"
    # `*NIM_NIL` is a dereference of `void*` and `(*NIM_NIL).f` does not even
    # compile. The dereference is dead code — the intra-module inliner
    # substitutes a literal argument at every use, including uses under a
    # guard it could not fold — but it still has to be *emitted*, so give the
    # null the pointer type the frontend attached to it. See nimony#2317.
    if n.exprKind == NilC and n.childCursor.hasMore:
      var t = n.childCursor
      c.add ParLe
      c.add ParLe
      genType c, t
      c.add ParRi
      c.add NullPtr
      c.add ParRi
      skip n
    else:
      genx c, n
    c.add ParRi
    if n.hasMore and n.typeQual == CpprefQ:
      if c.m.config.backend == backendCpp:
        c.code[starAt] = Token EmptyToken
      skip n
    while n.hasMore: skip n

proc genField(c: var GeneratedCode; fld: Cursor; objBody: Cursor; ownerIsImported: bool) =
  ## `ownerIsImported`: the type that declares the field (not a type that
  ## inherits it) is `importc`/`importcpp`; must agree with `genObjectOrUnionBody`.
  if fld.kind == Symbol:
    let s = fld.symId
    var t = objBody
    let pragmas = typeOfField(c.m, t, s, FieldPragmas)
    if not cursorIsNil(pragmas) and pragmas.kind == TagLit:
      var p = pragmas
      p.into:
        while p.hasMore:
          case p.pragmaKind
          of ImportcP, ImportcppP, ExportcP:
            let litId = externName(s, p)
            let name = c.m.pool.strings[litId]
            c.add name
            return
          else:
            discard
          skip p
    c.add fieldName(c, s, ownerIsImported)
  else:
    error c.m, "expected field name but got: ", fld

proc isImportedArray(c: var GeneratedCode; n: Cursor): bool =
  if n.exprKind == DotC:
    let nn = n.firstSon
    var objType = getNominalType(c.m, nn)
    result = c.m.isImportC(objType)
  else:
    result = false

proc genLvalue(c: var GeneratedCode; n: var Cursor) =
  case n.exprKind
  of NoExpr:
    if n.kind == Symbol:
      c.requestedSyms.incl n.symId
      let name = mangleSym(c, n.symId)
      c.add name
      inc n
    else:
      error c.m, "expected expression but got: ", n
  of DerefC: genDeref c, n
  of AtC:
    n.into:
      let needsAwrapper = not isImportedArray(c, n)
      genx c, n
      if needsAwrapper:
        c.add Dot
        c.add "a"
      c.add BracketLe
      genOperand c, n
      c.add BracketRi
      while n.hasMore: skip n
  of PatC:
    n.into:
      genx c, n
      c.add BracketLe
      genOperand c, n
      c.add BracketRi
      while n.hasMore: skip n
  of DotC:
    n.into:
      let objType = getNominalType(c.m, n)
      let objBody = navigateToObjectBody(c.m, objType)
      genx c, n
      var fld = n
      skip n
      var depth = 0
      if n.hasMore and n.kind == IntLit:
        depth = int(intVal(n))
        inc n
        for _ in 0 ..< depth:
          c.add ".Q"
      c.add Dot
      genField c, fld, objBody, c.m.isImportC(inheritedType(c.m, objType, depth))
      while n.hasMore: skip n
  of BaseobjC:
    n.into:
      skip n # type not interesting for us
      var counter = intVal(n)
      skip n
      c.genx n
      while counter > 0:
        c.add ".Q"
        dec counter
      while n.hasMore: skip n
  of ErrvC:
    if {gfMainModule, gfHasError} * c.flags == {}:
      moveToDataSection:
        c.add ExternKeyword
        c.add ThreadVarToken
        c.add "NB8 "
        c.add ErrToken
        c.add Semicolon
      c.flags.incl gfHasError
    c.add ErrToken
    skip n
  of OvfC:
    c.add OvfToken
    c.currentProc.needsOverflowFlag = true
    skip n
  else:
    error c.m, "expected expression but got: ", n

proc objConstrType(c: var GeneratedCode; n: var Cursor) =
  # C99 is strange, it requires (T){} for struct construction but not for
  # consts.
  if c.objConstrNeedsType:
    c.add ParLe
    genType c, n
    c.add ParRi
  else:
    skip n

proc suffixToType(c: var GeneratedCode; suffix: Cursor) =
  case c.m.pool.strings[suffix.litId]
  of "i64":
    c.add "NI64"
  of "i32":
    c.add "NI32"
  of "i16":
    c.add "NI16"
  of "i8":
    c.add "NI8"
  of "u64":
    c.add "NU64"
  of "u32":
    c.add "NU32"
  of "u16":
    c.add "NU16"
  of "u8":
    c.add "NU8"
  of "f64":
    c.add "NF64"
  of "f32":
    c.add "NF32"
  else:
    # TODO: f128?
    quit "unsupported suffix"

proc suffixConv(c: var GeneratedCode; value, suffix: Cursor) =
  c.add ParLe
  c.add ParLe
  suffixToType c, suffix
  c.add ParRi
  var value = value
  genx c, value
  c.add ParRi

proc genAddr(c: var GeneratedCode; n: var Cursor) =
  # If we take the address of an array expression, add the `.a` field access.
  let inCallImportC = gfInCallImportC in c.flags
  n.into:
    let needsAwrapper = not isImportedArray(c, n)
    let arrType = getType(c.m, n)
    c.add ParLe
    let ampAt = c.code.len
    c.add "&"
    genx c, n
    if arrType.typeKind == ArrayT and needsAwrapper and inCallImportC:
      c.add ".a[0]"
    c.add ParRi
    if n.hasMore and n.typeQual == CpprefQ:
      if c.m.config.backend == backendCpp:
        c.code[ampAt] = Token EmptyToken
      skip n
    while n.hasMore: skip n

proc genCond(c: var GeneratedCode; n: var Cursor) =
  # Special cased so that we do not end up with `if ((a == b))` which
  # produced warnings.
  case n.exprKind
  of EqC: cmpOp c, n, " == "
  of NeqC: cmpOp c, n, " != "
  of LeC: cmpOp c, n, " <= "
  of LtC: cmpOp c, n, " < "
  else:
    c.add ParLe
    genOperand c, n
    c.add ParRi

proc genAconstr(c: var GeneratedCode; n: var Cursor; raw: bool) =
  ## `raw`: the array is a member of an imported struct, so it is a plain C
  ## array there, not Nimony's `{.a = ...}` wrapper; nested arrays likewise.
  n.into:
    let isUncheckedArray = n.typeKind in {PtrT, AptrT, FlexarrayT}
    let isZeroSizedArray = not isUncheckedArray and isZeroSized(c.m, n)
    let raw = raw and not isUncheckedArray
    if raw: skip n
    else: c.objConstrType(n)
    c.add CurlyLe
    if not (raw or isUncheckedArray):
      c.add ".a = "
      c.add CurlyLe
    var i = 0
    while n.hasMore:
      if i > 0: c.add Comma
      if raw and n.exprKind == AconstrC: genAconstr c, n, true
      else: c.genx n
      inc i
    if i == 0 and not isUncheckedArray and not isZeroSizedArray:
      # `(aconstr T)`: the all-zero array, whatever `T`'s length. A
      # zero-sized array (`a[0]` or an array of zero-sized elements, both
      # GNU extensions) takes `{}`: brace elision would hand the `0` to a
      # zero-length array, an excess initializer. Only arrays reach this
      # path: desugar keeps the `default` call for objects.
      c.add "0"
    if not (raw or isUncheckedArray):
      c.add CurlyRi
    c.add CurlyRi

proc genx(c: var GeneratedCode; n: var Cursor) =
  if n.exprKind notin AddrKinds and n.kind != StrLit:
    c.flags.excl gfInCallImportC
  case n.exprKind
  of NoExpr:
    case n.kind
    of IntLit:
      genIntLit c, intVal(n)
      inc n
    of UIntLit:
      genUIntLit c, uintVal(n)
      inc n
    of FloatLit:
      c.add $floatVal(n)
      inc n
    of CharLit:
      let ch = n.charLit
      c.add "(NC8)"
      var s = "'"
      toCChar ch, s
      s.add "'"
      c.add s
      inc n
    of StrLit:
      # The cast and the literal must be emitted as a single parenthesized unit.
      # C's postfix operators bind tighter than a cast, so an unwrapped
      # `(NC8*)"lit"` that a caller then subscripts yields
      # `(NC8*)"lit"[i]` = `(NC8*)("lit"[i])` — a char cast to a pointer,
      # not the i-th char of the string. The subscript emitters (AtC/PatC)
      # and DotC append directly to whatever `genx` produced, so making the
      # literal self-parenthesizing here fixes every one of those call
      # sites at once. Same shape `suffixConv` above already uses for its
      # own cast. Reached in practice by inlining a string-literal argument
      # into a `cstring` parameter that is indexed (only at --opt:speed,
      # since without inlining the parameter stays a variable).
      if gfInCallImportC notin c.flags and gfInFlexArray notin c.flags:
        c.add ParLe
        c.add "(NC8*)"
        c.add makeCString(c.m.pool.strings[n.litId])
        c.add ParRi
      else:
        # No cast emitted in these contexts, so there is nothing for a
        # postfix operator to bind past — and a bare literal is what an
        # importC call / flexible-array initializer expects.
        c.add makeCString(c.m.pool.strings[n.litId])
      inc n
    else:
      genLvalue c, n
  of FalseC:
    c.add "NIM_FALSE"
    skip n
  of TrueC:
    c.add "NIM_TRUE"
    skip n
  of DefinedC:
    # a platform test outside an `ite` condition: just its value
    c.add(if platformTestHolds(n, c.m.facts): "NIM_TRUE" else: "NIM_FALSE")
    skip n
  of NilC:
    # A bare `NIM_NIL`, not a cast to the `(nil T)` type the frontend attaches.
    # `NIM_NIL` is assignment-compatible with every pointer type, and casting
    # would make an `{.importc.}` signature whose C spelling differs from
    # Nimony's (`cstring` is `unsigned char*`, `strtod` wants `char**`) a hard
    # `-Wincompatible-pointer-types` error. `genDeref` casts where C insists on
    # knowing the pointee.
    c.add NullPtr
    skip n
  of InfC:
    c.add "INF"
    skip n
  of NeginfC:
    c.add "-INF"
    skip n
  of NanC:
    c.add "NAN"
    skip n
  of AconstrC:
    genAconstr c, n, false
  of OconstrC:
    n.into:
      let objType = n
      let objBody = navigateToObjectBody(c.m, n)
      c.objConstrType(n)
      c.add CurlyLe
      var i = 0
      while n.hasMore:
        if i > 0: c.add Comma
        if n.substructureKind == KvU:
          n.into:
            c.add Dot
            var depth = n
            skip depth
            skip depth
            var d = 0
            if depth.hasMore and depth.hasMore:
              # inheritance depth
              assert depth.kind == IntLit
              d = int(intVal(depth))
              for _ in 0 ..< d:
                c.add "Q"
                c.add Dot
            let fldSym = if n.kind == Symbol: n.symId else: SymId(0)
            c.genField n, objBody, c.m.isImportC(inheritedType(c.m, objType, d))
            inc n
            c.add AsgnOpr
            # For flexible array member fields, suppress the (NC8*) cast on string literals
            var fldBody = objBody
            let fldType = if fldSym != SymId(0): typeOfField(c.m, fldBody, fldSym) else: default(Cursor)
            let isFlexArr = not cursorIsNil(fldType) and fldType.typeKind == FlexarrayT
            if isFlexArr: c.flags.incl gfInFlexArray
            if n.exprKind == AconstrC and c.m.isImportC(objType): genAconstr c, n, true
            else: c.genx n
            if isFlexArr: c.flags.excl gfInFlexArray
            while n.hasMore: skip n
        elif n.exprKind == OconstrC:
          # inheritance
          c.add Dot
          c.add "Q"
          c.add AsgnOpr
          c.genx n
        else:
          c.genx n
        inc i
      c.add CurlyRi
  of ParC:
    c.add ParLe
    n.into:
      genx c, n
      c.add ParRi
      while n.hasMore: skip n
  of AddrC, HaddrC:
    # C has one `&`: a hidden address is the same `&x`, only the reason differs
    # (see `nifcdecl.AddrKinds`), and C has nowhere to put the reason.
    genAddr c, n
    c.flags.excl gfInCallImportC
  of SizeofC:
    c.add "sizeof"
    c.add ParLe
    n.into:
      genType c, n
      c.add ParRi
      while n.hasMore: skip n
  of AlignofC:
    c.add "NIM_ALIGNOF"
    c.add ParLe
    n.into:
      genType c, n
      c.add ParRi
      while n.hasMore: skip n
  of OffsetofC:
    n.into:
      c.add "offsetof"
      c.add ParLe
      genType c, n
      c.add Comma
      let name = mangleSym(c, n.symId)
      inc n
      c.add name
      c.add ParRi
      while n.hasMore: skip n
  of CallC: genCall c, n
  of InstrC: genInstr c, n
  of AddC: typedBinOp c, n, " + "
  of SubC: typedBinOp c, n, " - "
  of MulC: typedBinOp c, n, " * "
  of DivC: divModOp c, n, " / ", "_Qlengc_sdiv"
  of ModC: divModOp c, n, " % ", "_Qlengc_smod"
  of ShlC: typedBinOp c, n, " << "
  of ShrC: typedBinOp c, n, " >> "
  of BitandC: typedBinOp c, n, " & "
  of BitorC: typedBinOp c, n, " | "
  of BitxorC: typedBinOp c, n, " ^ "
  of BitnotC: typedUnOp c, n, " ~ "
  of AndC: cmpOp c, n, " && "
  of OrC: cmpOp c, n, " || "
  of NotC: unOp c, n, "!"
  of NegC: typedUnOp c, n, "-"
  of EqC: cmpOp c, n, " == "
  of NeqC: cmpOp c, n, " != "
  of LeC: cmpOp c, n, " <= "
  of LtC: cmpOp c, n, " < "
  of CastC: typedUnOp c, n, ""
  of ConvC: typedUnOp c, n, ""
  of SufC:
    var value: Cursor
    var suffix: Cursor
    n.into:
      value = n
      skip n
      suffix = n
      skip n
      while n.hasMore: skip n
    if value.kind == StrLit:
      genx c, value
    else:
      suffixConv c, value, suffix
  of ErrvC, AtC, DerefC, DotC, PatC, OvfC, BaseobjC:
    genLvalue c, n
