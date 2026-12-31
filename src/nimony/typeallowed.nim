#       Nimony
# (c) Copyright 2026 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

## Which types may appear where. A semchecked type is walked once at its
## declaration site (local, field, parameter, return type, type section);
## children of a type constructor are checked as element positions. Nominal
## types stop the walk: their bodies were checked at their own declaration,
## and a generic instance's fields are checked when the instance is built.
##
## The rules (doc/language.md, "Type positions"):
##
## - `var` is allowed only for parameters and return types, `out` and `sink`
##   only for parameters, `lent` only for return types. None of them nests,
##   except that a returned tuple may hold `var` and `lent`: `(int, var T)`.
## - `untyped` and `typed` are template and macro parameter and return types.
## - `typedesc[T]` is a parameter or return type.
## - `void` is a return type, a generic argument (`CritBitTree[void]`) or a
##   template or macro parameter.
## - `varargs` is a parameter type.
## - A type class (`SomeInteger`, `int or float`, a concept, bare `typedesc`)
##   is a generic constraint or a template or macro parameter or return type;
##   `semdecls` reports a routine's type class parameter with a better message.
##
## - A `static` parameter (`N: static[T]`, `x: static[T]`) cannot hold a
##   `set`, not even inside a tuple or array: its value is part of a type's or
##   an instance's identity, and that identity is the value's tree, so
##   `{A, B}` and `{B, A}` would be different. Deciding when two set
##   expressions are equal is not the compiler's job (nimony#2726).
##
## Views are not restricted here: holding one by value marks a type `.hasView`
## (see `semdecls.markHasView`), and a view on the heap is an open question.

include ".." / lib / nifprelude
import nimony_model, decls, programs, renderer

type
  TypePos* = enum
    PosLocal       ## `var`/`let`/`const`/`cursor`, global or not
    PosField       ## an object field
    PosParam       ## a routine parameter
    PosReturn      ## a routine return type
    PosTypeDecl    ## the body of a type declaration
    PosElem        ## a child of a type constructor: tuple field, array/seq
                   ## element, pointer target, `var` target ...
    PosGenericArg  ## an argument of a generic type invocation
    PosYieldElem   ## a field of a returned tuple: `(int, var T)`
    PosSizeof      ## the operand of `sizeof`: a type with a size
    PosStatic      ## the element type of a `static` parameter

  TypeError* = object
    bad*: Cursor   ## the offending subtree; `cursorIsNil` when the type is fine
    msg*: string

const
  MetaRoutines = {TemplateY, MacroY}

func posName(pos: TypePos): string =
  case pos
  of PosLocal: "a variable"
  of PosField: "a field"
  of PosParam: "a parameter"
  of PosReturn: "a return type"
  of PosTypeDecl: "a type declaration"
  of PosElem: "an element type"
  of PosGenericArg: "a generic argument"
  of PosYieldElem: "an element type"
  of PosSizeof: "`sizeof`"
  of PosStatic: "a `static` parameter"

proc isTypeClass*(t: Cursor): bool =
  result = t.typeKind in {TypekindT, OrT, AndT, NotT}
  if not result and t.isSymbol:
    let res = tryLoadSym(t.symId)
    if res.status == LacksNothing and res.decl.symKind == TypeY:
      let decl = asTypeDecl(res.decl)
      result = decl.body.typeKind == ConceptT or
        (decl.typevars.isDotToken and decl.body.typeKind in {OrT, AndT, NotT})

proc walk(t: Cursor; pos: TypePos; routine: SymKind; err: var TypeError)

proc fail(t: Cursor; pos: TypePos; err: var TypeError) =
  if cursorIsNil(err.bad):
    err.bad = t
    err.msg = "invalid type '" & typeToString(t) & "' for " & posName(pos)

proc walkProcType(t: Cursor; err: var TypeError) =
  var params = skipProcTypeToParams(t)
  if params.isParamsTag:
    var ret = params
    skip ret
    var p = sub(params)
    while p.hasMore and cursorIsNil(err.bad):
      if p.substructureKind in {ParamU, StaticParamU}:
        let local = takeLocal(p, SkipFinalParRi)
        walk local.typ, PosParam, ProcY, err
      else:
        skip p # an `(err …)` already reported by semParams
    if not ret.isDotToken:
      walk ret, PosReturn, ProcY, err

proc walkStatic(t: Cursor; err: var TypeError) =
  case t.typeKind
  of SetT:
    fail t, PosStatic, err
  of ArrayT:
    walkStatic t.childCursor, err
  of TupleT:
    var f = sub(t)
    while f.hasMore and cursorIsNil(err.bad):
      walkStatic getTupleFieldType(f), err
      skip f
  else: discard

proc walk(t: Cursor; pos: TypePos; routine: SymKind; err: var TypeError) =
  case t.typeKind
  of MutT:
    if pos notin {PosParam, PosReturn, PosTypeDecl, PosYieldElem}: fail t, pos, err
    else: walk t.childCursor, PosElem, routine, err
  of OutT, SinkT:
    if pos notin {PosParam, PosTypeDecl}: fail t, pos, err
    else: walk t.childCursor, PosElem, routine, err
  of LentT:
    if pos notin {PosReturn, PosTypeDecl, PosYieldElem}: fail t, pos, err
    else: walk t.childCursor, PosElem, routine, err
  of UntypedT, TypedT:
    if not (pos in {PosParam, PosReturn} and routine in MetaRoutines) and
        pos != PosTypeDecl:
      fail t, pos, err
  of TypedescT:
    if pos notin {PosParam, PosReturn, PosTypeDecl}: fail t, pos, err
  of VoidT:
    # a template's `void` parameter takes a statement: `myif(body: void)`
    if pos notin {PosReturn, PosGenericArg, PosTypeDecl} and
        not (pos == PosParam and routine in MetaRoutines):
      fail t, pos, err
  of VarargsT:
    if pos != PosParam: fail t, pos, err
    else:
      # `varargs[untyped]`, `varargs[typed]` for templates and macros
      let elem = t.childCursor
      if elem.typeKind in {UntypedT, TypedT} and routine in MetaRoutines:
        discard
      else:
        walk elem, PosElem, routine, err
  of OwnedT, NiltT:
    walk t.childCursor, pos, routine, err
  of PtrT, RefT, ArrayT, UarrayT, SetT, DistinctT:
    walk t.childCursor, PosElem, routine, err
  of TupleT:
    let elemPos = if pos == PosReturn: PosYieldElem else: PosElem
    var f = sub(t)
    while f.hasMore and cursorIsNil(err.bad):
      walk getTupleFieldType(f), elemPos, routine, err
      skip f
  of InvokeT:
    var a = sub(t)
    skip a # the generic type
    while a.hasMore and cursorIsNil(err.bad):
      walk a, PosGenericArg, routine, err
      skip a
  of ProctypeT, ItertypeT:
    walkProcType t, err
  else:
    if pos != PosTypeDecl and isTypeClass(t) and
        not (pos in {PosParam, PosReturn} and routine in MetaRoutines):
      fail t, pos, err

proc checkTypeAllowed*(t: Cursor; pos: TypePos; routine: SymKind): TypeError =
  ## `routine` is the kind of the routine a parameter or return type belongs
  ## to; templates and macros may use the meta types.
  result = TypeError(bad: default(Cursor), msg: "")
  if pos == PosStatic:
    walkStatic t, result
  else:
    walk t, pos, routine, result

proc holdsNoLocation(t: Cursor; depth: int): bool =
  ## Is `t` a plain value: no `var`, `ptr`, `ref`, view, `seq` or `string`
  ## anywhere in it, so nothing reached from it outlives a call that takes it
  ## by value? Atoms, enums, sets, and arrays, tuples, `distinct`s and objects
  ## (without a parent) of them. Anything else, a type variable included,
  ## answers false.
  if depth <= 0: return false
  case t.typeKind
  of IntT, UIntT, FloatT, BoolT, CharT, SetT, EnumT, HoleyEnumT:
    result = true
  of ArrayT, DistinctT:
    result = holdsNoLocation(t.childCursor, depth-1)
  of TupleT:
    result = true
    var f = sub(t)
    while f.hasMore and result:
      result = holdsNoLocation(getTupleFieldType(f), depth-1)
      skip f
  of ObjectT:
    var f = sub(t)
    result = f.isDotToken # an object with a parent carries a type header
    skip f # the parent slot
    while f.hasMore and result:
      if f.substructureKind == FldU:
        result = holdsNoLocation(asLocal(f).typ, depth-1)
        skip f
      else:
        result = false # a `case` part and the like: do not guess
  else:
    result = false
    if t.isSymbol:
      let res = tryLoadSym(t.symId)
      if res.status == LacksNothing and res.decl.symKind == TypeY:
        let decl = asTypeDecl(res.decl)
        if decl.typevars.isDotToken and not hasPragma(decl.pragmas, ViewP) and
            not hasPragma(decl.pragmas, HasViewP):
          result = holdsNoLocation(decl.body, depth-1)

proc checkVarResultSource*(params, ret: Cursor): TypeError =
  ## A `var T` result is derived from the routine's first parameter or
  ## reached through a `ptr`/`ref` ("Var return type"). A first parameter
  ## that is a plain value (`int`) has nothing to borrow from, and the call
  ## site cannot tell a borrow of it from a heap location: such a signature
  ## is an error (#3482). A routine without parameters may return a global.
  ## `semdecls.checkVarResultSignature` exempts `.establishesBorrow` routines.
  result = TypeError(bad: default(Cursor), msg: "")
  if ret.typeKind == MutT and params.isParamsTag:
    var p = sub(params)
    if p.hasMore and p.substructureKind == ParamU:
      let first = asLocal(p).typ
      if holdsNoLocation(first, 20):
        result.bad = ret
        result.msg = "a `var` result must be derived from the first parameter, but '" &
          typeToString(first) & "' is a plain value that cannot be borrowed from"
