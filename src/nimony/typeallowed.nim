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
##   is a generic constraint; the parameter case is checked in `semdecls`.
##
## Views are not restricted here: holding one by value needs `.view` (see
## `semdecls.checkViewPragma`), and a view on the heap is an open question.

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

  TypeError* = object
    bad*: Cursor   ## the offending subtree; `cursorIsNil` when the type is fine
    msg*: string

const
  MetaRoutines = {TemplateY, MacroY}

proc posName(pos: TypePos): string =
  case pos
  of PosLocal: "a variable"
  of PosField: "a field"
  of PosParam: "a parameter"
  of PosReturn: "a return type"
  of PosTypeDecl: "a type declaration"
  of PosElem: "an element type"
  of PosGenericArg: "a generic argument"
  of PosYieldElem: "an element type"

proc isConceptSym(t: Cursor): bool =
  result = false
  if t.isSymbol:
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
  of TypekindT, OrT, AndT, NotT:
    # A type class. As a parameter type `semdecls` already reports it with a
    # better message; templates and macros take it as an argument constraint.
    if pos notin {PosParam, PosTypeDecl} and
        not (pos == PosReturn and routine in MetaRoutines):
      fail t, pos, err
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
    if t.isSymbol and pos in {PosLocal, PosField, PosReturn, PosElem} and
        isConceptSym(t):
      fail t, pos, err

proc checkTypeAllowed*(t: Cursor; pos: TypePos; routine: SymKind): TypeError =
  ## `routine` is the kind of the routine a parameter or return type belongs
  ## to; templates and macros may use the meta types.
  result = TypeError(bad: default(Cursor), msg: "")
  walk t, pos, routine, result
