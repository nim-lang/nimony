#
#           leanback — the Lean verification backend
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#

## `leanback` verifies a module. It is a `.build` tool of stage "shoggoth"
## (`std/leanspec.verifyWithLean`): it reads the module's Shoggoth IR
## (`.s.nif`), where contracts, loop invariants and custom pragmas are still
## present, turns every routine into verification conditions (VCs) and has Lean
## prove them. A VC Lean cannot prove fails the build with the Nim line it
## belongs to.
##
## VCs come from forward symbolic execution over the multi-join IR. A path
## carries the symbolic value of every local (`State.env`), what is known on it
## (`hyps`) and its continuation: a stack of statement lists (`frames`).
##
## - `ite` forks the path.
## - `jmp L` pops frames until one holds `(lab L)` and resumes after it. That
##   is all a forward, scoped jump needs.
## - A `loop` is a cut point: its invariants are proven on entry, every local
##   the body writes is replaced by a fresh variable ("havoc"), the invariants
##   are assumed, and the body runs once. Its `continue` proves the invariants
##   again and ends the path.
## - A call is replaced by its contract: the callee's precondition is a VC.
##   `len`, `[]` and `[]=` on `seq[int]` map to `Nimony.len/get/set` of the
##   Lean prelude (`Nimony.lean`), and a spec function maps to the Lean
##   definition its `lean` pragma names.
## - An element view (`var x: mut int = s[i]`) is the location `(s, i)`.
##
## Nimony's aliasing rules make this sound without a memory model: what a
## routine does not name it does not change, so a `var seq[int]` parameter is a
## plain value inside the body.
##
## Integers are Lean `Int`. Every arithmetic operation of the program is a VC
## that the result fits its type, so the unbounded model agrees with the
## wrapping one. Arithmetic in a contract is plain math: it never runs.
##
## Anything outside the supported fragment is an error, never skipped.

import std / [os, osproc, strutils, tables, sets, syncio, assertions]
include ".." / lib / nifprelude
include ".." / lib / compat2
import ".." / nimony / [nimony_model, decls, programs, reporters]
import ".." / finalir / finalir_model

const
  Prelude = staticRead("Nimony.lean")
  MaxLen = "4611686018427387903"
    ## `system.MaxContainerLen`, as a literal: `grind` does not unfold a
    ## definition

type
  LeanTy = enum
    ltInt, ltProp, ltSeq

  ValKind = enum
    vkTerm, vkView

  Val = object
    kind: ValKind
    term: string   ## vkTerm: the Lean term
    base: SymId    ## vkView: the seq local the view points into
    idx: string    ## vkView: the index, fixed when the view was taken

  FrameKind = enum
    fkList,   ## the rest of a statement list
    fkSingle, ## one statement, not yet run
    fkLoop    ## a loop body; `continue` finds the loop's invariants here

  Frame = object
    kind: FrameKind
    n: Cursor
    invs: seq[Cursor]
    started: bool ## fkLoop: the body has been pushed

  State = object
    env: Table[SymId, Val]
    hyps: seq[string]
    frames: seq[Frame]

  Vc = object
    where, desc: string
    binders: seq[string]
    hyps: seq[string]
    goal: string

  Ctx = object
    decls: Table[SymId, Cursor]  ## routines and types of this module
    tys: Table[SymId, (LeanTy, int)] ## locals: Lean type, bits of an int
    binders: seq[string]         ## `(x : T)` of every fresh variable so far
    names: Table[string, int]
    vcs: seq[Vc]
    entry: Table[SymId, Val]     ## the routine's state on entry, for `old`
    ensures: seq[Cursor]
    resultSym: SymId
    curResult: string            ## what `result` stands for in an `ensures`
    routine: string
    routineDecl: Cursor          ## line info of the VCs at the routine's end
    systemSuffix: string         ## module suffix of `std/system`

proc fail(msg: string; n: Cursor) {.noreturn.} =
  if n.info.isValid:
    quit infoToStr(n.info) & " Error: leanback: " & msg
  else:
    quit "Error: leanback: " & msg

# ---------------------------------------------------------------- declarations

proc loadDecl(c: Ctx; s: SymId): Cursor =
  ## The declaration of `s`: one of this module, else one an import publishes.
  ## A missing one is "no cursor" (`not hasMore`).
  if c.decls.hasKey(s):
    result = c.decls.getOrDefault(s)
  else:
    let res = tryLoadSym(s)
    if res.status == LacksNothing: result = res.decl
    else: result = default(Cursor)

proc pragmasOf(decl: Cursor): Cursor =
  result = asRoutine(decl).pragmas

proc leanName(pragmas: Cursor): string =
  ## The Lean definition a spec function's `{.lean: "Name".}` binds it to.
  result = ""
  if pragmas.substructureKind == PragmasU:
    var p = sub(pragmas)
    while p.hasMore:
      if p.pragmaKind == PragmaP:
        var q = sub(p)
        if q.isSymbol and pool.symBasename(q.symId) == "lean":
          inc q
          if q.isStringLit: result = pool.strings[q.strId]
      skip p

proc semanticsOf(pragmas: Cursor): string =
  result = ""
  if pragmas.substructureKind == PragmasU:
    var p = sub(pragmas)
    while p.hasMore:
      if p.pragmaKind == SemanticsP:
        var q = sub(p)
        if q.isStringLit: result = pool.strings[q.strId]
      skip p

proc genericOrigin(c: Ctx; decl: Cursor): string =
  ## The name of the system routine an instance was made from (`len`, `[]`,
  ## ...), or "": only those have a fixed meaning in the prelude.
  result = ""
  let r = asRoutine(decl)
  if r.typevars.exprKind == AtX:
    var h = sub(r.typevars)
    if h.isSymbol and pool.symModule(h.symId) == c.systemSuffix:
      result = pool.symBasename(h.symId)

proc paramList(decl: Cursor): seq[(SymId, Cursor)] =
  result = @[]
  var p = asRoutine(decl).params
  if p.substructureKind == ParamsU:
    p = sub(p)
    while p.hasMore:
      let l = asLocal(p)
      result.add (l.name.symId, l.typ)
      skip p

proc leanTy(c: Ctx; t: Cursor): (LeanTy, int) =
  case t.typeKind
  of IT:
    var b = sub(t)
    result = (ltInt, int(b.intVal))
    if result[1] <= 0: result[1] = 64
  of BoolT: result = (ltProp, 0)
  of MutT, OutT, SinkT, LentT:
    result = leanTy(c, sub(t))
  else:
    if t.isSymbol:
      let decl = loadDecl(c, t.symId)
      if decl.hasMore and decl.stmtKind == TypeS:
        let td = asTypeDecl(decl)
        if td.typevars.exprKind == AtX:
          var h = sub(td.typevars)
          if h.isSymbol and pool.symBasename(h.symId) == "seq":
            inc h
            if h.typeKind == IT:
              return (ltSeq, 0)
    fail "unsupported type: " & toString(t, false), t

proc isMutType(t: Cursor): bool = t.typeKind in {MutT, OutT}

# ----------------------------------------------------------------- variables

proc leanTyName(t: LeanTy): string =
  case t
  of ltInt: "Int"
  of ltProp: "Prop"
  of ltSeq: "Nimony.Seq"

proc typeFacts(x: string; t: (LeanTy, int)): string =
  case t[0]
  of ltInt:
    let lo = "-" & $(1'u64 shl (t[1]-1))
    let hi = $((1'u64 shl (t[1]-1)) - 1)
    result = "(" & lo & " ≤ " & x & " ∧ " & x & " ≤ " & hi & ")"
  of ltSeq: result = "(Nimony.len " & x & " ≤ " & MaxLen & ")"
  of ltProp: result = ""

proc fresh(c: var Ctx; st: var State; base: string; t: (LeanTy, int)): string =
  ## A new variable, with the facts its type guarantees.
  var b = ""
  for ch in base:
    if ch in {'a'..'z', 'A'..'Z', '0'..'9', '_'}: b.add ch
  if b.len == 0: b = "v"
  let k = c.names.getOrDefault(b) + 1
  c.names[b] = k
  result = "«" & b & "_" & $k & "»"
  c.binders.add "(" & result & " : " & leanTyName(t[0]) & ")"
  let f = typeFacts(result, t)
  if f.len > 0: st.hyps.add f

proc baseName(s: SymId): string = pool.symBasename(s)

var sourceLines = initTable[string, seq[string]]()

proc snippet(n: Cursor): string =
  ## The source line of `n`, to say what a VC is about.
  result = ""
  if n.hasMore and n.info.isValid:
    let file = realFile(pool.filenames[n.info.file])
    if not sourceLines.hasKey(file):
      sourceLines[file] = (try: readFile(file).splitLines except: @[])
    let lines = sourceLines.getOrDefault(file)
    let i = int(n.info.line) - 1
    if i >= 0 and i < lines.len: result = "`" & lines[i].strip & "`"

# --------------------------------------------------------------------- VCs

proc vc(c: var Ctx; st: State; goal, desc: string; n: Cursor) =
  c.vcs.add Vc(where: (if n.info.isValid: infoToStr(n.info) else: c.routine),
               desc: desc, binders: c.binders, hyps: st.hyps, goal: goal)

proc rangeVc(c: var Ctx; st: State; term: string; t: (LeanTy, int); n: Cursor) =
  if t[0] == ltInt:
    c.vc(st, typeFacts(term, t), "no overflow in " & snippet(n), n)

# ------------------------------------------------------------- expressions

proc tr(c: var Ctx; st: var State; n: Cursor; spec: bool): string

proc readSym(c: Ctx; st: State; n: Cursor): string =
  let s = n.symId
  if st.env.hasKey(s):
    let v = st.env.getOrDefault(s)
    if v.kind == vkView:
      result = "(Nimony.get " & st.env.getOrDefault(v.base).term & " " & v.idx & ")"
    else:
      result = v.term
  elif baseName(s) == "MaxContainerLen":
    result = MaxLen
  else:
    fail "unsupported symbol: " & pool.symString(s), n

proc bindParams(c: var Ctx; st: var State; decl: Cursor; args: seq[string]): Table[SymId, Val] =
  result = initTable[SymId, Val]()
  let ps = paramList(decl)
  for i in 0 ..< min(ps.len, args.len):
    result[ps[i][0]] = Val(kind: vkTerm, term: args[i])

proc routineName(decl: Cursor): string =
  ## A routine's name as written: a routine with a `requires` is split into a
  ## checking wrapper `f` and its body `f\`body`, which share the contract.
  result = baseName(asRoutine(decl).name.symId)
  let i = result.find('`')
  if i >= 0: result.setLen i

proc preconditionVcsEnv(c: var Ctx; st: var State; decl: Cursor; env: Table[SymId, Val]; n: Cursor) =
  ## The callee's precondition, its parameters bound by `env`, is a VC.
  ## nimsem publishes a precondition as `requires` or, once every call site is
  ## judged, as `assume`; both are what the callee relies on.
  let pr = pragmasOf(decl)
  if pr.substructureKind != PragmasU: return
  var p = sub(pr)
  while p.hasMore:
    if p.pragmaKind in {RequiresP, AssumeP}:
      var inner = st
      inner.env = env
      let goal = tr(c, inner, sub(p), true)
      c.vc(st, goal, "precondition of `" & routineName(decl) & "` in " & snippet(n), n)
    skip p

proc preconditionVcs(c: var Ctx; st: var State; decl: Cursor; args: seq[string]; n: Cursor) =
  preconditionVcsEnv(c, st, decl, bindParams(c, st, decl, args), n)

proc callArgs(n: Cursor): seq[Cursor] =
  ## The arguments of a call, without the callee.
  result = @[]
  var a = sub(n)
  skip a
  while a.hasMore:
    result.add a
    skip a

proc argBase(a: Cursor): SymId =
  ## The local an argument names: `s` or `(hderef s)`.
  var a = a
  if a.exprKind in {HderefX, HaddrX}: a = sub(a)
  result = if a.isSymbol: a.symId else: SymId(0)

proc modularCall(c: var Ctx; st: var State; n, decl: Cursor): string

proc trCall(c: var Ctx; st: var State; n: Cursor; spec: bool): string =
  var h = sub(n)
  if not h.isSymbol: fail "unsupported indirect call", n
  let callee = h.symId
  let decl = loadDecl(c, callee)
  if not decl.hasMore: fail "cannot load the declaration of " & pool.symString(callee), n
  let args = callArgs(n)
  let pr = pragmasOf(decl)
  if semanticsOf(pr) == "old":
    # `old(e)`: `e` in the state on entry
    var entry = st
    entry.env = c.entry
    return tr(c, entry, args[0], true)
  let ln = leanName(pr)
  let origin = genericOrigin(c, decl)
  if ln.len == 0 and origin notin ["len", "[]", "=="]:
    # an ordinary routine: replaced by its contract. A contract only states
    # facts, so it calls spec functions and nothing else.
    if spec: fail "a contract may only call spec functions: " & pool.symString(callee), n
    return modularCall(c, st, n, decl)
  var terms: seq[string] = @[]
  for a in args: terms.add tr(c, st, a, spec)
  if ln.len > 0:
    result = "(" & ln
    for t in terms: result.add " " & t
    result.add ")"
    return
  case origin
  of "==":
    # the system's `==` for `seq`: equal length and elements
    result = "(" & terms[0] & " = " & terms[1] & ")"
  of "len":
    result = "(Nimony.len " & terms[0] & ")"
  of "[]":
    preconditionVcs(c, st, decl, terms, n)
    result = "(Nimony.get " & terms[0] & " " & terms[1] & ")"
  else:
    fail "unsupported call: " & pool.symString(callee), n

proc arith(c: var Ctx; st: var State; n: Cursor; op: string; spec: bool): string =
  var a = sub(n)
  let t = leanTy(c, a)
  skip a
  let x = tr(c, st, a, spec)
  skip a
  let y = tr(c, st, a, spec)
  result = "(" & x & " " & op & " " & y & ")"
  if not spec: rangeVc(c, st, result, t, n)

proc compare(c: var Ctx; st: var State; n: Cursor; op: string; spec: bool): string =
  var a = sub(n)
  let t = leanTy(c, a)
  skip a
  let x = tr(c, st, a, spec)
  skip a
  let y = tr(c, st, a, spec)
  var op = op
  if t[0] == ltProp:
    case op
    of "=": op = "↔"
    of "≠": return "(¬(" & x & " ↔ " & y & "))"
    else: fail "unsupported comparison of bools", n
  result = "(" & x & " " & op & " " & y & ")"

proc tr(c: var Ctx; st: var State; n: Cursor; spec: bool): string =
  case n.kind
  of IntLit:
    return "(" & $n.intVal & " : Int)"
  of Symbol:
    return readSym(c, st, n)
  else: discard
  case n.exprKind
  of TrueX: result = "True"
  of FalseX: result = "False"
  of ParX: result = tr(c, st, sub(n), spec)
  of HderefX:
    let s = sub(n)
    if not s.isSymbol: fail "unsupported dereference", n
    result = readSym(c, st, s)
  of ExprX:
    # `(expr decls… e)`: an `ensures` binds `result` by declaring it here
    result = ""
    var a = sub(n)
    while a.hasMore:
      if a.stmtKind == ResultS:
        st.env[asLocal(a).name.symId] = Val(kind: vkTerm, term: c.curResult)
      else:
        result = tr(c, st, a, spec)
      skip a
  of AndX, OrX:
    var a = sub(n)
    let x = tr(c, st, a, spec)
    skip a
    let y = tr(c, st, a, spec)
    result = "(" & x & (if n.exprKind == AndX: " ∧ " else: " ∨ ") & y & ")"
  of NotX:
    result = "(¬" & tr(c, st, sub(n), spec) & ")"
  of LtX: result = compare(c, st, n, "<", spec)
  of LeX: result = compare(c, st, n, "≤", spec)
  of EqX: result = compare(c, st, n, "=", spec)
  of NeqX: result = compare(c, st, n, "≠", spec)
  of AddX: result = arith(c, st, n, "+", spec)
  of SubX: result = arith(c, st, n, "-", spec)
  of MulX: result = arith(c, st, n, "*", spec)
  of NegX:
    var a = sub(n)
    let t = leanTy(c, a)
    skip a
    result = "(-" & tr(c, st, a, spec) & ")"
    if not spec: rangeVc(c, st, result, t, n)
  of DotX:
    var a = sub(n)
    let obj = tr(c, st, a, spec)
    skip a
    if a.isSymbol and pool.symBasename(a.symId) == "len":
      result = "(Nimony.len " & obj & ")"
    else:
      fail "unsupported field access", n
  of CallX, InfixX, PrefixX, CmdX:
    result = trCall(c, st, n, spec)
  else:
    fail "unsupported expression: " & toString(n, false), n

# --------------------------------------------------------------- statements

proc writeSeq(c: var Ctx; st: var State; s: SymId; term: string) =
  ## `s` gets a new value: a fresh variable, equal to `term`, keeps the terms
  ## of later statements small.
  let v = fresh(c, st, baseName(s), c.tys.getOrDefault(s))
  st.hyps.add "(" & v & " = " & term & ")"
  st.env[s] = Val(kind: vkTerm, term: v)

proc writeElem(c: var Ctx; st: var State; s: SymId; idx, val: string) =
  writeSeq(c, st, s, "(Nimony.set " & st.env.getOrDefault(s).term & " " & idx & " " & val & ")")

proc assign(c: var Ctx; st: var State; s: SymId; term: string) =
  if c.tys.getOrDefault(s)[0] == ltSeq: writeSeq(c, st, s, term)
  else: st.env[s] = Val(kind: vkTerm, term: term)

proc modularCall(c: var Ctx; st: var State; n, decl: Cursor): string =
  ## A call to a routine that is not part of the prelude: only its contract
  ## counts. The precondition is a VC, every `var` argument gets a fresh value,
  ## the result is a fresh variable, and the postcondition is assumed with
  ## `old(p)` meaning `p` before the call. The result term is returned ("" for
  ## no result).
  let ps = paramList(decl)
  let args = callArgs(n)
  if ps.len != args.len: fail "unsupported call: varargs or default arguments", n
  if hasPragma(pragmasOf(decl), RaisesP):
    # exceptions are lowered after the Shoggoth IR: here the call looks like
    # one that always returns, and the path that raises would be missed
    fail "unsupported call of a routine that raises: " & routineName(decl), n
  var pre = initTable[SymId, Val]()
  var outs: seq[(int, SymId)] = @[]
  for i in 0 ..< ps.len:
    if isMutType(ps[i][1]):
      let b = argBase(args[i])
      if b == SymId(0) or not st.env.hasKey(b): fail "unsupported `var` argument", args[i]
      var a = args[i]
      if a.exprKind in {HderefX, HaddrX}: a = sub(a)
      pre[ps[i][0]] = Val(kind: vkTerm, term: readSym(c, st, a))
      outs.add (i, b)
    else:
      pre[ps[i][0]] = Val(kind: vkTerm, term: tr(c, st, args[i], false))
  preconditionVcsEnv(c, st, decl, pre, n)
  var post = pre
  for (i, b) in outs:
    let v = fresh(c, st, baseName(b), leanTy(c, ps[i][1]))
    post[ps[i][0]] = Val(kind: vkTerm, term: v)
    let cur = st.env.getOrDefault(b)
    if cur.kind == vkView: writeElem(c, st, cur.base, cur.idx, v)
    else: st.env[b] = Val(kind: vkTerm, term: v)
  let r = asRoutine(decl)
  result = ""
  if r.retType.kind != DotToken and r.retType.typeKind != VoidT:
    result = fresh(c, st, routineName(decl), leanTy(c, r.retType))
  let savedEntry = c.entry
  let savedResult = c.curResult
  c.entry = pre
  c.curResult = result
  if r.pragmas.substructureKind == PragmasU:
    var p = sub(r.pragmas)
    while p.hasMore:
      if p.pragmaKind == EnsuresP:
        var inner = st
        inner.env = post
        st.hyps.add tr(c, inner, sub(p), true)
      skip p
  c.entry = savedEntry
  c.curResult = savedResult

proc ensuresVcs(c: var Ctx; st: var State; n: Cursor) =
  for e in c.ensures:
    var inner = st
    let goal = tr(c, inner, e, true)
    c.vc(st, goal, "postcondition " & snippet(e), e)

proc collectInvariants(n: Cursor; invs: var seq[Cursor]) =
  ## The invariants of the loop whose body is `n`; a nested loop keeps its own.
  if n.finalIrKind == InvariantV:
    invs.add sub(n)
  elif n.isTagLit and n.finalIrKind != LoopV:
    var a = sub(n)
    while a.hasMore:
      collectInvariants(a, invs)
      skip a

proc collectWrites(c: Ctx; n: Cursor; views: var Table[SymId, SymId]; w: var HashSet[SymId]) =
  ## The locals a loop body may write. A write through a view is a write to the
  ## local the view points into (`views` maps a view declared in the body to it).
  if not n.isTagLit: return
  case n.stmtKind
  of AsgnS:
    let lhs = sub(n)
    if lhs.isSymbol: w.incl lhs.symId
    else:
      let b = argBase(lhs)
      if b != SymId(0): w.incl views.getOrDefault(b, b)
  of IncS, DecS:
    var a = sub(n)
    skip a
    let b = argBase(a)
    if b != SymId(0): w.incl views.getOrDefault(b, b)
  of VarS, LetS, CursorS:
    let l = asLocal(n)
    if isMutType(l.typ) and l.val.exprKind == CallX:
      let args = callArgs(l.val)
      if args.len > 0 and argBase(args[0]) != SymId(0):
        views[l.name.symId] = argBase(args[0])
  of CallS:
    var h = sub(n)
    if h.isSymbol:
      let decl = loadDecl(c, h.symId)
      if decl.hasMore:
        let ps = paramList(decl)
        let args = callArgs(n)
        for i in 0 ..< min(ps.len, args.len):
          if isMutType(ps[i][1]):
            let b = argBase(args[i])
            if b != SymId(0): w.incl views.getOrDefault(b, b)
  else: discard
  var a = sub(n)
  while a.hasMore:
    collectWrites(c, a, views, w)
    skip a

proc run(c: var Ctx; st: var State)

proc execLocal(c: var Ctx; st: var State; n: Cursor) =
  let l = asLocal(n)
  let s = l.name.symId
  let t = leanTy(c, l.typ)
  c.tys[s] = t
  if isMutType(l.typ) and l.val.exprKind == CallX:
    # an element view `var x: mut int = s[i]`
    var h = sub(l.val)
    let decl = if h.isSymbol: loadDecl(c, h.symId) else: default(Cursor)
    if not decl.hasMore or genericOrigin(c, decl) != "[]":
      fail "unsupported view", n
    let args = callArgs(l.val)
    let b = argBase(args[0])
    if b == SymId(0) or not st.env.hasKey(b): fail "unsupported view base", n
    let sterm = st.env.getOrDefault(b).term
    let idx = tr(c, st, args[1], false)
    preconditionVcs(c, st, decl, @[sterm, idx], l.val)
    st.env[s] = Val(kind: vkView, base: b, idx: idx)
  elif l.val.kind == DotToken:
    st.env[s] = Val(kind: vkTerm, term: fresh(c, st, baseName(s), t))
  else:
    assign(c, st, s, tr(c, st, l.val, false))

proc execAsgn(c: var Ctx; st: var State; n: Cursor) =
  var a = sub(n)
  let lhs = a
  skip a
  let rhs = tr(c, st, a, false)
  if lhs.isSymbol:
    assign(c, st, lhs.symId, rhs)
  elif lhs.exprKind == HderefX and sub(lhs).isSymbol:
    let s = sub(lhs).symId
    let v = st.env.getOrDefault(s)
    if v.kind == vkView: writeElem(c, st, v.base, v.idx, rhs)
    else: assign(c, st, s, rhs)
  else:
    fail "unsupported assignment target", n

proc execIncDec(c: var Ctx; st: var State; n: Cursor) =
  var a = sub(n)
  let t = leanTy(c, a)
  skip a
  # `inc x`, or through a `var int` parameter or an element view `inc s[i]`
  let target = if a.exprKind == HderefX: sub(a) else: a
  if not target.isSymbol: fail "unsupported inc/dec target", n
  let s = target.symId
  let x = readSym(c, st, target)
  skip a
  let amount = if a.hasMore: tr(c, st, a, false) else: "1"
  let term = "(" & x & (if n.stmtKind == IncS: " + " else: " - ") & amount & ")"
  rangeVc(c, st, term, t, n)
  let cur = st.env.getOrDefault(s)
  if cur.kind == vkView: writeElem(c, st, cur.base, cur.idx, term)
  else: st.env[s] = Val(kind: vkTerm, term: term)

proc execCallStmt(c: var Ctx; st: var State; n: Cursor) =
  var h = sub(n)
  if not h.isSymbol: fail "unsupported indirect call", n
  let decl = loadDecl(c, h.symId)
  if not decl.hasMore: fail "cannot load the declaration of " & pool.symString(h.symId), n
  if genericOrigin(c, decl) == "[]=":
    let args = callArgs(n)
    let b = argBase(args[0])
    if b == SymId(0) or not st.env.hasKey(b): fail "unsupported `[]=` target", n
    let sterm = st.env.getOrDefault(b).term
    let idx = tr(c, st, args[1], false)
    let v = tr(c, st, args[2], false)
    preconditionVcs(c, st, decl, @[sterm, idx, v], n)
    writeElem(c, st, b, idx, v)
  elif leanName(pragmasOf(decl)).len > 0 or semanticsOf(pragmasOf(decl)).len > 0:
    fail "a spec function called as a statement: " & pool.symString(h.symId), n
  else:
    discard modularCall(c, st, n, decl)

proc execLoop(c: var Ctx; st: var State; n: Cursor) =
  let body = sub(n)
  var invs: seq[Cursor] = @[]
  collectInvariants(body, invs)
  for inv in invs:
    var inner = st
    c.vc(st, tr(c, inner, inv, true), "loop invariant on entry " & snippet(inv), inv)
  var views = initTable[SymId, SymId]()
  var w = initHashSet[SymId]()
  collectWrites(c, body, views, w)
  for s in w:
    if st.env.hasKey(s):
      let v = st.env.getOrDefault(s)
      let target = if v.kind == vkView: v.base else: s
      st.env[target] = Val(kind: vkTerm, term: fresh(c, st, baseName(target), c.tys.getOrDefault(target)))
  for inv in invs:
    st.hyps.add tr(c, st, inv, true)
  st.frames.add Frame(kind: fkLoop, n: body, invs: invs)

proc execJmp(c: var Ctx; st: var State; n: Cursor) =
  let target = sub(n)
  var i = st.frames.high
  while i >= 0:
    if st.frames[i].kind == fkList:
      var a = st.frames[i].n
      while a.hasMore:
        if a.finalIrKind == LabV and sub(a).symId == target.symId:
          skip a
          st.frames[i].n = a
          st.frames.setLen i+1
          return
        skip a
    dec i
  fail "jump target not found", n

proc exec(c: var Ctx; st: var State; n: Cursor): bool =
  ## Runs one statement; false when the path ends here.
  result = true
  case n.finalIrKind
  of IteV:
    var a = sub(n)
    let cond = tr(c, st, a, false)
    skip a
    let thenPart = a
    skip a
    var other = st
    other.hyps.add "(¬" & cond & ")"
    if a.hasMore and a.kind != DotToken:
      other.frames.add Frame(kind: fkSingle, n: a)
    run(c, other)
    st.hyps.add cond
    if thenPart.kind != DotToken:
      st.frames.add Frame(kind: fkSingle, n: thenPart)
    return
  of LoopV:
    execLoop(c, st, n)
    return
  of LabV, InvariantV:
    return
  of JmpV:
    execJmp(c, st, n)
    return
  of ContinueV:
    var i = st.frames.high
    while i >= 0 and st.frames[i].kind != fkLoop: dec i
    if i < 0: fail "`continue` outside of a loop", n
    for inv in st.frames[i].invs:
      var inner = st
      c.vc(st, tr(c, inner, inv, true), "loop invariant preserved " & snippet(inv), inv)
    return false
  of AssertV:
    let cond = tr(c, st, sub(n), true)
    c.vc(st, cond, "assertion " & snippet(n), n)
    st.hyps.add cond
    return
  of AssumeV:
    st.hyps.add tr(c, st, sub(n), true)
    return
  else: discard
  case n.stmtKind
  of StmtsS, ScopeS:
    st.frames.add Frame(kind: fkList, n: sub(n))
  of VarS, LetS, CursorS:
    execLocal(c, st, n)
  of ResultS:
    let l = asLocal(n)
    c.resultSym = l.name.symId
    let t = leanTy(c, l.typ)
    c.tys[c.resultSym] = t
    st.env[c.resultSym] = Val(kind: vkTerm, term: fresh(c, st, "result", t))
  of AsgnS:
    execAsgn(c, st, n)
  of IncS, DecS:
    execIncDec(c, st, n)
  of CallS:
    execCallStmt(c, st, n)
  of DiscardS:
    let e = sub(n)
    if e.kind != DotToken: discard tr(c, st, e, false)
  of RetS:
    let e = sub(n)
    if e.kind != DotToken: c.curResult = tr(c, st, e, false)
    ensuresVcs(c, st, n)
    result = false
  else:
    fail "unsupported statement: " & toString(n, false), n

proc run(c: var Ctx; st: var State) =
  ## Runs the path until it ends: at a `ret`, a `continue` or the end of the
  ## routine body (the postcondition is checked there).
  while true:
    if st.frames.len == 0:
      if c.resultSym != SymId(0):
        c.curResult = st.env.getOrDefault(c.resultSym).term
      ensuresVcs(c, st, c.routineDecl)
      return
    let top = st.frames.high
    var stmt = default(Cursor)
    case st.frames[top].kind
    of fkList:
      if not st.frames[top].n.hasMore:
        st.frames.setLen top
        continue
      stmt = st.frames[top].n
      skip st.frames[top].n
    of fkSingle:
      stmt = st.frames[top].n
      st.frames.setLen top
    of fkLoop:
      # the body runs once; the frame stays for `continue` to find, and the
      # body always ends in one
      if st.frames[top].started: fail "loop body without `continue`", st.frames[top].n
      st.frames[top].started = true
      st.frames.add Frame(kind: fkSingle, n: st.frames[top].n)
      continue
    if not exec(c, st, stmt): return

# ----------------------------------------------------------------- routines

proc verifyRoutine(c: var Ctx; decl: Cursor) =
  let r = asRoutine(decl, SkipInclBody)
  c.routine = pool.symString(r.name.symId)
  c.routineDecl = decl
  c.binders = @[]
  c.names = initTable[string, int]()
  c.tys = initTable[SymId, (LeanTy, int)]()
  c.ensures = @[]
  c.resultSym = SymId(0)
  c.curResult = ""
  var st = State()
  for (s, t) in paramList(decl):
    let lt = leanTy(c, t)
    c.tys[s] = lt
    st.env[s] = Val(kind: vkTerm, term: fresh(c, st, baseName(s), lt))
  c.entry = st.env
  if r.retType.kind != DotToken and r.retType.typeKind != VoidT:
    discard leanTy(c, r.retType) # the result's type must be supported
  if r.pragmas.substructureKind == PragmasU:
    var p = sub(r.pragmas)
    while p.hasMore:
      case p.pragmaKind
      of RequiresP, AssumeP: st.hyps.add tr(c, st, sub(p), true)
      of EnsuresP: c.ensures.add sub(p)
      else: discard
      skip p
  st.frames.add Frame(kind: fkSingle, n: r.body)
  run(c, st)

proc isVerified(decl: Cursor): bool =
  ## Every routine of the module with a body, except generic ones (whose
  ## instances live elsewhere), instances, and spec functions (`lean`).
  let r = asRoutine(decl, SkipInclBody)
  result = r.kind in {ProcY, FuncY, ConverterY} and
    r.typevars.kind == DotToken and r.body.stmtKind == StmtsS and
    leanName(r.pragmas).len == 0 and semanticsOf(r.pragmas).len == 0

# ---------------------------------------------------------------- emission

proc emit(c: Ctx; lines: var seq[(int, int)]): string =
  ## The Lean file; `lines[k]` is the line range of VC `k`.
  result = Prelude & "\nnamespace NimonyVc\nopen Nimony\n\n"
  var line = result.count('\n') + 1
  for k, v in c.vcs:
    var t = "-- " & v.where & ": " & v.desc.replace('\n', ' ') & "\n"
    t.add "theorem vc" & $k & " :"
    if v.binders.len > 0:
      t.add " ∀ " & v.binders.join(" ") & ","
    t.add "\n"
    for h in v.hyps: t.add "    " & h & " →\n"
    t.add "    " & v.goal & " := by\n  nimony_vc\n\n"
    let n = t.count('\n')
    lines.add (line, line + n - 1)
    line.inc n
    result.add t
  result.add "end NimonyVc\n"

proc findLean(): string =
  result = getEnv("LEAN")
  if result.len == 0: result = findExe("lean")
  if result.len == 0:
    let elan = getHomeDir() / ".elan" / "bin" / "lean"
    if fileExists(elan): result = elan
  if result.len == 0:
    quit "Error: leanback: cannot find `lean`; install it with elan or set $LEAN"

proc main() =
  var args: seq[string] = @[]
  for i in 1 .. paramCount():
    let a = paramStr(i)
    if a.startsWith("--stdcachedir:"): prog.stdDir = a.substr("--stdcachedir:".len)
    else: args.add a
  if args.len < 2:
    quit "usage: leanback [--stdcachedir:DIR] <module.s.nif> <out>"
  let input = args[^2]
  let output = args[^1]
  var buf = createTokenBuf()
  var n = setupProgram(input, output, buf, hasIndex = true)
  var c = Ctx()
  var routines: seq[Cursor] = @[]
  if n.stmtKind != StmtsS: quit "Error: leanback: not a module: " & input
  var a = sub(n)
  while a.hasMore:
    case a.stmtKind
    of ProcS, FuncS, ConverterS, MethodS:
      let r = asRoutine(a)
      c.decls[r.name.symId] = a
      if isVerified(a): routines.add a
    of TypeS:
      c.decls[asTypeDecl(a).name.symId] = a
    of ImportS:
      # `(import (kv suffix "path"))`: which suffix is `std/system`
      var i = sub(a)
      while i.hasMore:
        if i.substructureKind == KvU:
          var kv = sub(i)
          let suffix = if kv.kind == Ident: pool.strings[kv.strId] else: ""
          inc kv
          if kv.isStringLit and pool.strings[kv.strId].endsWith("std/system.nim"):
            c.systemSuffix = suffix
        skip i
    else: discard
    skip a
  for r in routines: verifyRoutine(c, r)

  var lines: seq[(int, int)] = @[]
  let leanFile = output & ".lean"
  writeFile leanFile, emit(c, lines)
  let (outp, code) = execCmdEx(quoteShell(findLean()) & " " & quoteShell(leanFile))
  if code != 0:
    var failed = initHashSet[int]()
    var report = ""
    for l in outp.splitLines:
      # `file.lean:LINE:COL: error: …`
      let parts = l.split(':')
      if parts.len >= 4 and parts[3].strip.startsWith("error") and parts[1].allCharsInSet(Digits):
        let line = parseInt(parts[1])
        var found = false
        for k, r in lines:
          if line >= r[0] and line <= r[1]:
            found = true
            let msg = c.vcs[k].where & " Error: cannot prove " & c.vcs[k].desc & "\n"
            if not failed.containsOrIncl(k) and msg notin report:
              report.add msg
        if not found:
          report.add "Error: leanback: " & l & "\n"
    if report.len == 0: report = outp
    writeFile leanFile & ".log", outp
    quit report & "(Lean's output: " & leanFile & ".log)"
  writeFile output, "(.nif27)\n(stmts (lean \"verified\" " & $c.vcs.len & "))\n"

main()
