#       Nif library
# (c) Copyright 2024 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

## Parse NIF into a packed tree representation.

import "../lib/codeblock"
import std / [assertions, syncio]
include "../lib" / nifprelude
import ".." / models / [leng_tags, callconv_tags, tags]
export leng_tags, callconv_tags

proc bug*(msg: string) {.noreturn.} =
  when defined(debug):
    writeStackTrace()
  quit "BUG: " & msg

proc skipParRi*(n: var Cursor) =
  # XXX: Give Leng some better error reporting.
  if not n.hasMore:
    consumeParRi n
  else:
    when defined(debug):
      writeStackTrace()
    quit "expected ')', but got: " & $n.kind

template tagEnum*(c: Cursor): TagEnum = cast[TagEnum](cursorTagId(c))

func stmtKind*(c: Cursor): LengStmt {.inline.} =
  if c.isTagLit and rawTagIsLengStmt(tagEnum(c)):
    result = cast[LengStmt](tagEnum(c))
  else:
    result = NoStmt

proc pragmaKind*(c: Cursor): LengPragma {.inline.} =
  if c.isTagLit:
    let e = tagEnum(c)
    if rawTagIsLengPragma(e):
      result = cast[LengPragma](e)
    else:
      result = NoPragma
  elif c.kind == Ident:
    let tagId = globalTags.registerTag(pool.strings[c.strId])
    if rawTagIsLengPragma(cast[TagEnum](tagId)):
      result = cast[LengPragma](tagId)
    else:
      result = NoPragma
  else:
    result = NoPragma

func substructureKind*(c: Cursor): LengOther {.inline.} =
  if c.isTagLit and rawTagIsLengOther(tagEnum(c)):
    result = cast[LengOther](cursorTagId(c))
  else:
    result = NoSub

func typeKind*(c: Cursor): LengType {.inline.} =
  if c.isTagLit:
    if rawTagIsLengType(tagEnum(c)):
      result = cast[LengType](cursorTagId(c))
    else:
      result = NoType
  elif c.kind == DotToken:
    result = VoidT
  else:
    result = NoType

func typeQual*(c: Cursor): LengTypeQualifier {.inline.} =
  if c.isTagLit and rawTagIsLengTypeQualifier(tagEnum(c)):
    result = cast[LengTypeQualifier](cursorTagId(c))
  else:
    result = NoQualifier

proc callConvKind*(c: Cursor): CallConv {.inline.} =
  if c.isTagLit:
    if rawTagIsCallConv(tagEnum(c)):
      result = cast[CallConv](cursorTagId(c))
    else:
      result = NoCallConv
  elif c.kind == Ident:
    let tagId = globalTags.registerTag(pool.strings[c.strId])
    if rawTagIsCallConv(cast[TagEnum](tagId)):
      result = cast[CallConv](tagId)
    else:
      result = NoCallConv
  else:
    result = NoCallConv

func exprKind*(c: Cursor): LengExpr {.inline.} =
  if c.isTagLit:
    if rawTagIsLengExpr(tagEnum(c)):
      result = cast[LengExpr](cursorTagId(c))
    else:
      result = NoExpr
  else:
    result = NoExpr

const AddrKinds* = {AddrC, HaddrC}
  ## The nifstreams-cursor twin of `nifcdecl.AddrKinds` (the two decoders are
  ## split by cursor API, not by vocabulary). `(addr x)` and `(haddr x)` both
  ## denote x's address and lower identically; they are separate tags so a
  ## consumer that cares *why* the address was taken can tell them apart.
  ## Matching only one of them is almost always a bug — an escape or
  ## address-taken analysis that misses `haddr` would let a `var` argument slip
  ## past it — so match this set unless the difference is the point.

func symKind*(c: Cursor): LengSym {.inline.} =
  if c.isTagLit:
    if rawTagIsLengSym(tagEnum(c)):
      result = cast[LengSym](tagEnum(c))
    else:
      result = NoSym
  else:
    result = NoSym

func tracebackTypeC*(n: Cursor): Cursor =
  assert n.typeKind in {ObjectT, UnionT, ArrayT, EnumT, ProctypeT}
  result = n
  while result.stmtKind != TypeS:
    unsafeDec result


# Read helpers:

template elementType*(n: Cursor): Cursor = n.childCursor

type
  TypeDecl* = object
    name*, pragmas*, body*: Cursor

func asTypeDeclImpl(n: var Cursor): TypeDecl =
  ## Reads child positions; advances `n` past the (type) scope close.
  assert n.stmtKind == TypeS
  n.into:
    result = TypeDecl(name: n)
    skip n
    result.pragmas = n
    skip n
    result.body = n
    skip n  # consume body so the into-epilogue closes the scope cleanly

func asTypeDecl*(n: Cursor): TypeDecl =
  var n = n
  asTypeDeclImpl(n)  # local cursor is dropped on return

func takeTypeDecl*(n: var Cursor): TypeDecl =
  asTypeDeclImpl(n)  # advances `n` past the close

type
  FieldDecl* = object
    name*, pragmas*, typ*: Cursor

func takeFieldDecl*(n: var Cursor): FieldDecl =
  assert n.substructureKind == FldU
  n.into:
    result = FieldDecl(name: n)
    skip n
    result.pragmas = n
    skip n
    result.typ = n
    skip n

type
  ParamDecl* = object
    name*, pragmas*, typ*: Cursor

func takeParamDecl*(n: var Cursor): ParamDecl =
  assert n.substructureKind == ParamU
  n.into:
    result = ParamDecl(name: n)
    skip n
    result.pragmas = n
    skip n
    result.typ = n
    skip n


type
  ProcType* = object
    params*, returnType*, pragmas*: Cursor

func takeProcType*(n: var Cursor): ProcType =
  if n.typeKind == ParamsT:
    # Already inside a (proc/proctype) scope; the caller entered. Read the
    # remaining sibling cursors without entering a new scope.
    assert n.typeKind == ParamsT or n.kind == DotToken
    result = ProcType(params: n)
    skip n
    result.returnType = n
    skip n
    result.pragmas = n
    skip n
    if n.kind == DotToken:
      inc n
  else:
    assert n.stmtKind == ProcS or n.typeKind == ProctypeT
    n.into:  # enter (proc ...) / (proctype ...)
      skip n # name
      assert n.typeKind == ParamsT or n.kind == DotToken
      result = ProcType(params: n)
      skip n
      result.returnType = n
      skip n
      result.pragmas = n
      skip n
      if n.hasMore and n.kind == DotToken:
        inc n
      while n.hasMore: skip n

type
  ProcDecl* = object
    name*, params*, returnType*, pragmas*, body*: Cursor

func takeProcDecl*(n: var Cursor): ProcDecl =
  assert n.stmtKind == ProcS
  n.into:
    result = ProcDecl(name: n)
    skip n
    result.params = n
    skip n
    result.returnType = n
    skip n
    result.pragmas = n
    skip n
    result.body = n
    skip n

type
  VarDecl* = object
    name*, pragmas*, typ*, value*: Cursor

func takeVarDecl*(n: var Cursor): VarDecl =
  assert n.stmtKind in {GvarS, TvarS, VarS, ConstS}
  n.into:
    result = VarDecl(name: n)
    skip n
    result.pragmas = n
    skip n
    result.typ = n
    skip n
    result.value = n
    skip n

# ── Tag-typed intent overloads (mirrors nimony_model's pattern) ─────────────

type LengTagKind* =
  LengStmt | LengExpr | LengType | LengOther | LengPragma | LengSym

# See `nimony_model.nim`'s `tagDispatch` for the rationale: tag-class
# templates dispatch via `when expected is X` and use `==`/`$` operators
# that don't exist on the union itself, so we mark them `.untyped` under
# nimony so the body isn't typechecked at definition time.
when defined(nimony):
  {.pragma: tagDispatch, untyped.}
else:
  {.pragma: tagDispatch.}

template kindMatches(c: Cursor; expected: LengTagKind): bool {.tagDispatch.} =
  when expected is LengStmt:    c.stmtKind == expected
  elif expected is LengExpr:    c.exprKind == expected
  elif expected is LengType:    c.typeKind == expected
  elif expected is LengOther:   c.substructureKind == expected
  elif expected is LengPragma:  c.pragmaKind == expected
  elif expected is LengSym:     c.symKind == expected
  else:                         false

template skip*(c: var Cursor; expected: LengTagKind) {.tagDispatch.} =
  assert kindMatches(c, expected),
    "skip " & $expected & ": cursor at kind=" & $c.kind
  skip c

template inc*(c: var Cursor; expected: LengTagKind) {.tagDispatch.} =
  assert kindMatches(c, expected),
    "inc " & $expected & ": cursor at kind=" & $c.kind
  inc c

template into*(c: var Cursor; expected: LengTagKind; body: CodeBlock) {.tagDispatch.} =
  assert kindMatches(c, expected),
    "into " & $expected & ": cursor at kind=" & $c.kind
  into c:
    body

template loopInto*(c: var Cursor; expected: LengTagKind; body: CodeBlock) {.tagDispatch.} =
  assert kindMatches(c, expected),
    "loopInto " & $expected & ": cursor at kind=" & $c.kind
  loopInto c:
    body
