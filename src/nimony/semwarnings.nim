#       Nimony
# (c) Copyright 2026 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

## The warnings of the semantic checker.
##
## Warnings are reported once a module is checked and free of errors, by a pass
## over its tree. Sem itself only keeps track of the switches
## (`{.push warning[Deprecated]: off.}`): every switch is recorded with its
## position, and a warning asks for the last one before its own position. So a
## use that sem replaced (a template call, an alias), which the tree has in its
## list of expanded symbols and no longer where it was written, is still
## switched off by the section it was written in.

when defined(nimony):
  {.feature: "lenientnils".}
import std / [tables, sets, algorithm, strutils, assertions, syncio]
include ".." / lib / nifprelude
include ".." / lib / compat2
import ".." / lib / symparser
import nimony_model, decls, programs, reporters, nifconfig, langmodes, semdata, semos

# ------------------ switches ------------------------------------------

proc isWarningSwitch*(n: Cursor): bool =
  ## `n` is the `warning[Name]` of `warning[Name]: on|off`.
  result = false
  if n.isTagLit and n.exprKind == AtX:
    let name = n.childCursor
    result = name.isIdent and cmpIgnoreStyle(pool.strings[name.strId], "warning") == 0

proc switchWarning*(c: var SemContext; n: Cursor): bool =
  ## Applies the `warning[Name]: on|off` whose `warning[Name]` `n` is at. False
  ## if it is malformed. A warning of Nim's that Nimony does not have is
  ## accepted and ignored, so that code can be shared with Nim.
  var name = n.childCursor
  skip name
  var value = n
  skip value
  result = name.hasMore and name.isIdent and value.hasMore and value.isIdent
  if result:
    let kind = parseWarningKind(pool.strings[name.strId])
    let info = n.info
    case normalize(pool.strings[value.strId])
    of "on", "true":
      if kind != NoWarning: c.warningsOff.excl kind
    of "off", "false":
      if kind != NoWarning: c.warningsOff.incl kind
    else: result = false
    if result:
      c.warningSwitches.add WarningSwitch(info: info, off: c.warningsOff)

proc pushWarnings*(c: var SemContext; pushed: Cursor) =
  ## A `{.push.}` whose pragmas start at `pushed`.
  c.warningStack.add c.warningsOff
  var n = pushed
  while n.hasMore:
    if n.substructureKind == KvU and isWarningSwitch(n.childCursor):
      discard switchWarning(c, n.childCursor)
    skip n

proc popWarnings*(c: var SemContext; info: NifLineInfo) =
  if c.warningStack.len > 0:
    c.warningsOff = c.warningStack.pop()
    c.warningSwitches.add WarningSwitch(info: info, off: c.warningsOff)

func isBefore(a, b: NifLineInfo): bool =
  a.line < b.line or (a.line == b.line and a.col < b.col)

proc isSwitchedOff(c: SemContext; kind: WarningKind; info: NifLineInfo): bool =
  ## The state the last switch before `info` left behind.
  result = false
  var last = NoLineInfo
  for s in c.warningSwitches:
    if s.info.file == info.file and isBefore(s.info, info) and
        (not last.isValid or not isBefore(s.info, last)):
      last = s.info
      result = kind in s.off

# ------------------ deprecated symbols --------------------------------

type
  Warning = object
    kind: WarningKind
    info: NifLineInfo
    msg: string

  DeprecationPass = object
    messages: Table[SymId, string] ## "" for a symbol that is not deprecated
    ownFiles: HashSet[string]      ## the module's file and what it includes
    found: seq[Warning]

proc pragmasOf(decl: Cursor): Cursor =
  ## The pragmas of a declaration, or the nil cursor if it can have none.
  let kind = decl.symKind
  if kind.isRoutine:
    result = asRoutine(decl).pragmas
  elif kind == TypeY:
    result = asTypeDecl(decl).pragmas
  elif kind.isLocal:
    result = asLocal(decl).pragmas
  else:
    result = default(Cursor)

proc isDeprecated(decl: Cursor): bool =
  ## False for what has a declaration's tag but is none: a pragma like
  ## `(cursor)`, and the bare `(func)` sem publishes for a symbol it only knows
  ## the kind of.
  result = false
  let name = decl.childCursor
  if name.hasMore and name.isSymbolDef:
    let pragmas = pragmasOf(decl)
    result = not cursorIsNil(pragmas) and hasPragma(pragmas, DeprecatedP)

proc deprecationOf(sym: SymId): string =
  result = ""
  let res = tryLoadSym(sym)
  if res.status == LacksNothing and isDeprecated(res.decl):
    let reason = extractPragma(pragmasOf(res.decl), DeprecatedP)
    if reason.hasMore and reason.isStringLit:
      result = pool.strings[reason.strId] & "; "
    result.add pool.symBasename(sym) & " is deprecated"

proc use(p: var DeprecationPass; c: SemContext; sym: SymId; info: NifLineInfo) =
  # Only module level symbols: a local's name is unique within its routine only,
  # so its declaration cannot be looked up here.
  if pool.symIsLocal(sym): return
  if not p.messages.hasKey(sym):
    p.messages[sym] = deprecationOf(sym)
  let msg = p.messages.getOrDefault(sym)
  # The body of a template or a generic of another module is not this module's
  # code: whoever maintains that module is told when it is compiled.
  if msg.len > 0 and info.isValid and
      shortenDir(realFile(pool.filenames[info.file])) in p.ownFiles and
      not isSwitchedOff(c, WarnDeprecated, info):
    p.found.add Warning(kind: WarnDeprecated, info: info, msg: msg)

proc collectUses(p: var DeprecationPass; c: SemContext; n: var Cursor) =
  if n.isSymbol:
    use p, c, n.symId, n.info
    inc n
  elif not n.isTagLit:
    skip n
  elif n.stmtKind in {ImportS, FromimportS, ImportexceptS, ExportS, ExportexceptS} or
      n.exprKind in {OchoiceX, CchoiceX} or isDeprecated(n):
    # Passing a symbol on is no use of it, an open symbol choice does not say
    # which symbol is used, and deprecated code may use deprecated symbols.
    skip n
  else:
    n.into:
      while n.hasMore: collectUses p, c, n

proc cmpWarnings(a, b: Warning): int =
  result = cmp(pool.filenames[a.info.file], pool.filenames[b.info.file])
  if result == 0: result = cmp(a.info.line, b.info.line)
  if result == 0: result = cmp(a.info.col, b.info.col)
  if result == 0: result = cmp(a.msg, b.msg)

# ------------------ reporting -----------------------------------------

proc reportWarnings*(c: var SemContext; dest: var TokenBuf): int =
  ## Reports the warnings of the checked module `dest`, and returns how many of
  ## them `--warningAsError` made errors. In a build, which passes an
  ## `--optionkey`, the warnings proper go into `c.warnings`, for the driver to
  ## print also when it reuses this module's output. The toolchain's own modules are
  ## checked in every user's build and report none, unless one is the main
  ## module. Nor does the nested build of a compile-time evaluation: its modules
  ## are the program's, whose own build reports them.
  result = 0
  if WarnDeprecated in c.g.config.warningsOff or c.g.config.evaluating.len > 0:
    return
  var n = beginRead(dest)
  let moduleFile = realFile(getFile(n.info))
  if IsMain in c.moduleFlags or not isToolchainFile(moduleFile):
    var p = DeprecationPass()
    p.ownFiles.incl shortenDir(moduleFile)
    for f in c.meta.includedFiles: p.ownFiles.incl shortenDir(f)
    collectUses p, c, n
    if c.foldedUses.len > 0:
      var folded = beginRead(c.foldedUses)
      while folded.hasMore: collectUses p, c, folded
      endRead folded
    sort p.found, cmpWarnings
    var r = Reporter(verbosity: 2, noColors: not useColors())
    var previous = ""
    for w in p.found:
      let pos = infoToStr(w.info)
      let msg = w.msg & " [" & $w.kind & "]"
      # a generic's instances repeat the uses of the generic
      if previous != pos & msg:
        previous = pos & msg
        if w.kind in c.g.config.warningsAsErrors:
          r.error pos, msg
        elif c.g.config.optionKey.len > 0:
          c.warnings.add (pos, msg)
        else:
          r.warn pos, msg
    result = r.errors
  endRead(n)
