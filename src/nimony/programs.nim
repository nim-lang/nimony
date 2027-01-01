#       Nimony
# (c) Copyright 2024 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

when defined(nimony):
  {.feature: "lenientnils".}
  {.feature: "assumeSync".}  # compiler-internal globals; single threaded

import std / [syncio, os, hashes, tables, sets]
when not defined(nimony):
  import std / [times, sequtils]
include ".." / lib / nifprelude
import ".." / lib / [nifindexes, symparser]
import ".." / gear2 / modnames
import reporters, builtintypes, decls, nimony_model, symtabs, identstyle
import ".." / models / [nifindex_tags]

include ".." / lib / compat2

import ".." / lib / nifreader
from ".." / lib / nifcoreparse import parse, peekRootInfo

type
  Iface* = OrderedTable[StrId, seq[SymId]] # eg. "foo" -> @["foo.1.mod", "foo.3.mod"]

  NifModule* = ref object
    reader: Reader
    index*: NifIndex
    public*: OrderedTable[string, NifIndexEntry]  ## Ordered: `loadInterface`
                                                 ## turns this into the
                                                 ## overload sets, so its
                                                 ## order is observable in
                                                 ## diagnostics and must not
                                                 ## depend on which compiler
                                                 ## built us (see
                                                 ## `readEmbeddedIndex`)
    private*: OrderedTable[string, NifIndexEntry]
    rootInfo: NifLineInfo   ## the toplevel `(stmts)` head's absolute info;
                            ## seeds index-jumped decl parses so their
                            ## relative line infos resolve (file would be
                            ## unknown mid-file otherwise)

  SemPhase* = enum
    SemcheckTopLevelSyms,
    SemcheckSignatureDeferred,     ## awaiting a name from a toplevel template
    SemcheckSignaturesInProgress,  ## currently processing signature (cycle detection)
    SemcheckSignatures,
    SemcheckBodiesInProgress,      ## currently processing body (cycle detection)
    SemcheckBodies

  ToplevelEntry* = object
    buffer*: TokenBuf  # semchecked result (for lookups)
    phase*: SemPhase

  ToplevelEntries* = object
    ## Stores toplevel entries with both ordered access and SymId-based lookup.
    ## Supports entries without SymIds (e.g., when statements, imports).
    entries: seq[ToplevelEntry]
    bySymId: Table[SymId, int]  # maps SymId to index in entries

  Program* = object
    mods: Table[string, NifModule]
    main*: SplittedModulePath
    stdDir*: string ## `NifConfig.stdcachePath`: the stdlib's modules are
                    ## there, not next to `main`
    mem*: ToplevelEntries

  ImportFilterKind* = enum
    ImportAll, FromImport, ImportExcept

  ImportFilter* = object
    kind*: ImportFilterKind
    list*: HashSet[StrId] # `from import` or `import except` symbol list

  ExportEntry* = object
    ## One `export m` of a loaded module.
    path*: string          ## path of the re-exported module
    offered*: ImportFilter ## which of its symbols are re-exported
    filter*: ImportFilter  ## `offered`, narrowed by the filter of the import
    module*: SymId         ## the module that exports it

var
  prog*: Program

# -------------- Iface helpers (style-aware) ----------------------------
#
# Thin wrappers over the global `pool.styleSiblings` index. When
# `ignoreStyle` is on, we walk every interned StrId that shares the style
# group and yield only those that are actually keys in this `iface` /
# `importTab`. When off, we just yield `name` itself.

iterator stylesOfIface*(iface: Iface; name: StrId; ignoreStyle: bool): StrId {.sideEffect.} =
  if not ignoreStyle:
    if iface.hasKey(name): yield name
  else:
    for k in styleSiblings(name):
      if iface.hasKey(k): yield k

iterator stylesOfImport*(importTab: OrderedTable[StrId, seq[SymId]];
                         name: StrId; ignoreStyle: bool): StrId {.sideEffect.} =
  if not ignoreStyle:
    if importTab.hasKey(name): yield name
  else:
    for k in styleSiblings(name):
      if importTab.hasKey(k): yield k

# -------------- ToplevelEntries methods --------------

func len*(t: ToplevelEntries): int {.inline.} = t.entries.len

func hasKey*(t: ToplevelEntries; s: SymId): bool {.inline.} =
  t.bySymId.hasKey(s)

func signatureDeferred*(t: ToplevelEntries; s: SymId): bool =
  let d = t.bySymId.getOrDefault(s, -1)
  d >= 0 and t.entries[d].phase == SemcheckSignatureDeferred

func inSignatureCheck*(t: ToplevelEntries; s: SymId): bool =
  let d = t.bySymId.getOrDefault(s, -1)
  if d >= 0:
    t.entries[d].phase in {SemcheckSignatures, SemcheckSignaturesInProgress}
  else:
    false

when defined(nimony):
  func `[]`*(t: ToplevelEntries; s: SymId): var ToplevelEntry {.inline.} =
    t.entries[t.bySymId.getOrDefault(s)]
else:
  proc `[]`*(t: ToplevelEntries; s: SymId): lent ToplevelEntry {.inline.} =
    t.entries[t.bySymId[s]]

  proc `[]`*(t: var ToplevelEntries; s: SymId): var ToplevelEntry {.inline.} =
    t.entries[t.bySymId[s]]

func `[]=`*(t: var ToplevelEntries; s: SymId; entry: sink ToplevelEntry) =
  ## Add or update an entry with a SymId key.
  if t.bySymId.hasKey(s):
    t.entries[t.bySymId.getOrDefault(s)] = entry
  else:
    let idx = t.entries.len
    t.entries.add entry
    t.bySymId[s] = idx

type
  EnsurePhaseResult* = enum
    PhaseOk,        ## Symbol is now at (or past) the required phase
    PhaseCycle,     ## Cyclic dependency detected (an in-progress marker)
    PhaseNotFound   ## Symbol not in prog.mem (external or not yet registered)

proc ensurePhase*(symId: SymId; targetPhase: SemPhase): EnsurePhaseResult =
  ## Report whether `symId` has been processed to at least `targetPhase`,
  ## distinguishing a genuine cycle (an in-progress marker) from a plain
  ## forward reference. Pure inspection; the on-demand driver
  ## `loadSymWithPhase` (templates.nim) is what acts on the result.
  if not prog.mem.hasKey(symId):
    return PhaseNotFound
  let currentPhase = prog.mem[symId].phase
  if currentPhase >= targetPhase:
    return PhaseOk
  if currentPhase in {SemcheckSignaturesInProgress, SemcheckBodiesInProgress}:
    return PhaseCycle
  # Below target but not in progress: a forward reference the driver may resolve.
  result = PhaseOk

func add*(t: var ToplevelEntries; entry: sink ToplevelEntry) =
  ## Add an entry without a SymId (e.g., when statement, import).
  t.entries.add entry

proc del*(t: var ToplevelEntries; s: SymId) =
  ## Remove an entry by SymId. The entry is cleared but not removed from the seq.
  if t.bySymId.hasKey(s):
    let idx = t.bySymId.getOrDefault(s)
    t.entries[idx].buffer = initTokenBuf()  # clear the buffer
    t.bySymId.del(s)

iterator items*(t: ToplevelEntries): lent ToplevelEntry =
  for e in t.entries:
    yield e

iterator mitems*(t: var ToplevelEntries): var ToplevelEntry =
  for e in t.entries.mitems:
    yield e

iterator pairs*(t: ToplevelEntries): (int, lent ToplevelEntry) =
  for i, e in t.entries.pairs:
    yield (i, e)

iterator symIds*(t: ToplevelEntries): SymId =
  for s in t.bySymId.keys:
    yield s

# -------------- end ToplevelEntries methods --------------

proc newNifModule(infile: string): NifModule =
  result = NifModule(reader: nifreader.open(infile),
                     public: initOrderedTable[string, NifIndexEntry](),
                     private: initOrderedTable[string, NifIndexEntry]())
  discard nifreader.processDirectives(result.reader)
  result.rootInfo = peekRootInfo(result.reader, pool)
func addEmbeddedIndex(public, private: var OrderedTable[string, NifIndexEntry];
                      embedded: OrderedTable[string, NifIndexEntry]) =
  for k, v in embedded:
    if v.vis == Exported:
      public[k] = v
    else:
      private[k] = v

proc loadModuleContent*(infile: string; owningBuf: var TokenBuf; paths: openArray[string]): Cursor =
  ## Load a module's content into owningBuf and return a cursor to it.
  ## Also registers the module in prog.mods.
  let m = newNifModule(infile)
  owningBuf = createTokenBuf()
  parse(m.reader, owningBuf, denseLineInfo = true)
  result = beginRead(owningBuf)
  let suffix = moduleSuffix(infile, paths)
  prog.mods[suffix] = m

proc loadModule*(infile: string; owningBuf: var TokenBuf; suffix: string): Cursor =
  ## Load a module's content and register it under the given suffix.
  let m = newNifModule(infile)
  owningBuf = createTokenBuf()
  parse(m.reader, owningBuf, denseLineInfo = true)
  result = beginRead(owningBuf)
  prog.mods[suffix] = m

proc suffixToNif*(suffix: string): string =
  ## Imported semchecked file. Doc-mode (`.sc.nif`) imports `.sc.nif` files
  ## so the doc and code-gen cache populations don't mix; every other caller
  ## (hexer, normal `nimony c`) reads `.s.nif`.
  ##
  ## A stdlib module is in `prog.stdDir`, every other one next to `main`. The
  ## stdlib cache is looked at first: only stdlib modules are ever built there
  ## (`deps.FilePair.std`), while the main's directory may still hold a copy
  ## of one from before the stdlib had a cache of its own.
  let ext = if prog.main.ext == ".sc.nif": ".sc.nif" else: ".s.nif"
  if prog.stdDir.len > 0:
    result = prog.stdDir / suffix & ext
    if fileExists(result): return
  result = prog.main.dir / suffix & ext

proc customToNif*(suffix: string): string {.inline.} =
  prog.main.dir / suffix & ".nif"

proc semIndexExt(): string {.inline.} =
  ## `.sc.idx.nif` in doc mode, `.s.idx.nif` otherwise.
  if prog.main.ext == ".sc.nif": ".sc.idx.nif"
  else: ".s.idx.nif"

proc needsRecompile*(dep, output: string): bool =
  if not fileExists(output):
    return true
  # If either file's mtime cannot be read, treat as needing recompile rather
  # than propagating a raise into every caller.
  try:
    result = getLastModificationTime(output) < getLastModificationTime(dep)
  except:
    result = true

proc load*(suffix: string): NifModule =
  if not prog.mods.hasKey(suffix):
    let infile = suffixToNif suffix
    result = newNifModule(infile)
    result.index = default(NifIndex)
    let embedded =
      readEmbeddedIndex(result.reader)
    if embedded.len > 0:
      addEmbeddedIndex(result.public, result.private, embedded)
    let indexName = infile.changeModuleExt(semIndexExt())
    result.index = readIndex(indexName)
    prog.mods[suffix] = result
  else:
    result = prog.mods.getOrDefault(suffix)

func mergeFilter*(f: var ImportFilter; g: ImportFilter) =
  # applies filter f to filter g, commutative since it computes the intersection
  case g.kind
  of ImportAll: discard
  of ImportExcept:
    case f.kind
    of ImportAll: f = g
    of ImportExcept:
      f.list.incl(g.list)
    of FromImport:
      f.list.excl(g.list)
  of FromImport:
    case f.kind
    of ImportAll: f = g
    of ImportExcept:
      let exc = f.list
      f = g
      f.list.excl(exc)
    of FromImport:
      f.list = intersection(f.list, g.list)

func unionFilter*(f: var ImportFilter; g: ImportFilter) =
  # combines two filters for the same module that were reached through
  # different export paths: a name passes if either `f` or `g` lets it pass.
  case g.kind
  of ImportAll:
    f = g
  of ImportExcept:
    case f.kind
    of ImportAll: discard
    of ImportExcept:
      # hidden only if both paths hide it
      f.list = intersection(f.list, g.list)
    of FromImport:
      # hidden if `g` hides it and `f` does not list it
      let listed = f.list
      f = g
      f.list.excl(listed)
  of FromImport:
    case f.kind
    of ImportAll: discard
    of ImportExcept:
      f.list.excl(g.list)
    of FromImport:
      f.list.incl(g.list)

func filterAllows*(f: ImportFilter; name: StrId): bool =
  case f.kind
  of ImportAll: result = true
  of ImportExcept: result = name notin f.list
  of FromImport: result = name in f.list

proc loadInterface*(suffix: string; iface: var Iface;
                    module: SymId; importTab: var OrderedTable[StrId, seq[SymId]];
                    converters: var Table[SymId, seq[SymId]];
                    exports: var seq[ExportEntry];
                    filter: ImportFilter) =
  let m = load(suffix)
  let alreadyLoaded = iface.len != 0
  var marker = filter.list
  let negateMarker = filter.kind == FromImport
  for k, _ in uncheckedBorrow(m.public):
    var base = k
    extractBasename(base)
    let strId = pool.strings.getOrIncl(base)
    let symId = pool.symId(k)
    if not alreadyLoaded:
      iface.mgetOrPut(strId, @[]).add symId
    let symMarked =
      if negateMarker: marker.missingOrExcl(strId)
      else: marker.containsOrIncl(strId)
    if not symMarked:
      # mark that this module contains the identifier `strId`:
      importTab.mgetOrPut(strId, @[]).addUnique(module)
  for i in 0 ..< m.index.converters.len:
    let (k, v) = m.index.converters[i]
    var name = v
    extractBasename(name)
    let nameId = pool.strings.getOrIncl(name)
    # check that the converter is imported, slow but better to be slow here:
    if nameId in importTab and module in importTab.getOrDefault(nameId):
      let key = if k == ".": SymId(0) else: pool.symId(k)
      let val = pool.symId(v)
      converters.mgetOrPut(key, @[]).addUnique(val)
  for i in 0 ..< m.index.exports.len:
    let ex = m.index.exports[i]
    let (path, kind, names) = ex
    let filterKind =
      case kind
      of ExportIdx: ImportAll
      of FromexportIdx: FromImport
      of ExportexceptIdx: ImportExcept
      else: ImportAll
    var exportFilter = ImportFilter(kind: filterKind)
    for s in names:
      exportFilter.list.incl(s)
    let offered = exportFilter
    mergeFilter(exportFilter, filter)
    exports.add ExportEntry(path: path, offered: offered, filter: ensureMove exportFilter, module: module)

type
  LoadStatus* = enum
    LacksModuleName, LacksOffset, LacksPosition, LacksNothing
  LoadResult* = object
    status*: LoadStatus
    decl*: Cursor

proc tryLoadSym*(s: SymId): LoadResult =
  if prog.mem.hasKey(s):
    result = LoadResult(status: LacksNothing, decl: cursorAt(prog.mem[s].buffer, 0))
  else:
    let nifName = pool.symString(s)
    let modname = pool.symModule(s)
    if modname == "":
      result = LoadResult(status: LacksModuleName)
    else:
      var m = load(modname)
      var indexEntry = m.public.getOrDefault(nifName)
      if indexEntry.offset == 0:
        indexEntry = m.private.getOrDefault(nifName)
      if indexEntry.offset == 0:
        result = LoadResult(status: LacksOffset)
      else:
        var buf = createTokenBuf(30)
        m.reader.jumpTo indexEntry.offset
        let seed = if indexEntry.parentInfo.file.isValid: indexEntry.parentInfo
                   else: m.rootInfo
        parse(m.reader, buf, parentSeed = seed, denseLineInfo = true)
        let decl = cursorAt(buf, 0)
        prog.mem[s] = ToplevelEntry(buffer: ensureMove(buf), phase: SemcheckBodies)
        result = LoadResult(status: LacksNothing, decl: decl)

type
  AttachedOp* = enum # this one can be used as an array index
    attachedDestroy,
    attachedWasMoved,
    attachedDup,
    attachedCopy,
    attachedSink,
    attachedTrace

  HooksPerType* = object
    a*: array[AttachedOp, SymId]

proc isAnumEfld*(sym: SymId): bool =
  result = false
  let res = tryLoadSym(sym)
  if res.status == LacksNothing and res.decl.substructureKind == EfldU:
    var n = res.decl
    skipToLocalType n
    if n.isSymbol:
      let typeRes = tryLoadSym(n.symId)
      if typeRes.status == LacksNothing:
        let typeDecl = asTypeDecl(typeRes.decl)
        result = typeDecl.body.typeKind == AnumT

func hookName*(op: AttachedOp): string =
  case op
  of attachedDestroy: "destroy"
  of attachedWasMoved: "wasmoved"
  of attachedDup: "dup"
  of attachedCopy: "copy"
  of attachedSink: "sinkh"
  of attachedTrace: "trace"

func hookToTag*(op: AttachedOp): TagId =
  case op
  of attachedDestroy: TagId(DestroyH)
  of attachedWasMoved: TagId(WasmovedH)
  of attachedDup: TagId(DupH)
  of attachedCopy: TagId(CopyH)
  of attachedSink: TagId(SinkhH)
  of attachedTrace: TagId(TraceH)

proc tryLoadHook*(op: AttachedOp; typ: SymId): SymId =
  result = SymId(0)
  let d = tryLoadSym(typ)
  if d.status == LacksNothing:
    let hooktag = hookToTag(op)
    let typedef = asTypeDecl(d.decl)
    var n = typedef.pragmas
    n.linearScan:
      if n.cursorTagId == hooktag:
        var c = n
        inc c
        if c.isSymbol:
          result = c.symId
          break

proc tryLoadAllHooks*(typ: SymId): HooksPerType =
  template setRes(hookCursor: Cursor; op: AttachedOp) =
    var c = hookCursor
    inc c
    if c.isSymbol:
      result.a[op] = c.symId

  result = HooksPerType(a: default(array[AttachedOp, SymId]))
  let d = tryLoadSym(typ)
  if d.status == LacksNothing:
    let typedef = asTypeDecl(d.decl)
    var n = typedef.pragmas
    n.linearScan:
      case hookKind(n.cursorTagId)
      of NoHook: discard
      of WasmovedH: setRes(n, attachedWasMoved)
      of DestroyH: setRes(n, attachedDestroy)
      of DupH: setRes(n, attachedDup)
      of CopyH: setRes(n, attachedCopy)
      of SinkhH: setRes(n, attachedSink)
      of TraceH: setRes(n, attachedTrace)

proc loadSyms*(suffix: string; identifier: StrId): seq[SymId] =
  # gives top level exported syms of a module
  result = @[]
  var m = load(suffix)
  for k, _ in uncheckedBorrow(m.public):
    var base = k
    extractBasename(base)
    let strId = pool.strings.getOrIncl(base)
    if strId == identifier:
      let symId = pool.symId(k)
      result.add symId

proc knowsSym*(s: SymId): bool {.inline.} = prog.mem.hasKey(s)

proc getEntry*(s: SymId): ptr ToplevelEntry {.inline.} =
  ## Returns a pointer to the entry for mutation. Use with care.
  if prog.mem.hasKey(s):
    result = addr prog.mem[s]
  else:
    result = nil

proc publish*(s: SymId; buf: sink TokenBuf; phase = SemcheckBodies) =
  if prog.mem.hasKey(s):
    prog.mem[s].buffer = buf
    prog.mem[s].phase = phase
  else:
    prog.mem[s] = ToplevelEntry(buffer: buf, phase: phase)

proc publish*(s: SymId; dest: TokenBuf; start: int; phase = SemcheckBodies) =
  var buf = createTokenBuf(dest.len - start + 1)
  for i in start..<dest.len:
    # the span is an already-balanced subtree; raw copy keeps its seals
    buf.add dest[i]
  publish s, buf, phase

proc publishSignature*(dest: TokenBuf; s: SymId; start: int) =
  when defined(debugPublish):
    if pool.symString(s).startsWith("\x2E."):
      echo "PUBSIG ", pool.symString(s), " src=", toString(readonlyCursorAt(dest, start), false)
  var buf = createTokenBuf(dest.len - start + 3)
  # the span is the routine's open tag followed by complete signature
  # subtrees; open the tag properly so the final close seals it, and copy
  # the sealed children (incl. the head's own line-info suffix) raw
  buf.openTag readonlyCursorAt(dest, start).cursorTagId
  for i in start+1 ..< dest.len:
    buf.add dest[i]
  buf.addDotToken() # body is empty for a signature
  buf.addParRi()
  when defined(debugPublish):
    if pool.symString(s).startsWith("\x2E."):
      echo "PUBSIG OUT ", toString(readonlyCursorAt(buf, 0), false)
  publish s, buf, SemcheckSignatures

proc publishStringType*() =
  # This logic is not strictly necessary for "system.nim" itself, but
  # for modules that emulate system via --isSystem.
  let symId = pool.symId(StringName)
  let exportMarker = pool.strings.getOrIncl("x")
  var str = createTokenBuf(10)
  when sso:
    let bytesId = pool.symId(StringBytesField)
    let moreId  = pool.symId(StringMoreField)
    let longStrSymId = pool.symId(LongStringName)
    str.copyIntoUnchecked "type", NoLineInfo:
      str.addSymDef(symId, NoLineInfo)
      str.addIdent(exportMarker, NoLineInfo)
      str.addDotToken() # pragmas
      str.addDotToken() # generic parameters
      str.copyIntoUnchecked "object", NoLineInfo:
        str.addDotToken() # inherits from nothing
        str.copyIntoUnchecked "fld", NoLineInfo:
          str.addSymDef(bytesId, NoLineInfo)
          str.addDotToken() # export marker
          str.addDotToken() # pragmas
          # type is `uint`
          str.copyIntoUnchecked "u", NoLineInfo:
            str.addIntLit(-1, NoLineInfo)
          str.addDotToken() # default value

        str.copyIntoUnchecked "fld", NoLineInfo:
          str.addSymDef(moreId, NoLineInfo)
          str.addDotToken() # export marker
          str.addDotToken() # pragmas
          # type is `ptr LongString`
          str.copyIntoUnchecked "ptr", NoLineInfo:
            str.addSymUse(longStrSymId, NoLineInfo)
          str.addDotToken() # default value
  else:
    let aId = pool.symId(StringAField)
    let iId = pool.symId(StringIField)
    str.copyIntoUnchecked "type", NoLineInfo:
      str.addSymDef(symId, NoLineInfo)
      str.addIdent(exportMarker, NoLineInfo)
      str.addDotToken() # pragmas
      str.addDotToken() # generic parameters
      str.copyIntoUnchecked "object", NoLineInfo:
        str.addDotToken() # inherits from nothing
        str.copyIntoUnchecked "fld", NoLineInfo:
          str.addSymDef(aId, NoLineInfo)
          str.addDotToken() # export marker
          str.addDotToken() # pragmas
          # type is `ptr UncheckedArray[char]`
          str.copyIntoUnchecked "ptr", NoLineInfo:
            str.copyIntoUnchecked "uarray", NoLineInfo:
              str.copyIntoUnchecked "c", NoLineInfo:
                str.addIntLit(8, NoLineInfo)
          str.addDotToken() # default value

        str.copyIntoUnchecked "fld", NoLineInfo:
          str.addSymDef(iId, NoLineInfo)
          str.addDotToken() # export marker
          str.addDotToken() # pragmas
          str.copyIntoUnchecked "i", NoLineInfo:
            str.addIntLit(-1, NoLineInfo)
          str.addDotToken() # default value
  publish symId, str, SemcheckBodies

proc setupProgram*(infile, outfile: string; owningBuf: var TokenBuf; hasIndex=false): Cursor =
  prog.main = splitModulePath(infile)
  let outp = splitModulePath(outfile)
  if prog.main.dir.len == 0:
    try:
      prog.main.dir = getCurrentDir()
    except:
      prog.main.dir = "."
  prog.main.ext = outp.ext

  var m = newNifModule(infile)

  if hasIndex:
    m.index = default(NifIndex)
    let embedded =
      readEmbeddedIndex(m.reader)
    if embedded.len > 0:
      addEmbeddedIndex(m.public, m.private, embedded)
    let indexName = infile.changeModuleExt".s.idx.nif"
    m.index = readIndex(indexName)

  #echo "INPUT IS ", toString(m.buf)
  owningBuf = createTokenBuf()
  parse(m.reader, owningBuf, denseLineInfo = true)
  result = beginRead(owningBuf)
  prog.mods[prog.main.name] = m
  #publishStringType()

proc setupProgramForTesting*(dir, file, ext: string) =
  prog.main.dir = dir
  prog.main.name = file
  prog.main.ext = ext
  publishStringType()

proc takeParRi*(dest: var TokenBuf; n: var Cursor) {.nifBalanced.} =
  if not n.hasMore:
    dest.addParRi(n.endInfo)
    consumeParRi n
  else:
    bug "expected ')', but got: ", n

proc skipParRi*(n: var Cursor) {.nifBalanced.} =
  if not n.hasMore:
    consumeParRi n
  else:
    bug "expected ')', but got: ", n

template isLocalDecl*(s: SymId): bool =
  pool.symIsLocal(s)

proc isConcat(s: SymId): bool =
  let res = tryLoadSym(s)
  if res.status != LacksNothing or not isRoutine(res.decl.symKind):
    return false
  let routine = asRoutine(res.decl)
  result = hasPragmaOfValue(routine.pragmas, SemanticsP, "string.&")

proc isStringConcatCall*(n: Cursor): bool =
  ## Is `n` a call of the string `&` (`.semantics: "string.&"`)? `derefs`
  ## folds a chain of them into one allocation.
  result = false
  if n.exprKind in CallKinds:
    var c = n
    inc c                       # past call tag
    if c.kind == Symbol:
      let name = pool.symString(c.symId)
      if name.len > 2 and name[0] == '&' and name[1] == '.':
        result = isConcat(c.symId)
