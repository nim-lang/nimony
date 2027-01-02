#       Nif library
# (c) Copyright 2024 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

## Create an index file for a NIF file.

import std / [tables, assertions, hashes, syncio, strutils]
import bitabs, nifreader, nifpools, nifchecksums, symparser, vfs, stringviews
from lineinfos import PackedLineInfo  # only for NifIndexEntry.info (frozen Nim side)

when defined(nimony):
  import std / sha1
else:
  # See `nifchecksums.nim`: `std/sha1` is the portable choice that ships in
  # `lib/std` on every Nim 2.x (the `$nim/dist/checksums/...` path only exists in
  # a git/devel layout). Same SHA-1 fork → identical digests.
  {.push warning[Deprecated]: off.}
  import std / sha1
  {.pop.}
import ".." / models / [tags, nifindex_tags]

include compat2

from nifcoreparse import parse

func entryKind(tag: TagId): NifIndexKind =
  if rawTagIsNifIndexKind(cast[TagEnum](tag)):
    result = cast[NifIndexKind](tag)
  else:
    result = NoIndexTag

func isImportant(s: string): bool =
  var c = 0
  for ch in s:
    if ch == '.': inc c
  result = c >= 2

proc processDeclForChecksum(dest: var Sha1State; n: var Cursor) =
  ## Hashes the single tree/token at `n` — the declarations in it, to be
  ## exact — advancing past it. Private declarations count too: an importer
  ## instantiates an exported generic, or expands an exported template, whose
  ## body can name any of them.
  let inlineT = TagId(InlineIdx)
  if n.isTagLit:
    var foundInline = false
    let k = entryKind(n.cursorTagId)
    case k
    of LetIdx, VarIdx, CursorIdx, ConstIdx, TypeIdx, GletIdx, TletIdx, GvarIdx, TvarIdx:
      n.into: # tag
        updateLoop(dest, n, inlineT, foundInline) # SymbolDef
        updateLoop(dest, n, inlineT, foundInline) # Export marker
        updateLoop(dest, n, inlineT, foundInline) # pragmas
        updateLoop(dest, n, inlineT, foundInline) # type
        updateLoop(dest, n, inlineT, foundInline) # value
        while n.hasMore: skip n
    of TemplateIdx, MacroIdx, IteratorIdx:
      # these always have inline semantics
      n.into: # tag
        updateLoop(dest, n, inlineT, foundInline) # SymbolDef
        updateLoop(dest, n, inlineT, foundInline) # Export marker
        updateLoop(dest, n, inlineT, foundInline) # pattern
        updateLoop(dest, n, inlineT, foundInline) # typevars
        updateLoop(dest, n, inlineT, foundInline) # params
        updateLoop(dest, n, inlineT, foundInline) # retType
        updateLoop(dest, n, inlineT, foundInline) # pragmas
        updateLoop(dest, n, inlineT, foundInline) # effects
        updateLoop(dest, n, inlineT, foundInline) # body
        while n.hasMore: skip n
    of ProcIdx, FuncIdx, MethodIdx, ConverterIdx:
      n.into: # tag
        var dummy = false
        updateLoop(dest, n, inlineT, dummy) # SymbolDef
        updateLoop(dest, n, inlineT, dummy) # Export marker
        updateLoop(dest, n, inlineT, dummy) # pattern
        # an importer instantiates a generic routine from its body; an
        # instance holds `(at …)` here and was compiled in this module:
        let isGeneric = n.isTagLit and n.cursorTagId == TagId(TypevarsTagId)
        updateLoop(dest, n, inlineT, dummy) # typevars
        updateLoop(dest, n, inlineT, dummy) # params
        updateLoop(dest, n, inlineT, dummy) # retType
        updateLoop(dest, n, inlineT, foundInline) # pragmas
        updateLoop(dest, n, inlineT, dummy) # effects
        if foundInline or isGeneric:
          updateLoop(dest, n, inlineT, dummy) # body
        else:
          skip n
        while n.hasMore: skip n
    of NoIndexTag, InlineIdx, KvIdx, VvIdx, BuildIdx, BundleIdx, IndexIdx, DependencyIdx, LinkIdx, OptionkeyIdx, WarningIdx,
       ExportIdx, FromexportIdx, ExportexceptIdx:
      n.loopInto:
        processDeclForChecksum(dest, n)
  else:
    inc n

proc processForChecksum(dest: var Sha1State; content: var TokenBuf) =
  var n = beginRead(content)
  processDeclForChecksum(dest, n)

type
  HookIndexEntry* = object
    typ*, hook*: SymId
    isGeneric*: bool

  InitProcInfo* = enum
    InitUnknown   ## no entry: an index from before the entry existed, or one
                  ## `indexgen` wrote. The module has an init proc that calls
                  ## every module it imports, the old shape.
    InitOwnProc   ## `(initcalls S*)`: the module has an init proc, and it
                  ## calls the init procs of the modules `S*` in this order.
    InitForwards  ## `(initforwards S*)`: the module has nothing to run at
                  ## startup and no init proc. Whoever would call it calls
                  ## the init procs of `S*` instead, in this order.

  IndexSections* = object
    converters*: seq[(SymId, SymId)] # string is for compat with `methods`
    exportBuf*: TokenBuf
    importedChecksums*: seq[string] ## the checksums of the modules this
      ## one imports: an importer reads their declarations through this
      ## module's re-exports, generics and inline bodies, so they are part
      ## of its interface
    initInfo*: InitProcInfo
    initCalls*: seq[string] ## module suffixes, see `InitProcInfo`

proc getSymbolSection(tag: TagId; values: seq[(SymId, SymId)]): TokenBuf =
  result = createTokenBuf(30)
  result.addParLe tag

  for value in values:
    let (key, sym) = value
    result.addParLe(TagId(KvIdx), NoLineInfo)
    if key == SymId(0):
      result.addDotToken(NoLineInfo)
    else:
      result.addSymUse(key, NoLineInfo)
    result.addSymUse(sym, NoLineInfo)
    result.addParRi()

  result.addParRi()

proc createIndex*(infile: string; root: NifLineInfo; buildChecksum: bool; sections: IndexSections) {.canRaise.} =
  # Mirror the doc-mode cache split: `foo.sc.nif` → `foo.sc.idx.nif`, the regular
  # `foo.s.nif` → `foo.s.idx.nif`. Keeps both populations valid in parallel.
  let isDocMode = infile.endsWith(".sc.nif")
  let idxExt = if isDocMode: ".sc.idx.nif" else: ".s.idx.nif"
  let indexName = changeModuleExt(infile, idxExt)
  var content = "(.nif27)\n(index\n"

  if sections.converters.len != 0:
    let converterSectionBuf = getSymbolSection(TagId(ConverterIdx), sections.converters)

    content.add toString(converterSectionBuf)
    content.add "\n"

  if sections.exportBuf.len != 0:
    content.add toString(sections.exportBuf)
    content.add "\n"

  if sections.initInfo != InitUnknown:
    var initBuf = createTokenBuf(sections.initCalls.len + 2)
    initBuf.addParLe(globalTags.registerTag(
      if sections.initInfo == InitOwnProc: "initcalls" else: "initforwards"), NoLineInfo)
    for suffix in sections.initCalls:
      initBuf.addIdent(pool.strings.getOrIncl(suffix), NoLineInfo)
    initBuf.addParRi()
    content.add toString(initBuf)
    content.add "\n"

  if buildChecksum:
    var r = nifreader.open(infile)
    var buf = createTokenBuf()
    nifcoreparse.parse(r, buf)
    # Close eagerly: the reader mmaps `infile`, and a leaked mapping keeps the
    # file locked on Windows — a later rewrite of the same file (e.g. repeated
    # `runEval` const folds writing the same tco<hash>.p.nif) then fails.
    nifreader.close(r)
    var checksum = newSha1State()
    processForChecksum(checksum, buf)
    for cs in sections.importedChecksums:
      checksum.update cs
    let final = SecureHash checksum.finalize()
    content.add "(checksum \"" & $final & "\")"
  content.add "\n)\n"
  # The module's interface file (doc/internals/ic.md): importers' nimsem and
  # hexer depend on this file, not on `.s.nif`. When a module's interface and
  # inline-proc bodies are unchanged, its checksum is identical, so we keep
  # the old mtime to avoid cascading rebuilds through importers. nifmake's
  # `needsRebuild` uses the freshest of a node's outputs (max), so the
  # always-written `.s.nif` still proves "we ran since the inputs changed"
  # for nimsem's own staleness check.
  let existingContent = try: vfsRead(indexName) except: ""
  if existingContent != content:
    vfsWrite(indexName, content)

proc createIndex*(infile: string; buildChecksum: bool; root: NifLineInfo) {.canRaise.} =
  createIndex(infile, root, buildChecksum, IndexSections())

type
  IndexVisibility* = enum
    Hidden, Exported
  NifIndexEntry* = object
    offset*: int
    info*: PackedLineInfo    ## kept for the frozen Nim-compiler side
                             ## (ast2nif's position index); unused here
    parentInfo*: NifLineInfo ## absolute info of the decl's write-time parent
                             ## node; seeds `parse` on an index-jumped load so
                             ## file-less relative infos resolve correctly
    vis*: IndexVisibility

  NifIndex* = object
    converters*: seq[(string, string)] # map of dest types to converter symbols
    exports*: seq[(string, NifIndexKind, seq[StrId])] # module, export kind, filtered names
    checksum*: string ## the interface checksum, "" when the index has none
    initInfo*: InitProcInfo
    initCalls*: seq[string] ## module suffixes, see `InitProcInfo`

proc symOrIdentOrDot(n: var Cursor): string =
  if n.isSymbol: result = pool.symString(n.symId)
  elif n.isIdent: result = pool.strings[n.strId]
  elif n.isDotToken: result = "."
  else: result = ""
  skip n

proc readSymbolSectionC(n: var Cursor; tab: var seq[(string, string)]) =
  ## Cursor walk of a `(converter (kv key value) …)` section.
  n.into:
    while n.hasMore:
      if n.isTagLit and n.cursorTagId == TagId(KvIdx):
        n.into:
          let key = symOrIdentOrDot(n)
          let value = symOrIdentOrDot(n)
          tab.add((key, value))
      else:
        skip n

proc readIndex*(indexName: string): NifIndex =
  var r = nifreader.open(indexName)
  var buf = createTokenBuf()
  nifcoreparse.parse(r, buf)   # reads directives + the `(index …)` tree
  r.close()
  result = default(NifIndex)
  var n = beginRead(buf)
  if not (n.isTagLit and n.cursorTagId == TagId(IndexIdx)):
    assert false, "expected 'index' tag"
    return
  n.into:
    while n.hasMore:
      if n.isTagLit:
        let t = n.cursorTagId
        if t == TagId(ConverterIdx):
          readSymbolSectionC(n, result.converters)
        elif t == TagId(ExportIdx) or t == TagId(FromexportIdx) or
             t == TagId(ExportexceptIdx):
          let kind = cast[NifIndexKind](n.cursorTagId)
          n.into:
            assert n.isStringLit
            let path = pool.strings[n.strId]
            skip n
            var names: seq[StrId] = @[]
            while n.hasMore:
              if n.isIdent: names.add n.strId
              skip n
            result.exports.add (path, kind, names)
        elif globalTags.tags[t] in ["initcalls", "initforwards"]:
          result.initInfo =
            if globalTags.tags[t] == "initcalls": InitOwnProc else: InitForwards
          n.into:
            while n.hasMore:
              if n.isIdent: result.initCalls.add pool.strings[n.strId]
              skip n
        elif globalTags.tags[t] == "checksum":
          n.into:
            if n.isStringLit: result.checksum = pool.strings[n.strId]
            while n.hasMore: skip n
        else:
          skip n
      else:
        skip n

proc readEmbeddedIndex*(r: var Reader): OrderedTable[string, NifIndexEntry] =
  ## Reader-based twin of the classic streaming version (mirrors
  ## `foreignmodules.readEmbeddedIndex`, but keeps visibility). Ordered because
  ## the overload sets built from it are iterated in table order, and a plain
  ## `Table` does not agree with itself across builds of the compiler: nimony's
  ## `Table` keeps its payload in a `seq` and iterates it in insertion order,
  ## Nim's walks the bucket array. So a host-Nim built compiler and a
  ## self-hosted one would list overloads differently. Each entry's
  ## line-info suffix records the indexed decl's parent absolute info (written
  ## relative to the `.index` head's root anchor when the file matches, see
  ## `emitValueIndexed`); resolve it here so an index-jumped `parse` can seed
  ## its parent stack with it — a decl whose file switch sits on an ancestor
  ## node (e.g. code from an `include` file) would otherwise resolve file-less
  ## relative infos to the module's own file.
  result = initOrderedTable[string, NifIndexEntry]()
  let indexPos = indexStartsAt(r)
  if indexPos <= 0: return
  let contentPos = offset(r)
  r.jumpTo(indexPos)
  var previousOffset = 0
  var t = default(ExpandedToken)
  next(r, t)                                   # `(.index`
  if t.tk == ParLe and t.data == ".index":
    var root = NoNifLineInfo
    if t.filename.len != 0:
      root = NifLineInfo(file: pool.filenames.getOrIncl(decodeFilename(t)),
                         line: t.pos.line, col: t.pos.col)
    next(r, t)
    while t.tk != EofToken and t.tk != ParRi:
      if t.tk == ParLe:
        let vis = if t.data == "x": Exported else: Hidden
        var parentInfo = NoNifLineInfo
        if t.filename.len != 0:
          parentInfo = NifLineInfo(file: pool.filenames.getOrIncl(decodeFilename(t)),
                                   line: t.pos.line, col: t.pos.col)
        elif root.file.isValid:
          parentInfo = NifLineInfo(file: root.file,
                                   line: root.line + t.pos.line,
                                   col: root.col + t.pos.col)
        next(r, t)                             # the symbol
        var key = ""
        if t.tk == Symbol: key = decodeStr(r, t)
        next(r, t)                             # the (delta) offset
        if t.tk == IntLit:
          let off = int(decodeInt t) + previousOffset
          if key.len > 0:
            result[key] = NifIndexEntry(offset: off, parentInfo: parentInfo, vis: vis)
          previousOffset = off
        next(r, t)                             # closing `)`
        if t.tk == ParRi: next(r, t)
      else:
        next(r, t)
  r.jumpTo(contentPos)

when isMainModule:
  import std / [os]
  try:
    createIndex paramStr(1), false, NoLineInfo
  except:
    quit "createIndex failed"
