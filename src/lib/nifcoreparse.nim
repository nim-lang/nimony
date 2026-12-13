#       Nif library
# (c) Copyright 2024 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

## NIF text parser producing a `nifcore.TokenBuf`.
##
## Reuses the existing `nifreader`, whose `ExpandedToken` is independent of
## the in-memory representation: its `ParLe`/`ParRi` events drive nifcore's
## `openTag`/`closeTag`, and atoms drive the builder. The reader's relative
## line positions are resolved to absolute file/line/col (against a parent
## stack, exactly like `nifstreams.rawNext`) and emitted as a sparse
## `LineInfoLit` suffix only where the position changes. Callers that need
## random-access effective locations can request dense line info while parsing.
##
## Note: NIF `#comment#` decorations are not carried into the token buffer —
## the codegen path has no use for them.

import std / [assertions, math]
import nifcore
import nifreader as rd
import nifbuilder
import stringviews
import lineinfos  # for `==`(FileId) used by NifLineInfo's structural `==`

export nifcore
import comesfrom
# Travels with the reader for the same reason it travels with the pool API:
# any consumer of a line-info filename may need `realFile` to strip the
# template-expansion provenance the front end forged into it.
export comesfrom

type
  Parent = tuple[file: FileId; line, col: int32]

proc resolveInfo(b: var TokenBuf; tok: rd.ExpandedToken;
                 parents: seq[Parent]): NifLineInfo {.inline.} =
  ## Absolute file/line/col for `tok`, plus any `#…#` comment. Absolute when
  ## the token carries a filename; otherwise relative to the enclosing tag
  ## (parents[^1]). A comment is only carried when the file resolves (line info
  ## is the comment's vehicle); in the IC use it always rides a positioned sym.
  var comment = StrId(0)
  if tok.comment.len != 0:
    comment = b.pool.strings.getOrIncl(rd.decodeComment(tok))
  if tok.filename.len != 0:
    let f = b.pool.filenames.getOrIncl(rd.decodeFilename(tok))
    result = NifLineInfo(file: f, line: tok.pos.line, col: tok.pos.col,
                         comment: comment)
  else:
    let p = parents[^1]
    result = NifLineInfo(file: p.file,
                         line: p.line + tok.pos.line,
                         col:  p.col + tok.pos.col,
                         comment: comment)

proc peekRootInfo*(r: var rd.Reader; pool: Pool): NifLineInfo =
  ## Absolute line info of the next token — typically a module's toplevel
  ## `(stmts)` head, which carries the file explicitly — without consuming it.
  ## Index-jumped decl reads pass this as `parse`'s `parentSeed` so their
  ## file-less child position deltas resolve against the module root (a decl's
  ## parent in the original tree is the toplevel `(stmts)` node).
  let start = rd.offset(r)
  var tok = default(rd.ExpandedToken)
  rd.next(r, tok)
  if tok.filename.len != 0:
    result = NifLineInfo(file: pool.filenames.getOrIncl(rd.decodeFilename(tok)),
                         line: tok.pos.line, col: tok.pos.col)
  else:
    result = NoNifLineInfo
  rd.jumpTo(r, start)

proc internPart(b: var TokenBuf; r: rd.Reader; t: rd.ExpandedToken): StrId =
  ## One component of a split symbol, interned. When the bytes are the value --
  ## no escape, no module suffix to append, which is the overwhelming case --
  ## they go into the string pool straight from the reader's mapped file.
  if rd.needsDecoding(t):
    b.pool.strings.getOrIncl(rd.decodeStr(r, t))
  else:
    b.pool.strings.getOrInclFromView(t.data)

proc addSplitSymbol(b: var TokenBuf; r: var rd.Reader;
                    head: rd.ExpandedToken; isDef: bool) =
  ## Emit the symbol whose `<name>` is `head` and whose remaining components
  ## follow it as `ExtendedSuffix` tokens (see `nifreader.splitSymbols`). The
  ## pool stores exactly those components, so the common shape is interned
  ## straight from the reader's bytes: the spelling is never assembled and
  ## never parsed back apart.
  ##
  ## Three shapes fall back to handing `symId` a spelling, because only it can
  ## decide where the name ends: a disambiguator that is not a number, a name
  ## carrying two keys (`foo.0.Ia.Ib.mod`), and one short enough to live inside
  ## the token, which the pool must not gain an entry for.
  var disambTok = default(rd.ExpandedToken)
  var dedupTok = default(rd.ExpandedToken)
  var moduleTok = default(rd.ExpandedToken)
  var dedupStr = ""
  var dedups = 0
  var hasDisamb = false
  var rawLen = head.data.len
  for _ in 1 .. int(head.suffixes):
    var t = default(rd.ExpandedToken)
    rd.next(r, t)
    rawLen += 1 + t.data.len
    case t.part
    of rd.SymDisamb:
      disambTok = t
      hasDisamb = true
    of rd.SymDedup:
      inc dedups
      if dedups == 1:
        dedupTok = t
      else:
        if dedups == 2: dedupStr = rd.decodeStr(r, dedupTok)
        dedupStr.add '.'
        dedupStr.add rd.decodeStr(r, t)
    of rd.SymModule:
      moduleTok = t

  var disamb = -1
  var disambText = ""
  if hasDisamb:
    disambText = rd.decodeStr(r, disambTok)  # 1-3 bytes, and the value is needed
    disamb = parseDisamb(disambText, 0, disambText.len)

  # `rawLen` is an upper bound on the spelling (an escape shrinks, and a module
  # suffix to expand only ever grows it past this test anyway), so it is a sound
  # way to ask "could this fit inside the token?".
  if (hasDisamb and disamb < 0) or dedups > 1 or rawLen <= StrInlineMaxLen:
    var spelling = rd.decodeStr(r, head)
    if hasDisamb:
      spelling.add '.'
      spelling.add disambText
    if dedups == 1:
      spelling.add '.'
      spelling.add rd.decodeStr(r, dedupTok)
    elif dedups > 1:
      spelling.add '.'
      spelling.add dedupStr
    if moduleTok.tk == ExtendedSuffix:
      spelling.add '.'
      spelling.add rd.decodeStr(r, moduleTok)
    if isDef: b.addSymDef spelling else: b.addSymUse spelling
    return

  var s = NifSymbol(name: internPart(b, r, head), disamb: int32(disamb),
                    dedup: StrId(0), module: StrId(0))
  if not hasDisamb: s.disamb = NoDisamb
  if dedups == 1: s.dedup = internPart(b, r, dedupTok)
  if moduleTok.tk == ExtendedSuffix: s.module = internPart(b, r, moduleTok)
  let id = symId(b.pool, s)
  if isDef: b.addSymDef id else: b.addSymUse id

proc parse*(r: var rd.Reader; b: var TokenBuf;
            parentSeed: NifLineInfo = NoNifLineInfo;
            denseLineInfo = false) =
  ## Read one complete NIF tree (or until EOF) from `r` into `b`. `parentSeed`
  ## seeds the parent line-info stack so the first token's relative position
  ## resolves against the right origin (index-jumped reads pass the indexed
  ## compound's parent info; whole-file reads pass `NoNifLineInfo`).
  ## With `denseLineInfo`, every positioned value receives its effective
  ## location instead of only changes in the location stream.
  # Symbols arrive taken apart, so their components go into the pool directly
  # (see `readSymbol`). Idempotent, and `jumpTo` drops any components a caller
  # skipped over.
  rd.splitSymbols(r)
  var parents = @[(file: parentSeed.file, line: parentSeed.line,
                   col: parentSeed.col)]
  var last = NoNifLineInfo
  var nested = 0
  var tok = default(rd.ExpandedToken)
  template emit(info: NifLineInfo) =
    if info.isValid and (denseLineInfo or info != last):
      b.appendLineInfo info
      last = info
  while true:
    rd.next(r, tok)
    case tok.tk
    of rd.EofToken, rd.UnknownToken, TagLit, ExtendedSuffix, LineInfoLit:
      # `TagLit`/`LineInfoLit` are binary-only kinds the textual reader never
      # yields. An `ExtendedSuffix` never reaches here either: `readSymbol`
      # consumes a split symbol's components as part of the symbol.
      break
    of rd.ParLe:
      let info = resolveInfo(b, tok, parents)
      # No escape handling here: `openTag` folds an id that does not fit the
      # 9-bit tag field into the adapter's escape tag by itself, and the
      # line-info suffix lands on the head either way.
      b.openTag b.tags.tags.getOrInclFromView(tok.data)
      emit info
      parents.add (info.file, info.line, info.col)
      inc nested
    of rd.ParRi:
      b.closeTag()
      if parents.len > 1: discard parents.pop()
      dec nested
      if nested == 0: break
    of rd.DotToken:
      let info = resolveInfo(b, tok, parents); b.addDotToken(); emit info
    of rd.Ident:
      let info = resolveInfo(b, tok, parents)
      b.addIdent rd.decodeStr(r, tok); emit info
    of rd.Symbol:
      let info = resolveInfo(b, tok, parents)
      if tok.suffixes > 0'u8: addSplitSymbol(b, r, tok, isDef = false)
      else: b.addSymUse rd.decodeStr(r, tok)
      emit info
    of rd.SymbolDef:
      let info = resolveInfo(b, tok, parents)
      if tok.suffixes > 0'u8: addSplitSymbol(b, r, tok, isDef = true)
      else: b.addSymDef rd.decodeStr(r, tok)
      emit info
    of rd.StringLit:
      let info = resolveInfo(b, tok, parents)
      b.addStrLit rd.decodeStr(r, tok); emit info
    of rd.CharLit:
      let info = resolveInfo(b, tok, parents); b.addCharLit rd.decodeChar(tok); emit info
    of rd.IntLit:
      let info = resolveInfo(b, tok, parents); b.addIntLit rd.decodeInt(tok); emit info
    of rd.UIntLit:
      let info = resolveInfo(b, tok, parents); b.addUIntLit rd.decodeUInt(tok); emit info
    of rd.FloatLit:
      let info = resolveInfo(b, tok, parents); b.addFloatLit rd.decodeFloat(tok); emit info
    if nested == 0 and tok.tk notin {rd.ParLe}:
      # A bare top-level atom is a complete "tree" on its own.
      break

proc parseFromBuffer*(input: string; thisModule: sink string;
                      sizeHint = 100; sharedPool: Pool = nil;
                      sharedTags: TagPool = nil;
                      denseLineInfo = false): TokenBuf =
  var r = rd.openFromBuffer(input, thisModule)
  result = createTokenBuf(sizeHint, sharedPool, sharedTags)
  parse(r, result, denseLineInfo = denseLineInfo)

proc parseFromBuffer*(input: string; thisModule: sink string;
                      unusedName: var string; sizeHint = 100;
                      sharedPool: Pool = nil; sharedTags: TagPool = nil;
                      denseLineInfo = false): TokenBuf =
  ## Parses NIF text and returns its `.unusedname` directive via `unusedName`.
  var r = rd.openFromBuffer(input, thisModule)
  unusedName = r.firstUnusedName
  result = createTokenBuf(sizeHint, sharedPool, sharedTags)
  parse(r, result, denseLineInfo = denseLineInfo)

proc parseFromFile*(filename: string; sizeHint = 100;
                    sharedPool: Pool = nil;
                    sharedTags: TagPool = nil;
                    denseLineInfo = false): TokenBuf =
  var r = rd.open(filename)
  discard rd.processDirectives(r)
  result = createTokenBuf(sizeHint, sharedPool, sharedTags)
  parse(r, result, denseLineInfo = denseLineInfo)
  rd.close(r)   # the reader mmaps the file; a leak keeps it locked on Windows

proc parseFromFile*(filename: string; unusedName: var string;
                    sizeHint = 100; sharedPool: Pool = nil;
                    sharedTags: TagPool = nil;
                    denseLineInfo = false): TokenBuf =
  ## Parses a NIF file and returns its `.unusedname` directive via `unusedName`.
  var r = rd.open(filename)
  unusedName = r.firstUnusedName
  result = createTokenBuf(sizeHint, sharedPool, sharedTags)
  parse(r, result, denseLineInfo = denseLineInfo)
  rd.close(r)

# ── toString ─────────────────────────────────────────────────────────────

proc emitRelLineInfo(bld: var Builder; abs, parent: NifLineInfo; pool: Pool;
                     emitComment = true) =
  ## Emit a NIF27 line-info suffix for `abs`, relative to the enclosing tag's
  ## `parent` info when they share a file (absolute, with filename, otherwise).
  ## Mirrors `nifstreams.emitLineInfo`. When `abs` carries a `comment` and
  ## `emitComment` is set, also append it as a `#…#` decoration (the embedded
  ## index passes `emitComment = false` to keep its format comment-free).
  if not abs.file.isValid: return
  var line = abs.line
  var col = abs.col
  var fileStr = ""
  if parent.file.isValid:
    if abs.file != parent.file: fileStr = pool.filenames[abs.file]
    if fileStr.len == 0:                 # same file → relative diff
      line = abs.line - parent.line
      col = abs.col - parent.col
  else:
    fileStr = pool.filenames[abs.file]
  bld.attachLineInfo(col, line, fileStr)
  if emitComment and uint32(abs.comment) != 0'u32:
    bld.attachComment(pool.strings[abs.comment])

proc emitFloatLit(bld: var Builder; v: float64; abs, parent: NifLineInfo;
                  pool: Pool) =
  ## `nifbuilder` spells a non-finite float as a compound -- `(inf)`, `(nan)`,
  ## `(neginf)` -- and a line-info suffix may only follow an atom or a tag
  ## *name*. Attached after the closing `)` it is not NIF: the reader stops
  ## there and the rest of the module is lost. So the compound is written
  ## here, with the suffix on its tag.
  let fc = classify(v)
  case fc
  of fcInf, fcNan, fcNegInf:
    bld.addTree(if fc == fcInf: "inf" elif fc == fcNan: "nan" else: "neginf")
    emitRelLineInfo(bld, abs, parent, pool)
    bld.endTree()
  else:
    bld.addFloatLit(v)
    emitRelLineInfo(bld, abs, parent, pool)

proc emitValueWithLineInfo(bld: var Builder; c: var Cursor;
                           cur: var NifLineInfo;
                           parents: var seq[NifLineInfo];
                           tags: TagPool; pool: Pool) =
  ## Emit one value (atom or whole TagLit subtree), advancing `c` past it.
  ## `cur` is the running absolute line info (a head with no `LineInfoLit`
  ## inherits it); `parents` holds enclosing-tag infos for relative encoding.
  let li = rawLineInfo(c)
  let abs = if li.isValid: li else: cur
  if li.isValid:
    cur = li
    cur.comment = StrId(0)   # a comment is a one-shot decoration, never inherited
  case c.kind
  of TagLit:
    let escaped = isEscapedTag(c)
    bld.addTree(tags.tags[resolvedTagId(c)])
    emitRelLineInfo(bld, abs, parents[^1], pool)
    parents.add abs
    c.into:
      if escaped: c.inc               # the escaped id is the tag name above
      while c.hasMore:
        emitValueWithLineInfo(bld, c, cur, parents, tags, pool)
    discard parents.pop()
    bld.endTree()
  of DotToken:
    bld.addEmpty(); emitRelLineInfo(bld, abs, parents[^1], pool); c.inc
  of Ident:
    bld.addIdent(strVal(c, pool))
    emitRelLineInfo(bld, abs, parents[^1], pool)
    c.inc
  of StrLit:
    bld.addStrLit(strVal(c, pool))
    emitRelLineInfo(bld, abs, parents[^1], pool)
    c.inc
  of Symbol:
    bld.addSymbol(symName(c, pool))
    emitRelLineInfo(bld, abs, parents[^1], pool)
    c.inc
  of SymbolDef:
    bld.addSymbolDef(symName(c, pool))
    emitRelLineInfo(bld, abs, parents[^1], pool)
    c.inc
  of CharLit:
    bld.addCharLit(charLit(c))
    emitRelLineInfo(bld, abs, parents[^1], pool)
    c.inc
  of IntLit:
    bld.addIntLit(intVal(c))
    emitRelLineInfo(bld, abs, parents[^1], pool)
    c.inc
  of UIntLit:
    bld.addUIntLit(uintVal(c))
    emitRelLineInfo(bld, abs, parents[^1], pool)
    c.inc
  of FloatLit:
    emitFloatLit(bld, floatVal(c), abs, parents[^1], pool)
    c.inc
  of ExtendedSuffix, LineInfoLit, UnknownToken, EofToken, ParLe, ParRi:
    assert false, "suffix token is not a value head"

proc emitValueWithoutLineInfo(bld: var Builder; c: var Cursor;
                              tags: TagPool; pool: Pool) =
  ## Fast diagnostic serializer: no location decoding or parent stack.
  case c.kind
  of TagLit:
    let escaped = isEscapedTag(c)
    bld.addTree(tags.tags[resolvedTagId(c)])
    c.into:
      if escaped: c.inc
      while c.hasMore:
        emitValueWithoutLineInfo(bld, c, tags, pool)
    bld.endTree()
  of DotToken:
    bld.addEmpty(); c.inc
  of Ident:
    bld.addIdent(strVal(c, pool)); c.inc
  of StrLit:
    bld.addStrLit(strVal(c, pool)); c.inc
  of Symbol:
    bld.addSymbol(symName(c, pool)); c.inc
  of SymbolDef:
    bld.addSymbolDef(symName(c, pool)); c.inc
  of CharLit:
    bld.addCharLit(charLit(c)); c.inc
  of IntLit:
    bld.addIntLit(intVal(c)); c.inc
  of UIntLit:
    bld.addUIntLit(uintVal(c)); c.inc
  of FloatLit:
    bld.addFloatLit(floatVal(c)); c.inc
  of ExtendedSuffix, LineInfoLit, UnknownToken, EofToken, ParLe, ParRi:
    assert false, "suffix token is not a value head"

proc appendTo*(b: var TokenBuf; dest: var Builder;
               includeLineInfo = true) =
  ## Appends canonical NIF text for the whole buffer to `dest`.
  var c = b.beginRead()
  if includeLineInfo:
    var cur = NoNifLineInfo
    var parents = @[NoNifLineInfo]
    while c.hasMore:
      emitValueWithLineInfo(dest, c, cur, parents, b.tags, b.pool)
  else:
    while c.hasMore:
      emitValueWithoutLineInfo(dest, c, b.tags, b.pool)

proc toString*(b: var TokenBuf; sizeHint = 0;
               includeLineInfo = true): string =
  ## Canonical NIF text for the whole buffer (one or more top-level values).
  ## Set `includeLineInfo` to false for location-free diagnostic rendering.
  var bld = nifbuilder.open(if sizeHint > 0: sizeHint else: b.len * 8)
  b.appendTo(bld, includeLineInfo)
  result = bld.extract()

proc toString*(node: Cursor; sizeHint = 0;
               includeLineInfo = true): string =
  ## Canonical NIF text for the value or subtree at `node`.
  if not node.hasMore:
    return ""
  var bld = nifbuilder.open(
    if sizeHint > 0: sizeHint else: subtreeWidth(node) * 8)
  var c = node
  if includeLineInfo:
    var cur = NoNifLineInfo
    var parents = @[NoNifLineInfo]
    emitValueWithLineInfo(bld, c, cur, parents, node.tags, node.pool)
  else:
    emitValueWithoutLineInfo(bld, c, node.tags, node.pool)
  result = bld.extract()

# ── toModuleString (full file with embedded index) ─────────────────────────

proc emitValueIndexed(bld: var Builder; c: var Cursor; cur: var NifLineInfo;
                      parents: var seq[NifLineInfo]; tags: TagPool; pool: Pool;
                      index: var Builder; dottedSuffix: string;
                      mostRecentOffset, previousOffset: var int;
                      rootInfo: NifLineInfo; hideExports = false) =
  ## Like `emitValue`, but also records an index entry for every *global*
  ## SymbolDef. The recorded offset is that of the most recently opened tag (the
  ## declaration's `(`), delta-encoded against the previous entry — mirroring
  ## `nifstreams.toModuleString` so the embedded index is byte-compatible with the
  ## canonical reader (`nifindexes.readEmbeddedIndex`).
  let li = rawLineInfo(c)
  let abs = if li.isValid: li else: cur
  if li.isValid:
    cur = li
    cur.comment = StrId(0)   # a comment is a one-shot decoration, never inherited
  case c.kind
  of TagLit:
    mostRecentOffset = bld.offset            # offset of this `(`
    let escaped = isEscapedTag(c)
    let tag = tags.tags[resolvedTagId(c)]
    bld.addTree(tag)
    emitRelLineInfo(bld, abs, parents[^1], pool)
    parents.add abs
    c.into:
      if escaped: c.inc
      var childIdx = 0
      while c.hasMore:
        # A template's body retains export markers for expansion, but its
        # declarations only enter the module interface after expansion
        emitValueIndexed(bld, c, cur, parents, tags, pool, index, dottedSuffix,
                         mostRecentOffset, previousOffset, rootInfo,
                         hideExports or (tag == "template" and childIdx == 8))
        inc childIdx
    discard parents.pop()
    bld.endTree()
  of SymbolDef:
    let name = symName(c, pool)
    let isGlobal = bld.addSymbolDefRetIsGlobal(name, dottedSuffix)
    emitRelLineInfo(bld, abs, parents[^1], pool)
    c.inc
    if isGlobal:
      # Hidden if the next sibling is the empty export marker (`.`), else exported.
      if hideExports or c.kind == DotToken: index.addTree "h"
      else: index.addTree "x"
      # Record the indexed compound's parent info (parents[^2]); on lookup `parse`
      # seeds its parent stack with this and the first token it reads — the
      # compound's `(` — carries the diff. (See nifstreams.toModuleString.)
      let parentInfo = if parents.len >= 2: parents[^2] else: rootInfo
      emitRelLineInfo(index, parentInfo, rootInfo, pool, emitComment = false)
      index.addSymbol(name, dottedSuffix)
      index.addIntLit(mostRecentOffset - previousOffset)
      previousOffset = mostRecentOffset
      index.endTree()
  of Symbol:
    bld.addSymbol(symName(c, pool), dottedSuffix)
    emitRelLineInfo(bld, abs, parents[^1], pool); c.inc
  of DotToken:
    bld.addEmpty(); emitRelLineInfo(bld, abs, parents[^1], pool); c.inc
  of Ident:
    bld.addIdent(strVal(c, pool)); emitRelLineInfo(bld, abs, parents[^1], pool); c.inc
  of StrLit:
    bld.addStrLit(strVal(c, pool)); emitRelLineInfo(bld, abs, parents[^1], pool); c.inc
  of CharLit:
    bld.addCharLit(charLit(c)); emitRelLineInfo(bld, abs, parents[^1], pool); c.inc
  of IntLit:
    bld.addIntLit(intVal(c)); emitRelLineInfo(bld, abs, parents[^1], pool); c.inc
  of UIntLit:
    bld.addUIntLit(uintVal(c)); emitRelLineInfo(bld, abs, parents[^1], pool); c.inc
  of FloatLit:
    emitFloatLit(bld, floatVal(c), abs, parents[^1], pool); c.inc
  of ExtendedSuffix, LineInfoLit, UnknownToken, EofToken, ParLe, ParRi:
    assert false, "suffix token is not a value head"

proc toModuleString*(b: var TokenBuf; dottedSuffix = ""; sizeHint = 0;
                     compact = false): string =
  ## Like `toString` but emits a full module file: the `(.nif27)` header with a
  ## patched `.indexat`, the body, and a trailing `(.index …)` mapping each global
  ## SymbolDef to its declaration's byte offset. `dottedSuffix` (e.g. `.mymod`)
  ## compresses self-module symbol suffixes to a trailing dot (the reader re-
  ## expands via its `thisModule`). Mirrors `nifstreams.toModuleString` so the
  ## output is byte-compatible with the canonical tooling (`reindex`).
  ##
  ## `compact` drops the layout whitespace (`nifbuilder`'s compact mode). The
  ## result parses identically — indentation is decoration — and is what a text
  ## NIF costs when it is treated as a cache rather than as something to read.
  # A module file takes 8-10 bytes per token, its index included (the index is
  # appended to the same string, so this reservation holds both).
  var bld = nifbuilder.open(if sizeHint > 0: sizeHint else: b.len * 10, compact)
  let patchPos = bld.addHeader27()
  var c = b.beginRead()
  var cur = NoNifLineInfo
  var parents = @[NoNifLineInfo]
  var index = nifbuilder.open(b.len div 2)
  index.addTree ".index"
  let rootInfo = rawLineInfo(c)
  if rootInfo.isValid:
    emitRelLineInfo(index, rootInfo, NoNifLineInfo, b.pool)
  var mostRecentOffset = 0
  var previousOffset = 0
  while c.hasMore:
    emitValueIndexed(bld, c, cur, parents, b.tags, b.pool, index, dottedSuffix,
                     mostRecentOffset, previousOffset, rootInfo)
  bld.patchIndexAt(patchPos, bld.offset)
  result = bld.extract()
  index.endTree()
  result.add index.extract()

when isMainModule:
  import std / [syncio, strutils]
  proc sameTokens(a, b: var TokenBuf): bool =
    if a.len != b.len: return false
    for i in 0 ..< a.len:
      if not (a[i] == b[i]): return false
    true
  proc roundTrips(b1: var TokenBuf): bool =
    ## parse → toString → parse must be byte-identical (idempotent).
    let txt = toString(b1)
    var b2 = parseFromBuffer(txt, "t")
    result = sameTokens(b1, b2)
    if not result: echo "round-trip MISMATCH:\n", txt

  block samples:
    for s in [
      "(stmts (call foo 42 \"hi\") (asgn x 3.14) (ret -7))",
      "(proc :myproc.0 . . (params (param x.1 (i +32))) (i +32) (stmts (ret 0)))",
      "(x \"longer than three bytes\" 'a' +18446744073709551615u -9223372036854775808)",
      "(nested (a (b (c (d .)))))"]:
      var b1 = parseFromBuffer(s, "t")
      doAssert roundTrips(b1), s

  block overflow_jump:
    # subtree larger than the 19-bit jump → ExtendedSuffix splice, then text round-trip
    var b1 = createTokenBuf(int(InlineJumpCap) + 16)
    let t = b1.tags.registerTag("big")
    b1.openTag t
    for i in 0 ..< (int(InlineJumpCap) + 5): b1.addIntLit int64(i and 7)
    b1.closeTag()
    doAssert roundTrips(b1)

  block line_info:
    # build a tree carrying line info, then text round-trip (file/line/col survive)
    var b1 = createTokenBuf(16)
    let t = b1.tags.registerTag("stmts")
    let f = b1.pool.filenames.getOrIncl("test.nim")
    b1.openTag t;            b1.appendLineInfo f, 1'i32, 1'i32
    b1.addIdent "a";         b1.appendLineInfo f, 2'i32, 3'i32
    b1.addIntLit 99;         b1.appendLineInfo f, 2'i32, 5'i32   # same line, new col
    b1.addStrLit "z";        b1.appendLineInfo f, 40000'i32, 9'i32  # wide layout
    b1.closeTag()
    doAssert roundTrips(b1)

  block escape_space:
    # An adapter whose vocabulary outgrew the 9-bit tag field. `registerTag`
    # just keeps counting; the ids past `TagMask` cost a second token and
    # nothing else. The escape must be invisible in both directions — the text
    # never says `other`, and parsing that text back yields the same tokens.
    proc escTags(): TagPool =
      result = newTagPool()
      result.escapeTag = result.registerTag("other")
      discard result.registerTag("stmts")
      discard result.registerTag("mov")
      # Pad the pool out to the edge of the tag field, so the next two
      # spellings genuinely do not fit and take the escape.
      while uint32(result.tags.len) < TagMask: discard result.registerTag("pad" & $result.tags.len)
      doAssert uint32(result.registerTag("movzx")) == FirstEscapeId
      doAssert uint32(result.registerTag("syscall")) == FirstEscapeId + 1'u32

    let src = "(stmts (mov (rax) +1) (movzx (rax) (rbx) +8) (syscall))"
    var b1 = parseFromBuffer(src, "t", sharedTags = escTags())
    # In the buffer the two overflowing tags are escape headers carrying their
    # id inline; `mov` is untouched, so a tag that fits still costs one token.
    var c = b1.beginRead()
    var seen = 0
    c.into:
      while c.hasMore:
        if isEscapedTag(c):
          doAssert uint32(resolvedTagId(c)) >= FirstEscapeId
          inc seen
        else:
          doAssert uint32(resolvedTagId(c)) == uint32(c.cursorTagId)
        skip c
    doAssert seen == 2, "expected two escaped nodes, got " & $seen
    let txt = toString(b1)
    doAssert txt.find("other") < 0, txt
    doAssert txt.find("movzx") >= 0 and txt.find("syscall") >= 0, txt
    var b2 = parseFromBuffer(txt, "t", sharedTags = escTags())
    doAssert sameTokens(b1, b2), txt
    # The escape survives the indexed (full-module) serializer too.
    var b3 = parseFromBuffer(toModuleString(b1), "t", sharedTags = escTags())
    doAssert sameTokens(b1, b3)

  echo "nifcoreparse self-tests passed"
