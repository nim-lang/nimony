#       Dagon
# (c) Copyright 2026 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

## Dagon is the documentation backend for Nimony, parallel to NIFC for code
## generation. It reads a post-sem `.sc.nif` and emits one rendered file per
## module — either HTML or a NIF tree mirroring the same structure.

import std / [parseopt, os, strutils, syncio, assertions, algorithm, tables]

include ".." / lib / nifprelude
import ".." / lib / [symparser, htmlbuilder, docpaths]
import ".." / nimony / [nimony_model, decls, programs, renderer]
import markdown

const
  Version = "0.1.0"
  Usage = "Dagon - NIF documentation backend. Version " & Version & """

  (c) 2026 Andreas Rumpf
Usage:
  dagon [options] [command] [arguments]
Command:
  m|module input.sc.nif output.html out.docidx     render docs for one module
  link out.html docidx...                          combine docidx files
                                                   into a global index page

Options:
  --format:html|nif     output format for `module` (default: html)
  --projectRoot:DIR     source files under DIR map to mirrored relpaths
  --stdlibRoot:DIR      source files under DIR map to mirrored relpaths
                        (paths outside both roots bucket under _external/)
  --outdir:DIR          documentation output root; used to compute the page's
                        own relpath for cross-page URL math (default: htmldocs)
  --version             show the version
  --help                show this help
"""

proc writeHelp() = quit(Usage, QuitSuccess)
proc writeVersion() = quit(Version & "\n", QuitSuccess)

const
  RoutineKinds = {ProcS, FuncS, IteratorS, ConverterS, MethodS, MacroS, TemplateS}
  LocalDeclKinds = {ConstS, GvarS, TvarS, GletS, TletS}
  AllDeclKinds = RoutineKinds + LocalDeclKinds + {TypeS}

type
  RenderCtx = object
    currentModule: string             ## own modid (e.g. "sysvq0asl")
    currentRelpath: string            ## own page path under outdir (e.g. "std/system.html")
    importMap: Table[string, string]  ## modid → relpath, from own (import (kv …))
    nameToSym: Table[string, int]     ## basename -> unique sym id, -1 means ambiguous
    projectRoot, stdlibRoot: string

proc kindLabel(k: NimonyStmt): string =
  case k
  of ProcS: "proc"
  of FuncS: "func"
  of IteratorS: "iterator"
  of ConverterS: "converter"
  of MethodS: "method"
  of MacroS: "macro"
  of TemplateS: "template"
  of TypeS: "type"
  of ConstS: "const"
  of GvarS, TvarS: "var"
  of GletS, TletS: "let"
  else: "?"

proc basename(sym: SymId): string =
  result = pool.symBasename(sym)

const UnreservedUrlChar = {'A'..'Z', 'a'..'z', '0'..'9', '-', '.', '_', '~'}
proc urlEscape(s: string): string =
  ## Percent-encode anything outside RFC 3986 unreserved chars. Used for both
  ## URL fragments and the `id` attribute target so they always agree byte-
  ## for-byte (a SymId like ``dollar`.Color.0.modhash`` carries a backtick).
  result = newStringOfCap(s.len)
  for c in s:
    if c in UnreservedUrlChar:
      result.add c
    else:
      const Hex = "0123456789ABCDEF"
      result.add '%'
      result.add Hex[(ord(c) shr 4) and 0xF]
      result.add Hex[ord(c) and 0xF]

proc symHref(ctx: RenderCtx; sym: SymId): string =
  ## URL pointing at `sym`'s anchor. Self-module → bare `#…`. Cross-module →
  ## `<relative-path-to-target>#…`, computed as the relative path from the
  ## *current* page to the target page under the shared outdir, so the link
  ## works without any web-server config.
  let s = pool.symString(sym)
  let m = pool.symModule(sym)
  let anchor = urlEscape(s)
  if m.len == 0 or m == ctx.currentModule:
    return "#" & anchor
  let targetRel = ctx.importMap.getOrDefault(m, "")
  if targetRel.len == 0:
    # Symbol from a module we don't have a path for (shouldn't happen if sem
    # only references imported modules). Fall back to the bare modid scheme.
    return m & ".html#" & anchor
  let myDir = parentDir(ctx.currentRelpath)
  let rel =
    if myDir.len == 0: targetRel
    else: relativePath(targetRel, myDir, '/')
  rel & "#" & anchor

proc sourcePath(n: Cursor): string =
  if not n.isTagLit: return ""
  let raw = n.info
  if raw.file.isValid: result = pool.filenames[raw.file]
  else: result = ""

proc docOf(info: NifLineInfo): string =
  if info.comment != StrId(0): pool.strings[info.comment]
  else: ""

proc emitKw(b: var HtmlBuilder; kw: string) =
  emitClass(b, "kw"):
    emitText(b, kw)

proc emitOp(b: var HtmlBuilder; op: string) =
  emitClass(b, "op"):
    emitText(b, op)

proc emitName(b: var HtmlBuilder; name: string) =
  emitClass(b, "name"):
    emitText(b, name)

proc emitTyperef(b: var HtmlBuilder; ctx: RenderCtx; sym: SymId) =
  ## Cross-module-aware type reference. HTML: `<a class="typeref" href="…">name</a>`.
  ## NIF: `(typeref "href" "name")` — the href becomes the link target if a
  ## downstream tool wants to re-resolve.
  let name = basename(sym)
  let href = symHref(ctx, sym)
  case b.format
  of hofHtml:
    emitTagAttr(b, "a", [("class", "typeref"), ("href", href)]):
      emitText(b, name)
  of hofNif:
    emitTag(b, "typeref"):
      emitText(b, href)
      emitText(b, name)

const PrimTypeNames = [
  "int", "int8", "int16", "int32", "int64",
  "uint", "uint8", "uint16", "uint32", "uint64",
  "float", "float32", "float64", "float128",
  "bool", "char", "void", "pointer", "cstring",
  "auto", "untyped", "typed"]
  ## The builtin types the renderer writes as a bare name: they have no symbol
  ## behind them, so nothing else in `emitSrcGen` can tell them apart from a
  ## symbol whose `SymId` was lost. Names only — `set`, `array`, `range`,
  ## `varargs` and `typedesc` reach the same fallback and are keywords, not
  ## primitives, so they are deliberately not here.
  ##
  ## `int` is on the list for completeness and does not occur today: sem
  ## resolves it to the target's width, so a source `int` reaches the doc
  ## generator as `(i 64)` and renders as `int64`. Recovering the spelling
  ## would mean carrying it through the whole type representation.

proc emitPrim(b: var HtmlBuilder; name: string) =
  ## A primitive type rendered as a typeref-class span without a link target.
  emitClass(b, "prim"):
    emitText(b, name)

const TypeExprFlags = {renderNoComments, renderDocComments,
                       renderExpandUsing, renderNoPostfix, renderSyms}

proc typeExprSrcGen(n: var Cursor): SrcGen = typeToSrcGen(n, TypeExprFlags)

proc isMultiline(g: SrcGen): bool =
  '\n' in g.buf

proc emitSrcGen(b: var HtmlBuilder; ctx: RenderCtx; g: SrcGen) =
  var pos = 0
  for t in g.tokens:
    let L = int(t.length)
    if L < 0: continue
    let frag =
      if L == 0: ""
      else: g.buf[pos ..< pos + L]
    pos += L
    case t.kind
    of tkSymbol:
      if t.isDef:
        # Definition sites (object/enum field names, etc.) are emitted as
        # plain names — they're being declared here, so a hyperlink would
        # either point to a non-existent anchor or, via the basename
        # fallback, to something unrelated.
        emitName(b, frag)
      elif t.sym != SymId(0):
        emitTyperef(b, ctx, t.sym)
      else:
        let cand = ctx.nameToSym.getOrDefault(frag, 0)
        if cand > 0:
          emitTyperef(b, ctx, SymId(cand))
        elif frag in PrimTypeNames:
          # Checked after the symbol lookup so a declared symbol always wins:
          # this is a name match, and a name match is the weaker claim.
          emitPrim(b, frag)
        else:
          emitName(b, frag)
    of tkSpaces:
      emitText(b, frag)
    of tkAddr..tkYield:
      emitKw(b, frag)
    of tkOpr, tkInfixOpr, tkPrefixOpr, tkPostfixOpr,
       tkParLe, tkParRi, tkBracketLe, tkBracketRi,
       tkCurlyLe, tkCurlyRi, tkCurlyDotLe, tkCurlyDotRi,
       tkBracketDotLe, tkBracketDotRi, tkParDotLe, tkParDotRi,
       tkComma, tkSemiColon, tkColon, tkColonColon, tkEquals,
       tkDot, tkDotDot:
      emitOp(b, frag)
    of tkIntLit..tkFloat128Lit, tkStrLit..tkCustomLit:
      emitClass(b, "lit"):
        emitText(b, frag)
    else:
      emitText(b, frag)

proc renderTypeExpr(b: var HtmlBuilder; ctx: RenderCtx; n: var Cursor) =
  ## Pretty-print a type expression via Nimony's renderer, but hyperlink symbols.
  let g = typeExprSrcGen(n)
  emitSrcGen(b, ctx, g)

proc emitDocBlock(b: var HtmlBuilder; doc: string) =
  ## Render a per-decl doc comment as Markdown. Wrapped in `<div class="doc">`
  ## so the per-li layout can style it as a block under the signature.
  if doc.len == 0: return
  case b.format
  of hofHtml:
    emitOpenAttr(b, "div", [("class", "doc")])
    renderMarkdown(b, doc)
    emitClose(b, "div")
  of hofNif:
    emitTag(b, "doc"):
      renderMarkdown(b, doc)

type
  DocIdxEntry = object
    kind: string       ## "proc", "type", "const", …
    basename: string   ## user-facing name
    symid: string      ## raw SymId — anchor target before url-escape
    summary: string    ## short blurb extracted from the markdown doc

proc summarise(doc: string): string =
  ## First non-empty line of `doc`, stripped of common markdown markers, used
  ## as the global-index blurb. Cheap and good enough — the link target leads
  ## to the full doc.
  if doc.len == 0: return ""
  for raw in doc.splitLines():
    var line = raw.strip()
    if line.len == 0: continue
    var i = 0
    while i < line.len and line[i] == '#': inc i
    if i > 0 and i < line.len and line[i] == ' ': line = line[i+1 .. ^1]
    var out2 = newStringOfCap(line.len)
    var j = 0
    while j < line.len:
      let c = line[j]
      if c == '*' or c == '_' or c == '`':
        inc j
      elif c == '[':
        # Skip the markdown link decoration; keep the link text.
        let close = line.find(']', j + 1)
        if close >= 0:
          out2.add line[j+1 ..< close]
          j = close + 1
          if j < line.len and line[j] == '(':
            let pclose = line.find(')', j + 1)
            if pclose >= 0:
              j = pclose + 1
        else:
          inc j
      else:
        out2.add c
        inc j
    return out2.strip()
  return ""

proc declAnchor(sym: SymId): string =
  ## Anchor id for a decl. Same value byte-for-byte as the URL fragment
  ## produced by `symHref`, so internal links land cleanly.
  urlEscape(pool.symString(sym))

template emitDeclItem(b: var HtmlBuilder; sym: SymId; body: untyped) =
  ## `<li id="…"><code>…</code></li>` (or NIF `(li "anchor" (code …))`).
  let anchorId = declAnchor(sym)
  case b.format
  of hofHtml:
    emitTagAttr(b, "li", [("id", anchorId)]):
      body
  of hofNif:
    emitTag(b, "li"):
      emitText(b, anchorId)
      body

proc recordEntry(idx: var seq[DocIdxEntry]; sk: NimonyStmt; sym: SymId; doc: string) =
  idx.add DocIdxEntry(
    kind: kindLabel(sk),
    basename: basename(sym),
    symid: pool.symString(sym),
    summary: summarise(doc))

proc isExported(exported: Cursor): bool =
  ## A decl is exported when its `exported` slot holds the `x` ident; sem
  ## emits `.` for private decls.
  exported.kind == Ident and exported.strVal == "x"

proc renderRoutine(b: var HtmlBuilder; idx: var seq[DocIdxEntry];
                   ctx: RenderCtx; sk: NimonyStmt;
                   n: var Cursor; doc: string) =
  let r = asRoutine(n)
  if not isExported(r.exported):
    skip n
    return
  recordEntry(idx, sk, r.name.symId, doc)
  emitDeclItem(b, r.name.symId):
    emitTag(b, "code"):
      emitKw(b, kindLabel(sk))
      emitText(b, " ")
      emitName(b, basename(r.name.symId))
      emitOp(b, "(")
      var p = r.params
      if p.isTagLit and p.substructureKind == ParamsU:
        p = sub(p)
        var first = true
        while p.hasMore:
          if not first: emitOp(b, "; ")
          first = false
          let local = asLocal(p)
          emitText(b, basename(local.name.symId))
          emitOp(b, ": ")
          emitSrcGen b, ctx, paramTypeToSrcGen(local, TypeExprFlags)
          skip p
      emitOp(b, ")")
      var rt = r.retType
      if rt.hasMore and rt.kind != DotToken:
        emitOp(b, ": ")
        renderTypeExpr(b, ctx,rt)
    emitDocBlock(b, doc)
  skip n

proc renderTypeDecl(b: var HtmlBuilder; idx: var seq[DocIdxEntry];
                    ctx: RenderCtx; n: var Cursor; doc: string) =
  let t = asTypeDecl(n)
  if not isExported(t.exported):
    skip n
    return
  recordEntry(idx, TypeS, t.name.symId, doc)
  # Pre-render the body to a SrcGen so we can decide whether to wrap the
  # signature in `<code>` (single-line, default) or `<pre class="sig">`
  # (multi-line, e.g. `enum`/`object`/`concept` bodies). HTML collapses
  # whitespace inside `<code>`, which loses the field listing for compound
  # type bodies.
  var bodyG: SrcGen = SrcGen()
  let hasBody = t.body.hasMore and t.body.kind != DotToken
  if hasBody:
    var bodyCur = t.body
    bodyG = typeExprSrcGen(bodyCur)
  let multiline = hasBody and isMultiline(bodyG) and b.format == hofHtml
  let wrapper = if multiline: "pre" else: "code"
  emitDeclItem(b, t.name.symId):
    if multiline:
      emitTagAttr(b, wrapper, [("class", "sig")]):
        emitKw(b, "type")
        emitText(b, " ")
        emitName(b, basename(t.name.symId))
        emitOp(b, " = ")
        emitSrcGen(b, ctx, bodyG)
    else:
      emitTag(b, wrapper):
        emitKw(b, "type")
        emitText(b, " ")
        emitName(b, basename(t.name.symId))
        if hasBody:
          emitOp(b, " = ")
          emitSrcGen(b, ctx, bodyG)
    emitDocBlock(b, doc)
  skip n

proc renderLocal(b: var HtmlBuilder; idx: var seq[DocIdxEntry];
                 ctx: RenderCtx; sk: NimonyStmt;
                 n: var Cursor; doc: string) =
  let l = asLocal(n)
  if not isExported(l.exported):
    skip n
    return
  recordEntry(idx, sk, l.name.symId, doc)
  emitDeclItem(b, l.name.symId):
    emitTag(b, "code"):
      emitKw(b, kindLabel(sk))
      emitText(b, " ")
      emitName(b, basename(l.name.symId))
      var typ = l.typ
      if typ.hasMore and typ.kind != DotToken:
        emitOp(b, ": ")
        renderTypeExpr(b, ctx,typ)
    emitDocBlock(b, doc)
  skip n

proc parseImports(n: var Cursor; ctx: var RenderCtx) =
  ## After the outer `(stmts …)` ParLe is entered, consume all leading
  ## `(import (kv suffix "path") …)` blocks and populate `ctx.importMap`.
  ## Stops at the first non-import child so the regular decl walk picks up
  ## from where we left off.
  while n.isTagLit and n.stmtKind == ImportS:
    n.loopInto:  # (import …)
      if n.isTagLit and n.substructureKind == KvU:
        n.into:  # (kv …)
          var suffix = ""
          var path = ""
          if n.hasMore and n.kind == Ident:
            suffix = n.strVal
            inc n
          if n.hasMore and n.kind == StrLit:
            path = n.strVal
            inc n
          if suffix.len > 0 and path.len > 0:
            # Path may be relative (sem stores it relative to cwd so the .nif
            # is reproducible across checkouts); absolutise so the root-prefix
            # match works. Slash-normalise on Windows so `deriveRelpath`'s
            # prefix test agrees with the already-normalised roots.
            let absPath = toUnixPath:
              if isAbsolute(path): path
              else: absolutePath(path)
            ctx.importMap[suffix] =
              deriveRelpath(absPath, ctx.projectRoot, ctx.stdlibRoot)
          while n.hasMore: skip n
      else:
        skip n

proc buildNameLookup(ctx: var RenderCtx) =
  for i in 1 ..< pool.syms.len:
    let sid = SymId(i)
    let full = pool.symString(sid)
    let modid = pool.symModule(sid)
    if modid.len > 0 and modid != ctx.currentModule and modid notin ctx.importMap:
      continue
    var base = pool.symBasename(sid)
    if base.len == 0: continue
    let old = ctx.nameToSym.getOrDefault(base, 0)
    if old == 0:
      ctx.nameToSym[base] = i
    elif old != i:
      ctx.nameToSym[base] = -1

proc renderDecls(b: var HtmlBuilder; idx: var seq[DocIdxEntry];
                 ctx: RenderCtx; n: var Cursor) =
  ## Walk the children of the outer `(stmts …)`. Caller must have entered the
  ## stmts already (so `parseImports` and this can share the same cursor).
  ## Recurses into nested `(stmts …)` blocks because `include` directives in
  ## the source flatten into inner stmt-lists at sem time, and the decls we
  ## want to document live inside those.
  while n.hasMore:
    if n.isTagLit:
      let sk = n.stmtKind
      if sk in AllDeclKinds:
        let info = n.info
        let doc = docOf(info)
        if sk in RoutineKinds:
          renderRoutine(b, idx, ctx, sk, n, doc)
        elif sk == TypeS:
          renderTypeDecl(b, idx, ctx, n, doc)
        else:
          renderLocal(b, idx, ctx, sk, n, doc)
      elif sk == StmtsS:
        n.into:  # the inner (stmts …)
          renderDecls(b, idx, ctx, n)
      else:
        skip n
    else:
      inc n

const DefaultCss = """
body { font-family: -apple-system, system-ui, sans-serif; max-width: 60rem; margin: 2rem auto; padding: 0 1rem; color: #1a1a1a; line-height: 1.45; }
h1 { border-bottom: 1px solid #ccc; padding-bottom: .25rem; }
h2, h3, h4 { margin-top: 1.2rem; }
a { color: #2e6e44; }
ul.decls { list-style: none; padding: 0; }
ul.decls > li { padding: .5rem 0; border-bottom: 1px dashed #eee; }
code { font-family: ui-monospace, SFMono-Regular, Menlo, monospace; font-size: .92rem; }
pre.sig { font-family: ui-monospace, SFMono-Regular, Menlo, monospace; font-size: .92rem; margin: 0; white-space: pre-wrap; }
.kw { color: #0a55a4; font-weight: 600; }
.name { color: #1a1a1a; font-weight: 600; }
.op { color: #555; }
.prim { color: #6a3a8c; }
.typeref { color: #2e6e44; text-decoration: none; }
.typeref:hover { text-decoration: underline; }
.doc { margin: .35rem 0 0 1.2rem; color: #333; }
.doc p { margin: .25rem 0; }
.doc ul { margin: .25rem 0 .25rem 1.2rem; padding: 0; }
.doc table { border-collapse: collapse; margin: .35rem 0; }
.doc th, .doc td { border: 1px solid #ccc; padding: .15rem .5rem; }
.moduledoc { margin: 0 0 1rem 0; padding: .25rem .8rem; border-left: 3px solid #888; background: #fafafa; }
pre.code { background: #f4f4f4; padding: .5rem .8rem; overflow-x: auto; border-radius: 3px; font-family: ui-monospace, SFMono-Regular, Menlo, monospace; font-size: .85rem; }
pre.code .kw { color: #0a55a4; font-weight: 600; }
pre.code .str { color: #b06000; }
pre.code .num { color: #6a3a8c; }
pre.code .com { color: #777; font-style: italic; }
pre.code .esc { color: #b06000; font-weight: 600; }
"""

proc currentModuleOf(input: string): string =
  ## Strip `.sc.nif` / `.s.nif` from the input filename. The base name is the
  ## globally-unique module suffix that appears in every SymId of decls
  ## defined here, so cross-module link resolution can compare against it.
  let mp = splitModulePath(input)
  result = mp.name

proc writeDocIdx(path, currentModule, moduleName, srcPath, relpath: string;
                 entries: seq[DocIdxEntry]) =
  ## Per-module sidecar consumed by the `link` step. NIF-encoded for
  ## consistency with the rest of the pipeline. The `(module …)` clause now
  ## carries the source path and the precomputed relpath so the link step
  ## can synthesise dir-mirrored URLs without re-running the path math.
  var b = nifbuilder.open(path)
  defer: b.close()
  b.addHeader "Dagon", "docidx"
  b.withTree "docidx":
    b.withTree "module":
      b.addStrLit currentModule
      b.addStrLit moduleName
      b.addStrLit srcPath
      b.addStrLit relpath
    for e in entries:
      b.withTree "entry":
        b.addStrLit e.kind
        b.addStrLit e.basename
        b.addStrLit e.symid
        b.addStrLit e.summary

proc renderModule(input, htmlOut, docIdxOut: string; format: HtmlOutFormat;
                  projectRoot, stdlibRoot, outdir: string) =
  if not fileExists(input):
    quit "input file not found: " & input
  # the renderer loads the declaration of a generic instance (`seq[int]`)
  # from the semchecked modules next to `input`
  prog.main = splitModulePath(input)
  var buf = parseFromFile(input)
  var n = beginRead(buf)
  let src = sourcePath(n)
  let moduleDoc = docOf(n.info)
  let currentModule = currentModuleOf(input)

  let moduleName =
    if src.len > 0: splitFile(src).name
    else: currentModule
  let subtitle =
    if src.len > 0: src
    else: input

  # Own relpath derives from the `htmlOut` path deps.nim handed us — that
  # guarantees it matches whatever deps.nim told nifmake to track, even when
  # the in-NIF source path is relative and would otherwise bucket to
  # `_external/`. Cross-page link math (dirname / `..` steps) needs this to
  # be consistent with where the file actually lives under the outdir.
  var ctx = RenderCtx(
    currentModule: currentModule,
    currentRelpath: relativePath(htmlOut, outdir, '/'),
    importMap: initTable[string, string](),
    nameToSym: initTable[string, int](),
    projectRoot: projectRoot,
    stdlibRoot: stdlibRoot)

  # Enter (stmts …) and consume any leading (import (kv …)) into the map.
  if n.isTagLit: n = sub(n)
  parseImports(n, ctx)
  buildNameLookup(ctx)

  var b = initHtmlBuilder(format)
  var idx: seq[DocIdxEntry] = @[]
  emitTag(b, "html"):
    emitTag(b, "head"):
      emitVoid(b, "meta")
      emitTag(b, "title"):
        emitText(b, moduleName)
      if format == hofHtml:
        emitTag(b, "style"):
          emitText(b, DefaultCss)
    emitTag(b, "body"):
      emitTag(b, "h1"):
        emitText(b, moduleName)
      emitTag(b, "p"):
        emitTag(b, "small"):
          emitText(b, subtitle)
      if moduleDoc.len > 0:
        case b.format
        of hofHtml:
          emitOpenAttr(b, "div", [("class", "moduledoc")])
          renderMarkdown(b, moduleDoc)
          emitClose(b, "div")
        of hofNif:
          emitTag(b, "moduledoc"):
            renderMarkdown(b, moduleDoc)
      case b.format
      of hofHtml:
        emitTagAttr(b, "ul", [("class", "decls")]):
          renderDecls(b, idx, ctx, n)
      of hofNif:
        emitTag(b, "ul"):
          renderDecls(b, idx, ctx, n)

  writeFile(htmlOut, finalize(b))
  writeDocIdx(docIdxOut, currentModule, moduleName, src, ctx.currentRelpath, idx)

type
  IndexEntry = object
    kind: string
    basename: string
    symid: string
    summary: string
    modid: string
    modname: string
    modRelpath: string

proc takeStrLit(n: var Cursor): string =
  if n.hasMore and n.kind == StrLit:
    result = n.strVal
    inc n
  else:
    result = ""

proc readDocIdx(path: string; entries: var seq[IndexEntry];
                modules: var seq[(string, string, string)]) =
  ## Parse a `.docidx` sidecar emitted by `dagon module`. Tolerant of unknown
  ## fields so newer schemas are read by older `link` steps without crashing.
  ## `modules` collects `(modid, modname, relpath)` triples for the index;
  ## modules with zero entries (synthetic aggregator drivers like
  ## `tests/nimony/stdlib/tall.nim`) are dropped here so they don't pollute
  ## the index.
  if not fileExists(path): return
  var buf = parseFromFile(path)
  var n = beginRead(buf)
  var modid = ""
  var modname = ""
  var modRelpath = ""
  let beforeEntries = entries.len
  n.loopInto:  # (docidx …)
    if not n.isTagLit:
      inc n
    else:
      let tag = globalTags.tags[n.cursorTagId]
      n.into:
        case tag
        of "module":
          modid = takeStrLit(n)
          modname = takeStrLit(n)
          discard takeStrLit(n)        # srcPath (unused by link step today)
          modRelpath = takeStrLit(n)
        of "entry":
          var e = IndexEntry(modid: modid, modname: modname, modRelpath: modRelpath)
          e.kind = takeStrLit(n)
          e.basename = takeStrLit(n)
          e.symid = takeStrLit(n)
          e.summary = takeStrLit(n)
          entries.add e
        else: discard
        while n.hasMore: skip n
  if entries.len > beforeEntries:
    modules.add (modid, modname, modRelpath)

const IndexCss = """
ul.modules { list-style: none; padding: 0; column-count: 3; column-gap: 1.5rem; }
ul.modules > li { padding: .15rem 0; }
ul.index { list-style: none; padding: 0; }
ul.index > li { padding: .25rem 0; border-bottom: 1px dashed #eee; }
.kind { color: #888; font-style: normal; font-size: .85rem; }
.sum  { color: #555; }
"""

proc renderLinkIndex(output: string; idxFiles: openArray[string];
                     format: HtmlOutFormat) =
  var entries: seq[IndexEntry] = @[]
  var modules: seq[(string, string, string)] = @[]
  for f in idxFiles:
    readDocIdx(f, entries, modules)

  entries.sort do (a, b: IndexEntry) -> int:
    let c = cmpIgnoreCase(a.basename, b.basename)
    if c != 0: c else: cmp(a.modid, b.modid)

  modules.sort do (a, b: (string, string, string)) -> int:
    cmpIgnoreCase(a[1], b[1])

  var b = initHtmlBuilder(format)
  emitTag(b, "html"):
    emitTag(b, "head"):
      emitVoid(b, "meta")
      emitTag(b, "title"):
        emitText(b, "Index")
      if format == hofHtml:
        emitTag(b, "style"):
          emitText(b, DefaultCss & IndexCss)
    emitTag(b, "body"):
      emitTag(b, "h1"):
        emitText(b, "Index")
      emitTag(b, "p"):
        emitText(b, $entries.len & " entries across " &
                    $modules.len & " modules")

      emitTag(b, "h2"):
        emitText(b, "Modules")
      case b.format
      of hofHtml:
        emitTagAttr(b, "ul", [("class", "modules")]):
          for m in modules:
            emitTag(b, "li"):
              emitTagAttr(b, "a", [("href", m[2])]):
                emitText(b, m[1])
      of hofNif:
        emitTag(b, "ul"):
          for m in modules:
            emitTag(b, "li"):
              emitTag(b, "a"):
                emitText(b, m[2])
                emitText(b, m[1])

      emitTag(b, "h2"):
        emitText(b, "Symbols")
      case b.format
      of hofHtml:
        emitTagAttr(b, "ul", [("class", "index")]):
          for e in entries:
            emitTag(b, "li"):
              emitTagAttr(b, "a", [
                  ("class", "name"),
                  ("href", e.modRelpath & "#" & urlEscape(e.symid))]):
                emitText(b, e.basename)
              emitText(b, " ")
              emitClass(b, "kind"):
                emitText(b, e.kind)
              emitText(b, " in ")
              emitTagAttr(b, "a", [("href", e.modRelpath)]):
                emitText(b, e.modname)
              if e.summary.len > 0:
                emitText(b, " — ")
                emitClass(b, "sum"):
                  emitText(b, e.summary)
      of hofNif:
        emitTag(b, "ul"):
          for e in entries:
            emitTag(b, "li"):
              emitTag(b, "a"):
                emitText(b, e.modRelpath & "#" & urlEscape(e.symid))
                emitText(b, e.basename)
              emitClass(b, "kind"):
                emitText(b, e.kind)
              emitTag(b, "a"):
                emitText(b, e.modRelpath)
                emitText(b, e.modname)
              if e.summary.len > 0:
                emitClass(b, "sum"):
                  emitText(b, e.summary)

  writeFile(output, finalize(b))

proc handleCmdLine() =
  var action = ""
  var args: seq[string] = @[]
  var format = hofHtml
  var projectRoot = ""
  var stdlibRoot = ""
  var outdir = "htmldocs"
  for kind, key, val in getopt():
    case kind
    of cmdArgument:
      if action.len == 0:
        action = key.normalize
      else:
        args.add key
    of cmdLongOption, cmdShortOption:
      case normalize(key)
      of "help", "h": writeHelp()
      of "version", "v": writeVersion()
      of "format":
        case normalize(val)
        of "html": format = hofHtml
        of "nif":  format = hofNif
        else: quit "invalid value for --format; expected 'html' or 'nif'"
      of "projectroot": projectRoot = val
      of "stdlibroot":  stdlibRoot = val
      of "outdir":      outdir = val
      else: writeHelp()
    of cmdEnd: assert false, "cannot happen"

  if action.len == 0:
    writeHelp()
  case action
  of "m", "module":
    if args.len < 3:
      quit "'module' takes <input.sc.nif> <output.html> <output.docidx>"
    renderModule(args[0], args[1], args[2], format, projectRoot, stdlibRoot, outdir)
  of "link":
    if args.len < 2:
      quit "'link' takes <output.html> <docidx>..."
    renderLinkIndex(args[0], args.toOpenArray(1, args.len - 1), format)
  else:
    quit "Invalid action: " & action

when isMainModule:
  handleCmdLine()
