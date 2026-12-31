#       Dagon
# (c) Copyright 2026 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

## Minimal streaming Markdown renderer for Nimony doc comments. Produces
## htmlbuilder events directly — no AST, no intermediate string buffer —
## so the same parse drives either HTML or NIF output.
##
## Subset:
##   - headers `# … `, `## … `, `### … `
##   - titles underlined with `===` or `---`
##   - paragraphs (blank-line separated)
##   - bullet lists (`- ` or `* `), nested by indentation; indented lines
##     continue a bullet
##   - fenced code blocks (` ```lang ` … ` ``` `), possibly indented —
##     highlighted via highlite
##   - pipe tables and reST simple tables (`===  ===`)
##   - inline `**bold**`, `*italic*`, `` `code` ``, `[text](url)`

import std / strutils
import ".." / lib / htmlbuilder
import codehl

# ---- inline ---------------------------------------------------------------

proc renderInline*(b: var HtmlBuilder; s: string)

proc findClose(s: string; start: int; ch: char): int =
  ## Returns index of the closing `ch` at or after `start`, or -1.
  var i = start
  while i < s.len:
    if s[i] == ch: return i
    inc i
  -1

proc findCloseTwo(s: string; start: int; ch: char): int =
  ## Returns index of the first `ch` followed by another `ch`, at or after
  ## `start`. Used for `**bold**` close detection. -1 if not found.
  var i = start
  while i + 1 < s.len:
    if s[i] == ch and s[i+1] == ch: return i
    inc i
  -1

proc flushPending(b: var HtmlBuilder; pending: var string) =
  if pending.len > 0:
    emitText(b, pending)
    pending.setLen 0

proc parseRstInlineLink(s: string; start: int): tuple[ok: bool, text, url: string, nextPos: int] =
  ## Parses reST-style inline links: `text <url>`_
  ## Returns ok=false if `start` does not begin a valid link.
  result = (false, "", "", start)
  if start < 0 or start >= s.len or s[start] != '`':
    return
  let close = findClose(s, start + 1, '`')
  if close < 0 or close + 1 >= s.len or s[close + 1] != '_':
    return
  let payload = s[start + 1 ..< close]
  let lt = payload.rfind(" <")
  if lt <= 0 or not payload.endsWith(">"):
    return
  let txt = payload[0 ..< lt].strip()
  let url = payload[lt + 2 ..< payload.len - 1].strip()
  if txt.len == 0 or url.len == 0:
    return
  result = (true, txt, url, close + 2)

proc renderInline*(b: var HtmlBuilder; s: string) =
  var i = 0
  var pending = ""
  while i < s.len:
    let c = s[i]
    case c
    of '`':
      flushPending(b, pending)
      let rst = parseRstInlineLink(s, i)
      if rst.ok:
        emitTagAttr(b, "a", [("href", rst.url)]):
          renderInline(b, rst.text)
        i = rst.nextPos
      else:
        let close = findClose(s, i + 1, '`')
        if close >= 0:
          emitTag(b, "code"):
            emitText(b, s[i+1 ..< close])
          i = close + 1
        else:
          pending.add c
          inc i
    of '*', '_':
      flushPending(b, pending)
      if i + 1 < s.len and s[i+1] == c:
        # **bold** / __bold__
        let close = findCloseTwo(s, i + 2, c)
        if close >= 0:
          emitTag(b, "strong"):
            renderInline(b, s[i+2 ..< close])
          i = close + 2
        else:
          pending.add c
          inc i
      else:
        let close = findClose(s, i + 1, c)
        if close >= 0:
          emitTag(b, "em"):
            renderInline(b, s[i+1 ..< close])
          i = close + 1
        else:
          pending.add c
          inc i
    of '[':
      flushPending(b, pending)
      let textEnd = findClose(s, i + 1, ']')
      if textEnd >= 0 and textEnd + 1 < s.len and s[textEnd+1] == '(':
        let urlEnd = findClose(s, textEnd + 2, ')')
        if urlEnd >= 0:
          let text = s[i+1 ..< textEnd]
          let url = s[textEnd+2 ..< urlEnd]
          emitTagAttr(b, "a", [("href", url)]):
            renderInline(b, text)
          i = urlEnd + 1
        else:
          pending.add c
          inc i
      else:
        pending.add c
        inc i
    else:
      pending.add c
      inc i
  flushPending(b, pending)

# ---- block ----------------------------------------------------------------

proc indentation(s: string): int =
  result = 0
  while result < s.len and s[result] == ' ': inc result

proc isFence(s: string): bool {.inline.} =
  s.continuesWith("```", indentation(s))

proc isBullet(s: string): bool {.inline.} =
  let start = indentation(s)
  s.continuesWith("- ", start) or s.continuesWith("* ", start)

proc isHeader(s: string): bool {.inline.} = s.startsWith("#")

proc startsBlock(s: string): bool =
  ## Whether `s` ends the paragraph or the bullet above it.
  isFence(s) or isHeader(s) or isBullet(s) or s.startsWith("|")

proc isUnderline(s: string): bool =
  ## The `=====` or `-----` below a title.
  s.len >= 3 and s[0] in {'=', '-'} and allCharsInSet(s, {s[0]})

proc isTableSeparator(s: string): bool =
  ## A markdown table separator looks like `|---|---|` or `|:--|--:|`. We
  ## demand at least one `-` and only `|`, `-`, `:`, ` `.
  if s.len < 3: return false
  var sawDash = false
  for c in s:
    case c
    of '|', '-', ':', ' ': discard
    else: return false
    if c == '-': sawDash = true
  result = sawDash

proc splitRow(s: string): seq[string] =
  ## Split a `| a | b | c |` row into trimmed cells. Leading/trailing `|`
  ## are tolerated (and stripped).
  result = @[]
  var line = s
  if line.startsWith("|"): line = line[1 .. ^1]
  if line.endsWith("|"):   line = line[0 ..< line.len - 1]
  for part in line.split('|'):
    result.add part.strip()

proc renderRow(b: var HtmlBuilder; cells: seq[string]; tag: string) =
  emitTag(b, "tr"):
    for cell in cells:
      emitTag(b, tag):
        renderInline(b, cell)

proc isRstBorder(s: string): bool =
  ## A border of a reST simple table: a run of `=` per column, `===  ===`.
  s.startsWith("==") and s.contains(" =") and allCharsInSet(s, {'=', ' '})

proc columnStarts(border: string): seq[int] =
  result = @[]
  for i in 0 ..< border.len:
    if border[i] == '=' and (i == 0 or border[i-1] == ' '):
      result.add i

proc splitRstRow(s: string; starts: seq[int]): seq[string] =
  ## Cut `s` into trimmed cells where the columns start. A word that begins
  ## left of its column is not cut in two: it belongs to that column.
  result = @[]
  var first = 0
  for k in 1 ..< starts.len:
    var last = min(starts[k], s.len)
    while last > first and last < s.len and s[last-1] != ' ': dec last
    result.add s[first ..< last].strip()
    first = last
  result.add s[first ..< s.len].strip()

proc renderRstTable(b: var HtmlBuilder; lines: seq[string]; i: var int) =
  ## Render the reST simple table whose top border is `lines[i]`. The rows
  ## above a border that is not the last one are the header.
  let starts = columnStarts(lines[i])
  inc i
  var header: seq[seq[string]] = @[]
  var rows: seq[seq[string]] = @[]
  while i < lines.len and lines[i].len > 0:
    if isRstBorder(lines[i]):
      if i + 1 < lines.len and lines[i+1].len > 0:
        header.add rows
        rows.setLen 0
    else:
      let cells = splitRstRow(lines[i], starts)
      if cells[0].len == 0 and rows.len > 0:
        # a blank first column continues the row above
        for k in 1 ..< cells.len:
          if cells[k].len > 0:
            rows[^1][k].add ' '
            rows[^1][k].add cells[k]
      else:
        rows.add cells
    inc i
  emitTag(b, "table"):
    if header.len > 0:
      emitTag(b, "thead"):
        for row in header: renderRow(b, row, "th")
    emitTag(b, "tbody"):
      for row in rows: renderRow(b, row, "td")

proc renderList(b: var HtmlBuilder; lines: seq[string]; i: var int) =
  ## Render the bullets that are indented like `lines[i]`. Deeper bullets
  ## form a list inside the item above them.
  let indent = indentation(lines[i])
  emitTag(b, "ul"):
    while i < lines.len and isBullet(lines[i]) and indentation(lines[i]) == indent:
      var item = lines[i][indent+2 .. ^1]
      inc i
      while i < lines.len and indentation(lines[i]) > indent and not startsBlock(lines[i]):
        item.add ' '
        item.add lines[i].strip()
        inc i
      emitTag(b, "li"):
        renderInline(b, item)
        while i < lines.len and isBullet(lines[i]) and indentation(lines[i]) > indent:
          renderList(b, lines, i)

proc renderCodeBlock(b: var HtmlBuilder; lines: seq[string]; i: var int) =
  ## Render the block whose opening fence is `lines[i]`. The fence's
  ## indentation is not part of the code.
  let indent = indentation(lines[i])
  let lang = lines[i][indent+3 .. ^1].strip()
  inc i
  var code = ""
  let codeStart = i
  while i < lines.len and not isFence(lines[i]):
    if i > codeStart: code.add '\n'
    code.add lines[i].substr(min(indent, indentation(lines[i])))
    inc i
  if i < lines.len: inc i  # consume closing fence
  renderCode(b, lang, code)

proc renderHeader(b: var HtmlBuilder; line: string) =
  var level = 0
  while level < line.len and line[level] == '#': inc level
  if level > 6: level = 6
  let title =
    if level < line.len and line[level] == ' ': line[level+1 .. ^1].strip()
    else: line[level .. ^1].strip()
  emitTag(b, "h" & $level):
    renderInline(b, title)

proc renderMarkdown*(b: var HtmlBuilder; src: string) =
  ## Parse `src` as Markdown and stream the result into `b`. Stateless across
  ## calls — re-entrant.
  if src.len == 0: return
  let lines = src.splitLines()
  var i = 0
  while i < lines.len:
    let ln = lines[i]
    if ln.len == 0:
      inc i
      continue
    if isFence(ln):
      renderCodeBlock(b, lines, i)
    elif isHeader(ln):
      renderHeader(b, ln)
      inc i
    elif isBullet(ln):
      renderList(b, lines, i)
    elif isRstBorder(ln):
      renderRstTable(b, lines, i)
    elif i + 1 < lines.len and isUnderline(lines[i+1]):
      # the page's `<h1>` is the module name
      emitTag(b, if lines[i+1][0] == '=': "h2" else: "h3"):
        renderInline(b, ln.strip())
      inc i, 2
    elif ln.startsWith("|") and i + 1 < lines.len and isTableSeparator(lines[i+1]):
      let header = splitRow(ln)
      inc i  # past header
      inc i  # past separator
      emitTag(b, "table"):
        emitTag(b, "thead"):
          renderRow(b, header, "th")
        emitTag(b, "tbody"):
          while i < lines.len and lines[i].startsWith("|"):
            renderRow(b, splitRow(lines[i]), "td")
            inc i
    else:
      # paragraph: gather contiguous non-blank, non-block-start lines
      var para = ln
      inc i
      while i < lines.len and lines[i].len > 0 and not startsBlock(lines[i]):
        para.add ' '
        para.add lines[i]
        inc i
      emitTag(b, "p"):
        renderInline(b, para)
