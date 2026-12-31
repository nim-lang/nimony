#       Nif library
# (c) Copyright 2025 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

## Provides utility functions for the new "args configuration system".

import std/[os, strutils, syncio, parseopt]
import nifreader, stringviews
when defined(nimony):
  {.feature: "lenientnils".}

func parseCmdArg(c: string; i: int; a: var string): int =
  # eat all delimiting whitespace
  var i = i
  while i < c.len and c[i] in {' ', '\t', '\l', '\r'}: inc(i)
  if i >= c.len: return i
  case c[i]
  of '\'', '\"':
    let delim = c[i]
    inc(i) # skip ' or "
    while i < c.len and c[i] != delim:
      add a, c[i]
      inc(i)
    if i < c.len: inc(i)
  else:
    while i < c.len and c[i] > ' ':
      add(a, c[i])
      inc(i)
  result = i

func extractArgsKey*(command: string): string =
  ## Extract the key from a command line option.
  ##
  ## Examples:
  ## - `/usr/bin/gcc` → `gcc`
  ## - `/usr/bin/arm-linux-gnueabihf-gcc` → `arm-linux-gnueabihf-gcc`
  ## - `/usr/bin/x86_64-w64-mingw32-gcc.exe -Wall` → `x86_64-w64-mingw32-gcc`
  ## - `/usr/local/bin/clang` → `clang`
  result = ""
  discard parseCmdArg(command, 0, result)
  var i = 0
  var start = 0
  while i < result.len:
    case result[i]
    of '/', '\\': start = i + 1
    of '.': break
    else: discard
    inc i
  result = result.substr(start, i-1)

proc findArgs*(baseDir: string; argsFileName: string): string =
  result = (try: expandFilename(baseDir) except: baseDir) / argsFileName
  # This particular algorithm works both with Windows (C:\\) and Unix paths and does not
  # allocate memory in its loop (except for whatever allocations `fileExists` does).
  while true:
    #echo "looking for ", result
    if fileExists(result): return result
    # as long as there is a `/path_section/` in result, remove that section
    # and continue:
    var last = result.len-1
    while last > 0 and result[last] notin {'/', '\\'}:
      dec last
    var first = last-1
    while first >= 0 and result[first] notin {'/', '\\'}:
      dec first
    if first < 0: break
    inc first # don't delete the '/'
    # this way we don't allocate at all here:
    delete result, first..last
  return "" # not found

type
  ArgsRow* = object ## `(tag value*)`: what a line of an `.args` file says
    tag*: string
    values*: seq[string]
    line*: int ## 1-based

  ArgsParser = object
    r: Reader
    tok: ExpandedToken
    line: int
    filename: string
    error: string ## the first error; parsing stops there

const
  Whitespace = {' ', '\t', '\n', '\r'}
  UpperHex = {'0'..'9', 'A'..'F'}

func argsError*(filename: string; line: int; msg: string): string =
  result = filename & "(" & $line & ") Error: " & msg

proc fail(p: var ArgsParser; msg: string) =
  if p.error.len == 0:
    p.error = argsError(p.filename, p.line, msg)

proc advance(p: var ArgsParser) = next p.r, p.tok

func hasValidEscapes(s: string): bool =
  ## `nifreader` decodes an invalid escape to garbage. These files are written
  ## by hand, so `"C:\Program Files"` has to be an error instead.
  result = true
  var i = 0
  while i < s.len and result:
    if s[i] == '\\':
      if i+1 < s.len and s[i+1] in {'n', 't', 'r', '|', '^'}:
        inc i, 2
      elif i+2 < s.len and s[i+1] in UpperHex and s[i+2] in UpperHex:
        inc i, 3
      else:
        result = false
    else:
      inc i

proc parseValue(p: var ArgsParser; values: var seq[string]) =
  ## Appends the value at `p.tok`.
  const QuoteIt = "; put the value in double quotes"
  if p.tok.tk notin {StringLit, Ident, Symbol, IntLit, UIntLit, FloatLit}:
    p.fail "invalid value" & QuoteIt
  else:
    let raw = $p.tok.data
    # `parseRows` ends the line with a newline, so there is a next character
    # unless a string literal is not closed, and that one contains the newline.
    if raw.contains('\n'):
      p.fail "string literal is not closed"
    else:
      var after = p.tok.data[raw.len]
      # an unquoted string cannot be followed by a quote: it would contain it
      let quoted = p.tok.tk == StringLit and after == '"'
      if quoted: after = p.tok.data[raw.len+1]
      if after notin Whitespace + {')'}:
        # `a~b`, `a@b`, `a#b`: a NIF suffix, which would be dropped
        p.fail "unexpected '" & $after & "' after: " & raw & QuoteIt
      elif not quoted:
        if raw.contains('\\'): p.fail "unexpected '\\' in: " & raw & QuoteIt
        else: values.add raw
      elif not hasValidEscapes(raw):
        p.fail "invalid escape in: \"" & raw & "\"; a backslash is written as \\|"
      else:
        values.add decodeStr(p.r, p.tok)

proc parseNode(p: var ArgsParser; rows: var seq[ArgsRow]) =
  ## Parses `(tag value*)`; `p.tok` is at the tag.
  var row = ArgsRow(tag: $p.tok.data, values: @[], line: p.line)
  if row.tag.len == 0 or p.tok.data[row.tag.len] notin Whitespace + {')'}:
    p.fail "invalid name: " & row.tag
  else:
    advance p
    while p.error.len == 0 and p.tok.tk notin {ParRi, EofToken}:
      parseValue p, row.values
      if p.error.len == 0: advance p
    if p.error.len == 0:
      if p.tok.tk == EofToken: p.fail "missing ')' for: " & row.tag
      else: rows.add row

proc parseLine(p: var ArgsParser; rows: var seq[ArgsRow]) =
  advance p
  if p.tok.tk == ParLe:
    parseNode p, rows
    if p.error.len == 0:
      advance p
      if p.tok.tk != EofToken: p.fail "unexpected text at the end of the line"
  elif p.tok.tk == EofToken or
      (p.tok.tk == UnknownToken and p.tok.data.startsWith("#")):
    discard "an empty line or a comment"
  elif p.tok.tk == UnknownToken and p.tok.data.startsWith("-"):
    p.fail "command line syntax is not supported here; write `define foo` " &
      "in `nimony.args` and `args \"-flag\"` in the file of a tool"
  else:
    p.fail "expected a name at the start of the line"

proc parseRows(content, filename: string; rows: var seq[ArgsRow]): string =
  ## Returns the error message, or "" if there was no error.
  # One reader per line: a string or `#comment#` that is not closed then ends
  # with its line, and errors have the right line number.
  result = ""
  var line = 0
  for text in splitLines(content):
    inc line
    if result.len == 0:
      var p = ArgsParser(r: openFromBuffer(text & "\n", "", lineBased = true),
                         line: line, filename: filename)
      parseLine p, rows
      result = p.error

proc readArgsFile*(argsFile: string): seq[ArgsRow] =
  ## Reads an `.args` file, which is line-based NIF. What the tags mean is up to
  ## the caller. An empty `argsFile` stands for a file that was not found.
  result = @[]
  if argsFile.len > 0:
    let content = try: readFile(argsFile) except: quit("cannot read: " & argsFile)
    let error = parseRows(content, argsFile, result)
    if error.len > 0: quit error

proc processToolArgsFile*(argsFile: string; args: var seq[string]) =
  ## Appends the arguments a `$tool.args` file has for its tool. They are in the
  ## tool's own syntax, so there is a single tag: `args "-Wall" "-mavx2"`.
  for row in readArgsFile(argsFile):
    if row.tag != "args":
      quit argsError(argsFile, row.line, "expected `args \"-flag\" ...` but got: " & row.tag)
    for v in row.values: args.add v

proc processPathsFile*(pathsFile: string; paths: var seq[string]) =
  if pathsFile.len == 0: return
  let dir = pathsFile.splitFile.dir
  let expanded = try: expandFilename(dir) except: dir
  for line in lines(pathsFile):
    if line.len == 0 or line.startsWith("#"):
      discard "ignore comment"
    elif isAbsolute(line):
      paths.add(line)
    else:
      paths.add(expanded / line)

proc determineBaseDir*(mainFileAt = 1): string =
  # `mainFileAt` is the number of command line arguments to skip before
  # the base directory can be extracted from a file name. It defaults to 1
  # because the syntax is `nimony c myproject/main.nim`.
  var cmd = mainFileAt
  for kind, key, val in getopt():
    case kind
    of cmdArgument:
      if cmd == 0:
        let dir = key.splitFile.dir
        return (if dir.len > 0: dir else: ".")
      dec cmd
    else: discard
  return ""

func extractCCKey*(val: string): string =
  result = extractArgsKey val
  var dash = result.len-1
  while dash >= 0 and result[dash] != '-': dec dash
  if dash >= 0:
    result = result.substr(dash+1)

when isMainModule:
  import std/assertions
  assert extractArgsKey("gcc") == "gcc"
  assert extractArgsKey("/usr/bin/gcc") == "gcc"
  assert extractArgsKey("/usr/bin/arm-linux-gnueabihf-gcc") == "arm-linux-gnueabihf-gcc"
  assert extractArgsKey("/usr/bin/x86_64-w64-mingw32-gcc.exe -Wall") == "x86_64-w64-mingw32-gcc"
  assert extractArgsKey("/usr/local/bin/clang") == "clang"
  assert extractArgsKey("/usr/bin/x86_64-w64-mingw32-gcc.exe -Wall") == "x86_64-w64-mingw32-gcc"
  assert extractArgsKey("/usr/local/bin/clang") == "clang"

  assert extractArgsKey("'C:\\Program Files\\gcc\\bin\\gcc.exe' -Wall") == "gcc"

  proc parsed(content: string): seq[string] =
    ## one entry per row: the tag and the values, separated by `|`
    result = @[]
    var rows: seq[ArgsRow] = @[]
    let error = parseRows(content, "x.args", rows)
    assert error == "", error
    for row in rows:
      var s = row.tag
      for v in row.values: s.add "|" & v
      result.add s

  proc rejected(content: string; line: int; msg: string) =
    var rows: seq[ArgsRow] = @[]
    let error = parseRows(content, "x.args", rows)
    assert error.startsWith("x.args(" & $line & ") Error: "), error
    assert error.contains(msg), error

  assert parsed("").len == 0
  assert parsed("# (a \"comment\n\n  \t\n  # indented\r\n").len == 0
  assert parsed("define danger\r\n  define my.key 7 \t\ncompat\nbits 32\nmm rt/gc\nmm $RT/gc\n" &
                "define a 10\ncc /usr/bin/gcc\n(define x)\ndefine a \"a b\"") ==
    @["define|danger", "define|my.key|7", "compat", "bits|32", "mm|rt/gc", "mm|$RT/gc",
      "define|a|10", "cc|/usr/bin/gcc", "define|x", "define|a|a b"]
  assert parsed("args \"-Wno-#warnings\" \"-I\" \"C:\\|a b\"\nargs \"\" foo.o\nargs") ==
    @["args|-Wno-#warnings|-I|C:\\a b", "args||foo.o", "args"]

  rejected "# old\n--define:danger", 2, "write `define foo`"
  rejected "args -Wall", 1, "double quotes"
  rejected "\nmm ../rt/gc", 2, "double quotes"
  rejected "out a~b", 1, "unexpected '~'"
  rejected "out a#b#", 1, "unexpected '#'"
  rejected "cc C:\\gcc", 1, "double quotes"
  rejected "cc \"C:\\Program Files\\gcc\"\n", 1, "invalid escape"
  rejected "define x\ndefine \"abc\ndefine y\n", 2, "not closed"
  rejected "define \"abc", 1, "not closed"
  rejected "(define x\n", 1, "missing ')'"
  rejected "define x)\n", 1, "end of the line"
  rejected "define (x)", 1, "invalid value"
  rejected "define# x", 1, "invalid name"

  echo findArgs(".", "gcc.args")

  echo findArgs("C:/some/path/here/", "gcc.args")

  echo findArgs("////some/path/here/", "gcc.args")
