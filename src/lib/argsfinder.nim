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
  ArgsFileKind* = enum
    OptionArgs ## `nimony.args`: a line is `option` or `option value`
    ToolArgs   ## `$cc.args`, `$cc.linker.args`: a line is `args "flag" ...`

  ArgsParser = object
    r: Reader
    tok: ExpandedToken
    line: int ## 1-based
    filename: string
    error: string ## the first error; parsing stops there

const
  Whitespace = {' ', '\t', '\n', '\r'}
  UpperHex = {'0'..'9', 'A'..'F'}

proc fail(p: var ArgsParser; msg: string) =
  if p.error.len == 0:
    p.error = p.filename & "(" & $p.line & ") Error: " & msg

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

proc parseValue(p: var ArgsParser; args: var seq[string]; prefix: string) =
  ## Appends `prefix` and the value at `p.tok` as one argument.
  const QuoteIt = "; put the value in double quotes"
  if p.tok.tk notin {StringLit, Ident, Symbol, IntLit, UIntLit, FloatLit}:
    p.fail "invalid value" & QuoteIt
  else:
    let raw = $p.tok.data
    # `parseArgs` ends the line with a newline, so there is a next character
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
        else: args.add prefix & raw
      elif not hasValidEscapes(raw):
        p.fail "invalid escape in: \"" & raw & "\"; a backslash is written as \\|"
      else:
        args.add prefix & decodeStr(p.r, p.tok)

proc parseNode(p: var ArgsParser; args: var seq[string]; kind: ArgsFileKind) =
  ## Parses `(tag value*)`; `p.tok` is at the tag.
  let tag = $p.tok.data
  if tag.len == 0 or p.tok.data[tag.len] notin Whitespace + {')'}:
    p.fail "invalid name: " & tag
  elif kind == ToolArgs and tag != "args":
    p.fail "expected `args \"flag\" ...` but got: " & tag
  else:
    var values = 0
    advance p
    while p.error.len == 0 and p.tok.tk notin {ParRi, EofToken}:
      if kind == ToolArgs:
        parseValue p, args, ""
      elif values == 0:
        parseValue p, args, "--" & tag & ":"
      else:
        p.fail "`" & tag & "` takes a single value; put it in double quotes if it contains spaces"
      inc values
      if p.error.len == 0: advance p
    if p.error.len == 0:
      if p.tok.tk == EofToken:
        p.fail "missing ')' for: " & tag
      elif values == 0 and kind == OptionArgs:
        args.add "--" & tag

proc parseLine(p: var ArgsParser; args: var seq[string]; kind: ArgsFileKind) =
  advance p
  if p.tok.tk == ParLe:
    parseNode p, args, kind
    if p.error.len == 0:
      advance p
      if p.tok.tk != EofToken: p.fail "unexpected text at the end of the line"
  elif p.tok.tk == EofToken or
      (p.tok.tk == UnknownToken and p.tok.data.startsWith("#")):
    discard "an empty line or a comment"
  elif p.tok.tk == UnknownToken and p.tok.data.startsWith("-"):
    p.fail(
      if kind == OptionArgs:
        "command line syntax is not supported here; write `define foo` instead of `--define:foo`"
      else:
        "command line syntax is not supported here; write `args \"-flag\"` instead of `-flag`")
  else:
    p.fail "expected a name at the start of the line"

proc parseArgs(content, filename: string; kind: ArgsFileKind;
               args: var seq[string]): string =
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
      parseLine p, args, kind
      result = p.error

proc processArgsFile*(argsFile: string; args: var seq[string]; kind: ArgsFileKind) =
  ## Reads an `.args` file, which is line-based NIF, and appends what it says
  ## as command line arguments, one entry each.
  if argsFile.len == 0: return
  let content = try: readFile(argsFile) except: quit("cannot read: " & argsFile)
  let error = parseArgs(content, argsFile, kind, args)
  if error.len > 0: quit error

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

  proc parsed(content: string; kind: ArgsFileKind): seq[string] =
    result = @[]
    let error = parseArgs(content, "x.args", kind, result)
    assert error == "", error

  proc rejected(content: string; kind: ArgsFileKind; line: int; msg: string) =
    var args: seq[string] = @[]
    let error = parseArgs(content, "x.args", kind, args)
    assert error.startsWith("x.args(" & $line & ") Error: "), error
    assert error.contains(msg), error

  assert parsed("", OptionArgs).len == 0
  assert parsed("# (a \"comment\n\n  \t\n  # indented\r\n", OptionArgs).len == 0
  assert parsed("define danger\r\n  define my.key=7 \t\ncompat\nbits 32\nmm rt/gc\nmm $RT/gc\n" &
                "define a:10\ncc /usr/bin/gcc\n(define x)\ndefine \"a b\"", OptionArgs) ==
    @["--define:danger", "--define:my.key=7", "--compat", "--bits:32", "--mm:rt/gc",
      "--mm:$RT/gc", "--define:a:10", "--cc:/usr/bin/gcc", "--define:x", "--define:a b"]
  assert parsed("args \"-Wno-#warnings\" \"-I\" \"C:\\|a b\"\nargs \"\" foo.o\nargs", ToolArgs) ==
    @["-Wno-#warnings", "-I", "C:\\a b", "", "foo.o"]

  rejected "# old\n--define:danger", OptionArgs, 2, "write `define foo`"
  rejected "-Wall", ToolArgs, 1, "write `args \"-flag\"`"
  rejected "args -Wall", ToolArgs, 1, "double quotes"
  rejected "cflags \"-Wall\"", ToolArgs, 1, "expected `args"
  rejected "\nmm ../rt/gc", OptionArgs, 2, "double quotes"
  rejected "define a b", OptionArgs, 1, "single value"
  rejected "out a~b", OptionArgs, 1, "unexpected '~'"
  rejected "out a#b#", OptionArgs, 1, "unexpected '#'"
  rejected "cc C:\\gcc", OptionArgs, 1, "double quotes"
  rejected "cc \"C:\\Program Files\\gcc\"\n", OptionArgs, 1, "invalid escape"
  rejected "define x\ndefine \"abc\ndefine y\n", OptionArgs, 2, "not closed"
  rejected "define \"abc", OptionArgs, 1, "not closed"
  rejected "(define x\n", OptionArgs, 1, "missing ')'"
  rejected "define x)\n", OptionArgs, 1, "end of the line"
  rejected "define (x)", OptionArgs, 1, "invalid value"
  rejected "define# x", OptionArgs, 1, "invalid name"

  echo findArgs(".", "gcc.args")

  echo findArgs("C:/some/path/here/", "gcc.args")

  echo findArgs("////some/path/here/", "gcc.args")
