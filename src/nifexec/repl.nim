#
#           nifexec — the "execute" step of the native backend
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#

## `nifexec repl`: read a declaration, a statement or an expression, run it, repeat.
##
## There is no interpreter and no second way to compile. The input so far is one
## ordinary module. A new input changes its source and is brought into the running
## program by a reload, so everything `reload` can and cannot do holds here, too:
## a proc can be written again, a type whose values may be on the heap cannot change.
##
## * Routines, types, constants and imports become part of the module.
## * `var x = e` and `let x = e` become a global without a value and the statement
##   `x = e`, as module-level code does not run again. So a `let` can be assigned to.
## * Everything else becomes the body of `replStep`, which the program calls once.

import std / [os, osproc, streams, strutils, syncio, terminal]

const
  Done = "\4"   ## printed by the program when it wants the next input
  Prelude = """
{.feature: "assumeSync".}
import std / syncio
type ReplPrintable = concept
  proc `$`(x: Self): string
proc replPrint[T: ReplPrintable](x: T) = echo $x
proc replPrint[T](x: T) = echo "(a value of a type without `$`)"
template replShow(e: untyped) =
  when typeof(e) is void: e
  else: replPrint(e)
"""
  Loop = """
proc replLoop() =
  var line = ""
  while true:
    echo "\4"
    flushFile stdout
    if not readLine(stdin, line): break
    try: replStep()
    except ErrorCode as e: echo "unhandled: ", e
replLoop()
"""
  RoutineWords = ["proc", "func", "iterator", "template", "converter", "method", "macro"]
  ImportWords = ["import", "from", "include"]
  StmtWords = ["if", "when", "while", "for", "case", "try", "block", "discard", "return", "raise",
               "echo", "defer", "static", "break", "continue"]

type
  Entry = object
    key: string           ## an entry with the same key replaces this one
    text: string
  Module = object
    imports, decls: seq[Entry]
    inits: seq[Entry]     ## what gives the globals their values, for a program that starts over
  Repl = object
    dir, nif: string
    m: Module
    p: Process

proc tool(name: string): string = getAppDir() / name

proc put(s: var seq[Entry]; key, text: string) =
  for e in mitems(s):
    if e.key == key:
      e.text = text
      return
  s.add Entry(key: key, text: text)

proc drop(s: var seq[Entry]; key: string) =
  for i in 0 ..< s.len:
    if s[i].key == key:
      s.delete i
      return

proc has(s: seq[Entry]; key: string): bool =
  result = false
  for e in s:
    if e.key == key: return true

iterator topLevel(s: string): (int, char) =
  ## The characters outside of brackets, literals and comments, and the quote that ends a literal.
  var depth = 0
  var i = 0
  while i < s.len:
    case s[i]
    of '(', '[', '{':
      yield (i, s[i])
      inc depth
    of ')', ']', '}':
      dec depth
      yield (i, s[i])
    of '"':
      let long = s.continuesWith("\"\"\"", i)
      i += (if long: 3 else: 1)
      while i < s.len and not (if long: s.continuesWith("\"\"\"", i) else: s[i] == '"'):
        if s[i] == '\\' and not long: inc i
        inc i
      if long: i += 2
      if depth == 0: yield (min(i, s.len - 1), '"')
    of '\'':
      # a character; the quote of `3'u8` is not the start of one
      if i == 0 or s[i-1] notin IdentChars:
        inc i
        if i < s.len and s[i] == '\\': inc i
        while i < s.len and s[i] != '\'': inc i
        if depth == 0: yield (min(i, s.len - 1), '\'')
    of '#':
      while i < s.len and s[i] != '\n': inc i
      continue
    else:
      if depth == 0: yield (i, s[i])
    inc i

proc isOpen(s: string): bool =
  ## Does the first line ask for more lines?
  var depth = 0
  var last = ' '
  for (_, c) in topLevel(s):
    if c in {'(', '[', '{'}: inc depth
    elif c in {')', ']', '}'}: dec depth
    if c notin Whitespace: last = c
  let words = s.splitWhitespace
  result = depth > 0 or last in {':', '='} or s.strip in ["type", "var", "let", "const", "import"] or
           words[0] == "type" and (words[^1] in ["object", "enum", "tuple", "concept"] or " object of " in s)

proc assignment(s: string): int =
  ## Position of the `=` that ends the left side of an assignment or a declaration, or -1.
  const OpChars = {'=', '+', '-', '*', '/', '<', '>', '@', '$', '~', '&', '%', '|', '!', '?', '^', '.', '\\'}
  result = -1
  for (i, c) in topLevel(s):
    if c == '=' and (i + 1 >= s.len or s[i+1] notin OpChars):
      var first = i
      while first > 0 and s[first-1] in OpChars: dec first
      if first == i or s[first ..< i] notin ["=", "!", "<", ">"]: return i

proc firstWord(s: string): string =
  var i = 0
  while i < s.len and s[i] in IdentChars: inc i
  result = s.substr(0, i - 1)

proc routineKey(s: string): string =
  ## Up to the end of the parameters: overloads are different routines.
  result = s.splitLines[0]
  for (i, c) in topLevel(s):
    if c == ')':
      result = s.substr(0, i)
      break
    if c == '=':
      result = s.substr(0, i - 1)
      break
  result = result.splitWhitespace.join(" ")

proc addRoutine(m: var Module; s: string) =
  ## A routine that is written again goes to the end, as it may use what came after its
  ## first version. What came before the end may use it, too: hence the forward declaration.
  let key = routineKey(s)
  let eq = assignment(s)
  if m.decls.has(key) and eq > 0 and firstWord(s) in ["proc", "func"] and '[' notin key.split('(')[0]:
    let header = s.substr(0, eq - 1).strip
    if m.decls.has("forward " & key):
      m.decls.put "forward " & key, header
      m.decls.drop key
    else:
      for e in mitems(m.decls):
        if e.key == key: e = Entry(key: "forward " & key, text: header)
  m.decls.put key, s

proc addVariable(m: var Module; line: string; step: var string): string =
  ## One `a, b: T = e`. Returns what is wrong with it, "" if nothing is.
  let eq = assignment(line)
  let left = (if eq >= 0: line.substr(0, eq - 1) else: line).strip
  var colon = -1
  for (i, c) in topLevel(left):
    if c == ':':
      colon = i
      break
  let names = (if colon >= 0: left.substr(0, colon - 1) else: left).strip
  if names.startsWith("("): return "a tuple cannot be unpacked here yet"
  if eq < 0 and colon < 0: return "a variable needs a type or a value"
  let value = if eq >= 0: line.substr(eq + 1).strip else: ""
  let typ = if colon >= 0: left.substr(colon + 1).strip else: "typeof(" & value & ")"
  for n in names.split(','):
    let name = n.strip(chars = Whitespace + {'*'})
    m.decls.put "var " & name, "var " & name & " {.noinit.}: " & typ
    let init = name & " = " & (if eq >= 0: value else: "default(typeof(" & name & "))")
    m.inits.put name, init
    step.add init & "\n"
  result = ""

proc addSection(m: var Module; s: string; step: var string): string =
  ## `var` and `let`, on one line or as a block.
  result = ""
  let body = s.substr(firstWord(s).len)
  if body.splitLines[0].strip.len > 0: return addVariable(m, body.strip, step)
  let lines = body.strip(chars = {'\n'}).dedent.splitLines
  var item = ""
  for i in 0 .. lines.len:
    if i == lines.len or (lines[i].len > 0 and lines[i][0] notin Whitespace):
      if item.strip.len > 0:
        result = addVariable(m, item.strip, step)
        if result.len > 0: return
      item = ""
    if i < lines.len: item.add lines[i] & "\n"

proc source(m: Module; step: string): string =
  result = ""
  result.add Prelude
  for e in m.imports: result.add e.text & "\n"
  for e in m.decls: result.add e.text & "\n"
  result.add "proc replStep() {.raises, noinline.} =\n" &
             indent(if step.strip.len > 0: step.strip(leading = false) else: "discard", 2) & "\n"
  result.add Loop

proc buildCmd(r: Repl): string =
  quoteShellCommand([tool"nimony", "n", "--opt:none", "--noLinking", "--nimcache:" & r.dir / "nimcache",
                     r.dir / "repl.nim"])

proc errors(o: string): string =
  ## What the compiler says about the input, without how it was called.
  result = ""
  for line in o.splitLines:
    if line == "the build failed, the program runs on unchanged": continue
    if line.startsWith("nifmake:") or line.startsWith("FAILURE"): break
    let at = line.find(") ")
    if line.strip.len > 0 and "Trace: " notin line:
      result.add (if "repl.nim(" in line and at > 0: line.substr(at + 2) else: line) & "\n"
  if result.len == 0: result = o

proc launch(r: var Repl): (int, string) =
  let (o, code) = execCmdEx(r.buildCmd)
  if code != 0: return (1, o)
  for f in walkFiles(r.dir / "nimcache" / "n" / "*" / "*.asm.nif"):
    if f.extractFilename == f.parentDir.extractFilename & ".asm.nif": r.nif = f
  r.p = startProcess(tool"nifexec", args = ["run", "--build:" & r.buildCmd, r.nif],
                     options = {poStdErrToStdOut})
  result = (0, "")

proc waitForProgram(r: var Repl): bool =
  ## Show what the program prints until it is done. False: it ended.
  var line = ""
  while r.p.outputStream.readLine(line):
    let last = line.endsWith(Done)
    if last: line.setLen line.len - Done.len
    if line.len > 0 or not last: echo line
    if last: return true
  let code = r.p.waitForExit
  r.p.close
  r.p = nil
  echo "the program ended with exit code ", code, "; the next input starts it again, with the variables at their first values"
  result = false

proc run(r: var Repl; m: Module; step: string): tuple[code: int, answer: string] =
  ## Bring the program up to date and let it do `step`. `r.m` becomes `m` only if that worked.
  let first = r.p == nil
  var all = step
  if first:
    all = ""
    for e in m.inits:
      if (e.text & "\n") notin step: all.add e.text & "\n"
    all.add step
  writeFile r.dir / "repl.nim", source(m, all)
  if first:
    result = launch(r)
    if result.code == 0 and not waitForProgram(r): return (2, "")
  else:
    let (o, code) = execCmdEx(quoteShellCommand([tool"nifexec", "reload", r.nif]))
    result = (code, o)
  if result.code != 0: return
  if all.len > 0:
    r.p.inputStream.write "\n"
    r.p.inputStream.flush
    if not waitForProgram(r): return (2, "")
  r.m = m

proc eval(r: var Repl; input: string) =
  let s = input.strip(leading = false)
  let word = firstWord(s)
  var m = r.m
  var step = ""
  var shown = ""       # why it cannot be shown
  if word in RoutineWords: addRoutine m, s
  elif word in ImportWords: m.imports.put s, s
  elif word in ["type", "const"]:
    m.decls.put word & " " & firstWord(s.substr(word.len).strip), s
  elif word in ["var", "let"]:
    let wrong = addSection(m, s, step)
    if wrong.len > 0:
      echo wrong
      return
  else:
    step = s
    if word notin StmtWords and '\n' notin s and assignment(s) < 0:
      # An expression is shown. Whether it is one, the compiler knows best.
      let (code, answer) = run(r, m, "replShow(" & s & ")")
      if code != 1:
        if code == 3: stdout.write answer
        return
      shown = answer
  let (code, answer) = run(r, m, step)
  case code
  of 0, 2: discard
  of 3: stdout.write answer
  else: stdout.write errors(if shown.len > 0: shown else: answer)

proc repl*() =
  var r = Repl(dir: getTempDir() / "nimony-repl-" & $getCurrentProcessId())
  createDir r.dir
  let interactive = isatty(stdin)
  if interactive: echo "Nimony. An empty line ends a block. :source shows the module, :quit ends."
  var line = ""
  while true:
    if interactive: stdout.write ">>> "
    flushFile stdout
    if not readLine(stdin, line): break
    if line.strip.len == 0: continue
    case line.strip
    of ":quit", ":q": break
    of ":source":
      stdout.write source(r.m, "")
      continue
    else: discard
    var input = line
    if isOpen(line):
      while true:
        if interactive: stdout.write "... "
        flushFile stdout
        if not readLine(stdin, line) or line.strip.len == 0: break
        input.add "\n" & line
    eval r, input
  if r.p != nil:
    r.p.inputStream.close      # the program's loop ends with its input
    discard r.p.waitForExit
    r.p.close
  removeDir r.dir
