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
## program by a reload.
##
## * Routines, types, constants and imports become part of the module.
## * `var x = e` and `let x = e` become a global without a value and the statement
##   `x = e`, as module-level code does not run again. What stands for a `let` is the
##   result of `replLet`, so the compiler rejects an assignment to it.
## * A type that is declared again is a new type. A reload cannot convert what is on the
##   heap, but here all values belong to variables whose types are known: new variables
##   get what `replMove` makes of the old ones, see `replvars`.
## * Everything else becomes the body of `replStep`, which the program calls once.

import std / [os, osproc, sets, streams, strutils, syncio, tables, terminal]
import replvars, interrupt, ctrlc
when not defined(windows): import std / posix

const
  Done = "\4"   ## printed by the program when it wants the next input
  Interrupted = "\5" ## printed by the program when it was made to give up an input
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
proc replLet[T](x: T): lent T {.inline.} = x
"""
  Loop = """
var replIsBusy = false
proc replLoop() {.noinline.} =
  if replIsBusy: echo "\5"
  var line = ""
  while true:
    echo "\4"
    flushFile stdout
    replIsBusy = false
    if not readLine(stdin, line): break
    replIsBusy = true
    try: replStep()
    except ErrorCode as e: echo "unhandled: ", e
  quit 0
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
  Variable = object
    name, id: string      ## `id`: what the global is called
    typ: string
    isKnown: bool         ## `typ` is a type, not `typeof(e)`
    isLet: bool
    isOld: bool           ## its name belongs to a newer one, but a first value mentions it
  Module = object
    imports, decls: seq[Entry]
    types: seq[TypeDecl]
    vars: seq[Variable]
    inits: seq[Entry]     ## what gives the globals their values, for a program that starts over
  Repl = object
    dir, nif: string
    m: Module
    p: Process
    hasRun: bool

var versions = 0          ## A failed input may have left something of its version in the program.

var program = 0           ## the process id of `nifexec run`, 0 if there is none
var interrupts = 0

proc onInterrupt() {.nimcall, gcsafe, raises: [].} =
  ## Ctrl-C ends what the program does, not the REPL. A terminal sends it to both, and
  ## there is no other way to get one on Windows.
  inc interrupts
  when not defined(windows):
    if program != 0: discard kill(Pid(program), SIGINT)

proc readInput(line: var string): bool =
  ## Ctrl-C at the prompt gives up the line. On Windows that looks like the end of the input.
  let before = interrupts
  result = readLine(stdin, line)
  when defined(windows):
    if not result:
      sleep 50                 # it arrives in another thread
      if interrupts != before:
        line = ""
        echo ""
        result = true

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
    let e = literalEnd(s, i)
    if e > i:
      if depth == 0 and s[i] != '#': yield (e - 1, s[i])
      i = e
      continue
    case s[i]
    of '(', '[', '{':
      yield (i, s[i])
      inc depth
    of ')', ']', '}':
      dec depth
      yield (i, s[i])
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

iterator items(section: string): string =
  ## The declarations of a `var`, `let` or `type`, on one line or as a block.
  let body = section.substr(firstWord(section).len)
  if body.splitLines[0].strip.len > 0: yield body.strip
  else:
    let lines = body.strip(chars = {'\n'}).dedent.splitLines
    var item = ""
    for i in 0 .. lines.len:
      if i == lines.len or (lines[i].len > 0 and lines[i][0] notin Whitespace):
        if item.strip.len > 0: yield item.strip
        item = ""
      if i < lines.len: item.add lines[i] & "\n"

proc newVersion(name: string): string =
  inc versions
  result = versioned(name, versions)

proc addVariable(m: var Module; name, typ, value, like: string; isLet: bool; step: var string) =
  ## `like` has the same type as `value`.
  ## The one before keeps its place if a first value still mentions it: `let x = x + 1`.
  let id = newVersion(name)
  var init = value
  var like = like
  for i in 0 ..< m.vars.len:
    let old = m.vars[i]
    if old.name == name and not old.isOld:
      let names = {name: old.id}.toTable
      init = renamed(value, names)
      like = renamed(like, names)
      var isUsed = init != value
      for e in mitems(m.inits):
        let text = renamed(e.text, names)
        isUsed = isUsed or text != e.text
        e.text = text
      if isUsed: m.vars[i].isOld = true
      else:
        m.vars.delete i
        m.inits.drop old.id
      break
  m.vars.add Variable(name: name, id: id, isLet: isLet, isKnown: typ.len > 0,
                      typ: if typ.len > 0: typ else: "typeof(" & like & ")")
  m.decls.put "var " & name, ""
  let text = id & " = " & (if init.len > 0: init else: "default(typeof(" & id & "))")
  m.inits.put id, text
  step.add text & "\n"

proc addVariables(m: var Module; line: string; isLet: bool; step: var string): string =
  ## One `a, b: T = e` or `(a, b) = e`. Returns what is wrong with it, "" if nothing is.
  result = ""
  let eq = assignment(line)
  let left = (if eq >= 0: line.substr(0, eq - 1) else: line).strip
  var colon = -1
  for (i, c) in topLevel(left):
    if c == ':':
      colon = i
      break
  let names = (if colon >= 0: left.substr(0, colon - 1) else: left).strip
  let value = if eq >= 0: line.substr(eq + 1).strip else: ""
  if names.startsWith("("):
    if value.len == 0: return "a tuple needs a value"
    if '(' in names.substr(1): return "a tuple in a tuple cannot be unpacked"
    # The value is a variable, too: it must not be computed twice.
    var whole = "replTuple"
    addVariable m, whole, "", value, value, true, step
    whole = m.vars[^1].id
    m.vars[^1].isOld = true
    var i = 0
    for n in names[1 .. ^2].split(','):
      if n.strip notin ["", "_"]:
        addVariable m, n.strip(chars = Whitespace + {'*'}), "", whole & "[" & $i & "]",
                    "(" & value & ")[" & $i & "]", isLet, step
      inc i
  elif eq < 0 and colon < 0: result = "a variable needs a type or a value"
  else:
    for n in names.split(','):
      addVariable m, n.strip(chars = Whitespace + {'*'}),
                  if colon >= 0: left.substr(colon + 1).strip else: "", value, value, isLet, step

type
  Change = object
    ## What a new version of a type leads to.
    types: seq[(TypeDecl, TypeDecl)]
    vars: seq[(Variable, Variable)]

proc addTypes(m: var Module; section: string; change: var Change): string =
  ## The types of one section. What is made of one that is replaced gets a new version, too.
  result = ""
  var added: seq[TypeDecl] = @[]
  for item in items(section):
    let name = firstWord(item)
    let eq = assignment(item)
    if name.len == 0 or eq < 0: return "a type needs a name and a declaration"
    var rest = item.substr(name.len, eq - 1).strip(chars = Whitespace + {'*'})
    var t = TypeDecl(name: name)
    if rest.startsWith("["):
      let last = rest.find(']')
      t.params = rest.substr(0, last)
      rest = rest.substr(last + 1).strip
    t.text = item
    if kind(t) != FixedType:
      discard newVersion(name)
      t.version = versions
    t.text = versioned(name, t.version) & t.params & (if rest.len > 0: " " & rest else: "") & " " & item.substr(eq)
    added.add t
  var newest = initTable[string, string]()        # user's name -> versioned
  var newer = initTable[string, string]()         # versioned -> its newer version
  for t in m.types: newest[t.name] = versioned(t.name, t.version)
  for t in added: newest[t.name] = versioned(t.name, t.version)
  for t in mitems(added): t.text = renamed(t.text, newest)
  var isDone = initTable[string, bool]()
  var i = 0
  while i < m.types.len:
    let old = m.types[i]
    var t = old
    for a in added:
      if a.name == old.name: t = a
    if (t.version == 0) != (old.version == 0): return "`" & t.name & "` cannot become another kind of type"
    if t.version == 0: m.types[i] = t
    if isDone.hasKey(old.name):
      inc i
      continue
    if t.version > 0 and t.version == old.version and renamed(old.text, newer) != old.text:
      discard newVersion(old.name)
      t.version = versions
    if t.version != old.version:
      isDone[old.name] = true
      newer[versioned(old.name, old.version)] = versioned(t.name, t.version)
      m.types[i] = t
      change.types.add (old, t)
      i = 0                                       # one before it may be made of it
    else: inc i
  for t in mitems(m.types): t.text = renamed(t.text, newer)
  for c in mitems(change.types): c[1].text = renamed(c[1].text, newer)
  for a in added:
    if not newer.hasKey(versioned(a.name, a.version)):
      var isNew = true
      for t in m.types: isNew = isNew and t.name != a.name
      if isNew: m.types.add a
  # The variables that hold values of them.
  var ids = initTable[string, string]()
  for v in mitems(m.vars):
    let typ = renamed(v.typ, newer)
    if v.isKnown and typ != v.typ:
      let old = v
      v.typ = typ
      v.id = newVersion(v.name)
      ids[old.id] = v.id
      change.vars.add (old, v)
  for e in mitems(m.inits):
    e.text = renamed(e.text, ids)
    e.key = ids.getOrDefault(e.key, e.key)
  for v in mitems(m.vars):
    if not v.isKnown: v.typ = renamed(v.typ, ids)
  for (old, _) in change.vars:
    for (was, _) in change.types:
      if kind(was) == BaseType and mentions(old.typ, versioned(was.name, was.version)):
        return "`" & was.name & "` cannot change: `" & old.name &
               "` may hold values of a type that inherits from it"

proc declaration(v: Variable): string =
  "var " & v.id & " {.noinit.}: " & v.typ & "\n"

proc source(m: Module; step: string; change = Change(); isShown = false): string =
  ## `isShown`: for the user, without the aliases.
  result = Prelude
  var vars = initHashSet[string]()
  for v in m.vars:
    if not v.isOld: vars.incl v.name
  for e in m.decls:
    let words = e.key.split({' ', '(', '['})
    if words.len > 1 and words[0] in RoutineWords: vars.excl words[1].strip(chars = {'*'})
  if isShown: vars.clear
  for e in m.imports: result.add e.text & "\n"
  if change.types.len > 0: result.add "import std / tables\n"
  # A constant can be the size of an array in a type, or have a type from here.
  var early = initTable[string, bool]()
  for e in m.decls:
    if e.key.startsWith("const "):
      var isEarly = true
      for t in m.types: isEarly = isEarly and not mentions(e.text, t.name)
      if isEarly:
        early[e.key] = true
        result.add e.text & "\n"
  if m.types.len > 0:
    result.add "type\n"
    for (old, _) in change.types: result.add indent(old.text, 2) & "\n"
    for t in m.types: result.add indent(t.text, 2) & "\n"
    if not isShown:
      for t in m.types: result.add t.alias
  for (old, _) in change.vars: result.add old.declaration
  for v in m.vars:
    if v.isOld and v.isKnown: result.add v.declaration
  for e in m.decls:
    if e.key.startsWith("var "):
      for v in m.vars:
        if not v.isOld and v.name == e.key.substr(4):
          result.add withCalls(v.declaration, vars)
          if not isShown: result.add "template " & v.name & ": untyped = " &
                     (if v.isLet: "replLet(" & v.id & ")" else: v.id) & "\n"
    elif not early.hasKey(e.key): result.add withCalls(e.text, vars) & "\n"
  for v in m.vars:
    if v.isOld and not v.isKnown: result.add withCalls(v.declaration, vars)
  if change.types.len > 0: result.add moveProcs(change.types)
  result.add "proc " & StepProc & "() {.raises, noinline.} =\n" &
             indent(if step.strip.len > 0: withCalls(step.strip(leading = false), vars) else: "discard", 2) & "\n"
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
  result = plain(if result.len == 0: o else: result)
  # What stands for the `let` is its own name to the user.
  const Wrapper = "replLet("
  var at = result.find(Wrapper)
  while at >= 0:
    let last = result.find(')', at)
    if last < 0: break
    result = result.substr(0, at - 1) & result.substr(at + Wrapper.len, last - 1) & result.substr(last + 1)
    at = result.find(Wrapper, at)

proc launch(r: var Repl): (int, string) =
  let (o, code) = execCmdEx(r.buildCmd)
  if code != 0: return (1, o)
  # The main module is the one whose directory has its name.
  for _, d in walkDir(r.dir / "nimcache" / "n"):
    let f = d / d.extractFilename & ".asm.nif"
    if fileExists(f): r.nif = f
  r.p = startProcess(tool"nifexec", args = ["run", "--repl", "--build:" & r.buildCmd, r.nif],
                     options = {poStdErrToStdOut})
  program = r.p.processID
  result = (0, "")

proc waitForProgram(r: var Repl): bool =
  ## Show what the program prints until it is done. False: it ended.
  var line = ""
  while r.p.outputStream.readLine(line):
    if line.endsWith(Interrupted):
      line.setLen line.len - Interrupted.len
      if line.len > 0: echo line
      line = "interrupted"
    let last = line.endsWith(Done)
    if last: line.setLen line.len - Done.len
    if line.len > 0 or not last:
      echo line
      flushFile stdout           # the program can take long
    if last: return true
  let code = r.p.waitForExit
  program = 0
  r.p.close
  r.p = nil
  echo "the program ended with exit code ", code, "; the next input starts it again, with the variables at their first values"
  result = false

proc learnTypes(r: var Repl) =
  ## Replace `typeof(e)` by the type.
  var isNew = false
  for v in r.m.vars: isNew = isNew or not v.isKnown
  if not isNew: return
  let module = r.nif.extractFilename.changeFileExt("").changeFileExt("")
  let types = variableTypes(r.dir / "nimcache" / module & ".s.nif", module)
  for v in mitems(r.m.vars):
    let t = types.getOrDefault(v.id)
    if not v.isKnown and t.len > 0:
      v.typ = t
      v.isKnown = true

proc run(r: var Repl; m: Module; step: string; change = Change()): tuple[code: int, answer: string] =
  ## Bring the program up to date and let it do `step`. `r.m` becomes `m` only if that worked.
  let first = r.p == nil
  var all = step
  if first:
    all = ""
    for e in m.inits:
      if (e.text & "\n") notin step: all.add e.text & "\n"
    all.add step
  elif change.vars.len > 0:
    all = "var seen = initTable[int, int]()\n"
    for (old, v) in change.vars: all.add "replMove " & old.id & ", " & v.id & ", seen\n"
  writeFile r.dir / "repl.nim", source(m, all, if first: Change() else: change)
  if first:
    result = launch(r)
    if result.code == 1 and r.hasRun and all != step:
      # A first value may not fit any more what was declared after it.
      all = ""
      for v in m.vars:
        let init = v.id & " = default(typeof(" & v.id & "))\n"
        if v.id & " = " notin step: all.add init
      all.add step
      writeFile r.dir / "repl.nim", source(m, all)
      let again = launch(r)
      if again[0] == 0:
        echo "the variables cannot get their first values any more, they start empty"
        result = again
    if result.code == 0:
      r.hasRun = true
      if not waitForProgram(r): return (2, "")
  else:
    let (o, code) = execCmdEx(quoteShellCommand([tool"nifexec", "reload", r.nif]))
    result = (code, o)
  if result.code != 0: return
  if all.len > 0:
    r.p.inputStream.write "\n"
    r.p.inputStream.flush
    if not waitForProgram(r): return (2, "")
  r.m = m
  learnTypes r

proc redeclare(r: var Repl; m: Module; step: string): tuple[code: int, answer: string] =
  ## In two steps, if a name is declared again. The value can come from a proc that uses
  ## the old variable, and that proc uses the new one next: so the new one gets its value
  ## and thereby its type first, then its name.
  let before = r.m
  var both = r.m
  var isAgain = false
  for v in m.vars:
    var isNew = true
    for old in before.vars:
      if old.id == v.id: isNew = false
      elif old.name == v.name and not old.isOld: isAgain = true
    if isNew:
      both.vars.add v
      both.vars[^1].isOld = true
  if not isAgain: return run(r, m, step)
  result = run(r, both, step)
  if result.code != 0: return
  var m = m
  for v in mitems(m.vars):
    for k in r.m.vars:
      if k.id == v.id:
        v.typ = k.typ
        v.isKnown = k.isKnown
  result = run(r, m, "")
  if result.code != 0: r.m = before

proc isAboutMove(r: Repl; answer: string): bool =
  ## Is the first error in the generated procs that turn old values into new ones?
  result = false
  let at = answer.find(") Error: ")
  let start = answer.rfind("repl.nim(", last = at)
  if at < 0 or start < 0: return
  let line = parseInt(answer.substr(start + len("repl.nim("), at - 1).split(',')[0])
  let text = readFile(r.dir / "repl.nim").splitLines
  for i in 0 ..< text.len:
    if text[i].startsWith("proc replMove("): return line > i

proc eval(r: var Repl; input: string) =
  let s = input.strip(leading = false)
  let word = firstWord(s)
  var m = r.m
  var step = ""
  var shown = ""       # why it cannot be shown
  var wrong = ""
  var change = Change()
  if word in RoutineWords: addRoutine m, s
  elif word in ImportWords: m.imports.put s, s
  elif word == "const": m.decls.put word & " " & firstWord(s.substr(word.len).strip), s
  elif word == "type": wrong = addTypes(m, s, change)
  elif word in ["var", "let"]:
    for item in items(s):
      if wrong.len == 0: wrong = addVariables(m, item, word == "let", step)
  else:
    step = s
    if word notin StmtWords and '\n' notin s and assignment(s) < 0:
      # An expression is shown. Whether it is one, the compiler knows best.
      let (code, answer) = run(r, m, "replShow(" & s & ")")
      if code != 1:
        if code == 3: stdout.write plain(answer)
        return
      shown = answer
  if wrong.len > 0:
    echo wrong
    return
  let (code, answer) = if word in ["var", "let"]: redeclare(r, m, step) else: run(r, m, step, change)
  case code
  of 0, 2: discard
  of 3: stdout.write plain(answer)
  else:
    if change.vars.len > 0 and isAboutMove(r, answer):
      echo "`", change.types[0][0].name, "` cannot change: a value it has now cannot be turned into its new type"
    else:
      # As a statement an expression lacks its `discard`, which is not what is wrong with it.
      stdout.write errors(if shown.len > 0 and "discard" in answer: shown else: answer)

proc repl*() =
  var r = Repl(dir: getTempDir() / "nimony-repl-" & $getCurrentProcessId())
  createDir r.dir
  onCtrlC(onInterrupt)
  let interactive = isatty(stdin)
  if interactive: echo "Nimony. An empty line ends a block. :source shows the module, :quit ends."
  var line = ""
  while true:
    if interactive: stdout.write ">>> "
    flushFile stdout
    if not readInput(line): break
    if line.strip.len == 0: continue
    case line.strip
    of ":quit", ":q": break
    of ":source":
      stdout.write plain(source(r.m, "", isShown = true))
      continue
    else: discard
    var input = line
    if isOpen(line):
      while true:
        if interactive: stdout.write "... "
        flushFile stdout
        if not readInput(line) or line.strip.len == 0: break
        input.add "\n" & line
    eval r, input
  if r.p != nil:
    r.p.inputStream.close      # the program's loop ends with its input
    discard r.p.waitForExit
    r.p.close
  removeDir r.dir
