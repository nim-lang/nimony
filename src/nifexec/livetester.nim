#
#           nifexec — the "execute" step of the native backend
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#

## The tests of `nifexec` (`hastur live`): each starts a program, edits its source
## and reloads it while it runs. The programs print one line per step, which holds
## a counter kept in a global; it must never skip or repeat a number, whatever
## happened in between.

import std / [os, osproc, strutils, syncio]

type
  Live = object
    dir, nif, opts: string
    p: Process

var
  failures = 0
  testName = ""

proc check(cond: bool; msg: string) =
  if not cond:
    inc failures
    echo "FAILURE ", testName, ": ", msg

proc bin(tool: string): string = quoteShell(getAppDir() / tool)

proc program(step: string; decls = ""; types = ""; main = "step()";
             pragma = " {.noinline.}"): string =
  ## `step` is the body of a proc called forever; `n` is the global counter.
  "import std / [syncio, os]\n" & types & "\nvar n = 0\n" & decls & "\n" &
  "proc step()" & pragma & " =\n  {.cast(assumeSync).}:\n    n += 1\n" &
  step.indent(4) & "\n    flushFile stdout\n" &
  "proc main() =\n  while true:\n" & main.indent(4) & "\n    sleep 5\nmain()\n"

proc source(x: Live): string = x.dir / "prog.nim"

proc buildCmd(x: Live): string =
  bin("nimony") & " n " & x.opts & " --nimcache:" & quoteShell(x.dir / "nimcache") & " " &
    quoteShell(x.source)

proc output(x: Live): seq[string] =
  ## The complete lines so far.
  let s = readFile(x.dir / "out.txt")
  result = s.substr(0, s.rfind('\n')).splitLines
  if result.len > 0 and result[^1].len == 0: result.setLen result.len - 1

proc nextLine(x: Live): string =
  ## A line that was started after this call.
  let have = x.output.len
  for _ in 0 ..< 1000:
    let now = x.output
    if now.len >= have + 2: return now[^1]
    sleep 5
  result = "<the program does not print any more>"

proc start(name, src: string; opts = ""): Live =
  testName = name
  let dir = getCurrentDir() / "nimcache_live" / name
  removeDir dir
  createDir dir
  result = Live(dir: dir, opts: opts)
  writeFile result.source, src
  let (o, code) = execCmdEx(result.buildCmd)
  if code != 0: quit "FAILURE " & name & ": cannot build:\n" & o
  for f in walkFiles(dir / "nimcache" / "n" / "*" / "*.asm.nif"):
    if f.extractFilename == f.parentDir.extractFilename & ".asm.nif": result.nif = f
  result.p = startProcess("/bin/sh", args = ["-c", "exec " & bin("nifexec") & " run --build:" &
    quoteShell(result.buildCmd) & " " & quoteShell(result.nif) & " >" &
    quoteShell(dir / "out.txt") & " 2>" & quoteShell(dir / "err.txt")])
  while not fileExists(dir / "out.txt") or result.output.len == 0:
    if result.p.peekExitCode != -1: break
    sleep 5

proc reload(x: Live; src: string): (int, string) =
  writeFile x.source, src
  let (o, code) = execCmdEx(bin("nifexec") & " reload " & quoteShell(x.nif))
  result = (code, o)

proc expect(x: Live; src: string; code: int; line: string; answers: varargs[string]) =
  ## Reload to `src`: the answer, and what the program prints from then on.
  let (gotCode, answer) = x.reload(src)
  check gotCode == code, "exit code " & $gotCode & " instead of " & $code & "\n" & answer
  for a in answers: check a in answer, "expected in the answer: " & a & "\ngot: " & answer
  let got = x.nextLine
  check got.startsWith(line), "expected: " & line & "\ngot: " & got

proc stop(x: Live) =
  check x.p.peekExitCode == -1, "the program ended by itself: " & readFile(x.dir / "err.txt")
  x.p.terminate
  discard x.p.waitForExit
  x.p.close
  var last = 0
  for line in x.output:
    let n = parseInt(line.substr(line.rfind(' ') + 1))
    check n == last + 1, "the counter went from " & $last & " to " & $n
    last = n

proc tCode() =
  let x = start("code", program("""echo "v1 ", n"""))
  x.expect(program("""echo "v2 ", n"""), 0, "v2 ", "applied")
  x.expect(program("""echo "v3 ", n"""), 0, "v3 ", "applied")
  # a new proc, and the allocator in both directions
  x.expect(program("""echo greet("v4"), n""",
                   "proc greet(s: string): string {.noinline.} = s & \" is long enough for the heap \"\n"),
           0, "v4 is long enough for the heap ", "applied")
  x.expect(program("""echo "v5 ", n"""), 0, "v5 ", "applied")
  x.stop

proc tBroken() =
  let x = start("broken", program("""echo "v1 ", n"""))
  x.expect(program("""echo "v2 ", undeclared"""), 1, "v1 ", "undeclared identifier")
  x.expect(program("""echo "v3 ", n"""), 0, "v3 ")
  x.stop

proc tGlobals() =
  const keep = "var keep = 7\n"
  let x = start("globals", program("""keep += 1; echo "v1 ", keep > 7, " ", n""", keep))
  x.expect(program("""keep += 1; echo "v2 ", keep, " ", n""", "var keep = 7.0\n"), 3, "v1 true ",
           "refused: global variable `keep.0.", "was i64, now f64")
  x.expect(program("""keep += 1; echo "v3 ", keep > 8, " ", extra, " ", n""", keep & "var extra = 40\n"),
           0, "v3 true 40 ", "new global variable `extra.0.", "starts at its initial value")
  x.expect(program("""keep += 1; echo "v4 ", keep > 9, " ", extra, " ", late, " ", n""",
                   keep & "var extra = 41\nproc f(): int = 5\nvar late = f()\n"),
           0, "v4 true 40 0 ", "new global variable `late.0.", "starts zeroed")
  # out of use and back: still the same variable
  x.expect(program("""echo "v5 ", n"""), 0, "v5 ")
  x.expect(program("""echo "v6 ", keep > 9, " ", n""", keep), 0, "v6 true ")
  x.stop

proc tTypes() =
  const a = "type Node = ref object\n  val: int\n"
  const b = "type Node = ref object\n  extra: int\n  val: int\n"
  const decl = "var node = Node(val: 3)\n"
  let x = start("types", program("""echo "v1 ", node.val, " ", n""", decl, a))
  x.expect(program("""echo "v2 ", node.val, " ", n""", decl, b), 3, "v1 3 ", "refused: type `")
  x.expect(program("""echo "v3 ", node.val, " ", n""", decl, a), 0, "v3 3 ")
  # values of a type that is out of use are still there
  x.expect(program("""echo "v4 ", n"""), 0, "v4 ")
  x.expect(program("""echo "v5 ", node.val, " ", n""", decl, b), 3, "v4 ", "refused: type `")
  x.expect(program("""echo "v6 ", node.val, " ", n""", decl, a), 0, "v6 3 ")
  x.stop

proc tAliases() =
  # `State` is a name for the current version of the type. The variable of the
  # older version stays; a variable or a pointer that really changes its type
  # through the alias is still refused.
  proc src(v, now, decl, show: string): string =
    program("echo \"" & v & " \", " & show & ", \" \", n", decl, """
type
  V1 = object
    a: int
  V2 = object
    b: float
    a: int
  State = """ & now & "\n")
  const one = "var first = V1(a: 3)\n"
  let x = start("aliases", src("v1", "V1", one, "first.a"))
  x.expect(src("v2", "V2", one & "var second = State(a: 0)\n", "first.a + second.a"), 0, "v2 3 ", "applied")
  x.expect(src("v3", "V2", "var first = State(a: 4)\n", "first.a"), 3, "v2 3 ",
           "refused: global variable `first.0.")
  x.stop
  const list = "type Node = ref object\n  state: nil ptr State\nvar node = Node(state: nil)\n"
  let y = start("aliasptr", src("v1", "V1", list, "node.state == nil"))
  y.expect(src("v2", "V2", list, "node.state == nil"), 3, "v1 true ", "refused: ", "ptr V1.0.", "ptr V2.0.")
  y.stop
  const wrapped = "type Secret = distinct State\nvar secret = Secret(State(a: 5))\n"
  let z = start("aliasdistinct", src("v1", "V1", wrapped, "State(secret).a"))
  z.expect(src("v2", "V2", wrapped, "State(secret).a"), 3, "v1 5 ", "refused: global variable `secret.0.")
  z.stop
  const pointed = "type\n  Secret = distinct State\n  Node = ref object\n    secret: nil ptr Secret\n" &
                  "var node = Node(secret: nil)\n"
  let w = start("aliasdistinctptr", src("v1", "V1", pointed, "node.secret == nil"))
  w.expect(src("v2", "V2", pointed, "node.secret == nil"), 3, "v1 true ", "refused: ", "ptr V1.0.", "ptr V2.0.")
  w.stop

proc tEnums() =
  proc mode(values: string): string = "type Mode = enum " & values & "\n"
  const decl = "var mode = walk\n"
  proc src(v, values: string; print = "mode"): string =
    program("echo \"" & v & " \", " & print & ", \" \", n", decl, mode(values))
  let x = start("enums", src("v1", "idle, walk, run"))
  x.expect(src("v2", "walk, idle, run"), 3, "v1 walk ", "refused: enum `Mode.0.",
           "`walk.0.", "was 1, now 0")
  x.expect(src("v3", "idle, walk"), 3, "v1 walk ", "no longer has the value `run.0.")
  x.expect(src("v4", "idle, walk, run, jump"), 0, "v4 walk ")
  x.expect(src("v5", "idle, walk, jump, run"), 3, "v4 walk ", "refused: enum `Mode.0.")
  x.expect(src("v6", "idle, walk, run, jump, swim", "swim"), 0, "v6 swim ")
  x.stop

proc tWaiting() =
  const waiting = "NOT in effect yet: `main.0."
  let x = start("waiting", program("""echo "v1 ", n"""))
  let (_, a) = x.reload(program("""echo "v2 ", n"""))
  check "changed: step.0." in a and "main.0." notin a and waiting notin a, a
  x.expect(program("""echo "v2 ", n""", main = "step()\nif n < 0: quit 1"), 0, "v2 ",
           "changed: main.0.", waiting)
  # an older generation than the last one
  x.expect(program("""echo "v3 ", n""", main = "step()\nif n < 0: quit 1"), 0, "v3 ",
           "changed: step.0.", waiting)
  # back to what it executes
  let (_, b) = x.reload(program("""echo "v3 ", n"""))
  check "changed: main.0." in b and waiting notin b, b
  x.stop

proc tSignature() =
  # `main` never returns, so it goes on calling `step` the way it was compiled to.
  let x = start("signature", program("""echo "v1 ", n"""))
  x.expect(program("""echo "v2 ", k, " ", n""", main = "step(41)").replace("proc step()", "proc step(k: int)"),
           0, "v1 ", "proc `step.0.", "changed its signature")
  x.stop

proc tOutOfUse() =
  # `main` still runs the old code: when the `step` it calls is back in the source,
  # it is the new one that has to run.
  let x = start("outofuse", program("""echo "v1 ", n"""))
  x.expect(program("""echo "v2 ", n""").replace("step()", "other()"), 0, "v1 ", "NOT in effect yet: `main.0.")
  x.expect(program("""echo "v3 ", n"""), 0, "v3 ")
  x.stop

proc tNoRoom() =
  let x = start("noroom", program("""echo "v1 ", n"""))
  x.expect(program("""echo "v2 ", big[1], " ", n""", "var big: array[100_000_000, int]\n"), 3, "v1 ",
           "refused: the memory reserved for new code and globals is used up")
  x.expect(program("""echo "v3 ", n"""), 0, "v3 ")
  x.stop

proc tInlined() =
  proc src(v: string): string = program("echo \"" & v & " \", n", pragma = "")
  let x = start("inlined", src("v1"))
  x.expect(src("v2"), 0, "v1 ", "NOT in effect yet: `main.0.")
  x.stop
  let y = start("optnone", src("v1"), "--opt:none")
  let (_, a) = y.reload(src("v2"))
  check "changed: step.0." in a and "NOT in effect" notin a, a
  check y.nextLine.startsWith("v2 "), "the new version is not called"
  y.stop

proc tThreads() =
  # One worker that loops forever and one short-lived thread per step, so that
  # reloads meet threads that are just being born or dying.
  proc src(v: string): string =
    program("var t {.noinit.}: RawThread\ntry: create t, brief, nil\nexcept: quit 9\nt.join()\n" &
            "echo \"" & v & " \", theirs, \" \", n", """
var theirs = ""
var ticks = 0
proc brief(p: pointer) {.nimcall.} = sleep 1
proc work() {.noinline.} =
  {.cast(assumeSync).}:
    ticks += 1
    theirs = "worker-""" & v & """"
proc worker(p: pointer) {.nimcall.} =
  while true:
    work()
    sleep 1
var w {.noinit.}: RawThread
try: create w, worker, nil
except: quit 8
""").replace("import std / [syncio, os]", "import std / [syncio, os, rawthreads]")
  let x = start("threads", src("v0"))
  for i in 1 .. 25:
    let v = "v" & $i
    x.expect(src(v), 0, v & " worker-" & v & " ", "changed: step.0.", "changed: work.0.")
  x.stop

proc tThreadLocals() =
  # `seen` is what the worker finds in its own copy: how often it was called.
  proc src(v, decls, body, show: string): string =
    program("echo \"" & v & " \", " & show & ", \" \", n", "var seen = 0\n" & decls & """
proc work() {.noinline.} =
  {.cast(assumeSync).}:
""" & (body & "\ndiscard").indent(4) & "\n" & """
proc worker(p: pointer) {.nimcall.} =
  while true:
    work()
    sleep 1
var w {.noinit.}: RawThread
try: create w, worker, nil
except: quit 8
""").replace("import std / [syncio, os]", "import std / [syncio, os, rawthreads]")
  const one = "var a {.threadvar.}: int\n"
  const two = "var b {.threadvar.}: int\nvar a {.threadvar.}: int\n"
  let x = start("threadlocals", src("v1", "", "", "0"))      # it has none at first
  x.expect(src("v2", one, "a += 1; seen = a", "a, seen > 0"), 0, "v2 0true ")
  x.expect(src("v3", two, "b += 1; seen = b; if a < 3: seen = -1000", "a + b, seen > 0"), 0, "v3 0true ")
  x.expect(src("v4", "var big {.threadvar.}: array[1000, int]\n", "big[999] = 1", "0"), 3, "v3 0true ",
           "refused: no room for the new thread-local variable `big.0.")
  x.expect(src("v5", "var a {.threadvar.}: float\n", "a += 1.0", "0"), 3, "v3 0true ",
           "refused: thread-local variable `a.0.")
  x.stop

proc tSuspended() =
  # A task is suspended nearly all the time. Whatever is reloaded meanwhile, it
  # goes through the stages of the version it was started in.
  proc src(v, stages: string; main = "step()"): string =
    program("tick()\necho \"" & v & " \", last, \" \", n", """
var trace = ""
var last = "none"
var parkedAt: Continuation
var pause = 0
proc run(first: Continuation) =
  var c = first
  while not stopping(c): c = advance(c)
proc mark(s: string) {.noinline.} =
  {.cast(assumeSync).}: trace.add s
proc rest() {.passive.} =
  let c = delay()
  {.cast(assumeSync).}: parkedAt = c
  suspend()
proc task() {.passive.} =
""" & stages.indent(2) & """

  {.cast(assumeSync).}:
    last = trace
    trace = ""
    parkedAt = Continuation(fn: nil, env: nil)
proc tick() {.noinline.} =
  {.cast(assumeSync).}:
    inc pause
    if pause mod 10 == 0:
      let c = parkedAt
      if c.fn == nil: run delay(task())
      else: run c
""", main = main)
  const one = "mark \"a\"\nrest()\nmark \"b\"\nrest()\nmark \"c\"\nrest()\nmark \"d\""
  let x = start("suspended", src("v1", one))
  proc settles(want: string) =
    var seen = ""
    for _ in 0 ..< 400:
      seen = x.nextLine
      if want in seen: return
    check false, "no task went through " & want & ", the last line is " & seen
  settles " abcd "
  let (c1, a1) = x.reload(src("v2", "mark \"x\"\nrest()\n" & one))
  check c1 == 0 and "suspended now finish in the old version" in a1, a1
  settles " xabcd "
  # another frame: a local that lives across a suspension
  let (c2, a2) = x.reload(src("v3", "var k = \"y\"\nrest()\nmark k\n" & one))
  check c2 == 0 and "suspended now finish in the old version" in a2, a2
  settles " yabcd "
  let (c3, a3) = x.reload(src("v4", one))
  check c3 == 0, a3
  settles " abcd "
  for line in x.output:
    let got = line.split(' ')[1]
    check got in ["none", "abcd", "xabcd", "yabcd"], "a task went through " & got
  x.stop
  # `main` never returns and makes the frame of `task` itself, in the size it was
  # compiled with, so it must not reach a version that needs a bigger one.
  proc direct(v, stages: string): string =
    src(v, stages, "step()\n{.cast(assumeSync).}:\n  if parkedAt.fn == nil: run delay(task())\n  else: run parkedAt").
      replace("tick()\n", "discard\n")
  let y = start("suspendedcaller", direct("v1", "mark \"a\"\nrest()\nmark \"b\""))
  for _ in 0 ..< 50:
    if " ab " in y.nextLine: break
  let (c4, a4) = y.reload(direct("v2", "var k = default(array[1000, int])\nk[1] = 1\nrest()\n" &
                                       "if k[1] == 1: mark \"y\"\nrest()\nmark \"z\""))
  check c4 == 0, a4
  for _ in 0 ..< 20:
    let got = y.nextLine
    check got.startsWith("v2 ab "), "expected: v2 ab \ngot: " & got
  y.stop

when defined(macosx):
  proc tImports() =
    # A patch may call a proc of the system library the program was not linked with.
    proc src(v, name: string): string =
      program("echo \"" & v & " \", " & name & "(-7.0) == 7.0, \" \", n",
              "proc " & name & "(x: float): float {.importc: \"" & name & "\", nodecl.}\n")
    let x = start("imports", program("""echo "v1 ", n"""))
    x.expect(src("v2", "fabs"), 0, "v2 true ")
    x.expect(src("v3", "nosuchproc"), 3, "v2 true ", "refused: cannot find the external proc `_nosuchproc`")
    x.expect(src("v4", "fabs"), 0, "v4 true ")
    x.stop

proc tExit() =
  let x = start("exit", program("""
echo "v1 ", n
if n == 20: quit 7"""))
  check x.p.waitForExit == 7, "the program's exit code was lost"
  x.p.close

tCode()
tBroken()
tGlobals()
tTypes()
tAliases()
tEnums()
tWaiting()
tSignature()
tOutOfUse()
tNoRoom()
tInlined()
tThreads()
tThreadLocals()
tSuspended()
when defined(macosx): tImports()
tExit()
if failures > 0: quit $failures & " failures"
echo "live reload tests successful"
