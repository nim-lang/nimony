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
  allOpts = ""              ## for every program that is started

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

proc threaded(src, worker: string; more = ""): string =
  ## The program with a thread that runs `worker`.
  src.replace("import std / [syncio, os]", "import std / [syncio, os, rawthreads" & more & "]").
    replace("proc main() =", "proc worker(p: pointer) {.nimcall.} =\n  {.cast(assumeSync).}:\n" & worker.indent(4) &
            "\nvar w {.noinit.}: RawThread\ntry: create w, worker, nil\nexcept: quit 8\nproc main() =")

proc source(x: Live): string = x.dir / "prog.nim"

proc buildCmd(x: Live): string =
  bin("nimony") & " n --noLinking " & x.opts & " --nimcache:" & quoteShell(x.dir / "nimcache") & " " &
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

proc launch(x: var Live; args = ""; build = true) =
  ## `args`: what the program gets. `build`: a reload compiles the source first.
  let how = if build: " --build:" & quoteShell(x.buildCmd) else: ""
  x.p = startProcess("/bin/sh", args = ["-c", "exec " & bin("nifexec") & " run" & how & " " &
    quoteShell(x.nif) & args & " >" &
    quoteShell(x.dir / "out.txt") & " 2>" & quoteShell(x.dir / "err.txt")])
  while not fileExists(x.dir / "out.txt") or x.output.len == 0:
    if x.p.peekExitCode != -1: break
    sleep 5

proc start(name, src: string; opts = ""; args = ""): Live =
  testName = name
  let dir = getCurrentDir() / "nimcache" / "live" / name
  removeDir dir
  createDir dir
  result = Live(dir: dir, opts: allOpts & " " & opts)
  writeFile result.source, src
  let (o, code) = execCmdEx(result.buildCmd)
  if code != 0: quit "FAILURE " & name & ": cannot build:\n" & o
  for f in walkFiles(dir / "nimcache" / "n" / "*" / "*.asm.nif"):
    if f.extractFilename == f.parentDir.extractFilename & ".asm.nif": result.nif = f
  launch result, args

proc base(x: Live): string = x.nif.changeFileExt("").changeFileExt("")

proc reload(x: Live; src: string; flags = ""): (int, string) =
  writeFile x.source, src
  let (o, code) = execCmdEx(bin("nifexec") & " reload " & flags & " " & quoteShell(x.nif))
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
  check not fileExists(x.base & ".live.response.log"), "the output of a build was left behind"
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
           "refused: global variable `keep.0.", "was (i 64), now (f 64)")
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

proc tLayout() =
  # A global keeps its value when its type gets new fields, also inside of another
  # object, and as often as one likes.
  proc src(v, vec, state, show: string; init = "State(name: \"a string that is on the heap\", hits: 7)"): string =
    program("state.hits += 1\nstate.pos.x += 2\necho \"" & v & " \", " & show & ", \" \", n",
            "var state = " & init & "\n",
            "type\n  Vec = object\n" & vec.indent(4) & "\n  State = object\n" & state.indent(4) & "\n")
  const
    v1 = "x: int32\ny: int32"
    s1 = "name: string\npos: Vec\npath: array[3, int]\nhits: int"
    show = "state.name, \" \", state.hits - n, \" \", state.pos.x - 2 * int32(n)"
    kept = " a string that is on the heap 7 0 "
  let x = start("layout", src("v1", v1, s1, show))
  x.expect(src("v2", v1, "level: int\n" & s1, show & ", \" \", state.level"), 0, "v2" & kept & "0 ",
           "global variable `state.0.", "has a new layout and keeps its value; new: `level.0`")
  x.expect(src("v3", "z: float\n" & v1, "level: int\n" & s1, show), 0, "v3" & kept, "keeps its value")
  # another order
  x.expect(src("v4", "z: float\ny: int32\nx: int32", s1.replace("name: string\n", "") & "\nname: string\nlevel: int",
               show), 0, "v4" & kept, "keeps its value")
  # what is there may not be lost
  x.expect(src("v5", v1, "level: int\n" & s1, show), 3, "v4" & kept, "refused: global variable `state.0.")
  x.expect(src("v6", "z: float\ny: int32\nx: int64", "level: int\n" & s1, show), 3, "v4" & kept,
           "refused: global variable `state.0.")
  x.stop

proc tLayoutThreads() =
  # A worker changes the global all the time.
  proc src(v, fields: string): string =
    program("echo \"" & v & " \", state.a > 0, \" \", state.b == state.a, \" \", n", """
var state = State(a: 0)
proc work() {.noinline.} =
  {.cast(assumeSync).}:
    state.a += 1
    state.b += 1
proc worker(p: pointer) {.nimcall.} =
  while true:
    work()
    sleep 1
var w {.noinit.}: RawThread
try: create w, worker, nil
except: quit 8
""", "type State = object\n" & fields.indent(2) & "\n").
      replace("import std / [syncio, os]", "import std / [syncio, os, rawthreads]").
      replace("state.b == state.a", "state.a - state.b in 0..1")
  var fields = "a: int\nb: int"
  let x = start("layoutthreads", src("v0", fields))
  for i in 1 .. 15:
    fields = "f" & $i & ": int\n" & fields
    let v = "v" & $i
    x.expect(src(v, fields), 0, v & " true true ", "keeps its value")
  x.stop

proc tNoZero() =
  # No code gives what is new a value, so zero has to be one.
  const types = "type\n  Leaf = ref object\n    q: int\n"
  const procs = "proc mk(): Leaf {.noinline.} = Leaf(q: 3)\n"
  proc src(v, decls: string): string = program("echo \"" & v & " \", n", procs & decls, types)
  let x = start("nozero", src("v1", ""))
  x.expect(src("v2", "var g: Leaf = mk()\n"), 3, "v1 ", "refused: global variable `g.0.",
           "is new and would be zero", "a not-nil pointer")
  x.expect(src("v3", "var g: nil Leaf\n"), 0, "v3 ", "applied")
  x.stop

proc tEnums() =
  proc mode(values: string): string = "type Mode = enum " & values & "\n"
  const decl = "var mode = walk\n"
  proc src(v, values: string; print = "mode"): string =
    program("echo \"" & v & " \", " & print & ", \" \", n", decl, mode(values))
  let x = start("enums", src("v1", "idle, walk, run"))
  x.expect(src("v2", "walk, idle, run"), 3, "v1 walk ", "refused: enum `Mode.0.",
           "`walk.0.", "was 1, now 0")
  x.expect(src("v3", "idle, walk"), 3, "v1 walk ", "no longer has the value `run.0.")
  let (more, answer) = x.reload(src("v4", "idle, walk, run, jump"))
  check more == 0 and "note: " notin answer and x.nextLine.startsWith("v4 walk "), answer
  x.expect(src("v5", "idle, walk, jump, run"), 3, "v4 walk ", "refused: enum `Mode.0.")
  x.expect(src("v6", "idle, walk, run, jump, swim", "swim"), 0, "v6 swim ")
  x.stop

proc tOverrides() =
  # A class starts and stops to override a method, for the objects there are, too: one
  # from the start, one that a later version makes, and one of a class that inherits.
  # All are called as what they inherit from.
  proc src(v, cat, lion: string): string =
    var methods = "method speak(a: Animal): string {.base.} = \"?\"\n"
    if cat.len > 0: methods.add "method speak(c: Cat): string = \"" & cat & "\"\n"
    if lion.len > 0: methods.add "method speak(l: Lion): string = \"" & lion & "\"\n"
    let make = if v == "v1": "" else: "if late == nil: late = Cat()\n"
    program(make & "var last = \"-\"\nlet made = late\nif made != nil: last = made.speak\n" &
            "echo \"" & v & " \", a.speak, \" \", b.speak, \" \", last, \" \", n",
            methods & "var a: Animal = Cat()\nvar b: Animal = Lion()\nvar late: nil Animal\n",
            "type\n  Animal = ref object of RootObj\n  Cat = ref object of Animal\n  Lion = ref object of Cat\n")
  let x = start("overrides", src("v1", "", ""))
  # no proc there was has changed, but what the objects call has
  x.expect(src("v2", "meow", ""), 0, "v2 meow meow meow ", "changed: the methods of class `Cat.")
  x.expect(src("v3", "meow", "roar"), 0, "v3 meow roar meow ")
  x.expect(src("v4", "", "roar"), 0, "v4 ? roar ? ")
  x.expect(src("v5", "purr", ""), 0, "v5 purr purr purr ")
  # from one class to another: the new method has the number of the one that is gone
  x.expect(src("v6", "", "roar"), 0, "v6 ? roar ? ")
  x.expect(src("v7", "meow", ""), 0, "v7 meow meow meow ")
  x.expect(src("v8", "", ""), 0, "v8 ? ? ? ")
  x.stop

proc tStillInside() =
  # Procs that never return and still use what changes, in every way the runner knows about.
  proc src(v, fields, procs, worker: string; body = "discard"): string =
    threaded(program(body & "\necho \"" & v & " \", state.a, \" \", n",
                     "var state = State(a: 3)\nvar go = 0\n" & procs,
                     "type State = object\n" & fields.indent(2) & "\n"), worker)
  const
    one = "a: int"
    two = "b: int\na: int"
    old = "proc oldWork() {.noinline.} =\n  {.cast(assumeSync).}:\n    while true:\n      if state.a == 77: go += 1\n      sleep 1\n"
    fresh = "proc newWork() {.noinline.} =\n  sleep 1\n"
  let x = start("removed", src("v1", one, old, "oldWork()"))
  x.expect(src("v2", two, fresh, "newWork()"), 3, "v1 3 ", "`oldWork.0.", "is being executed and goes on to use")
  x.expect(src("v3", one, fresh, "newWork()"), 0, "v3 3 ")
  x.expect(src("v4", two, fresh, "newWork()"), 3, "v3 3 ", "`oldWork.0.", "is being executed and goes on to use")
  x.stop
  # a loop without a call: only the place it executes tells about it
  const spin = "proc spin() {.noinline.} =\n  {.cast(assumeSync).}:\n    while true: go += 1\n"
  let y = start("spin", src("v1", one, spin, "spin()"))
  y.expect(src("v2", one, spin.replace("+= 1", "+= 2"), "spin()"), 0, "v2 3 ", "soon in effect: `spin.0.")
  y.stop
  # an address in a local, for a global of one byte
  proc flag(v, fields: string): string =
    threaded(program("echo \"" & v & " \", state.on, \" \", n",
                     "var state = State(on: true)\nproc look(p: pointer) {.noinline.} = sleep 1\n",
                     "type State = object\n" & fields.indent(2) & "\n"),
             "let p = cast[pointer](addr state)\nwhile true: look(p)")
  let z = start("flag", flag("v1", "on: bool"))
  z.expect(flag("v2", "more: int\non: bool"), 3, "v1 true ", "holds a pointer to `state.0.")
  z.stop

proc tLoops() =
  # The loop that never returns is itself replaced, and its variables live on.
  proc src(v: string; before = ""; body = ""; keep = "names.add v"; total = "total: int = 0"; add = "1"): string =
    "import std / [syncio, os]\nvar n = 0\nproc main() =\n  {.cast(assumeSync).}:\n    var " & total &
      "\n    var names: seq[string] = @[]\n    let v = \"x\"\n" & before.indent(4) &
      "\n    while true:\n      n += 1\n      total += " & add & "\n      if names.len < 3: " & keep & "\n" & body.indent(6) &
      "\n      echo \"" & v & " \", total > 1000000, \" \", names.len, \" \", n\n      flushFile stdout\n      sleep 5\nmain()\n"
  let x = start("loops", src("v1"), "--opt:none")
  while x.nextLine[0..<10] != "v1 false 3": discard
  # `total` keeps its value, and so does what `names` owns
  x.expect(src("v2", add = "1000000"), 0, "v2 true 3 ", "soon in effect: `main.0.")
  # another variable in the loop
  x.expect(src("v3", body = "var s = \"text\" & $n\nif s.len == 0: quit 6"),
           0, "v3 true 3 ", "soon in effect")
  # the same code once more: the next version has to be found from there, too
  x.expect(src("v3", body = "var s = \"text\" & $n\nif s.len == 0: quit 6"), 0, "v3 true 3 ", "no code changed")
  x.expect(src("v4"), 0, "v4 true 3 ", "soon in effect")
  # what the running loop does not have, or has in another form
  const waits = "NOT in effect yet: `main.0."
  x.expect(src("v5", before = "var fresh = 5", body = "if fresh != 5: quit 6"), 0, "v4 true 3 ", waits)
  x.stop

proc tLoopThenMove() =
  # While the program waits in the loop of the first version the second one comes, which
  # the next round runs, and then a third one that it does not get to: the loop of the
  # second one is still ahead, and what that uses cannot move.
  let gate = getCurrentDir() / "nimcache" / "live" / "loopthenmove" / "gate"
  proc src(v, fields, body: string; before = "discard"): string =
    "import std / [syncio, os]\ntype State = object\n" & fields.indent(2) & "\nvar n = 0\nvar state = State(a: 3)\n" &
      "proc pause() {.noinline.} =\n  {.cast(assumeSync).}:\n    if n > 2:\n      while not fileExists(" & escape(gate) & "): sleep 5\n" &
      "proc show() {.noinline.} =\n  {.cast(assumeSync).}:\n    n += 1\n    echo \"" & v & " \", state.a - n, \" \", n\n    flushFile stdout\n    sleep 5\n" &
      "proc main() =\n  {.cast(assumeSync).}:\n" & before.indent(4) & "\n    while true:\n      pause()\n      if n < 0: quit 5\n" & body.indent(6) & "\n      show()\nmain()\n"
  let x = start("loopthenmove", src("v1", "a: int", "discard"), "--opt:none")
  while x.output.len < 3: sleep 5
  let (c2, a2) = x.reload(src("v2", "a: int", "state.a += 1"))
  check c2 == 0 and "soon in effect: `main.0." in a2, a2
  let (c3, a3) = x.reload(src("v3", "b: int\na: int", "state.a += 1", "var more = n\nif more < 0: quit 5"))
  writeFile gate, ""
  check c3 == 3 and "`main.0." in a3 and "goes on to use `state.0." in a3, "exit code " & $c3 & "\n" & a3
  let got = x.nextLine
  check got.startsWith("v2 -1 "), "expected: v2 -1\ngot: " & got
  x.stop

proc tClosureBack() =
  # A pointer to a proc that goes out of use and comes back leads to the new version.
  proc src(v, fields: string; hello = true): string =
    program("call()\necho \"" & v & " \", said, \" \", state.a, \" \", n",
            "var state = State(a: 3)\nvar said = \"\"\n" &
            (if hello: "proc hello() {.nimcall, noinline.} =\n  {.cast(assumeSync).}:\n    said = \"hello-" & v & "\"\n    state.a += 0\n"
             else: "proc nothing() {.nimcall, noinline.} = discard\n") &
            "var call: proc () {.nimcall.} = " & (if hello: "hello" else: "nothing") & "\n",
            "type State = object\n" & fields.indent(2) & "\n")
  let x = start("closureback", src("v1", "a: int"))
  x.expect(src("v2", "a: int", hello = false), 0, "v2 hello-v1 3 ")
  x.expect(src("v3", "b: int\na: int", hello = false), 3, "v2 hello-v1 3 ", "`hello.0.", "can still be called in its old version")
  # it can come back in the very reload that moves what its old version uses
  x.expect(src("v4", "b: int\na: int"), 0, "v4 hello-v4 3 ", "keeps its value")
  x.expect(src("v5", "c: int\nb: int\na: int"), 0, "v5 hello-v5 3 ", "keeps its value")
  x.stop

proc tSignature() =
  # `main` never returns, but the next round of its loop calls `step` the new way.
  let x = start("signature", program("""echo "v1 ", n"""))
  x.expect(program("""echo "v2 ", k, " ", n""", main = "step(41)").replace("proc step()", "proc step(k: int)"),
           0, "v2 41 ", "proc `step.0.", "changed its signature", "soon in effect: `main.0.")
  x.stop

proc tOutOfUse() =
  # When the `step` that an older `main` called is back in the source, it is the new one
  # that has to run.
  let x = start("outofuse", program("""echo "v1 ", n"""))
  x.expect(program("""echo "v2 ", n""").replace("step()", "other()"), 0, "v2 ", "soon in effect: `main.0.")
  x.expect(program("""echo "v3 ", n"""), 0, "v3 ")
  x.stop

proc tNoRoom() =
  let x = start("noroom", program("""echo "v1 ", n"""))
  x.expect(program("""echo "v2 ", big[1], " ", n""", "var big: array[100_000_000, int]\n"), 3, "v1 ",
           "refused: the memory reserved for new code and globals is used up")
  x.expect(program("""echo "v3 ", n"""), 0, "v3 ")
  x.stop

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

proc tNewborn() =
  # Threads that live for a while, one is born per step. One that is born while the
  # program is being stopped has to stop, too: if it runs on, the others wait for
  # its end, and it sees that nothing goes on without it. `n` alone does not tell: on a
  # busy machine a program waits longer than that for its turn.
  proc src(v: string): string =
    program("let slot = n mod 120\nif n >= 120 + 1: ts[slot].join()\n" &
            "try: create ts[slot], longer, nil\nexcept: quit 9\n" &
            "echo \"" & v & " \", alone, \" \", n", """
var alone = 0
var beats = 0
var ts {.noinit.}: array[120, RawThread]
proc beat(p: pointer) {.nimcall.} =
  {.cast(assumeSync).}:
    while true:
      beats += 1
      sleep 1
proc longer(p: pointer) {.nimcall.} =
  {.cast(assumeSync).}:
    var before = n + beats
    var same = 0
    for i in 0 ..< 60:
      sleep 5
      if n + beats == before: same += 1
      before = n + beats
    if same == 60: alone += 1
var b {.noinit.}: RawThread
try: create b, beat, nil
except: quit 8
""").replace("import std / [syncio, os]", "import std / [syncio, os, rawthreads]")
  let x = start("newborn", src("v0"))
  for i in 1 .. 25:
    let v = "v" & $i
    x.expect(src(v), 0, v & " 0 ", "changed: step.0.")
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
  x.expect(src("v5", "var a {.threadvar.}: float\n", "a += 1.0", "0"), 3, "v3 0true ",
           "refused: thread-local variable `a.0.")
  x.stop

proc tSuspended() =
  # A task is suspended nearly all the time. Whatever is reloaded meanwhile, it
  # goes through the stages of the version it was started in.
  proc src(v, stages: string; main = "{.cast(assumeSync).}:\n  if parkedAt.fn != nil: lastParked = parkedAt\n  var held = [lastParked, lastParked]\n  step()\n  if held[n and 1].fn == nil and n < 0: quit 5"; after = "discard"): string =
    # that `main` holds the address of a state does not mean that the state is being executed
    program("tick()\necho \"" & v & " \", last, \" \", n", """
var trace = ""
var last = "none"
var parkedAt: Continuation
var lastParked: Continuation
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
  """ & after & """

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
  check "changed: task\n" in a1 and "task`s" notin a1 and "NOT in effect yet: `task`" notin a1, a1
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

proc tDynlib() =
  # A library that only the new version uses. The init proc, which binds it in a program
  # that starts, does not run again.
  const zlib = when defined(macosx): "/usr/lib/libz.1.dylib" else: "libz.so.1"
  proc version(name: string): string =
    "proc version(): cstring {.importc: \"" & name & "\", cdecl, dynlib: \"" & zlib & "\".}\n"
  let x = start("dynlib", program("""echo "v1 ", n"""))
  x.expect(program("""echo "v2 ", version()[0] == '1', " ", n""", version("zlibVersion")), 0, "v2 true ", "applied")
  # The call would end the program, so it is found out before.
  x.expect(program("""echo "v3 ", version()[0] == '1', " ", n""", version("noSuchProc")), 3, "v2 true ",
           "has no proc `noSuchProc`")
  x.stop

proc tAtCall() =
  # `state` is in use all the time, except where the program calls `maybeHotCodeReload`.
  proc src(v, fields: string; call = "maybeHotCodeReload()"): string =
    program("echo \"" & v & " \", state.a, \" \", n", """
var state = State(a: 3)
proc step() {.noinline.}
proc frame(s: var State) {.noinline.} =
  let a = s.a
  step()
  sleep 5
  s.a = a
proc turn() {.noinline.} =
  {.cast(assumeSync).}: frame state
""", "type State = object\n" & fields.indent(2) & "\n", "turn()\n" & call).
      replace("import std / [syncio, os]", "import std / [syncio, os, livereload]").
      replace("\n    sleep 5\nmain()", "\nmain()")
  let x = start("atcall", src("v1", "a: int"))
  for (v, fields, flags) in [("v2", "a: int", "--at-call"), ("v3", "b: int\na: int", "")]:
    let (c, a) = x.reload(src(v, fields), flags)
    check c == 0 and "did not call" notin a, a
    let got = x.nextLine
    check got.startsWith(v & " 3 "), "expected: " & v & " 3\ngot: " & got
  # refused: the program goes on
  x.expect(src("v4", "b: int\na: float"), 3, "v3 3 ", "refused: ")
  x.expect(src("v5", "b: int\na: int"), 0, "v5 3 ", "applied")
  x.stop
  # a program that does not come there
  const never = "if n < 0: maybeHotCodeReload()"
  let z = start("nocall", src("v1", "a: int", never))
  let (code, answer) = z.reload(src("v2", "a: int", never), "--at-call")
  check code == 3 and "it did not call `maybeHotCodeReload`" in answer, answer
  check z.nextLine.startsWith("v1 3 "), answer
  z.expect(src("v2", "a: int", never), 0, "v2 3 ", "applied",
           "note: the program did not call `maybeHotCodeReload` within 2 s")
  z.stop

proc tPending() =
  # `hotCodeReloadPending` is true once for every new version, and what follows the
  # call is new.
  proc src(v: string): string =
    program("echo \"" & v & " \", left, \" \", entered, \" \", n",
            "var left = 0\nvar entered = \"-\"\nproc enter() {.noinline.} =\n  {.cast(assumeSync).}: entered = \"" &
            v & "\"\n",
            main = "step()\nif hotCodeReloadPending():\n  {.cast(assumeSync).}: left += 1\n" &
                   "  maybeHotCodeReload()\n  enter()").
      replace("import std / [syncio, os]", "import std / [syncio, os, livereload]")
  let x = start("pending", src("v1"))
  x.expect(src("v2"), 0, "v2 1 v2 ", "applied")
  x.expect(src("v3"), 0, "v3 2 v3 ", "applied")
  x.stop

proc tExit() =
  let x = start("exit", program("echo \"v1 \", paramCount() == 1 and paramStr(1) == \"-x\", \" \", n\nif n == 20: quit 7"),
                args = " -- -x")
  check x.p.waitForExit == 7, "the program's exit code was lost"
  x.p.close
  check x.output[0] == "v1 true 1", "the arguments of the program: " & x.output[0]
  let (o, code) = execCmdEx(bin("nifexec") & " reload " & quoteShell(x.nif))
  check code == 1 and "not running" in o, "a program that has ended: " & $code & " " & o

tCode()
tBroken()
tGlobals()
tTypes()
tLayout()
tLayoutThreads()
tNoZero()
tEnums()
tOverrides()
tStillInside()
tLoops()
tLoopThenMove()
tClosureBack()
tSignature()
tOutOfUse()
tNoRoom()
tThreads()
tNewborn()
tThreadLocals()
tSuspended()
tAtCall()
tPending()
tExit()
when defined(linux):
  # with libc, which owns the threads and loads the libraries then
  allOpts = "-d:useLibc"
  tCode()
  tThreads()
tDynlib()
if failures > 0: quit $failures & " failures"
echo "live reload tests successful"
