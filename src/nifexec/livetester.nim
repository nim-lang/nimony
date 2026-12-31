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

import std / [os, osproc, strutils, syncio, streams, tables, algorithm, monotimes, times]
import ".." / nifasm / core / livestate
import ".." / lib / [nifcore, nifcoreparse]
import ".." / nifasm / image / [dwarf, framewalk]
import moves
when defined(linux):
  import std / importutils
  from std / posix import nil
  import child_linux {.all.}
elif defined(macosx): import child_macos {.all.}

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

proc checkTimes(answer: string; elapsed: float) =
  ## "applied in T ms (build T ms, link T ms, program stopped T ms)", in no more than was measured here.
  let words = answer.splitLines[0].multiReplace(("(", ""), (")", ""), (",", "")).splitWhitespace
  var t: seq[float] = @[]
  for i in 1 ..< words.len:
    if words[i] == "ms": t.add parseFloat(words[i-1])
  check t.len == 4 and min(t) >= 0 and t[0] <= elapsed and t[1] + t[2] + t[3] <= t[0] + 0.3,
    "the times do not add up: " & answer & " in " & formatFloat(elapsed, ffDecimal, 1)

proc reload(x: Live; src: string; flags = ""): (int, string) =
  writeFile x.source, src
  let start = getMonoTime()
  let (o, code) = execCmdEx(bin("nifexec") & " reload " & flags & " " & quoteShell(x.nif))
  if code == 0: checkTimes o, (getMonoTime() - start).inMicroseconds.float / 1000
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
  # nifasm fails: here because it cannot read the record
  let state = x.base & ".live.state"
  let good = readFile(state)
  writeFile state, good.replace("(live 8)", "(live 9)")
  x.expect(program("""echo "v4 ", n"""), 1, "v3 ", "nifasm failed, the program runs on unchanged",
           "unknown live-state version 9")
  writeFile state, good.replace("(tls ", "(tls x ")
  x.expect(program("""echo "v4 ", n"""), 1, "v3 ", "nifasm failed, the program runs on unchanged",
           "malformed live state")
  writeFile state, "live\t5\n"
  x.expect(program("""echo "v4 ", n"""), 1, "v3 ", "nifasm failed, the program runs on unchanged",
           "not a live state")
  writeFile state, good
  # or because the disk is full: what is written here is gone, without an error
  let patch = x.base & ".live.patch"
  removeFile patch
  createSymlink "/dev/null", patch
  x.expect(program("""echo "v4 ", n"""), 1, "v3 ", "nifasm failed, the program runs on unchanged",
           "cannot write all of")
  removeFile patch
  x.expect(program("""echo "v5 ", n"""), 0, "v5 ")
  x.stop

proc tCannotBuild() =
  # The build command does not get to run at all.
  var x = start("cannotbuild", program("""echo "v1 ", n"""))
  let log = x.base & ".live.response.log"
  createDir log                         # its output cannot be written
  x.expect(program("""echo "v2 ", n"""), 1, "v1 ", "the build failed, the program runs on unchanged",
           "cannot write its output")
  removeDir log
  x.expect(program("""echo "v3 ", n"""), 0, "v3 ")
  x.stop
  # No process can be started for it: on Linux the command is too long once the redirection is
  # in front of it, elsewhere `startProcess` asks for the current directory, which is gone.
  let dir = x.dir / "gone"
  createDir dir
  var cmd = x.buildCmd
  when defined(linux): cmd.add " #" & repeat('x', 131_071 - len("--build:") - cmd.len - 2)
  writeFile x.dir / "run.sh", "cd " & quoteShell(dir) & "\nexec " & bin("nifexec") & " run --build:" & quoteShell(cmd) &
    " " & quoteShell(x.nif) & " >" & quoteShell(x.dir / "out.txt") & " 2>" & quoteShell(x.dir / "err.txt") & "\n"
  removeFile x.dir / "out.txt"
  x.p = startProcess("/bin/sh", args = [x.dir / "run.sh"])
  while not fileExists(x.dir / "out.txt") or x.output.len == 0:
    if x.p.peekExitCode != -1: break
    sleep 5
  removeDir dir
  x.expect(program("""echo "v4 ", n"""), 1, "v3 ", "the build failed, the program runs on unchanged",
           "cannot start")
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

proc tChangedTypes() =
  # What is refused is told, one variable at a time.
  const
    rows = [
      ("bool", "false", "int8", "0'i8", "was (bool), now (i 8)"),
      ("uint32", "0'u32", "int32", "0'i32", "was (u 32), now (i 32)"),
      ("uint32", "0'u32", "uint64", "0'u64", "was (u 32), now (u 64)"),
      ("float32", "0'f32", "float", "0.0", "was (f 32), now (f 64)"),
      ("array[3, int]", "[1, 2, 3]", "array[2, int]", "[1, 2]", "was (array (i 64)3), now (array (i 64)2)"),
      ("array[3, int]", "[1, 2, 3]", "array[3, float]", "[1.0, 2.0, 3.0]", "was (array (i 64)3), now (array (f 64)3)"),
      ("nil ptr int", "nil", "nil ptr float", "nil", "was (ptr (i 64)), now (ptr (f 64))"),
      ("nil ptr int", "nil", "nil pointer", "nil", "was (ptr (i 64)), now (ptr (void))"),
      ("proc (x: int): int {.nimcall.}", "one", "proc (x, y: int): int {.nimcall.}", "two", "(i 64))) (result"),
      ("proc (x: int): int {.nimcall.}", "one", "proc (x: int): float {.nimcall.}", "other", "(f 64))) (clobber"),
      ("(int, bool)", "(1, true)", "(int, int8)", "(1, 1'i8)", "field `fld.1`: was (bool), now (i 8)")]
    procs = "proc one(x: int): int {.nimcall, noinline.} = x\n" &
            "proc two(x, y: int): int {.nimcall, noinline.} = x\n" &
            "proc other(x: int): float {.nimcall, noinline.} = 1.0\n"
  proc src(v: string; changed: int): string =
    var decls = procs
    var uses = "var used = 0\n"
    for i in 0 ..< rows.len:
      let (a, x, b, y, _) = rows[i]
      decls.add "var g" & $i & ": " & (if i == changed: b & " = " & y else: a & " = " & x) & "\n"
      uses.add "if addr(g" & $i & ") != nil: used += 1\n"
    program(uses & "echo \"" & v & " \", used, \" \", n", decls)
  let x = start("changedtypes", src("v1", -1))
  for i in 0 ..< rows.len:
    x.expect(src("v2", i), 3, "v1 " & $rows.len & " ", "refused: global variable `g" & $i & ".0.",
             "changed its type: ", rows[i][4])
  x.expect(src("v3", -1), 0, "v3 " & $rows.len & " ")
  x.stop

proc tree(code: string): Cursor =
  var b = parseFromBuffer(code, "m")
  result = beginRead(b)

proc tRecord() =
  # The parts of the record, without a program.
  testName = "record"
  const f = "(proctype (params (param (regs 1) (object (fld x.0 0 (u 8)) (fld y.0 1 (u 8))))) (result) (clobber))"
  let pair = fieldsOf(tree("(object (fld a.0 0 (i 64)) (fld f.0 8 " & f & ") (fld z.0 16 (ptr N.0.m)))"))
  check pair.len == 3 and pair[0][0] == "a.0" and pair[0][1] == 0 and sameType(pair[0][2], tree("(i 64)")) and
    pair[1][0] == "f.0" and pair[1][1] == 8 and sameType(pair[1][2], tree(f)) and
    pair[2][0] == "z.0" and pair[2][1] == 16 and sameType(pair[2][2], tree("(ptr N.0.m)")), "fieldsOf: " & $pair.len
  check fieldsOf(tree("(object)")).len == 0 and fieldsOf(tree("(union (fld a.0 0 (i 64)))")).len == 0, "fields of something else"
  check mentions(tree(f.replace("(u 8)", "(ptr N.0.m)")), "N.0.m") and not mentions(tree(f), "N.0.m") and
    not mentions(tree("(ptr N.0.m)"), "N.0"), "the names in a type"

  proc told(was, now, expected: string) =
    let d = difference(tree(was), tree(now))
    check d == expected, "difference: " & d
  told "(i 64)", "(f 64)", "was (i 64), now (f 64)"
  told "(object (fld a.0 0 (i 64)))", "(i 64)", "was (object (fld a.0 0 (i 64))), now (i 64)"
  told "(i 64)", "(object (fld a.0 0 (i 64)))", "was (i 64), now (object (fld a.0 0 (i 64)))"
  told "(object (fld a.0 0 (i 64)) (fld b.0 8 (object (fld x.0 0 (u 8)))) (fld c.0 16 (i 64)))",
       "(object (fld b.0 0 (object (fld x.0 0 (i 8)))) (fld c.0 8 (i 64)) (fld d.0 16 (i 64)))",
       "field `b.0`: field `x.0`: was (u 8), now (i 8), field `d.0` is new, field `a.0` is gone"
  told "(object (fld a.0 0 (i 64)) (fld b.0 8 (i 64)))", "(object (fld b.0 0 (i 64)) (fld a.0 8 (i 64)))",
       "its fields are in another order"

  proc held(typ, expected, why: string) =
    var all = initOrderedTable[string, bool]()
    pointees tree(typ), all
    var got = ""
    for k in all.keys: got.add k & ","
    check got == expected, "held " & why & ": " & got
  held "(ptr A.0.m)", "A.0.m,", "by a pointer"
  held "(ptr (ptr A.0.m))", "A.0.m,", "by a pointer to a pointer"
  held "(object (fld a.0 0 (ptr A.0.m)) (fld b.0 8 (array (ptr B.0.m) 2)) (fld c.0 24 (aptr C.0.m)))",
       "A.0.m,B.0.m,C.0.m,", "in an object"
  # what a proc takes and returns is not held; what comes after it is
  held "(object (fld f.0 0 (proctype (params (param (regs 1) (ptr A.0.m))) (result (param (regs 1) (ptr C.0.m))) " &
       "(clobber 1 2))) (fld d.0 8 (ptr D.0.m)))", "D.0.m,", "after a proc"

  # one digester for all of them, as in nifasm: what it remembers must not matter
  var digester = Digester()
  let (names, tags) = (newPool(), newTagPool())
  proc digest(code: string): string =
    var buf = parseFromBuffer("(stmts " & code & ")", "m", sharedPool = names, sharedTags = tags)
    result = bodyDigest(digester, beginRead(buf))
  proc same(a, b, why: string) = check digest(a) == digest(b), "two digests: " & why
  proc differ(a, b, why: string) = check digest(a) != digest(b), "one digest: " & why
  same "(proc :f.0.m (mov x.1 y.2) (use x.1))", "(proc :f.0.m (mov x.7 y.9) (use x.7))", "other numbers of temporaries"
  same "(proc :f.0.m (call f.0.m))", "(proc :f.1.m (call f.1.m))", "the number of the proc itself"
  differ "(proc :f.0.m (call f.0.m))", "(proc :f.1.m (call f.0.m))", "a proc that calls the one before it"
  differ "(mov x.1 y.2) (use x.1)", "(mov x.1 y.2) (use y.2)", "another temporary"
  differ "(mov x.1 5)", "(mov x.1 6)", "another number"
  differ "(mov x.1 1.5)", "(mov x.1 2.5)", "another float"
  differ "(mov x.1 -1.5)", "(mov x.1 -2.5)", "another negative float"
  differ "(mov x.1 0.0)", "(mov x.1 -0.0)", "the sign of zero"
  differ "(mov x.1 5)", "(mov x.1 5u)", "a number without a sign"
  differ "(call f.0.m)", "(call g.0.m)", "another global"
  differ "(call f.0.m)", "(call f.0.k)", "a global of another module"
  same "(call f.0.Iab.m) (ret)", "(call f.0.Iab.k) (ret)", "the module an instantiation was made in"
  differ "(call f.0.Iab.m)", "(call f.0.Icd.m)", "another instantiation"
  differ "(str \"a (b.1\") (mov x.1 1)", "(str \"a (b.2\") (mov x.1 1)", "text that looks like a name"
  differ "(str \"a\") (use 1)", "(str \"a\") (use 2)", "what comes after a text"
  differ "(a (b 1) 2)", "(a (b 1 2))", "where a tree ends"
  differ "(add 1 2)", "(sub 1 2)", "another instruction"

  check isCoroState("f`s0.1.m") and isCoroState("f`s9"), "a state of a coroutine"
  check not isCoroState("f`s") and not isCoroState("f`sx") and not isCoroState("fs0"), "not a state"
  check coroOf("f`s0.1.m") == "f" and coroOf("f`coro.0.m") == "f", "the proc of a state and of a frame"
  check isCoroFrame("`coro.f.0.m") and not isCoroFrame("coro.f.0.m"), "the frame of a coroutine"
  check bindingOf("f`late1xk.0.m") == "1xk" and bindingOf("f.0.m") == "", "which external proc a name stands for"
  check liveName("f.0.Iab.m") == "f.0.Iab" and liveName("f.0.m") == "f.0.m", "the name of an instantiation"

  # which proc of the record a new one is
  proc matched(old, new: openArray[(string, string, string)]; gone = ""): string =
    ## Name, signature and body of each.
    var (a, b) = (LiveState(), LiveState())
    for (n, sig, body) in old: a.procs[n] = LiveProc(sig: tree("(" & sig & ")"), body: body)
    for (n, sig, body) in new: b.procs[n] = LiveProc(sig: tree("(" & sig & ")"), body: body)
    if gone.len > 0: a.gone[gone] = true
    var problems: seq[string] = @[]
    var notes: seq[string] = @[]
    let names = matchProcs(a, b, problems, notes)
    if problems.len > 0: return "?"
    result = if notes.len > 0: "twice: " else: ""
    for n in b.procs.keys: result.add names.getOrDefault(n, n) & " "
  let (f0, f1) = ("f.0.m", "f.1.m")
  check matched([(f0, "s", "A")], [(f0, "s", "B")]) == "f.0.m ", "a proc that changed"
  check matched([(f0, "s", "A")], [(f1, "s", "A")]) == "f.0.m ", "another number"
  check matched([(f0, "s", "A")], [(f0, "s", "B"), (f1, "s", "A")]) == "f.1.m f.0.m ", "one more in front"
  check matched([(f0, "s", "A")], [(f0, "t", "B"), (f1, "s", "C")]) == "f.1.m f.0.m ", "a signature tells"
  check matched([(f0, "s", "A")], [(f0, "s", "B"), (f1, "s", "C")]) == "?", "one more and a change"
  check matched([(f0, "s", "A")], [(f0, "s", "A"), (f1, "s", "A")]) == "twice: f.0.m f.1.m ", "one more with the same content"
  check matched([(f0, "s", "A")], [(f0, "t", "A"), (f1, "s", "A")]) == "f.1.m f.0.m ", "the same content, but another signature"
  check matched([(f0, "s", "A"), (f1, "s", "A")], [(f0, "s", "A"), (f1, "s", "A")]) == "f.0.m f.1.m ", "both were there"
  check matched([(f0, "s", "A"), (f1, "s", "B")], [(f0, "s", "C"), (f1, "s", "D")]) == "f.0.m f.1.m ", "two changes"
  check matched([(f0, "s", "A"), (f1, "s", "B")], [(f0, "s", "B"), (f1, "s", "A")]) == "f.1.m f.0.m ", "another order"
  check matched([(f0, "s", "A"), (f1, "s", "B")], [(f0, "s", "C")], f0) == "f.1.m ", "one is gone"
  check matched([(f0, "s", "A"), (f1, "s", "B")], [(f0, "s", "B"), (f1, "s", "C")], f0) == "f.1.m f.2.m ",
    "the name of one that is gone is not taken"
  check matched([(f0, "s", "A"), (f1, "s", "B")], [(f0, "s", "B"), (f1, "s", "A")], f0) == "f.1.m f.0.m ", "it comes back"
  check matched([("main.0", "s", "A")], [("main.0", "s", "B")]) == "main.0 ", "a name without a module"
  check matched([(f0, "s", "A")], [(f0, "s", "B"), (f1, "s", "C")], f0) == "f.0.m f.1.m ", "it was the only one"
  check matched([(f0, "s", "A"), (f1, "s", "B")], [(f0, "s", "C"), (f1, "s", "D"), ("f.2.m", "s", "A"), ("f.3.m", "s", "B")]) ==
    "f.2.m f.3.m f.0.m f.1.m ", "two more in front"
  check matched([(f0, "s", "A"), (f1, "t", "B")], [(f0, "u", "C"), (f1, "t", "B")]) == "f.0.m f.1.m ", "another signature"
  check matched([(f1, "s", "A"), (f0, "s", "A")], [(f0, "s", "A"), (f1, "s", "A")]) == "f.0.m f.1.m ", "the same name first"
  check matched([(f0, "s", "A"), (f1, "s", "A")], [(f0, "s", "A")], f0) == "f.1.m ", "the one that is still there first"
  let f2 = "f.2.m"
  check matched([(f0, "s", "A"), (f1, "t", "B"), (f2, "t", "C")], [(f0, "t", "D"), (f1, "t", "B"), (f2, "t", "C")]) ==
    "f.0.m f.1.m f.2.m ", "one more with the signature of others, under a number whose proc is gone"
  check matched([(f0, "s", "A"), (f1, "t", "B")], [(f0, "s", "A"), (f1, "u", "C")]) == "f.0.m f.1.m ",
    "the last one gets a signature of its own"
  var ordered = ""
  for k in inSourceOrder(toOrderedTable([(f1, LiveProc()), ("f.10.m", LiveProc()), ("a", LiveProc()), (f0, LiveProc())])).keys:
    ordered.add k & " "
  check ordered == "f.0.m f.1.m f.10.m a ", "by their numbers: " & ordered
  check not sameType(tree("(a (b 1) 2)"), tree("(a (b 1 2) 2)")) and not sameType(tree("(a (b 1 2) 2)"), tree("(a (b 1) 2)")),
    "where a part of a type ends"

  # a slot of a method table
  proc slots(was, now: string; first = "c.0.m"): bool =
    var (a, b) = (LiveState(), LiveState())
    a.procs["f.0.m"] = LiveProc(sig: tree(was))
    b.procs["f.1.m"] = LiveProc(sig: tree(now))
    sameSlots(a, b, @["c.0.m", "mt.0", "f.0.m"], @[first, "mt.0", "f.1.m"])
  proc sig(self: string; more = ""; tail = "(noclobber)"): string =
    "(proctype (params (param (regs 1) " & self & ")" & more & ") (result)" & tail & ")"
  const (own, arg) = ("(ptr A.0.m)", " (param (regs 2) (i 64))")
  check slots(sig(own), sig("(ptr B.0.m)")) and slots(sig(own, arg), sig(own, arg)), "the class is another one"
  check not slots(sig(own), sig(own, arg)) and not slots(sig(own, arg), sig(own)), "another number of arguments"
  check not slots(sig(own), sig("(i 64)")) and not slots(sig("(i 64)"), sig(own)), "an object that is no pointer"
  check not slots(sig(own), sig(own, tail = "")) and not slots(sig(own, tail = ""), sig(own)), "a type that ends before"
  check not slots(sig(own), sig(own), "d.0.m"), "what is in front of the methods"

  var renamed = LiveState()
  renamed.procs["a"] = LiveProc(uses: LiveUses(names: @[(3, "a"), (5, "b"), (7, "c")]))
  renamed.classes["k"] = @["a", "b"]
  renameProcs renamed, {"a": "x", "b": "y"}.toOrderedTable
  check renamed.procs.getOrDefault("x").uses.names == @[(3, "x"), (5, "y"), (7, "c")] and
    renamed.classes.getOrDefault("k") == @["x", "y"], "the new names everywhere"
  check sharesPlace(tree("(object (fld a.0 0 (i 64)) (fld b.0 8 (object (fld x.0 0 (i 64)) (fld y.0 0 (i 64)))))")) and
    not sharesPlace(tree("(object (fld a.0 0 (i 64)) (fld b.0 8 (object (fld x.0 0 (i 64)))))")), "fields over each other"
  proc kinds(a, b: string): bool = sameKind(tree(a), tree(b))
  check kinds("(params (ptr `coro.f.0.m) (i 8))", "(params (ptr `coro.f.12.m) (i 8))") and
    not kinds("(ptr `coro.f.0.m)", "(ptr `coro.g.0.m)") and not kinds("(ptr T.0.m)", "(ptr T.1.m)") and
    not kinds("(ptr `coro.f.0.m)", "(ptr `coro.f.0.k)") and not kinds("(a)", "(a 1)") and not kinds("(a 1)", "(a)") and
    not kinds("(a)", "(b)") and not kinds("(a 1)", "(a 2)") and not kinds("(a \"x\")", "(a \"y\")") and
    not kinds("(a \"1\")", "(a 1)"), "signatures of the same kind"
  for (a, b) in [("f.0", "f.0.m"), ("`coro.f", "`coro.f.0.m"), ("`coro.f.0", "`coro.f.0.m"), ("`coro.f.0.m", "`coro.f.1.k")]:
    check not kinds("(ptr " & a & ")", "(ptr " & b & ")") and not kinds("(ptr " & b & ")", "(ptr " & a & ")"),
      a & " and " & b & " are the same kind"
  check not sameType(tree("(ptr `coro.f.0.m)"), tree("(ptr `coro.f.12.m)")), "a frame is a type"

  # what is written is read
  var s = LiveState(enabled: true, bssVaddr: 4096'u64, tlsBlockOff: 1, tlsUsed: 2, tlsEnd: 3, textNext: 8192'u64, dataNext: 5)
  s.gvars["g"] = LiveVar(off: 6, typ: tree("(i 64)"), binds: "1xk")
  s.tvars["t"] = LiveVar(off: 7, typ: tree("(ptr N.0.m)"))
  s.procs["p"] = LiveProc(vaddr: 9'u64, size: 10, body: "b", sig: tree("(proctype (params) (result) (clobber 1))"),
                          uses: LiveUses(loops: @[(1, 5)], names: @[(3, "p"), (9, "f.0.m")]),
                          frame: @[FrameRow(at: 0, cfaOff: 8), FrameRow(at: 4, cfaOff: 0)],
                          loops: @[LiveLoop(first: 1, size: 4, room: 2, state: "7/8")])
  # what C calls something can be anything, and some of it is not a symbol in NIF
  for name in ["`ini.0.m", "f.0.Iab", "main.0", "a.", ".b", "a b.c", "x@@GLIBC_2.14", "(\"\\\n", "7.1", "-1.5"]:
    s.procs[name] = LiveProc(body: name)
  s.classes["k"] = @["f.0.m", "12"]
  s.casts["c"] = true
  s.gone["p"] = true
  s.libs["1xk"] = @["a.so", "b.so", "f"]
  s.ranges["R"] = @["0", "9"]
  s.started["g"] = "1+2"
  s.types["y"] = tree("(object)")
  s.types["z"] = tree("(void)")
  s.enums["e"] = {"first": 0'i64, "last": 11'i64}.toOrderedTable
  s.externs["x"] = 12'u64
  s.tables = @[("k", 8'u64), ("k", 16'u64)]
  let path = getCurrentDir() / "nimcache" / "live" / "record.nif"
  createDir path.parentDir
  save s, path
  let r = load(path)
  check r.enabled and r.patching and r.path == path, "what a loaded record is for"
  check (r.bssVaddr, r.tlsBlockOff, r.tlsUsed, r.tlsEnd, r.textNext, r.dataNext) == (4096'u64, 1, 2, 3, 8192'u64, 5),
    "the numbers of the record"
  proc same(a, b: LiveVar): bool = a.off == b.off and a.binds == b.binds and sameType(a.typ, b.typ)
  proc same(a, b: LiveProc): bool =
    a.vaddr == b.vaddr and a.size == b.size and a.body == b.body and a.uses == b.uses and a.frame == b.frame and
      a.loops == b.loops and (if cursorIsNil(b.sig): a.sig.kind == DotToken else: sameType(a.sig, b.sig))
  proc same(a, b: Cursor): bool = sameType(a, b)
  proc same[T](a, b: OrderedTable[string, T]): bool =
    result = a.len == b.len
    for k, v in b:
      if not a.hasKey(k) or not same(a.getOrDefault(k), v): return false
  check same(r.gvars, s.gvars) and same(r.tvars, s.tvars) and same(r.types, s.types), "the types of the record"
  check same(r.procs, s.procs), "the procs of the record"
  check r.casts == s.casts and r.enums == s.enums and r.externs == s.externs and r.classes == s.classes and
    r.gone == s.gone and r.libs == s.libs and r.ranges == s.ranges and r.started == s.started and r.tables == s.tables, "the tables of the record"

proc tMoves() =
  # Whether a global can move, without a program: positions are relative to the proc.
  testName = "moves"
  const inUse = "is being executed and goes on to use "
  proc sees(stop: int; name: string; loops: seq[(int, int)] = @[]): LiveUses =
    LiveUses(loops: loops, names: @[(stop, name)])
  proc code(start: int; name: string; uses: LiveUses; next = 0; generation = 0): OldCode =
    OldCode(start: uint64(start), stop: uint64(start + 100), name: name, uses: uses,
            next: uint64(next), generation: generation)
  proc checker(code: varargs[OldCode]): Checker =
    # something else on both sides, so that every address in between is looked at
    initChecker(@code & @[OldCode(start: 7000, stop: 7100, name: "last")],
                @[Move(old: 500, size: 8, name: "low"), Move(old: 5000, size: 16, name: "g")], @["T"])
  proc stopped(uses: LiveUses; at: int): string =
    var k = checker(code(1000, "f", uses))
    onStack(k, @[uint64(1000 + at)])

  check stopped(sees(60, "g"), 59) == "`f` " & inUse & "`g`", "a use to come: " & stopped(sees(60, "g"), 59)
  check stopped(sees(60, "g"), 60) == "", "a use that is over"
  check stopped(sees(5, "g"), 4) != "" and stopped(sees(60, "T"), 0) != "", "a short position, a type"
  check stopped(sees(60, "h"), 0) == "" and stopped(LiveUses(), 0) == "", "nothing that changes"
  # in a loop all of its uses are to come, but not what is before it
  for at in [11, 30, 50]: check stopped(sees(11, "g", @[(10, 50)]), at - 1) != "", "in the loop at " & $(at - 1)
  check stopped(sees(11, "g", @[(10, 50)]), 50) != "" and stopped(sees(11, "g", @[(10, 50)]), 51) == "", "the end of a loop"
  check stopped(sees(10, "g", @[(10, 50)]), 30) == "" and stopped(sees(5, "g", @[(10, 50)]), 30) == "", "a use before the loop"
  check stopped(sees(3, "g", @[(1, 5)]), 4) != "" and stopped(sees(11, "g", @[(0, 5), (10, 50)]), 30) != "", "a short loop, the second loop"
  # what belongs to the proc
  check stopped(sees(200, "g"), 0) != "" and stopped(sees(200, "g"), 99) != "", "the ends of a proc"
  check stopped(sees(200, "g"), -1) == "" and stopped(sees(200, "g"), 100) == "", "next to a proc"

  # calls: to the newest version, unless there is none
  proc calls(code: varargs[OldCode]): string =
    var k = checker(code)
    onStack(k, @[1001'u64])
  let f = code(1000, "f", LiveUses(names: @[(10, "f"), (20, "h"), (30, "k")]))
  check calls(f, code(1200, "h", sees(0, "g"))) == "`h` " & inUse & "`g`", "a callee"
  check calls(f, code(1200, "h", sees(5, "f")), code(1400, "k", sees(0, "g"))) != "", "the second callee"
  check calls(f, code(1200, "h", sees(0, "g"), next = 9000)) == "", "a callee with a new version"
  check calls(f, code(1200, "h", sees(5, "f"), next = 1400), code(1400, "h", sees(0, "g"), generation = 1)) != "",
    "a callee whose newer version is old, too"
  check calls(f, code(1200, "h", sees(0, "g"), generation = 1)) == "", "a proc of another generation"

  check calls(f, code(800, "h", sees(0, "g"))) != "", "a callee at the lowest address"
  block:
    var last = initChecker(@[f, code(1200, "h", sees(0, "g"))], @[Move(old: 5000, size: 16, name: "g")], @[])
    check onStack(last, @[1001'u64]) != "", "a callee at the highest address"
  block:
    var first = checker(code(1000, "f", LiveUses(), next = 1200), code(1200, "f", sees(60, "g"), generation = 1))
    check onStack(first, @[1000'u64]) != "", "the address of the first proc, whose next version is old, too"

  # The next round of a loop is in the next version of the proc: `f` from 40 on, which is
  # in its loop there. That one is old by now, unless its loop leads on.
  proc goesOn(at: int; uses: LiveUses; further: varargs[Loop]): string =
    let first = Loop(enter: 1008, start: 1010, stop: 1050, next: 1240, generation: 1)
    var k = initChecker(@[code(1000, "f", LiveUses(loops: @[(10, 50)]), next = 1200),
                          code(1200, "f", uses, next = 9000, generation = 1), code(7000, "last", LiveUses())],
                        @[Move(old: 5000, size: 16, name: "g")], @[], @[first] & @further)
    onStack(k, @[uint64(1000 + at)])
  for at in [5, 30, 50]:
    check goesOn(at, sees(60, "g")) == "`f` " & inUse & "`g`", "the next version of the loop, from " & $at
  check goesOn(51, sees(60, "g")) == "", "after the loop"
  check goesOn(30, sees(39, "g")) == "" and goesOn(30, sees(60, "h")) == "", "what the next version does not get to"
  check goesOn(30, sees(39, "g", @[(35, 60)])) != "", "the next version comes there again"
  check goesOn(30, sees(60, "g"), Loop(enter: 1240, start: 1242, stop: 1260, next: 9040, generation: 2)) == "",
    "the loop leads to the newest version"

  # pointers
  const held = "a proc that is being executed holds a pointer to "
  var k = checker(code(1000, "f", sees(60, "h")), code(1200, "h", sees(60, "g")), code(1400, "k", sees(60, "g"), next = 9000))
  for (w, name) in [(500, "low"), (507, "low"), (5000, "g"), (5015, "g")]:
    check onStack(k, @[1099'u64, uint64(w)]) == held & "`" & name & "`", "on the stack: " & $w
    check inMemory(k, [1001'u64, uint64(w)]) == "there is a pointer to `" & name & "` in memory", "in memory: " & $w
  for w in [0, 499, 508, 4999, 5016, 8000]:
    check onStack(k, @[uint64(w)]) == "" and inMemory(k, [uint64(w)]) == "", "not a pointer to a global: " & $w
  k = checker(code(1000, "f", sees(0, "g")), code(1200, "h", sees(60, "g"), next = 9000))
  const old = "`f` can still be called in its old version, which "
  check inMemory(k, [1000'u64]) == old & "uses `g`", "a closure"
  check inMemory(k, [999'u64, 1001, 1200]) == "", "no closure of the old version"
  # on the stack it is the same as long as it does not run
  check onStack(k, @[1000'u64]) == old & "uses `g`", "a proc as a value"
  check onStack(k, @[1200'u64]) == "", "a proc with a new version as a value"
  check onStack(k, @[1201'u64]) == "`h` " & inUse & "`g`", "a proc with a new version that runs"
  k = checker(f, code(1200, "h", sees(0, "g")))
  check inMemory(k, [1000'u64]) == old & "gets to `h`, which uses `g`", "a closure and a callee"

  # a state of a `.passive` proc: the call is suspended there, or it runs
  proc state(start: int; uses: LiveUses): OldCode =
    result = code(start, "p`s1.0.m", uses)
    result.passive = "p"
  const suspended = "a suspended call of `p` can still go on in its old version, which "
  k = checker(state(1000, sees(60, "g")))
  check inMemory(k, [1000'u64]) == suspended & "uses `g`", "a suspended call"
  check onStack(k, @[1000'u64]) == suspended & "uses `g`", "a suspended call on its way"
  check onStack(k, @[1001'u64]) == "`p` " & inUse & "`g`", "a state that runs"
  check inMemory(k, [1001'u64]) == "", "no suspended call"
  k = checker(state(1000, sees(60, "h")), code(1200, "h", sees(0, "g")))
  check inMemory(k, [1000'u64]) == suspended & "gets to `h`, which uses `g`", "a suspended call and a callee"

proc record(x: Live): LiveState =
  load(x.base & ".live.state")

proc tUses() =
  # What the record says a proc still gets to see, and until where.
  const
    types = "type\n  Inner = object\n    a: int\n  Outer = object\n    i: Inner\n"
    decls = """
var g1 = Outer(i: Inner(a: 1))
var g2 = 5
var g3 = 7
proc callee(x: int): int {.noinline.} =
  {.cast(assumeSync).}:
    result = x + g3
proc byValue(o: Outer): int {.noinline.} = o.i.a
proc byPtr(p: ptr Inner): int {.noinline.} = p[].a
proc giveBack(): Outer {.noinline.} = Outer(i: Inner(a: 3))
proc locals(): int {.noinline.} =
  {.cast(assumeSync).}:
    var o = Outer(i: Inner(a: n))
    let p = addr o
    result = p.i.a
    g2 = result
    result += callee(result)
proc loops(): int {.noinline.} =
  {.cast(assumeSync).}:
    result = g2
    for i in 0 ..< n:
      result += g3
      var j = 0
      while j < 3:
        result += g1.i.a
        inc j
    result += callee(result)
proc ignores(p: ptr Inner): int {.noinline.} = callee(1)
proc late(): int {.noinline.} =
  {.cast(assumeSync).}:
    var o = Outer(i: Inner(a: n))
    result = callee(1)
    result += o.i.a
proc twoLoops(): int {.noinline.} =
  {.cast(assumeSync).}:
    result = 0
    while result < 3: result += callee(1)
    g2 = result
    while result < 9: result += callee(1)
"""
    body = "let sum = locals() + loops() + byValue(g1) + byPtr(addr g1.i) + giveBack().i.a +\n  ignores(addr g1.i) + late() + twoLoops()\n" &
           "echo sum > 0, \" \", n"
  let x = start("uses", program(body, decls, types))
  let r = x.record
  proc usesOf(name: string): (seq[(int, int)], OrderedTable[string, int]) =
    ## The loops of the proc, and the end of the last use of each name.
    result = (@[], initOrderedTable[string, int]())
    for full, p in r.procs:
      if not full.startsWith(name & ".0."): continue
      result[0].add p.uses.loops
      for (stop, used) in p.uses.names:
        check stop > 0 and stop <= p.size, name & ": a use outside of it: " & $p.uses.names
        result[1][used.split('.')[0]] = stop
  proc names(name: string): string =
    var all: seq[string] = @[]
    for k in usesOf(name)[1].keys: all.add k
    all.sort
    result = all.join(" ")
  for (name, expected) in [("callee", "g3"), ("byValue", "Outer"), ("byPtr", "Inner"),                           ("giveBack", "Inner Outer"), ("locals", "Inner Outer callee g2 n"),
                           ("loops", "Outer callee g1 g2 g3 n")]:
    check names(name) == expected, name & " uses " & names(name) & " instead of " & expected
  check usesOf("late")[1]["Outer"] > usesOf("late")[1]["callee"], "a local that is used after a call"
  check usesOf("ignores")[1].getOrDefault("Inner") > usesOf("ignores")[1]["callee"], "a parameter without a use"
  check usesOf("twoLoops")[0].len == 2, "two loops: " & $usesOf("twoLoops")[0]
  let l = usesOf("locals")
  check l[0].len == 0 and l[1]["n"] < l[1]["g2"] and l[1]["g2"] < l[1]["callee"], "the order of uses: " & $l
  let (loops, u) = usesOf("loops")
  check loops.len == 1, "only the outermost loop counts: " & $loops
  let (first, last) = loops[0]
  check u["g2"] <= first and first < last and last < u["callee"], "before and after the loop: " & $loops & $u
  for name in ["g3", "g1"]: check first < u[name] and u[name] <= last, name & " is used in the loop: " & $loops & $u
  x.stop

proc tAliases() =
  # `State` is a name for the current version of the type. The variable of the
  # older version stays; one that changes its type through the alias keeps its
  # value; a pointer that does so is refused.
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
  x.expect(src("v3", "V2", "var first = State(a: 4)\n", "first.a"), 0, "v3 3 ",
           "global variable `first.0.", "has a new layout and keeps its value; new: `b.0`")
  x.stop
  # its address is somewhere, as a number
  const held = "var held = cast[uint](addr first)\n"
  let h = start("aliasheld", src("v1", "V1", one & held, "first.a + int(held shr 63)"))
  h.expect(src("v2", "V2", "var first = State(a: 4)\n" & held, "first.a + int(held shr 63)"), 3, "v1 3 ",
           "there is a pointer to `first.0.")
  h.stop
  const list = "type Node = ref object\n  state: nil ptr State\nvar node = Node(state: nil)\n"
  let y = start("aliasptr", src("v1", "V1", list, "node.state == nil"))
  y.expect(src("v2", "V2", list, "node.state == nil"), 3, "v1 true ", "refused: ", "ptr V1.0.", "ptr V2.0.")
  y.stop
  const wrapped = "type Secret = distinct State\nvar secret = Secret(State(a: 5))\n"
  let z = start("aliasdistinct", src("v1", "V1", wrapped, "State(secret).a"))
  z.expect(src("v2", "V2", wrapped, "State(secret).a"), 0, "v2 5 ",
           "global variable `secret.0.", "has a new layout and keeps its value")
  z.stop
  const pointed = "type\n  Secret = distinct State\n  Node = ref object\n    secret: nil ptr Secret\n" &
                  "var node = Node(secret: nil)\n"
  let w = start("aliasdistinctptr", src("v1", "V1", pointed, "node.secret == nil"))
  w.expect(src("v2", "V2", pointed, "node.secret == nil"), 3, "v1 true ", "refused: ", "ptr V1.0.", "ptr V2.0.")
  w.stop
  # only the memory of the `ref` itself tells about it
  const boxed = "type Secret = distinct State\nproc make(): ref Secret {.noinline.} =\n  new result\n  result[] = Secret(State(a: 6))\n" &
                "var box = make()\n"
  let u = start("aliasref", src("v1", "V1", boxed, "State(box[]).a"))
  u.expect(src("v2", "V2", boxed, "State(box[]).a"), 3, "v1 6 ", "refused: type `", "field `b.0` is new",
           "The program can have a `ref` to it")
  u.expect(src("v3", "V1", boxed, "State(box[]).a"), 0, "v3 6 ")
  u.stop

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

proc tBranches() =
  # The branches of a `case` lie over each other, and nobody knows which one is in use.
  proc src(v, common, round, square: string): string =
    program("echo \"" & v & " \", cake.width, \" \", other.height, \" \", n",
            "var cake = Cake(shape: round, width: 7)\nvar other = Cake(shape: square, side: 1, height: 9)\n",
            "type\n  Shape = enum round, square\n  Cake = object\n" & common.indent(4) & "\n    case shape: Shape\n    of round:\n" &
            round.indent(6) & "\n    of square:\n" & square.indent(6) & "\n")
  const why = "share their place"
  let x = start("branches", src("v1", "price: int", "width: int", "side: int\nheight: int"))
  x.expect(src("v2", "price: int", "layers: int\nwidth: int", "side: int\nheight: int"), 3, "v1 7 9 ", "refused: global variable", why)
  x.expect(src("v3", "price: int", "width: int\nlayers: int", "side: int\nheight: int"), 3, "v1 7 9 ", why)
  x.expect(src("v4", "price: int", "width: int", "height: int\nside: int"), 3, "v1 7 9 ", why)
  # all of them move by the same distance, or the new one is behind all others
  x.expect(src("v5", "weight: float\nprice: int", "width: int", "side: int\nheight: int"), 0, "v5 7 9 ", "new: `weight.0`")
  x.expect(src("v6", "weight: float\nprice: int", "width: int", "side: int\nheight: int\ndepth: int"), 0, "v6 7 9 ", "new: `depth.0`")
  x.stop
  # an array that would get longer into the other branch
  let y = start("brancharray", src("v1", "price: int", "width: int\nl: array[2, int]", "side: int\nheight: int\ndepth: array[2, int]"))
  y.expect(src("v2", "price: int", "width: int\nl: array[3, int]", "side: int\nheight: int\ndepth: array[2, int]"), 3, "v1 7 9 ", why)
  y.stop

proc tDefaultValue() =
  # The default value of a new field is only there if the initial value of the variable is a
  # constant. If not, the answer says that the field is zero.
  proc src(v, more, show: string): string =
    program("echo \"" & v & " \", made.a, \" \", fixed.a, " & show & "\" \", n",
            "proc make(): int {.noinline.} = 3\nvar made = Pair(a: make())\nvar fixed = Pair(a: 4)\n",
            "type Pair = object\n  a: int\n" & more)
  let x = start("defaultvalue", src("v1", "", ""))
  let (code, answer) = x.reload(src("v2", "  b: int = 10\n", "\" \", made.b, \" \", fixed.b, "))
  check code == 0 and x.nextLine.startsWith("v2 3 4 0 10 "), answer
  for line in answer.splitLines:
    if "`made.0." in line and "new layout" in line:
      check line.endsWith("new: `b.0`, zeroed even if the type has a default value"), line
    elif "`fixed.0." in line and "new layout" in line: check line.endsWith("new: `b.0`"), line
  check answer.count("has a new layout") == 2, answer
  x.stop

proc tArrayGrows() =
  # An array keeps the elements it has when it gets more behind them.
  proc src(v: string; index = "0..2"; elem = "int"; color = "red, green"; last = "2"): string =
    program("echo \"" & v & " \", int(list[1]), int(list[" & last & "]), count[green], count[high(Color)], st.a[1], st.after, ord(green in some), \" \", n",
            "proc seven(): int {.noinline.} = 7\n" &
            "var list: array[" & index & ", " & elem & "]\nlist[1] = " & elem & "(seven())\n" &
            "var count: array[Color, int]\ncount[green] = seven()\n" &
            "var st = State(after: seven())\nst.a[1] = seven()\nvar some: set[Color]\nsome.incl green\n",
            "type\n  Color = enum " & color & "\n  State = object\n    a: array[Color, int]\n    after: int\n")
  let x = start("arraygrows", src("v1"))
  # the elements would all get another index
  x.expect(src("v2", "1..3"), 3, "v1 7077771 ", "refused: the index of an array of `list.0.", "starts at 1 now and started at 0")
  x.expect(src("v2", "1..8"), 3, "v1 ", "refused: the index of an array of `list.0.")
  x.expect(src("v2", color = "blue = -1, red, green"), 3, "v1 ", "refused: the index of an array of `count.0.",
           "refused: the index of an array of `State.0.", "starts at -1 now in `a.0` and started at 0",
           "refused: the values of a `set` of `some.0.")
  # fewer, and other ones
  x.expect(src("v2", "0..1", last = "1"), 3, "v1 ", "refused: global variable `list.0.", "changed its type")
  x.expect(src("v2", "0..4", "float"), 3, "v1 ", "refused: global variable `list.0.", "changed its type")
  let (code, answer) = x.reload(src("v3", "0..4", color = "red, green, blue", last = "4"))
  check code == 0 and x.nextLine.startsWith("v3 7070771 "), answer
  for (name, what) in [("list", "it has more elements, zeroed"), ("count", "it has more elements, zeroed"),
                       ("st", "the array `a.0` has more elements, zeroed")]:
    var said = false
    for line in answer.splitLines:
      if "`" & name & ".0." in line and line.endsWith("keeps its value; " & what): said = true
    check said, name & ": " & answer
  x.stop

  proc ranges(v, len, values: string): string =
    program("echo \"" & v & " \", int(r[1]), \" \", n", "var r: array[" & len & ", R] = [R(1), R(3)" & values & "]\n",
            "type R = range[1..5]\n")
  let y = start("arraynozero", ranges("v1", "2", ""))
  y.expect(ranges("v2", "3", ", R(2)"), 3, "v1 3 ", "refused: global variable `r.0.", "has new elements and would be zero")
  y.stop

  proc fields(v, elems: string; one = "int"; some = ""; bits = "uint8"): string =
    program("echo \"" & v & " \", st.after, \" \", ord(" & bits & "(3) in s), \" \", n",
            "var st = State(after: 7)\nvar x: " & one & "\nvar s: set[" & bits & "]\ns.incl " & bits & "(3)\nif addr(x) == nil: quit 1\n",
            "type\n  Color = enum red, green\n  State = object\n    after: int\n    a: array[" & elems & ", int]\n" & some)
  let z = start("arrayinside", fields("v1", "4"))
  z.expect(fields("v2", "2"), 3, "v1 7 1 ", "refused: global variable `st.0.", "changed its type")
  z.expect(fields("v3", "4", one = "array[2, int]"), 3, "v1 7 1 ", "refused: global variable `x.0.", "changed its type")
  z.expect(fields("v4", "4", bits = "int8"), 3, "v1 7 1 ", "refused: the values of a `set` of `s.0.")
  z.expect(fields("v5", "4", some = "    some: set[Color]\n"), 0, "v5 7 1 ", "new: `some.0`")
  z.stop

proc tLayoutSeen() =
  # The layout can only change where nobody sees the old one.
  proc src(v, fields, decl, body: string; main = "step()"; tail = ""): string =
    program(body & "\necho \"" & v & " \", state.a, \" \", n" & tail, "var state = State(a: 3)\n" & decl,
            "type State = object\n" & fields.indent(2) & "\n", main)
  const
    one = "a: int"
    two = "b: int\na: int"
  block:
    const decl = "var all: seq[State] = @[State(a: 1)]\n"
    let x = start("layoutseq", src("v1", one, decl, "all[0].a += 1"))
    x.expect(src("v2", two, decl, "all[0].a += 1"), 3, "v1 3 ", "refused: ")
    x.expect(src("v3", one, decl, "all[0].a += 1"), 0, "v3 3 ")
    x.stop
  block:
    const decl = "type Node = ref object\n  s: State\nvar node = Node(s: State(a: 1))\n"
    let x = start("layoutref", src("v1", one, decl, "node.s.a += 1"))
    x.expect(src("v2", two, decl, "node.s.a += 1"), 3, "v1 3 ", "refused: ")
    x.stop
  block:
    # an address the types do not tell about
    const decl = "var address: nil pointer = nil\naddress = addr state\n"
    let x = start("layoutpointer", src("v1", one, decl, "discard"))
    x.expect(src("v2", two, decl, "discard"), 3, "v1 3 ", "refused: no moment was found",
             "global variable `state.0.", "in memory")
    x.expect(src("v3", one, decl, "discard"), 0, "v3 3 ")
    x.stop
  block:
    # `main` goes on to use a value of the old layout
    const uses = "{.cast(assumeSync).}:\n  var mine = state\n  step()\n  if mine.a != 3: quit 5"
    let x = start("layoutmain", src("v1", one, "", "discard", uses))
    x.expect(src("v2", two, "", "discard", uses), 3, "v1 3 ", "refused: no moment was found",
             "`main.0.", "is being executed and goes on to use")
    x.expect(src("v3", one, "", "discard", uses), 0, "v3 3 ")
    x.stop
  block:
    # `step` sleeps most of the time and uses the global afterwards: it takes some attempts
    let x = start("layoutbusy", src("v1", one, "", "discard", tail = "\nsleep 40\nstate.a += 0"))
    var fields = one
    for i in 2 .. 9:
      let v = "v" & $i
      fields = "f" & v & ": int\n" & fields
      x.expect(src(v, fields, "", "discard", tail = "\nsleep 40\nstate.a += 0"), 0, v & " 3 ", "keeps its value")
    x.stop
  block:
    # no variable has it, only procs that return
    proc local(v, fields: string): string =
      program("let l = make(n)\necho \"" & v & " \", l.a - n, \" \", n",
              "proc make(x: int): Local {.noinline.} = Local(a: x)\n",
              "type Local = object\n" & fields.indent(2) & "\n")
    let x = start("layoutlocal", local("v1", one))
    x.expect(local("v2", two), 0, "v2 0 ")
    x.expect(local("v3", "b: string"  & "\na: int"), 0, "v3 0 ")
    x.expect(local("v4", one), 0, "v4 0 ")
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

proc tParts() =
  # Every field keeps its own value, whatever its size and wherever it goes.
  proc src(v, fields: string): string =
    program("if n == 1:\n  state.flag = true\n  state.small = 7'i8\necho \"" & v & " \", state.a, state.b, state.c, " &
            "\" \", state.flag, \" \", state.small, \" \", state.call(4), \" \", state.hits, \" \", n",
            "proc twice(x: int): int {.nimcall, noinline.} = x * 2\n" &
            "var state = State(a: 1, b: 2, c: 3, call: twice, hits: 9)\n",
            "type State = object\n" & fields.indent(2) & "\n")
  let x = start("parts", src("v1", "a: int\nb: int\nc: int\nflag: bool\nsmall: int8\ncall: proc (x: int): int {.nimcall.}\nhits: int"))
  x.expect(src("v2", "pad: int\nsmall: int8\nb: int\na: int\nflag: bool\nc: int\ncall: proc (x: int): int {.nimcall.}\nlate: int\nhits: int"),
           0, "v2 123 true 7 8 9 ", "keeps its value; new: `pad.0`, `late.0`")
  x.stop
  # What is no longer the same kind of thing is refused, in both directions.
  proc kinds(v, b, bInit, whole, wholeInit: string): string =
    program("if addr(rec) != nil and addr(whole) != nil: echo \"" & v & " \", n",
            "var rec = Rec(a: 1, b: " & bInit & ")\nvar whole = " & wholeInit & "\n",
            "type\n  Inner = object\n    x: int\n  Rec = object\n    a: int\n    b: " & b & "\n")
  let y = start("kinds", kinds("v1", "int", "2", "Inner", "Inner(x: 3)"))
  y.expect(kinds("v2", "Inner", "Inner(x: 2)", "Inner", "Inner(x: 3)"), 3, "v1 ", "refused: global variable `rec.0.")
  y.expect(kinds("v3", "int", "2", "int", "3"), 3, "v1 ", "refused: global variable `whole.0.")
  y.stop

proc tHolders() =
  # Whatever can lead to a value of a changed type is a reason to refuse: one kind
  # of holder for each type, one changed type at a time.
  const names = ["A", "B", "C", "D", "E", "F", "G"]
  const why = ["global variable `pa.0.", "thread-local variable `tb.0.", "type `Link.0.", "casts a pointer to it",
               "casts a pointer to it", "type `Holder.0.", "a `ref` to it"]
  proc src(v: string; changed: int; node = true): string =
    var types = "type\n"
    for i, name in names:
      types.add "  " & name & " = object\n"
      if i == changed: types.add "    more: int\n"
      types.add "    x" & name & ": int\n"         # no two of them look the same
    types.add "  Link = object\n    to: nil ptr C\n" &
              "  Holder = object\n    call: proc (x: int): int {.nimcall.}\n    to: nil ptr F\n"
    program("pa = nil\ntb = nil\n" & (if node: "node = nil\n" else: "") &
            "echo \"" & v & " \", useA(A(xA: 1)) + useB(B(xB: 1)) + useC(C(xC: 1)) + viaCast(room) + viaCasts(room) + " &
            "useF(F(xF: 1)) + useG(G(xG: 1)), \" \", n",
            """
proc id(x: int): int {.nimcall, noinline.} = x
var pa: nil ptr A = nil
var tb {.threadvar.}: nil ptr B
var room = [1, 1, 1, 1]
proc useA(a: A): int {.noinline.} = a.xA
proc useB(a: B): int {.noinline.} = a.xB
proc useC(a: C): int {.noinline.} =
  var link = Link(to: nil)         # no global has this type, a value on the heap could
  result = if link.to == nil: a.xC else: 0
proc useF(a: F): int {.noinline.} =
  var holder = Holder(call: id, to: nil)
  result = if holder.to == nil: a.xF else: 0
proc useG(a: G): int {.noinline.} = a.xG
proc viaCast(a: var array[4, int]): int {.noinline.} =
  let p = cast[ptr D](addr a)
  result = p.xD
proc viaCasts(a: var array[4, int]): int {.noinline.} =
  var p = addr a
  let q = cast[ptr ptr E](addr p)
  result = q[].xE
""" & (if node: "var node: nil ref G = nil\n" else: ""), types)
  let x = start("holders", src("v1", -1))
  for i in 0 ..< names.len:
    x.expect(src("v2", i), 3, "v1 7 ", "refused: type `" & names[i] & ".0.", why[i])
  # the last `ref` goes out of use together with the change
  x.expect(src("v3", 6, node = false), 3, "v1 7 ", "refused: type `")
  x.stop

const
  ZeroTypes = """
type
  Leaf = ref object
    q: int
  MayLeaf = nil Leaf
  Other = distinct nil Leaf
  R = range[1..5]
  R0 = range[0..5]
  E = enum
    e1 = 1, e2
  E0 = enum
    z0, z1
  P = proc (x: int) {.nimcall.}
  C = proc (x: int) {.closure.}
  In = object
    a: int
    leaf: Leaf
  In0 = object
    a: int
    leaf: nil Leaf
  Box[T] = object
    a: int
    t: T
"""
  ZeroProcs = """
var number = 5
proc mk(): Leaf {.noinline.} = Leaf(q: 3)
proc place(): ptr int {.noinline.} =
  {.cast(assumeSync).}: result = addr number
proc hello(x: int) {.nimcall.} = discard
proc hi(x: int) {.closure.} = discard
proc pickP(): P {.noinline.} = hello
proc pickC(): C {.noinline.} = hi
proc three(): R {.noinline.} = R(3)
proc one(): E {.noinline.} = e1
"""
  # a type that zero is no value of, a value made by code, and why
  NoZeros = [("Leaf", "mk()", "a not-nil pointer"), ("ptr int", "place()", "a not-nil pointer"),
             ("P", "pickP()", "a not-nil pointer"), ("C", "pickC()", "a not-nil pointer"),
             ("R", "three()", "a range that excludes 0"), ("E", "one()", "an enum without a field of ordinal 0"),
             ("In", "In(a: 1, leaf: mk())", "a not-nil pointer"), ("array[2, R]", "[three(), three()]", "a range that excludes 0"),
             ("array[2, Leaf]", "[mk(), mk()]", "a not-nil pointer"), ("(int, Leaf)", "(1, mk())", "a not-nil pointer"),
             ("Box[Leaf]", "Box[Leaf](a: 1, t: mk())", "a not-nil pointer")]
  Zeros = ["nil Leaf", "MayLeaf", "nil ptr int", "nil P", "R0", "E0", "nil C", "In0", "Box[nil Leaf]"]

proc tMarks() =
  # What two versions of a type allow, without a program.
  testName = "marks"
  proc changes(old, new: openArray[(string, seq[string])]): string =
    var seen = initOrderedTable[string, bool]()
    var res: seq[MarkChange] = @[]
    compareMarks old.toOrderedTable, new.toOrderedTable, "v", "v", seen, res
    result = ""
    for c in res: result.add c.where & ":" & c.was & ":" & c.now & (if c.called: ":called " else: " ")
  check changes({"v": @[" nil"]}, {"v": @[" notnil"]}) == ":nil:notnil ", "the variable itself"
  check changes({"v": @["/a.0 nil"]}, {"v": @["/b.0 notnil", "/a.0 nil"]}) == "", "one more in front"
  check changes({"v": @["/a.0 =A"], "A": @["/x.0 nil"]}, {"v": @["/a.0 =B"], "B": @["/x.0 notnil"]}) ==
    "/a.0/x.0:nil:notnil ", "another name"
  check changes({"v": @["/a.0 =A"], "A": @["/x.0 nil"]}, {"v": @["/a.0 =A"], "A": @["/x.0 notnil"]}) == "",
    "the same name, which is compared on its own"
  check changes({"v": @["/a.0 =A"], "A": @["/x.0 nil"]}, {"v": @["/a.0/x.0 notnil"]}) == "/a.0/x.0:nil:notnil ", "a name no more"
  check changes({"v": @["/a.0/x.0 nil"]}, {"v": @["/a.0 =A"], "A": @["/x.0 notnil"]}) == "/a.0/x.0:nil:notnil ", "a name now"
  check changes({"v": @["/a.0 =A"], "A": @["/x.0 =B"], "B": @["/y.0 nil"]}, {"v": @["/a.0/x.0/y.0 notnil"]}) ==
    "/a.0/x.0/y.0:nil:notnil ", "a name in a name, both no more"
  check changes({"v": @["/a.0/x.0/y.0 nil"]}, {"v": @["/a.0 =A"], "A": @["/x.0 =B"], "B": @["/y.0 notnil"]}) ==
    "/a.0/x.0/y.0:nil:notnil ", "a name in a name now"
  check changes({"v": @["/(0 =A", "/a.0 =A"], "A": @[" nil"]}, {"v": @["/(0 =B", "/a.0 =B"], "B": @[" notnil"]}) ==
    "/(0:nil:notnil:called /a.0:nil:notnil ", "what a proc takes, and the same in a field"
  check changes({"v": @[" =A"], "A": @["/n.0 =A"]}, {"v": @[" =B"], "B": @["/n.0 =B"]}) == "", "a type that leads to itself"
  check changes({"v": @[" any"]}, {"v": @[" 1..5"]}) == ":any:1..5 ", "an integer that is a range now"
  check changes({"v": @[" 1..5"]}, {"v": @[" any"]}) == "", "a range that is any integer now"
  check changes({"v": @[" =A"], "A": @["/~ distinct A", " any"]}, {"v": @[" =B"], "B": @["/~ distinct B", " any"]}) ==
    "/~:distinct A:distinct B ", "another distinct type"
  check changes({"v": @["/{ =R"], "R": @[" 0..5"]}, {"v": @["/{ =R"], "R": @[" -2..5"]}) == "/{:bits 0:bits -2 ", "a set of a range"
  check changes({"v": @["/{ =R"], "R": @[" 1..5"]}, {"v": @["/{ =R"], "R": @[" 0..7"]}) == "", "a set that starts at 0"
  check changes({"v": @["/{ =E"], "E": @[" enum -9 0 -10"]}, {"v": @["/{ =E"], "E": @[" enum -11 -10 -9 0"]}) ==
    "/{:bits -10:bits -11 ", "a set of an enum"
  check changes({"v": @["/{ any"]}, {"v": @["/{ =R"], "R": @[" -2..5"]}) == "/{:bits ?:bits -2 /{:any:-2..5 ", "a set of int8"
  check changes({"v": @["/(0/{ =R"], "R": @[" 0..5"]}, {"v": @["/(0/{ =R"], "R": @[" -2..5"]}) == "/(0/{:bits 0:bits -2:called ", "a set that a proc takes"
  proc lost(was, now: string; called = false): string = lostOrdinal(MarkChange(was: was, now: now, called: called))
  check lost("enum 0 1 2", "enum 0 1") == "2", "a value less"
  check lost("enum 0 1", "enum 0 1 2") == "", "a value more"
  check lost("enum 0 1", "enum 0 10") == "1", "not the start of another number"
  check lost("any", "enum 0 1") == "any number" and lost("0..1", "enum 0 1") == "any number", "a number before"
  check lost("enum 0 1 2", "enum 0 1", called = true) == "" and lost("enum 0 1", "0..1") == "", "no value of an enum there"

proc tNoZero() =
  # No code gives what is new a value, so zero has to be one.
  proc global(v, fields, values: string; start = "place()[]"): string =
    program("echo \"" & v & " \", st.val, \" \", n", ZeroProcs & "var st = St(val: " & start & values & ")\n",
            ZeroTypes & "  St = object\n    val: int\n" & fields.indent(4) & "\n")
  let y = start("nozeroglobal", global("v1", "", ""))
  for (t, value, why) in NoZeros:
    y.expect(global("v2", "f: " & t, ", f: " & value), 3, "v1 5 ", "refused: field `f.0` of global variable `st.0.",
             "is new and would be zero", why)
  var zeros = ""
  for i, t in Zeros: zeros.add "f" & $i & ": " & t & "\n"
  y.expect(global("v3", zeros, ""), 0, "v3 5 ", "applied", "`f0.0`")
  y.stop
  # a constant initial value is there
  let z = start("nozeroconst", global("v1", "", "", "6"))
  z.expect(global("v2", "f: R\ng: E", ", f: 3, g: e2", "6").replace("st.val, ", "st.val, \" \", int(st.f), ord(st.g), "),
           0, "v2 6 32 ", "applied")
  z.stop
  # a tuple
  proc pair(v, more, values: string): string =
    program("echo \"" & v & " \", tp[0], \" \", n", ZeroProcs & "var tp: (int, int" & more & ") = (place()[], 2" & values & ")\n", ZeroTypes)
  let q = start("nozerotuple", pair("v1", "", ""))
  for (more, value) in [(", Leaf", ", mk()"), (", C", ", hi"), (", R", ", three()")]:
    q.expect(pair("v2", more, value), 3, "v1 5 ", "refused: field `fld.2` of global variable `tp.0.")
  q.expect(pair("v3", ", nil Leaf", ", nil"), 0, "v3 5 ", "applied")
  q.stop

  proc variable(v, decls: string; show = "7"): string =
    program("echo \"" & v & " \", " & show & ", \" \", n", ZeroProcs & decls, ZeroTypes)
  let u = start("nozerovar", variable("v1", ""))
  for (t, value, why) in NoZeros:
    u.expect(variable("v2", "var g: " & t & " = " & value & "\n"), 3, "v1 7 ",
             "refused: global variable `g.0.", "is new and would be zero", why)
    # it cannot have an initial value, so nimony does not take it
    u.expect(variable("v3", "var t {.threadvar.}: " & t & "\n"), 1, "v1 7 ", "has no default value")
  var decls = "var g: R = 3\nvar h: P = hello\nvar t {.threadvar.}: nil Leaf\n"
  for i, t in Zeros: decls.add "var ok" & $i & ": " & t & "\n"
  u.expect(variable("v4", decls, "int(g), cast[int](h) != 0, t == nil"), 0, "v4 3truetrue ", "applied")
  u.stop

proc tNilGone() =
  # A pointer that may be nil cannot become one that is not: it can be nil already.
  const rows = [
    ("nil Leaf", "nil", "Leaf", "mk()"), ("nil ptr int", "nil", "ptr int", "place()"), ("nil P", "nil", "P", "hello"),
    ("nil C", "nil", "C", "hi"), ("array[2, nil Leaf]", "[nil, nil]", "array[2, Leaf]", "[mk(), mk()]"),
    ("seq[nil Leaf]", "@[]", "seq[Leaf]", "@[]"), ("(int, nil Leaf)", "(1, nil)", "(int, Leaf)", "(1, mk())"),
    ("MayLeaf", "nil", "Leaf", "mk()"), ("Other", "Other(nil)", "Leaf", "mk()"), ("Box[nil Leaf]", "Box[nil Leaf](a: 1)", "Box[Leaf]", "Box[Leaf](a: 1, t: mk())"),
    ("seq[nil ptr int]", "@[]", "seq[ptr int]", "@[]"), ("In0", "In0(a: 1)", "In0", "In0(a: 1, leaf: mk())")]
  proc src(v: string; changed: int; back = -1; node = "nil Leaf"; takes = "nil Leaf"): string =
    var decls = ZeroProcs
    var uses = "var used = 0\n"
    for i in 0 ..< rows.len:
      let (a, x, b, y) = rows[i]
      decls.add "var g" & $i & ": " & (if i == changed: b & " = " & y else: a & " = " & x) & "\n"
      uses.add "if addr(g" & $i & ") != nil: used += 1\n"
    decls.add "var full: " & (if back == 0: "nil Leaf" else: "Leaf") & " = mk()\n" &
              "proc takes(x: " & takes & ") {.nimcall, noinline.} = discard\nvar call: proc (x: " & takes & ") {.nimcall.} = takes\n" &
              "proc gives(): " & takes & " {.nimcall, noinline.} = mk()\nvar give: proc (): " & takes & " {.nimcall.} = gives\n" &
              "var node = Node(m: mk())\n"
    uses.add "if addr(full) != nil and addr(call) != nil and addr(give) != nil: used += node.v\n"
    let types = ZeroTypes & "  Node = ref object\n    v: int\n    m: " & node & "\n"
    program(uses & "echo \"" & v & " \", used, \" \", n", decls,
            if changed == rows.len - 1: types.replace("    leaf: nil Leaf\n", "    leaf: Leaf\n") else: types)
  let x = start("nilgone", src("v1", -1))
  for i in 0 ..< rows.len:
    let what = if i == rows.len - 1: "refused: `In0.0." else: "refused: `g" & $i & ".0."
    x.expect(src("v2", i), 3, "v1 " & $rows.len & " ", what, "may not be nil any more")
  x.expect(src("v3", -1, node = "Leaf"), 3, "v1 ", "refused: `Node.Obj.0.", "may not be nil any more in `m.0`")
  # the other way, and what is only taken by a proc
  x.expect(src("v4", -1, back = 0), 0, "v4 ", "applied", "note: `full.0.", "allows nil in other places now")
  x.expect(src("v5", -1), 3, "v4 ", "refused: `full.0.")
  x.expect(src("v6", -1, back = 0, takes = "Leaf"), 0, "v6 ", "applied", "note: `call.0.", "note: `give.0.")
  x.stop

proc tDropped() =
  # A proc that is gone from the source but still runs calls the procs of its own
  # generation, whatever has the same name now. `again`: the patch lists the procs that
  # are gone by name, and this one has to be the first.
  proc src(v, fields, procs, worker, call: string): string =
    threaded(program("echo \"" & v & " \", state.a + " & call & ", \" \", n",
                     "var state = State(a: 3)\nvar go = 0\n" & procs,
                     "type State = object\n" & fields.indent(2) & "\n"), worker)
  const
    first = """
proc helper(x: int): int {.noinline.} =
  {.cast(assumeSync).}: result = state.a - 3 + x
proc again() {.noinline.} =
  {.cast(assumeSync).}:
    while true:
      go += helper(1)
      sleep 1
"""
    second = "proc helper(x, y: int): int {.noinline.} = x + y\n"
    idle = "while true: sleep 1"
  let x = start("dropped", src("v1", "a: int", first, "again()", "helper(1)"))
  let (c, a) = x.reload(src("v2", "a: int", second, idle, "helper(1, 1)"))
  check c == 0 and "proc `helper.0." in a and "changed: again.0." notin a, a
  x.expect(src("v3", "b: int\na: int", second, idle, "helper(1, 1)"), 3, "v2 5 ", "`helper.0.",
           "is being executed and goes on to use")
  # a third `helper`, and now a proc of the second generation is gone, too
  const
    third = "proc helper(x, y, z: int): int {.noinline.} = x + y + z\n"
    own = "proc aside(): int {.noinline.} = helper(1, 1)\n"
  x.expect(src("v4", "a: int", second & own, idle, "aside()"), 0, "v4 5 ")
  x.expect(src("v5", "a: int", third, idle, "helper(1, 1, 1)"), 0, "v5 6 ")
  x.expect(src("v6", "b: int\na: int", third, idle, "helper(1, 1, 1)"), 3, "v5 6 ", "`helper.0.",
           "is being executed and goes on to use")
  x.stop

proc tMethods() =
  # An object keeps pointing to the table of methods its class had when it was made.
  proc src(v, base, derived: string; call = "a.speak"; more = ""; parent = "Animal"): string =
    program("echo \"" & v & " \", " & call & ", \" \", n",
            "method speak(a: Animal): string {.base.} = \"" & base & "\"\n" & derived & "var a: Animal = Cat()\n",
            "type\n  Animal = ref object of RootObj\n  Pet = ref object of Animal\n" & more &
            "  Cat = ref object of " & parent & "\n")
  const
    cat = "method speak(c: Cat): string = \"meow\"\n"
    legs = "method legs(a: Animal): string {.base.} = \"4\"\n"
  let x = start("methods", src("v1", "?", ""))
  x.expect(src("v2", "??", ""), 0, "v2 ?? ")
  x.expect(src("v3", "??", cat), 0, "v3 meow ")
  x.expect(src("v4", "??", cat & legs, "a.legs"), 3, "v3 meow ", "class `Cat.", "`legs.0.")
  x.expect(src("v5", "??", cat, parent = "Pet"), 3, "v3 meow ", "class `Cat.", "inherits from other classes")
  x.expect(src("v6", "??", "method speak(d: Dog): string = \"woof\"\n", "Animal(Dog()).speak",
               "  Dog = ref object of Animal\n"), 0, "v6 woof ")
  # The class goes out of the source; objects of it may still be there when it comes back.
  x.expect(src("v7", "??", ""), 0, "v7 ?? ")
  # it did override when it went
  x.expect(src("v8", "??", "", "Animal(Dog()).speak", "  Dog = ref object of Animal\n"), 0, "v8 ?? ")
  x.stop
  # A method keeps its name, but takes or returns something else: the objects would call the old one.
  proc typed(v, param, res, value: string): string =
    program("echo \"" & v & " \", a.legs(" & value & "), \" \", n",
            "method legs(a: Animal; x: " & param & "): " & res & " {.base.} = default(" & res & ")\n" &
            "method legs(c: Cat; x: " & param & "): " & res & " = " & res & "(x)\nvar a: Animal = Cat()\n",
            "type\n  Animal = ref object of RootObj\n  Cat = ref object of Animal\n")
  let y = start("methodtypes", typed("v1", "int", "int", "4"))
  y.expect(typed("v2", "float", "int", "4.0"), 3, "v1 4 ", "class `Cat.", "`legs.1.", "takes or returns something else")
  y.expect(typed("v3", "int", "float", "4"), 3, "v1 4 ", "class `Cat.", "`legs.1.", "takes or returns something else")
  y.expect(typed("v4", "int", "int", "5"), 0, "v4 5 ")
  y.stop
  # A class overrides one of two methods; what else the method takes is compared, too.
  proc two(v, food, make, cat: string): string =
    program("echo \"" & v & " \", a.feed(" & make & "), \" \", a.name, \" \", n",
            "method feed(a: Animal; x: " & food & "): int {.base.} = 7\nmethod name(a: Animal): string {.base.} = \"animal\"\n" & cat &
            "var a: Animal = Cat()\n",
            "type\n  Animal = ref object of RootObj\n  Cat = ref object of Animal\n  Fish = ref object\n    f: int\n  Milk = ref object\n    m: float\n")
  let z = start("methodargs", two("v1", "Fish", "Fish()", ""))
  z.expect(two("v2", "Fish", "Fish()", "method feed(c: Cat; x: Fish): int = 70\n"), 0, "v2 70 animal ")
  z.expect(two("v3", "Milk", "Milk()", "method feed(c: Cat; x: Milk): int = 71\n"), 3, "v2 70 animal ", "takes or returns something else")
  z.stop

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

proc tDestroyer() =
  # Only the `=destroy` of a class changes: what it holds gets a hook, and loses it again. The
  # objects are destroyed as what they inherit from, also those that were there before.
  proc src(v, hook: string): string =
    program("a = b\nb = Cat(tail: Tail(id: 1))\necho \"" & v & " \", dropped > before, \" \", n\nbefore = dropped",
            "var dropped = 0\nvar before = 0\n" & hook &
            "var a: Animal = Cat(tail: Tail(id: 1))\nvar b: Animal = Cat(tail: Tail(id: 1))\n",
            "type\n  Tail = object\n    id: int\n  Animal = ref object of RootObj\n  Cat = ref object of Animal\n    tail: Tail\n")
  const hook = "proc `=wasMoved`(t: var Tail) = t.id = 0\n" &
    "proc `=destroy`(t: Tail) =\n  {.cast(assumeSync).}: dropped += t.id\n"
  let x = start("destroyer", src("v1", ""))
  x.expect(src("v2", hook), 0, "v2 true ")
  x.expect(src("v3", ""), 0, "v3 false ")
  x.expect(src("v4", hook), 0, "v4 true ")
  x.stop

proc tStartsOtherwise() =
  # The same source in two programs, one of which got there by way of another version.
  proc src(v, decls: string): string =
    program("echo \"" & v & " \", limit, \" \", n", decls & "\n")
  const note = "` keeps its value: a program that starts gets another one"
  let x = start("startsotherwise", src("v1", "var limit = 5"))
  x.expect(src("v2", "var limit = 5"), 0, "v2 5 ")
  let (c, a) = x.reload(src("v3", "var limit = 5"))
  check c == 0 and note notin a and "module-level" notin a, "a note without need: " & a
  x.expect(src("v4", "var limit = 9"), 0, "v4 5 ", "note: global variable `limit.0.", note)
  x.expect(src("v5", "var limit = 9"), 0, "v5 5 ", "note: global variable `limit.0.", note)
  let (c2, a2) = x.reload(src("v6", "var limit = 5"))
  check c2 == 0 and note notin a2, "a note after it went back: " & a2
  x.expect(src("v7", "var limit = 5\nn = 0"), 0, "v7 5 ", "module-level code of `", "does not run again")
  x.stop

proc tComputed() =
  # The initial value of a global comes from a proc, which has changed; a range is smaller.
  proc src(v: string; base: int; bounds: string): string =
    program("echo \"" & v & " \", limit, \" \", level, \" \", n",
            "proc base(): int {.noinline.} = " & $base & "\nproc compute(): int {.noinline.} = base() + 1\n" &
            "var limit = compute()\nvar level: Level = 50\n", "type Level = range[" & bounds & "]\n")
  const
    note = "global variable `limit.0."
    range = "` has other bounds now: values the program already has are not checked"
  let x = start("computed", src("v1", 5, "0..100"))
  let (c, a) = x.reload(src("v2", 5, "0..100"))
  check c == 0 and note notin a and range notin a, "a note without need: " & a
  x.expect(src("v3", 9, "0..100"), 0, "v3 6 50 ", note)
  let (c2, a2) = x.reload(src("v4", 5, "0..60"))
  check c2 == 0 and note notin a2 and "note: `Level.0." in a2 and range in a2, a2
  x.stop

proc tRenumbered() =
  # One more proc in front of others with the same name, or without one, takes their numbers.
  # The program holds the addresses of some.
  proc src(v, decls, more: string; last = "\"\""): string =
    program("echo \"" & v & " \", h(), \" \", g(Meter(1)), \" \", " & last & ", \" \", n", decls & """
var h: proc (): string {.nimcall.} = proc (): string {.nimcall.} = "first"
var g: proc (a: Meter): string {.nimcall.} = f
""" & more, "type\n  Meter = distinct int\n  Feet = distinct int\n")
  const
    meter = "proc f(a: Meter): string {.nimcall.} = \"meter\"\n"
    meter2 = "proc f(a: Meter): string {.nimcall.} = \"METER\"\n"
    feet = "proc f(a: Feet): string {.nimcall.} = \"feet\"\n"
    front = "var k: proc (): string {.nimcall.} = proc (): string {.nimcall.} = \"other\"\n"
    used = "k() & f(Feet(1))"
  let x = start("renumbered", src("v1", meter, ""))
  x.expect(src("v2", feet & meter & front, "", used), 0, "v2 first meter otherfeet ")
  # the number of the one that changes is not the one it has in the record
  x.expect(src("v3", feet & meter2 & front, "", used), 0, "v3 first METER otherfeet ")
  x.expect(src("v4", meter2, ""), 0, "v4 first METER  ")
  x.expect(src("v5", meter2 & feet & front, "", used), 0, "v5 first METER otherfeet ")
  x.stop
  # both at once: there is no telling
  let y = start("renumbered2", src("v1", meter, ""))
  y.expect(src("v2", feet & meter2, "", "f(Feet(1))"), 3, "v1 first meter  ", "cannot tell which of the procs called `f` is which")
  y.expect(src("v3", feet & meter, "", "f(Feet(1))"), 0, "v3 first meter feet ")
  y.expect(src("v4", feet & meter2, "", "f(Feet(1))"), 0, "v4 first METER feet ")
  y.stop
  # Several that change at once keep their order, however many other procs come and go, and
  # also when they change only because what they call has another number.
  proc order(v: string; tea, cake, others: int; front = ""): string =
    var more = ""
    for i in 0 ..< others:
      more.add "proc more" & $i & "(a: int): int = a * 2\nvar added" & $i & " = more" & $i & "(3)\n"
    program("echo \"" & v & " \", tea(), \" \", cake(), \" \", n", more & front &
            "proc rate(cups: int): int = cups * 10\n" &
            "var tea: proc (): int {.nimcall.} = proc (): int {.nimcall.} = rate(" & $tea & ")\n" &
            "var cake: proc (): int {.nimcall.} = proc (): int {.nimcall.} = rate(" & $cake & ")\n")
  let z = start("renumbered3", order("v1", 1, 2, 0))
  for i in 1 .. 5:
    let v = "v" & $(i + 1)
    z.expect(order(v, 2*i + 1, 2*i + 2, i mod 5), 0, v & " " & $(20*i + 10) & " " & $(20*i + 20) & " ")
  z.expect(order("v7", 11, 12, 0, "proc rate(free: bool): int = (if free: 0 else: 1)\nvar unused = rate(true)\n"),
           0, "v7 110 120 ")
  z.stop

proc tTwins() =
  # A copy in front of a proc without a name: the address `h` has could be of either.
  proc src(v: string; front, own: string): string =
    program("echo \"" & v & " \", h(), \" \", n", front & "var h: proc (): int {.nimcall.} = proc (): int {.nimcall.} = " & own & "\n")
  proc other(value: string): string =
    "var k: proc (): int {.nimcall.} = proc (): int {.nimcall.} = " & value & "\nif k() == 0: quit 6\n"
  const note = " has the same content as "
  let x = start("twins", src("v1", "", "10"))
  x.expect(src("v2", other("10"), "10"), 0, "v2 10 ", note, "stays with the latter")
  let (c, a) = x.reload(src("v3", other("10"), "10"))
  check c == 0 and note notin a, "told again: " & a
  x.stop
  let y = start("twins2", src("v1", "", "10"))
  let (c2, a2) = y.reload(src("v2", other("11"), "10"))
  check c2 == 0 and note notin a2, "a note without need: " & a2
  y.expect(src("v3", other("11"), "12"), 0, "v3 12 ")
  y.stop

proc tSameNameGlobals() =
  # The variables called `mark` have a number each, in the order of the source.
  proc src(v: string; owners: openArray[(string, int)]): string =
    var decls = ""
    var shown = ""
    for (name, start) in owners:
      decls.add "proc " & name & "(): int {.noinline.} =\n  var mark {.global.} = " & $start &
                "\n  {.cast(assumeSync).}: result = mark\n"
      shown.add ", \" \", " & name & "()"
    program("echo \"" & v & "\"" & shown & ", \" \", n", decls)
  let x = start("samenameglobals", src("v1", {"a": 5, "b": 500}))
  x.expect(src("v2", {"c": 9, "a": 5, "b": 500}), 3, "v1 5 500 ", "refused: variable `mark.0.", "was the one in `a.0.")
  x.expect(src("v3", {"b": 500, "a": 5}), 3, "v1 5 500 ", "refused: variable `mark.0.")
  x.expect(src("v4", {"a": 5, "b": 500, "c": 9}), 0, "v4 5 500 9 ")
  x.expect(src("v5", {"b": 500, "c": 9}), 3, "v4 5 500 9 ", "refused: variable `mark.0.")
  x.stop
  # in one proc
  proc blocks(v: string; starts: openArray[int]): string =
    var body = "var s = \"\"\n"
    for start in starts:
      body.add "block:\n  var mark {.global.} = " & $start & "\n  s.add $mark & \" \"\n"
    program(body & "echo \"" & v & " \", s, n", "")
  let y = start("samenameblocks", blocks("v1", [5, 500]))
  y.expect(blocks("v2", [9, 5, 500]), 3, "v1 5 500 ", "`step.0.", "uses 3 variables called `mark` now and used 2")
  y.expect(blocks("v3", [500]), 3, "v1 5 500 ", "uses 1 variables called `mark` now and used 2")
  y.expect(blocks("v4", [5, 500]), 0, "v4 5 500 ")
  y.stop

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

proc tDroppedLater() =
  # A pointer to a proc that changes and then goes out of use leads to its last version.
  # That one calls the procs of its generation, whatever has the same name now.
  proc src(v, fields, other, held, call: string): string =
    program("echo \"" & v & " \", call(), \" \", state.a, \" \", n",
            "var state = State(a: 3)\n" & other & held & "var call: proc (): int {.nimcall.} = " & call & "\n",
            "type State = object\n" & fields.indent(2) & "\n")
  proc held(n: string): string =
    "proc held(): int {.nimcall, noinline.} =\n  {.cast(assumeSync).}: result = other() + " & n & "\n"
  const
    other = "proc other(): int {.noinline.} =\n  {.cast(assumeSync).}: result = state.a\n"
    another = "proc other(x: int): int {.noinline.} = x\nproc zero(): int {.nimcall, noinline.} = other(0)\n"
  let x = start("droppedlater", src("v1", "a: int", other, held("10"), "held"))
  x.expect(src("v2", "a: int", other, held("20"), "held"), 0, "v2 23 3 ")
  x.expect(src("v3", "a: int", another, "", "zero"), 0, "v3 23 3 ")
  x.expect(src("v4", "b: int\na: int", another, "", "zero"), 3, "v3 23 3 ", "`held.0.",
           "can still be called in its old version, which gets to `other.0.")
  x.stop

proc checkPlaces(x: Live) =
  ## Every proc of the last patch starts with what the next one overwrites, and the
  ## next generation goes behind all of this one, to a page of its own.
  const
    entry = when defined(arm64): "\x1f\x20\x03\xd5" else: "\x0f\x1f\x44\x00\x00"
    before = when defined(arm64): entry.repeat(LiveVeneerSize div 4) else: ""
    page = when defined(macosx): MacLiveArea.page else: LinuxLiveArea.page
  let r = x.record
  check r.textNext mod page == 0, "the next generation does not start with a page: " & $r.textNext
  var found = 0
  var b = parseFromFile(x.base & ".live.patch")
  var n = sub(beginRead(b))
  while n.hasMore:
    var w = sub(n)
    let isWrite = isNode(n, "write")
    skip n
    if not isWrite: continue
    let first = uint64(takeInt(w))
    let bytes = takeText(w)
    let last = first + uint64(bytes.len)
    for name, p in r.procs:
      if p.vaddr < first or p.vaddr >= last: continue
      check last <= r.textNext, "the next generation overwrites this one"
      inc found
      let at = int(p.vaddr - first) - before.len
      if at < 0 or not bytes.continuesWith(before & entry, at):
        check false, name & " cannot be replaced: " & bytes.substr(max(at, 0), at + before.len + entry.len - 1).toHex
        return
  check found > 10, "the procs of the patch: " & $found

proc tGenerations() =
  # What a patch adds has places of its own, its initial values, and is known to the next one.
  proc src(v, fields, decls, show: string; body = ""): string =
    program(body & "echo \"" & v & " \", " & show & ", \" \", n",
            "proc double(x: int): int {.nimcall, noinline.} = x * 2\nvar state = State(a: 3)\n" & decls,
            "type State = object\n" & fields.indent(2) & "\n")
  const
    second = "var arr = [1, 2, 3, 4]\nvar flag = true\nvar call: proc (x: int): int {.nimcall.} = double\nvar odd = 5'i8\n"
    third = second & "var c = 'x'\nvar big = 1.5\nvar small = 6'i16\n"
    show2 = "state.a, arr[0], arr[3], \" \", flag, \" \", call(21), \" \", odd"
    show3 = show2 & ", \" \", c, \" \", big, \" \", small"
  let x = start("generations", src("v1", "a: int", "", "state.a"))
  x.expect(src("v2", "a: int", second, show2), 0, "v2 300 true 42 5 ", "new global variable `arr.0.", "starts zeroed")
  checkPlaces x
  x.expect(src("v3", "a: int", third, show3), 0, "v3 300 true 42 5 x 1.5 6 ")
  checkPlaces x
  let r = x.record
  for a, v in r.gvars:
    for b, w in r.gvars:
      check a == b or v.off != w.off, "two globals at one place: " & a & " " & b
  # a pointer in a global that came with a patch
  const keep = "if keep == nil: keep = addr state\n"
  x.expect(src("v4", "a: int", third & "var keep: nil pointer = nil\n", show3, keep), 0, "v4 300 true 42 5 x 1.5 6 ")
  x.expect(src("v5", "b: int\na: int", third & "var keep: nil pointer = nil\n", show3, keep), 3, "v4 300 true 42 5 x 1.5 6 ",
           "global variable `state.0.", "in memory")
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
  x.expect(src("v6", total = "total: int32 = 0"), 0, "v4 true 3 ", waits)
  x.expect(src("v7", total = "total: float = 0.0", add = "1.0"), 0, "v4 true 3 ", waits)
  x.expect(src("v8", before = "while n < 0:\n  n += 1"), 0, "v4 true 3 ", waits)
  # one more register to save at the entry is also another way to the loop
  x.expect(src("v9", body = "var more = n * 2\nwhile more > n: more -= 1"), 0, "v4 true 3 ", waits)
  x.stop

  # An inner loop whose outer one changed after it: the round of the inner one ends in the
  # new version, and so does everything after it.
  proc nested(v, after: string): string =
    "import std / [syncio, os]\nvar n = 0\nproc main() =\n  {.cast(assumeSync).}:\n    var outer = 7\n    while true:\n" &
      "      var i = 0\n      while i < 3:\n        i += 1\n        n += 1\n        echo \"" & v & " \", outer, \" \", n\n" &
      "        flushFile stdout\n        sleep 5\n" & after.indent(6) & "\nmain()\n"
  let y = start("loopsnested", nested("v1", "sleep 1"), "--opt:none")
  y.expect(nested("v2", "outer = 8"), 0, "v2 ", "soon in effect")
  sleep 100
  y.expect(nested("v3", "outer = 9"), 0, "v3 ", "soon in effect")
  sleep 100
  check y.nextLine.startsWith("v3 9 "), "the outer loop: " & y.nextLine
  y.stop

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

proc tLoopAhead() =
  # `step` waits before its loop, which is in the new version from the first round on, and
  # then behind the loop, where only the next call is.
  let gate = getCurrentDir() / "nimcache" / "live" / "loopahead" / "gate"
  proc src(v: string): string =
    "import std / [syncio, os]\nvar n = 0\n" &
      "proc hold(at: int; gate: string) {.noinline.} =\n  {.cast(assumeSync).}:\n    if n == at:\n" &
      "      echo \"holds \", n\n      flushFile stdout\n      while not fileExists(gate): sleep 5\n" &
      "proc step() {.noinline.} =\n  {.cast(assumeSync).}:\n    hold 3, " & escape(gate & "3") & "\n    var i = 0\n    while i < 3:\n" &
      "      i += 1\n      n += 1\n      echo \"" & v & " \", n\n      flushFile stdout\n      sleep 5\n    hold 6, " & escape(gate & "6") &
      "\n    if n < 0: quit 5\n" &      # without it that call is the last thing `step` does, which ends before it
      "proc main() =\n  while true: step()\nmain()\n"
  let x = start("loopahead", src("v1"), "--opt:none")
  const waits = "NOT in effect yet: `step.0."
  const ahead = "when it comes to its loop"
  while x.output.len < 4: sleep 5
  let (c2, a2) = x.reload(src("v2"))
  writeFile gate & "3", ""
  check c2 == 0 and waits in a2 and ahead in a2, "before the loop: exit code " & $c2 & "\n" & a2
  while x.output.len < 8: sleep 5
  let (c3, a3) = x.reload(src("v3"))
  writeFile gate & "6", ""
  check c3 == 0 and waits in a3 and ahead notin a3, "behind the loop: exit code " & $c3 & "\n" & a3
  while x.output.len < 9: sleep 5
  let got = x.output
  check got[4] == "v2 4" and got[7] == "holds 6" and got[8] == "v3 7", "it prints\n" & got.join("\n")
  x.p.terminate
  discard x.p.waitForExit
  x.p.close

proc tOldCallsNew() =
  # The old code of `work` calls the new `limit`, whose result it may not be ready for.
  let gates = getCurrentDir() / "nimcache" / "live" / "oldcallsnew" / "gate-"
  proc src(v, limit: string; typ = "int"): string =
    "import std / [syncio, os]\nvar n = 0\n" &
      "proc hold(at: string) {.noinline.} =\n  echo \"holds \", at\n  flushFile stdout\n" &
      "  while not fileExists(" & escape(gates) & " & at): sleep 5\n" &
      "proc limit(): " & typ & " {.noinline.} = " & limit & "\n" &
      "proc work() {.noinline.} =\n  {.cast(assumeSync).}:\n    n += 1\n    hold \"a\" & $n\n    let most = limit()\n" &
      "    hold \"b\" & $n\n    echo \"" & v & " \", most\n    flushFile stdout\n" &
      "proc main() =\n  while true: work()\nmain()\n"
  let x = start("oldcallsnew", src("v1", "10"), "--opt:none")
  var seen = 0
  proc comes(line: string) =
    for _ in 0 ..< 1000:
      if x.output.len > seen: break
      sleep 5
    let o = x.output
    check o.len > seen and o[seen] == line, "expected: " & line & "\nit prints\n" & o.join("\n")
    inc seen
  proc change(src: string; mixed: bool) =
    let (code, a) = x.reload(src)
    check code == 0 and "NOT in effect yet: `work.0." in a, "exit code " & $code & "\n" & a
    check ("note: the old code of `work.0." in a and "`limit.0." in a.substr(a.find("note: the old code"))) == mixed, a
  proc go(gate: string) = writeFile gates & gate, ""
  comes "holds a1"
  change src("v2", "10"), false                 # `limit` is the same
  go "a1"
  comes "holds b1"
  go "b1"
  comes "v1 10"
  comes "holds a2"
  change src("v3", "30"), true
  go "a2"
  comes "holds b2"
  change src("v4", "40"), false                 # it has called `limit` already
  go "b2"
  comes "v2 30"
  comes "holds a3"
  change src("v5", "50'i32", "int32"), false    # the old code gets the old one
  go "a3"
  comes "holds b3"
  go "b3"
  comes "v4 40"
  x.p.terminate
  discard x.p.waitForExit
  x.p.close

proc tLocalLayout() =
  # No global has the type, but `main` goes on to use a value of it. Then the same with a
  # version of `main` that is not the last one.
  proc src(v, fields: string; code = 5): string =
    program("echo \"" & v & " \", n",
            "proc make(x: int): Local {.noinline.} = Local(a: x)\n",
            "type Local = object\n" & fields.indent(2) & "\n",
            "{.cast(assumeSync).}:\n  var mine = make(n)\n  step()\n  if mine.a < 0: quit " & $code)
  let x = start("locallayout", src("v1", "a: int"))
  x.expect(src("v2", "b: int\na: int"), 3, "v1 ", "layout of type `Local.0.", "`main.0.")
  x.expect(src("v3", "a: int", 6), 0, "v3 ", "soon in effect: `main.0.")
  x.expect(src("v4", "b: int\na: int", 6), 3, "v3 ", "layout of type `Local.0.", "`main.0.")
  x.stop

proc tVarParam() =
  # A proc that takes the global by address is replaced together with the layout, also
  # for who calls it through a pointer from before.
  proc src(v, fields: string): string =
    program("call(state)\necho \"" & v & " \", last, \" \", state.a, \" \", n",
            "var state = State(a: 3)\nvar last = \"\"\nproc bump(s: var State) {.nimcall, noinline.} =\n" &
            "  {.cast(assumeSync).}:\n    last = \"bump-" & v & "\"\n    s.a += 0\nvar call: proc (s: var State) {.nimcall.} = bump\n",
            "type State = object\n" & fields.indent(2) & "\n")
  let x = start("varparam", src("v1", "a: int"))
  x.expect(src("v2", "b: int\na: int"), 0, "v2 bump-v2 3 ", "keeps its value")
  x.stop

proc tFarPointers() =
  # Memory the program got from the system. The address is looked for in all of it:
  # in the first and the last word of a page, among pages that were never used, and
  # further on than one read reaches.
  const
    Dense = 65 * 0x10_0000
    places = ["sparse, 0", "sparse, 9 * 4096 + 4088", "sparse, 15 * 4096", "dense, 0", "dense, 0x18_0000",
              "dense, 0x400_0008", "dense, " & $(Dense - 8)]
  proc src(v, fields, place: string): string =
    program("if used.len > 0:\n  zero()\n  used = \"\"\n" &
            (if place.len > 0: "put(" & place & ")\nused = \"yes\"\n" else: "") &
            "echo \"" & v & " \", state.a, \" \", n", """
proc area(at: uint; size: int): uint =
  let p = mmap(cast[nil pointer](at), csize_t(size), PROT_READ or PROT_WRITE, MAP_PRIVATE or MAP_ANONYMOUS, -1, 0)
  result = cast[uint](p)
var state = State(a: 3)
var used = ""
var lastBase = 0'u
var lastOffset = 0
var sparse = area(0x7000_0000_0000'u, 16 * 4096)
var dense = area(0x7100_0000_0000'u, """ & $Dense & """)
proc word(base: uint; offset: int): ptr uint = cast[ptr uint](base + uint(offset))
for i in 0 ..< """ & $Dense & """ div 4096: word(dense, i * 4096)[] = 1'u
proc zero() {.noinline.} =
  {.cast(assumeSync).}: word(lastBase, lastOffset)[] = 0'u
proc put(base: uint; offset: int) {.noinline.} =
  {.cast(assumeSync).}:
    word(base, offset)[] = cast[uint](addr state)
    lastBase = base
    lastOffset = offset
""", "type State = object\n" & fields.indent(2) & "\n").replace("import std / [syncio, os]", "import std / [syncio, os, posix/posix]")
  let x = start("farpointers", src("v0", "a: int", ""))
  for i, place in places:
    let v = "v" & $(i + 1)
    x.expect(src(v, "a: int", place), 0, v & " 3 ")
    let (code, answer) = x.reload(src("w", "b: int\na: int", place))
    check code == 3 and "there is a pointer to `state.0." in answer, place & ": " & $code & " " & answer
  x.expect(src("v8", "a: int", ""), 0, "v8 3 ")
  x.expect(src("v9", "b: int\na: int", ""), 0, "v9 3 ", "keeps its value")
  x.stop

proc tUnreadable() =
  # A mapping that goes on after the end of its file.
  proc src(v, fields: string): string =
    program("echo \"" & v & " \", state.a, \" \", n", """
var state = State(a: 3)
var path = paramStr(1)
let fd = open(path.toCString, O_RDWR)
if fd < 0: quit 6
let area = mmap(nil, csize_t(4 * 16384), PROT_READ or PROT_WRITE, MAP_SHARED, fd, 0)
""", "type State = object\n" & fields.indent(2) & "\n").replace("import std / [syncio, os]", "import std / [syncio, os, posix/posix]")
  let path = getCurrentDir() / "nimcache" / "live" / "onebyte"
  createDir path.parentDir
  writeFile path, "x"
  let x = start("unreadable", src("v1", "a: int"), args = " -- " & quoteShell(path))
  x.expect(src("v2", "b: int\na: int"), 3, "v1 3 ", "refused: ", "not all of its memory can be read")
  x.expect(src("v3", "a: int"), 0, "v3 3 ")
  x.stop

proc tSelfPointer() =
  # An object that holds the address of a part of itself.
  proc src(v, fields: string): string =
    program("if state.part == nil: state.part = addr state.all\necho \"" & v & " \", state.all[2], \" \", n",
            "var state = State(part: nil, all: [1, 2, 3])\n",
            "type State = object\n" & fields.indent(2) & "\n")
  const fields = "part: nil ptr array[3, int]\nall: array[3, int]"
  let x = start("selfpointer", src("v1", fields))
  x.expect(src("v2", "more: int\n" & fields), 3, "v1 3 ", "there is a pointer to `state.0.")
  x.stop

proc tDeadStack() =
  # What a proc that has returned left behind on the stack is no pointer any more.
  proc src(v, fields: string): string =
    program("deep()\necho \"" & v & " \", state.a, \" \", n", """
var state = State(a: 3)
proc deep() {.noinline.} =
  {.cast(assumeSync).}:
    var all {.noinit.}: array[2000, uint]
    for i in 0 ..< 2000: all[i] = cast[uint](addr state)
    if all[n mod 2000] == 0'u: quit 6
""", "type State = object\n" & fields.indent(2) & "\n")
  let x = start("deadstack", src("v1", "a: int"))
  x.expect(src("v2", "b: int\na: int"), 0, "v2 3 ", "keeps its value")
  x.stop

when defined(linux):
  proc tOwnStack() =
    # The program runs on a stack it made itself, with a pointer below it in the same mapping.
    proc src(v, fields: string): string =
      program("echo \"" & v & " \", state.a, \" \", n", """
proc mmap(a: nil pointer; len: int; prot, flags, fd: cint; off: int): pointer {.importc, cdecl, dynlib: "libc.so.6".}
proc getcontext(u: pointer): cint {.importc, cdecl, dynlib: "libc.so.6".}
proc makecontext(u: pointer; f: proc () {.cdecl.}; argc: cint) {.importc, cdecl, dynlib: "libc.so.6".}
proc setcontext(u: pointer): cint {.importc, cdecl, dynlib: "libc.so.6".}
var state = State(a: 3)
var context: array[256, uint]
""", "type State = object\n" & fields.indent(2) & "\n").replace("\nmain()\n", """

proc onOwnStack() {.cdecl.} = main()
proc enter() =
  {.cast(assumeSync).}:
    let area = cast[ptr UncheckedArray[uint]](mmap(nil, 1 shl 20, 3, 0x22, -1, 0))
    area[0] = cast[uint](addr state)
    let u = cast[pointer](addr context)
    if getcontext(u) != 0: quit 7
    context[1] = 0'u                   # uc_link, ss_sp, ss_flags, ss_size
    context[2] = cast[uint](area)
    context[4] = uint(1 shl 20)
    makecontext(u, onOwnStack, 0)
    discard setcontext(u)
enter()
""")
    let x = start("ownstack", src("v1", "a: int"))
    x.expect(src("v2", "b: int\na: int"), 3, "v1 3 ", "there is a pointer to `state.0.")
    x.stop

proc tFrames() =
  # Three procs of 100 bytes: `1000` calls `1100`, which calls `1200`.
  testName = "frames"
  var t = FrameTable()
  let p = ProcUnwind(start: 40, stop: 140, moved: @[(110, 120)],
                     steps: @[CfiStep(at: 46, cfaOff: 16), CfiStep(at: 50, cfaOff: 32)])
  let rows = frameRows(p, dwX64)
  check rows == @[FrameRow(at: 0, cfaOff: 8), FrameRow(at: 6, cfaOff: 16), FrameRow(at: 10, cfaOff: 32),
                  FrameRow(at: 70, cfaOff: 0), FrameRow(at: 80, cfaOff: 32)], "the rows of a proc: " & $rows.len
  check frameRows(p, dwA64).len == 0, "AArch64"
  check frameRows(ProcUnwind(start: 40, stop: 140, irregular: true), dwX64).len == 0, "irregular"
  t.add 1200, 100, rows
  t.add 1000, 100, rows
  t.add 1100, 100, rows
  t.finish
  proc inUse(what, expected: string; pc: int; words: varargs[int]) =
    var s = StoppedStack(pc: uint64(pc))
    for w in words: s.words.add uint64(w)
    var got = ""
    for w in wordsInUse(t, s): got.add $w & " "
    check got == expected, what & ": " & got
  # 1201, 1050 and 1150 are left over where no return address is
  inUse "three calls", "1250 7 8 1120 1100 9 1030 2 3 4 ", 1250, 7, 1201, 8, 1120, 1150, 1100, 9, 1030, 1050, 2, 3, 4
  inUse "at the start", "1200 1120 1 2 1030 ", 1200, 1120, 1201, 1, 2, 1030
  inUse "in the prologue", "1206 1120 ", 1206, 1201, 1120
  inUse "after a call that takes the frame down next", "1250 1 2 3 1170 2 3 1030 ", 1250, 1, 2, 3, 1170, 1201, 2, 3, 1030
  # From here on nothing is known, so every word counts.
  inUse "in the epilogue", "1270 1201 1202 ", 1270, 1201, 1202
  inUse "in code of others", "5000 1201 1202 ", 5000, 1201, 1202
  inUse "called by code of others", "1250 1 2 3 5000 1201 ", 1250, 1, 2, 3, 5000, 1201
  inUse "called at the very end of a proc", "1250 1 2 3 1100 1201 ", 1250, 1, 2, 3, 1100, 1201
  inUse "the stack is too short", "1250 1201 2 ", 1250, 1201, 2

proc tDeadReturns() =
  # Nor is the return address of a call that is over: `hold` leaves its array alone.
  proc src(v, fields: string): string =
    program("dig(20)\necho \"" & v & " \", state.a, \" \", n\nhold()", """
var state = State(a: 3)
proc dig(depth: int) {.noinline.} =
  {.cast(assumeSync).}:
    if depth > 0: dig(depth - 1)
    if state.a < depth - 100: quit 6
proc hold() {.noinline.} =
  {.cast(assumeSync).}:
    var all {.noinit.}: array[1000, uint]
    sleep 100
    if n < 0:
      for i in 0 ..< 1000: all[i] = uint(i)
      if all[n + 100] == 7'u: quit 7
""", "type State = object\n" & fields.indent(2) & "\n").replace("    sleep 5\nmain()", "main()")
  let x = start("deadreturns", src("v1", "a: int"))
  x.expect(src("v2", "b: int\na: int"), 0, "v2 3 ", "keeps its value")
  x.stop

proc tProcValue() =
  # `main` has the address of `step` in a variable all the time. That does not mean that it runs.
  proc src(v, fields: string): string =
    program("echo \"" & v & " \", state.a, \" \", n", "var state = State(a: 3)\nproc other() {.noinline.} = discard\n",
            "type State = object\n" & fields.indent(2) & "\n", main = "f()").
      replace("proc main() =\n", "proc main() =\n  var f = step\n  if n < 0: f = other\n")
  let x = start("procvalue", src("v1", "a: int"))
  let (_, a) = x.reload(src("v2", "a: int"))
  check "changed: step.0." in a and "NOT in effect" notin a, a
  x.expect(src("v3", "b: int\na: int"), 0, "v3 3 ", "keeps its value")
  x.stop

proc tInitRegister() =
  # The start of the module, which goes on for as long as `main` does, had the address of
  # `state` in a register that everybody keeps.
  proc src(v, fields: string): string =
    program("echo \"" & v & " \", state.a, \" \", n", """
proc make(): State {.noinline.} = State(a: 3 + n)
var state = make()
""", "type State = object\n" & fields.indent(2) & "\n")
  for opt in ["--opt:none", "--opt:speed"]:
    let x = start("initregister", src("v1", "a: int"), opt)
    x.expect(src("v2", "b: int\na: int"), 0, "v2 3 ", "keeps its value")
    x.stop

when defined(macosx):
  proc tLookAlikes() =
    # Small numbers next to a 1, as the tables of the system libraries have them, are no
    # addresses.
    proc src(v, fields: string): string =
      program("if n == 1:\n  for i in 0 ..< 0x22000: pairs.add((1'u64 shl 32) or uint64(8 * i))\n" &
              "echo \"" & v & " \", state.a, \" \", n",
              "var state = State(a: 3)\nvar pairs: seq[uint64] = @[]\n",
              "type State = object\n" & fields.indent(2) & "\n")
    let x = start("lookalikes", src("v1", "a: int"))
    x.expect(src("v2", "b: int\na: int"), 0, "v2 3 ", "keeps its value")
    x.stop

proc tCalledTwice() =
  # The second call of `f` still needs the register that the first one named.
  proc src(v: string): string =
    program("echo \"" & v & " \", twice(add1), \" \", n", """
proc add1(a: int): int = a + 1
proc twice(f: proc (a: int): int): int = f(f(1))
""")
  let x = start("calledtwice", src("v1"), "--opt:none")
  x.expect(src("v2"), 0, "v2 3 ")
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

proc tOtherEnum() =
  # An enum is a number for the backend. With one that is not among its values a "case" takes no
  # branch, and an array with the enum as its index ends the program.
  const
    types = "type\n  Three = enum a0, a1, a2\n  Two = enum b0, b1\n  Four = enum c0, c1, c2, c3\n" &
            "  Holes = enum d0 = 0, d1 = 2, d2 = 4\n"
    # type and value before, and now, what is missing then
    rows = [("Three", "a2", "Two", "b1", "2"), ("array[2, Three]", "[a2, a2]", "array[2, Two]", "[b1, b1]", "2"),
            ("seq[Three]", "@[]", "seq[Two]", "@[]", "2"), ("(int, Three)", "(1, a2)", "(int, Two)", "(1, b1)", "2"),
            ("Three", "a2", "Holes", "d1", "1"), ("uint8", "7'u8", "Two", "b1", "any number"),
            ("In", "In(e: a2)", "In", "In(e: b1)", "2"), ("On", "On(e: a2)", "On", "On(e: b1)", "2")]
  proc src(v: string; changed: int; other = "Three"; value = "a2"; level = "int"): string =
    let inner = if changed == 6: "Two" else: "Three"
    let onHeap = if changed == 7: "Two" else: "Three"
    var decls = "var other: " & other & " = " & value & "\nproc takes(x: " & other & ") {.nimcall, noinline.} = discard\n" &
                "var call: proc (x: " & other & ") {.nimcall.} = takes\nvar level: " & level & " = 50\n"
    var uses = "var used = ord(other)\nif addr(call) != nil and addr(level) != nil: used += 1\n"
    for i in 0 ..< rows.len:
      let (a, x, b, y, _) = rows[i]
      decls.add "var g" & $i & ": " & (if i == changed: b & " = " & y else: a & " = " & x) & "\n"
      uses.add "if addr(g" & $i & ") != nil: used += 1\n"
    program(uses & "echo \"" & v & " \", used, \" \", n", decls,
            types & "  Level = range[0..60]\n  In = object\n    e: " & inner & "\n  On = ref object\n    e: " & onHeap & "\n")
  let x = start("otherenum", src("v1", -1))
  for i in 0 ..< rows.len:
    let what = case i
      of 6: "refused: `In.0."
      of 7: "refused: `On.Obj.0."
      else: "refused: `g" & $i & ".0."
    x.expect(src("v2", i), 3, "v1 11 ", what, "has another enum type now", "can have there: " & rows[i][4] & ".",
             if i in {6, 7}: " in `e.0`," else: "has another enum type now")
  # one with all the values it had is fine, and so is what is only taken by a proc
  x.expect(src("v3", -1, "Four", "c3"), 0, "v3 11 ", "applied")
  x.expect(src("v4", -1, "Three", "a1"), 3, "v3 11 ", "refused: `other.0.", "can have there: 3.")
  x.expect(src("v5", -1, "Four", "c3", "Level"), 0, "v5 11 ", "applied", "note: `level.0.", "has other bounds now")
  x.expect(src("v6", -1, "Four", "c3"), 0, "v6 11 ", "applied")
  x.stop

proc tDistinct() =
  # The values stay when a `distinct` type becomes another one, and `reload` says so.
  proc src(v, length: string; more = ""): string =
    program("echo \"" & v & " \", int(way), int(road.len), int(heap.len), int(short), \" \", n",
            "var way = " & length & "(7)\nvar road = Road(len: " & length & "(8))\n" &
            "var heap = HeapRoad(len: " & length & "(9))\n" &
            "var short: " & (if more.len > 0: more & " = " & more & "(6)" else: "int = 6") & "\n",
            "type\n  Metre = distinct int\n  Foot = distinct int\n  Road = object\n    len: " & length &
            "\n  HeapRoad = ref object\n    len: " & length & "\n")
  let x = start("distinct", src("v1", "Metre"))
  let (code, answer) = x.reload(src("v2", "Foot"))
  check code == 0 and x.nextLine.startsWith("v2 7896 "), answer
  for (name, field) in [("way.0.", ""), ("Road.0.", " in `len.0`"), ("HeapRoad.Obj.0.", " in `len.0`")]:
    var said = false
    for line in answer.splitLines:
      if line.startsWith("note: `" & name) and "` is `Foot.0." in line and "` now" & field & " and was `Metre.0." in line: said = true
    check said, name & ": " & answer
  # a plain number that becomes one is not another unit
  let (code2, answer2) = x.reload(src("v3", "Foot", "Metre"))
  check code2 == 0 and "values the program already has" notin answer2, answer2
  x.stop

proc tWaiting() =
  # `main` changes before its loop, so it cannot go on in the new version.
  const waiting = "NOT in effect yet: `main.0."
  proc src(v: string): string =
    program("echo \"" & v & " \", n").replace("proc main() =\n", "proc main() =\n  if n < 0: quit 1\n")
  let x = start("waiting", program("""echo "v1 ", n"""))
  let (_, a) = x.reload(program("""echo "v2 ", n"""))
  check "changed: step.0." in a and "main.0." notin a and waiting notin a, a
  x.expect(src("v2"), 0, "v2 ",
           "changed: main.0.", waiting)
  # an older generation than the last one
  x.expect(src("v3"), 0, "v3 ",
           "changed: step.0.", waiting)
  # back to what it executes
  let (_, b) = x.reload(program("""echo "v3 ", n"""))
  check "changed: main.0." in b and waiting notin b, b
  x.stop

proc tLoopNeedsMore() =
  # What the new body of a loop needs, registers and a place on the stack, does not keep
  # the program from going on in it.
  proc src(body: string): string =
    "{.feature: \"assumeSync\".}\nimport std / [syncio, os]\nvar n = 0\n" &
    "proc twice(x: int): int {.noinline.} = 2 * x\nproc half(x: float): float {.noinline.} = x / 2.0\n" &
    "proc spin(k: int) =\n  while true:\n    n += k\n" & body.indent(4) & ", \" \", n\n    flushFile stdout\n    sleep 2\n" &
    "spin 1\n"
  let x = start("loopneedsmore", src("echo \"v1\""))
  const soon = "soon in effect: `spin.0."
  x.expect(src("let a = twice(n)\nlet b = twice(a)\necho \"v2 \", b == 2 * a, \" \", a == 2 * n"), 0, "v2 true true ", soon)
  x.expect(src("var sum = 0\nfor i in 0 .. 3: sum += twice(i)\necho \"v3 \", sum"), 0, "v3 12 ", soon)
  x.expect(src("let a = half(float(n))\nlet b = half(a)\necho \"v4 \", a == b * 2.0"), 0, "v4 true ", soon)
  x.expect(src("var all = default(array[9, int])\nfor i in 0 .. 8: all[i] = twice(i)\necho \"v5 \", all[8]"), 0, "v5 16 ", soon)
  x.expect(src("echo \"v6\""), 0, "v6 ", soon)
  x.stop

proc tSignature() =
  # `main` never returns, but the next round of its loop calls `step` the new way.
  let x = start("signature", program("""echo "v1 ", n"""))
  x.expect(program("""echo "v2 ", k, " ", n""", main = "step(41)").replace("proc step()", "proc step(k: int)"),
           0, "v2 41 ", "proc `step.0.", "changed its signature", "soon in effect: `main.0.")
  x.stop
  # a parameter on the stack, and whether it returns at all
  proc src(v, last, value, fail: string): string =
    program("echo \"" & v & " \", a + b + c + d + e + f + g + h + int(i), \" \", n\nif n < 0: fail()", 
            "proc fail() " & fail & "\n", main = "step(1, 2, 3, 4, 5, 6, 7, 8, " & value & ")").
      replace("proc step()", "proc step(a, b, c, d, e, f, g, h: int; i: " & last & ")")
  let y = start("signaturestack", src("v1", "int", "9", "{.noreturn, noinline.} = quit 5"))
  when defined(amd64):      # where the caller relies on fewer registers after such a call
    y.expect(src("v2", "int", "9", "{.noinline.} = discard"), 0, "v2 45 ", "proc `fail.0.", "changed its signature")
  else:
    y.expect(src("v2", "int", "9", "{.noreturn, noinline.} = quit 5"), 0, "v2 45 ")
  y.expect(src("v3", "uint", "9'u", "{.noreturn, noinline.} = quit 5"), 0, "v3 45 ", "proc `step.0.", "changed its signature")
  y.stop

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

proc tInlined() =
  proc src(v: string): string = program("echo \"" & v & " \", n", pragma = "")
  let x = start("inlined", src("v1"))
  x.expect(src("v2"), 0, "v2 ", "soon in effect: `main.0.")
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

proc tThreadsEnd() =
  # Threads end all the time while the program is stopped again and again, as `main` never
  # lets go of the global that is to move.
  proc src(v, fields: string): string =
    program("echo \"" & v & " \", state.a, \" \", n", """
var state = State(a: 3)
proc brief(p: pointer) {.nimcall.} = discard
proc spawner(p: pointer) {.nimcall.} =
  while true:
    var t {.noinit.}: RawThread
    try: create t, brief, nil
    except: quit 9
    t.join()
var ws {.noinit.}: array[4, RawThread]
for i in 0 ..< 4:
  try: create ws[i], spawner, nil
  except: quit 8
proc place(): ptr State {.noinline.} =
  {.cast(assumeSync).}: result = addr state
proc look(p: ptr State) {.noinline.} = (if p.a != 3: quit 7)
""", "type State = object\n" & fields.indent(2) & "\n", main = "step()\nlook p").
      replace("import std / [syncio, os]", "import std / [syncio, os, rawthreads]").
      replace("proc main() =\n", "proc main() =\n  let p = place()\n")
  let x = start("threadsend", src("v0", "a: int"))
  for i in 1 .. 5:
    x.expect(src("v" & $i, "b: int\na: int"), 3, "v0 3 ", "refused: no moment was found")
  x.expect(src("v6", "a: int"), 0, "v6 3 ", "changed: step.0.")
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
  let r = x.record
  var offs: seq[int] = @[]
  for name, v in r.tvars:
    check v.off notin offs, "two thread-local variables at one place: " & name
    offs.add v.off
  x.expect(src("v4", "var big {.threadvar.}: array[1000, int]\n", "big[999] = 1", "0"), 3, "v3 0true ",
           "refused: no room for the new thread-local variable `big.0.")
  x.expect(src("v5", "var a {.threadvar.}: float\n", "a += 1.0", "0"), 3, "v3 0true ",
           "refused: thread-local variable `a.0.")
  when defined(linux):
    # all the room there is, and then nothing more
    let left = (r.tlsEnd - r.tlsUsed) div 8
    let fill = "var fill {.threadvar.}: array[" & $left & ", int]\n"
    let use = "fill[" & $(left - 1) & "] += 1; seen = fill[" & $(left - 1) & "]"
    x.expect(src("v6", fill, use, "seen > 0"), 0, "v6 true ")
    x.expect(src("v7", fill & "var one {.threadvar.}: bool\n", use & "; one = true", "seen > 0"), 3, "v6 true ",
             "refused: no room for the new thread-local variable `one.0.")
  x.stop

when defined(linux):
  proc tSignals() =
    # A worker sends one signal after the other, each when the one before has
    # arrived. Some reach the program while it is being stopped: none may get lost,
    # none may arrive twice, and each brings the value it was sent with. The number is
    # one that the kernel queues.
    proc src(v: string): string =
      program("if got == seen: still += 1\nelse: still = 0\nseen = got\n" &
              "echo \"" & v & " \", still < 100, \" \", twice + bare, \" \", n", """
var got = 0
var bare = 0
var sent = 0
var twice = 0
var seen = 0
var still = 0
type SigInfo = array[32, int32]     # number, error, code, _, pid, uid, value
var info {.noinit.}: SigInfo
type KernelAction = object
  handler: proc (sig: cint; info: ptr SigInfo; context: pointer) {.nimcall.}
  flags: uint
  restorer: proc () {.nimcall.}
  mask: uint64
proc syscallInstr() {.instruction: "syscall".}
proc sigaction(sig {.register: "rdi".}: int; action {.register: "rsi".}: nil pointer;
               old {.register: "rdx".}: nil pointer; size {.register: "rcx".}: int): int {.
               assembler, naked.} =
  var nr {.register: "rax".}: int
  var arg4 {.register: "r10".}: int
  arg4 = size
  nr = 13
  syscallInstr()
  result = nr
proc sigqueue(pid {.register: "rdi".}: int; sig {.register: "rsi".}: int;
              info {.register: "rdx".}: nil pointer): int {.assembler, naked.} =
  var nr {.register: "rax".}: int
  nr = 129
  syscallInstr()
  result = nr
proc restore() {.assembler, naked.} =
  var nr {.register: "rax".}: int
  nr = 15
  syscallInstr()
proc getpid(): Pid {.importc: "getpid", sideEffect.}
proc arrived(sig: cint; info: ptr SigInfo; context: pointer) {.nimcall.} =
  {.cast(assumeSync).}:
    if info[][2] != -1'i32 or info[][6] != 1234'i32: bare += 1
    discard atomicFetchAdd(got, 1)
proc worker(p: pointer) {.nimcall.} =
  while true:
    {.cast(assumeSync).}:
      let now = atomicLoad(got)
      if now > sent:
        twice += 1
        sent = now
      elif now == sent:
        sent += 1
        discard sigqueue(int(getpid()), 40, addr info)
    sleep 1
var action = KernelAction(handler: arrived, flags: 0x14000004'u, restorer: restore, mask: 0'u64)
for i in 0 ..< 32: info[i] = 0'i32
info[0] = 40'i32
info[2] = -1'i32
info[6] = 1234'i32
if sigaction(40, addr action, nil, 8) != 0: quit 7
var w {.noinit.}: RawThread
try: create w, worker, nil
except: quit 8
""").replace("import std / [syncio, os]", "import std / [syncio, os, rawthreads, atomics, posix/posix]")
    let x = start("signals", src("v0"))
    for i in 1 .. 25:
      let v = "v" & $i
      x.expect(src(v), 0, v & " true 0 ", "changed: step.0.")
    for _ in 0 ..< 100:
      let line = x.nextLine
      if not line.startsWith("v25 true 0 "):
        check false, "a signal got lost, arrived twice or without its value: " & line
        break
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
  let (c5, a5) = x.reload(src("v5", one))
  check c5 == 0 and "passive proc" notin a5, "it did not change: " & a5
  let (c6, a6) = x.reload(src("v6", one, after = "{.cast(assumeSync).}: pause += 0"))
  check c6 == 0 and "changed: rest" in a6 and "NOT in effect yet" notin a6, a6
  for line in x.output:
    let got = line.split(' ')[1]
    check got in ["none", "abcd", "xabcd", "yabcd"], "a task went through " & got
  x.stop
  # `main` makes the frame of `task` itself, in the size it was compiled with. So it gets
  # to a version that needs a bigger one only together with the code that makes that.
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
    check got.startsWith("v2 ab ") or got.startsWith("v2 yz "), "expected: v2 ab or yz\ngot: " & got
  y.stop
  # one that cannot go on in the new version makes small frames as long as it runs
  let z = start("suspendedold", direct("v1", "mark \"a\"\nrest()\nmark \"b\""))
  for _ in 0 ..< 50:
    if " ab " in z.nextLine: break
  let (c7, a7) = z.reload(direct("v2", "var k = default(array[1000, int])\nk[1] = 1\nrest()\n" &
                                       "if k[1] == 1: mark \"y\"\nrest()\nmark \"z\"").
                          replace("proc main() =\n", "proc main() =\n  var more = 1\n").
                          replace("step()\n    {.cast", "step()\n    more += 1\n    if more < 0: quit 6\n    {.cast"))
  check c7 == 0 and "NOT in effect yet: `main.0." in a7, a7
  for _ in 0 ..< 20:
    let got = z.nextLine
    check got.startsWith("v2 ab "), "expected: v2 ab\ngot: " & got
  z.stop

proc tPool() =
  # Tasks of the thread pool that are queued or wait for a timer in the I/O ring: none
  # may get lost or see values that are not its own.
  proc src(v, fields, first, step: string): string =
    program(step & "\necho \"" & v & " \", atomicLoad(wrong), \" \", started - atomicLoad(finished), \" \", n", """
var started = 0
var finished = 0
var wrong = 0
proc check(ok: bool) =
  if not ok: discard atomicFetchAdd(wrong, 1)
proc nap() {.passive.} =
  var res = 0
  let c = delay()
  discard submitTimeout(afterMs(20), c, addr res)
  suspend()
proc task(i: int) {.passive.} =
""" & first.indent(2) & """

  let s = Spot(a: i, b: i + 1)
  let t = "task " & $i
  nap()
  check s.a == i and s.b == i + 1
  nap()
  check t == "task " & $i
  discard atomicFetchAdd(finished, 1)
""", "type Spot = object\n" & fields.indent(2) & "\n").
      replace("import std / [syncio, os]", "import std / [syncio, os, atomics, threadpool, ioring]")
  const
    fields = "a: int\nb: int"
    more = "for i in 1..5: submit(delay task(n * 10 + i))\nstarted += 5"
    pad = "var pad = default(array[100, int])\npad[7] = i\nnap()\ncheck pad[7] == i"
  let x = start("pool", src("v1", fields, "discard", more))
  proc settles(want: string) =
    var seen = ""
    for _ in 0 ..< 400:
      seen = x.nextLine
      if seen.startsWith(want): return
      if not seen.startsWith("v"): break       # it hangs
    check false, "expected: " & want & "\ngot: " & seen
  settles "v1 0 "
  for i in 2 .. 5:
    # another frame every time
    let (c, a) = x.reload(src("v" & $i, fields, (if i mod 2 == 0: pad else: "discard"), more))
    check c == 0 and "passive proc `task` changed" in a, a
    settles "v" & $i & " 0 "
  # there is always a task that has a `Spot`
  let (c1, a1) = x.reload(src("v6", "c: int\n" & fields, "discard", more))
  check c1 == 3 and "a suspended call of `task` can still go on in its old version, which uses `Spot.0." in a1, a1
  # under another name it does not get into the way of the old one
  let (c2, a2) = x.reload(src("v7", "c: int\n" & fields, "discard", more).replace("Spot", "Place"))
  check c2 == 0, a2
  settles "v7 0 "
  let (c3, a3) = x.reload(src("v8", "c: int\n" & fields, "discard", "discard").replace("Spot", "Place"))
  check c3 == 0, a3
  settles "v8 0 0 "        # all of them have finished
  x.stop

proc tParallelLoop() =
  # The parts of a `||<` loop are tasks, too, and the loop waits for all of them.
  proc src(v, body: string): string =
    program("var part = newSeq[int](500)\nfor i in 0 ||< 500: part[i] = " & body &
            "\nvar sum = 0\nfor p in part: sum += p\necho \"" & v & " \", sum, \" \", n").
      replace("import std / [syncio, os]", "import std / [syncio, os, parfor]")
  let x = start("parallelloop", src("v1", "i"))
  for i in 1 .. 3:
    x.expect(src("v2", "i * 2"), 0, "v2 249500 ")
    x.expect(src("v3", "i"), 0, "v3 124750 ")
  x.stop

proc tImports() =
  # A patch may call a proc of the system library the program was not linked with.
  proc src(v, name: string): string =
    program("echo \"" & v & " \", " & name & "(-7.0) == 7.0, \" \", n",
            "proc " & name & "(x: float): float {.importc: \"" & name & "\", nodecl.}\n")
  const prefix = when defined(macosx): "_" else: ""
  let x = start("imports", program("""echo "v1 ", n"""))
  x.expect(src("v2", "fabs"), 0, "v2 true ")
  x.expect(src("v3", "nosuchproc"), 3, "v2 true ", "refused: cannot find the external proc `" & prefix & "nosuchproc`")
  x.expect(src("v4", "fabs"), 0, "v4 true ")
  # it is not in libc on Linux
  x.expect(src("v5", "erf").replace("(-7.0) == 7.0", "(0.0) == 0.0"), 0, "v5 true ")
  x.stop

proc tLibraries() =
  # The program opens a library, and code that comes later opens another build of it.
  proc src(v, lib: string): string =
    program("if v != " & lib & ": lib = loadLib(\"./libengine." & lib & ".so\"); v = " & lib & "\n" &
            "let f = cast[proc (): cint {.cdecl.}](symAddr(lib, \"answer\"))\necho \"" & v & " \", f(), \" \", n",
            "var lib = cast[LibHandle](nil)\nvar v = 0\n").replace("std / [syncio, os]", "std / [syncio, os, dynlib]")
  let dir = getCurrentDir() / "nimcache" / "live"
  createDir dir
  writeFile dir / "engine.c", "int answer(void) { return VERSION; }\n"
  for v in ["1", "2"]:
    let (o, code) = execCmdEx("cc -shared -fPIC -DVERSION=" & v & " -o " & quoteShell(getCurrentDir() / "libengine." & v & ".so") &
                              " " & quoteShell(dir / "engine.c"))
    check code == 0, o
  let x = start("libraries", src("v1", "1"))
  x.expect(src("v2", "1"), 0, "v2 1 ")
  x.expect(src("v3", "2"), 0, "v3 2 ")
  x.stop
  for v in ["1", "2"]: removeFile "libengine." & v & ".so"

proc tLibraryEnds() =
  # A library that came with a reload gets to clean up when the program ends. On macOS none
  # does: such a program ends without libc.
  let dir = getCurrentDir() / "nimcache" / "live"
  let (lib, trace) = (dir / "libends.so", dir / "ends.txt")
  removeFile trace
  writeFile dir / "ends.c", "#include <stdio.h>\n__attribute__((destructor)) static void bye(void) {\n" &
    "  FILE *f = fopen(\"" & trace & "\", \"w\"); if (f) fclose(f); }\n"
  let (o, code) = execCmdEx("cc -shared -fPIC -o " & quoteShell(lib) & " " & quoteShell(dir / "ends.c"))
  check code == 0, o
  # `quit` ends it without libc here, too, so `main` returns.
  proc version(step: string): string =
    program(step, "var over = false\nvar lib = cast[LibHandle](nil)\n", main = "step()\nif over: return").
      replace("std / [syncio, os]", "std / [syncio, os, dynlib]")
  let x = start("libraryends", version("""echo "v1 ", n"""))
  x.expect(version("if lib == cast[LibHandle](nil): lib = loadLib(\"" & lib & "\")\n" &
                   "echo \"v2 \", lib != cast[LibHandle](nil), \" \", n"), 0, "v2 true ")
  check not fileExists(trace), "it ends too early"
  discard x.reload(version("over = true"))
  check x.p.waitForExit == 0, "the exit code"
  x.p.close
  check fileExists(trace), "the library was not told that the program ends"

proc tDynlib() =
  # A library that only the new version uses. The init proc, which binds it in a program
  # that starts, does not run again.
  const
    Dir = when defined(macosx): "/usr/lib/" else: ""
    Zlib = when defined(macosx): "libz.1.dylib" else: "libz.so.1"
    Bzip = when defined(macosx): "libbz2.1.0.dylib" else: "libbz2.so.1.0"
  const crc = "proc crc32(crc: culong; s: cstring; len: cuint): culong {.importc, cdecl, " &
              "dynlib: \"" & Dir & Zlib & "\".}\n"
  const version = crc & "proc zlibVersion(): cstring {.importc, cdecl, dynlib: \"" & Dir & Zlib & "\".}\n"
  let x = start("dynlib", program("""echo "v1 ", n"""))
  x.expect(program("""echo "v2 ", crc32(0, "a", 1), " ", n""", crc), 0, "v2 3904355907 ", "applied")
  x.expect(program("""echo "v3 ", crc32(0, "a", 1), " ", zlibVersion()[0] == '1', " ", n""", version),
           0, "v3 3904355907 true ", "applied")
  # One that it has called already is bound again when its library or its name in there
  # changes, and only then.
  proc named(name, lib: string): string =
    "proc about(): cstring {.importc: \"" & name & "\", cdecl, dynlib: \"" & Dir & lib & "\".}\n"
  const Again = "is another external proc now"
  x.expect(program("""echo "v4 ", about()[5] == ',', " ", n""", named("zlibVersion", Zlib)), 0, "v4 false ", "applied")
  x.expect(program("""echo "v5 ", about()[5] == ',', " ", n""", named("BZ2_bzlibVersion", Bzip)), 0, "v5 true ", Again)
  x.expect(program("""echo "v6 ", about()[5] == ',', " ", n""", named("zlibVersion", Zlib)), 0, "v6 false ", Again)
  # The call would end the program, so it is found out before.
  x.expect(program("""echo "v7 ", about()[5] == ',', " ", n""", named("noSuchProc", Zlib)), 3, "v6 false ",
           "the library `" & Dir & Zlib & "` has no proc `noSuchProc`")
  x.expect(program("""echo "v8 ", about()[5] == ',', " ", n""", named("zlibVersion", "libnone.dylib")), 3, "v6 false ",
           "cannot load the library `" & Dir & "libnone.dylib` for the proc `zlibVersion`")
  x.expect(program("""echo "v9 ", about()[5] == ',', " ", n""", named("BZ2_bzlibVersion", "(libnone.dylib|" & Bzip & ")")),
           0, "v9 true ", Again)
  # two that are new, each in a library of its own
  x.expect(program("""echo "v10 ", first()[1] == '.', " ", second()[5] == ',', " ", n""",
                   named("zlibVersion", Zlib).replace("about", "first") & named("BZ2_bzlibVersion", Bzip).replace("about", "second")),
           0, "v10 true true ", "applied")
  x.stop

proc tReplacedLib() =
  # A path that is relative to where the program is, and another library under the same path.
  proc library(dir: string; answer: int) =
    writeFile dir / "own.c", "int answer(void) { return " & $answer & "; }\n"
    let (o, code) = execCmdEx("cc -shared -fPIC -o " & quoteShell(dir / "new") & " " & quoteShell(dir / "own.c"))
    if code != 0: quit "FAILURE replacedlib: " & o
    moveFile dir / "new", dir / "own.dylib"
  let dir = getCurrentDir() / "nimcache" / "live"
  library dir, 1
  let rel = "./nimcache/live/own.dylib"
  let decl = "proc answer(): cint {.importc, cdecl, dynlib: \"" & rel & "\".}\n"
  const note = "is another one now, and the program keeps the one it loaded"
  let x = start("replacedlib", program("""echo "v1 ", n"""))
  x.expect(program("""echo "v2 ", answer(), " ", n""", decl), 0, "v2 1 ")
  let (c, a) = x.reload(program("""echo "v3 ", answer(), " ", n""", decl))
  check c == 0 and note notin a, "a note without need: " & a
  library dir, 2
  x.expect(program("""echo "v4 ", answer(), " ", n""", decl), 0, "v4 1 ", "the file of the library `" & rel & "` " & note)
  x.stop
  # the full path, and one that lies beside the program
  for (name, path) in [("fulllib", dir / "fulllib" / "own.dylib"),
                       ("besidelib", (when defined(macosx): "@executable_path" else: "$ORIGIN") & "/own.dylib")]:
    let own = "proc answer(): cint {.importc, cdecl, dynlib: \"" & path & "\".}\n"
    let y = start(name, program("""echo "v1 ", n"""))
    let place = if path.isAbsolute: path.parentDir else: y.nif.parentDir
    library place, 3
    y.expect(program("""echo "v2 ", answer(), " ", n""", own), 0, "v2 3 ")
    library place, 4
    y.expect(program("""echo "v3 ", answer(), " ", n""", own), 0, "v3 3 ", "the file of the library `" & path & "` " & note)
    y.stop

proc tNoLinking() =
  # The build of a reload makes all that nifasm reads and leaves the program to it.
  testName = "nolinking"
  let dir = getCurrentDir() / "nimcache" / "live" / testName
  removeDir dir
  createDir dir
  writeFile dir / "prog.nim", "import std / syncio\necho \"it runs\"\n"
  let build = bin("nimony") & " n --nimcache:" & quoteShell(dir / "nc") & " -o:" & quoteShell(dir / "prog.exe") & " "
  proc count(pattern: string): int =
    for f in walkFiles(dir / "nc" / "n" / "*" / pattern): inc result
  var (output, code) = execCmdEx(build & "--noLinking " & quoteShell(dir / "prog.nim"))
  check code == 0 and count("*.asm.nif") > 1, "the files for nifasm: " & output
  check not fileExists(dir / "prog.exe"), "an executable in spite of --noLinking"
  (output, code) = execCmdEx(build & "--noLinking -r " & quoteShell(dir / "prog.nim"))
  check code != 0 and output.contains("--noLinking makes no executable"), "--noLinking -r: " & output
  # the same cache, so everything but the last step is up to date
  (output, code) = execCmdEx(build & "-r " & quoteShell(dir / "prog.nim"))
  check code == 0 and output.contains("it runs"), "an ordinary build after it: " & output

proc tShipped() =
  # The program runs where there is neither its source nor a compiler: every version is
  # built elsewhere, and what `nifasm` reads is copied over the files of the one before.
  let dev = start("shipped", program("""echo "v1 ", n"""))
  dev.stop
  let cache = dev.dir / "nimcache"
  var x = dev
  x.dir = dev.dir / "app"
  x.nif = x.dir / dev.nif.relativePath(cache)
  proc ship() =
    for f in walkDirRec(cache):
      if f.endsWith(".asm.nif") or f.endsWith(".c.nif") or f.endsWith(".s.nif"):
        let to = x.dir / f.relativePath(cache)
        createDir to.parentDir
        copyFile f, to
    removeFile dev.source
    moveDir cache, cache & ".away"
  proc update(src, line: string; answers: varargs[string]) =
    moveDir cache & ".away", cache
    writeFile dev.source, src
    let (built, failed) = execCmdEx(dev.buildCmd)
    check failed == 0, "cannot build: " & built
    ship()
    let (answer, code) = execCmdEx(bin("nifexec") & " reload " & quoteShell(x.nif))
    check code == 0, "exit code " & $code & "\n" & answer
    for a in answers: check a in answer, "expected in the answer: " & a & "\ngot: " & answer
    let got = x.nextLine
    check got.startsWith(line), "expected: " & line & "\ngot: " & got
  ship()
  launch x, build = false
  update program("""echo "v2 ", r, " ", n""", "var r: Small = 3\n", "type Small = range[0..5]"), "v2 3 ", "applied"
  # what `nifasm` reads the `.s.nif` files for
  update program("""echo "v3 ", r, " ", n""", "var r: Small = 3\n", "type Small = range[0..4]"), "v3 3 ", "applied", "Small"
  update program("""echo "v4 ", n"""), "v4 ", "applied"
  x.stop

proc tOptions() =
  # What the assembler refuses before it looks at the program.
  let x = start("options", program("""echo "v1 ", n"""))
  let state = quoteShell(x.dir / "other.state")
  proc refuses(args, answer: string) =
    let (o, code) = execCmdEx(bin("nifasm") & " " & args & " -o:" & quoteShell(x.dir / "other") & " " & quoteShell(x.nif))
    check code == 1 and answer in o, args & ": " & $code & " " & o
    check not fileExists(x.dir / "other.state"), args & " writes a record"
  refuses "--live-patch", "--live-patch needs the --live-state of the running program"
  refuses "--live-state:" & state & " -c", "--live-state is only supported for "
  let c = x.nif.changeFileExt("").changeFileExt("") & ".c.nif"
  moveFile c, c & ".away"
  refuses "--live-state:" & state, "to know the program's enums"
  writeFile c, "(.nif27)\n(type)\n"
  refuses "--live-state:" & state, "expected (stmts)"
  moveFile c & ".away", c
  let (o, code) = execCmdEx(bin("nifasm") & " --live-state:" & state & " -o:" & quoteShell(x.dir / "other") &
                            " tests/native/a64_float_sig.nif")
  check code == 1 and "--live-state is only supported for " in o, "Linux on arm64: " & $code & " " & o
  # the assembler does not follow the jumps of a `lenient` proc, so all of it counts as a loop
  let raw = x.dir / "raw"
  writeFile raw & ".asm.nif", "(.nif27)\n(.index)\n(stmts (arch x64) (proc :main.0.raw (params) (result) (clobber) " &
                              "(lenient) (stmts (ret))) (prepare main.0.raw (call)))\n"
  writeFile raw & ".c.nif", "(.nif27)\n(stmts)\n"
  let (o2, code2) = execCmdEx(bin("nifasm") & " --live-state:" & quoteShell(raw & ".state") & " -o:" & quoteShell(raw) &
                              " " & quoteShell(raw & ".asm.nif"))
  check code2 == 0, "a lenient proc: " & o2
  if code2 == 0:
    for name, p in load(raw & ".state").procs:
      check p.uses == LiveUses(loops: @[(0, p.size)]), "a lenient proc: " & $p.uses.loops & " of " & $p.size
  x.stop

proc tExit() =
  proc src(v: string): string =
    program("echo \"" & v & " \", paramCount() == 1 and paramStr(1) == \"-x\", \" \", n\n" &
            "if n == 20: quit 7")
  var x = start("exit", src("v1"), args = " -- -x")
  check x.p.waitForExit == 7, "the program's exit code was lost"
  x.p.close
  check x.output[0] == "v1 true 1", "the arguments of the program: " & x.output[0]
  # a request nobody waits for any more is not answered
  writeFile x.base & ".live.request", ""
  x.launch " -- -x"
  check x.p.waitForExit == 7 and x.output.len == 20, "the second run"
  x.p.close
  check not fileExists(x.base & ".live.response"), "an answer to the request of an earlier run"
  let (o4, code4) = execCmdEx(bin("nifexec") & " reload " & quoteShell(x.nif))
  check code4 == 1 and "not running" in o4, "a program that has ended: " & $code4 & " " & o4
  # what cannot be linked is not run
  let (o, code) = execCmdEx(bin("nifexec") & " run " & quoteShell(x.dir / "nothing.asm.nif"))
  check code == 1 and "failed: " in o, "a program that does not exist: " & $code & " " & o
  let (o2, code2) = execCmdEx(bin("nifexec") & " reload " & quoteShell(x.dir / "nothing.asm.nif"))
  check code2 == 1 and "not running" in o2, "a program that does not run: " & $code2 & " " & o2
  for args in ["", " run", " start prog.asm.nif"]:
    let (o3, code3) = execCmdEx(bin("nifexec") & args)
    check code3 == 1 and o3.startsWith("usage: "), "nifexec" & args & ": " & $code3 & " " & o3
  for (args, answer) in [(" run --nothing prog.asm.nif", "unknown option: --nothing"),
                         (" reload prog.asm.nif other.asm.nif", "unexpected argument: other.asm.nif")]:
    let (o3, code3) = execCmdEx(bin("nifexec") & args)
    check code3 == 1 and answer in o3, "nifexec" & args & ": " & $code3 & " " & o3

proc tEndsMeanwhile() =
  # The program ends during the build of a reload.
  proc src(v, last: string): string =
    program("echo \"" & v & " \", n\nif fileExists(paramStr(1)): " & last,
            "proc getpid(): Pid {.importc: \"getpid\", sideEffect.}\n").
      replace("import std / [syncio, os]", "import std / [syncio, os, posix/posix]")
  for (name, last, code) in [("endquit", "quit 200", 200), ("endsignal", "discard kill(getpid(), 9)", 137)]:
    let marker = getCurrentDir() / "nimcache" / "live" / (name & ".end")
    removeFile marker
    let x = start(name, src("v1", last), args = " -- " & quoteShell(marker))
    let r = startProcess(getAppDir() / "nifexec", args = ["reload", x.nif], options = {poStdErrToStdOut})
    while not fileExists(x.base & ".live.request") and r.peekExitCode == -1: sleep 1
    writeFile marker, ""
    let answer = r.outputStream.readAll
    check r.waitForExit == 1 and "the program ended" in answer, "the answer to the reload: " & answer
    r.close
    let got = x.p.waitForExit
    check got == code, "the exit code of the program: " & $got
    check ("killed by signal 9" in readFile(x.dir / "err.txt")) == (code == 137), name & ": what is told about a signal"
    x.p.close

proc tKilled() =
  # `nifexec run` is killed, and nobody waits for it: its process is still in the table.
  let marker = getCurrentDir() / "nimcache" / "live" / "killed.end"
  removeFile marker
  # on macOS the program outlives `nifexec`
  let src = program("echo \"v1 \", n\nif fileExists(paramStr(1)): quit 0")
  var x = start("killed", src, args = " -- " & quoteShell(marker))
  proc reloading(): Process =
    startProcess(getAppDir() / "nifexec", args = ["reload", x.nif], options = {poStdErrToStdOut})
  proc answers(r: Process; expected: string) =
    let start = getMonoTime()
    let answer = r.outputStream.readAll
    check r.waitForExit == 1 and expected in answer, "the answer to the reload: " & answer
    check (getMonoTime() - start).inSeconds < 60, "the reload waited for nothing"
    check not fileExists(x.base & ".live.request"), "a request was left behind"
    r.close
  # during a build
  x.p.terminate
  discard x.p.waitForExit
  x.p.close
  removeFile x.dir / "out.txt"
  x.p = startProcess("/bin/sh", args = ["-c", "exec " & bin("nifexec") & " run --build:'sleep 5' " & quoteShell(x.nif) &
    " -- " & quoteShell(marker) & " >" & quoteShell(x.dir / "out.txt") & " 2>" & quoteShell(x.dir / "err.txt")])
  while (not fileExists(x.dir / "out.txt") or x.output.len == 0) and x.p.peekExitCode == -1: sleep 5
  let r = reloading()
  while not fileExists(x.base & ".live.response.log") and r.peekExitCode == -1: sleep 1
  x.p.kill
  r.answers "`nifexec run` has ended"
  # and before the reload
  reloading().answers "not running"
  writeFile marker, ""
  discard x.p.waitForExit
  x.p.close

when defined(linux):
  proc tFromKernel() =
    ## What `child_linux` reads from the files in `/proc`.
    testName = "fromkernel"
    let maps = getTempDir() / "nifexec_maps"
    writeFile maps, "00400000-00401000 r-xp 00000000 08:01 1 /bin/prog\n" &
      "7f0000001000-7f0000002000 r--p 00000000 08:01 2 /lib/one lib.so.6\n" &
      "7f0000002000-7f0000004000 r-xp 00001000 08:01 2 /lib/one lib.so.6\n" &
      "7f0000004000-7f0000005000 r--p 00000000 08:01 3 /lib/two.so\n" &
      "7f0000005000-7f0000006000 rw-p 00000000 00:00 0 \n"
    const one = ("/lib/one lib.so.6", 0x7f0000001000'u64)
    for (address, expected) in {0x7f0000000fff'u64: ("", 0'u64), 0x7f0000001000'u64: one, 0x7f0000002000'u64: one,
                                0x7f0000003fff'u64: one, 0x7f0000004000'u64: ("/lib/two.so", 0x7f0000004000'u64),
                                0x7f0000005000'u64: ("", 0'u64), 0x7f0000006000'u64: ("", 0'u64)}:
      check libraryAt(maps, address) == expected, "the library at 0x" & toHex(address) & ": " & $libraryAt(maps, address)
    removeFile maps
    # which pages were used
    let area = posix.mmap(nil, 4 * 4096, posix.PROT_READ or posix.PROT_WRITE, posix.MAP_PRIVATE or posix.MAP_ANONYMOUS, -1, 0)
    let bytes = cast[ptr UncheckedArray[byte]](area)      # cast: memory from the system has no type
    bytes[0] = 1
    bytes[2 * 4096 + 5] = 1
    let at = cast[uint64](area)                           # cast: only the number is of use
    privateAccess Child
    let self = Child(pid: posix.getpid(), mem: -1)
    check touched(self, at, 4) == @[true, false, true, false], "the pages that were used"
    check touched(self, at + 4096, 2) == @[false, true], "the pages that were used, from the second one on"
    # There is no such process, so nobody can tell.
    check touched(Child(pid: posix.Pid(high(int32)), mem: -1), at, 2) == @[true, true], "without an answer"
    discard posix.munmap(area, 4 * 4096)

proc tHeaders() =
  ## What `child_linux` and `child_macos` say about the system, compared with its C headers.
  testName = "headers"
  var src = ""
  template same(c: string; value: untyped) =
    src.add "_Static_assert((long long)(" & c & ") == " & $int64(value) & "LL, \"" & c & "\");\n"
  template layout(c: string; T: typedesc; ours: openArray[string] = []) =
    ## Without padding, so each field starts where the one before it ends. `ours`: the
    ## fields that have other names in C.
    same "sizeof(" & c & ")", sizeof(T)
    var at = 0
    for name, value in fieldPairs(default(T)):
      if name notin ours:
        same "offsetof(" & c & ", " & name & ")", at
        same "sizeof(((" & c & "*)0)->" & name & ")", sizeof(value)
      at += sizeof(value)
  when defined(linux):
    src.add "#define _GNU_SOURCE\n#include <stddef.h>\n#include <sys/ptrace.h>\n#include <sys/user.h>\n" &
            "#include <sys/wait.h>\n#include <sys/mman.h>\n#include <linux/mman.h>\n"
    layout "struct user_regs_struct", UserRegs
    layout "struct user_fpregs_struct", UserFpRegs
    same "PTRACE_TRACEME", PTRACE_TRACEME
    same "PTRACE_CONT", PTRACE_CONT
    same "PTRACE_SINGLESTEP", PTRACE_SINGLESTEP
    same "PTRACE_GETREGS", PTRACE_GETREGS
    same "PTRACE_SETREGS", PTRACE_SETREGS
    same "PTRACE_GETFPREGS", PTRACE_GETFPREGS
    same "PTRACE_SETOPTIONS", PTRACE_SETOPTIONS
    same "PTRACE_O_TRACECLONE", PTRACE_O_TRACECLONE
    same "PTRACE_O_EXITKILL", PTRACE_O_EXITKILL
    same "__WALL", WALL
    same "MAP_FIXED_NOREPLACE", MAP_FIXED_NOREPLACE
    same "MAP_NORESERVE", MAP_NORESERVE
  else:
    src.add "#include <stddef.h>\n#include <mach/mach.h>\n#include <libproc.h>\n#include <spawn.h>\n"
    layout "mach_msg_header_t", MsgHeader
    layout "mach_msg_body_t", MsgBody
    layout "mach_msg_port_descriptor_t", PortDescriptor, ["pad", "kind"]
    layout "mach_task_basic_info_data_t", TaskInfo
    same "MACH_TASK_BASIC_INFO", MachTaskBasicInfo
    layout "struct vnode_info_path", VnodeInfoPath
    layout "struct proc_vnodepathinfo", VnodePathInfo
    same "sizeof(NDR_record_t)", sizeof(NdrRecord)
    same "offsetof(NDR_record_t, int_rep)", NdrLittleEndian.find(1'u8)
    same "NDR_INT_LITTLE_ENDIAN", 1
    same "sizeof(arm_thread_state64_t)", sizeof(ThreadState)
    same "sizeof(arm_neon_state64_t)", sizeof(NeonState)
    same "ARM_NEON_STATE64", ArmNeonState64
    same "POSIX_SPAWN_SETEXEC", SpawnSetExec
  let file = getTempDir() / "nifexec_headers.c"
  writeFile file, src
  let (output, code) = execCmdEx("cc -fsyntax-only " & quoteShell(file))
  check code == 0, output
  removeFile file

proc tOwnGroup() =
  # A program that leaves the process group it was started in.
  proc src(v: string): string =
    program("echo \"" & v & " \", n", "if setpgid(Pid(0), Pid(0)) != 0: quit 6\n").
      replace("import std / [syncio, os]", "import std / [syncio, os, posix/posix]")
  let x = start("owngroup", src("v1"))
  x.expect(src("v2"), 0, "v2 ", "changed: step.0.")
  x.stop

when defined(linux):
  const ThreadExit = """
proc syscallInstr() {.instruction: "syscall".}
proc leave(code {.register: "rdi".}: int) {.assembler, naked.} =
  var nr {.register: "rax".}: int
  nr = 60
  syscallInstr()
"""

  proc tFirstThread() =
    # The first thread has ended, another one goes on.
    proc src(v, fields: string; pause = 5): string =
      threaded(program("echo \"" & v & " \", state.a, \" \", n", ThreadExit & "var state = State(a: 3)\n",
                       "type State = object\n" & fields.indent(2) & "\n", main = "leave(0)"),
               "sleep 50\nwhile true:\n  step()\n  sleep " & $pause)
    let x = start("firstthread", src("v1", "a: int"))
    x.expect(src("v2", "a: int"), 0, "v2 3 ", "changed: step.0.")
    x.expect(src("v3", "a: int", 6), 0, "v3 3 ", "changed: worker.0.", "soon in effect: `worker.0.")
    x.expect(src("v4", "b: int\na: int", 6), 0, "v4 3 ", "keeps its value")
    x.stop

  proc tInRegister() =
    # An address that is nowhere but in a register.
    proc src(v, fields: string): string =
      threaded(program("echo \"" & v & " \", state.a, \" \", n", """
var state = State(a: 3)
proc hold(p {.register: "rdi".}: pointer) {.assembler, naked.} =
  var i {.register: "rcx".}: int
  while true: i = 1
""", "type State = object\n" & fields.indent(2) & "\n"), "hold(cast[pointer](addr state))")
    let x = start("inregister", src("v1", "a: int"))
    x.expect(src("v2", "b: int\na: int"), 3, "v1 3 ", "holds a pointer to `state.0.")
    x.stop

proc tInVectorRegister() =
  # The only address is in a vector register.
  proc src(v, fields: string): string =
    threaded(program("echo \"" & v & " \", state.a, \" \", n", """
var state = State(a: 3)
var rounds = 0
proc hold(p: float64) {.noinline.} =
  {.cast(assumeSync).}:
    while p != 0.5: rounds += 1
""", "type State = object\n" & fields.indent(2) & "\n"), "hold(cast[float64](addr state))")
  let x = start("invector", src("v1", "a: int"))
  x.expect(src("v2", "b: int\na: int"), 3, "v1 3 ", "holds a pointer to `state.0.")
  x.stop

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
proc use(s: var State) {.noinline.} =
  let a = s.a
  sleep 5
  s.a = a
proc other() {.noinline.} =
  {.cast(assumeSync).}: use state
proc hold(s: var State) {.noinline.} =
  let a = s.a
  maybeHotCodeReload()
  s.a = a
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
  # the program waits in the module when a version without it comes, and goes on
  x.expect(src("v6", "b: int\na: int").multiReplace((", livereload", ""), ("maybeHotCodeReload()", "discard")),
           0, "v6 3 ", "applied")
  x.expect(src("v7", "b: int\na: int"), 0, "v7 3 ", "applied")
  x.expect(src("v8", "c: int\nb: int\na: int"), 0, "v8 3 ", "applied")
  x.stop
  # two threads use it, and both call
  proc threads(v, fields: string): string =
    threaded(src(v, fields).replace("[syncio, os, livereload]", "[syncio, os]"),
             "while true:\n  other()\n  maybeHotCodeReload()", ", livereload")
  let t = start("threadscall", threads("v1", "a: int"))
  t.expect(threads("v2", "b: int\na: int"), 0, "v2 3 ", "applied")
  t.stop
  # the caller itself uses it
  let y = start("callerholds", src("v1", "a: int", "{.cast(assumeSync).}: hold state"))
  y.expect(src("v2", "b: int\na: int", "{.cast(assumeSync).}: hold state"), 3, "v1 3 ", "refused: no moment was found")
  y.stop
  # a program that does not come there
  const never = "if n < 0: maybeHotCodeReload()"
  let z = start("nocall", src("v1", "a: int", never))
  let (code, answer) = z.reload(src("v2", "a: int", never), "--at-call")
  check code == 3 and "it did not call `maybeHotCodeReload`" in answer, answer
  check z.nextLine.startsWith("v1 3 "), answer
  z.expect(src("v2", "a: int", never), 0, "v2 3 ", "applied",
           "note: the program did not call `maybeHotCodeReload` within 2 s")
  z.stop

tHeaders()
when defined(linux): tFromKernel()
tRecord()
tMoves()
tUses()
tFrames()
tCode()
tBroken()
tCannotBuild()
tGlobals()
tTypes()
tChangedTypes()
tAliases()
tLayout()
tBranches()
tDefaultValue()
tArrayGrows()
tLayoutSeen()
tLayoutThreads()
tParts()
tHolders()
tMarks()
tNoZero()
tNilGone()
tDropped()
tMethods()
tOverrides()
tDestroyer()
tStartsOtherwise()
tComputed()
tRenumbered()
tTwins()
tSameNameGlobals()
tClosureBack()
tDroppedLater()
tGenerations()
tStillInside()
tLoops()
tLoopThenMove()
tLoopAhead()
tOldCallsNew()
tLocalLayout()
tVarParam()
tFarPointers()
tUnreadable()
tSelfPointer()
tInVectorRegister()
tAtCall()
tPending()
tDeadStack()
when defined(linux): tDeadReturns()
tProcValue()
tInitRegister()
when defined(macosx): tLookAlikes()
tCalledTwice()
tEnums()
tOtherEnum()
tDistinct()
tWaiting()
tLoopNeedsMore()
tSignature()
tOutOfUse()
tNoRoom()
tInlined()
tThreads()
tThreadsEnd()
tNewborn()
tThreadLocals()
when defined(linux): tSignals()
tSuspended()
tPool()
tParallelLoop()
when defined(macosx):
  tImports()
  tLibraries()
  tDynlib()
  tReplacedLib()
tNoLinking()
tShipped()
tOptions()
tExit()
tEndsMeanwhile()
tKilled()
tOwnGroup()
when defined(linux):
  tFirstThread()
  tInRegister()
  # with libc, which owns the threads then
  allOpts = "-d:useLibc"
  tOwnStack()
  tImports()
  tLibraries()
  tLibraryEnds()
  tDynlib()
  tReplacedLib()
  tCode()
  tGlobals()
  tThreads()
  tNewborn()
  tThreadLocals()
  tSignals()
  tSuspended()
  tPool()
  tExit()
if failures > 0: quit $failures & " failures"
echo "live reload tests successful"
