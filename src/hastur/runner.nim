## The built-in nimony test runner: one test file, one joined group, one
## directory. `hastur test <file>` and `hastur joined <dir>` land here, and so
## does every worker the parallel pool spawns.

import std / [syncio, os, osproc, strutils, times, algorithm]
import context, counters, category, compile, joined, nativelist, parallel

# ---- the `.valgrind` golden -----------------------------------------------

proc stripValgrindPrefix(s: string): string =
  var i = 0
  if i < s.len and s.continuesWith("==", i):
    inc i, 2
    while i < s.len and s[i] in {'0'..'9'}:
      inc i
    if i < s.len and s.continuesWith("==", i):
      inc i, 2
      if i < s.len and s[i] == ' ':
        inc i
  result = s[i..^1]

proc compareValgrindOutput(s1: string, s2: string): bool =
  let marker = "HEAP SUMMARY:"
  let a = s1.find(marker)
  let b = s2.find(marker)
  if a < 0 or b < 0:
    return s1 == s2
  let lines1 = s1[a + marker.len..^1].splitLines()
  let lines2 = s2[b + marker.len..^1].splitLines()
  if lines1.len != lines2.len:
    return false
  for i in 0 .. lines1.high:
    if stripValgrindPrefix(lines1[i]) != stripValgrindPrefix(lines2[i]):
      return false
  return true


proc testValgrind*(c: var TestCounters; file: string; overwrite: bool; cat: Category; exe: string) =
  if not hasValgrind: return
  let valgrind = file.changeFileExt(".valgrind")
  let hasValgrindFile = valgrind.fileExists()
  if cat == Valgrind or hasValgrindFile:
    let (testProgramOutput, testProgramExitCode) = osproc.execCmdEx(
          "valgrind --leak-check=full --error-exitcode=1 " & exe)
    if testProgramExitCode != 0:
      failure c, file, "valgrind program exitcode 0", "exitcode " & $testProgramExitCode

    if hasValgrindFile:
      let valgrindSpec = readFile(valgrind).strip
      let success = compareValgrindOutput(valgrindSpec, testProgramOutput.strip)
      if not success:
        if overwrite:
          writeFile(valgrind, testProgramOutput)

        failure c, file, valgrindSpec, testProgramOutput


# ---- one test ------------------------------------------------------------

proc checkOutput*(c: var TestCounters; file, spec, output: string; exitCode: int; overwrite: bool) =
  ## Compares a test program's run with its `.output` or `.exitcode` file. A
  ## `.exitcode` may start with the line `exitcode: N`, the status the program
  ## must exit with; without it any non-zero status passes.
  let expected = readFile(spec).strip
  var got = output.strip
  if expected.startsWith("exitcode:"):
    got = "exitcode: " & $exitCode & (if got.len > 0: "\n" & got else: "")
  if expected != got:
    if overwrite:
      writeFile(spec, if expected.startsWith("exitcode:"): got & "\n" else: output)
    failure c, file, expected, got

proc testFile*(c: var TestCounters; file: string; overwrite: bool; cat: Category; forward: string) =
  #echo "TESTING ", file
  let failuresBefore = c.failures
  inc c.total
  let backendTag =
    if walkUsesNative(file, cat): BackendDirNative else: BackendDirC
  let (compilerOutput, compilerExitCode) =
    if backendTag == BackendDirNative:
      execNimonyNative(nimonyNativeCmdFor(forward) & quoteShell(file))
    else:
      execNimony(nimonyCmdFor(file, cat, forward) & quoteShell(file), cat)

  let msgs = file.changeFileExt(".msgs")

  var expectedExitCode = 0
  if msgs.fileExists():
    let msgSpec = readFile(msgs).strip
    let strippedOutput = removeMakeErrors(compilerOutput)
    let success = msgSpec == strippedOutput
    if not success:
      if overwrite:
        writeFile(msgs, strippedOutput)
      failure c, file, msgSpec, strippedOutput
    expectedExitCode = if msgSpec.containsError: 1 else: 0
  elif overwrite and cat == Tracked:
    writeFile(msgs, removeMakeErrors(compilerOutput))
  if compilerExitCode != expectedExitCode:
    failure c, file, "compiler exitcode " & $expectedExitCode, compilerOutput & "\nexitcode " & $compilerExitCode

  if compilerExitCode == 0:
    let cfile = file.changeFileExt(".nim.c")
    if targetIs64bit and cfile.fileExists():
      let nimcacheC = generatedFile(file, ".c", backendTag)
      diffFiles c, file, cfile, nimcacheC, overwrite

    if cat notin {Basics, Tracked, Check, CheckFull}:
      let exe = file.generatedExeFile(backendTag)
      let (testProgramOutput, testProgramExitCode) = osproc.execCmdEx(quoteShell exe)
      var output = file.changeFileExt(".output")
      if testProgramExitCode != 0:
        output = file.changeFileExt(".exitcode")
        if not output.fileExists():
          failure c, file, "test program exitcode 0", "exitcode " & $testProgramExitCode & "\n" & testProgramOutput
      elif not output.fileExists() and file.changeFileExt(".exitcode").fileExists():
        # the test is there for the failure it expects: a program that runs
        # through has lost the check, whatever it prints
        failure c, file, "test program fails with\n" &
          readFile(file.changeFileExt(".exitcode")).strip,
          "exitcode 0\n" & testProgramOutput
      if output.fileExists():
        checkOutput c, file, output, testProgramOutput, testProgramExitCode, overwrite
      elif testProgramExitCode == 0 and testProgramOutput.strip.len > 0 and
           (joinable(file, cat) or (overwrite and cat == Bench)):
        # A joined member's share of the group's output is its `.output` file,
        # so a member that prints without one would leave text nothing accounts
        # for. Such a test fails, alone as in its group, so that joining does
        # not change its verdict. `--overwrite` is where that gap gets closed:
        # record what the test prints (which also gives it an output check it
        # never had).
        #
        # A `bench` test is the same bargain reached from the other side: its
        # smoke run prints checksums and nothing else, so what it prints is
        # exactly the golden — `hastur --overwrite bench` is how one is made.
        if overwrite:
          writeFile(output, testProgramOutput)
        else:
          failure c, file, "the test prints but has no " & output.extractFilename &
            "; add one with what it must print (`hastur --overwrite test " &
            file & "` writes what it prints now). It printed:\n" &
            testProgramOutput

      when defined(linux):
        testValgrind c, file, overwrite, cat, quoteShell exe

    # Only diff `.nif` expected outputs for `nosystem` tests: these do not
    # depend on `lib/std/system.nim` and so remain stable across system
    # changes. With the phase validator in place, diffing NIF for normal
    # tests causes noisy churn without meaningfully improving coverage.
    if cat == Basics and targetIs64bit:
      let ast = file.changeFileExt(".nif")
      if ast.fileExists():
        let nif = generatedFile(file, ".s.nif")
        diffFiles c, file, ast, nif, overwrite

  if c.failures == failuresBefore:
    echoTestSuccess(file)

# ---- one joined group ----------------------------------------------------
# Which tests a group contains, and why grouping them pays, is `joined.nim`.

proc joinedTest*(c: var TestCounters; dir: string; files: seq[string];
                overwrite: bool; forward: string) =
  ## Run `files` as one program. On any divergence — the group does not
  ## compile, the program exits non-zero, or the output is not what the
  ## members' `.output` files allow one after another (`matchJoinedOutput`) —
  ## fall back to running each member on its own, so the report names the
  ## test that actually broke.
  var driverSrc = "# Generated by hastur; see `joinedTest`. Not a test itself.\n"
  for f in files:
    driverSrc.add "import \"" & f.splitFile.name & "\"\n"
  let driver = dir / JoinedDriver.addFileExt(".nim")
  # Rewrite only on change: an untouched driver keeps its mtime, so a group
  # whose members did not change stays fully cached across runs.
  if not fileExists(driver) or readFile(driver) != driverSrc:
    writeFile(driver, driverSrc)

  # A group is compiled by a single backend: whether that is the native one is a
  # property of the members, not of the generated driver (which has no test
  # sidecars of its own to look at). All-or-nothing on purpose — splitting a
  # directory into a native group and a C group would add a whole second
  # process tree, and the fixed cost of one of those is most of what a group
  # costs, so the split would give the time back.
  var native = files.len > 0 and nativeJoinable(dir)
  if native:
    for f in files:
      if not walkUsesNative(f, Normal): native = false; break

  template bail(reason: string; detail: string) =
    echo dir, ": joined group ", reason, "; re-running its ", files.len,
         " tests individually"
    if detail.len > 0: echo detail
    # With the backend the group was compiled with: the re-run is there to
    # name the member that broke the group, and a member of a C group that is
    # individually native-eligible would otherwise switch backends only
    # because some other member diverged.
    let walkNativeBefore = walkNative
    if not native: walkNative = false
    let failuresBefore = c.failures
    for f in files: testFile c, f, overwrite, Normal, forward
    walkNative = walkNativeBefore
    if c.failures == failuresBefore:
      # Joining must not change a member's verdict, so this is the group's
      # fault: members that interfere (add a `.nojoin` to one), or a joined
      # check that disagrees with `testFile`. Passing here would rerun every
      # member on every run without anyone noticing.
      failure c, dir, "joined group " & reason & ", but each of its " &
        $files.len & " tests passes alone: the group broke, not a member"
    return

  let (compilerOutput, compilerExitCode) =
    if native:
      execNimonyNative(nimonyNativeCmdFor(forward) & quoteShell(driver))
    else:
      execNimony(nimonyCmdFor(driver, Normal, forward) & quoteShell(driver), Normal)
  if compilerExitCode != 0:
    bail "did not compile", compilerOutput

  let exe = driver.generatedExeFile(
    if native: BackendDirNative else: BackendDirC)
  let (progOutput, progExitCode) = osproc.execCmdEx(quoteShell exe)
  if progExitCode != 0:
    bail "exited with " & $progExitCode, progOutput
  var specs: seq[string] = @[]
  for f in files: specs.add memberOutputSpec(f)
  let diff = matchJoinedOutput(specs, progOutput)
  if not diff.ok:
    bail "printed unexpected output", describe(diff, files)

  for f in files:
    inc c.total
    echoTestSuccess f

# ---- one directory, and the three commands that name a target -------------

proc testDir*(c: var TestCounters; dir: string; overwrite: bool; cat: Category; forward: string) =
  let members = joinMembers(dir, cat, overwrite)
  let joined = members.len >= MinJoinGroup
  var files: seq[string] = @[]
  for x in walkDir(dir):
    if x.kind == pcFile and x.path.endsWith(".nim") and not isGeneratedTestFile(x.path):
      # When the directory has a joined group its members are covered by that
      # single program; only what is left over still needs a run of its own.
      if not (joined and joinable(x.path, cat)):
        files.add x.path
  sort files
  if cat in {Compat, Basics}:
    removeDir nimcacheDir
  if joined:
    joinedTest c, dir, members, overwrite, forward
  if parallelJobs > 1 and canRunParallel(cat):
    if files.len > 0:
      var work: seq[WorkItem] = @[]
      for f in items files:
        work.add WorkItem(path: f, weight: 1)
      parallelTestDir(c, work, overwrite, cat, forward, parallelJobs)
  else:
    for f in items files:
      testFile c, f, overwrite, cat, forward
  if cat in {Compat, Basics}:
    removeDir nimcacheDir

proc test*(t: string; overwrite: bool; cat: Category; forward: string) =
  var c = TestCounters(total: 0, failures: 0)
  testFile c, t, overwrite, cat, forward
  if c.failures > 0:
    quit "FAILURE: Test failed."

proc testDirCmd*(dir: string; overwrite: bool; forward: string) =
  var c = TestCounters(total: 0, failures: 0)
  let t0 = epochTime()
  testDir c, dir, overwrite, categoryOfDir(dir), forward
  reportFailures c
  echo c.total - c.failures, " / ", c.total, " tests successful in ", formatFloat(epochTime() - t0, ffDecimal, precision=2), "s."
  if c.failures > 0:
    quit "FAILURE: Some tests failed."
  else:
    echo "SUCCESS."

proc joinedDirCmd*(dir: string; overwrite: bool; forward: string) =
  ## `hastur joined <dir>` — the worker the parallel pool spawns for a group.
  ## Exits with the number of failed members so the parent can tally them (a
  ## per-file `hastur test` worker exits 1, i.e. its own single failure).
  var c = TestCounters(total: 0, failures: 0)
  # The group's membership does not depend on `--overwrite`; only whether the
  # members are compiled together does.
  let members = joinMembers(dir, categoryOfDir(dir), overwrite = false)
  if not overwrite and members.len >= MinJoinGroup:
    joinedTest c, dir, members, overwrite, forward
  else:
    for f in members: testFile c, f, overwrite, Normal, forward
  if c.failures > 0:
    echo "FAILURE: ", c.failures, " of ", c.total, " tests in ", dir, " failed."
    quit min(c.failures, 125)
