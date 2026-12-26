## The incremental-build regression: drive `nimony c --report` through a fixed
## sequence of scenarios and assert which phases actually re-ran.

import std / [syncio, os, osproc, strutils, times, algorithm, sequtils]

import context
import ".." / gear2 / modnames
from ".." / lib / nifindexes import readIndex, InitOwnProc, InitForwards

# ---- Incremental-build regression test ------------------------------------
# `nifmake --report` prints a machine-readable summary of which commands
# actually executed during one nifmake invocation. We drive `bin/nimony c
# --report` over `tests/incremental/sample.nim` through a sequence of
# scenarios and assert on the per-phase counts. This catches mtime-tracking
# regressions (e.g. tools that drift back into "always rewrite" and trigger
# perpetual rebuilds, or staleness checks that miss real edits) without
# the brittleness of comparing file timestamps.

type ReportEntry = tuple[cmd: string, count: int]

proc parseNifmakeReports*(output: string): seq[seq[ReportEntry]] =
  ## Each `nifmake-report …` line in `output` becomes one inner seq. Lines
  ## without entries (an up-to-date no-op) yield an empty seq plus the
  ## sentinel `total=0` entry that nifmake always emits.
  result = @[]
  for line in output.splitLines:
    if not line.startsWith("nifmake-report"): continue
    var entries: seq[ReportEntry] = @[]
    for part in line.split(' '):
      if part.len == 0 or part == "nifmake-report": continue
      let eq = part.find('=')
      if eq < 0: continue
      try: entries.add((part[0 ..< eq], parseInt(part[eq+1 .. ^1])))
      except ValueError: discard
    result.add entries

proc reportField*(entries: seq[ReportEntry]; cmd: string): int =
  for e in entries:
    if e.cmd == cmd: return e.count
  result = 0

proc filesBySuffix(cache, suffix: string): seq[string] =
  result = @[]
  for f in walkDirRec(cache):
    if f.endsWith(suffix): result.add f
  sort result

proc mainHexedPerBackend(cache: string): seq[(string, string)] =
  ## `(backend directory name, content of the main module's .x.nif)` for every
  ## backend that has built under `cache`. `deps.backendDirName` puts each
  ## backend's main-specific artifacts into `<tag>/<mainmod>/`, so this is one
  ## entry per backend that has built here. A plugin's sub-compile caches sit
  ## in `cache` too and have backend directories of their own: skip them.
  result = @[]
  for kind, tagDir in walkDir(cache):
    if kind != pcDir or isPluginScratchDir(cache, tagDir.lastPathPart): continue
    for kind2, mainDir in walkDir(tagDir):
      if kind2 != pcDir: continue
      for f in walkFiles(mainDir / "*.x.nif"):
        result.add (tagDir.lastPathPart, readFile(f))
  sort result

proc incrementalTests*() =
  ## Drive `bin/nimony c --report` through a fixed sequence of scenarios on
  ## `tests/incremental/sample.nim` and assert the per-nifmake-invocation
  ## command counts. Fails the run on the first divergence; restores the
  ## sample file regardless of outcome.
  let t0 = epochTime()
  let src = "tests/incremental/sample.nim"
  let dep = "tests/incremental/inlinedep.nim"
  let cache = "nimcache" / "incremental"
  let nimony = "bin" / "nimony".addFileExt(ExeExt)
  for f in [src, dep]:
    if not fileExists(f):
      quit "incremental: " & f & " missing"
  if not fileExists(nimony):
    quit "incremental: " & nimony & " not found; run `hastur build nimony` first"
  removeDir cache

  # `-r` so every phase also runs the result: a rebuild that nifmake skipped
  # when it should not have leaves a stale binary behind, and a report count
  # alone would not notice (see the `inline-dep` phase).
  let baseCmd = nimony.quoteShell & " c -r --silentMake --report --nimcache:" &
                cache.quoteShell & " " & src.quoteShell
  let originalSrc = readFile(src)
  let originalDep = readFile(dep)

  proc restoreSources() =
    writeFile(src, originalSrc)
    writeFile(dep, originalDep)

  var lastOutput = ""
  proc run(label: string; cmd = baseCmd): seq[seq[ReportEntry]] =
    let (output, ec) = execCmdEx(cmd)
    lastOutput = output
    if ec != 0:
      stdout.write output
      restoreSources()
      quit "incremental: '" & label & "' compile failed"
    parseNifmakeReports(output)

  var failures: seq[string] = @[]
  template expect(cond: bool; msg: string) =
    if not (cond): failures.add msg

  # Phase 1: cold cascade — both nifmake invocations should run real work.
  block:
    let r = run("cold")
    expect r.len == 2, "cold: expected 2 nifmake invocations, got " & $r.len
    if r.len == 2:
      expect reportField(r[0], "total") > 0, "cold: frontend ran 0 commands"
      expect reportField(r[1], "total") > 0, "cold: backend ran 0 commands"

  # Phase 2: no-op rebuild — both reports should show total=0.
  block:
    let r = run("noop")
    if r.len == 2:
      expect reportField(r[0], "total") == 0,
             "noop: frontend re-ran " & $reportField(r[0], "total") & " commands"
      expect reportField(r[1], "total") == 0,
             "noop: backend re-ran " & $reportField(r[1], "total") & " commands"

  # Phase 3: touch (no content change). The touched module's own chain runs
  # once — sem, hexer, emit, codegen — and its `.s.idx.nif`/`.c.idx.nif`
  # spare every other module. Its `.c` comes out byte for byte the same, so
  # lengc leaves it alone and neither the C compiler nor the link runs
  # (doc/internals/ic.md, rule 1). A second build has nothing to do: a node
  # that ran is up to date even when its output came out the same.
  block:
    setLastModificationTime(src, getTime())
    var r = run("touch")
    if r.len == 2:
      expect reportField(r[0], "nimsem") == 1,
             "touch: nimsem ran " & $reportField(r[0], "nimsem") & " times (expected 1)"
      expect reportField(r[1], "lengc") == 1,
             "touch: lengc ran " & $reportField(r[1], "lengc") & " times (expected 1)"
      expect reportField(r[1], "cc") == 0,
             "touch: cc ran " & $reportField(r[1], "cc") & " times (expected 0)"
    r = run("touch-settle")
    if r.len == 2:
      expect reportField(r[0], "total") == 0 and reportField(r[1], "total") == 0,
             "touch-settle: re-ran " & $(reportField(r[0], "total") + reportField(r[1], "total")) &
             " commands (expected 0)"

  # Phase 4: real content edit — full cascade.
  block:
    writeFile(src, originalSrc & "\necho \"incremental edited\"\n")
    let r = run("edit")
    if r.len == 2:
      expect reportField(r[0], "nimsem") >= 1,
             "edit: nimsem did not re-run"
      expect reportField(r[1], "total") > 0,
             "edit: backend ran 0 commands"
    # Undo the edit and let the cache settle on the restored file, so the next
    # phase's only change is the one it makes itself.
    writeFile(src, originalSrc)
    discard run("resettle")

  # Phase 5: edit an imported module's `.inline` proc and nothing else. The
  # importer's own `.c.nif` still says only "call bump"; the body is spliced
  # in one stage later, by lengc, out of the callee's `.c.nif`. So the
  # importer's codegen depends on a file that is not its own input unless
  # `deps.addInlineSourceInputs` declares it, and without that edge nifmake
  # leaves the importer's `.c` untouched: a link error when the edit moves a
  # symbol the splice names, and a silently stale binary when it does not
  # (nim-lang/nimony#1897). Two `.c` files must be regenerated here — the
  # callee's, because its body changed, and the importer's, because of the
  # splice — and the program has to print the new value.
  block:
    writeFile(dep, originalDep.replace("x + 1", "x + 1000"))
    let r = run("inline-dep")
    if r.len == 2:
      expect reportField(r[1], "lengc") >= 2,
             "inline-dep: lengc ran " & $reportField(r[1], "lengc") &
             " times (expected the callee's and the importer's)"
    expect lastOutput.contains("1010"),
           "inline-dep: ran a stale inlined body; expected the program to print 1010"

  restoreSources()
  discard run("inline-dep-settle")

  # Phase 5b: edit the body of an imported proc that is not `.inline`. No
  # other module reads it — the importer's code only calls it — so the
  # callee's `.c.idx.nif` stays as it was and exactly one translation unit is
  # regenerated and compiled (doc/internals/ic.md).
  block:
    writeFile(dep, originalDep.replace("x * 3", "x * 5"))
    let r = run("body-dep")
    if r.len == 2:
      expect reportField(r[0], "nimsem") == 1,
             "body-dep: nimsem ran " & $reportField(r[0], "nimsem") & " times (expected 1)"
      expect reportField(r[1], "lengc") == 1,
             "body-dep: lengc ran " & $reportField(r[1], "lengc") & " times (expected 1)"
      expect reportField(r[1], "cc") == 1,
             "body-dep: cc ran " & $reportField(r[1], "cc") & " times (expected 1)"
    expect lastOutput.contains("35"),
           "body-dep: ran a stale body; expected the program to print 35"

  restoreSources()
  discard run("body-dep-settle")

  # Phase 5b2: edit a long string literal in an imported proc's body. The
  # literal is a program-wide constant, so the callee's Leng interface changes
  # and every module's lengc runs; only the callee's `.c` comes out
  # different, and only it is compiled again (nim-lang/nimony#3408).
  block:
    writeFile(dep, originalDep.replace("greetings from inlinedep",
                                       "greetings from the edited inlinedep"))
    let r = run("literal-dep")
    if r.len == 2:
      expect reportField(r[1], "lengc") >= 2,
             "literal-dep: lengc ran " & $reportField(r[1], "lengc") &
             " times (expected every module's)"
      expect reportField(r[1], "cc") == 1,
             "literal-dep: cc ran " & $reportField(r[1], "cc") & " times (expected 1)"
    expect lastOutput.contains("the edited inlinedep"),
           "literal-dep: ran a stale literal"

  restoreSources()
  discard run("literal-dep-settle")

  # Phase 5c: edit the body of an imported generic proc. The importer
  # instantiates it from that body, so the callee's interface checksum covers
  # generic bodies — private ones too: the edited `genericBase` is reached only
  # through the exported `twice`. Without that the importer is not re-semmed
  # and keeps its stale instance.
  block:
    writeFile(dep, originalDep.replace("  400\n", "  4000\n"))
    let r = run("generic-dep")
    if r.len == 2:
      expect reportField(r[0], "nimsem") >= 2,
             "generic-dep: nimsem ran " & $reportField(r[0], "nimsem") &
             " times (expected the callee's and the importer's)"
    expect lastOutput.contains("8000"),
           "generic-dep: ran a stale generic instance; expected the program to print 8000"

  restoreSources()
  discard run("generic-dep-settle")

  # Phase 5d: options. nifmake sees files, not flags, so the driver records
  # the options artifacts were made with (the `(optionkey …)` of each
  # module's `.s.deps.nif` for the frontend,
  # `<nimcache>/<backend>/<main>/config.nif` for the backend) and remakes
  # them when they differ. A define reaches sem, so both stages rerun; `--opt`
  # only the backend. Repeating a build changes
  # nothing, and neither does going back to the options it started with
  # but once.
  block:
    proc withOptions(opts: string): string =
      nimony.quoteShell & " c -r " & opts & " --silentMake --report --nimcache:" &
        cache.quoteShell & " " & src.quoteShell
    var r = run("define", withOptions("-d:incrementalProbe"))
    if r.len == 2:
      expect reportField(r[0], "nimsem") >= 1, "define: nimsem did not re-run"
      expect reportField(r[1], "cc") >= 1, "define: the backend did not re-run"
    r = run("define-settle", withOptions("-d:incrementalProbe"))
    if r.len == 2:
      expect reportField(r[0], "total") == 0 and reportField(r[1], "total") == 0,
             "define-settle: re-ran commands"
    r = run("opt", withOptions("-d:incrementalProbe --opt:size"))
    if r.len == 2:
      expect reportField(r[0], "total") == 0,
             "opt: the frontend re-ran " & $reportField(r[0], "total") & " commands"
      expect reportField(r[1], "cc") >= 1, "opt: the C compiler did not re-run"
    r = run("opt-settle", withOptions("-d:incrementalProbe --opt:size"))
    if r.len == 2:
      expect reportField(r[0], "total") == 0 and reportField(r[1], "total") == 0,
             "opt-settle: re-ran commands"
    r = run("options-back")
    if r.len == 2:
      expect reportField(r[0], "nimsem") >= 1, "options-back: nimsem did not re-run"
      expect reportField(r[1], "cc") >= 1, "options-back: the backend did not re-run"
    r = run("options-back-settle")
    if r.len == 2:
      expect reportField(r[0], "total") == 0 and reportField(r[1], "total") == 0,
             "options-back-settle: re-ran commands"

    # A different backend configuration may overwrite outputs and then fail
    # to link. Retrying the *old* configuration must not trust the old memo.
    let (outp, ec) = execCmdEx(withOptions("--passC:-DIC_RETRY --passL:-lnimony_missing_ic_lib"))
    let failed = parseNifmakeReports(outp)
    expect ec != 0 and failed.len == 2 and reportField(failed[1], "cc") > 0 and
           reportField(failed[1], "link") == 1, "options-fail: expected a link failure: " & outp
    r = run("options-retry")
    expect r.len == 2 and reportField(r[0], "total") == 0 and reportField(r[1], "cc") > 0,
           "options-retry: expected only the backend to rebuild after a failed link"
    r = run("options-retry-settle")
    expect r.len == 2 and reportField(r[0], "total") == 0 and reportField(r[1], "total") == 0,
           "options-retry-settle: re-ran commands"

  # The DCE files, on a cache of their own: the edits above keep the backend
  # from settling. A local shifts every `SymId` after it, and no live file may
  # move; then `sample` calls `livedep.unusedProc`, and only `livedep`'s may.
  block:
    let dceCache = "nimcache" / "incremental-dce"
    removeDir dceCache
    let dceCmd = nimony.quoteShell & " c -r --silentMake --report --nimcache:" &
                 dceCache.quoteShell & " " & src.quoteShell
    discard run("dce-cold", dceCmd)
    let edited = originalDep.replace("  x + 1\n", "  let step = 1\n  x + step\n")
    expect edited != originalDep, "dce-local: the edit no longer applies to " & dep
    writeFile(dep, edited)
    var r = run("dce-local", dceCmd)
    if r.len == 2:
      # `dceLive` does rerun: its inputs are the `.x.nif`s that carry the
      # analysis, and the edited module's did change. What must not happen is
      # that it moves a live file — so only the modules whose `.x.nif` was
      # remade re-emit: the edited one, and `sample`, whose hexer re-ran
      # because `bump` is `.inline` and so part of the edited module's
      # interface.
      expect reportField(r[1], "dceEmit") <= 2,
             "dce-local: dceEmit ran " & $reportField(r[1], "dceEmit") & " times (expected at most 2)"
    r = run("dce-local-settle", dceCmd)
    if r.len == 2:
      expect reportField(r[1], "dceEmit") == 0,
             "dce-local-settle: dceEmit ran " & $reportField(r[1], "dceEmit") & " times (expected 0)"

    let liveFiles = filesBySuffix(dceCache, ".live.nif")
    # every module's `dceEmit` output: the stdlib's `.x.nif` are in the
    # stdlib cache, but each module of the program gets its `.c.nif` here
    let modules = filesBySuffix(dceCache, ".c.nif").len
    expect liveFiles.len == modules,
           "live-edit: " & $liveFiles.len & " live files for " & $modules & " modules"
    let before = liveFiles.mapIt(readFile(it))
    writeFile(src, originalSrc & "\necho unusedProc(10)\n")
    r = run("live-edit", dceCmd)
    expect lastOutput.splitLines.anyIt(it.strip == "20"),
           "live-edit: the program did not print '20'"
    var moved = 0
    for i, f in liveFiles:
      let now = readFile(f)
      if now != before[i]:
        inc moved
        expect "unusedProc" in now and "unusedProc" notin before[i],
               "live-edit: " & f & " moved without `unusedProc` becoming live"
    expect moved == 1, "live-edit: " & $moved & " live files moved, expected 1"
    if r.len == 2:
      let emits = reportField(r[1], "dceEmit")
      let most = moved + reportField(r[1], "hexer")
      expect emits in 1 .. most,
             "live-edit: dceEmit ran " & $emits & " times, expected 1 .. " & $most

  restoreSources()

  # Phase 6: switch backends without touching a source file. `nimony c` and
  # `nimony n` do not produce the same artifacts from the same input — hexer
  # alone runs with or without `--native`, which changes the main module's
  # `.x.nif` — and nifmake reruns a node only when its input or output files
  # changed, never when a tool's flags did. So sharing one directory would not
  # make the second backend overwrite the first: it would make it reuse the
  # first one's artifacts, silently, for as long as the sources hold still.
  # `deps.backendDirName` keeps the two populations apart; assert that both
  # exist afterwards, that they disagree, and that the C build the native one
  # ran on top of came through untouched.
  var phases = 10  # cold, noop, touch, edit, inline-dep, body-dep, generic-dep, options, dce-local, live-edit
  let arkham = "bin" / "arkham".addFileExt(ExeExt)
  let nifasm = "bin" / "nifasm".addFileExt(ExeExt)
  let haveNative = fileExists(arkham) and fileExists(nifasm)
  if haveNative:
    inc phases
    block:
      let before = mainHexedPerBackend(cache)
      expect before.len == 1,
             "backend-switch: expected 1 backend directory before, got " & $before.len
      let nativeCmd = nimony.quoteShell & " n -r --silentMake --report --nimcache:" &
                      cache.quoteShell & " " & src.quoteShell
      let (nativeOut, nativeEc) = execCmdEx(nativeCmd)
      if nativeEc != 0:
        stdout.write nativeOut
        restoreSources()
        quit "incremental: 'backend-switch' native compile failed"
      let after = mainHexedPerBackend(cache)
      expect after.len == 2,
             "backend-switch: expected a directory per backend, got " & $after.len &
             " (" & after.mapIt(it[0]).join(", ") & ")"
      if after.len == 2 and before.len == 1:
        expect after[0][1] != after[1][1],
               "backend-switch: both backends stored the same main .x.nif"
        let cBefore = after.filterIt(it[0] == before[0][0])
        expect cBefore.len == 1 and cBefore[0][1] == before[0][1],
               "backend-switch: the native build rewrote the C backend's main .x.nif"

  when defined(amd64):
    # Dropping x86v3 must undo both -march and AVX2 vectorization (#3628).
    # Compile only: the host may lack AVX2.
    for (backend, tool) in [("c", "cc"), ("n", "optimize")]:
      if backend == "n" and not haveNative: continue
      let cmd = nimony.quoteShell & " " & backend & " --opt:speed --silentMake --report --nimcache:" &
                cache.quoteShell & " "
      discard run(backend & "-x86v3", cmd & "--cpuExtension:x86v3 " & src.quoteShell)
      let r = run(backend & "-baseline", cmd & src.quoteShell)
      expect r.len == 2 and reportField(r[0], "total") == 0 and reportField(r[1], tool) > 0,
             backend & "-baseline: expected only the backend to re-run " & tool

  # A dependency absent during a change of --passC misses --rerun. Its
  # generated C is unchanged when it returns, but its object must reflect
  # the new flags. Check the value in the dependency, not just cc counts.
  block:
    inc phases
    let root = "nimcache" / "incremental-cc"
    removeDir root
    createDir root
    writeFile root / "dep.nim", """
let fromC {.importc: "NIMONY_TEST_VALUE", nodecl.}: cint
proc value*(): cint {.noinline.} = fromC
"""
    let app = "import std/syncio, dep\necho \"value \", value()\n"
    let cmd = absolutePath(nimony).quoteShell & " c -r --silentMake --nimcache:cache --passC:-DNIMONY_TEST_VALUE="
    var firstObjects: seq[string] = @[]
    for (label, source, flag, expected) in [
        ("cc-first", app, "11", "value 11"),
        ("cc-switch", "", "22", "value 22"),
        ("cc-absent", "import std/syncio\necho \"absent\"\n", "11", "absent"),
        ("cc-restore", app, "11", "value 11")]:
      if source.len > 0: writeFile root / "app.nim", source
      let (output, ec) = execCmdEx(cmd & flag & " app.nim", workingDir = root)
      expect ec == 0 and output.strip == expected, label & ": expected " & expected & ", got: " & output.strip
      # GCC names its profile data after the object path. Changing flags
      # must not move objects or leave one copy per configuration.
      if label == "cc-first": firstObjects = filesBySuffix(root / "cache" / BackendDirC, ".o")
      if label == "cc-switch":
        expect firstObjects.len > 0 and firstObjects == filesBySuffix(root / "cache" / BackendDirC, ".o"),
               "cc-switch: changing --passC changed the object paths"

  # Phases 7-11: files read at compile time that no source file mentions —
  # what a `.plugin` reports through `plugins.dependsOn` and what `slurp`
  # folds (nim-lang/nimony#1378). Nothing in the module's own inputs changes
  # when such a file is edited, so without the `(dependency …)` bookkeeping
  # the `.s.nif` looks current forever and the program keeps printing the old
  # contents. Driven from a fixture of its own so the plugin build node does
  # not perturb the counts asserted above.
  let depSrc = "tests/incremental/plugindep.nim"
  let pluginData = "tests/incremental/plugindata.txt"
  let slurpData = "tests/incremental/slurpdata.txt"
  let depCache = "nimcache" / "incremental-deps"
  if fileExists(depSrc) and fileExists(pluginData) and fileExists(slurpData):
    phases += 5
    let originalPluginData = readFile(pluginData)
    let originalSlurpData = readFile(slurpData)
    removeDir depCache
    let depCmd = nimony.quoteShell & " c -r --silentMake --report --nimcache:" &
                 depCache.quoteShell & " " & depSrc.quoteShell

    var depOutput = ""
    proc runDep(label: string): seq[seq[ReportEntry]] =
      let (output, ec) = execCmdEx(depCmd)
      depOutput = output
      if ec != 0:
        stdout.write output
        writeFile(pluginData, originalPluginData)
        writeFile(slurpData, originalSlurpData)
        restoreSources()
        quit "incremental: '" & label & "' compile failed"
      parseNifmakeReports(output)

    # Phase 7: cold build establishes the baseline and records both files.
    block:
      discard runDep("dep-cold")
      expect depOutput.contains("plugin-one"),
             "dep-cold: plugin did not read its data file"
      expect depOutput.contains("slurp-one"),
             "dep-cold: slurp did not read its data file"

    # Phase 8: nothing changed — the extra inputs must not make the node
    # perpetually stale.
    block:
      let r = runDep("dep-noop")
      if r.len == 2:
        expect reportField(r[0], "total") == 0,
               "dep-noop: frontend re-ran " & $reportField(r[0], "total") & " commands"
        expect reportField(r[1], "total") == 0,
               "dep-noop: backend re-ran " & $reportField(r[1], "total") & " commands"

    # Phase 9: edit the file the plugin reads. Two caches have to give way —
    # nifmake's (the module is re-semmed at all) and `runPlugin`'s memo of the
    # plugin output, which is keyed on the input tree and so did not change.
    block:
      writeFile(pluginData, "plugin-two")
      let r = runDep("dep-plugin-edit")
      if r.len == 2:
        expect reportField(r[0], "nimsem") >= 1,
               "dep-plugin-edit: nimsem did not re-run"
      expect depOutput.contains("plugin-two"),
             "dep-plugin-edit: ran a stale plugin expansion; expected 'plugin-two'"

    # Phase 10: same for the file `slurp` folded.
    block:
      writeFile(slurpData, "slurp-two")
      let r = runDep("dep-slurp-edit")
      if r.len == 2:
        expect reportField(r[0], "nimsem") >= 1,
               "dep-slurp-edit: nimsem did not re-run"
      expect depOutput.contains("slurp-two"),
             "dep-slurp-edit: folded a stale slurp; expected 'slurp-two'"

    # Phase 11: DELETE the plugin's data file. It cannot be listed as a
    # nifmake input any more, so the re-sem is forced by dropping the output
    # instead — and that must happen exactly once. A run that keeps forcing it
    # is the failure mode this phase exists to catch: the re-sem no longer
    # records the file, so the build after it has to be a clean no-op.
    block:
      removeFile(pluginData)
      discard runDep("dep-delete")
      expect depOutput.contains("plugin-data-missing"),
             "dep-delete: kept a stale plugin expansion after the data file vanished"
      let r = runDep("dep-delete-settle")
      if r.len == 2:
        expect reportField(r[0], "total") == 0,
               "dep-delete-settle: frontend re-ran " & $reportField(r[0], "total") &
               " commands; a missing dependency must force ONE rebuild, not a loop"
    writeFile(pluginData, originalPluginData)
    writeFile(slurpData, originalSlurpData)

  # Phase 12: compile-time evaluation from a cold nimcache. Its program links
  # against `std/writenif`, which once was no node of the program's graph and
  # had to be brought up to date beside it: one left behind by an older
  # stdlib failed every evaluation ("cannot evaluate expression at compile
  # time") until the nimcache was wiped. The program now imports it, so it is
  # rebuilt when stale like every other module; a second evaluation with an
  # edited bound must not be answered from the first one's memo, nor an
  # evaluation whose routine's body was edited from the old program's build.
  let evalSrc = "tests/incremental/evaldep.nim"
  let evalCache = "nimcache" / "incremental-eval"
  if fileExists(evalSrc):
    inc phases
    let originalEval = readFile(evalSrc)
    removeDir evalCache
    let evalCmd = nimony.quoteShell & " c -r --silentMake --nimcache:" &
                  evalCache.quoteShell & " " & evalSrc.quoteShell
    var evalOutput = ""
    proc runEval(label: string): bool =
      let (output, ec) = execCmdEx(evalCmd)
      evalOutput = output
      result = ec == 0
      if not result:
        failures.add label & ": compile failed: " & output.strip.splitLines[^1]
    block:
      if runEval("eval-cold"):
        expect evalOutput.contains("head-0123") and evalOutput.contains("width-3"),
               "eval-cold: expected 'head-0123' and 'width-3'"
        # Only the body of `width` changes, not the text of `width()`, so
        # only the program's content says it is a different program. Right
        # after the cold build: the program's own build has just written its
        # outputs, which an early index once made look newer than the edit.
        writeFile(evalSrc, originalEval.replace("width(): int = 3", "width(): int = 4"))
        if runEval("eval-body-edited"):
          expect evalOutput.contains("width-4"),
                 "eval-body-edited: kept the value of `width` before its edit"
        writeFile(evalSrc, originalEval.replace("0 ..< 4", "0 ..< 5"))
        if runEval("eval-edited"):
          expect evalOutput.contains("head-01234") and evalOutput.contains("width-3"),
                 "eval-edited: expected 'head-01234' and 'width-3'"
    writeFile(evalSrc, originalEval)

  # Phase 13: `isMainModule` is folded by sem, so a module's `.s.nif` depends
  # on whether it was the main module, and `--isMain` is no file nifmake can
  # see. Building a library as a program and then a program importing it in
  # the same nimcache ran the library's `when isMainModule` section in the
  # importer (nim-lang/nimony#2830). Each switch of role must re-sem it once.
  let mainLib = "tests/incremental/mainlib.nim"
  let mainUser = "tests/incremental/mainuser.nim"
  let mainCache = "nimcache" / "incremental-main"
  if fileExists(mainLib) and fileExists(mainUser):
    inc phases
    removeDir mainCache
    var mainOutput = ""
    proc runMain(label, file: string): seq[seq[ReportEntry]] =
      let (output, ec) = execCmdEx(nimony.quoteShell &
        " c -r --silentMake --report --nimcache:" & mainCache.quoteShell & " " &
        file.quoteShell)
      mainOutput = output
      result = @[]
      if ec != 0:
        failures.add label & ": compile failed: " & output.strip.splitLines[^1]
      else:
        result = parseNifmakeReports(output)
    block:
      discard runMain("main-lib", mainLib)
      expect mainOutput.contains("mainlib-as-main"),
             "main-lib: the library's `when isMainModule` section did not run"
      discard runMain("main-user", mainUser)
      expect mainOutput.contains("mainuser 42"), "main-user: expected 'mainuser 42'"
      expect not mainOutput.contains("mainlib-as-main"),
             "main-user: the library's `when isMainModule` section leaked into its importer"
      discard runMain("main-lib-again", mainLib)
      expect mainOutput.contains("mainlib-as-main"),
             "main-lib-again: the library was not re-semmed as the main module"
      discard runMain("main-user-again", mainUser)
      expect not mainOutput.contains("mainlib-as-main"),
             "main-user-again: the library's `when isMainModule` section leaked into its importer"
      let r = runMain("main-user-settle", mainUser)
      if r.len == 2:
        expect reportField(r[0], "total") == 0,
               "main-user-settle: frontend re-ran " & $reportField(r[0], "total") &
               " commands; a role switch must force ONE re-sem, not a loop"

  # Phase 14: a declaration reached through a re-export. `reexportuser`
  # imports only `reexportfacade`, which re-exports `reexportdep`, so the
  # user's nimsem node depends on the facade's `.s.idx.nif` alone. The
  # facade's interface therefore has to cover what it re-exports: swapping
  # two defaulted parameters of `connect` used to leave the user's call with
  # the defaults in the old order, and the C compiler rejected it. A body-only
  # edit of `connect` must still re-sem nothing but `reexportdep`.
  let reDep = "tests/incremental/reexportdep.nim"
  let reUser = "tests/incremental/reexportuser.nim"
  let reCache = "nimcache" / "incremental-reexport"
  if fileExists(reDep) and fileExists(reUser):
    inc phases
    let originalReDep = readFile(reDep)
    removeDir reCache
    var reOutput = ""
    proc runRe(label: string): seq[seq[ReportEntry]] =
      let (output, ec) = execCmdEx(nimony.quoteShell &
        " c -r --silentMake --report --nimcache:" & reCache.quoteShell & " " &
        reUser.quoteShell)
      reOutput = output
      result = @[]
      if ec != 0:
        failures.add label & ": compile failed: " & output.strip.splitLines[^1]
      else:
        result = parseNifmakeReports(output)
    block:
      discard runRe("reexport-cold")
      expect reOutput.contains("reexport 8"), "reexport-cold: expected 'reexport 8'"
      let swapped = originalReDep.replace("options = initOptions(); dl = 0",
                                          "dl = 0; options = initOptions()")
      expect swapped != originalReDep, "reexport-swap: the edit no longer applies to " & reDep
      writeFile(reDep, swapped)
      var r = runRe("reexport-swap")
      expect reOutput.contains("reexport 8"),
             "reexport-swap: expected 'reexport 8' after reordering the defaulted parameters"
      if r.len == 2:
        expect reportField(r[0], "nimsem") == 3,
               "reexport-swap: nimsem ran " & $reportField(r[0], "nimsem") &
               " times (expected the dep's, the facade's and the user's)"
      let body = swapped.replace("url.len + options.n + dl", "url.len + options.n + dl + 1")
      expect body != swapped, "reexport-body: the edit no longer applies to " & reDep
      writeFile(reDep, body)
      r = runRe("reexport-body")
      expect reOutput.contains("reexport 9"), "reexport-body: expected 'reexport 9'"
      if r.len == 2:
        expect reportField(r[0], "nimsem") == 1,
               "reexport-body: nimsem ran " & $reportField(r[0], "nimsem") &
               " times (expected 1: a body-only edit is no interface change)"
    writeFile(reDep, originalReDep)

  # Phase 14b: a declaration reached through a generic of an import.
  # `genericuser` imports only `genericmid`, whose generic `incl` calls
  # `putIt` of `genericdep`, which `genericmid` does not re-export. The
  # instances are compiled in the user, whose nimsem node depends on the
  # mid's `.s.idx.nif` alone, so the mid's interface has to cover what it
  # imports: dropping the `.requires` of `needPositive` (and with it its
  # split body ``needPositive`body``) used to leave the user's instance
  # calling the body, and `lengc` found no such symbol.
  let genDep = "tests/incremental/genericdep.nim"
  let genUser = "tests/incremental/genericuser.nim"
  let genCache = "nimcache" / "incremental-generic"
  if fileExists(genDep) and fileExists(genUser):
    inc phases
    let originalGenDep = readFile(genDep)
    removeDir genCache
    var genOutput = ""
    proc runGen(label: string): bool =
      let (output, ec) = execCmdEx(nimony.quoteShell &
        " c -r --silentMake --nimcache:" & genCache.quoteShell & " " &
        genUser.quoteShell)
      genOutput = output
      result = ec == 0
      if not result:
        failures.add label & ": compile failed: " & output.strip.splitLines[^1]
    block:
      if runGen("generic-cold"):
        expect genOutput.contains("generic true"), "generic-cold: expected 'generic true'"
        let dropped = originalGenDep.replace("{.inline, requires: x > 0.}", "{.inline.}")
        expect dropped != originalGenDep, "generic-drop: the edit no longer applies to " & genDep
        writeFile(genDep, dropped)
        if runGen("generic-drop"):
          expect genOutput.contains("generic true"),
                 "generic-drop: expected 'generic true' after dropping the `.requires`"
          writeFile(genDep, originalGenDep)
          if runGen("generic-readd"):
            expect genOutput.contains("generic true"),
                   "generic-readd: expected 'generic true' after restoring the `.requires`"
    writeFile(genDep, originalGenDep)

  # Phase 14c: a declaration a plugin reads from a module it names. The plugin
  # of `foreignuser` prints the pragmas of `foreignLog`, which are in
  # `foreigndep` and nowhere in the plugin's input. Its output is memoized on
  # that input, so `loadForeignModule` has to record the file it read.
  let forDep = "tests/incremental/foreigndep.nim"
  let forUser = "tests/incremental/foreignuser.nim"
  let forCache = "nimcache" / "incremental-foreign"
  if fileExists(forDep) and fileExists(forUser):
    inc phases
    let originalForDep = readFile(forDep)
    removeDir forCache
    proc runFor(label, expected: string) =
      let (output, ec) = execCmdEx(nimony.quoteShell &
        " c -r --silentMake --nimcache:" & forCache.quoteShell & " " &
        forUser.quoteShell)
      if ec != 0:
        failures.add label & ": compile failed: " & output.strip.splitLines[^1]
      else:
        expect output.contains(expected), label & ": expected '" & expected & "'"
    runFor("foreign-cold", "foreign tagged")
    let plain = originalForDep.replace(" {.tags: [LogEffect].}", "")
    expect plain != originalForDep, "foreign-edit: the edit no longer applies to " & forDep
    writeFile(forDep, plain)
    runFor("foreign-edit", "foreign plain")
    writeFile(forDep, originalForDep)

  # Phase 15: options of a module that the build in between did not import.
  # `optionuser` is built with a define, then `optionother`, which does not
  # import `optiondep`, without it, then `optionuser` again without it. The
  # options are recorded per module, so the third build must re-sem the two
  # modules last semmed with the define, and only those: the modules
  # `optionother` shares with it were semmed with the right options already.
  let optDep = "tests/incremental/optiondep.nim"
  let optUser = "tests/incremental/optionuser.nim"
  let optOther = "tests/incremental/optionother.nim"
  let optCache = "nimcache" / "incremental-options"
  if fileExists(optDep) and fileExists(optUser) and fileExists(optOther):
    inc phases
    removeDir optCache
    var optOutput = ""
    proc runOpt(label, opts, file: string): seq[seq[ReportEntry]] =
      let (output, ec) = execCmdEx(nimony.quoteShell & " c -r " & opts &
        " --silentMake --report --nimcache:" & optCache.quoteShell & " " &
        file.quoteShell)
      optOutput = output
      result = @[]
      if ec != 0:
        failures.add label & ": compile failed: " & output.strip.splitLines[^1]
      else:
        result = parseNifmakeReports(output)
    block:
      discard runOpt("options-with", "-d:incrementalStale", optUser)
      expect optOutput.contains("optionuser probe-on"),
             "options-with: expected 'optionuser probe-on'"
      discard runOpt("options-other", "", optOther)
      expect optOutput.contains("optionother"), "options-other: expected 'optionother'"
      var r = runOpt("options-without", "", optUser)
      expect optOutput.contains("optionuser probe-off"),
             "options-without: ran a module semmed with a define the build did not pass; " &
             "expected 'optionuser probe-off'"
      if r.len == 2:
        expect reportField(r[0], "nimsem") == 2,
               "options-without: nimsem ran " & $reportField(r[0], "nimsem") &
               " times (expected 2: optiondep's and optionuser's)"
      r = runOpt("options-without-settle", "", optUser)
      if r.len == 2:
        expect reportField(r[0], "total") == 0 and reportField(r[1], "total") == 0,
               "options-without-settle: re-ran " &
               $(reportField(r[0], "total") + reportField(r[1], "total")) & " commands"

    # Phase 16: the driver forces a re-sem without touching the outputs. It
    # runs outside the stdlib cache's lock, while other builds' nimsems write
    # and read there: a `.s.nif` it removed failed their importers with
    # "cannot open" (boot stage 1, five builds sharing one stdlib cache).
    # (a) A module recorded with other options is re-semmed through an input
    # written now, its stamp. (b) A module with a `.s.nif` and no
    # `.s.deps.nif` (a nimsem killed between the two) is re-semmed by nifmake,
    # which finds an output missing: the backend reads every module's record.
    inc phases
    var depSemmed = ""
    for f in walkFiles(optCache / "*.s.nif"):
      if readFile(f).contains("probe-off"): depSemmed = f
    expect depSemmed.len > 0, "resem: no `.s.nif` of optiondep in " & optCache
    if depSemmed.len > 0:
      var r = runOpt("resem-stamp", "-d:incrementalStale", optUser)
      expect optOutput.contains("optionuser probe-on"),
             "resem-stamp: expected 'optionuser probe-on'"
      expect fileExists(depSemmed & ".resem"),
             "resem-stamp: no re-sem stamp " & depSemmed & ".resem"
      let depRecord = depSemmed.changeFileExt("").changeFileExt(".s.deps.nif")
      expect fileExists(depRecord), "unrecorded: no " & depRecord
      if fileExists(depRecord): removeFile depRecord
      r = runOpt("unrecorded", "-d:incrementalStale", optUser)
      expect optOutput.contains("optionuser probe-on"),
             "unrecorded: expected 'optionuser probe-on'"
      expect fileExists(depRecord), "unrecorded: " & depRecord & " was not written again"
      if r.len == 2:
        expect reportField(r[0], "nimsem") == 1,
               "unrecorded: nimsem ran " & $reportField(r[0], "nimsem") & " times (expected 1)"

  # Phase 17: compile-time evaluation in two modules of one build at once.
  # Each evaluation builds a program, while the build goes on around it; both
  # programs import `evalpairdep`. In the build's own nimcache the two
  # program builds hexed it into the same `.x.nif` at the same time (on
  # Windows the second cannot replace the file the first has open), so each
  # evaluating module's programs are built in a nimcache of its own,
  # `<module>.eval`, and the build's backend directory holds no program.
  let pairSrc = "tests/incremental/evalpair.nim"
  let pairCache = "nimcache" / "incremental-evalpair"
  if fileExists(pairSrc):
    inc phases
    removeDir pairCache
    let (output, ec) = execCmdEx(nimony.quoteShell & " c -r --silentMake --nimcache:" &
      pairCache.quoteShell & " " & pairSrc.quoteShell)
    if ec != 0:
      failures.add "eval-pair: compile failed: " & output.strip.splitLines[^1]
    else:
      expect output.contains("evalpair 42 42"), "eval-pair: expected 'evalpair 42 42'"
      var evalDirs = 0
      for kind, d in walkDir(pairCache):
        if kind == pcDir and d.endsWith(".eval"):
          inc evalDirs
          expect filesBySuffix(d, ".x.nif").anyIt(readFile(it).contains("twice")),
                 "eval-pair: " & d & " has no `.x.nif` of evalpairdep"
      expect evalDirs == 2, "eval-pair: " & $evalDirs & " `.eval` nimcaches (expected 2)"
      var mainDirs: seq[string] = @[]
      for kind, d in walkDir(pairCache / "c"):
        if kind == pcDir: mainDirs.add d.lastPathPart
      expect mainDirs.len == 1,
             "eval-pair: backend directories " & $mainDirs & " (expected the main module's alone)"

  # Phase 18: builds started from different directories share a stdlib
  # cache, so nothing stored in it may depend on the directory of the build
  # that wrote it. `--stdcache` gives each step a stdlib cache root of its
  # own; an option set's cache is `<root>/<toolchain>/<bin dir>/<key>` (`keyDirs`).
  # * A rebuilt nimsem reruns the stdlib's sem nodes but not its parse nodes,
  #   so the second build sems `system.nim` from the `.p.nif` the first one
  #   wrote: a path in it relative to the first build's directory sent
  #   `include "system/basic_types"` to a file that does not exist. Making the
  #   sem outputs older than everything else is what a rebuilt nimsem does
  #   to them.
  # * The C file of a stdlib `.compile` (mimalloc's, with `-d:useMimalloc`) is
  #   compiled by a build that did not sem the module.
  # * A module of `src/` outside `src/lib/` (the parser `std/macros` imports)
  #   has the same name in a build started inside `src/`: under another one,
  #   `std/macros` was re-semmed to import it, and a later build from
  #   elsewhere could not compile a macro.
  # * A stdlib plugin is compiled in a nimcache of its own inside the stdlib
  #   cache, with its source as the root (`semos.buildPluginInto`), which is
  #   no stdlib module there. Its parse kept a path relative to the first
  #   build's directory: once the plugin was stale (a module it imports
  #   changed), a build from elsewhere semchecked that parse, and
  #   `std/typetraits` imported `typetraits_render` from a directory that does
  #   not exist. A parse an older parser left so is made again.
  let cwdRoot = absolutePath("nimcache" / "incremental-cwd")
  let cwdStd = cwdRoot / "stdcache"
  proc keyDirs(root: string): seq[string] =
    ## walked, not globbed: Windows globs no directory components
    result = @[root]
    for _ in 1..3:
      var next: seq[string] = @[]
      for d in result:
        for kind, sub in walkDir(d):
          if kind == pcDir: next.add sub
      result = next
  let cwdDirs = [cwdRoot / "a", cwdRoot / "b" / "sub" / "dir"]
  block:
    inc phases
    removeDir cwdRoot
    for d in cwdDirs:
      createDir d
      writeFile d / "cwdmain.nim",
        "import std/[syncio, assertions]\nassert 1 + 1 == 2\necho \"cwd ok\"\n"
    writeFile cwdRoot / "cwdmacros.nim", "import std/[syncio, macros]\necho \"cwd ok\"\n"
    proc runCwd(label, dir: string; opts = ""; suffix = "";
                main = "cwdmain.nim"): bool =
      let (output, ec) = execCmdEx(absolutePath(nimony).quoteShell & " c -r " & opts &
        " --silentMake --stdcache:" & quoteShell(cwdStd & suffix) & " --nimcache:" &
        quoteShell(cwdRoot / "cache" & suffix & "-" & dir.lastPathPart) & " " &
        main.quoteShell, workingDir = dir)
      result = ec == 0 and output.contains("cwd ok")
      if not result:
        # the first line is the tool that failed, the last one only nifmake
        failures.add label & ": " & (if ec != 0: "compile failed: " else: "expected 'cwd ok': ") &
                     output.strip.splitLines[0]
    proc semmed(suffix: string): seq[string] =
      result = @[]
      for d in keyDirs(cwdStd & suffix):
        for f in walkFiles(d / "*.s.nif"): result.add f.lastPathPart
      sort result
    if runCwd("cwd-first", cwdDirs[0]):
      let old = fromUnix(1_000_000_000)
      var n = 0
      for pattern in ["*.s.nif", "*.s.idx.nif"]:  # a sem node's outputs
        for d in keyDirs(cwdStd):
          for f in walkFiles(d / pattern):
            setLastModificationTime(f, old)
            inc n
      expect n > 0, "cwd-first: no `.s.nif` in " & cwdStd
      discard runCwd("cwd-second", cwdDirs[1])
    if runCwd("cwd-compile-sem", cwdDirs[1], "-d:useMimalloc", "-mi"):
      discard runCwd("cwd-compile-other", cwdDirs[0], "-d:useMimalloc", "-mi")
    # A `const`'s program, a macro's host and a `{.plugin.}` build their
    # stdlib under the root too, each in its options' directory (llms#92):
    # each one's build files pass nimsem a `--stdcachedir` in it.
    writeFile cwdRoot / "cwdeval.nim", "import std/[syncio, macros, typetraits]\n" &
      "proc three(): int = 1 + 2\nconst c = three()\nmacro m(a: untyped): untyped = a\n" &
      "type D = distinct int\nif m(c) == 3 and $distinctBase(D) == \"int\": echo \"cwd ok\"\n"
    if runCwd("cwd-eval", cwdDirs[0], "", "-eval", cwdRoot / "cwdeval.nim"):
      var subBuilds: seq[string] = @[]
      for rel in walkDirRec(cwdRoot, relative = true):
        let f = cwdRoot / rel
        if rel.endsWith(".build.nif") and ("-eval" in rel) and
            (".eval" in rel or ".host" in rel or "_d" in rel):
          for arg in readFile(f).split("\"--stdcachedir\\3A")[1..^1]:  # NIF escapes `:`
            let dir = arg.split('"')[0]
            expect "stdcache-eval" in dir, "cwd-eval: " & f & " has --stdcachedir:" & dir
            for kind in [".eval", ".host", "_d"]:
              if kind in rel and kind notin subBuilds: subBuilds.add kind
      expect subBuilds.len == 3, "cwd-eval: build files of " & $subBuilds &
             " only (expected the `const`'s program, the macro's host and the plugin)"
    let macrosMain = cwdRoot / "cwdmacros.nim"
    if runCwd("cwd-src-outside", cwdDirs[0], "", "-src", macrosMain):
      let before = semmed("-src")
      if runCwd("cwd-src-inside", absolutePath("src" / "nifler2"), "", "-src", macrosMain):
        let added = semmed("-src").filterIt(it notin before)
        expect added.len == 0,
               "cwd-src-inside: the stdlib's modules got other names: " & added.join(" ")
    let pluginMain = cwdRoot / "cwdplugin.nim"
    writeFile pluginMain, "import std/[syncio, typetraits]\ntype D = distinct int\n" &
      "if $distinctBase(D) == \"int\": echo \"cwd ok\"\n"
    # the plugin's executable and its sub-compile's nimcache, `<exe>_d`
    let pluginName = moduleSuffix(absolutePath("lib/std/deps/typetraits.nim"),
      [absolutePath("lib"), absolutePath("src/lib"), absolutePath("src")]).addFileExt(ExeExt)
    proc pluginExe(): string =
      ## in the stdlib cache of the build's options
      result = pluginName
      for d in keyDirs(cwdStd & "-plugin"):
        if fileExists(d / pluginName): return d / pluginName
    proc pluginCache(): string = pluginExe() & "_d"
    proc pluginParses(): seq[string] =
      result = @[]
      for f in walkFiles(pluginCache() / "*.p.nif"): result.add f
    proc parsedRoot(f: string): string =
      ## The file the root of the `.p.nif` `f` names (`(stmts@col,line,file`),
      ## its `\XX` escapes decoded.
      let text = readFile(f)
      let at = text.find("(stmts@")
      result = ""
      if at < 0: return
      var i = at + "(stmts@".len
      var commas = 0
      while i < text.len and text[i] notin {' ', '\n', '(', ')'}:
        if commas == 2:
          if text[i] == '\\' and i + 2 < text.len:
            result.add chr(parseHexInt(text[i + 1 .. i + 2]))
            i += 3
            continue
          result.add text[i]
        elif text[i] == ',':
          inc commas
        inc i
    proc expectAbsolute(label: string) =
      let parses = pluginParses()
      expect parses.len > 0, label & ": no parse of the plugin in " & pluginCache()
      for f in parses:
        let p = parsedRoot(f)
        expect isAbsolute(p), label & ": the plugin's parse names its source " & p.escape
    proc stalePlugin(label: string) =
      ## The plugin older than its sources, as after a change to a module it
      ## imports, and its sem older than its parse: every output of a sem
      ## node, as nifmake compares the freshest.
      let old = fromUnix(1_000_000_000)
      var n = 0
      for pattern in ["*.s.nif", "*.s.idx.nif", "*.s.deps.nif"]:
        for f in walkFiles(pluginCache() / pattern):
          setLastModificationTime(f, old)
          inc n
      expect n > 0, label & ": no sem of the plugin in " & pluginCache()
      if fileExists(pluginExe()): setLastModificationTime(pluginExe(), old)
    if runCwd("cwd-plugin-first", cwdDirs[0], "", "-plugin", pluginMain):
      expectAbsolute("cwd-plugin-first")
      stalePlugin("cwd-plugin-first")
      if runCwd("cwd-plugin-second", cwdDirs[1], "", "-plugin", pluginMain):
        # A parse an older parser left: relative to the first directory,
        # newer than the plugin's source, older than the parser.
        let parser = if fileExists("bin" / "nifler2".addFileExt(ExeExt)): "bin" / "nifler2".addFileExt(ExeExt)
                     else: "bin" / "nifler".addFileExt(ExeExt)
        let source = absolutePath("lib" / "std" / "deps" / "typetraits.nim")
        let sourceTime = getLastModificationTime(source)
        let parserTime = getLastModificationTime(parser)
        expect sourceTime < parserTime, "cwd-plugin-older: the parser is not newer than " & source
        let between = sourceTime + initDuration(milliseconds = (parserTime - sourceTime).inMilliseconds div 2)
        for f in pluginParses():
          let (output, ec) = execCmdEx(absolutePath(parser).quoteShell & " --portablePaths --deps parse " &
                                       source.quoteShell & " " & f.quoteShell, workingDir = cwdDirs[0])
          expect ec == 0, "cwd-plugin-older: the parser failed: " & output.strip
          for written in [f, f.changeFileExt(".deps.nif")]:
            setLastModificationTime(written, between)
        stalePlugin("cwd-plugin-older")
        if runCwd("cwd-plugin-older", cwdDirs[1], "", "-plugin", pluginMain):
          expectAbsolute("cwd-plugin-older")

  # Phase 19: builds that name a module differently do not reuse each other's
  # `.s.nif`. A module outside every search path is named by the shortest of
  # its paths from the current directory and from each search path
  # (`modnames.moduleSuffix`), so `lib/a.nim` below is `../lib/a.nim` (from
  # `bind`) for a build from the root, `long/deeply/nested/lib/a.nim` for one
  # that adds the root as a search path, and `lib/a.nim` for one started in
  # `long/deeply/nested`. `b.nim`, under `bind`, is `b.nim` in all of them,
  # one module, whose `.s.nif` refers to `a` by the name it was semchecked
  # with: reused by a build that names `a` otherwise, `R` met itself as
  # another type ("expected: R.Obj but got: R.Obj"), or the program did not
  # link. The current directory and the search paths are in the option key
  # of every module outside the stdlib cache (`deps.optionKey`).
  let namesRoot = absolutePath("nimcache" / "incremental-names")
  let nested = namesRoot / "long" / "deeply" / "nested"
  block:
    inc phases
    removeDir namesRoot
    createDir nested / "lib"
    createDir nested / "bind"
    writeFile nested / "lib" / "a.nim", "type R* = ref object\n  n*: int\nproc mk*(): R = R(n: 1)\n"
    writeFile nested / "bind" / "b.nim", "import std/syncio, ../lib/a\nproc use*(r: R): int = r.n\n" &
      "const data* = slurp(\"data.txt\")\n{.compile: \"cimpl.c\".}\n"
    writeFile nested / "bind" / "data.txt", "data"
    writeFile nested / "bind" / "cimpl.h", "#define CIMPL 1\n"
    writeFile nested / "bind" / "cimpl.c", "#include \"cimpl.h\"\nint cimpl(void) { return CIMPL; }\n"
    for main in ["namesmain", "namesother"]:
      writeFile namesRoot / main & ".nim",
        "import std/syncio\nimport long/deeply/nested/lib/a\nimport b\n" &
        "if use(mk()) == 1: echo \"names ok\"\n"
    var namesSemmed = 0
    proc runNames(label, cache, dir, main: string; opts = ""; bindPath = nested / "bind"): bool =
      let (output, ec) = execCmdEx(absolutePath(nimony).quoteShell & " c -r --silentMake --report --path:" &
        quoteShell(bindPath) & opts & " --nimcache:" & quoteShell(namesRoot / cache) & " " &
        quoteShell(namesRoot / main & ".nim"), workingDir = dir)
      namesSemmed = 0
      for r in parseNifmakeReports(output): namesSemmed += reportField(r, "nimsem")
      result = ec == 0 and output.contains("names ok")
      if not result:
        failures.add label & ": " & (if ec != 0: "compile failed: " else: "expected 'names ok': ") &
                     output.strip.splitLines[0]
    let rootPath = " --path:" & namesRoot.quoteShell
    # another search path, then another program
    if runNames("names-paths", "paths", namesRoot, "namesmain") and
        runNames("names-paths-more", "paths", namesRoot, "namesmain", rootPath):
      discard runNames("names-paths-other", "paths", namesRoot, "namesother")
    # another search path, then the same program (it did not link)
    # `cimpl.c`'s object is shared by every nimcache (`deps.sharedObjFile`)
    # and compiled again only when what it is made of changed: not for a fresh
    # nimcache, but for its header or the compiler (llms#902).
    proc cimplObjs(): seq[(string, Time)] =
      for f in walkFiles(getCacheDir("nimony") / "nimcache_static" / "cimpl_*.o"):
        result.add (f, getLastModificationTime(f))
    let objs = cimplObjs()
    if runNames("names-link", "link", namesRoot, "namesmain") and
        runNames("names-link-more", "link", namesRoot, "namesmain", rootPath):
      discard runNames("names-link-again", "link", namesRoot, "namesmain")
    let linked = cimplObjs()
    expect objs.len > 0 and linked == objs, "names-link: the shared cimpl object was compiled again"
    writeFile nested / "bind" / "cimpl.h", "#define CIMPL 2\n"
    if runNames("names-link-header", "link", namesRoot, "namesmain"):
      expect cimplObjs() != linked, "names-link-header: a changed cimpl.h did not rebuild cimpl's object"
    when defined(posix):
      let mycc = namesRoot / "mycc"
      writeFile mycc, "#!/bin/sh\nexec gcc \"$@\"\n"
      setFilePermissions(mycc, {fpUserRead, fpUserWrite, fpUserExec})
      if runNames("names-cc", "link", namesRoot, "namesmain", " --cc:" & mycc.quoteShell):
        let n = cimplObjs().len
        writeFile mycc, "#!/bin/sh\n# upgraded in place\nexec gcc \"$@\"\n"
        if runNames("names-cc-upgraded", "link", namesRoot, "namesmain", " --cc:" & mycc.quoteShell):
          expect cimplObjs().len > n, "names-cc-upgraded: the upgraded --cc did not compile cimpl again"
    # the same search path spelled otherwise semchecks nothing again (llms#542)
    if runNames("names-spelling", "spelling", namesRoot, "namesmain"):
      for p in [nested / "bind/", "long/deeply/nested/bind", "./long/deeply/nested/bind/"]:
        if runNames("names-spelling", "spelling", namesRoot, "namesmain", "", p):
          expect namesSemmed == 0, "names-spelling: --path:" & p & " ran nimsem " & $namesSemmed & " times"
    # another directory, then another program. The build from `nested`
    # semchecks `b` again, on a parse of its own: the root's names `b`
    # relative to the root, and `slurp` and `.compile` resolved against that
    # name from `nested` (`semos.parsedPath`).
    if runNames("names-dir", "dir", namesRoot, "namesmain") and
        runNames("names-dir-nested", "dir", nested, "namesmain"):
      discard runNames("names-dir-other", "dir", namesRoot, "namesother")

  # Phase 20: a rebuilt tool is an input of every node that runs it, so a
  # reused nimcache is redone with the new binary (llms#882). `touch` stands
  # in for the rebuild; shoggoth is hexer's, lengc is `.c`'s, and the plugin's
  # `nimsem plugin` build is a node of its own. The tools touched are a private
  # copy of the toolchain: other tests are running the shared `bin/`.
  block:
    inc phases
    let pluginSrc = "tests" / "nimony" / "plugins" / "tplugin1.nim"
    let toolCache = "nimcache" / "incremental-tools"
    removeDir toolCache
    let toolchain = toolCache / "toolchain"
    for d in ["lib", "src", "doc"]: copyDir(d, toolchain / d)
    createDir toolchain / "bin"
    for f in walkFiles("bin" / "*"): copyFileWithPermissions(f, toolchain / "bin" / f.extractFilename)
    let tcNimony = toolchain / "bin" / "nimony".addFileExt(ExeExt)
    let sampleCmd = baseCmd.replace(cache.quoteShell, (toolCache / "sample").quoteShell)
                           .replace(nimony.quoteShell, tcNimony.quoteShell)
    let pluginCmd = tcNimony.quoteShell & " c -r --silentMake --report --nimcache:" &
                    (toolCache / "plugin").quoteShell & " " & pluginSrc.quoteShell
    discard run("tools-cold", sampleCmd)
    discard run("tools-cold-plugin", pluginCmd)
    for (tool, cmd, node, report) in [("shoggoth", sampleCmd, "hexer", 1), ("lengc", sampleCmd, "lengc", 1),
                                      ("nimsem", pluginCmd, "pluginbuild", 0)]:
      sleep 1100
      setLastModificationTime(toolchain / "bin" / tool.addFileExt(ExeExt), getTime())
      let r = run("touch-" & tool, cmd)
      if r.len == 2:
        expect reportField(r[report], node) >= 1, "touch-" & tool & ": " & node & " did not run again"

  # Phase 21: a module without startup code has no init proc; its importers
  # call the init procs it would have called (#3540). That is in its index,
  # so a module that gains or loses startup code must reach every importer:
  # `initmain` imports `inittop`, which has none, and `inittop` imports
  # `initmid`, which is edited. A global without a value is startup code only
  # when its type has a `=wasMoved` to call (#3555): `initplain` has none,
  # `inithooked` has it for an object with RTTI that is held in an array.
  # `initmany` has two globals of one deep graph of plain types. A type that
  # is nested deeper than nimsem follows it keeps the init proc, whatever was
  # declared before it: `initdeep`.
  # The `.global` of a generic routine is startup code of the module that
  # instantiates the routine, not of `initgeneric`, which defines it.
  block:
    inc phases
    let initRoot = "nimcache" / "incremental-init"
    removeDir initRoot
    createDir initRoot
    writeFile initRoot / "initleaf.nim", "import std/syncio\necho \"leaf\"\n"
    writeFile initRoot / "inittop.nim",
      "import initmid, initmany, initdeep\n" &
      "proc initTopProc*(): int = initMidProc() + initManyProc() + initDeepProc()\n"
    copyFile "tests" / "incremental" / "deps" / "initplain.nim", initRoot / "initplain.nim"
    var shapes = "type Shape0* = object\n  value*: char\n"
    for level in 1..30:
      let fields = if level <= 8: "left*, right*" else: "left*"
      shapes.add "type Shape" & $level & "* = object\n  " & fields & ": Shape" & $(level - 1) & "\n"
    writeFile initRoot / "initshapes.nim", shapes
    writeFile initRoot / "initmany.nim",
      "import initshapes\nvar first, second: Shape20\n" &
      "proc initManyProc*(): int = sizeof(first) - sizeof(second)\n"
    writeFile initRoot / "initdeep.nim",
      "import initshapes\nvar shared: Shape8\nvar deep: Shape30\n" &
      "proc initDeepProc*(): int = sizeof(deep) - sizeof(shared)\n"
    writeFile initRoot / "inithooked.nim",
      "type\n  Shape {.inheritable.} = object\n  Holder = object\n    shape: Shape\n" &
      "var held: array[2, Holder]\n" &
      "proc initHookedProc*(): bool =\n  {.cast(assumeSync).}: result = held[1].shape of Shape\n"
    writeFile initRoot / "initgeneric.nim",
      "proc initGenericProc*(): int = 5\nproc initGenericTally*[T](x: T): int =\n" &
      "  var seen {.global.} = initGenericProc()\n" &
      "  {.cast(assumeSync).}:\n    inc seen\n    result = seen\n"
    writeFile initRoot / "initmain.nim",
      "import std/syncio\nimport inittop, initplain, inithooked, initgeneric\n" &
      "echo \"main \", initTopProc() + initPlainProc(), \" \", initHookedProc(), \" \", initGenericTally('c')\n"
    let midCode = "import initleaf\nproc initMidProc*(): int = 3\n"
    let initCmd = nimony.quoteShell & " c -r --silentMake --nimcache:" &
                  (initRoot / "cache").quoteShell & " " & (initRoot / "initmain.nim").quoteShell
    proc hexedOf(procName: string): string =
      result = ""
      for f in filesBySuffix(initRoot / "cache", ".x.nif"):
        let content = readFile(f)
        if content.contains(":" & procName & "."): return content
      failures.add "init: missing .x.nif containing " & procName
    proc runInit(label, mid, expected: string; midHasInit: bool) =
      writeFile initRoot / "initmid.nim", mid
      let (output, ec) = execCmdEx(initCmd)
      if ec != 0:
        failures.add "init-" & label & ": compile failed: " & output.strip.splitLines[^1]
        return
      expect output.strip.endsWith(expected),
             "init-" & label & ": expected '" & expected & "', got: " & output.strip
      expect not hexedOf("initTopProc").contains("iniGuard"),
             "init-" & label & ": inittop has an init proc"
      expect not hexedOf("initPlainProc").contains("iniGuard"),
             "init-" & label & ": initplain has an init proc"
      expect not hexedOf("initManyProc").contains("iniGuard"),
             "init-" & label & ": globals with shared plain types have an init proc"
      expect hexedOf("initDeepProc").contains("iniGuard"),
             "init-" & label & ": initdeep's init proc is missing"
      expect hexedOf("initHookedProc").contains("iniGuard"),
             "init-" & label & ": inithooked's init proc is missing"
      expect not hexedOf("initGenericProc").contains("iniGuard"),
             "init-" & label & ": initgeneric has an init proc"
      expect hexedOf("initMidProc").contains("iniGuard") == midHasInit,
             "init-" & label & ": initmid's init proc " &
             (if midHasInit: "is missing" else: "is there")
    runInit("cold", midCode, "leaf\nmain 3 true 6", false)
    sleep 1100
    runInit("gain", midCode & "import std/syncio\necho \"mid\"\n", "leaf\nmid\nmain 3 true 6", true)
    sleep 1100
    runInit("lose", midCode, "leaf\nmain 3 true 6", false)

  # Phase 22: a `=wasMoved` that an imported module gains or loses changes
  # which modules have startup code, without an edit of theirs (#3555).
  # `model` gets the hook for the type of a field and loses it again. The
  # field is inherited through a `ref` alias, which embeds the base object.
  # `holder` expands a template with a `.global` of that type: it has an init
  # proc only while the hook is there. `templateowner`, which only defines the
  # template, never has one.
  block:
    inc phases
    let root = absolutePath("nimcache" / "incremental-init-hook")
    removeDir root
    createDir root
    writeFile root / "templateowner.nim",
      "import model\ntemplate stored*(dest: var int) =\n" &
      "  var data {.global.}: array[2, Data]\n  dest = data[1].marker.value\n"
    writeFile root / "holder.nim",
      "import templateowner\nproc getValue*(): int =\n  {.cast(assumeSync).}: stored(result)\n"
    writeFile root / "app.nim", "import std/syncio, holder\necho getValue()\n"
    let model = """type
  Marker = object
    value*: int
  Base {.pure, inheritable.} = object
    marker*: Marker
  BaseRef = ref Base
  Data* = object of BaseRef
"""
    let hook = "proc `=wasMoved`(marker: var Marker) = marker.value = 23\n"
    let cmd = absolutePath(nimony).quoteShell & " c -r --silentMake --nimcache:cache app.nim"
    for (label, definition, value, holderInit) in [
        ("hook-cold", model, 0, InitForwards),
        ("hook-add", model & hook, 23, InitOwnProc),
        ("hook-remove", model, 0, InitForwards)]:
      if label != "hook-cold": sleep 1100
      writeFile root / "model.nim", definition
      let (output, ec) = execCmdEx(cmd, workingDir = root)
      if ec != 0:
        failures.add label & ": compile failed: " & output.strip
        break
      expect output.strip == $value, label & ": expected " & $value & ", got: " & output.strip
      for (name, expected) in [("holder", holderInit), ("templateowner", InitForwards)]:
        let index = root / "cache" / (moduleSuffix(root / (name & ".nim"), [root]) & ".s.idx.nif")
        if fileExists(index):
          let actual = readIndex(index).initInfo
          expect actual == expected, label & ": " & name & " has " & $actual & ", expected " & $expected
        else:
          failures.add label & ": missing index: " & index

  let dt = epochTime() - t0
  if failures.len > 0:
    for f in failures: stderr.writeLine "incremental: " & f
    quit "FAILURE: " & $failures.len & " incremental phase(s) failed."
  echo "incremental: ", phases, " / ", phases, " phases successful in ",
       formatFloat(dt, ffDecimal, precision=2), "s."
  echo "SUCCESS."
