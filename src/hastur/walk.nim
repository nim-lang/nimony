## The recursive tree runner behind `hastur <dir>` and `hastur all`, and how
## every parallel-safe test in the tree ends up in one saturated pool.
##
## A directory describes how it is tested with two optional files:
##   setup.nim     — a custom runner program that owns the directory (and its
##                   subtree): hastur compiles+runs it, passes context on argv,
##                   and takes its exit code as the verdict. This is the escape
##                   hatch for suites that aren't "a folder of inputs" (boot,
##                   incremental, validator) or need bespoke logic (dagon,
##                   pnak). It imports `kit.nim` as the test kit.
##   setup.hastur  — lightweight prep for a directory still run by the built-in
##                   nimony runner: each line is a hastur subcommand (e.g.
##                   `build nimony`), run before the tests below it.
## Neither present → the built-in nimony runner (`runner.nim`) processes the
## directory's own `.nim` files (category from its `hastur.mode`) and recursion
## continues.

import std / [syncio, os, osproc, strutils, times, algorithm, math]
import context, counters, category, joined, parallel, runner, coverage

var walkBuiltAll = false
  ## A `setup.hastur` of this walk ran a plain `build` (= `build all`): the
  ## whole toolchain in `bin/` is current, so a nested `build nimony` has
  ## nothing left to do and a `setup.nim` suite need not build its tool either.

const CoveredByBuildAll = ["nimony", "nifler", "nifler2", "lengc",
                           "shoggoth", "niflink", "nifmake", "validator",
                           "dagon", "pnak"]
  ## `build <x>` targets that `build all` always builds (arkham and nifasm only
  ## on a 64-bit host, so they are not listed).

proc runSetupHastur*(dir: string) =
  ## Prep step for a built-in-runner directory: run each line of
  ## `<dir>/setup.hastur` as a hastur subcommand before its tests. `--debug`
  ## is forwarded so a `--debug` run also builds the toolchain unoptimized
  ## (the child hastur wouldn't otherwise inherit it); without it the child
  ## builds release, same as the parent's default.
  if skipBuild: return
  let f = dir / "setup.hastur"
  if not fileExists(f): return
  let self = getAppFilename().quoteShell
  let relFlag = if debugBuild: " --debug" else: ""
  for raw in lines(f):
    let line = raw.strip
    if line.len == 0 or line.startsWith("#"): continue
    let words = line.splitWhitespace
    if words[0] == "build":
      if words.len == 1 or words[1] == "all":
        exec self & relFlag & " " & line, showProgress = true
        walkBuiltAll = true
        continue
      if walkBuiltAll and words.len == 2 and words[1] in CoveredByBuildAll:
        # `tests/nimony/setup.hastur` is for a standalone `hastur tests/nimony`;
        # under `all` it would relink three tools `tests/setup.hastur` just built.
        continue
    exec self & relFlag & " " & line, showProgress = true

proc runSetupNimDir*(c: var TestCounters; dir, forward: string; overwrite: bool) =
  ## A `setup.nim` owns its directory. Compile and run it, passing context on
  ## argv (the test dir, toolchain dir, cache dir, overwrite, forwarded
  ## flags); its exit code is the directory's verdict. The program reports its
  ## own per-test detail, so here the whole directory counts as one result.
  inc c.total
  let setupNim = dir / "setup.nim"
  let cache = nimcacheDir / "setupnim" / dir.splitPath.tail
  # `-o:` keeps the compiled runner in the cache; without it nim drops the
  # binary next to `setup.nim` and litters the test tree.
  let outBin = cache / "setup".addFileExt(ExeExt)
  var cmd = "nim c -r --warningAsError:ProveInit:off --warningAsError:Uninit:off" &
            " --nimcache:" & cache.quoteShell & " -o:" & outBin.quoteShell & " " &
            setupNim.quoteShell & " --" &
            " --dir:" & dir & " --bindir:" & toolchainDir & " --cachedir:" & nimcacheDir
  if overwrite: cmd.add " --overwrite"
  if forward.len > 0: cmd.add " --forward:" & forward
  # The toolchain is already built (or must not be touched, for `--bindir`):
  # a runner that would build a `build all` tool again skips that. In the pool
  # this is what makes it safe at all — relinking `bin/nimony` while other
  # workers run it fails on Windows.
  if skipBuild or walkBuiltAll: cmd.add " --no-build"
  if execShellCmd(cmd) != 0:
    # The runner printed its own per-test detail; name the suite so the
    # top-level summary still points somewhere.
    noteFailure c, dir & " (setup.nim runner)"

proc setupDirCmd*(dir: string; overwrite: bool; forward: string) =
  ## `hastur test <dir>` pointed at a directory that owns a `setup.nim`: the
  ## same dispatch the walk makes, so the runner is run rather than compiled
  ## as one more Nimony test.
  var c = TestCounters(total: 0, failures: 0)
  runSetupNimDir(c, dir, forward, overwrite)
  if c.failures > 0:
    quit "FAILURE: Some tests failed."

type WalkPlan = object
  ## Accumulated during the tree walk so the run phase can drive a single
  ## saturated parallel pool instead of one pool per directory. The old
  ## walk ran each leaf directory to completion before starting the next,
  ## so every directory boundary was a hard pool barrier (N-1 cores idle on
  ## its tail test) plus a fresh shared-object prebuild. Flattening every
  ## parallel-safe file into a single queue pays the prebuild once and
  ## keeps the pool full across the whole run — the win is largest where
  ## process spawns are expensive (Windows CI).
  parItems: seq[WorkItem]            # parallel-safe units of work, flattened
  serialDirs: seq[(string, Category)] # dirs that must run serially (see below)

proc collectTests*(c: var TestCounters; plan: var WalkPlan; dir, forward: string;
                  overwrite, isRoot: bool) =
  # `--skip:` is honoured even for an explicit root: it says "not in this run",
  # so a caller that names both is asking for nothing rather than for a fight.
  if normalizeDirKey(dir) in skipDirs: return
  # `hastur.mode = skip` excludes a directory from the sweep, but only when the
  # walk *descends* into it — pointing hastur straight at it (isRoot) still
  # runs it. That's how a WIP/known-broken suite (e.g. dagon) stays out of the
  # default `all` run yet remains explicitly runnable via `hastur tests/dagon`.
  let cat = categoryOfDir(dir)
  if cat == Skip and not isRoot: return
  # Asserted here rather than in `all` so it fires for whoever is actually
  # editing the stdlib — `hastur tests/nimony/stdlib` reaches this line too —
  # and only when that directory is part of the run.
  if normalizeDirKey(dir) == normalizeDirKey(StdlibAllTest.parentDir):
    checkStdlibCoverage()
  if fileExists(dir / "setup.nim"):
    # A `setup.nim` owns its subtree: it is a self-contained runner. In a
    # parallel walk that has built the toolchain it is one more item for the
    # pool — `boot` alone is two minutes, and run here, before the pool, the
    # suites were half the wall time of `hastur all`. Otherwise (a suite named
    # directly, or a serial run) it runs right here and may build what it needs.
    if not isRoot and parallelJobs > 1 and (skipBuild or walkBuiltAll):
      plan.parItems.add WorkItem(path: dir, setup: true, weight: 1)
    else:
      runSetupNimDir(c, dir, forward, overwrite)
    return
  # `setup.hastur` prep (e.g. building the toolchain) must precede every test
  # in its subtree, so it runs during the walk, before the run phase kicks off.
  runSetupHastur(dir)
  var hasNim = false
  var subs: seq[string] = @[]
  for x in walkDir(dir):
    if x.kind == pcFile and x.path.endsWith(".nim"): hasNim = true
    elif x.kind == pcDir: subs.add x.path
  if hasNim:
    # A grouping directory has no `.nim` files of its own, so a stray one
    # dropped into `tests/` demotes the whole tree to a "leaf" and silently
    # skips every suite below it — the run still says SUCCESS, just for 7
    # tests instead of 672. Nothing distinguishes the two roles except this:
    # a real leaf's subdirectories are import fixtures (`deps/`, `imp/`, …)
    # and never carry a runner marker. If one does, the `.nim` here is the
    # mistake, so say which file and stop rather than quietly test nothing.
    for s in subs:
      if fileExists(s / "setup.nim") or fileExists(s / ModeFile):
        var strays: seq[string] = @[]
        for x in walkDir(dir):
          if x.kind == pcFile and x.path.endsWith(".nim"): strays.add x.path
        quit "FAILURE: " & dir & " groups test suites (" & s &
             " is one) but also holds test files:\n  " & strays.join("\n  ") &
             "\nMove them into a suite directory — left here they hide the whole tree."
    # Leaf test directory: gather its own `.nim` files and do not descend.
    # Nested dirs here (`deps/`, `imp/`, `system/`, …) hold import fixtures
    # pulled in by those tests, not standalone tests — the old per-category
    # runner never entered them either.
    if parallelJobs > 1 and canRunParallel(cat):
      # The directory's plain tests become a single unit (a `joined` worker compiles
      # them into a single program); whatever cannot be joined stays a unit of
      # its own. Both kinds go into the same flat queue.
      let members = joinMembers(dir, cat, overwrite)
      let joined = members.len >= MinJoinGroup
      if joined:
        plan.parItems.add WorkItem(path: dir, joined: true, weight: members.len)
      for x in walkDir(dir):
        if x.kind == pcFile and x.path.endsWith(".nim") and
           not isGeneratedTestFile(x.path) and
           not (joined and joinable(x.path, cat)):
          plan.parItems.add WorkItem(path: x.path, weight: 1)
    else:
      # A serial (`--jobs:1`) run keeps the in-process `testFile` path, where
      # `Basics`/`Compat` reset the one shared `nimcache/` around their loop.
      plan.serialDirs.add (dir, cat)
  else:
    # Pure grouping directory (e.g. `tests/`, `tests/nimony/`): recurse.
    sort subs
    for s in subs: collectTests(c, plan, s, forward, overwrite, isRoot = false)

proc shardCost(it: WorkItem): int =
  ## What an item is guessed to cost, for splitting the walk into shards. It
  ## must come from the tree alone: every shard computes the split on its own
  ## runner, and the recorded times in `nimcache_static/` differ per machine,
  ## so using them could drop an item or run it twice. A joined group costs
  ## about a second a member (tests/nimony/stdlib, 136 members: ~200s); a
  ## `setup.nim` suite is a build of its own (incremental, hastur: 40-60s).
  if it.setup: 40 else: it.weight

proc keepShard(plan: var WalkPlan) =
  ## Keep only this run's share of `plan`. Longest-processing-time-first:
  ## the items, most expensive first and tied by path, each go to the
  ## cheapest shard so far, so the long poles land on different runners.
  if shardCount <= 1: return
  var items = plan.parItems
  sort items, proc (a, b: WorkItem): int =
    result = cmp(shardCost(b), shardCost(a))
    if result == 0: result = cmp(a.path, b.path)
  var load = newSeq[int](shardCount)
  plan.parItems.setLen 0
  for it in items:
    var s = 0
    for i in 1 ..< shardCount:
      if load[i] < load[s]: s = i
    load[s] += shardCost(it)
    if s == shardIndex - 1: plan.parItems.add it
  # A `--jobs:1` run's serial directories have no cost estimate; deal them out
  # in turn.
  var serial: seq[(string, Category)] = @[]
  for i, d in plan.serialDirs:
    if i mod shardCount == shardIndex - 1: serial.add d
  plan.serialDirs = serial
  echo "[shard ", shardIndex, "/", shardCount, "] ", plan.parItems.len,
    " of ", items.len, " work items, estimated cost ", load[shardIndex - 1],
    " of ", sum(load)

proc walkRoots*(roots: openArray[string]; forward: string; overwrite: bool) =
  ## Run one or more test trees, accumulating into shared counters and
  ## reporting once. `hastur <dir>` passes a single root; `all` passes
  ## `tests/` and `examples/`.
  let t0 = epochTime()
  var c = TestCounters(total: 0, failures: 0)
  var plan = WalkPlan()
  for r in roots:
    if not dirExists(r): quit "FAILURE: not a directory: " & r
    collectTests(c, plan, r, forward, overwrite, isRoot = true)
  keepShard plan
  # Serial suites first: `Basics`/`Compat` wipe the whole `nimcache/`, which
  # would delete the pool's per-test cache dirs if it ran afterwards. They
  # finish and reset the cache, then the single flat pool populates it.
  for (d, cat) in plan.serialDirs:
    testDir(c, d, overwrite, cat, forward)
  if plan.parItems.len > 0:
    # Longest units first, by what they took last time: starting the long
    # poles early keeps the pool's tail short. Weight alone got this wrong for
    # the single tests that build plugins or macros, which ran last and took
    # the final minute of the run between them.
    scheduleLongestFirst plan.parItems
    # One saturated pool over every parallel-safe unit from every directory.
    # `parallelTestDir` ignores the `cat` argument (each worker re-derives its
    # own category from its path's directory), so a mixed-category queue is safe.
    parallelTestDir(c, plan.parItems, overwrite, Normal, forward, parallelJobs)
  reportFailures c
  echo c.total - c.failures, " / ", c.total, " tests successful in ",
    formatFloat(epochTime() - t0, ffDecimal, precision=2), "s."
  if c.failures > 0: quit "FAILURE: Some tests failed."
  else: echo "SUCCESS."

proc walkCmd*(dir, forward: string; overwrite: bool) =
  ## The general entry point: `hastur <dir>` runs the whole test tree at
  ## `<dir>`. `hastur tests/` is what `all` becomes.
  walkRoots([dir], forward, overwrite)
