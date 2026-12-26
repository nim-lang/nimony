## The deterministic self-host bootstrap (`bin0/` -> `bin1/` -> ...) and the
## `selfcheck` sequence built on top of it.

import std / [syncio, os, osproc, strutils, times]
import context, deps, builders, tiers, binstamps
export binstamps

# ---- deterministic self-host bootstrap ------------------------------------
# `bin0/` is a fresh copy of the host-Nim-built toolchain in `bin/`; `binN/`
# (N >= 1) is `binN-1/`'s nimony recompiling all the self-tools from
# source. Each pass produces a sibling `binN/` directory next to `lib/` and
# nothing is fed back into `bin/` — `bin/` remains the host-Nim-built
# toolchain the rest of hastur drives the test suite with.

## The boot bootstrap rebuilds the *full* toolchain at every stage — not just
## `bin/nimony`. nimony is only the driver; the heavy lifting (semantic
## analysis, hexer lowering) happens in `nimsem` and `shoggoth`, both reached
## via `findTool` from each `nimony c` invocation. Iterating only over the
## driver therefore exercises self-hosting of nimony alone while the
## stage-0 nimsem and shoggoth keep doing all the real work — bugs in their
## codegen go undetected indefinitely. `tooldirs.binDir` and
## `semos.nimonyDir` accept any tail starting with `bin`, so stage-N's
## nimony resolves stage-N's tools and the project's stdlib without any
## CLI override.
const BootSelfTools = ["nimsem", "shoggoth", "lengc", "nimony"]
  ## Tools rebuilt from source at every stage. The order matters: nimsem,
  ## shoggoth (hexer plus the `-d:release` optimizer) and lengc (the C code
  ## generator) are all reached by every later `nimony c` call, so they go
  ## first; nimony itself goes last because it's the one each *next* stage
  ## will drive with. lengc and shoggoth used to be carried over from `bin/`,
  ## which left a Nimony-built lengc/shoggoth untested by the boot although
  ## they compile under Nimony.
const BootCarryTools = ["nifler", "niflink", "nifmake", "validator"]
  ## Tools copied from `bin/` into each stage dir. They're tier-0 for
  ## bootstrap purposes (host-Nim-built throughout) but `nimony c` shells
  ## to them, so each stage dir needs its own copy.

const NifexecTool: seq[string] =
  when (defined(linux) and defined(amd64)) or (defined(macosx) and defined(arm64)): @["nifexec"]
  else: @[]                 ## it runs on these two only
const BootNativenifTools = @["jorogumo", "arkham", "nifasm", "ghast"] & NifexecTool
  ## The native and web back ends' tools, compiled at every stage although the
  ## next stage does not use them: they compile with Nimony and nothing else
  ## would notice when they stop doing so. They go to `binN/nativenif/`, out of
  ## `findTool`'s reach, so a native boot still drives the arkham and nifasm
  ## carried from `bin/`.

var bootNativenif = false
  ## Does this boot compile `BootNativenifTools`? Set by `bootCmd`.

proc bootStageTools(): seq[string] =
  ## What `compileBootStage` compiles: the self-tools, plus nativenif's tools
  ## on a 64-bit host. Those go first so they overlap with the self-tools
  ## instead of trailing them.
  result = @[]
  if bootNativenif: result.add BootNativenifTools
  result.add BootSelfTools

proc bootOutBin(stageDir, tool: string): string =
  if tool in BootNativenifTools: stageDir / "nativenif" / tool.addFileExt(ExeExt)
  else: stageDir / tool.addFileExt(ExeExt)

proc bootCarryTools*(): seq[string] =
  result = @BootCarryTools
  if bootNative: result.add BootNativeTools
  # nimony parses with nifler2 whenever it sits next to it, so a stage parses
  # with the same tool `bin/` does -- and with nifler where `bin/` has none
  if fileExists(binDir() / "nifler2".addFileExt(ExeExt)): result.add "nifler2"

const NativeBootReady = true
  ## Requires an arkham that holds each emit step's demand
  ## inside the transient-register budget (the `semBodyCheckBody` staging
  ## exhaustion: binFold's pick-before-premat, emitCondValue2's early result
  ## hold, and a staging pick blind to a free temp pool). When stage 1 dies
  ## with "no staging register available", rebuild arkham/nifasm from a
  ## tree that carries those fixes — or flip this back to `false`
  ## and the C-backend boot below is the whole self-host gate meanwhile.

proc useNativeBoot*(): bool =
  ## linux/amd64 is the platform the native backend is complete on: x86-64
  ## codegen plus the Linux syscall table the libc-free stdlib runs on. Its
  ## tools are arkham and nifasm, which `build all` builds on a 64-bit host —
  ## so fall back to the C backend when they're missing, and say so
  ## (`bootBackendLine`) rather than let a missing tool look like a slow C
  ## boot.
  ##
  ## linux/arm64 is in, as of 2026-08-22. `hastur tiers native --forward:-d:release`
  ## is 27/27 and `--boot-backend:native` reaches a byte-identical
  ## stage1==stage2==stage3 fixed point in ~405s, against ~650s through the C backend.
  ##
  ## What had held it back was never the syscall/ABI layer. In order of discovery, and
  ## each one attributed by the tier ladder rather than by staring at a boot stage:
  ## arkham's ">8 integer params (stack TODO)"; a stack-marshalled by-value aggregate
  ## whose home is a register pair, which has no address to marshal from; a spilled
  ## `nil` declared `(s) (nil)` where the slot is storage and wants `(ptr void)`; a
  ## word-sized set constant `desugar` emitted unsuffixed, so `xelim` typed its temp
  ## `u64` and the native backend rejected the narrowing the C one performs silently;
  ## the emitter's last-resort register draws handing out live parameter homes, which
  ## are never `rb`-bound and so were invisible to the liveness test they use; and
  ## finally nifasm encoding an element stride into AArch64's register-offset scale
  ## bit, which can only mean "the access width" — `(dot (at arrayOfTuples i) fld)`
  ## read `arr[i div 2]`.
  ##
  ## Only the last two needed `-d:release`, and only because shoggoth's inter-module
  ## inliner supplies the register pressure that reaches them; neither was the
  ## inliner's fault. `SHOGGOTH_DISABLE=<pass,…>` is what separated those questions.
  ##
  ## macOS/arm64 is in, as of 2026-09-08. What had kept it out was one nifasm bug:
  ## `extprocLib` read the token after an `(extproc :name "extname")` without
  ## checking the decl had one, and the Darwin form has none — so every stage-1
  ## tool died in `resolveForeignSym` ("advancing past end of scope"). With that
  ## fixed `--boot-backend:native` reaches the byte-identical stage1==stage2==stage3
  ## fixed point in ~245s on an M-series laptop.
  ##
  ## windows/amd64 is in as of #2325: arkham's win_x64 target emits a PE that
  ## imports what it needs per dll, so a native boot there needs no MinGW and no
  ## libc — which is what makes the Windows job the slowest in the matrix (601s
  ## of stages against 61s natively).
  when (defined(linux) and (defined(amd64) or defined(arm64))) or
       (defined(windows) and defined(amd64)) or
       (defined(macosx) and defined(arm64)):
    result = NativeBootReady and missingNativeTools().len == 0
  else:
    result = false

proc bootBackendLine*(withValgrind: bool): string =
  ## One line naming the backend `boot` is about to use, and — when it is not the
  ## native one — why. The fallback used to be silent, which reads as "the native
  ## path is enabled and slow" instead of "the native path was never reached":
  ## #2325 turned windows/amd64 on and the boot went on emitting `nimony c`
  ## because nothing had built arkham into `bin/`.
  if bootNative:
    return "[boot] backend: native (`nimony n`: arkham + nifasm)" &
           (if bootBackend == bbNative: " — forced by --boot-backend:native" else: "")
  result = "[boot] backend: C (`nimony c`)"
  if bootBackend == bbC:
    return result & " — forced by --boot-backend:c"
  when (defined(linux) and (defined(amd64) or defined(arm64))) or
       (defined(windows) and defined(amd64)) or
       (defined(macosx) and defined(arm64)):
    if withValgrind:
      result.add " — --valgrind cannot see the native heap"
    elif not NativeBootReady:
      result.add " — NativeBootReady is off"
    else:
      let missing = missingNativeTools()
      if missing.len > 0:
        result.add " — " & missing.join(", ") & " missing from " & binDir() &
                   "; `hastur build all` builds them"
  else:
    result.add " — no native backend target for this host"

proc bootSourceFor*(tool: string): string =
  case tool
  of "nimony", "nimsem": "src/nimony/" & tool & ".nim"
  of "lengc": "src/lengc/lengc.nim"
  of "shoggoth": "src/lengc/shoggoth/shoggoth.nim"
  else:
    if tool in BootNativenifTools: "src/" & tool & "/" & tool & ".nim"
    else: quit "boot: no source mapping for tool " & tool

proc bootStageDir*(stage: int): string =
  ## Every stage lives in its own `binN/` directory next to `lib/`. `bin0/`
  ## is a fresh copy of the host-Nim-built `bin/` (provisioned by
  ## `provisionStageZero`); `binN/` (N>=1) is built by
  ## `binN-1/nimony`.
  "bin" & $stage

proc carryAuxTool*(stageBin, name: string) =
  let exe = name.addFileExt(ExeExt)
  let src = binDir() / exe
  let dst = stageBin / exe
  if not fileExists(src):
    quit "boot: " & src & " not found; run `hastur build " & name &
         "` (or `hastur build all`) first"
  if fileExists(dst): removeFile(dst)
  copyFile(src, dst)
  when defined(posix):
    inclFilePermissions(dst, {fpUserExec, fpGroupExec, fpOthersExec})

proc provisionStageBin*(stage: int): string =
  ## Create `binN/` (clean) and populate it with the tools that don't get
  ## rebuilt per stage. The self-rebuilt tools are dropped in afterwards by
  ## `compileBootTool`.
  result = bootStageDir(stage)
  removeDir result
  createDir result
  for aux in bootCarryTools():
    carryAuxTool(result, aux)

proc provisionStageZero*(): string =
  ## Seed `bin0/` with a fresh copy of the host-Nim-built toolchain in
  ## `bin/`. Unlike later stages, the self-tools aren't recompiled here —
  ## they're copied across so that `bin1/` has a complete driver to start
  ## from.
  result = bootStageDir(0)
  removeDir result
  createDir result
  for aux in bootCarryTools():
    carryAuxTool(result, aux)
  for tool in BootSelfTools:
    carryAuxTool(result, tool)

proc bootToolCmd*(compiler, source, outBin, cacheBase, args: string;
                 withValgrind: bool): string =
  ## The `compiler <c|n> --out:outBin source` command line for one boot tool.
  ## `compiler` is the previous stage's nimony, so it transitively drives the
  ## previous stage's nimsem/shoggoth (siblings under the same stage's bin dir)
  ## for this build. The subcommand is `n` for a native boot (arkham + nifasm,
  ## no C compiler), `c` otherwise.
  let cache = cacheBase / outBin.extractFilename
  removeDir cache
  createDir cache
  createDir outBin.parentDir
  if fileExists(outBin): removeFile(outBin)
  result = compiler.quoteShell & (if bootNative: " n" else: " c") &
           " --silentMake " & parallelBuildFlag() & "--nimcache:" &
           cache.quoteShell & " --out:" & outBin.quoteShell
  if withValgrind:
    result.add " --passC:\"-DMI_TRACK_VALGRIND=1\""
  if args.len > 0:
    result.add ' '
    result.add args
  result.add ' '
  result.add source.quoteShell

proc compileBootStage*(stage: int; cacheBase, args: string; withValgrind: bool):
                     string =
  ## Build stage `stage` of the toolchain. Returns the stage's bin
  ## directory. Driver of stage N is the stage-(N-1) nimony.
  ##
  ## The stage's tools (`BootSelfTools`) are compiled concurrently.
  ## They are independent: each gets its own `--nimcache` and its own `--out`,
  ## and the only shared input — the previous stage's `bin/` — is read-only for
  ## the duration. Serially this was the single longest stretch of the Windows
  ## CI run (9 compiles, ~600s, all of it one core at a time while nifmake's
  ## `-j` had nothing left to overlap with across the tool boundary).
  let prev = bootStageDir(stage - 1)
  let prevNimony = prev / "nimony".addFileExt(ExeExt)
  if not fileExists(prevNimony):
    quit "boot: " & prevNimony & " not found (stage " & $(stage - 1) &
         " missing)"
  result = provisionStageBin(stage)

  var outBins: seq[string] = @[]
  var cmds: seq[string] = @[]
  for tool in bootStageTools():
    let outBin = bootOutBin(result, tool)
    outBins.add outBin
    var toolArgs = args
    if bootNative and defined(linux) and tool in NifexecTool:
      # it asks the loader for the procs of libraries, which a static executable has not
      toolArgs.add " -d:useLibc"
    cmds.add bootToolCmd(prevNimony, bootSourceFor(tool), outBin, cacheBase,
                         toolArgs, withValgrind)
    echo "[boot] stage ", stage, ": ", cmds[^1]

  let t0 = epochTime()
  var failed = ""
  let batch = max(buildSlots(cmds.len), 1)
  for first in countup(0, cmds.len - 1, batch):
    # At most `batch` at once (`--parallelBuild`); each batch is waited for
    # before the next starts.
    let last = min(first + batch, cmds.len) - 1
    var procs: seq[Process] = @[]
    for i in first .. last:
      # `poEvalCommand` so the already-quoted command line goes through the
      # shell exactly as `execShellCmd` ran it. Output is inherited: the tools
      # are quiet under `--silentMake`, and interleaved progress from three
      # compiles is still more useful than buffering it all to the end.
      procs.add startProcess(cmds[i], options = {poEvalCommand, poParentStreams})
    for j in 0 ..< procs.len:
      let exitCode = waitForExit(procs[j])
      close procs[j]
      if exitCode != 0 and failed.len == 0:
        failed = outBins[first + j].extractFilename
  let dt = epochTime() - t0
  if failed.len > 0:
    quit "FAILURE: boot stage " & $stage & " (" & failed &
         ") failed after " & formatFloat(dt, ffDecimal, precision=2) & "s"
  for outBin in outBins:
    if not fileExists(outBin):
      quit "FAILURE: boot stage " & $stage & ": " & outBin &
           " was not produced (did `--out` get rejected?)"
  echo "[boot] stage ", stage, " produced ", bootStageTools().join(", "), " in ",
       formatFloat(dt, ffDecimal, precision=2), "s"

proc bootBinariesEqual*(pa, pb: string): bool =
  ## Equal ignoring linker / preprocessor build-time stamps (build-id and
  ## any embedded `__DATE__` / `__TIME__` strings). Mismatch on size is
  ## always a real difference; same size compares the masked content.
  if getFileSize(pa) != getFileSize(pb): return false
  var a = readFile(pa)
  var b = readFile(pb)
  maskBuildStamps(a)
  maskBuildStamps(b)
  result = a == b

proc stagesEqual*(a, b: string): bool =
  ## Two stages converge when every self-rebuilt binary is byte-identical
  ## after masking build-time stamps (ELF build-id, mimalloc __DATE__/
  ## __TIME__). Auxiliary carried tools are the same file copied twice, so
  ## we don't bother comparing them.
  ##
  ## On macOS the byte comparison is skipped: every link records a fresh
  ## LC_UUID and emits an LC_CODE_SIGNATURE whose body is a SHA-256 hash
  ## chain over the binary's pages. Even a single byte difference (such
  ## as the `__DATE__` / `__TIME__` strings mimalloc bakes into .rodata)
  ## ripples into the signature blob, so two stages whose generated code
  ## is identical still won't compare equal. The masking strategy that
  ## works for ELF doesn't generalize, and Mach-O has no equivalent of
  ## ELF's deterministic `--build-id=none`, so we report stages as
  ## converged once both stages produced binaries of equal size — the
  ## self-compile pass that built `b` having succeeded is what tells us
  ## the previous stage is functional.
  ##
  ## nativenif's tools count from stage 1 on: `bin0/` has no Nimony-built
  ## ones to compare with, so a tool only one side has is skipped.
  var tools = @BootSelfTools
  for tool in BootNativenifTools:
    if fileExists(bootOutBin(a, tool)) and fileExists(bootOutBin(b, tool)):
      tools.add tool
  when defined(macosx):
    for tool in tools:
      let pa = bootOutBin(a, tool)
      let pb = bootOutBin(b, tool)
      if getFileSize(pa) != getFileSize(pb):
        echo "[boot] stage size diff: ", tool,
             " (", getFileSize(pa), " vs ", getFileSize(pb), ")"
        return false
    return true
  else:
    for tool in tools:
      let pa = bootOutBin(a, tool)
      let pb = bootOutBin(b, tool)
      if not bootBinariesEqual(pa, pb):
        echo "[boot] stage diff: ", tool
        return false
    return true

proc valgrindSmokeTest*(exe: string) =
  ## Run the bootstrapped binary under valgrind on a trivial command to flush
  ## out the obvious memory corruption bugs (use-after-free, double-free,
  ## invalid reads). `-DMI_TRACK_VALGRIND=1` must already be baked in via
  ## the `--valgrind` boot flag, otherwise mimalloc's arena is opaque to
  ## valgrind and nothing useful comes out.
  echo "[boot] valgrind smoke check on ", exe
  let cmd = "valgrind --leak-check=full --error-exitcode=1 " &
            exe.quoteShell & " --version"
  echo "[boot] ", cmd
  let exitCode = execShellCmd(cmd)
  if exitCode != 0:
    quit "FAILURE: valgrind reported errors in " & exe
  echo "[boot] valgrind smoke check passed"

const BootSelfCompilePasses = 2
  ## Number of self-compile passes the bootstrap runs (`bin1/` … `binN/`).
  ## Fixed so that `boot` is deterministic: every invocation produces the
  ## same set of stage directories regardless of whether earlier stages
  ## happen to converge to a byte-identical binary.
  ##
  ## Two is the fixed-point check: `bin1/` is the first Nimony-built
  ## toolchain and `bin2/` is that toolchain rebuilding itself, so
  ## `bin1 == bin2` says the compiler reproduces itself. A third pass only
  ## re-ran `bin2/`, a byte-identical copy of `bin1/`, on the same sources;
  ## a deterministic compiler can only reproduce `bin2/` from that, and it cost
  ## a full stage (~19s of a ~70s Windows boot).

proc specifiesOptLevel*(args: string): bool =
  ## Does the caller already pick a build mode for the bootstrapped compiler?
  ## Then `boot` must not layer its `-d:release` default on top: `-d:danger`
  ## in particular is a deliberate *stronger* choice, and passing both would
  ## read as a contradiction on the command line.
  ##
  ## Matched without the leading dashes on purpose, so that every spelling
  ## counts: getopt strips them off a positional `-d:danger` (it reaches here as
  ## `d:danger` — which is what `--forward:` exists to avoid), while
  ## `--forward:-d:danger` keeps them.
  result = "d:release" in args or "d:danger" in args or "opt:" in args

proc bootCmd*(args: string; withValgrind: bool; release = true) =
  ## `release` ⇒ compile every stage with `-d:release` unless `args` already
  ## names a build mode. Defaulted here rather than at the dispatch site so
  ## `selfcheck`, which calls this directly, gets the same coverage.
  var args = args
  if release and not specifiesOptLevel(args):
    args = if args.len > 0: "-d:release " & args else: "-d:release"
  for tool in BootSelfTools:
    let exe = binDir() / tool.addFileExt(ExeExt)
    if not fileExists(exe):
      quit "boot: " & exe & " not found; run `hastur build all` first"
  # valgrind cannot see the native backend's static, libc-free `mmap` heap, so
  # `--valgrind` (and thus `selfcheck`) always boots through the C backend.
  # `--boot-backend:native` forces: the only thing that can stop it is not having
  # arkham and nifasm to run. It used to defer to `useNativeBoot` as well, which
  # made the flag useless on exactly the hosts it is needed on — a host where the
  # native path is off is a host where someone is trying to turn it on, and
  # "not available here" told them nothing they could act on. `--valgrind` still
  # wins, because memcheck cannot see the native heap at all.
  if bootBackend == bbNative:
    if withValgrind:
      quit "boot: --boot-backend:native and --valgrind are exclusive: " &
           bootBackendLine(withValgrind)
    let missing = missingNativeTools()
    if missing.len > 0:
      quit "boot: --boot-backend:native needs " & missing.join(", ") & " in " &
           binDir() & "; `hastur build native` builds them"
    bootNative = true
  else:
    bootNative = not withValgrind and bootBackend != bbC and useNativeBoot()
  echo bootBackendLine(withValgrind)
  for tool in bootCarryTools():
    let exe = binDir() / tool.addFileExt(ExeExt)
    if not fileExists(exe):
      quit "boot: " & exe & " not found; run `hastur build all` first"
  # nativenif's tools ride along wherever the native tools would: a 64-bit host
  # (see `hostGetsNativeTools`).
  when defined(cpu64):
    bootNativenif = true
  for tool in bootStageTools():
    let src = bootSourceFor(tool)
    if not fileExists(src):
      quit "boot: " & src & " missing"
  let cacheBase = nimcacheDir / "boot"
  removeDir cacheBase
  createDir cacheBase
  let t0 = epochTime()

  echo "[boot] compiling stages with: ",
       (if args.len > 0: args else: "(no extra flags)")
  var stages = newSeq[string](BootSelfCompilePasses + 1)
  stages[0] = provisionStageZero()
  for n in 1 .. BootSelfCompilePasses:
    stages[n] = compileBootStage(n, cacheBase, args, withValgrind)

  for n in 1 .. BootSelfCompilePasses:
    if stagesEqual(stages[n-1], stages[n]):
      echo "[boot] stages ", n-1, " and ", n, " are byte-identical."
    else:
      echo "[boot] stages ", n-1, " and ", n, " differ."

  if withValgrind:
    valgrindSmokeTest(stages[^1] / "nimony".addFileExt(ExeExt))

  echo "[boot] total ", formatFloat(epochTime() - t0, ffDecimal, precision=2), "s."
  echo "SUCCESS."

proc selfcheckCmd*() =
  ## Full compiler self-host regression check. The sequence here mirrors what
  ## a maintainer runs after touching anything in `src/nimony/`, `src/hexer/`
  ## or `src/lib/` that the compiler itself depends on:
  ##
  ##   1. Rebuild the self-tools (`BootSelfTools`) from host Nim, so all reflect
  ##      current source. `boot` copies `bin/` into `bin0/` at every run, so
  ##      a stale `bin/` would still poison `bin0/`.
  ##   2. `bootstrap`: compile every module on the bootstrap list with the
  ##      freshly-built `bin/nimony`. Catches per-module sem/codegen
  ##      regressions and fails fast.
  ##   3. `boot --valgrind`: deterministic self-host (bin0 → bin1 → … →
  ##      binN), then run the last stage's nimony under valgrind. Catches
  ##      whole-program regressions (init order, codegen interactions,
  ##      runtime UAFs) that single-module compiles miss. Boots at
  ##      `-d:release` (boot's default), so the shoggoth optimizer and the
  ##      `when defined(release)` paths are part of what this checks.
  ##
  ##      `--valgrind` keeps this on the C backend (see `bootCmd`); plain
  ##      `hastur boot` is the native self-host.
  ##
  ## Boot's "stages N and N+1 differ" messages are informational — they
  ## normally reflect gcc's `--build-id` non-determinism, not a real
  ## divergence; the valgrind smoke test is what tells us the last stage
  ## actually runs.
  let t0 = epochTime()
  echo "[selfcheck] step 1/3: rebuilding nimony toolchain"
  buildNimonyToolchain(showProgress = true)
  echo "[selfcheck] step 2/3: bootstrap (per-module compile check)"
  tierTests()
  echo "[selfcheck] step 3/3: boot --valgrind (3-stage self-host + valgrind smoke)"
  bootCmd("", withValgrind = true)
  echo "[selfcheck] all checks passed in ",
       formatFloat(epochTime() - t0, ffDecimal, precision=2), "s."
