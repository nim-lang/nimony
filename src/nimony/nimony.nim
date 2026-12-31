#       Nimony
# (c) Copyright 2024 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

## Nimony driver program.

when defined(windows):
  when defined(gcc):
    when defined(x86):
      {.link: "../../icons/nimony.res".}
    else:
      {.link: "../../icons/nimony_icon.o".}

when defined(nimony):
  {.feature: "lenientnils".}
  {.feature: "untyped".}
import std / [parseopt, sets, strutils, os, assertions, syncio, dirs, paths]
import ".." / lib / [tooldirs, argsfinder, nimversion]
import platform

import ".." / gear2 / modnames
import semmain, sem, nifconfig, semos, semdata, deps, langmodes, cli

include ".." / lib / compat2

template makeDir(p: string) =
  when defined(nimony):
    onRaiseQuit createDir(path(p))
  else:
    onRaiseQuit createDir(Path(p))

const
  Usage = "Nimony Compiler. Version " & Version & """

  (c) 2024-2025 Andreas Rumpf
Usage:
  nimony [options] [command]
Command:
  c project.nim               compile the full project via C backend
  l project.nim               compile the full project via LLVM backend
  n project.nim               compile the full project via the native backend
                              (arkham + nifasm; static, libc-free executable)
  w project.nim               compile the full project via the wasm backend
                              (`jorogumo w`; one whole-program .wasm, no linker)
  j project.nim               compile the full project via the JS backend
                              (`jorogumo j`; one self-contained .js, no linker)
  check project.nim           check the full project for errors; can be
                              combined with `--usages`, `--def` for
                              editor integration, or with `--fullCheck`
  m file.nim [project.nim]    compile a single Nim module to Hexer

Options:
  -d, --define:SYMBOL       define a symbol for conditional compilation
  -d:release                build in release mode (implies --opt:speed;
                            runtime checks stay on)
  -d:danger                 build in danger mode (implies --opt:speed and
                            turns every runtime check off)
  -p, --path:PATH           add PATH to the search path
  -f, --forcebuild          force a rebuild
  --ff                      force a full build
  -r, --run                 also run the compiled program
  --compat                  turn on compatibility mode
  --isSystem                passed module is a `system.nim` module
  --isMain                  passed module is the main module of a project
  --noSystem                do not auto-import `system.nim`
  --mm:STRATEGY|PATH        select the memory management strategy; a name maps
                            to `system/<strategy>.nim` in the stdlib (possible
                            values: atomicArc (default), arc, orc, yrc), a
                            path selects a runtime of your own (e.g.
                            `--mm:rt/mygc`)
  --bits:N                  `int` has N bits; possible values: 64, 32, 16
  --cpu:SYMBOL              set the target processor (cross-compilation)
  --os:SYMBOL|PATH          set the target operating system (cross-compilation);
                            a path selects a module that ports the runtime to
                            a kernel of your own (e.g. `--os:rt/mykernel.nim`)
  --cpuExtension:NAME       target CPU extension beyond the baseline model,
                            repeatable (front end sees `-d:NAME`, arkham
                            sees `--cpuExtension:NAME`)
  --cpuPreset:NAME          target CPU preset (bundle of extensions),
                            repeatable: `x86-64-v3` on `--cpu:amd64`
                            (expands to AVX2+FMA and friends; v2/v4
                            likewise)
  --browser                 JS backend: emit for a browser host (same as
                            `--target:browser`; `--target:node` is the
                            default). No Node `fs`/`process` in the preamble,
                            complete stdout/stderr lines go to
                            console.log/console.error, and the export surface
                            lands on globalThis.NIF.
  --fullCheck               check only: also run hexer over the project's
                            modules, so errors that `c` reports from hexer
                            (e.g. copying a type whose `=copy`/`=dup` is
                            `{.error.}`) show up. Slower than plain `check`
  --hostImports[:on|off]    wasm backend: a bodyless `importc` proc becomes an
                            `env` import under its C name, for the host page
                            to provide (default off: it is refused). Part of
                            the backend's cache key.
  --exportAll[:on|off]      wasm backend: also export every function as
                            `dbg$<name>` (debugging)
  --silentMake              suppresses make output
  --parallelBuild:N         run at most N build processes at once;
                            0 (the default) = one per core
  --profile                 print nifmake timing profile of executed commands
  --report                  print machine-readable per-command invocation
                            counts on stdout (one line per nifmake call)
  --stats                   after build, print total LOC and module count
                            across the dep graph
  --depfile:FILE            write the program's source files to FILE as
                            `(stmts (dependency "file"...))`
  --noLinking               build everything but the executable; for `nifexec`,
                            which links the program itself
  --layout:FILE             native backend, bare-metal targets only: the BOARD
                            description (memory regions, stack slots, heap) that
                            arkham and nifasm build the image against. See
                            nativenif's doc/layout.md
  --nimcache:PATH           set the path used for generated files
  --stdcache:DIR            put the stdlib's build artifacts, which all builds
                            with the same options share, into DIR (default:
                            under the user's cache dir, `<cache>/nimony/stdlib`)
  -o, --out:PATH            write the executable to PATH (overrides the
                            default `<nimcache>/<backend>/<modhash>/<basename>.exe`,
                            `<backend>` being the command letter).
                            Splits into directory + filename like Nim;
                            combine with --outdir if you want them set
                            independently.
  --outdir:DIR              put the executable in DIR (default = cwd).
                            Same semantics as Nim's --outdir.
  --boundchecks:on|off      turn bound checks on or off
  --usages:file,line,col    list usages of the symbol at the given position
  --def:file,line,col       list definition of the symbol at the given position
  --cc:C_COMPILER           set the C compiler; can be a path to the compiler's
                            executable or a name
  --linker:LINKER           set the linker
  --app:console|gui|lib|staticlib
                            set the application type (default: console)
  --opt:speed|size|none     C compiler optimization level
                            (default: -O1, opt:speed -> -O3, opt:size -> -Os,
                             opt:none -> -O0, and no inlining by Nimony either)
  --inlineframes:on|off     record which template an expansion came from, so a
                            debug build shows template calls as inlined frames
                            (default: off)
  --novalidate              skip running the plugin validator on plugin sources
  --verbose                 dump Final IR (and other diagnostics) on contract
                            analysis failures
  --version                 show the version
  --help                    show this help
"""

proc writeHelp() = quit(Usage, QuitSuccess)
proc writeVersion() = quit(Version & " " & HostPlatform & "\n", QuitSuccess)

proc processSingleModule(nimFile: string; config: sink NifConfig; moduleFlags: set[ModuleFlag];
                         commandLineArgs, hostCommandLineArgs: seq[string]; forceRebuild: bool) =
  if config.stdcachePath.len == 0 and config.stdcacheRoot.len > 0:
    config.stdcachePath = stdCacheDir(config, moduleFlags)
  let nifler = parserTool()
  let name = moduleSuffix(nimFile, config)
  let src = config.nifcachePath / name & ".p.nif"
  let dest = config.nifcachePath / name & ".s.nif"
  let toforceRebuild = if forceRebuild: " -f " else: ""
  exec quoteShell(nifler) & " --portablePaths p " & toforceRebuild & quoteShell(nimFile) & " " &
    quoteShell(src)
  semcheck(@[src], @[dest], ensureMove config, moduleFlags, commandLineArgs,
           hostCommandLineArgs, true)

type
  Command = enum
    None, SingleModule, FullProject, CheckProject, SemCheckNif, DocProject

proc dispatchBasicCommand(key: string; config: var NifConfig): Command =
  case key.normalize:
  of "m":
    SingleModule
  of "c":
    FullProject
  of "l":
    config.backend = backendLLVM
    FullProject
  of "n":
    # Native backend: Leng -> arkham -> nifasm, producing a static, libc-free
    # executable. arkham emits raw syscalls and nifasm writes a static image
    # with no dynamic linker, so the standard library must be compiled in its
    # native-allocator + libc-free configuration.
    config.backend = backendNative
    config.addDefine "nimNativeAlloc"
    FullProject
  of "w":
    # Wasm backend: Leng -> `jorogumo w`, producing one whole-program `.wasm`
    # module (no C compiler, no linker — the JS/wasm host resolves the fixed
    # env import set). The target is implied after CLI parsing (see the
    # backendWasm block in handleCmdLine): wasm32/standalone/32 bits.
    config.backend = backendWasm
    FullProject
  of "j":
    # JS backend: Leng -> `jorogumo j`, producing one self-contained `.js` program
    # (no C compiler, no linker, no host import object — the file runs on a
    # bare `node file.js`). The target is implied after CLI parsing, exactly
    # as for wasm: the two backends share one 32-bit freestanding model.
    config.backend = backendJs
    FullProject
  of "check":
    CheckProject
  of "s":
    SemCheckNif
  of "doc":
    DocProject
  else:
    quit "invalid command, " & key

type
  CmdOptions = object
    args: seq[string]
    cmd: Command
    fullRebuild: bool
    buildFlags: set[BuildFlag]  ## ForceRebuild, SilentMake, Profile, Report
    doRun: bool
    isChild: bool
    forwardArgsToExecutable: bool
    moduleFlags: set[ModuleFlag]
    checkModes: set[CheckMode]
    config: NifConfig
    commandLineArgs: seq[string]
      ## the forwarded options, one raw word each: `.build.nif` takes them as
      ## they are (nifmake quotes), a shell command through `semos.shellArgs`
    commandLineArgsLengc: seq[string]
    hostCommandLineArgs: seq[string]
      ## `commandLineArgs` minus the target triple: what a compile-time-eval
      ## process (a macro plugin build) is given. See `parseCommonOption`.
    passC: string
    passL: string
    executableArgs: string

proc createCmdOptions(baseDir: sink string): CmdOptions =
  CmdOptions(
    args: @[],
    cmd: Command.None,
    fullRebuild: false,
    buildFlags: {},
    doRun: false,
    moduleFlags: {},
    config: initNifConfig(baseDir),
    commandLineArgs: @[],
    commandLineArgsLengc: @[],
    hostCommandLineArgs: @[],
    isChild: false,
    passC: "",
    passL: "",
    checkModes: DefaultSettings,
    forwardArgsToExecutable: false,
    executableArgs: ""
  )

proc handleOption(c: var CmdOptions; key, val: string): bool =
  ## Returns false if there is no option `key`.
  result = true
  var forwardArg = true
  var forwardArgLengc = false
  var forwardArgHost = true
  # Handle special cases first, then try common parser
  let keyNorm = normalize(key)
  if keyNorm == "help":
    echo Usage
    quit(QuitSuccess)
  elif keyNorm == "path" or keyNorm == "p":
    c.config.paths.add val
  elif (keyNorm == "define" or keyNorm == "d") and
       (normalize(val) == "release" or normalize(val) == "danger"):
    # `-d:release` / `-d:danger`: define the symbol (so `defined(release)`
    # / `defined(danger)` work here and — via forwarding (forwardArg stays
    # true) — in nimsem and the stdlib) and apply the implied build
    # settings. Mirroring Nim, `release` only raises the optimization level
    # while keeping runtime checks; `danger` additionally turns every
    # runtime check off. Later explicit `--opt:`/`--boundchecks:` still win,
    # since options are processed left to right.
    c.config.addDefine val
    c.config.optLevel = optSpeed
    if normalize(val) == "danger":
      c.checkModes = {}
  elif parseCommonOption(key, val, c.config, c.moduleFlags, forwardArg, forwardArgLengc,
                        forwardArgHost, helpMsg = Usage, versionMsg = Version & " " & HostPlatform & "\n"):
    discard "handled by common CLI parser"
  else:
    # Handle nimony-specific options
    case keyNorm
    of "forcebuild", "f": c.buildFlags.incl ForceRebuild
    of "ff":
      c.fullRebuild = true
      c.buildFlags.incl ForceRebuild
    of "run", "r":
      c.doRun = true
      if c.cmd == FullProject and c.args.len >= 1:
        c.forwardArgsToExecutable = true
      forwardArg = false
    of "boundchecks":
      forwardArg = false
      case val
      of "on": c.checkModes.incl BoundCheck
      of "off": c.checkModes.excl BoundCheck
      else: quit "invalid value for --boundchecks"
    of "silentmake":
      c.buildFlags.incl SilentMake
      forwardArg = false
    of "profile":
      c.buildFlags.incl Profile
      forwardArg = false
    of "report":
      c.buildFlags.incl Report
      forwardArg = false
    of "stats":
      c.buildFlags.incl Stats
      forwardArg = false
    of "fullcheck":
      c.buildFlags.incl FullCheck
      forwardArg = false
    of "ischild":
      # undocumented command line option, by design
      c.isChild = true
      forwardArg = false
    of "noargsfile":
      # undocumented, by design: see `skipsArgsFile`
      forwardArg = false
    of "native":
      # Select the libc-free native backend (arkham + nifasm) for this build,
      # without using the `n` *command*. Used by macro-plugin compilation (the
      # `s` command) and native-target CTFE evaluator builds, where skipping
      # the C-compiler round-trip is the biggest compile-time win. Mirrors
      # `n`'s config in dispatchBasicCommand; the defines are forwarded to
      # nimsem by compileProgram (the backendNative branch), so this flag
      # itself need not propagate.
      c.config.backend = backendNative
      c.config.addDefine "nimNativeAlloc"
      forwardArg = false
    of "browser":
      # JS backend: emit for a browser host instead of node. Consumed here
      # and forwarded to jorogumo as --target:browser (see deps.nim).
      c.config.jsBrowser = true
      forwardArg = false
    of "hostimports", "exportall":
      var enable = false
      case normalize(val)
      of "", "on": enable = true
      of "off": enable = false
      else: quit "invalid value for --" & key & " (on|off)"
      if normalize(key) == "hostimports": c.config.hostImports = enable
      else: c.config.exportAll = enable
      forwardArg = false
    of "target":
      case normalize(val)
      of "browser": c.config.jsBrowser = true
      of "node", "": c.config.jsBrowser = false
      else: quit "invalid value for --target (browser|node)"
      forwardArg = false
    of "passc":
      if c.passC.len > 0:
        c.passC.add " "
      c.passC.add val
      forwardArg = false
    of "passl":
      if c.passL.len > 0:
        c.passL.add " "
      c.passL.add val
      forwardArg = false
    else: return false
  let opt = if val.len > 0: "--" & key & ":" & val else: "--" & key
  if forwardArg:
    c.commandLineArgs.add opt
    if forwardArgHost:
      c.hostCommandLineArgs.add opt
  if forwardArgLengc:
    c.commandLineArgsLengc.add opt

proc handleCmdLine(c: var CmdOptions; p: var OptParser) =
  for kind, key, val in getopt(p):
    case kind
    of cmdArgument:
      if c.cmd == None:
        c.cmd = dispatchBasicCommand(key, c.config)
      else:
        if c.forwardArgsToExecutable:
          c.executableArgs.add " " & quoteShell(key)
        else:
          c.args.add key
          if c.cmd == FullProject and c.doRun and c.args.len >= 1:
            c.forwardArgsToExecutable = true

    of cmdLongOption, cmdShortOption:
      if c.forwardArgsToExecutable:
        c.executableArgs.add " --" & key
        if val.len > 0:
          c.executableArgs.add ":" & quoteShell(val)
      else:
        if not handleOption(c, key, val): writeHelp()

    of cmdEnd: assert false, "cannot happen"

proc defineFromRow(argsFile: string; row: ArgsRow): string =
  ## `(define key value?)` as the `key` or `key=value` that `-d:` takes.
  if row.values.len notin 1..2 or row.values[0].len == 0:
    quit argsError(argsFile, row.line, "expected `" & row.tag & " key` or `" & row.tag &
      " key value`; put the value in double quotes if it contains spaces")
  result = row.values[0]
  if result.find({'=', ':'}) >= 0:
    quit argsError(argsFile, row.line, "invalid key: " & result &
      "; write `" & row.tag & " key value` to give a define a value")
  if row.values.len == 2:
    result.add '='
    result.add row.values[1]

proc handleArgsFile(c: var CmdOptions; argsFile: string) =
  ## `nimony.args`: a tag is the name of an option, `define foo` or `compat`.
  for row in readArgsFile(argsFile):
    let isDefine = normalize(row.tag) in ["define", "d"]
    let val = if isDefine: defineFromRow(argsFile, row)
              elif row.values.len > 0: row.values[0]
              else: ""
    if row.values.len > 1 and not isDefine:
      quit argsError(argsFile, row.line, "`" & row.tag &
        "` takes a single value; put it in double quotes if it contains spaces")
    elif normalize(row.tag) in ["path", "p"]:
      quit argsError(argsFile, row.line, "`path` is not supported here; use a `nimony.paths` file instead")
    elif not handleOption(c, row.tag, val):
      quit argsError(argsFile, row.line, "unknown option: " & row.tag)

proc compileProgram(c: var CmdOptions) =
  if c.config.backend == backendNative and c.config.appType notin {appConsole, appGui}:
    quit "the native backend supports executables only (no --app:lib/staticlib)"
  if c.config.noLinking and c.doRun:
    quit "--noLinking makes no executable that --run could start"
  if c.config.backend == backendLLVM:
    if c.config.linker.len == 0:
      c.config.linker = "clang"
  elif c.config.linker.len == 0 and c.config.cc.len > 0:
    c.config.linker = c.config.cc
  if FullCheck in c.buildFlags:
    if c.cmd != CheckProject:
      quit "`--fullCheck` applies to the `check` command only"
    if c.config.toTrack.mode != TrackNone:
      quit "`--fullCheck` cannot be combined with `--usages`/`--def`"
  if c.args.len == 0:
    quit "too few command line arguments, try --help"
  elif c.args.len > 2 - int(c.cmd in {FullProject, CheckProject, DocProject}):
    quit "too many command line arguments"

  if c.checkModes != DefaultSettings:
    let flags = genFlags(c.checkModes)
    # Emit a bare `--flags` when no checks are active (e.g. `-d:danger`): a
    # trailing `--flags:` would make parseopt swallow the following `m` command
    # as its value. Append `:value` only when there is one, matching how every
    # other forwarded option is built below.
    let opt = if flags.len > 0: "--flags:" & flags else: "--flags"
    c.commandLineArgs.add opt
    c.hostCommandLineArgs.add opt
  # Forward the active check modes to the hexer code generator too (nifcgen
  # injects bound/range-check calls); without this it always used DefaultSettings.
  c.config.checkFlags = genFlags(c.checkModes)

  # The libc-free stdlib is the default for every backend: the native allocator
  # (`nimNativeAlloc`, a ported region allocator over mmap) and the stdlib's own
  # IO layer over `read`/`write`/`open` (the only IO layer there is; libc stdio
  # is not supported). Opt back into mimalloc with `-d:useLibc` or
  # `-d:useMimalloc`. On illumos the native allocator is mandatory and explicit
  # `useMimalloc` is rejected.
  # The native backend links no libc at all, so it always uses the native
  # allocator regardless of those opt-outs. The `when defined(...)` gates live in nimsem,
  # which only sees defines forwarded on its command line (config.defines is the
  # cache key but not enough on its own) — so inject them the same way a user's
  # `-d:` does, and record them in config.defines so the cache key tracks them.
  if c.config.backend in {backendWasm, backendJs}:
    # The wasm and JS backends have exactly one target each, and they are the
    # same target: 32-bit, freestanding, wasm32 word size. Imply it here —
    # after CLI parsing — so `nimony w x.nim` / `nimony j x.nim` work bare.
    # Forwarded like user flags because nimsem sees only its command line
    # (appended last, so it also wins over a contradictory explicit
    # --cpu/--os).
    #
    # `--os:standalone`, not `embedded`. Both are freestanding and it is easy to
    # read them as the same target, but they pick different stdlib arms and only
    # one of them is this one's. `embedded` is bare metal: `syncio`'s arm writes
    # through ARM semihosting and `osalloc`'s takes the heap from nifasm's
    # `(heapstart)`/`(heapsize)` board-layout constants — neither exists here.
    # `standalone` falls into the raw-`write`/`read`/`open` arm instead, and
    # those are exactly the names jorogumo's wasm renderer resolves to the host's
    # import set and its JS renderer implements in the preamble (`nim_write`/`nim_exit`,
    # `memorySize`/`memoryGrow`). The `wasm32` cpu is what selects osalloc's
    # memory-growth arm; JS borrows it for the same 32-bit pointer model, it
    # does not run wasm.
    discard c.config.setTargetCPU("wasm32")
    discard c.config.setTargetOS("standalone")
    c.config.bits = 32
    c.commandLineArgs.add "--cpu:wasm32"
    c.commandLineArgs.add "--os:standalone"
    c.commandLineArgs.add "--bits:32"
  let nativeBackend = c.config.backend == backendNative
  if c.config.isDefined("illumos") and (nativeBackend or c.config.isDefined("nimNoLibc")):
    quit "illumos requires libc; use the C backend without -d:nimNoLibc"
  let nativeAllocatorRequired = nativeBackend or c.config.isDefined("illumos")
  if c.config.isDefined("illumos") and c.config.isDefined("useMimalloc"):
    quit "mimalloc is unsupported on illumos; use the native allocator (also used with -d:useLibc)"
  let optOutAll = c.config.isDefined("useLibc")
  if nativeAllocatorRequired or not (optOutAll or c.config.isDefined("useMimalloc")):
    c.config.addDefine "nimNativeAlloc"
    c.commandLineArgs.add "--define:nimNativeAlloc"
    c.hostCommandLineArgs.add "--define:nimNativeAlloc"
  # `nimNoLibc` marks the TRULY freestanding target — the native (arkham+nifasm)
  # backend, which links no libc at all. The C backend uses the libc-free
  # stdlib too, but libc is still linked, so stdlib code can fall back to a
  # libc symbol where the freestanding implementation is impossible (`futex` — no libc symbol of that name) or merely
  # approximate (`strtod`). Only the native backend sets it.
  #
  # On Linux `-d:useLibc` is the exception: libc is linked then — the system
  # linker finishes the program (see `deps.nim`, `nativeSysLink`), which is what
  # a program linking foreign objects (`.compile`/`.link`) needs. The runtime is
  # then the C backend's default one: the native allocator and IO, with libc
  # present (pthreads, so threads and libc's static TLS agree).
  # `nimNativeBackend`: the code is compiled by arkham, so `{.assembler.}`
  # procs are available. Stdlib modules use it to pick a hand-written assembler
  # path over the portable one (`std/crypto` does, for constant time).
  if nativeBackend:
    c.config.addDefine "nimNativeBackend"
    c.commandLineArgs.add "--define:nimNativeBackend"
    if c.config.noLinking:
      # `nifexec` may give the program another version, see hexer's `addNoZero`. As a
      # define it also keeps the modules of the stdlib apart from those of other builds.
      c.config.addDefine "nimReloadable"
      c.commandLineArgs.add "--define:nimReloadable"
  # `nimLlvmBackend`: there is no C compiler, so an `{.emit.}` of C is out. The C
  # compiler's own define cannot say so: `gcc` is set for this backend too.
  if c.config.backend == backendLLVM:
    c.config.addDefine "nimLlvmBackend"
    c.commandLineArgs.add "--define:nimLlvmBackend"
  # Target CPU extensions (`--cpuExtension:NAME`): validated here, where
  # the target triple is settled, against the registry in platform.nim.
  # The RISC-V ones are projected to `-d:` defines under the same names
  # so stdlib `when defined(<ext>)` gates fire (deps forwards those defines
  # to arkham as `--cpuExtension:<name>`); presets themselves define nothing.
  for presetKind in uncheckedBorrow(c.config.cpuPresets):
    if presetKind notin CpuInfos[c.config.targetCPU].presets:
      quit "nimony: --cpuPreset:" & $presetKind &
        " is not defined for target CPU " & $(c.config.targetCPU)
  for kind in uncheckedBorrow(c.config.cpuExtensions):
    if kind notin CpuInfos[c.config.targetCPU].extensions:
      quit "nimony: --cpuExtension:" & $kind &
        " is not defined for target CPU " & $(c.config.targetCPU)
    c.config.addDefine cpuExtensionDefine(kind)
    c.commandLineArgs.add "--define:" & cpuExtensionDefine(kind)
    # Host compiles (macro plugins) execute on this machine: they may see
    # the extension only when the host CPU is the one it requires, so
    # `defined(<ext>)` in compile-time code never pairs a foreign
    # extension with the host CPU. Cross compiles degrade to the
    # portable expansion in macros; templates still see the target.
    if kind in CpuInfos[hostCPUKind()].extensions:
      c.hostCommandLineArgs.add "--define:" & cpuExtensionDefine(kind)
  let nativeLinksLibc = nativeBackend and optOutAll and c.config.targetOS == osLinux
  if nativeBackend and not nativeLinksLibc:
    c.config.addDefine "nimNoLibc"
    c.commandLineArgs.add "--define:nimNoLibc"
    c.hostCommandLineArgs.add "--define:nimNoLibc"

  semos.setupPaths(c.config)

  case c.cmd
  of None:
    quit "command missing"
  of SingleModule:
    if not c.isChild:
      makeDir(c.config.nifcachePath)
    processSingleModule(c.args[0].addFileExt(".nim"), c.config, c.moduleFlags,
                        c.commandLineArgs, c.hostCommandLineArgs, ForceRebuild in c.buildFlags)
  of FullProject:
    makeDir(c.config.nifcachePath)
    # compile full project modules
    buildGraph c.config, c.args[0].addFileExt(".nim"), c.buildFlags,
      c.commandLineArgs, c.commandLineArgsLengc, c.moduleFlags, (if c.doRun: DoRun else: DoCompile),
      c.passC, c.passL, c.executableArgs
  of CheckProject:
    makeDir(c.config.nifcachePath)
    # check full project modules
    buildGraph c.config, c.args[0].addFileExt(".nim"), c.buildFlags,
      c.commandLineArgs, c.commandLineArgsLengc, c.moduleFlags, DoCheck, c.passC, c.passL, c.executableArgs
  of DocProject:
    makeDir(c.config.nifcachePath)
    # doc full project modules
    buildGraph c.config, c.args[0].addFileExt(".nim"), c.buildFlags,
      c.commandLineArgs, c.commandLineArgsLengc, c.moduleFlags, DoDoc, c.passC, c.passL, c.executableArgs
  of SemCheckNif:
    makeDir(c.config.nifcachePath)
    # compile full project modules
    buildGraph c.config, c.args[0], c.buildFlags,
      c.commandLineArgs, c.commandLineArgsLengc, c.moduleFlags, (if c.doRun: DoRun else: DoCompile),
      c.passC, c.passL, c.executableArgs

proc skipsArgsFile(): bool =
  ## `--noargsfile`: this is the build of a host program -- a compile-time
  ## evaluator, a macro plugin, a `{.plugin.}` -- started by another build.
  ## Its source lives in the project (or its nimcache), so `nimony.args` would
  ## be found again, and with it the project's target: the host program was
  ## then built for an OS the host cannot run (nim-lang/nimony#3481). The
  ## options it needs from that file are on its command line already, minus
  ## the target.
  result = false
  for i in 1..paramCount():
    if normalize(paramStr(i)) == "--noargsfile":
      result = true

when isMainModule:
  var c = createCmdOptions(determineBaseDir())

  if c.config.baseDir.len > 0 and not skipsArgsFile():
    handleArgsFile(c, findArgs(c.config.baseDir, "nimony.args"))

  var osParser = initOptParser()
  handleCmdLine(c, osParser)
  compileProgram(c)
