#       Nimony
# (c) Copyright 2024 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

## Common command-line option parsing for nimony and nimsem.

import std / [strutils, sets, syncio, os]
import nifconfig, langmodes
import ".." / lib / argsfinder
import platform

func parseTrack(s: string; mode: TrackMode): TrackPosition =
  ## Parse file,line,col format for --usages and --def options
  var i = 0
  var line = 0'i32
  var col = 0'i32
  while i < s.len and s[i] != ',':
    inc i
  let filenameEnd = i
  if i < s.len and s[i] == ',': inc i

  while i < s.len and s[i] in {'0'..'9'}:
    line = line * 10'i32 + (ord(s[i]) - ord('0')).int32
    inc i
  if i < s.len and s[i] == ',': inc i
  while i < s.len and s[i] in {'0'..'9'}:
    col = col * 10'i32 + (ord(s[i]) - ord('0')).int32
    inc i
  # Editors use 1-based columns; NIF uses 0-based. Convert here so callers don't have to.
  if col > 0: dec col
  var filename = s.substr(0, filenameEnd-1)
  when defined(windows):
    # NIF files store paths with forward slashes (portablePaths); normalize here.
    for c in mitems(filename):
      if c == '\\': c = '/'
  result = TrackPosition(mode: mode, line: line, col: col, filename: filename)

proc parseWarningOption(config: var NifConfig; key, val: string) =
  ## `--warning[NAME]:on|off`, which `--warning:NAME:on|off` also spells, and
  ## the same for `--warningAsError`.
  let bracket = key.find('[')
  var option = normalize(key)
  var name = ""
  var value = val
  if bracket >= 0 and key.endsWith("]"):
    option = normalize(key.substr(0, bracket-1))
    name = key.substr(bracket+1, key.len-2)
  else:
    let colon = val.find({':', '='})
    name = if colon >= 0: val.substr(0, colon-1) else: val
    value = if colon >= 0: val.substr(colon+1) else: ""
  let kind = parseWarningKind(name)
  if kind == NoWarning:
    quit "unknown warning: " & name & " (supported: " & $WarnDeprecated & ")"
  var on = true
  case normalize(value)
  of "", "on": discard
  of "off": on = false
  else: quit "invalid value for --" & option & "; expected on or off"
  if option == "warning":
    if on: config.warningsOff.excl kind
    else: config.warningsOff.incl kind
  else:
    if on: config.warningsAsErrors.incl kind
    else: config.warningsAsErrors.excl kind

func isWarningOption(key: string): bool =
  let k = normalize(key)
  result = k == "warning" or k == "warningaserror" or
    k.startsWith("warning[") or k.startsWith("warningaserror[")

proc parseCommonOption*(key, val: string; config: var NifConfig;
                        moduleFlags: var set[ModuleFlag];
                        forwardArg: var bool; forwardArgLengc: var bool;
                        forwardArgHost: var bool;
                        helpMsg = ""; versionMsg = ""): bool =
  ## Parses common command-line options shared between nimony and nimsem.
  ## Returns true if the option was recognized and handled.
  ## Sets forwardArg to true if the option should be forwarded to sub-tools.
  ## Sets forwardArgLengc to true if the option should be forwarded to lengc.
  ## Sets forwardArgHost to false if the option must not reach a host
  ## compile (a macro plugin, a cross-OS constant evaluator): such a program is
  ## built for and run on the host, so the target triple (`--cpu`, `--os`,
  ## `--bits`) of the outer compile and the toolchain that builds for it
  ## (`--cc`, `--linker`) are wrong for it. Everything else that is forwarded
  ## at all is forwarded there too.
  ## Optional helpMsg and versionMsg provide custom help/version text.
  forwardArg = true
  forwardArgLengc = false
  forwardArgHost = true
  result = true

  if isWarningOption(key):
    # the driver's business alone, see `deps.reportWarnings`
    forwardArg = false
    forwardArgLengc = false
    forwardArgHost = false
    parseWarningOption config, key, val
    return

  case normalize(key)
  of "help", "h":
    quit(if helpMsg.len > 0: helpMsg else: "No help available", QuitSuccess)
  of "version", "v":
    quit(if versionMsg.len > 0: versionMsg else: "No version available", QuitSuccess)
  of "compat":
    config.compat = true
  of "mm":
    # Either a strategy that ships with the stdlib (`--mm:arc` -> the file
    # `system/arc.nim` next to `system.nim`) or the path of a runtime of your
    # own (`--mm:rt/mygc`, `--mm:$RT/gc`, `--mm:/opt/rt/gc.nim`). Whitespace is
    # the one thing a path may not contain: the option is forwarded to the
    # sub-tools through a single string that is split on spaces again.
    if val.len == 0 or val.find({' ', '\t'}) >= 0:
      quit "invalid value for --mm; expected a strategy name like atomicArc " &
           "or the path of a runtime file (without whitespace)"
    config.mm = toMM(val)
    if not isStrategyName(config.mm) and not isAbsolute(config.mm) and
       config.mm[0] != '$':
      # A relative path is read against the current directory, where the user
      # typed it -- `resolveFile` would otherwise try it against `system.nim`'s
      # directory. Made absolute right here because the option is forwarded to
      # nimsem and to the const-eval sub-compiles, which have to arrive at the
      # same file. One that is not there stays as written, so `--path` can
      # still find it, like any other `include`.
      let rt = config.mm.addFileExt(".nim")
      if fileExists(rt):
        # `absolutePath` asks the OS for the current directory and so may
        # raise; a cwd that cannot be read leaves the path as written, which
        # `resolveFile` can still work with.
        config.mm = (try: absolutePath(rt) except: rt)
  of "path", "p":
    config.paths.add val
  of "define", "d":
    config.addDefine val
  of "nosystem":
    moduleFlags.incl SkipSystem
  of "issystem":
    moduleFlags.incl IsSystem
    forwardArg = false
  of "ismain":
    moduleFlags.incl IsMain
    forwardArg = false
  of "cycles":
    # internal: the driver passes it to nimsem when the runtime says
    # `{.enableTrace.}` (see `NifConfig.cycles`), so it is not forwarded
    config.cycles = true
    forwardArg = false
  of "bits":
    forwardArgHost = false
    case val
    of "64": config.bits = 64
    of "32": config.bits = 32
    of "16": config.bits = 16
    else: quit "invalid value for --bits"
    # Pin it, so a `--cpu` on either side of this flag leaves it alone.
    config.bitsExplicit = true
  of "cpu":
    forwardArgHost = false
    if not config.setTargetCPU(val):
      if cmpIgnoreStyle(val, "x86v3") == 0:
        quit "unknown CPU: x86v3 (use --cpu:amd64 --cpuPreset:x86-64-v3)"
      quit "unknown CPU: " & val
  of "os":
    forwardArgHost = false
    # An OS name, or — like `--mm` — the path of a module of your own that
    # ports the runtime to a kernel this compiler does not know
    # (`--os:../rt/mykernel.nim`; see `NifConfig.osModule`).
    if val.find({' ', '\t'}) >= 0 or not config.setTargetOS(val):
      quit "unknown OS: " & val & " (expected an OS name or the path of an OS module)"
    if config.osModule.len > 0 and not isAbsolute(val) and val[0] != '$':
      # Made absolute here for the same reason as a `--mm` path: nimsem and
      # the sub-compiles must arrive at the same file.
      let m = val.addFileExt(".nim")
      if fileExists(m):
        config.osModule = (try: absolutePath(m) except: m)
  of "cpuextension":
    forwardArgHost = false
    # A target property, like `--cpu`: one extension per flag (or a
    # comma-separated list), validated against the target in
    # compileProgram, where the full triple is settled. Only the name
    # is checked here, so a typo fails at the flag it was typed on.
    # Named for the CPU, not `--feature`: that spelling is the
    # `.feature` pragma's, which means something else entirely.
    for name in val.split(','):
      let kind = cpuExtensionKind(normalize(name))
      if kind != ceNone:
        config.cpuExtensions.incl kind
      else:
        if cpuPresetKind(normalize(name)) != cpNone:
          quit "unknown --cpuExtension:" & name &
               " (did you mean --cpuPreset:" & name & "?)"
        quit "unknown --cpuExtension:" & name &
             " (supported: " & cpuExtensionNames() & ")"
  of "cpupreset":
    forwardArgHost = false
    # Bundles, not extensions: naming one enables its member kinds (and
    # records the preset kind so compileProgram can validate it by name
    # once the full triple is settled).
    for name in val.split(','):
      let presetKind = cpuPresetKind(normalize(name))
      if presetKind != cpNone:
        config.cpuPresets.incl presetKind
        for member in CpuPresets[presetKind]:
          config.cpuExtensions.incl member
      else: quit "unknown --cpuPreset:" & name &
                 " (supported: " & cpuPresetNames() & ")"
  of "app":
    forwardArg = true  # Must forward to nimsem for defines to work!
    forwardArgLengc = true
    # Plugin host programs are always executables; an outer `--app:lib` must
    # not turn them into libraries.
    forwardArgHost = false
    case normalize(val)
    of "console":
      config.appType = appConsole
    of "gui":
      config.appType = appGui
    of "lib":
      config.appType = appLib
    of "staticlib":
      config.appType = appStaticLib
    else:
      quit "invalid value for --app; expected console, gui, lib, or staticlib"
  of "cc":
    forwardArgHost = false
    config.cc = val
    config.ccKey = extractCCKey(val)
  of "linker":
    forwardArgHost = false
    config.linker = val
  of "layout":
    # The board description a bare-metal image is built against (see
    # nativenif's doc/layout.md). Only the native backend can use it, and
    # arkham is what reads it — this only carries the path there.
    config.layoutFile = val
    forwardArg = false
    forwardArgLengc = false
  of "base":
    config.baseDir = val
  of "depfile":
    config.depFile = val
    forwardArg = false
    forwardArgLengc = false
  of "nimcache":
    config.nifcachePath = val
    forwardArgLengc = false
  of "evaluating":
    # internal: `runEval` passes the module whose compile-time evaluation the
    # build is for, once per module waiting on it. Forwarded to nimsem and to
    # the next level's evaluations, but not to a macro plugin's host compile,
    # which evaluates for nothing outside it.
    config.evaluating.incl val
    forwardArgHost = false
  of "evaluated":
    # internal: `runEval` passes the nimcache of the build the evaluation is
    # part of, whose finished evaluations this build can take
    # (`semos.reuseEval`). Forwarded like `--evaluating`.
    config.evaluated.add val
    forwardArgHost = false
  of "stdcache":
    # the root of the stdlib caches (`deps.stdCacheDir`); empty = the default
    # one. Never forwarded: forwarded args are split at spaces, so each
    # sub-compile gets it quoted (`semos.stdcacheArg`).
    config.stdcacheRoot = if val.len > 0: (try: absolutePath(val) except: val) else: ""
    forwardArg = false
    forwardArgHost = false
  of "stdcachedir":
    # internal: deps.nim passes nimsem and shoggoth the directory of the
    # build's own options. Never forwarded: a sub-compile's options need not
    # be the outer build's.
    config.stdcachePath = val
    forwardArg = false
    forwardArgHost = false
  of "out", "o":
    # `--out:PATH` (alias `-o:PATH`) sets the executable's output path,
    # mirroring Nim. The path is split into a directory portion and
    # a filename portion; both are stored on the config and joined at
    # link time. Bare filenames (`--out:foo`) leave `outDir` as ""
    # (resolved against cwd at link time). With `--out:bin/foo` the
    # `bin` part lands in `outDir`. Note: like Nim, `--out` overrides
    # `outDir` whenever the user gives one — a later `--out:foo`
    # clears any earlier `--outdir`. Use `--outdir:` *after* `--out:`
    # if you want to layer them. The platform's exe extension is
    # appended at link time when the user didn't provide one.
    let f = val.splitFile
    config.outFile = f.name & f.ext
    config.outDir = f.dir
    forwardArg = false
    forwardArgLengc = false
  of "outdir":
    # `--outdir:DIR` — output directory, mirrors Nim. Combine with
    # `--out:NAME` (in that order) to control both name and location.
    config.outDir = val
    forwardArg = false
    forwardArgLengc = false
  of "usages":
    if config.toTrack.mode == TrackNone:
      config.toTrack = parseTrack(val, TrackUsages)
    else:
      quit "only one --usages or --def can be used"
  of "def":
    if config.toTrack.mode == TrackNone:
      config.toTrack = parseTrack(val, TrackDef)
    else:
      quit "only one --usages or --def can be used"
  of "flags":
    # Flags are forwarded but not processed here
    discard
  of "inlineframes":
    # Must reach nimsem: the marking happens during template expansion, which
    # is nimsem's job, and lengc reads the result out of the line info.
    case normalize(val)
    of "", "on": config.inlineFrames = true
    of "off": config.inlineFrames = false
    else: quit "invalid value for --inlineframes; expected on or off"
  of "parallelbuild":
    # Also forwarded: nimsem's compile-time-eval builds run a nifmake of their own.
    try:
      config.parallelBuild = parseInt(val)
    except:
      quit "invalid value for --parallelBuild; expected a number (0 = all cores)"
    if config.parallelBuild < 0:
      quit "invalid value for --parallelBuild; expected a number (0 = all cores)"
  of "warnings", "w":
    forwardArg = false
    forwardArgLengc = false
    forwardArgHost = false
    case normalize(val)
    of "on": config.warningsOff = {}
    of "off": config.warningsOff = {succ(NoWarning)..high(WarningKind)}
    else: quit "invalid value for --warnings; expected on or off"
  of "novalidate":
    config.noValidate = true
  of "verbose":
    config.verbose = true
  of "keepsemtree":
    config.keepSemTree = true
  of "opt":
    forwardArg = false
    case normalize(val)
    of "speed": config.optLevel = optSpeed
    of "size":  config.optLevel = optSize
    of "none":  config.optLevel = optNone
    else: quit "invalid value for --opt; expected speed, size, or none"
  else:
    result = false
