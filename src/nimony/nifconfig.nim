#       Nimony
# (c) Copyright 2024 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

## Read the configuration from the `.cfg.nif` file.

import std / [os, sets, strutils]
when defined(nimony):
  import std / syncio

import ".." / lib / platform

include ".." / lib / nifprelude
# only `parse` — a full import would re-export nifcore and shadow the global
# `pool` / `createTokenBuf` the shim provides.
from ".." / lib / nifcoreparse import parse

when defined(nimony):
  # `system.hostCPU`/`hostOS` are compile-time magics that Nimony doesn't
  # expose; derive the string values from `when defined(...)` branches.
  const
    hostCPU =
      when defined(amd64): "amd64"
      elif defined(i386): "i386"
      elif defined(arm64): "arm64"
      elif defined(arm): "arm"
      elif defined(riscv64): "riscv64"
      elif defined(powerpc64le): "powerpc64el"
      elif defined(powerpc64): "powerpc64"
      elif defined(powerpc): "powerpc"
      elif defined(mips64): "mips64"
      elif defined(mips): "mips"
      elif defined(sparc64): "sparc64"
      elif defined(sparc): "sparc"
      elif defined(wasm32): "wasm32"
      else: "amd64"
    hostOS =
      when defined(windows): "windows"
      elif defined(macosx): "macosx"
      elif defined(android): "android"
      elif defined(linux): "linux"
      elif defined(freebsd): "freebsd"
      elif defined(netbsd): "netbsd"
      elif defined(openbsd): "openbsd"
      elif defined(dragonfly): "dragonfly"
      elif defined(illumos): "illumos"
      elif defined(solaris): "solaris"
      elif defined(haiku): "haiku"
      elif defined(ios): "ios"
      else: "linux"

const
  HostPlatform* = "[" & hostOS & "; " & hostCPU & "]"

proc hostOSKind*(): Os = platform.nameToOS(hostOS)
  ## The OS this compiler runs on, the default target OS.

proc hostCPUKind*(): Cpu = platform.nameToCPU(hostCPU)
  ## The CPU this compiler runs on, the default target CPU.

const
  DefaultCC* = when defined(freebsd): "clang" else: "gcc"
    ## The compiler family selected when `--cc` is not given. The matching
    ## `defined()` name must be initialized with it, not left empty.
  DefaultMM* = "atomicarc"
    ## `--mm:atomicArc`: the default strategy. Reference counting with atomic
    ## increments/decrements, so a `ref` may be shared between threads.
  OsPlaceholder* = "$OS"
    ## `include "$OS"` in `system.nim`: the module `--os:PATH` named, the
    ## primitives of a kernel the compiler does not know (`osModule`).
  MmPlaceholder* = "$MM"
    ## What `system.nim` writes instead of naming a strategy: `include "$MM"`.
    ## Expanded by `expandMM` to the module `--mm` selected. A new strategy is
    ## then a new file -- under `MmDir` for the ones that ship with the stdlib,
    ## anywhere for a runtime of the user's own -- and nothing else: no `when`
    ## chain in `system.nim` that every strategy has to be added to.
  MmDir* = "system/"
    ## Where the strategy modules that ship with the stdlib live, relative to
    ## `system.nim`. A `--mm` given as a path does not go through here.

func isStrategyName*(val: string): bool =
  ## Tells the two kinds of `--mm:` value apart. A bare name (`--mm:atomicArc`)
  ## selects a strategy that ships with the stdlib, a file under `MmDir`.
  ## Anything else is the path of a runtime of the user's own (`--mm:rt/mygc`,
  ## `--mm:$RT/gc`, `--mm:/opt/rt/gc.nim`) and is used as written.
  result = val.len > 0
  for ch in val:
    if ch notin {'a'..'z', 'A'..'Z', '0'..'9', '_'}: return false

func toMM*(val: string): string =
  ## What `NifConfig.mm` stores for a `--mm:` value. A strategy name is
  ## `normalize`d, because it becomes a filename under `MmDir` and filenames
  ## stay all-lowercase while the option is spelled in camelCase
  ## (`--mm:atomicArc` -> `system/atomicarc`). A path is kept verbatim: there
  ## the spelling is the user's file's own, and on a case-sensitive filesystem
  ## it is the only one that opens.
  result = if isStrategyName(val): normalize(val) else: val

type
  TrackMode* = enum
    TrackNone, TrackUsages, TrackDef
  TrackPosition* = object
    mode*: TrackMode
    line*, col*: int32
    filename*: string

  AppType* = enum
    appConsole = "console"   # executable with console
    appGui = "gui"           # executable with GUI (no console on Windows)
    appLib = "lib"           # dynamic library (dll/so/dylib)
    appStaticLib = "staticlib" # static library (.a/.lib)

  Backend* = enum
    backendC = "c"
    backendLLVM = "llvm"
    backendNative = "native"  # C-free: Leng -> arkham -> nifasm (static, libc-free)
    backendWasm = "wasm"      # C-free: Leng -> `jorogumo w` (whole-program .wasm, no linker)
    backendJs = "js"          # C-free: Leng -> `jorogumo j` (whole-program .js, no linker)

  OptLevel* = enum
    optDebug   # default: -O1 (debug-friendly but avoids dumb codegen)
    optNone    # --opt:none: -O0
    optSize    # --opt:size: -Os
    optSpeed   # --opt:speed: -O3

  WarningKind* = enum
    NoWarning = ""
    WarnDeprecated = "Deprecated" ## use of a `.deprecated` symbol

  NifConfig* = object
    defines*: seq[string]
    warningsOff*: set[WarningKind] ## `--warning:NAME:off`, `--warnings:off`
    warningsAsErrors*: set[WarningKind] ## `--warningAsError:NAME:on`
    mm*: string  ## `--mm:NAME` or `--mm:PATH`: the memory management strategy,
                 ## as `toMM` stores it -- a `normalize`d name for one of the
                 ## strategies under `MmDir`, or the path of a runtime of the
                 ## user's own, verbatim. `expandMM` turns it into the module
                 ## `system.nim` includes.
    osModule*: string  ## `--os:PATH`: the module that ports the runtime to a
                       ## kernel of the user's own, as `--mm:PATH` names a
                       ## runtime of the user's own. Empty for a known OS. With
                       ## one, `targetOS` is `osEmbedded`: the program is
                       ## freestanding but for what this module provides.
    cycles*: bool  ## `--cycles`: the runtime collects cycles. The driver finds
                   ## `{.enableTrace.}` in it (`deps.processDep`) and passes
                   ## this on to nimsem and hexer, which then lift `=trace`.
    paths*, nimblePaths*: seq[string]
    baseDir*: string # base directory for the configuration system
    nifcachePath*: string
    stdcachePath*: string ## where the stdlib's frontend artifacts and shared
                          ## `.x.nif` live, shared by every build with the same
                          ## frontend key (`deps.stdCacheDir`); empty = in
                          ## `nifcachePath` like any other module
    stdcacheRoot*: string ## the root of the stdlib caches `--stdcache` gave
                          ## (`deps.stdCacheDir`); empty = the default one
    bits*: int
    bitsExplicit*: bool  ## `--bits:N` (or an `intbits` config row) was given, so
                         ## `--cpu` must not overwrite it. Without this the two
                         ## flags would resolve by order, and `--bits:32 --cpu:arm32`
                         ## and `--cpu:arm32 --bits:32` would not mean the same thing.
    compat*: bool
    targetCPU*: Cpu
    cpuExtensions*: set[CpuExtension] ## `--cpuExtension:NAME` (repeatable):
                                ## target CPU extensions beyond the baseline
                                ## model (`zbb`, `zfa` on RV32; the x86
                                ## primitives on amd64, preset members
                                ## included). The one place they are named:
                                ## compileProgram validates them against the
                                ## target and projects the define-carrying ones
                                ## to `-d:NAME` for the front end (deps
                                ## forwards them to arkham as
                                ## `--cpuExtension:NAME`). Empty means baseline.
    cpuPresets*: set[CpuPreset] ## preset kinds the user named via
                                    ## `--cpuPreset:` (expanded into
                                    ## `cpuExtensions` at parse); kept so
                                    ## compileProgram can refuse a preset the
                                    ## target does not define, by its own name
    targetOS*: Os
    toTrack*: TrackPosition
    cc*: string
    linker*: string
    depFile*: string ## `--depfile:FILE`: where the driver writes the source
                     ## files of the program as `(stmts (dependency …))`
    layoutFile*: string  # `--layout:FILE` — the board, for a bare-metal target:
                         # its memory regions, stack slots and heap. Forwarded to
                         # arkham verbatim; empty on a hosted target, which has an
                         # OS to ask for memory instead of a file that says what
                         # the part has.
    ccKey*: string
    appType*: AppType
    backend*: Backend
    jsBrowser*: bool  # `--browser`: the JS backend emits for a browser host
                      # (no Node `fs`/`process`; output buffers, exports on
                      # globalThis.NIF). Forwarded to jorogumo as --target:browser.
    hostImports*: bool  # `--hostImports`: wasm only. A bodyless `importc` proc
                        # becomes an `env` import under its C name instead of
                        # being refused. Forwarded to jorogumo as --host-imports.
    exportAll*: bool  # `--exportAll`: wasm only. Every function is also exported
                      # as `dbg$<name>`. Forwarded to jorogumo as --export-all.
    optLevel*: OptLevel
    noValidate*: bool # skip running the validator on plugin sources
    verbose*: bool    # --verbose: dump Final IR on contract/init failures
    keepSemTree*: bool # --keepsemtree: also write `<mod>.sem.nif`, the tree
                      # before the Final IR lowering (for the sem validator)
    outFile*: string  # filename portion set by `--out:PATH` / `-o:PATH`
                      # (empty = derive from module basename).
    outDir*: string   # directory portion set by `--out:DIR/NAME` (its
                      # dir half) and/or `--outdir:DIR`. Empty = cwd.
    optionKey*: string   # nimsem's `--optionkey:`: the digest of the options
                         # the driver builds with (`deps.optionKey`), recorded
                         # in each `.s.deps.nif` nimsem writes
    checkFlags*: string  # active check modes as a `genFlags` string (e.g. "br"),
                         # forwarded to `hexer c` so nifcgen injects only the
                         # requested runtime checks (empty = none).
    parallelBuild*: int  # --parallelBuild:N: at most N processes at once per
                         # nifmake run; 0 = one per core. Not an option of the
                         # generated files, so no part of the cache memos
                         # (`deps.addFrontendKey`).
    evaluating*: HashSet[string] # --evaluating: the modules whose compile-time
                                 # evaluation this build is for (`semos.runEval`);
                                 # what is built does not depend on it, so it is
                                 # no part of the cache memos (`deps.addFrontendKey`)
    evaluated*: seq[string] # --evaluated: the nimcaches of the builds waiting
                            # for this one, whose finished evaluations it can
                            # take (`semos.reuseEval`); like `evaluating` no
                            # part of the cache memos
    inlineFrames*: bool  # --inlineframes:on: record which template an expansion
                         # came from, so a debug backend can emit DWARF inlined
                         # frames for it (#1987). Off by default: it costs work
                         # in every template expansion and only a debug build
                         # reads it.

func parseWarningKind*(name: string): WarningKind =
  ## `NoWarning` if Nimony has no warning of that name.
  result = NoWarning
  for k in succ(NoWarning)..high(WarningKind):
    if cmpIgnoreStyle(name, $k) == 0: result = k

func executableName*(config: NifConfig; name: string; native: bool): string =
  ## The file the backend writes for an executable. nifasm's PE writer always
  ## uses `.exe` (`writeExe` calls `changeFileExt("exe")`), even when `--out`
  ## already has another extension; the other backends keep the path they are
  ## given. `native` names the backend actually used, which can differ from
  ## `config.backend` in a CTFE sub-build.
  ##
  ## Bare-metal x86-64 is a PE too — a UEFI application, the only thing x86
  ## firmware boots without a loader of our own — and nifasm names it `.efi`,
  ## which is also what the firmware's removable-media path expects
  ## (`\EFI\BOOT\BOOTX64.EFI`).
  if native and config.targetOS == osWindows:
    name.changeFileExt("exe")
  elif native and config.targetOS == osEmbedded and config.targetCPU == cpuAmd64 and
       config.osModule.len == 0:
    name.changeFileExt("efi")
  else:
    name.addFileExt(ExeExt)

func targetDriverFlags*(config: NifConfig): seq[string] =
  # The compiler and linker must agree on the target ABI, including for
  # programs built to evaluate constants during semantic checking.
  result = @[]
  if config.targetOS in {osSolaris, osIllumos} and config.targetCPU == cpuAmd64:
    # On x86 these platforms default to 32-bit output even on 64-bit systems.
    result.add "-m64"
  elif config.targetOS == osLinux and config.targetCPU == cpuI386:
    # An x86-64 host's driver produces 64-bit output unless told otherwise.
    result.add "-m32"

func defineKey*(d: string): string =
  ## The name half of a `-d:` entry: `maxMem` for both `maxMem` and `maxMem=10`.
  var i = 0
  while i < d.len and d[i] != '=': inc i
  result = d.substr(0, i-1)

func addDefine*(config: var NifConfig; symbol: string) =
  ## `-d:key` or `-d:key=value`. `--define:key:value` is accepted too: the
  ## option parser has already eaten the first `:` as the option's own
  ## separator, so what arrives here is `key:value`. A later definition of a key
  ## replaces the earlier one, as in Nim.
  var symbol = symbol
  # `contains(string, char)` is not in the Nimony stdlib, so use `find`
  if symbol.find('=') < 0:
    let colon = symbol.find(':')
    if colon >= 0: symbol[colon] = '='
  let key = defineKey(symbol)
  for i in 0 ..< config.defines.len:
    if defineKey(config.defines[i]) == key:
      config.defines[i] = symbol
      return
  config.defines.add symbol

func defineValue*(config: NifConfig; key: string; value: var string): bool =
  ## True when `-d:key` was given, with `value` set to the text after the `=`
  ## (the empty string for a bare `-d:key`). This is what `{.intdefine.}` and
  ## its siblings read.
  for d in config.defines:
    var i = 0
    while i < d.len and d[i] != '=': inc i
    if d.substr(0, i-1) == key:
      value = (if i < d.len: d.substr(i+1) else: "")
      return true
  return false

proc initNifConfig*(baseDir: sink string): NifConfig =
  result = NifConfig(
    baseDir: baseDir,
    nifcachePath: "nimcache",
    defines: @["nimony"],
    mm: DefaultMM,
    bits: sizeof(int)*8,
    targetCPU: platform.nameToCPU(hostCPU),
    targetOS: hostOSKind(),
    # FreeBSD's base system ships clang as its only C compiler; elsewhere
    # `gcc` is either GCC or (macOS) a clang alias. `ccKey` drives
    # `defined(gcc)`/`defined(clang)`, so it needs the same default.
    cc: DefaultCC,
    ccKey: DefaultCC,
    linker: "",
    appType: appConsole, # console is the default
    checkFlags: "br"     # = genFlags(DefaultSettings) (BoundCheck + RangeCheck);
                         # the normal compile path overrides from `--boundchecks` etc.
  )

func setTargetCPU*(config: var NifConfig; symbol: string): bool =
  ## The CPU also decides how wide `int` is. It is not a separate question — a
  ## target whose `int` is not its word is a target nobody asked for — so naming
  ## the CPU answers it, and `--bits` stays for the rare case of contradicting
  ## the table on purpose. Before this, `--cpu:arm32` left `bits` at the host's
  ## width: the whole 32-bit target was type-checked with a 64-bit `int`.
  result = platform.findCPU(symbol, config.targetCPU)
  if result and not config.bitsExplicit:
    config.bits = platform.CpuInfos[config.targetCPU].intSize

func isOsModulePath*(val: string): bool =
  ## Whether an `--os:` value is the path of an OS module rather than an OS
  ## name: it has a directory separator, a `.nim` extension or a `$VAR`.
  result = val.len > 0 and (val.find({'/', '\\'}) >= 0 or val.endsWith(".nim") or
                            val[0] == '$')

func setTargetOS*(config: var NifConfig; symbol: string): bool =
  # `findOS`, not `nameToOS`: the first enum value is the bare-metal target now
  # (`osEmbedded`), so a typo must still be rejected rather than quietly
  # selecting it.
  config.osModule = ""
  result = platform.findOS(symbol, config.targetOS)
  if not result and isOsModulePath(symbol):
    # A kernel of the user's own: freestanding, plus what its module provides.
    config.osModule = symbol
    config.targetOS = osEmbedded
    result = true

func osModuleName*(config: NifConfig): string =
  ## The OS module's name, the way `defined()` spells it: `--os:rt/myKernel.nim`
  ## makes `defined(myKernel)` true. Empty for a known OS.
  result = if config.osModule.len > 0: normalize(splitFile(config.osModule).name) else: ""

proc parseConfig(c: Cursor; result: var NifConfig) =
  ## Interprets the single tree at `c`; unknown tags are searched
  ## recursively for known sections.
  var c = c
  if c.isTagLit:
    case globalTags.tags[c.cursorTagId]
    of "defines":
      c.into:
        while c.hasMore:
          if c.isStringLit:
            result.addDefine pool.strings[c.strId]
          skip c
    of "paths":
      c.into:
        while c.hasMore:
          if c.isStringLit:
            result.paths.add pool.strings[c.strId]
          skip c
    of "nimblepaths":
      c.into:
        while c.hasMore:
          if c.isStringLit:
            result.nimblePaths.add pool.strings[c.strId]
          skip c
    of "intbits":
      c.into:
        if c.isIntLit:
          result.bits = int c.intVal
          result.bitsExplicit = true
        while c.hasMore: skip c
    of "compat":
      c.into:
        if c.isIntLit:
          result.compat = bool(c.intVal)
        while c.hasMore: skip c
    of "mm":
      c.into:
        if c.isStringLit:
          result.mm = toMM(pool.strings[c.strId])
        while c.hasMore: skip c
    else:
      c.into:
        while c.hasMore:
          parseConfig(c, result)
          skip c

proc findNimLibDir(c: Cursor; result: var string) =
  ## The `(dirs (lib "…"))` entry of a nifler `config` file: Nim's own stdlib.
  var c = c
  if c.isTagLit:
    let isLib = globalTags.tags[c.cursorTagId] == "lib"
    c.into:
      while c.hasMore:
        if isLib and c.isStringLit: result = pool.strings[c.strId]
        else: findNimLibDir(c, result)
        skip c

proc isUnder(path, dir: string): bool =
  var p = path
  var d = dir
  try:
    p = normalizedPath(absolutePath(path))
    d = normalizedPath(absolutePath(dir))
  except:
    discard
  result = p == d or (p.len > d.len and p.startsWith(d) and p[d.len] in {DirSep, AltSep})

proc parseNifConfig*(configFile: string; result: var NifConfig) =
  ## Nim's search paths include its own stdlib's directories. Those are
  ## dropped: nimony has a stdlib of its own, and a Nim stdlib module that
  ## shadows one of nimony's gets the same module name as it (#3530).
  var r = nifreader.open(configFile)
  var buf = createTokenBuf()
  nifcoreparse.parse(r, buf)   # reads directives + the tree into `buf`
  nifreader.close(r)
  let oldLen = result.paths.len
  var c = beginRead(buf)
  parseConfig(c, result)
  var nimLib = ""
  findNimLibDir(beginRead(buf), nimLib)
  if nimLib.len > 0:
    var kept: seq[string] = @[]
    for i in 0 ..< result.paths.len:
      if i < oldLen or not isUnder(result.paths[i], nimLib):
        kept.add result.paths[i]
    result.paths = kept

func expandMM*(config: NifConfig; path: string): string =
  ## Expands the `$MM` placeholder in an `include` path to the module implementing
  ## the selected memory management strategy: `"$MM"` -> `"system/atomicarc"` for
  ## a strategy that ships with the stdlib, and to `--mm`'s value as written when
  ## that is the path of a runtime of the user's own. What comes out is resolved
  ## like any other `include` path, so an absolute path, one found via `--path`
  ## and a `$VAR`-relative one (`resolveFile`'s environment-variable rule, which
  ## only a `--mm` path can put there) all work.
  ##
  ## `"$OS"` likewise expands to the `--os:PATH` module (`osModule`).
  result = path
  if result == OsPlaceholder and config.osModule.len > 0:
    result = config.osModule
  elif result.endsWith(MmPlaceholder):
    when defined(nimony):
      result.shrink result.len - MmPlaceholder.len
    else:
      result.setLen result.len - MmPlaceholder.len
    if isStrategyName(config.mm): result.add MmDir
    result.add config.mm

func mmName*(config: NifConfig): string =
  ## The strategy's name, the way `defined(gcName)` spells it. For a runtime
  ## given as a path that is the module's basename, so `--mm:../rt/myGc.nim`
  ## still makes `defined(gcMyGc)` true.
  result = normalize(splitFile(config.mm).name)

func isDefined*(config: NifConfig; symbol: string): bool =
  var ignored = ""
  if config.defineValue(symbol, ignored):
    # `-d:key=value` defines `key`, so compare the name half, not the whole entry
    result = true
  elif cmpIgnoreStyle(symbol, $config.targetCPU) == 0:
    result = true
  elif cmpIgnoreStyle(symbol, $config.targetOS) == 0:
    result = true
  elif cmpIgnoreStyle(symbol, config.ccKey) == 0:
    result = true
  elif config.osModule.len > 0 and (symbol.normalize == config.osModuleName or
                                    symbol.normalize == "nimosmodule"):
    # `--os:PATH`: `defined(<module name>)`, and `defined(nimOsModule)`, which
    # is what `system.nim` asks before it includes the module.
    result = true
  else:
    case symbol.normalize
    # `arm` is what code that predates the `arm32` rename says, and what code
    # shared with Nim says. The canonical name moved; the predicate did not.
    of "arm": result = config.targetCPU == cpuArm
    of "x86": result = config.targetCPU == cpuI386
    of "itanium": result = config.targetCPU == cpuIa64
    of "x8664": result = config.targetCPU == cpuAmd64
    of "posix", "unix":
      result = config.targetOS in {osLinux, osMorphos, osSkyos, osIrix, osPalmos,
                            osQnx, osAtari, osAix,
                            osHaiku, osVxWorks, osSolaris, osIllumos, osNetbsd,
                            osFreebsd, osOpenbsd, osDragonfly, osMacosx, osIos,
                            osAndroid, osNintendoSwitch, osFreeRTOS, osCrossos, osZephyr, osNuttX}
    of "linux":
      result = config.targetOS in {osLinux, osAndroid}
    of "bsd":
      result = config.targetOS in {osNetbsd, osFreebsd, osOpenbsd, osDragonfly, osCrossos}
    of "freebsd":
      result = config.targetOS in {osFreebsd, osCrossos}
    of "emulatedthreadvars":
      result = platform.OsInfos[config.targetOS].props.contains(ospLacksThreadVars)
    of "msdos": result = config.targetOS == osDos
    of "mswindows", "win32": result = config.targetOS == osWindows
    of "macintosh":
      result = config.targetOS in {osMacos, osMacosx, osIos}
    of "osx", "macosx":
      result = config.targetOS in {osMacosx, osIos}
    of "sunos": result = config.targetOS in {osSolaris, osIllumos}
    of "freertos", "lwip":
      result = config.targetOS == osFreeRTOS
    of "littleendian": result = CpuInfos[config.targetCPU].endian == littleEndian
    of "bigendian": result = CpuInfos[config.targetCPU].endian == bigEndian
    of "cpu8": result = config.bits == 8
    of "cpu16": result = config.bits == 16
    of "cpu32": result = config.bits == 32
    of "cpu64": result = config.bits == 64
    of "nimrawsetjmp":
      result = config.targetOS in {osSolaris, osNetbsd, osFreebsd, osOpenbsd,
                            osDragonfly, osMacosx, osIllumos}
    of "executable": result = config.appType in {appConsole, appGui}
    of "library": result = config.appType in {appLib, appStaticLib}
    of "dll": result = config.appType == appLib
    of "staticlib": result = config.appType == appStaticLib
    of "consoleapp": result = config.appType == appConsole
    of "guiapp": result = config.appType == appGui
    # `--mm:arc` makes `defined(gcArc)` true, `--mm:atomicArc` `defined(gcAtomicArc)`,
    # and so on for a strategy this compiler has never heard of -- including one
    # the user passed by path, which `mmName` reduces to its basename. Both that
    # and `symbol` here are normalized, so the two spellings meet.
    else: result = config.mm.len > 0 and symbol.normalize == "gc" & config.mmName

const
  PlatformAliases = ["arm", "x86", "itanium", "x8664", "posix", "unix", "bsd",
    "msdos", "mswindows", "win32", "macintosh", "osx", "sunos", "lwip"]
    ## The `defined()` names `isDefined` derives from the target OS/CPU besides
    ## the OS/CPU names themselves. Endianness and `cpuN` are not platform
    ## facts: a portable bundle has one pointer width and one byte order.

func isPlatformName*(symbol: string): bool =
  ## True for a name whose `defined()` is a fact about the target OS or CPU.
  ## Under `.feature: "totalWhens"` a `when` over such names is not resolved
  ## by sem but becomes a Leng `(defined "a" ...)`.
  let s = symbol.normalize
  if s in PlatformAliases: return true
  for os in low(Os)..high(Os):
    if s == ($os).normalize: return true
  for cpu in low(Cpu)..high(Cpu):
    if s == ($cpu).normalize: return true
  result = false

func platformFacts*(config: NifConfig): seq[string] =
  ## Every platform name `defined()` holds for on the configured target, in
  ## normalized spelling. The driver passes them to the backend as `--plat:x`
  ## so `(defined "a")` in Leng means what `defined()` means in the frontend.
  result = @[]
  var names = newSeq[string]()
  for os in low(Os)..high(Os): names.add ($os).normalize
  for cpu in low(Cpu)..high(Cpu): names.add ($cpu).normalize
  for a in PlatformAliases: names.add a
  for n in names:
    if n notin result and config.isDefined(n): result.add n

when isMainModule:
  var conf = default(NifConfig)
  parseNifConfig "src/nifler/nifler.cfg.nif", conf
  echo $conf.bits
