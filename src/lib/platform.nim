#
#       Nif library
# (c) Copyright 2025 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

# This module contains data about the different processors
# and operating systems.
# Note: Unfortunately if an OS or CPU is listed here this does not mean that
# Nim has been tested on this platform or that the RTL has been ported.
# Feel free to test for your excentric platform!

import std / [strutils, syncio]

type
  TSystemOS* = enum # Also add OS in initialization section and alias
                    # conditionals to condsyms (end of module).
    osEmbedded, osDos, osWindows, osOs2, osLinux, osMorphos, osSkyos, osSolaris, osIllumos,
    osIrix, osNetbsd, osFreebsd, osOpenbsd, osDragonfly, osCrossos, osAix, osPalmos, osQnx,
    osAmiga, osAtari, osNetware, osMacos, osMacosx, osIos, osHaiku, osAndroid, osVxWorks
    osGenode, osJS, osNimVM, osStandalone, osNintendoSwitch, osFreeRTOS, osZephyr,
    osNuttX, osAny

type
  TInfoOSProp* = enum
    ospNeedsPIC,              # OS needs PIC for libraries
    ospCaseInsensitive,       # OS filesystem is case insensitive
    ospPosix,                 # OS is posix-like
    ospLacksThreadVars        # OS lacks proper __threadvar support
  TInfoOSProps* = set[TInfoOSProp]
  TInfoOS* = tuple[name: string, parDir: string, dllFrmt: string,
                   altDirSep: string, objExt: string, newLine: string,
                   pathSep: string, dirSep: string, scriptExt: string,
                   curDir: string, exeExt: string, extSep: string,
                   props: TInfoOSProps]

const
  OS*: array[low(TSystemOS)..high(TSystemOS), TInfoOS] = [
     (name: "embedded",
      # Bare metal: no OS to ask for anything, which is a real target and not the
      # absence of one.
      #
      # Not `standalone`: that is Nim's name for a related but different
      # arrangement (a hosted-ish freestanding build with a `panicoverride`), and
      # nothing here offers that, so it would be the wrong word. Not `none`
      # either — the name becomes a `defined()` symbol, and `defined(none)` says
      # nothing about what is being built and reads like a mistake wherever it
      # appears. `defined(embedded)` says it.
      #
      # This slot used to be `osNone`, the not-found sentinel of `nameToOS`, which
      # is why it had no entry. `findOS` carries that answer in its result now.
      parDir: "..", dllFrmt: "lib$1.so", altDirSep: "/",
      objExt: ".o", newLine: "\x0A", pathSep: ":", dirSep: "/",
      scriptExt: ".sh", curDir: ".", exeExt: "", extSep: ".",
      props: {}),
     (name: "DOS",
      parDir: "..", dllFrmt: "$1.dll", altDirSep: "/", objExt: ".obj",
      newLine: "\x0D\x0A", pathSep: ";", dirSep: "\\", scriptExt: ".bat",
      curDir: ".", exeExt: ".exe", extSep: ".", props: {ospCaseInsensitive}),
     (name: "Windows", parDir: "..", dllFrmt: "$1.dll", altDirSep: "/",
      objExt: ".obj", newLine: "\x0D\x0A", pathSep: ";", dirSep: "\\",
      scriptExt: ".bat", curDir: ".", exeExt: ".exe", extSep: ".",
      props: {ospCaseInsensitive}),
     (name: "OS2", parDir: "..",
      dllFrmt: "$1.dll", altDirSep: "/",
      objExt: ".obj", newLine: "\x0D\x0A",
      pathSep: ";", dirSep: "\\",
      scriptExt: ".bat", curDir: ".",
      exeExt: ".exe", extSep: ".",
      props: {ospCaseInsensitive}),
     (name: "Linux", parDir: "..", dllFrmt: "lib$1.so", altDirSep: "/",
      objExt: ".o", newLine: "\x0A", pathSep: ":", dirSep: "/",
      scriptExt: ".sh", curDir: ".", exeExt: "", extSep: ".",
      props: {ospNeedsPIC, ospPosix}),
     (name: "MorphOS", parDir: "..",
      dllFrmt: "lib$1.so", altDirSep: "/",
      objExt: ".o", newLine: "\x0A",
      pathSep: ":", dirSep: "/",
      scriptExt: ".sh", curDir: ".",
      exeExt: "", extSep: ".",
      props: {ospNeedsPIC, ospPosix}),
     (name: "SkyOS", parDir: "..", dllFrmt: "lib$1.so", altDirSep: "/",
      objExt: ".o", newLine: "\x0A", pathSep: ":", dirSep: "/",
      scriptExt: ".sh", curDir: ".", exeExt: "", extSep: ".",
      props: {ospNeedsPIC, ospPosix}),
     (name: "Solaris", parDir: "..",
      dllFrmt: "lib$1.so", altDirSep: "/",
      objExt: ".o", newLine: "\x0A",
      pathSep: ":", dirSep: "/",
      scriptExt: ".sh", curDir: ".",
      exeExt: "", extSep: ".",
      props: {ospNeedsPIC, ospPosix}),
     (name: "illumos", parDir: "..",
      dllFrmt: "lib$1.so", altDirSep: "/",
      objExt: ".o", newLine: "\x0A",
      pathSep: ":", dirSep: "/",
      scriptExt: ".sh", curDir: ".",
      exeExt: "", extSep: ".",
      props: {ospNeedsPIC, ospPosix}),
     (name: "Irix", parDir: "..", dllFrmt: "lib$1.so", altDirSep: "/",
      objExt: ".o", newLine: "\x0A", pathSep: ":", dirSep: "/",
      scriptExt: ".sh", curDir: ".", exeExt: "", extSep: ".",
      props: {ospNeedsPIC, ospPosix}),
     (name: "NetBSD", parDir: "..",
      dllFrmt: "lib$1.so", altDirSep: "/",
      objExt: ".o", newLine: "\x0A",
      pathSep: ":", dirSep: "/",
      scriptExt: ".sh", curDir: ".",
      exeExt: "", extSep: ".",
      props: {ospNeedsPIC, ospPosix}),
     (name: "FreeBSD", parDir: "..", dllFrmt: "lib$1.so", altDirSep: "/",
      objExt: ".o", newLine: "\x0A", pathSep: ":", dirSep: "/",
      scriptExt: ".sh", curDir: ".", exeExt: "", extSep: ".",
      props: {ospNeedsPIC, ospPosix}),
     (name: "OpenBSD", parDir: "..",
      dllFrmt: "lib$1.so", altDirSep: "/",
      objExt: ".o", newLine: "\x0A",
      pathSep: ":", dirSep: "/",
      scriptExt: ".sh", curDir: ".",
      exeExt: "", extSep: ".",
      props: {ospNeedsPIC, ospPosix}),
     (name: "DragonFly", parDir: "..",
      dllFrmt: "lib$1.so", altDirSep: "/",
      objExt: ".o", newLine: "\x0A",
      pathSep: ":", dirSep: "/",
      scriptExt: ".sh", curDir: ".",
      exeExt: "", extSep: ".",
      props: {ospNeedsPIC, ospPosix}),
     (name: "CROSSOS", parDir: "..", dllFrmt: "lib$1.so", altDirSep: "/",
      objExt: ".o", newLine: "\x0A", pathSep: ":", dirSep: "/",
      scriptExt: ".sh", curDir: ".", exeExt: "", extSep: ".",
      props: {ospNeedsPIC, ospPosix}),
     (name: "AIX", parDir: "..", dllFrmt: "lib$1.so", altDirSep: "/",
      objExt: ".o", newLine: "\x0A", pathSep: ":", dirSep: "/",
      scriptExt: ".sh", curDir: ".", exeExt: "", extSep: ".",
      props: {ospNeedsPIC, ospPosix}),
     (name: "PalmOS", parDir: "..",
      dllFrmt: "lib$1.so", altDirSep: "/",
      objExt: ".o", newLine: "\x0A",
      pathSep: ":", dirSep: "/",
      scriptExt: ".sh", curDir: ".",
      exeExt: "", extSep: ".",
      props: {ospNeedsPIC}),
     (name: "QNX",
      parDir: "..", dllFrmt: "lib$1.so", altDirSep: "/", objExt: ".o",
      newLine: "\x0A", pathSep: ":", dirSep: "/", scriptExt: ".sh", curDir: ".",
      exeExt: "", extSep: ".", props: {ospNeedsPIC, ospPosix}),
     (name: "Amiga",
      parDir: "..", dllFrmt: "$1.library", altDirSep: "/", objExt: ".o",
      newLine: "\x0A", pathSep: ":", dirSep: "/", scriptExt: ".sh", curDir: ".",
      exeExt: "", extSep: ".", props: {ospNeedsPIC}),
     (name: "Atari",
      parDir: "..", dllFrmt: "$1.dll", altDirSep: "/", objExt: ".o",
      newLine: "\x0A", pathSep: ":", dirSep: "/", scriptExt: "", curDir: ".",
      exeExt: ".tpp", extSep: ".", props: {ospNeedsPIC}),
     (name: "Netware",
      parDir: "..", dllFrmt: "$1.nlm", altDirSep: "/", objExt: "",
      newLine: "\x0D\x0A", pathSep: ":", dirSep: "/", scriptExt: ".sh",
      curDir: ".", exeExt: ".nlm", extSep: ".", props: {ospCaseInsensitive}),
     (name: "MacOS", parDir: "::", dllFrmt: "$1Lib", altDirSep: ":",
      objExt: ".o", newLine: "\x0D", pathSep: ",", dirSep: ":", scriptExt: "",
      curDir: ":", exeExt: "", extSep: ".", props: {ospCaseInsensitive}),
     (name: "MacOSX", parDir: "..", dllFrmt: "lib$1.dylib", altDirSep: ":",
      objExt: ".o", newLine: "\x0A", pathSep: ":", dirSep: "/",
      scriptExt: ".sh", curDir: ".", exeExt: "", extSep: ".",
      props: {ospNeedsPIC, ospPosix, ospLacksThreadVars}),
     (name: "iOS", parDir: "..", dllFrmt: "lib$1.so", altDirSep: "/",
      objExt: ".o", newLine: "\x0A", pathSep: ":", dirSep: "/",
      scriptExt: ".sh", curDir: ".", exeExt: "", extSep: ".",
      props: {ospNeedsPIC, ospPosix}),
     (name: "Haiku", parDir: "..", dllFrmt: "lib$1.so", altDirSep: ":",
      objExt: ".o", newLine: "\x0A", pathSep: ":", dirSep: "/",
      scriptExt: ".sh", curDir: ".", exeExt: "", extSep: ".",
      props: {ospNeedsPIC, ospPosix, ospLacksThreadVars}),
     (name: "Android", parDir: "..", dllFrmt: "lib$1.so", altDirSep: "/",
      objExt: ".o", newLine: "\x0A", pathSep: ":", dirSep: "/",
      scriptExt: ".sh", curDir: ".", exeExt: "", extSep: ".",
      props: {ospNeedsPIC, ospPosix}),
     (name: "VxWorks", parDir: "..", dllFrmt: "lib$1.so", altDirSep: "/",
      objExt: ".o", newLine: "\x0A", pathSep: ";", dirSep: "\\",
      scriptExt: ".sh", curDir: ".", exeExt: ".vxe", extSep: ".",
      props: {ospNeedsPIC, ospPosix, ospLacksThreadVars}),
     (name: "Genode", pardir: "..", dllFrmt: "$1.lib.so", altDirSep: "/",
      objExt: ".o", newLine: "\x0A", pathSep: ":", dirSep: "/",
      scriptExt: "", curDir: "/", exeExt: "", extSep: ".",
      props: {ospNeedsPIC, ospLacksThreadVars}),

     (name: "JS", parDir: "..",
      dllFrmt: "lib$1.so", altDirSep: "/",
      objExt: ".o", newLine: "\x0A",
      pathSep: ":", dirSep: "/",
      scriptExt: ".sh", curDir: ".",
      exeExt: "", extSep: ".", props: {}),
     (name: "NimVM", parDir: "..", dllFrmt: "lib$1.so", altDirSep: "/",
      objExt: ".o", newLine: "\x0A", pathSep: ":", dirSep: "/",
      scriptExt: ".sh", curDir: ".", exeExt: "", extSep: ".", props: {}),
     (name: "Standalone", parDir: "..", dllFrmt: "lib$1.so", altDirSep: "/",
      objExt: ".o", newLine: "\x0A", pathSep: ":", dirSep: "/",
      scriptExt: ".sh", curDir: ".", exeExt: "", extSep: ".",
      props: {}),
     (name: "NintendoSwitch", parDir: "..", dllFrmt: "lib$1.so", altDirSep: "/",
      objExt: ".o", newLine: "\x0A", pathSep: ":", dirSep: "/",
      scriptExt: ".sh", curDir: ".", exeExt: ".elf", extSep: ".",
      props: {ospNeedsPIC, ospPosix}),
     (name: "FreeRTOS", parDir: "..", dllFrmt: "lib$1.so", altDirSep: "/",
      objExt: ".o", newLine: "\x0A", pathSep: ":", dirSep: "/",
      scriptExt: ".sh", curDir: ".", exeExt: "", extSep: ".",
      props: {ospPosix}),
     (name: "Zephyr", parDir: "..", dllFrmt: "lib$1.so", altDirSep: "/",
      objExt: ".o", newLine: "\x0A", pathSep: ":", dirSep: "/",
      scriptExt: ".sh", curDir: ".", exeExt: "", extSep: ".",
      props: {ospPosix}),
     (name: "NuttX", parDir: "..", dllFrmt: "lib$1.so", altDirSep: "/",
      objExt: ".o", newLine: "\x0A", pathSep: ":", dirSep: "/",
      scriptExt: ".sh", curDir: ".", exeExt: "", extSep: ".",
      props: {ospPosix}),
     (name: "Any", parDir: "..", dllFrmt: "lib$1.so", altDirSep: "/",
      objExt: ".o", newLine: "\x0A", pathSep: ":", dirSep: "/",
      scriptExt: ".sh", curDir: ".", exeExt: "", extSep: ".",
      props: {}),
     ]

type
  TSystemCPU* = enum # Also add CPU for in initialization section and
                     # alias conditionals to condsyms (end of module).
    cpuNone, cpuI386, cpuM68k, cpuAlpha, cpuPowerpc, cpuPowerpc64,
    cpuPowerpc64el, cpuSparc, cpuVm, cpuHppa, cpuIa64, cpuAmd64, cpuMips,
    cpuMipsel, cpuArm, cpuArm64, cpuJS, cpuNimVM, cpuAVR, cpuMSP430,
    cpuSparc64, cpuMips64, cpuMips64el, cpuRiscV32, cpuRiscV64, cpuEsp, cpuWasm32,
    cpuE2k, cpuLoongArch64

type
  Endianness* = enum
    littleEndian, bigEndian
  CpuExtensionKind* = enum
    cekNone, cekZbb, cekZfa, cekCmpxchg16b, cekSahf, cekPopcnt, cekSse3,
    cekSsse3, cekSse41, cekSse42, cekAvx, cekAvx2, cekBmi1, cekBmi2, cekF16c,
    cekFma, cekLzcnt, cekMovbe, cekOsxsave, cekAvx512f, cekAvx512bw, cekAvx512cd,
    cekAvx512dq, cekAvx512vl
      ## `cekNone` is the not-found sentinel `cpuExtensionKind` answers for
      ## an unknown name, never a row of `CpuExtensions` (the `cpuNone`
      ## shape): a miss stays distinguishable from every real extension.
      ## Presets (psABI levels like `x86-64-v3`) are NOT kinds: they are
      ## named bundles in `CpuPresets` below, expanded into member kinds
      ## at parse time.
  CpuExtension* = tuple[name: string]
    ## One primitive target CPU extension beyond the baseline model, named
    ## by `--cpuExtension:NAME` (both nimony and arkham). Which CPU may
    ## enable it is stated on the CPU's own row (`TInfoCPU.extensions`);
    ## which machine capabilities it buys is arkham's own table
    ## (`Capability` in arkham/core/machinedesc.nim) and is NOT implied by
    ## a row here. Every kind projects to a `-d:<name>` define.
  CpuPreset* = tuple[name: string, cpu: TSystemCPU,
                     members: set[CpuExtensionKind], level: int]
    ## A named bundle of extensions (a psABI level): naming it at parse
    ## time enables every member kind. Not a kind itself - presets never
    ## enter `set[CpuExtensionKind]`; the names the user gave are kept in
    ## `NifConfig.cpuPresets` for validation and level derivation.
  TInfoCPU* = tuple[name: string, intSize: int, endian: Endianness,
                    floatSize, bit: int, extensions: set[CpuExtensionKind]]

const
  EndianToStr*: array[Endianness, string] = ["littleEndian", "bigEndian"]
  CPU*: array[succ(low(TSystemCPU))..high(TSystemCPU), TInfoCPU] = [
    (name: "i386", intSize: 32, endian: littleEndian, floatSize: 64, bit: 32, extensions: {}),
    (name: "m68k", intSize: 32, endian: bigEndian, floatSize: 64, bit: 32, extensions: {}),
    (name: "alpha", intSize: 64, endian: littleEndian, floatSize: 64, bit: 64, extensions: {}),
    (name: "powerpc", intSize: 32, endian: bigEndian, floatSize: 64, bit: 32, extensions: {}),
    (name: "powerpc64", intSize: 64, endian: bigEndian, floatSize: 64, bit: 64, extensions: {}),
    (name: "powerpc64el", intSize: 64, endian: littleEndian, floatSize: 64, bit: 64, extensions: {}),
    (name: "sparc", intSize: 32, endian: bigEndian, floatSize: 64, bit: 32, extensions: {}),
    (name: "vm", intSize: 32, endian: littleEndian, floatSize: 64, bit: 32, extensions: {}),
    (name: "hppa", intSize: 32, endian: bigEndian, floatSize: 64, bit: 32, extensions: {}),
    (name: "ia64", intSize: 64, endian: littleEndian, floatSize: 64, bit: 64, extensions: {}),
    (name: "amd64", intSize: 64, endian: littleEndian, floatSize: 64, bit: 64, extensions: {cekCmpxchg16b, cekSahf, cekPopcnt, cekSse3, cekSsse3, cekSse41, cekSse42, cekAvx, cekAvx2, cekBmi1, cekBmi2, cekF16c, cekFma, cekLzcnt, cekMovbe, cekOsxsave, cekAvx512f, cekAvx512bw, cekAvx512cd, cekAvx512dq, cekAvx512vl}), # a.k.a. x86_64, covers both amd and intel
    (name: "mips", intSize: 32, endian: bigEndian, floatSize: 64, bit: 32, extensions: {}),
    (name: "mipsel", intSize: 32, endian: littleEndian, floatSize: 64, bit: 32, extensions: {}),
    # `arm32`, not `arm`: alongside `arm64` the bare word never says which it is,
    # and this is the name the target triple is spelled with (`--cpu:arm32
    # --os:none` is the bare-metal Cortex-M target). `defined(arm)` still holds —
    # see `isDefined`'s alias table — and `--cpu:arm` is still accepted.
    (name: "arm32", intSize: 32, endian: littleEndian, floatSize: 64, bit: 32, extensions: {}),
    (name: "arm64", intSize: 64, endian: littleEndian, floatSize: 64, bit: 64, extensions: {}),
    (name: "js", intSize: 32, endian: littleEndian, floatSize: 64, bit: 32, extensions: {}),
    (name: "nimvm", intSize: 32, endian: bigEndian, floatSize: 64, bit: 32, extensions: {}),
      # xxx this seems buggy; on a 64bit machine, sizeof(int) is 64 in nimvm.
    (name: "avr", intSize: 16, endian: littleEndian, floatSize: 32, bit: 16, extensions: {}),
    (name: "msp430", intSize: 16, endian: littleEndian, floatSize: 32, bit: 16, extensions: {}),
    (name: "sparc64", intSize: 64, endian: bigEndian, floatSize: 64, bit: 64, extensions: {}),
    (name: "mips64", intSize: 64, endian: bigEndian, floatSize: 64, bit: 64, extensions: {}),
    (name: "mips64el", intSize: 64, endian: littleEndian, floatSize: 64, bit: 64, extensions: {}),
    (name: "riscv32", intSize: 32, endian: littleEndian, floatSize: 64, bit: 32, extensions: {cekZbb, cekZfa}),
    (name: "riscv64", intSize: 64, endian: littleEndian, floatSize: 64, bit: 64, extensions: {}),
    (name: "esp", intSize: 32, endian: littleEndian, floatSize: 64, bit: 32, extensions: {}),
    (name: "wasm32", intSize: 32, endian: littleEndian, floatSize: 64, bit: 32, extensions: {}),
    (name: "e2k", intSize: 64, endian: littleEndian, floatSize: 64, bit: 64, extensions: {}),
    (name: "loongarch64", intSize: 64, endian: littleEndian, floatSize: 64, bit: 64, extensions: {})]

const CpuExtensions*: array[succ(low(CpuExtensionKind))..high(CpuExtensionKind), CpuExtension] = [
  (name: "zbb"),
  (name: "zfa"),
  (name: "cmpxchg16b"),
  (name: "sahf"),
  (name: "popcnt"),
  (name: "sse3"),
  (name: "ssse3"),
  (name: "sse41"),
  (name: "sse42"),
  (name: "avx"),
  (name: "avx2"),
  (name: "bmi1"),
  (name: "bmi2"),
  (name: "f16c"),
  (name: "fma"),
  (name: "lzcnt"),
  (name: "movbe"),
  (name: "osxsave"),
  (name: "avx512f"),
  (name: "avx512bw"),
  (name: "avx512cd"),
  (name: "avx512dq"),
  (name: "avx512vl")]

const CpuPresets*: array[3, CpuPreset] = [
  (name: "x86-64-v2", cpu: cpuAmd64, members: {cekCmpxchg16b, cekSahf, cekPopcnt, cekSse3, cekSsse3, cekSse41, cekSse42}, level: 2),
  (name: "x86-64-v3", cpu: cpuAmd64, members: {cekCmpxchg16b, cekSahf, cekPopcnt, cekSse3, cekSsse3, cekSse41, cekSse42,
             cekAvx, cekAvx2, cekBmi1, cekBmi2, cekF16c, cekFma, cekLzcnt,
             cekMovbe, cekOsxsave}, level: 3),
  (name: "x86-64-v4", cpu: cpuAmd64, members: {cekCmpxchg16b, cekSahf, cekPopcnt, cekSse3, cekSsse3, cekSse41, cekSse42,
             cekAvx, cekAvx2, cekBmi1, cekBmi2, cekF16c, cekFma, cekLzcnt,
             cekMovbe, cekOsxsave, cekAvx512f, cekAvx512bw, cekAvx512cd,
             cekAvx512dq, cekAvx512vl}, level: 4)]

func findCpuPreset*(name: string; res: var CpuPreset): bool =
  ## `true` and sets `res` when `name` names a known preset. The `findCPU`
  ## shape; `x86v3` is kept as the v3 preset's pre-preset spelling.
  if cmpIgnoreStyle(name, "x86v3") == 0:
    res = CpuPresets[1]
    return true
  for preset in CpuPresets:
    if cmpIgnoreStyle(name, preset.name) == 0:
      res = preset
      return true
  result = false

func cpuExtensionKind*(name: string): CpuExtensionKind =
  ## The kind `name` names, or `cekNone` when it names none. The `findCPU`
  ## question without the out-parameter: the kind IS the identity (callers
  ## thread `set[CpuExtensionKind]`), and the row is
  ## `CpuExtensions[kind]` for whoever needs the data.
  for kind in succ(low(CpuExtensionKind))..high(CpuExtensionKind):
    if cmpIgnoreStyle(name, CpuExtensions[kind].name) == 0:
      return kind
  result = cekNone

func cpuExtensionNames*(): string =
  ## Every user-spellable extension name, comma-joined for error messages.
  result = ""
  for kind in succ(low(CpuExtensionKind))..high(CpuExtensionKind):
    if result.len > 0: result.add ", "
    result.add CpuExtensions[kind].name
  for preset in CpuPresets:
    result.add ", "
    result.add preset.name

func findOS*(name: string; res: var TSystemOS): bool =
  ## `true` and sets `res` when `name` is an OS this compiler knows.
  ##
  ## Separate from `nameToOS` because the first enum value is now a target
  ## (`osEmbedded`), so "returned the first one" no longer means "no match" — and
  ## conflating the two would make every typo silently select bare metal.
  for i in low(TSystemOS)..high(TSystemOS):
    if cmpIgnoreStyle(name, OS[i].name) == 0:
      res = i
      return true
  result = false

proc nameToOS*(name: string): TSystemOS =
  ## For the host's own name, which is always one this compiler knows. A miss here
  ## is a bug in the `hostOS` derivation and not user input — `findOS` is what
  ## validates a flag, and returning `osEmbedded` for a typo is exactly the
  ## silence this split exists to prevent.
  ##
  ## The out-parameter goes to a local rather than straight to `result`: `result`
  ## is not initialized on entry, and a `var` parameter must be, so handing it
  ## over is a read of an uninitialized location whichever way `findOS` returns.
  var res = osEmbedded
  if not findOS(name, res):
    quit "internal error: unknown host OS: " & name
  result = res

func findCPU*(name: string; res: var TSystemCPU): bool =
  ## `true` and sets `res` when `name` is a CPU this compiler knows. `arm` is
  ## accepted for `arm32`: the canonical name changed, the spelling people have
  ## already written did not.
  for i in succ(cpuNone)..high(TSystemCPU):
    if cmpIgnoreStyle(name, CPU[i].name) == 0:
      res = i
      return true
  if cmpIgnoreStyle(name, "arm") == 0:
    res = cpuArm
    return true
  result = false

proc nameToCPU*(name: string): TSystemCPU =
  ## The host's CPU; same contract as `nameToOS`.
  ## `res` is a local for the same reason as in `nameToOS`.
  var res = cpuNone
  if not findCPU(name, res):
    quit "internal error: unknown host CPU: " & name
  result = res
