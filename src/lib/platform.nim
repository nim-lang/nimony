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
  TInfoCPU* = tuple[name: string, intSize: int, endian: Endianness,
                    floatSize, bit: int]

const
  EndianToStr*: array[Endianness, string] = ["littleEndian", "bigEndian"]
  CPU*: array[succ(low(TSystemCPU))..high(TSystemCPU), TInfoCPU] = [
    (name: "i386", intSize: 32, endian: littleEndian, floatSize: 64, bit: 32),
    (name: "m68k", intSize: 32, endian: bigEndian, floatSize: 64, bit: 32),
    (name: "alpha", intSize: 64, endian: littleEndian, floatSize: 64, bit: 64),
    (name: "powerpc", intSize: 32, endian: bigEndian, floatSize: 64, bit: 32),
    (name: "powerpc64", intSize: 64, endian: bigEndian, floatSize: 64,bit: 64),
    (name: "powerpc64el", intSize: 64, endian: littleEndian, floatSize: 64,bit: 64),
    (name: "sparc", intSize: 32, endian: bigEndian, floatSize: 64, bit: 32),
    (name: "vm", intSize: 32, endian: littleEndian, floatSize: 64, bit: 32),
    (name: "hppa", intSize: 32, endian: bigEndian, floatSize: 64, bit: 32),
    (name: "ia64", intSize: 64, endian: littleEndian, floatSize: 64, bit: 64),
    (name: "amd64", intSize: 64, endian: littleEndian, floatSize: 64, bit: 64), # a.k.a. x86_64, covers both amd and intel
    (name: "mips", intSize: 32, endian: bigEndian, floatSize: 64, bit: 32),
    (name: "mipsel", intSize: 32, endian: littleEndian, floatSize: 64, bit: 32),
    # `arm32`, not `arm`: alongside `arm64` the bare word never says which it is,
    # and this is the name the target triple is spelled with (`--cpu:arm32
    # --os:none` is the bare-metal Cortex-M target). `defined(arm)` still holds —
    # see `isDefined`'s alias table — and `--cpu:arm` is still accepted.
    (name: "arm32", intSize: 32, endian: littleEndian, floatSize: 64, bit: 32),
    (name: "arm64", intSize: 64, endian: littleEndian, floatSize: 64, bit: 64),
    (name: "js", intSize: 32, endian: littleEndian, floatSize: 64, bit: 32),
    (name: "nimvm", intSize: 32, endian: bigEndian, floatSize: 64, bit: 32),
      # xxx this seems buggy; on a 64bit machine, sizeof(int) is 64 in nimvm.
    (name: "avr", intSize: 16, endian: littleEndian, floatSize: 32, bit: 16),
    (name: "msp430", intSize: 16, endian: littleEndian, floatSize: 32, bit: 16),
    (name: "sparc64", intSize: 64, endian: bigEndian, floatSize: 64, bit: 64),
    (name: "mips64", intSize: 64, endian: bigEndian, floatSize: 64, bit: 64),
    (name: "mips64el", intSize: 64, endian: littleEndian, floatSize: 64, bit: 64),
    (name: "riscv32", intSize: 32, endian: littleEndian, floatSize: 64, bit: 32),
    (name: "riscv64", intSize: 64, endian: littleEndian, floatSize: 64, bit: 64),
    (name: "esp", intSize: 32, endian: littleEndian, floatSize: 64, bit: 32),
    (name: "wasm32", intSize: 32, endian: littleEndian, floatSize: 64, bit: 32),
    (name: "e2k", intSize: 64, endian: littleEndian, floatSize: 64, bit: 64),
    (name: "loongarch64", intSize: 64, endian: littleEndian, floatSize: 64, bit: 64)]

type
  CpuExtensionKind* = enum
    extNone, extZbb, extZfa, extCmpxchg16b, extSahf, extPopcnt, extSse3,
    extSsse3, extSse41, extSse42, extAvx, extAvx2, extBmi1, extBmi2, extF16c,
    extFma, extLzcnt, extMovbe, extOsxsave, extAvx512f, extAvx512bw, extAvx512cd,
    extAvx512dq, extAvx512vl, extX86_64v2, extX86_64v3, extX86_64v4
      ## `extNone` is the not-found sentinel `cpuExtensionKind` answers for
      ## an unknown name, never a row of `CpuExtensions` (the `cpuNone`
      ## shape): a miss stays distinguishable from every real extension.
      ## The `extX86_64v*` kinds are psABI presets: naming one enables its
      ## primitive members (see `preset` below) as well as itself.
  CpuExtension* = object
    ## One target CPU extension beyond the baseline model, named by
    ## `--cpuExtension:NAME` (both nimony and arkham). The
    ## registry both CLIs validate against; which machine capabilities an
    ## extension buys is arkham's own table (`Capability` in
    ## arkham/core/machinedesc.nim) and is NOT implied by a row here.
    name*: string  ## the spelling after the colon, normalized
    cpu*: string   ## the one target CPU (by `CPU`-table name) that may
                   ## enable it
    define*: bool  ## nimony projects it to a `-d:<name>` define (the
                   ## `x86-64-v*` presets define nothing; they only raise
                   ## `x86Level`)
    preset*: set[CpuExtensionKind]
                   ## primitives this preset expands to (empty unless a
                   ## preset); expanded by `expandCpuExtensions` at parse
    level*: int    ## psABI level for presets (2/3/4), else 0

const CpuExtensions*: array[succ(low(CpuExtensionKind))..high(CpuExtensionKind), CpuExtension] = [
  CpuExtension(name: "zbb", cpu: "riscv32", define: true, preset: {}, level: 0),
  CpuExtension(name: "zfa", cpu: "riscv32", define: true, preset: {}, level: 0),
  CpuExtension(name: "cmpxchg16b", cpu: "amd64", define: true, preset: {}, level: 0),
  CpuExtension(name: "sahf", cpu: "amd64", define: true, preset: {}, level: 0),
  CpuExtension(name: "popcnt", cpu: "amd64", define: true, preset: {}, level: 0),
  CpuExtension(name: "sse3", cpu: "amd64", define: true, preset: {}, level: 0),
  CpuExtension(name: "ssse3", cpu: "amd64", define: true, preset: {}, level: 0),
  CpuExtension(name: "sse41", cpu: "amd64", define: true, preset: {}, level: 0),
  CpuExtension(name: "sse42", cpu: "amd64", define: true, preset: {}, level: 0),
  CpuExtension(name: "avx", cpu: "amd64", define: true, preset: {}, level: 0),
  CpuExtension(name: "avx2", cpu: "amd64", define: true, preset: {}, level: 0),
  CpuExtension(name: "bmi1", cpu: "amd64", define: true, preset: {}, level: 0),
  CpuExtension(name: "bmi2", cpu: "amd64", define: true, preset: {}, level: 0),
  CpuExtension(name: "f16c", cpu: "amd64", define: true, preset: {}, level: 0),
  CpuExtension(name: "fma", cpu: "amd64", define: true, preset: {}, level: 0),
  CpuExtension(name: "lzcnt", cpu: "amd64", define: true, preset: {}, level: 0),
  CpuExtension(name: "movbe", cpu: "amd64", define: true, preset: {}, level: 0),
  CpuExtension(name: "osxsave", cpu: "amd64", define: true, preset: {}, level: 0),
  CpuExtension(name: "avx512f", cpu: "amd64", define: true, preset: {}, level: 0),
  CpuExtension(name: "avx512bw", cpu: "amd64", define: true, preset: {}, level: 0),
  CpuExtension(name: "avx512cd", cpu: "amd64", define: true, preset: {}, level: 0),
  CpuExtension(name: "avx512dq", cpu: "amd64", define: true, preset: {}, level: 0),
  CpuExtension(name: "avx512vl", cpu: "amd64", define: true, preset: {}, level: 0),
  CpuExtension(name: "x86-64-v2", cpu: "amd64", define: false,
    preset: {extCmpxchg16b, extSahf, extPopcnt, extSse3, extSsse3, extSse41, extSse42},
    level: 2),
  CpuExtension(name: "x86-64-v3", cpu: "amd64", define: false,
    preset: {extCmpxchg16b, extSahf, extPopcnt, extSse3, extSsse3, extSse41, extSse42,
             extAvx, extAvx2, extBmi1, extBmi2, extF16c, extFma, extLzcnt, extMovbe,
             extOsxsave},
    level: 3),
  CpuExtension(name: "x86-64-v4", cpu: "amd64", define: false,
    preset: {extCmpxchg16b, extSahf, extPopcnt, extSse3, extSsse3, extSse41, extSse42,
             extAvx, extAvx2, extBmi1, extBmi2, extF16c, extFma, extLzcnt, extMovbe,
             extOsxsave, extAvx512f, extAvx512bw, extAvx512cd, extAvx512dq, extAvx512vl},
    level: 4)]

func cpuExtensionKind*(name: string): CpuExtensionKind =
  ## The kind `name` names, or `extNone` when it names none. The `findCPU`
  ## question without the out-parameter: the kind IS the identity (callers
  ## thread `set[CpuExtensionKind]`), and the row is
  ## `CpuExtensions[kind]` for whoever needs the data. `-`, `.` and `_`
  ## are insignificant in the comparison, so the psABI spellings
  ## (`sse4.1`, `x86-64-v3`) and the compact ones (`sse41`) name the same
  ## kind; `x86v3` is kept as the v3 preset's pre-preset spelling.
  var key = ""
  for c in name:
    if c notin {'-', '.', '_'}: key.add c.toLowerAscii()
  if key == "x86v3": return extX86_64v3
  for kind in succ(low(CpuExtensionKind))..high(CpuExtensionKind):
    var rowKey = ""
    for c in CpuExtensions[kind].name:
      if c notin {'-', '.', '_'}: rowKey.add c.toLowerAscii()
    if key == rowKey: return kind
  result = extNone

func expandCpuExtensions*(kinds: var set[CpuExtensionKind]) =
  ## Incl every preset's members in place. Presets are flat over
  ## primitives today, so one pass over a snapshot suffices; a preset
  ## member that is itself a preset would need another pass here.
  let given = kinds
  for kind in given:
    for member in CpuExtensions[kind].preset:
      kinds.incl member

func cpuExtensionNames*(): string =
  ## Every user-spellable extension name, comma-joined for error messages.
  result = ""
  for kind in succ(low(CpuExtensionKind))..high(CpuExtensionKind):
    if result.len > 0: result.add ", "
    result.add CpuExtensions[kind].name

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
