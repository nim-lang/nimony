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
  TargetArch* = enum
    ## The ISA family a row or machine belongs to: the coarse grouping
    ## of `TSystemCPU` that code generators dispatch on. Rows claim
    ## `ThumbM` only where the lowering was checked.
    X64, A64, ThumbM, Rv32, Avr
  Endianness* = enum
    littleEndian, bigEndian
  CpuExtension* = enum
    # Grouped by CPU (riscv, x86, arm), alphabetical by spelling within a group.
    ceNone,

    ceV = "v", ceZaamo = "zaamo", ceZabha = "zabha",
    ceZacas = "zacas", ceZalrsc = "zalrsc", ceZawrs = "zawrs",
    ceZba = "zba", ceZbb = "zbb", ceZbc = "zbc", ceZbkb = "zbkb",
    ceZbkc = "zbkc", ceZbkx = "zbkx", ceZbs = "zbs", ceZfa = "zfa",
    ceZfbfmin = "zfbfmin", ceZfh = "zfh", ceZfhmin = "zfhmin",
    ceZicbom = "zicbom", ceZicboz = "zicboz", ceZicond = "zicond"

    ceAdx = "adx", ceAes = "aes", ceAvx = "avx", ceAvx2 = "avx2",
    ceAvx512bw = "avx512bw", ceAvx512cd = "avx512cd",
    ceAvx512dq = "avx512dq", ceAvx512f = "avx512f",
    ceAvx512vl = "avx512vl", ceBmi = "bmi", ceBmi2 = "bmi2",
    ceCx16 = "cx16", ceF16c = "f16c", ceFma = "fma", ceGfni = "gfni",
    ceLzcnt = "lzcnt", ceMovbe = "movbe", cePclmulqdq = "pclmulqdq",
    cePopcnt = "popcnt", ceRdrand = "rdrand", ceRdseed = "rdseed",
    ceSahf = "sahf", ceSha = "sha", ceSse3 = "sse3",
    ceSse41 = "sse4.1", ceSse42 = "sse4.2", ceSsse3 = "ssse3",
    ceVaes = "vaes", ceVpclmulqdq = "vpclmulqdq", ceXsave = "xsave"

    ceBf16 = "bf16", ceCrc = "crc", ceDotprod = "dotprod",
    ceFhm = "fhm", ceFp16 = "fp16", ceI8mm = "i8mm", ceLse = "lse",
    cePmull = "pmull", ceSha1 = "sha1", ceSha2 = "sha2",
    ceSve = "sve", ceSve2 = "sve2"
      ## `ceNone` is the not-found sentinel `cpuExtensionKind` answers for
      ## an unknown name, never a member of any CPU's `extensions` set (the
      ## `cpuNone` shape): a miss stays distinguishable from every real
      ## extension. Each member carries its `--cpuExtension:` spelling,
      ## so `$kind` is the name everywhere. Every kind is a primitive:
      ## nimony projects it to a `-d:<name>` define. Which CPU may enable
      ## it is stated on the CPU's own row (`TInfoCPU.extensions`); which
      ## machine capabilities it buys is arkham's own table (`Capability`
      ## in arkham/core/machinedesc.nim) and is NOT implied here.
  CpuPreset* = enum
    # Grouped by CPU (riscv, x86), alphabetical by spelling within a group.
    cpNone,

    cpRva20u64 = "rva20u64", cpRva22u64 = "rva22u64",
    cpRva23u64 = "rva23u64"

    cpX86_64v2 = "x86-64-v2", cpX86_64v3 = "x86-64-v3",
    cpX86_64v4 = "x86-64-v4"
      ## `cpNone` is the not-found sentinel `cpuPresetKind` answers for an
      ## unknown name. Presets are kinds too: named bundles (psABI levels)
      ## expanded into member kinds at parse time; naming one never puts
      ## the preset kind itself into `set[CpuExtension]`.
  TInfoCPU* = tuple[name: string, intSize: int, endian: Endianness,
                    floatSize, bit: int, extensions: set[CpuExtension],
                    presets: set[CpuPreset]]

const
  EndianToStr*: array[Endianness, string] = ["littleEndian", "bigEndian"]
  CPU*: array[succ(low(TSystemCPU))..high(TSystemCPU), TInfoCPU] = [
    (name: "i386", intSize: 32, endian: littleEndian, floatSize: 64, bit: 32,
     extensions: {ceSahf, cePopcnt, ceSse3, ceSsse3, ceSse41, ceSse42,
                  ceAvx, ceAvx2, ceBmi, ceBmi2, ceF16c, ceFma, ceLzcnt,
                  ceMovbe, ceXsave, ceAes, cePclmulqdq, ceRdrand,
                  ceRdseed, ceSha, ceAdx, ceGfni, ceVaes, ceVpclmulqdq},
     presets: {}),
    (name: "m68k", intSize: 32, endian: bigEndian, floatSize: 64, bit: 32, extensions: {}, presets: {}),
    (name: "alpha", intSize: 64, endian: littleEndian, floatSize: 64, bit: 64, extensions: {}, presets: {}),
    (name: "powerpc", intSize: 32, endian: bigEndian, floatSize: 64, bit: 32, extensions: {}, presets: {}),
    (name: "powerpc64", intSize: 64, endian: bigEndian, floatSize: 64, bit: 64, extensions: {}, presets: {}),
    (name: "powerpc64el", intSize: 64, endian: littleEndian, floatSize: 64, bit: 64, extensions: {}, presets: {}),
    (name: "sparc", intSize: 32, endian: bigEndian, floatSize: 64, bit: 32, extensions: {}, presets: {}),
    (name: "vm", intSize: 32, endian: littleEndian, floatSize: 64, bit: 32, extensions: {}, presets: {}),
    (name: "hppa", intSize: 32, endian: bigEndian, floatSize: 64, bit: 32, extensions: {}, presets: {}),
    (name: "ia64", intSize: 64, endian: littleEndian, floatSize: 64, bit: 64, extensions: {}, presets: {}),
    (name: "amd64", intSize: 64, endian: littleEndian, floatSize: 64, bit: 64, extensions: {ceCx16, ceSahf, cePopcnt, ceSse3, ceSsse3, ceSse41, ceSse42, ceAvx, ceAvx2, ceBmi, ceBmi2, ceF16c, ceFma, ceLzcnt, ceMovbe, ceXsave, ceAvx512f, ceAvx512bw, ceAvx512cd, ceAvx512dq, ceAvx512vl, ceAes, cePclmulqdq, ceRdrand, ceRdseed, ceSha, ceAdx, ceGfni, ceVaes, ceVpclmulqdq}, presets: {cpX86_64v2, cpX86_64v3, cpX86_64v4}), # a.k.a. x86_64, covers both amd and intel
    (name: "mips", intSize: 32, endian: bigEndian, floatSize: 64, bit: 32, extensions: {}, presets: {}),
    (name: "mipsel", intSize: 32, endian: littleEndian, floatSize: 64, bit: 32, extensions: {}, presets: {}),
    # `arm32`, not `arm`: alongside `arm64` the bare word never says which it is,
    # and this is the name the target triple is spelled with (`--cpu:arm32
    # --os:none` is the bare-metal Cortex-M target). `defined(arm)` still holds —
    # see `isDefined`'s alias table — and `--cpu:arm` is still accepted.
    (name: "arm32", intSize: 32, endian: littleEndian, floatSize: 64, bit: 32, extensions: {}, presets: {}),
    (name: "arm64", intSize: 64, endian: littleEndian, floatSize: 64, bit: 64, extensions: {ceCrc, ceDotprod, ceFp16, ceBf16, ceSve, ceSve2, ceLse, ceI8mm, ceFhm, ceAes, ceSha1, ceSha2, cePmull}, presets: {}),
    (name: "js", intSize: 32, endian: littleEndian, floatSize: 64, bit: 32, extensions: {}, presets: {}),
    (name: "nimvm", intSize: 32, endian: bigEndian, floatSize: 64, bit: 32, extensions: {}, presets: {}),
      # xxx this seems buggy; on a 64bit machine, sizeof(int) is 64 in nimvm.
    (name: "avr", intSize: 16, endian: littleEndian, floatSize: 32, bit: 16, extensions: {}, presets: {}),
    (name: "msp430", intSize: 16, endian: littleEndian, floatSize: 32, bit: 16, extensions: {}, presets: {}),
    (name: "sparc64", intSize: 64, endian: bigEndian, floatSize: 64, bit: 64, extensions: {}, presets: {}),
    (name: "mips64", intSize: 64, endian: bigEndian, floatSize: 64, bit: 64, extensions: {}, presets: {}),
    (name: "mips64el", intSize: 64, endian: littleEndian, floatSize: 64, bit: 64, extensions: {}, presets: {}),
    (name: "riscv32", intSize: 32, endian: littleEndian, floatSize: 64, bit: 32, extensions: {ceZbb, ceZfa, ceZba, ceZbs, ceZbc, ceZbkb, ceZbkc, ceZbkx, ceZicond, ceZfh, ceZfhmin, ceZfbfmin, ceZawrs, ceZabha, ceZacas, ceZaamo, ceZalrsc, ceZicbom, ceZicboz, ceV}, presets: {}),
    (name: "riscv64", intSize: 64, endian: littleEndian, floatSize: 64, bit: 64, extensions: {ceZbb, ceZfa, ceZba, ceZbs, ceZbc, ceZbkb, ceZbkc, ceZbkx, ceZicond, ceZfh, ceZfhmin, ceZfbfmin, ceZawrs, ceZabha, ceZacas, ceZaamo, ceZalrsc, ceZicbom, ceZicboz, ceV}, presets: {cpRva20u64, cpRva22u64, cpRva23u64}),
    (name: "esp", intSize: 32, endian: littleEndian, floatSize: 64, bit: 32, extensions: {}, presets: {}),
    (name: "wasm32", intSize: 32, endian: littleEndian, floatSize: 64, bit: 32, extensions: {}, presets: {}),
    (name: "e2k", intSize: 64, endian: littleEndian, floatSize: 64, bit: 64, extensions: {}, presets: {}),
    (name: "loongarch64", intSize: 64, endian: littleEndian, floatSize: 64, bit: 64, extensions: {}, presets: {})]

## What each preset kind expands to, by kind index: naming a preset
## enables every member kind. Which CPU may enable a preset is stated
## on the CPU's own row (`TInfoCPU.presets`); presets define nothing.
const CpuPresets*: array[succ(low(CpuPreset))..high(CpuPreset), set[CpuExtension]] = [
  {},
  {ceZba, ceZbb, ceZbs, ceZicbom, ceZicboz, ceZfhmin},
  {ceZba, ceZbb, ceZbs, ceZicbom, ceZicboz, ceZfhmin, ceV, ceZicond,
   ceZfa, ceZawrs},
  {ceCx16, ceSahf, cePopcnt, ceSse3, ceSsse3, ceSse41, ceSse42},
  {ceCx16, ceSahf, cePopcnt, ceSse3, ceSsse3, ceSse41, ceSse42,
             ceAvx, ceAvx2, ceBmi, ceBmi2, ceF16c, ceFma, ceLzcnt,
             ceMovbe, ceXsave},
  {ceCx16, ceSahf, cePopcnt, ceSse3, ceSsse3, ceSse41, ceSse42,
             ceAvx, ceAvx2, ceBmi, ceBmi2, ceF16c, ceFma, ceLzcnt,
             ceMovbe, ceXsave, ceAvx512f, ceAvx512bw, ceAvx512cd,
             ceAvx512dq, ceAvx512vl}]

func cpuExtensionKind*(name: string): CpuExtension =
  ## The kind `name` names, or `ceNone` when it names none. The `findCPU`
  ## question without the out-parameter: the kind IS the identity (callers
  ## thread `set[CpuExtension]`), and the row is
  ## `CpuExtensions[kind]` for whoever needs the data.
  for kind in succ(low(CpuExtension))..high(CpuExtension):
    if cmpIgnoreStyle(name, $kind) == 0:
      return kind
  result = ceNone

func cpuExtensionDefine*(kind: CpuExtension): string =
  ## The `-d:` define name for a primitive kind: its spelling with dots
  ## turned to underscores (`sse4.1` -> `sse4_1`), GCC-macro style.
  result = $kind
  for i in 0 ..< result.len:
    if result[i] == '.': result[i] = '_'

func cpuPresetKind*(name: string): CpuPreset =
  ## The preset kind `name` names, or `cpNone` when it names none.
  for kind in succ(low(CpuPreset))..high(CpuPreset):
    if cmpIgnoreStyle(name, $kind) == 0:
      return kind
  result = cpNone

func cpuExtensionNames*(): string =
  ## Every user-spellable extension name, comma-joined for error messages.
  result = ""
  for kind in succ(low(CpuExtension))..high(CpuExtension):
    if result.len > 0: result.add ", "
    result.add $kind

func cpuPresetNames*(): string =
  ## Every user-spellable preset name, comma-joined for error messages.
  result = ""
  for kind in succ(low(CpuPreset))..high(CpuPreset):
    if result.len > 0: result.add ", "
    result.add $kind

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
  ## `true` and sets `res` when `name` is a CPU this compiler knows. `arm`,
  ## `rv32`, `x64` and `aarch64` are accepted for `arm32`, `riscv32`, `amd64`
  ## and `arm64`: the canonical names changed, the spellings people (and
  ## arkham's `--arch:` forms) already wrote did not.
  for i in succ(cpuNone)..high(TSystemCPU):
    if cmpIgnoreStyle(name, CPU[i].name) == 0:
      res = i
      return true
  if cmpIgnoreStyle(name, "arm") == 0:
    res = cpuArm
    return true
  if cmpIgnoreStyle(name, "rv32") == 0:
    res = cpuRiscV32
    return true
  if cmpIgnoreStyle(name, "x64") == 0:
    res = cpuAmd64
    return true
  if cmpIgnoreStyle(name, "aarch64") == 0:
    res = cpuArm64
    return true
  result = false

proc nameToCPU*(name: string): TSystemCPU =
  ## The host's CPU; same contract as `nameToOS`.
  ## `res` is a local for the same reason as in `nameToOS`.
  var res = cpuNone
  if not findCPU(name, res):
    quit "internal error: unknown host CPU: " & name
  result = res
