#
#           Arkham — native code generator for Leng
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#

## arkham translates a single Leng `.c.nif` file into typed `nifasm` NIF for the
## selected target (`--os`/`--cpu`: linux/amd64, windows/amd64, linux/arm64,
## macosx/arm64, embedded/arm32), which `nifasm` then type-checks, assembles and
## links. The backends are `x64/` and `risc/` over the shared `core/`.
##
## `risc/` is named for the SHAPE it emits for, not for an ISA: a load/store
## machine with a three-operand ALU, a link register and no memory operands.
## AArch64 and the bare-metal Cortex-M already share it, over three machine
## models, and RV32 joins them over a fourth.

import std / [parseopt, syncio, strutils]
import ".." / lib / platform
import nifcoreparse              # parseFromFile + nifcore
import core/lengdecl             # createLengTagPool
import core/layout               # the --layout: board file
import core/temps                # `dumpTempStats`, under -d:arkhamTempDbg only —
                                # which is why it reads as an unused import
import risc/driver               # every load/store target: AArch64 (Darwin/Linux),
import risc/machine_rv32
                                # Cortex-M, RV32. One emitter, one machine model each.
import x64/driver                # x86-64 / Linux backend
import avr/driver                # AVR / avr5, bare metal

include compat2                  # onRaiseQuit

const
  Version = "0.1.0"
  Usage = """arkham — native code generator for Leng """ & Version & """

Usage:
  arkham [options] file.c.nif

Options:
  -o:file, --output:file   output asm-NIF file (default: <input>.asm.nif)
  --os:SYMBOL              target OS: linux | android | windows | macosx | embedded
                           (android is the Linux target: same syscalls, same static ELF)
  --cpu:SYMBOL             target CPU: amd64 | arm64 | arm32 | avr | riscv32
                           (default: host)
  --plat:FACT              add a platform fact for Leng `(defined ...)`
                           (repeatable). `--os:x` and `--cpu:x` imply the fact
                           `x`; Nimony passes the rest (`posix`, `bsd`, ...)
  --cpuExtension:NAME       target CPU extension beyond the baseline model,
                            validated by name (`zbb` on RV32 selects `cpop`/
                            `clz` over the SWAR fallback). Baseline
                            embedded/riscv32 remains RV32IMAFD
  --cpuPreset:NAME          target CPU preset (bundle of extensions),
                            validated by name; arkham currently has no
                            lowering for presets
  --layout:FILE            bare-metal targets only: the BOARD — its memory regions, which
                           region each section lives in, the stack slots and
                           their thread-local reservation, and the heap. A `(layout …)` NIF tree; see doc/layout.md.
                           Forwarded into the asm-NIF so nifasm places segments
                           from the same description rather than reading the file
                           a second time
  --crt                    linux/amd64, linux/arm64, windows/amd64: the program is linked with
                           the C runtime by the system linker (see nifasm
                           --emit-obj): the entry proc is CALLED as `main`, and an
                           `importc` binds to libc (Windows: an `importc` without
                           `dynlib` is left to the linker)
  --strict                 reject ill-typed Leng: an operand whose integer type
                           differs from what its node states (Leng has no implicit
                           integer conversion; see core/lengcheck.nim)
  -a:arch, --arch:arch     legacy combined form: arm64 | x64 | linux_arm64 |
                           win_x64 (cannot be mixed with --os/--cpu)
  -h, --help               show this help

Supported --os/--cpu combinations (same symbols as Nimony's flags):
  linux/amd64  android/amd64  windows/amd64  linux/arm64  android/arm64  macosx/arm64  embedded/arm32
  embedded/avr  embedded/riscv32  embedded/amd64
  (embedded/arm32 is bare-metal Cortex-M4; see doc/internals/cortex_m.md.
   embedded/avr is bare-metal avr5; see doc/internals/avr.md.
   embedded/riscv32 is bare-metal RV32IMAFD; add `--cpuExtension:zbb` for Zbb.)
   embedded/amd64 is a UEFI application; see doc/internals/x64_efi.md)
"""

when defined(nimony):
  # `system.hostOS`/`hostCPU` are compile-time magics Nimony does not expose
  # (nimony's own `nifconfig` derives them the same way). Only the platforms
  # arkham itself can be built for need a spelling here.
  const
    hostCPU =
      when defined(arm64): "arm64"
      elif defined(arm): "arm32"
      elif defined(riscv32): "riscv32"
      else: "amd64"
    hostOS =
      when defined(windows): "windows"
      elif defined(macosx): "macosx"
      elif defined(freebsd): "freebsd"
      elif defined(android): "android"
      else: "linux"

proc archOf(os, cpu: string): string =
  ## Map a Nimony-style (--os, --cpu) pair onto arkham's internal arch name.
  ## The symbols are Nim `platform` names, so what Nimony forwards verbatim is
  ## accepted; an unsupported OS/CPU *combination* is an error, never a silent
  ## host-class fallback.
  let osN = os.normalize
  let cpuN = cpu.normalize
  let cpuC = case cpuN
             of "amd64", "x8664", "x86_64": "amd64"
             of "arm64", "aarch64": "arm64"
             # `arm32` is the canonical spelling, here and in nimony's platform
             # table, because next to `arm64` the bare word never says which one
             # it is. `arm` stays accepted for what is already written.
             of "arm32", "arm": "arm32"
             of "avr": "avr"
             # `riscv32` is nimony's platform spelling. `rv32` is accepted too:
             # it is what the ISA manual, the QEMU machine names and every
             # toolchain triple actually say.
             of "riscv32", "rv32": "riscv32"
             else: quit("arkham: unknown --cpu:" & cpu &
                        " (supported: amd64, arm64, arm32, avr, riscv32)", QuitFailure)
  let osC = case osN
            of "linux": "linux"
            # Android IS the Linux kernel for everything arkham emits: svc
            # syscalls with the Linux number table, a static ELF, exit via
            # exit_group. The native stdlib is libc-free, so Bionic never
            # enters into it; the `--plat:android` fact nimony forwards is
            # what distinguishes android in `(defined …)` queries, not the
            # OS kind here. (This is what lets a native boot run on an
            # Android host at all.)
            of "android": "linux"
            of "windows": "windows"
            of "macosx", "macos", "osx": "macosx"
            of "freebsd": "freebsd"
            # `embedded` — there is no OS, which is a target and not the
            # absence of one.
            #
            # NOT `standalone`: that is Nim's name for a different arrangement
            # (freestanding-with-a-`panicoverride`) that nothing here offers, so
            # using the word would promise it. NOT `none` either: nimony turns the
            # OS name into a `defined()` symbol, and `defined(none)` says nothing
            # about what is being built.
            of "embedded", "baremetal": "embedded"
            # A kernel of the user's own (nimony `--os:PATH`): a static ELF
            # whose OS module provides the entry hooks.
            of "freestanding": "freestanding"
            else: quit("arkham: unknown --os:" & os &
                       " (supported: linux, android, windows, macosx, freebsd, embedded, freestanding)", QuitFailure)
  case osC & "/" & cpuC
  of "linux/amd64": "x64"
  of "freebsd/amd64": "freebsd_x64"
  of "windows/amd64": "win_x64"
  of "linux/arm64": "linux_arm64"
  of "macosx/arm64": "arm64"
  of "embedded/arm32": "cortex_m"
  of "embedded/avr": "avr"
  of "embedded/riscv32": "riscv32"
  # Bare-metal x86-64 is a UEFI application — see doc/internals/x64_efi.md.
  of "embedded/amd64": "efi_x64"
  of "freestanding/amd64": "elf_x64"
  else:
    quit("arkham: unsupported --os/--cpu combination: " & osC & "/" & cpuC &
         " (supported: linux/amd64, android/amd64, freebsd/amd64, windows/amd64, linux/arm64," &
         " android/arm64, macosx/arm64," &
         " embedded/arm32, embedded/avr, embedded/riscv32, embedded/amd64, freestanding/amd64)",
         QuitFailure)

proc run(input, output, arch: string; board: layout.Layout; crt: bool;
         facts: seq[string]; strict: bool; extensions: set[CpuExtensionKind]) =
  # One shared tag pool across the main module and any foreign modules the
  # program model loads on demand, so tag ordinals (hence stmtKind/typeKind
  # decoding) line up across modules.
  let tags = createLengTagPool()
  var buf = parseFromFile(input, sharedTags = tags)
  let code = case arch
             of "x64", "x86_64", "amd64": generateX64(buf, input, tags, crtEntry = crt, facts = facts, strict = strict)
             of "win_x64", "windows_x64": generateX64(buf, input, tags, windows = true, crtEntry = crt, facts = facts, strict = strict)
             of "freebsd_x64": generateX64(buf, input, tags, crtEntry = crt, freebsd = true, facts = facts, strict = strict)
             of "efi_x64": generateX64(buf, input, tags, efi = true, facts = facts, strict = strict)
             of "elf_x64": generateX64(buf, input, tags, freestanding = true, facts = facts, strict = strict)
             of "arm64", "aarch64", "": generateA64(buf, input, tags, facts = facts, strict = strict)
             of "linux_arm64", "linux_aarch64": generateA64(buf, input, tags, linux = true, crtEntry = crt, facts = facts, strict = strict)
             of "cortex_m", "cortexm", "thumbm":
               generateCortexM(buf, input, tags, board, facts, strict)
             of "avr": generateAvr(buf, input, tags, facts, strict)
             of "riscv32", "rv32":
               generateRv32(buf, input, tags, board, facts, strict, extensions)
             else: quit("arkham: unknown --arch:" & arch, QuitFailure)
  onRaiseQuit writeFile(output, code)

proc main() =
  var input, output, arch, os, cpu = ""
  var facts: seq[string] = @[]
  var board = Layout()
  var crt = false
  var strict = false
  var extensions: set[CpuExtensionKind]
  for kind, key, val in getopt():
    case kind
    of cmdArgument:
      if input.len == 0: input = key
    of cmdLongOption, cmdShortOption:
      case key.normalize
      of "output", "o": output = val
      of "arch", "a": arch = val
      of "os": os = val
      of "cpu": cpu = val
      of "plat": facts.add val
      of "cpuextension":
        let kind = cpuExtensionKind(val.normalize)
        case kind
        of cekNone:
          if cpuPresetKind(val.normalize) != cpkNone:
            quit("arkham: unknown --cpuExtension:" & val &
                 " (did you mean --cpuPreset:" & val & "?)", QuitFailure)
          quit("arkham: unknown --cpuExtension:" & val &
               " (supported: " & cpuExtensionNames() & ")", QuitFailure)
        else: extensions.incl kind
      of "cpupreset":
        if cpuPresetKind(val.normalize) != cpkNone:
          quit("arkham: --cpuPreset:" & val & " is a known CPU preset " &
               "but arkham has no lowering for it", QuitFailure)
        quit("arkham: unknown --cpuPreset:" & val &
             " (supported: " & cpuPresetNames() & ")", QuitFailure)
      of "crt": crt = true
      of "strict": strict = true
      of "layout":
        board = parseLayout(val)
        let bad = layout.validate(board)
        if bad.len > 0: quit("arkham --layout: " & bad, QuitFailure)
      of "help", "h": quit(Usage, QuitSuccess)
      else:
        # An unknown option is an ERROR, not something to walk past. Silently
        # ignoring one is how a flag that was renamed keeps "working": a stale
        # `--console:serial` in a build script would have produced a debugger
        # image and no complaint, which is a worse outcome than either spelling.
        quit("arkham: unknown option --" & key &
             " (see --help)", QuitFailure)
    of cmdEnd: discard
  if input.len == 0: quit(Usage, QuitSuccess)
  if output.len == 0: output = input & ".asm.nif"
  if os.len > 0 or cpu.len > 0:
    if arch.len > 0:
      quit("arkham: --arch cannot be combined with --os/--cpu", QuitFailure)
    # Nimony semantics: an unset half defaults to the HOST platform.
    if os.len == 0: os = hostOS
    if cpu.len == 0: cpu = hostCPU
    arch = archOf(os, cpu)
    # `--os:x`/`--cpu:x` imply the platform fact `x`
    facts.add os
    facts.add cpu
  let archCpu = case arch
    of "riscv32", "rv32": cpuRiscV32
    of "amd64", "x64", "x86_64", "win_x64", "windows_x64", "freebsd_x64",
       "elf_x64", "efi_x64": cpuAmd64
    of "arm64", "aarch64", "linux_arm64", "linux_aarch64": cpuArm64
    else: cpuNone
  let honored = case arch
    of "riscv32", "rv32": machine_rv32.rv32HonoredExtensions
    else: {}
  for kind in extensions:
    if archCpu == cpuNone or kind notin CPU[archCpu].extensions:
      quit("arkham: --cpuExtension:" & $kind &
           " is not defined for arch " & arch, QuitFailure)
    if kind notin honored:
      quit("arkham: --cpuExtension:" & $kind &
           " is a known CPU extension but arkham has no lowering for it", QuitFailure)
  run(input, output, arch, board, crt, facts, strict, extensions)
  when defined(arkhamTempDbg): dumpTempStats()

when isMainModule:
  main()
