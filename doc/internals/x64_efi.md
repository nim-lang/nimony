# Bare-metal x86-64: the UEFI application target

`--os:embedded --cpu:amd64` builds a **UEFI application**: a PE32+ image with
subsystem 10 that the firmware loads from the ESP (`EFI/BOOT/BOOTX64.EFI`) and
calls. arkham spells the target `efi_x64`; nifasm's `Target` is
`(Amd64, BareMetal, Pe)`, and `efiApp(t)` is the predicate for it.

This is the only bare-metal shape x86-64 gets. x86 firmware boots nothing else
without a loader of ours, it enters the image already in long mode with paging
on and memory identity-mapped, and it hands over the memory map, ACPI and the
framebuffer. A kernel that wants an ELF of its own is loaded BY such an
application; that is a second image, not a second target.

## The code is Linux's; the boundary is Windows'

Inside the image every proc is arkham's own convention (SysV), as on every x64
target. The firmware is Win64 on both sides:

* **It calls the entry Win64-style**: ImageHandle in rcx, SystemTable in rdx,
  and rdi, rsi and xmm6–15 owed back. nifasm writes the adapter
  (`driver.setupEfiEntry`, `setupWinCrtMain` minus the crt): it saves what
  Win64 owes, stores the two arguments in `arkham.efiargs.0`, sets up the
  thread-local block, and calls `main` with argc = argv = envp = 0. `main`'s
  return value is the `EFI_STATUS` the firmware receives.
* **Every service is a Win64 function pointer.** A `{.cdecl.}` (any non-`nimcall`)
  proc type is called with the Win64 convention (`isForeignAbiProctype`), and a
  C-convention proc definition is entered with it (`isWin64AbiProc`) — the same
  two edges as on Windows. Every call reserves the 32-byte shadow space
  (`reservesShadowSpace`), so a SysV call and a Win64 call share one
  outgoing-area shape.

The firmware's arguments are read with the `EfiArgs` intrinsic, which answers
the address of the 16-byte cell: ImageHandle at +0, SystemTable at +8.

```nim
proc efiArgs(): pointer {.intrinsic: "EfiArgs".}
```

## What there is not

* **No imports.** There is no libc, no syscall and no import table; a call to an
  `importc` proc is refused where it is generated (`checkImportLib`). The
  firmware is reached through the SystemTable instead.
* **No TEB.** Thread-locals are Linux's FS block. With no kernel to ask, the
  entry stub sets FS's base itself — `wrmsr` of `IA32_FS_BASE` — which it may,
  since it runs in ring 0. A kernel must therefore not reload FS (a selector
  write reloads the base from the descriptor).
* **No heap from the OS.** `system/osalloc`'s amd64 embedded arm is a `.bss`
  array, `-d:efiHeapSize=N` bytes (16 MiB by default). The firmware zero-fills
  `.bss` and nifasm writes only a section's initialized prefix, so it costs
  nothing on disk.

## Console and exit

x86 has no semihosting. `system/x86debug` gives the stdlib the same two
primitives `system/semihosting` gives ARM, over QEMU's debug devices:

* output to **debugcon**, port 0xE9 (`-debugcon stdio`);
* exit through **isa-debug-exit**, port 0xF4
  (`-device isa-debug-exit,iobase=0xf4,iosize=0x04`), which makes QEMU exit with
  `(code << 1) | 1`. Where the device does not exist the core is parked.

```sh
qemu-system-x86_64 -machine q35 -bios /usr/share/ovmf/OVMF.fd \
  -drive format=raw,file=fat:rw:esp -debugcon stdio -display none -no-reboot \
  -device isa-debug-exit,iobase=0xf4,iosize=0x04
```

## Interrupt handlers

`{.interrupt: "NAME".}` on x64 does not place a handler anywhere: the IDT is a
table the kernel builds at run time from the handlers' addresses. The name says
which frame the handler will find (`machine.interruptErrorCode`):

| names | error code |
| --- | --- |
| `DF` `TS` `NP` `SS` `GP` `PF` `AC` `CP` `VC` `SX` | pushed — the prologue steps over it |
| `DE` `DB` `NMI` `BP` `OF` `BR` `UD` `NM` `MF` `MC` `XM` `VE` `HV` `irq` | none |

`irq` is every vector that is not an exception: device interrupts, IPIs,
`int n`. The handler saves every caller-saved GPR and all of xmm0–15 (the CPU
saves only rip, cs, rflags, rsp, ss), clears DF, and ends in `iretq`; it makes
no early returns and no tail calls. An `{.assembler.}` handler must be
`{.naked.}` and do all of that itself. The error code is discarded, not offered
to the body; a #PF handler reads the faulting address from cr2.

## System instructions

The privileged x86-64 instructions are `{.instruction.}` rows (`doc/instructions.md`):
`cli` `sti` `hlt` `int3` `ud2` `cld` `swapgs` `iretq` `lretq` `pushfq` `popfq`
`push` `pop` `cpuid` `rdtsc` `rdmsr` `wrmsr` `xgetbv` `xsetbv` `in8/16/32`
`out8/16/32` `lgdt` `lidt` `ltr` `invlpg` `rdcr0/2/3/4/8` `wrcr0/3/4/8`
`wrds` `wres` `wrss` `wrfs` `wrgs`. Those that read or write registers no
operand names (`cpuid`, `rdmsr`, the port I/O, `push`/`pop`, `iretq`, …) carry
`efFixedRegs` and are legal only in an `{.assembler.}` body, where the pinned
locals are what name those registers.

`nifos/toy/kernel.nim` uses all of this: it leaves boot services, loads a GDT
(CS by `lretq`), an IDT of `{.interrupt.}` handlers, takes a `#BP` and three
PIT ticks, and exits through isa-debug-exit.
