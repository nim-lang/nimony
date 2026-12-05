## The console and the exit of a nifos program (`--os:nifos`): kernel calls,
## where a bare-metal x86-64 image has QEMU's debug ports (`system/x86debug`).
## It provides the same two primitives under the same names, so `syncio` and
## `exits` need no arm of their own.
##
## The kernel calls (nifos `kernel/syscalls.nim`): the number in rax, the
## arguments in rdi and rsi, the answer in rax.
##
## * 10 `write(buf, n)`: `n` bytes (at most 64 KiB) to the kernel's debug
##   console.
## * 11 `exit(status)`: the thread ends with `status`.
##
## Included by `system.nim` under `--os:nifos`.

const
  NifosWrite = 10'u64
  NifosExit = 11'u64
  NifosMaxWrite = 64 * 1024

proc nifosSyscall() {.instruction: "syscall".}

proc nifosCall(a {.register: "rdi".}: uint64; b {.register: "rsi".}: uint64;
               nr {.register: "rdx".}: uint64): uint64 {.assembler.} =
  ## `syscall` with the number in rax and two arguments. `syscall` itself
  ## takes rcx and r11, which a call may clobber anyway; the kernel keeps
  ## every other register.
  var ax {.register: "rax".}: uint64 = nr
  nifosSyscall()
  result = ax

proc semihostWrite*(buf: pointer; n: int): int =
  ## `write(buf, n)` to the kernel's debug console, in pieces of at most
  ## `NifosMaxWrite` bytes (the most one call takes). Returns `n`.
  var p = cast[uint64](buf)
  var left = n
  while left > 0:
    let k = min(left, NifosMaxWrite)
    discard nifosCall(p, uint64(k), NifosWrite)
    p += uint64(k)
    left -= k
  result = n

proc semihostExit*(code: int) {.noreturn.} =
  ## End the program with `code`. The kernel does not return from `exit`; the
  ## loop is for the type system.
  while true:
    discard nifosCall(uint64(code), 0'u64, NifosExit)
