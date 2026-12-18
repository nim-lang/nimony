# Freestanding x86-64: a static ELF for a kernel of your own

`--os:PATH --cpu:amd64` in nimony names a module that ports the runtime to a
kernel the compiler does not know (`--os:rt/mykernel.nim`, like `--mm:PATH`
names a runtime). arkham is told `--os:freestanding` and spells the target
`elf_x64`; nifasm's `Target` is `(Amd64, Freestanding, Elf)`.

The image is the freestanding Linux one — a static ELF, SysV inside, no
interpreter, no relocations — with nothing of Linux in it. Whatever is
kernel-specific is the OS module's, in Nimony:

* **The entry.** nifasm writes the stub (`driver.setupFreestandingEntry`), and
  it only orders the OS module's procs. With thread-locals it reserves their
  block as `setupTls` does, stores the self-pointer at offset 0 and calls
  `nimOsStart(block)`, whose job is to make it the FS base by whatever means the
  kernel has. Then `main(0, nil, nil)`, then `nimOsExit(status)` with main's
  result; it does not return.
* **Finding them.** Both are `exportc` procs, which arkham, like every other
  exported proc but `main`, keeps under its NIF name. nifasm looks for
  `nimOsStart.0` and `nimOsExit.0` in the main module and then in every module
  loaded once `main` is generated (`findOsHooks`); the OS module is part of
  `system`, which `main` always reaches. `nimOsExit` is required,
  `nimOsStart` only when there are thread-locals. Nothing in `nimOsStart` may
  touch a thread-local: FS is not set yet.
* **The load address.** `--image-base:ADDR` (hex, page aligned; default
  0x400000), which nimony forwards from the OS module's `{.passL.}`: with a
  kernel of the user's own nifasm is the whole linker, so its `passL` is
  nifasm's. Nothing in the image depends on the base fitting 32 bits: code is
  RIP-relative, data addresses are 64-bit.
* **No externs.** An `importc` proc is refused by arkham: there is no libc and
  no dynamic linker to bind it to.

The tester's fixture (`tests/native/arkham/freestanding/`) is its own OS module for
Linux — `arch_prctl` and `exit_group` — so the image runs on the host, at
1 TiB, and its exit code is a thread-local's value.
