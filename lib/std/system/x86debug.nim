## QEMU's x86 debug devices — the console and the exit status a bare-metal
## x86-64 image has under QEMU. The counterpart of `system/semihosting`, and it
## provides the same two primitives under the same names, so `syncio` and
## `exits` need no second arm: on x86 there is no semihosting, and these two
## devices are what plays the debug agent's part.
##
## * `debugcon`, I/O port 0xE9: every byte written to it is a byte of output.
##   `-debugcon stdio` makes it QEMU's stdout.
## * `isa-debug-exit`, I/O port 0xF4: a write ends QEMU, with the exit status
##   `(value shl 1) or 1` — so a program that exits with 0 makes QEMU exit with 1,
##   and the runner undoes the encoding. Enabled with
##   `-device isa-debug-exit,iobase=0xf4,iosize=0x04`.
##
## On real hardware nothing claims either port: the output goes nowhere and the
## exit parks the core. A machine with a UART writes its console in Nimony over
## the same `out8`, which is why that is the only instruction here.
##
## Included by `system.nim` under `--os:embedded --cpu:amd64`.

const
  DebugconPort = 0xE9'u64
  DebugExitPort = 0xF4'u64

proc out8() {.instruction: "out8".}
proc cli() {.instruction: "cli".}
proc hlt() {.instruction: "hlt".}

proc portOut8(port {.register: "rdi".}: uint64;
              val {.register: "rsi".}: uint64) {.assembler.} =
  ## `out dx, al`. The port and the byte have FIXED registers — the opcode names
  ## them — so they are moved there from the two argument registers, and the
  ## pins are what says so; `out8` itself has no operand to say it with —
  ## which is also why the two locals are `{.used.}`: the instruction reads them,
  ## and nothing in the source can show it.
  var dx {.register: "rdx", used.}: uint64 = port
  var al {.register: "rax", used.}: uint64 = val
  out8()

proc semihostWrite*(buf: pointer; n: int): int =
  ## `write(buf, n)` to the debug console. Returns `n`: the device takes every
  ## byte, and there is no reader that could refuse one.
  let p = cast[ptr UncheckedArray[uint8]](buf)
  for i in 0 ..< n: portOut8(DebugconPort, uint64(p[i]))
  result = n

proc semihostExit*(code: int) {.noreturn.} =
  ## End the program with `code`, through `isa-debug-exit`. Only the low byte
  ## survives the device. Where the device does not exist the write does nothing,
  ## and the honest end is to park the core with interrupts off.
  portOut8(DebugExitPort, uint64(code) and 0xFF'u64)
  while true:
    cli()
    hlt()
