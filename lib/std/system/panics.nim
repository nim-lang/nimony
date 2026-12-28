## Tiny support for basic error reporting.

# Freestanding: error text goes straight to stderr and termination funnels
# through `cExit` (see `system/exits`), so the crash path links no libc stdio.
when defined(windows):
  # Windows stderr is a kernel32 `HANDLE`; write to it via `WriteFile`.
  type WinHandle = pointer
  const STD_ERROR_HANDLE = 0xFFFFFFF4'u32   # (DWORD)-12
  # `dynlib` = static import library on every backend (see `system/exits`).
  proc cGetStdHandle(nStdHandle: uint32): WinHandle {.stdcall,
    importc: "GetStdHandle", dynlib: "kernel32".}
  proc cWriteErrFile(h: WinHandle; buf: pointer; n: uint32;
                     written: ptr uint32; overlapped: pointer): int32 {.
    stdcall, importc: "WriteFile", dynlib: "kernel32".}

  proc writeErr*(s: string) =
    var written: uint32 = 0
    discard cWriteErrFile(cGetStdHandle(STD_ERROR_HANDLE), readRawData(s),
                          s.len.uint32, addr written, nil)
  proc writeErr*(s: cstring) =
    var n = 0
    let p = cast[ptr UncheckedArray[char]](s)
    while p[n] != '\0': inc n
    var written: uint32 = 0
    discard cWriteErrFile(cGetStdHandle(STD_ERROR_HANDLE), p, n.uint32,
                          addr written, nil)
else:
  when defined(embedded):
    # Bare metal: there is one console, the debug agent's (`semihostWrite`, from
    # `system/semihosting` or `system/x86debug`), and error text goes to it.
    proc cWriteErr(fd: cint; buf: pointer; n: uint): int =
      semihostWrite(buf, int(n))
  else:
    # POSIX: error text goes straight to fd 2 via the `write` syscall.
    proc cWriteErr(fd: cint; buf: pointer; n: uint): int {.importc: "write".}

  proc writeErr*(s: string) =
    discard cWriteErr(2'i32, readRawData(s), s.len.uint)
  proc writeErr*(s: cstring) =
    var n = 0
    let p = cast[ptr UncheckedArray[char]](s)
    while p[n] != '\0': inc n
    discard cWriteErr(2'i32, p, n.uint)

proc writeErr*(x: int64) =
  var s = ""
  s.addInt x
  writeErr s

proc writeErr*(x: uint64) =
  var s = ""
  s.addInt x
  writeErr s

proc die(value: int32) {.noreturn.} = cExit(value.int)

proc panic*(s: string) {.noinline, noreturn.} =
  writeErr s
  die 1'i32

proc panicOutOfMem*() {.noinline, noreturn.} =
  ## Allocation failure with no error channel in scope. `ref T` is not-nil, so a
  ## failed `new` has no continuation value and termination is the only report
  ## left; inside a `.raises` routine the duplifier raises `OutOfMemError`
  ## instead, and a `nil T` destination is handed the `nil`. See
  ## `doc/internals/failure_modes.md`.
  ##
  ## Not `inline`: `hexer` emits cross-module references to this symbol.
  panic "out of memory\n"

type
  HasWriteErr = concept
    proc writeErr(x: Self)

proc raiseIndexError3[T: HasWriteErr](i, a, b: T) {.noinline.} =
  writeErr "index out of bounds: "
  writeErr i
  writeErr " notin "
  writeErr a
  writeErr ".."
  writeErr b
  writeErr "\n"
  die 1'i32

proc raiseViewIndexError(first, last, a, b: int) {.noinline, noreturn.} =
  ## `toOpenArray(x, first, last)` left `a .. b`.
  writeErr "index out of bounds: "
  writeErr int64(first)
  writeErr ".."
  writeErr int64(last)
  writeErr " notin "
  writeErr int64(a)
  writeErr ".."
  writeErr int64(b)
  writeErr "\n"
  die 1'i32

proc nimIcheckAB(i, a, b: int): int {.inline, exportc: "nimIcheckAB".} =
  if i >= a and i <= b:
    result = i-a
  else:
    result = 0
    raiseIndexError3(i, a, b)

proc nimIcheckB(i, b: int): int {.inline, exportc: "nimIcheckB".} =
  if i >= 0 and i <= b:
    result = i
  else:
    result = 0
    raiseIndexError3(i, 0, b)

proc nimUcheckAB(i, a, b: uint): uint {.inline, exportc: "nimUcheckAB".} =
  if i >= a and i <= b:
    result = i-a
  else:
    result = 0
    raiseIndexError3(i, a, b)

proc nimUcheckB(i, b: uint): uint {.inline, exportc: "nimUcheckB".} =
  result = i
  if result > b:
    raiseIndexError3(i, 0, b)

proc nimCheckDiv(d: int64): int64 {.inline, exportc: "nimCheckDiv".} =
  ## The divisor of every integer width, unsigned ones included: the
  ## conversions around the call keep it bit for bit.
  result = d
  if result == 0'i64:
    panic "division by zero\n"

proc nimInvalidObjConv(name: string) {.inline, exportc: "nimInvalidObjConv".} =
  writeErr "invalid object conversion: "
  writeErr name
  writeErr "\n"
  die 1'i32

proc nimChckNilDisp(p: pointer) {.inline, exportc: "nimChckNilDisp".} =
  if p == nil:
    writeErr "cannot dispatch; dispatcher is nil\n"
    die 1'i32
