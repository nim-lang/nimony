## Process-termination primitives shared by `memory` (out-of-memory), `panics`
## (range/conversion/dispatch errors) and `syncio` (`quit`).
##
## glibc's `exit`/`abort` flush stdio through a registered cleanup function;
## we mirror that with a single flush hook that `syncio` installs at module
## init (it owns the buffered standard streams). Every normal *and* abnormal
## exit funnels through `cExit`/`cAbort`, so the flush happens in exactly one
## place regardless of who terminates the process. A second hook runs the
## `std/exitprocs` handlers before the flush on the `cExit` path; `cAbort`
## deliberately skips it.
##
## The primitives are raw syscalls (`kill`/`getpid`/`_exit`) — all real libc
## symbols *and* real Linux syscalls, so they link on the C backend and lower
## to bare `syscall` instructions on arkham.

func nimNoopFlush() {.nimcall.} = discard

var gExitFlush: proc () {.nimcall.} = nimNoopFlush
  ## Flushes the buffered standard streams on process exit. A no-op until
  ## `syncio` installs the real one via `setExitFlush`.

var gExitProc: proc () {.nimcall.} = nil
  ## Runs registered exit handlers. `std/exitprocs` installs this hook.

var programResult*: int
  ## The exit status returned by the generated `main` on normal termination.

proc setExitFlush*(p: proc () {.nimcall.}) {.inline.} =
  ## Registers the std-stream flush callback (called by `syncio`).
  gExitFlush = p

proc setExitProc*(p: proc () {.nimcall.}) {.inline.} =
  ## Registers the process-exit callback (called by `std/exitprocs`).
  gExitProc = p

proc runExitProc() =
  ## Runs the registered exit callback at most once. Taking and clearing the
  ## hook first keeps a handler that calls `quit` from re-entering it. A
  ## handler's `setProgramResult` does not change the exit status, as in Nim 2.
  let p = gExitProc
  gExitProc = nil
  if p != nil:
    let res = programResult
    p()
    programResult = res

proc nimFlushStdStreams*() {.exportc: "nimFlushStdStreams".} =
  ## Runs registered exit handlers, then flushes the buffered standard streams.
  ## The generated C `main` epilogue calls this before returning (see
  ## `hexer/lengcgen.genMainProc`), so normal program termination runs the
  ## handlers too — not just `quit`/`abort`. Always present (system is always
  ## imported) and a no-op unless `syncio` installed a flush or `std/exitprocs`
  ## installed an exit callback.
  runExitProc()
  gExitFlush()

when defined(embedded):
  # Bare metal: there is no process to end and no parent to hand a status to, so
  # both primitives go through the debug agent — the only thing attached that can
  # receive one. See `system/semihosting`, included just above this.
  proc cExit*(code: int) {.noreturn.} =
    ## Normal termination: run exit handlers, flush the standard streams, then
    ## tell the agent.
    runExitProc()
    gExitFlush()
    semihostExit(code)

  proc cAbort*() {.noreturn.} =
    ## Abnormal termination. There is no `SIGABRT` to raise and no core to dump —
    ## the debugger is the thing that would have caught the signal, and it is
    ## already watching. So this is `cExit` with the status libc's `abort` leaves
    ## behind, and the difference between the two is the number, which is all a
    ## status can carry here.
    gExitFlush()
    semihostExit(127)

else:
  when defined(windows):
    # Freestanding Windows: terminate through kernel32 `ExitProcess` — no libc
    # and no POSIX signals, the direct counterpart of the Linux syscall path.
    # No `header: "<windows.h>"`, keeping the whole `system` translation unit
    # free of the Windows header (see `panics`). `dynlib` names the import
    # library, and means a static import on every backend: the native image
    # bakes it into its import table, the C backend emits a prototype that
    # kernel32.lib resolves at link time.
    proc cExitProcess(uExitCode: uint32) {.stdcall, importc: "ExitProcess",
                                           dynlib: "kernel32", noreturn.}

    proc cExit*(code: int) {.noreturn.} =
      ## Normal process termination: run exit handlers, flush the standard
      ## streams, then exit.
      runExitProc()
      gExitFlush()
      cExitProcess(uint32(code))

    proc cAbort*() {.noreturn.} =
      ## Abnormal termination. Windows has no `SIGABRT`, so we flush the
      ## standard streams and exit with a non-zero status — the closest
      ## libc-free analog of glibc `abort()` (minus the signal/core-dump dance).
      gExitFlush()
      cExitProcess(127'u32)
  else:
    const SIGABRT = 6'i32   ## Linux signal number, stable across x86_64/arm64.
    proc cKill(pid, sig: cint): cint {.importc: "kill".}
    proc cGetpid(): cint {.importc: "getpid".}
    proc cExitSys(code: cint) {.importc: "_exit", noreturn.}
    when defined(nimNoLibc) and not defined(macosx):
      # Freestanding: no C stdio to flush.
      template cExitNormal(code: cint) = cExitSys(code)
    else:
      # libc is linked (the C backend, `-d:useLibc` on Linux, libSystem on
      # macOS): C `exit` also flushes C stdio, which `_exit` skips.
      proc cExitLibc(code: cint) {.importc: "exit", noreturn.}
      template cExitNormal(code: cint) = cExitLibc(code)

    proc cExit*(code: int) {.noreturn.} =
      ## Normal process termination: run exit handlers, flush the standard
      ## streams, then exit.
      runExitProc()
      gExitFlush()
      cExitNormal(code.int32)

    proc cAbort*() {.noreturn.} =
      ## Abnormal termination, modelled on glibc `abort()`: flush the standard
      ## streams, raise `SIGABRT` (default disposition → core dump / debugger
      ## trap), and `_exit(127)` as a last resort if the signal was ignored.
      ## We omit glibc's unblock / reset-handler / re-raise dance because this
      ## freestanding runtime installs no `SIGABRT` handler and never blocks it.
      gExitFlush()
      discard cKill(cGetpid(), SIGABRT)
      cExitSys(127'i32)
