#
#
#           Hexer Compiler
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this
#    distribution, for details about the copyright.
#

import std/syncio
when not defined(nimony):
  import std/[monotimes, times, os, strutils]
import ../lib/[nifpools]
import ../nimony/reporters

proc refuse*(info: NifLineInfo; msg: string) {.noreturn.} =
  ## Reports a program that a pass cannot lower because the language forbids it.
  var r = Reporter(verbosity: 2, noColors: not useColors())
  r.error infoToStr(info), msg
  quit 1

type
  Pass* = object
    n*: Cursor         ## Current read position in buf
    buf*: TokenBuf     ## Input buffer for current pass
    dest*: TokenBuf    ## Output buffer being written to
    moduleSuffix*: string  ## Module suffix for symbol generation
    bits*: int         ## number of bits in the target architecture
    nextTemp*: int     ## Counter for temporary variable generation
    passName*: string  ## Current pass name (for debugging/logging)
    when not defined(nimony):
      passStart*: MonoTime  ## start time of current pass (only set when timing on)

when not defined(nimony):
  # Per-pass timing log: append one line per (module, pass) when
  # `NIMONY_PASS_TIMING=<file>` is set in the environment. Multiple hexer
  # processes can append to the same file in parallel — lines are short and
  # `O_APPEND` makes single `write(2)` calls atomic on POSIX, so the log
  # stays well-formed without locking. Each line is `<module>\t<pass>\t<sec>`.
  var
    passTimingInited: bool
    passTimingLog: File
    passTimingEnabled: bool

  proc ensurePassTimingInit() =
    if passTimingInited: return
    passTimingInited = true
    let env = getEnv("NIMONY_PASS_TIMING")
    if env.len == 0: return
    try:
      passTimingLog = open(env, fmAppend)
      passTimingEnabled = true
    except IOError:
      discard

  # IR dump for external checkers (profnif's translation validation): with
  # `NIMONY_PASS_DUMP=<dir>`, every pass's output is written to
  # `<dir>/<module>.<pass>.nif`.
  var
    passDumpInited: bool
    passDumpDir: string

  proc passDumpTarget(moduleSuffix, passName: string): string =
    if not passDumpInited:
      passDumpInited = true
      passDumpDir = getEnv("NIMONY_PASS_DUMP")
    if passDumpDir.len == 0: result = ""
    else: result = passDumpDir / (moduleSuffix & "." & passName & ".nif")

  proc logPassTiming(moduleSuffix, passName: string; start: MonoTime) =
    if not passTimingEnabled: return
    let sec = float(inMicroseconds(getMonoTime() - start)) / 1_000_000.0
    # Pre-build the line so a single write(2) covers it — keeps parallel
    # appenders from interleaving fragments.
    let line = moduleSuffix & '\t' & passName & '\t' &
               sec.formatFloat(ffDecimal, 6) & '\n'
    passTimingLog.write line
    passTimingLog.flushFile()

proc initPass*(initialBuf: sink TokenBuf; moduleSuffix: string;
               firstPassName: string; bits: int; nextTemp = 0): Pass =
  ## Initialize a new Pass pipeline with the given input buffer.
  ## The buffer is moved into the Pass and a cursor is created.
  ## `nextTemp` seeds the xelim temp counter: a nested pipeline (e.g. the
  ## per-coroutine Final-IR run in `treIteratorBody`) must continue the outer
  ## pipeline's counter, or its `lowerExprs` re-mints \`x.N SymIds that
  ## collide with still-live outer temps in the same proc (one frame slot,
  ## two types — see tests/nimony/cps/tifexpr_arg_temp_collision.nim).
  when not defined(nimony):
    ensurePassTimingInit()
  result = Pass(buf: initialBuf, moduleSuffix: moduleSuffix, bits: bits, nextTemp: nextTemp, passName: firstPassName)
  result.n = beginRead(result.buf)
  # a lowering pass writes about as much as it reads, plus its temporaries
  result.dest = createTokenBuf(result.buf.len + result.buf.len div 4)
  when not defined(nimony):
    if passTimingEnabled:
      result.passStart = getMonoTime()

proc prepareForNext*(pass: var Pass; nextPassName: string) =
  ## Transition to the next pass in the pipeline.
  when defined(logPasses):
    echo pass.passName, " produced:"
    echo "  ", toString(pass.dest, false)

  when not defined(nimony):
    if passTimingEnabled:
      logPassTiming(pass.moduleSuffix, pass.passName, pass.passStart)
    let dump = passDumpTarget(pass.moduleSuffix, pass.passName)
    if dump.len > 0:
      try:
        writeFile(pass.dest, dump)
      except:
        quit "cannot write " & dump

  # End reading from old buffer: while a cursor into it is alive, truncating it
  # below would first copy all of it.
  endRead(pass.n)

  # Swap: previous output becomes next input
  swap(pass.buf, pass.dest)
  pass.dest.shrink 0
  pass.n = beginRead(pass.buf)

  pass.passName = nextPassName
  when not defined(nimony):
    if passTimingEnabled:
      pass.passStart = getMonoTime()

# Deliberately a proc: logs pass timing/output when enabled. The Nimony build
# elides those branches, so the effect probe sees no effects.
proc finishPass*(pass: var Pass) =
  ## Log the final pass's elapsed time. Call once after the last pass body
  ## has finished; no-op when timing is disabled.
  when defined(logPasses):
    echo pass.passName, " produced:"
    echo "  ", toString(pass.dest, false)

  when not defined(nimony):
    if passTimingEnabled:
      logPassTiming(pass.moduleSuffix, pass.passName, pass.passStart)
