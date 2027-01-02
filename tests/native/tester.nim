import std/[os, osproc, streams, strutils]
# The SHARED intrinsic table arkham itself compiles against — imported for
# `declared(intrinsics.FldrqOp)` alone, to stage the vector fixtures (see
# `arkhamStagedVec`) in lock-step with the risc backend's staged AdvSIMD block.
from "../../src/lib/intrinsics" import nil
from "../../src/lib/platform" import nil
# The AArch64 encoders, for the byte-level checks below. Importing the module is
# what lets a test assert an ENCODING rather than a program's output — the only
# way to check a sequence whose whole point is that running it changes nothing.
import "../../src/nifasm/arm64/encoder"
import "../../src/nifasm/core/buffers"
import "../../src/nifasm/image/macho"
from "../../src/nifasm/image/elf" import Elf64_Ehdr, Elf64_Phdr, PF_W

const
  runTimeoutMs = 30_000
    ## Wall-clock budget for ONE generated test binary. Generous: every fixture in the
    ## corpus finishes in milliseconds, so anything near this is a hang, not slowness.
  timeoutExitCode = 124
    ## What `runProgram` reports for a killed child, following `timeout(1)`. No fixture
    ## expects it (`.exitcode` files hold small values), so it always reads as a failure.

const
  popcountA64 = platform.A64 in
                intrinsics.IntrinsicRows[intrinsics.PopcountOp].targets
    ## The portable `Popcount` fixture is gated on the SHARED intrinsic table, not
    ## on this checkout's emitter having the code: nativenif's CI checks out the
    ## default branch of nimony, so a target row that has not merged yet must keep
    ## the fixture out of the run instead of turning the whole pass red.
  popcountThumbM = platform.ThumbM in
                   intrinsics.IntrinsicRows[intrinsics.PopcountOp].targets
  popcountRv32 = platform.Rv32 in
                 intrinsics.IntrinsicRows[intrinsics.PopcountOp].targets

proc runProgram(exe: string; args: openArray[string] = [];
                timeoutMs = runTimeoutMs): tuple[output: string, exitCode: int] =
  ## `execCmdEx` for a *generated program*, with a deadline. Miscompiled code loops
  ## forever as readily as it crashes — a call site patched at the wrong offset leaves
  ## a `bl` branching to itself — and `execCmdEx` would then wedge the whole suite with
  ## no clue which fixture did it. Killing the child turns that into an ordinary
  ## failure naming the test.
  ##
  ## `exe` is a PATH and `args` its argument vector: no shell, so nothing here depends
  ## on a platform's quoting or redirection syntax (`poEvalCommand` does not even go
  ## through a shell on Windows — the string lands in `CreateProcess` verbatim).
  ##
  ## The child's output is drained only after it exits, so a program that wrote more
  ## than a pipe buffer holds would block in `write` and be reported as a timeout. Every
  ## fixture prints at most a line or two, which is why that trade is worth the
  ## simplicity of not needing a reader thread.
  ##
  ## A timed-out child's output is drained TOO, after the kill — by then its end of
  ## the pipe is closed, so the read hits EOF instead of blocking. It used to be
  ## thrown away, which made "what had it printed before it hung?" unanswerable
  ## from a failure message; a firmware image that deliberately never exits has
  ## nothing BUT that output to be judged on.
  let p = startProcess(exe, args = args, options = {poStdErrToStdOut, poUsePath})
  var waited = 0
  while waited < timeoutMs and p.running:
    sleep 5
    inc waited, 5
  if p.running:
    p.terminate()
    sleep 50
    if p.running: p.kill()
    discard p.waitForExit()
    let output = p.outputStream.readAll()
    p.close()
    result = (output, timeoutExitCode)
  else:
    # The child is gone and its end of the pipe with it, so `readAll` drains what it
    # wrote and stops at EOF rather than blocking.
    let output = p.outputStream.readAll()
    let code = p.waitForExit()
    p.close()
    result = (output, code)

proc exec(cmd: string; showProgress = false) =
  if showProgress:
    let exitCode = execShellCmd(cmd)
    if exitCode != 0:
      quit "FAILURE " & cmd & "\n"
  else:
    let (s, exitCode) = execCmdEx(cmd)
    if exitCode != 0:
      quit "FAILURE " & cmd & "\n" & s

proc execExpectFailure(cmd: string; expectedSubstr = "") =
  let (s, exitCode) = execCmdEx(cmd)
  if exitCode == 0:
    quit "EXPECTED FAILURE " & cmd & "\n"
  if expectedSubstr.len > 0 and not s.contains(expectedSubstr):
    quit "UNEXPECTED OUTPUT " & cmd & "\nExpected to contain: " & expectedSubstr & "\nGot:\n" & s

proc execRun(exe: string) =
  ## `exec` for a produced test binary — same "exit 0 or die", but hang-proof. Takes the
  ## executable's PATH, not a shell line: `runProgram` spawns it directly.
  let (s, exitCode) = runProgram(exe)
  if exitCode == timeoutExitCode:
    quit "FAILURE (TIMEOUT after " & $(runTimeoutMs div 1000) & "s) " & exe & "\n"
  if exitCode != 0:
    quit "FAILURE " & exe & "\n" & s

proc execExpectOutput(exe: string; expected: string) =
  let (s, exitCode) = runProgram(exe)
  if exitCode == timeoutExitCode:
    quit "FAILURE (TIMEOUT after " & $(runTimeoutMs div 1000) & "s) " & exe & "\n"
  if exitCode != 0:
    quit "FAILURE " & exe & "\n" & s
  if s != expected:
    quit "UNEXPECTED OUTPUT " & exe & "\nExpected:\n" & expected & "\nGot:\n" & s

const arkhamKnownUnsupported: seq[string] =
  # Both backends now route the whole corpus through the value-core pure-emit path:
  # register-pressure totality for deep right-nested expression trees (the Sethi–Ullman
  # reorder in allocBin/allocFBin, plus the produce-into-memory spill bridge) and the
  # runtime `(aconstr …)`/`(oconstr …)` constructor as a direct call argument are both
  # handled on x86-64 AND AArch64. No quarantine remains.
  @["eh_onerr",   # `(onerr ACTION FN ARGS…)` is the flag model's checked call:
                  # the web back end (wasm + JS) lowers it; arkham x64n has no
                  # `onerr` in genStmt2 and asserts. The fixture exists to pin the
                  # JS/wasm pair, not to promise native code for a shape hexer no
                  # longer emits either.
    ]

const arkhamStagedVec: seq[string] =
  # Staged exactly like the risc backend's AdvSIMD block (`when declared(FldrqOp)`):
  # these fixtures declare `{.instruction: "fldrq".}`-family rows, which resolve
  # through the shared `nimony/src/lib/intrinsics` table. Against a nimony
  # checkout whose table lacks the vector rows (CI pins nimony's default
  # branch), arkham compiles with the vec path inert and the fixture cannot
  # even NAME its instructions — so every pass skips it here, and it un-skips
  # by itself the moment the rows land. No edit needed then, same as the guard.
  when declared(intrinsics.FldrqOp): @[]
  else: @["a64_vec_instr"]

# Tests that cannot run on ANY AArch64 target, whichever OS hosts it: the Linux
# `linux_arm64` qemu pass and the macOS native pass both skip these. Keep the two
# reasons apart — a stem belongs here when the FIXTURE is x86-64-specific, and in
# `arkhamDarwinUnsupported` when the fixture is fine but the OS differs.
const arkhamA64Unsupported: seq[string] = @[
  # x86-64 target-pinned instructions (`{.instruction: "bsf".}` and friends). Being
  # unavailable on a64 is the POINT — the row's `targets` column says so and the
  # backend errors at the call site naming the target, exactly as C does. The
  # portable counterparts are covered by `intrinsics`, which runs on both.
  "intrinsics_x64",
  # `{.assembler.}` transliteration. Its `{.register: "rdi".}` pins name x86-64
  # registers, so there is no target-neutral reading of the body — that is the
  # mode's premise ("no fallbacks", doc/intrinsics.md §8), not a gap. The AArch64
  # version is the different `when` branch the user writes, and it exists:
  # `assembler_a64`, with `x0`/`x9`/`x19` in it.
  "assembler_x64", "assembler_calls_x64", "naked_noreturn_x64",
  # More vectors live than there are registers: the SSE rows and their AVX2 twins
  # read a spilled operand from its slot, the AdvSIMD rows cannot yet.
  "x64_vec128_spill", "x64_vec256_spill",
  # `{.naked.}` — the same story as `assembler_x64` (it may only accompany it),
  # plus the `TraceTable` row, whose `targets` is x86-64 alone until the AArch64
  # stack walk exists. The table itself IS emitted on every target; what is
  # missing is the walk that reads it (`lib/std/stacktraces`).
  "naked_stacktrace_x64",
  # Six by-ref array params exhaust x86-64's FIVE callee-saved registers, so the
  # sixth pointer spills to a `StackPtr` slot — the shape this fixture exists to
  # pin (`genAconstr` must store through that pointer, not over the slot).
  # AAPCS64 has TEN, so every pointer stays `InReg` and the same source reaches a
  # DIFFERENT, still-open a64 gap: `genStore` serves an aggregate destination only
  # for `NamedStack`/`StackPtr`/`Glob`/`Tvar`, and an `InReg` by-ref pointer's home
  # carries an 8-byte pointer slot (`effSlot`, planner) rather than
  # `AMem` — so the location cannot say "this register addresses an aggregate" and
  # the aconstr falls through to `emitValue`'s scalar arm. Closing it means giving
  # that home its pointee type, as `StackPtr` already does, NOT re-deriving the fact
  # from `varType` at the use site (the "two answers to one question" shape the
  # `spilledByRefPtr` predicate was retired for). The a64 `genAconstr` StackPtr arm
  # is in place and mirrors x86-64; it is what this gap currently keeps unreachable.
  "aconstr_byref_spilled",
  # `(onerr ACTION FN ARGS…)` — the flag model's checked call. Not an a64 gap: NO
  # arkham backend (x64, a64, cortex) lowers `onerr`, and its absence is fine because
  # neither `hexer` nor the `eraiser` emits it into Leng any more — the `onerr` in the
  # corpus pins the web back end's handling (wasm + JS), which carries it for
  # hand-written fixtures. See `arkhamKnownUnsupported`.
  "eh_onerr",
  # `bintrin` also exercises the C `__builtin_ctz` path, which the AArch64
  # backend refuses until the ctz builtin lowering lands. Its portable
  # `Popcount` rows have their own fixture below.
  "bintrin",
] & (if popcountA64: @[] else: @["popcount_intrinsic"])

proc hostHasAvx2(): bool =
  ## Can this host run the 256-bit rows (`x64_vec256_spill`)? An emulated x86-64
  ## is taken at its word: qemu has implemented AVX2 and FMA since 7.2.
  when defined(linux) and defined(amd64):
    let info = readFile("/proc/cpuinfo")
    result = " avx2" in info and " fma" in info
  else:
    result = true

let arkhamX64Unsupported: seq[string] = (if hostHasAvx2(): @[] else: @["x64_vec256_spill"]) & @[
  # The mirror of `arkhamA64Unsupported`: a fixture whose `{.register: "…".}`
  # pins name ARM registers has no x86-64 reading either, and the native pass
  # targets x86-64 everywhere except macOS (where it targets arm64 and this
  # fixture is exactly what should run). Two lists, one rule — an `.assembler`
  # body belongs to the target it names.
  "assembler_a64",
]

const arkhamDarwinUnsupported: seq[string] =
  # The hand-written Leng fixture bakes in a Linux flag constant that has a
  # different numeric value on macOS, so the call genuinely fails on Darwin.
  # x86-64-only fixtures do NOT go here — they go in `arkhamA64Unsupported`,
  # which the macOS pass also honours (it targets arm64, see `arch` below).
  @[
    # `mmap_anon` passes `flags = 34` (MAP_PRIVATE | MAP_ANONYMOUS where
    # MAP_ANONYMOUS == 0x20 on Linux). On macOS MAP_ANON == 0x1000, so 34 is
    # MAP_PRIVATE plus an unsupported bit and mmap returns MAP_FAILED.
    "mmap_anon",
    # Positioned transfers use Linux O_TMPFILE | O_RDWR (4259842) with mode
    # 0600 (384); /tmp must support O_TMPFILE (tmpfs/ext4 do). The anonymous
    # sparse file checks offsets above 4 GiB, EOF, unchanged cursor, and raw
    # -EBADF/-EINVAL results, not Darwin libc semantics.
    "positioned_file",
    # `futex` is a Linux syscall lowered to a raw kernel trap (svc/syscall); macOS has
    # no `futex` symbol, so it's Linux-only here. The Darwin equivalent is exercised by
    # `ulock_wake` (just as `std/private/syslocks` selects `futex` vs `__ulock_wake`
    # with a `when defined(linux)`/`elif defined(osx)` split). Mirror it: this pair is
    # one logical test, each half skipped on the platform it doesn't target.
    "futex_wake",
  ]

const arkhamOsxOnly: seq[string] =
  # The Darwin counterpart of the Linux-only `futex_wake` (see arkhamDarwinUnsupported):
  # `ulock_wake` calls `__ulock_wake`, the real libSystem symbol `syslocks` uses on
  # macOS. It links only against libSystem, so it's skipped on Linux (native x64 and
  # the linux_arm64 qemu path), where the symbol doesn't exist.
  @["ulock_wake",
    # A `{.varargs.}` libSystem call (`snprintf`): the fixed parameters go through
    # the extern's signature, the variadic tail down Apple's stack-passed path.
    # Linux assembles it (`arkhamDarwinAssembleTests`); only macOS can run it.
    # `darwin_varargs_many` is the same with a tail past every argument register:
    # doubles, integers, a ≤16B struct by value and a larger one by reference.
    "darwin_varargs", "darwin_varargs_many"]

const arkhamRejections: seq[(string, string)] = @[
  # Arkham owns the `{.assembler.}` rules outright — nimony's sem only forwards
  # the pragmas — so its REJECTIONS need regression coverage as much as its code
  # generation does. Each fixture is a hand-written Leng module that must not
  # compile, paired with the part of the message that says why. See
  # `doc/intrinsics.md` §6 and §8.
  ("err_flag_value", "is a flag, not a value"),
  ("err_flag_outside_asm", "only legal inside an `{.assembler.}` proc"),
  ("err_nonflag_cond", "condition must be a flag intrinsic"),
  ("err_unannotated_local", "declares every location"),
  ("err_wrong_param_reg", "is passed in rdi by the C ABI, but is pinned to rsi"),
  ("err_inout_value", "writes through its first operand and returns nothing"),
  ("err_inout_dest", "must be a `var` argument naming a local"),
  # Not an `{.assembler.}` rule but the same duty: arithmetic on a POINTER is not a
  # Leng form, whichever pointer it is. `(add (ptr T) …)` used to be made to assemble
  # by rebinding the destination to `(i 64)` for the instruction and back after — i.e.
  # by picking a raw-byte reading of `+` that lengc's C backend (which emits scaled C
  # pointer arithmetic for the same node) does not share. `(aptr T)` was admitted for
  # a while longer on the theory that its element stride made the arithmetic
  # well-defined; it does not — the stride says what one element is, not whether `+ 8`
  # meant eight of them. Offsetting an array pointer is `(at …)`/`(pat …)`.
  ("err_ptr_arith", "arithmetic result type is a pointer (ptr)"),
  ("err_aptr_arith", "arithmetic result type is a pointer (aptr)"),
  # No scalar conversion yields a vector: `movsd` and `cvtss2sd` write one lane.
  ("err_vec_conv_width", "a SIMD vector converts only from a vector of the same width"),
  # `{.naked.}` is a promise about SP, and each of these three breaks it in a way
  # that produces no diagnostic of its own: an allocated body would spill into a
  # frame that is not there, a `{.stack.}` local names a slot in that same frame,
  # and a callee-saved register whose `push` never happened hands the caller back
  # a destroyed value — corruption that surfaces arbitrarily far from the cause.
  ("err_naked_alone", "`{.naked.}` requires `{.assembler.}`"),
  ("err_naked_stack", "cannot declare a `{.stack.}` local"),
  ("err_naked_callee", "cannot use the callee-saved register(s) rbx"),
  # Flag liveness: a carry chain is data carried in CF, and an instruction
  # between definition and use that overwrites it breaks the arithmetic without
  # a trace. These are the two ways that happens.
  ("err_adc_no_carry", "reads CF, which is not defined here"),
  ("err_adc_after_mul", "the last instruction to set CF was `mul`, whose CF is not one"),
  # The fixed-register and encoding rules of the multi-word rows.
  ("err_mul_reg", "must be a local pinned to rax"),
  ("err_mem_to_mem", "a memory-to-memory move needs a scratch register"),
  ("err_cmov_imm", "`cmovz` takes no immediate"),
  # Calls, globals and rsp in `.assembler` bodies: what the body must already
  # have arranged, because `.assembler` schedules nothing for it.
  ("err_asm_call_arg", "argument 1 of an `.assembler` call is passed in rdi"),
  ("err_asm_call_result", "a call's result arrives in rax"),
  # A pin states where the ABI puts the parameter, and what precedes it decides
  # that: an object of two words takes two registers.
  ("err_asm_param_after_pair", "parameter `v` is passed in rdx by the C ABI, but is pinned to rsi"),
  ("err_asm_param_float", "parameter `f` is passed in a floating-point register"),
  ("err_asm_rsp_framed", "only a `{.naked.}` proc, which has no frame, may name it"),
  ("err_syscall_not_naked", "must be `{.assembler, naked.}`"),
  # A symbol means its VALUE in static data too: a global's address is written
  # `(addr g)`, never a bare `g` in a pointer-typed slot (no array decay).
  ("err_gvar_symbol_init", "the initializer of the global `p.0` is not a compile-time constant"),
]

const arkhamA64Rejections: seq[(string, string)] = @[
  # The AArch64 half of the assembler mode. NZCV is tracked exactly there (only
  # `cmp` and the `adds3`/`adcs3`/`subs3`/`sbcs3` rows write it), so a read with
  # no definition on every path is rejected — including after a loop, which is
  # reached by `break`s from anywhere in it.
  ("err_a64_adcs_no_carry", "`adcs3` reads C, which is not defined here"),
  ("err_a64_csel_after_loop", "`cselne` reads Z, which is not defined here"),
  # Arm is a load/store machine, and the encodings have limits worth naming.
  ("err_a64_mem_arith", "Arm arithmetic reads registers only"),
  ("err_a64_narrow_shl", "`shl` on a 32-bit local has no AArch64 two-address form"),
  ("err_a64_adds_imm", "`adds3` takes a 12-bit immediate"),
]

proc arkhamRejectionTests(arkham: string) =
  ## Every fixture above must fail, with the stated reason, on the target its
  ## register pins name: `arkhamRejections` as x86-64, `arkhamA64Rejections` as
  ## linux_arm64 (the other target refuses the pins before reaching the check).
  var passed = 0
  for (name, expected) in arkhamRejections:
    execExpectFailure(quoteShell(arkham) & " -a:x64 -o:" &
                      quoteShell("tests" / "native" / "arkham" / "nimcache" / (name & ".rej.nif")) &
                      " " & quoteShell("tests" / "native" / "arkham" / (name & ".c.nif")), expected)
    inc passed
  for (name, expected) in arkhamA64Rejections:
    execExpectFailure(quoteShell(arkham) & " -a:linux_arm64 -o:" &
                      quoteShell("tests" / "native" / "arkham" / "nimcache" / (name & ".rej.nif")) &
                      " " & quoteShell("tests" / "native" / "arkham" / (name & ".c.nif")), expected)
    inc passed
  echo passed, " / ", arkhamRejections.len + arkhamA64Rejections.len,
       " arkham rejection tests successful"
  # `--strict` (core/lengcheck.nim): Leng has no implicit integer conversion. The
  # sample passes an `i64` to an `(i 32)` parameter — accepted by default, as
  # lengc's C accepts it, and refused under `--strict`. Then every fixture here
  # must stay well-typed, so the switch keeps meaning something.
  let sample = "tests" / "native" / "arkham" / "strict_implicit_conv.c.nif"
  let sampleOut = quoteShell("tests" / "native" / "arkham" / "nimcache" / "strict_implicit_conv.asm.nif")
  exec quoteShell(arkham) & " -a:x64 -o:" & sampleOut & " " & quoteShell(sample)
  execExpectFailure(quoteShell(arkham) & " --strict -a:x64 -o:" & sampleOut & " " &
                    quoteShell(sample), "ill-typed Leng: `arg` wants a `i32` operand, got a `i64`")
  var swept = 0
  for f in walkFiles("tests" / "native" / "arkham" / "*.c.nif"):
    if f.extractFilename == "strict_implicit_conv.c.nif": continue
    let (s, _) = execCmdEx(quoteShell(arkham) & " --strict -a:x64 -o:" &
                           quoteShell("tests" / "native" / "arkham" / "nimcache" / "strict.asm.nif") &
                           " " & quoteShell(f))
    if s.contains("ill-typed Leng"):
      quit "FAILURE --strict: " & f & " is ill-typed Leng\n" & s
    inc swept
  echo "1 / 1 arkham --strict rejection tests successful; ", swept,
       " fixtures well-typed under --strict"

proc arkhamDebugInfoTests() =
  ## nifasm emits `.symtab` + `.eh_frame`, so a debugger can name and unwind
  ## frames in code that keeps NO frame pointer. Assert that end to end, through
  ## GDB itself: break in the innermost proc of a four-deep chain and demand the
  ## whole chain back, in order, by name.
  ##
  ## Worth an external tool in the harness because the two halves fail
  ## independently and quietly: wrong DWARF register numbers still produce a
  ## plausible-looking trace, and a prologue whose CFA states are not recorded
  ## unwinds correctly right up until the crash happens in a frame that has one.
  ## Only the debugger's own reader can tell us the tables mean what we think.
  if findExe("gdb").len == 0:
    echo "0 / 0 arkham debug-info tests (gdb not installed)"
    return
  let exe = "tests" / "native" / "arkham" / "nimcache" / "debuginfo_chain.out"
  if not fileExists(exe):
    quit "FAILURE arkham debug-info: " & exe & " was not built"
  let (s, _) = execCmdEx("gdb -batch -ex \"break leaf.0\" -ex run -ex bt " &
                         quoteShell(exe))
  # GDB prints one `#N 0x… in NAME ()` per frame; it renders `leaf.0` as `leaf`.
  var at = 0
  for want in ["in leaf ", "in middle ", "in outer ", "in main "]:
    let idx = s.find(want, at)
    if idx < 0:
      quit "FAILURE arkham debug-info: no `" & want & "` frame in the backtrace\n" & s
    at = idx
  if s.contains("?? ()"):
    quit "FAILURE arkham debug-info: unnamed frame in the backtrace\n" & s
  echo "1 / 1 arkham debug-info tests successful"

proc arkhamWinUnwindTests() =
  ## The Win64 half of the same story: `.pdata` + `.xdata`, checked by the ONLY
  ## authority that matters — the operating system's own unwinder.
  ##
  ## `tests/native/win_stacktrace.c.nif` calls `RtlCaptureStackBackTrace` from four
  ## frames down and exits with the number of frames the OS could walk. Wine
  ## implements that through `RtlVirtualUnwind`, which reads the exception
  ## directory, so the exit code IS the answer to "does our unwind info work".
  ## The `--no-debug-info` control run is what makes it a measurement rather
  ## than a hope: without `.pdata` every proc looks like a leaf and the walk
  ## stops at 1.
  if findExe("wine").len == 0:
    echo "0 / 0 arkham win64 unwind tests (wine not installed)"
    return
  let arkham = ("tests" / "native" / "bin" / "arkham").addFileExt(ExeExt)
  let nifasm = ("tests" / "native" / "bin" / "nifasm").addFileExt(ExeExt)
  let workDir = "tests" / "native" / "arkham" / "nimcache"
  let asmNif = workDir / "win_stacktrace.asm.nif"
  let exe = workDir / "win_stacktrace.exe"
  let bare = workDir / "win_stacktrace_nodbg.exe"
  exec quoteShell(arkham) & " -a:win_x64 -o:" & quoteShell(asmNif) & " " &
       quoteShell("tests" / "native" / "win_stacktrace.c.nif")
  exec quoteShell(nifasm) & " -o:" & quoteShell(exe) & " " & quoteShell(asmNif)
  exec quoteShell(nifasm) & " --no-debug-info -o:" & quoteShell(bare) & " " &
       quoteShell(asmNif)
  let (_, frames) = execCmdEx("wine " & quoteShell(exe) & " 2>/dev/null")
  let (_, bareFrames) = execCmdEx("wine " & quoteShell(bare) & " 2>/dev/null")
  if frames < 4:
    quit "FAILURE arkham win64 unwind: the OS walked only " & $frames &
         " frames of a four-deep stack — .pdata/.xdata is wrong or missing"
  if bareFrames >= frames:
    quit "FAILURE arkham win64 unwind: --no-debug-info walked " & $bareFrames &
         " frames too, so the " & $frames & " prove nothing"
  echo "1 / 1 arkham win64 unwind tests successful (", frames, " frames vs ",
       bareFrames, " without)"

proc arkhamWinTraceTableTests() =
  ## The runtime trace table (`doc/tracetable.md`) on the PE path, checked under
  ## Wine. Worth its own run because the table is written by each object writer
  ## SEPARATELY, after that writer's own layout passes: `writeElf` fills it after
  ## the jump shortener and the alignment pass have moved every proc, `writeExe`
  ## before either exists. A table whose offsets were computed against the wrong
  ## layout still has the right magic and the right count — it just names the
  ## wrong procs — so only running the walk catches it.
  ##
  ## `tests/native/win_tracetable.c.nif` is the ELF fixture `naked_stacktrace_x64` with
  ## `ExitProcess` in place of `exit`: a `{.naked.}` proc hands back its caller's
  ## frame, and the program exits with 1|2|4 for the three things that must hold
  ## — the table's magic, the return address lying below the table, and lying
  ## within a megabyte of it.
  if findExe("wine").len == 0:
    echo "0 / 0 arkham win64 trace-table tests (wine not installed)"
    return
  let arkham = ("tests" / "native" / "bin" / "arkham").addFileExt(ExeExt)
  let nifasm = ("tests" / "native" / "bin" / "nifasm").addFileExt(ExeExt)
  let workDir = "tests" / "native" / "arkham" / "nimcache"
  let asmNif = workDir / "win_tracetable.asm.nif"
  let exe = workDir / "win_tracetable.exe"
  exec quoteShell(arkham) & " -a:win_x64 -o:" & quoteShell(asmNif) & " " &
       quoteShell("tests" / "native" / "win_tracetable.c.nif")
  exec quoteShell(nifasm) & " -o:" & quoteShell(exe) & " " & quoteShell(asmNif)
  let (_, code) = execCmdEx("wine " & quoteShell(exe) & " 2>/dev/null")
  if code != 7:
    quit "FAILURE arkham win64 trace table: exit code " & $code &
         " (want 7 = magic|below-table|near-table)"
  echo "1 / 1 arkham win64 trace-table tests successful"

proc arkhamWinStdcallTests() =
  ## The OTHER Win64 boundary: a `{.stdcall.}` proc DEFINITION, which the OS calls
  ## INTO. `isForeignAbiProctype` had long marshalled a call OUT through a stdcall
  ## proctype the Windows way; the definition it points at was still generated with
  ## arkham's own SysV arrival registers, so a callback read its first argument
  ## from rdi while Windows had put it in rcx. Nothing diagnosed it — a proc
  ## definition and a proctype are different nodes, and only the latter was asked.
  ##
  ## `tests/native/win_stdcall_callback.c.nif` scores the two ways such a proc is reached
  ## and exits with the sum:
  ##   1 — called through a `stdcall` function POINTER from inside the image (the
  ##       call site already marshalled Win64; this half only says the two agree);
  ##   2 — called by the OS, as `CreateThread`'s start routine. This is the half
  ##       that cannot be faked: agreeing with ourselves would still crash here.
  ## Both increment through the pointer they are handed, so a wrong arrival
  ## register is a null write, not a wrong number.
  if findExe("wine").len == 0:
    echo "0 / 0 arkham win64 stdcall-callback tests (wine not installed)"
    return
  let arkham = ("tests" / "native" / "bin" / "arkham").addFileExt(ExeExt)
  let nifasm = ("tests" / "native" / "bin" / "nifasm").addFileExt(ExeExt)
  let workDir = "tests" / "native" / "arkham" / "nimcache"
  let asmNif = workDir / "win_stdcall_callback.asm.nif"
  let exe = workDir / "win_stdcall_callback.exe"
  exec quoteShell(arkham) & " -a:win_x64 -o:" & quoteShell(asmNif) & " " &
       quoteShell("tests" / "native" / "win_stdcall_callback.c.nif")
  exec quoteShell(nifasm) & " -o:" & quoteShell(exe) & " " & quoteShell(asmNif)
  let (_, code) = execCmdEx("wine " & quoteShell(exe) & " 2>/dev/null")
  if code != 3:
    quit "FAILURE arkham win64 stdcall callback: exit code " & $code &
         " (want 3 = fn-pointer call | OS thread callback)"
  echo "1 / 1 arkham win64 stdcall-callback tests successful"

proc arkhamBssZeroTailTests() =
  ## #277: a zero global costs nothing on disk. `bss_zero_tail` (in a folder of
  ## its own: a 1 MiB global fits no firmware target of the corpus) declares a 1 MiB
  ## zero arena BEFORE an initialized global; nifasm lays the zero globals out
  ## above the initialized ones and writes only up to the last initialized byte,
  ## so the image stays small on both ELF targets.
  let arkham = ("tests" / "native" / "bin" / "arkham").addFileExt(ExeExt)
  let nifasm = ("tests" / "native" / "bin" / "nifasm").addFileExt(ExeExt)
  let workDir = "tests" / "native" / "arkham" / "nimcache"
  createDir workDir
  var passed = 0
  for arch in ["x64", "linux_arm64"]:
    let asmNif = workDir / ("bss_zero_tail." & arch & ".asm.nif")
    let exe = workDir / ("bss_zero_tail." & arch & ".out")
    exec quoteShell(arkham) & " -a:" & arch & " -o:" & quoteShell(asmNif) & " " &
         quoteShell("tests" / "native" / "arkham" / "bss_zero_tail" / "bss_zero_tail.c.nif")
    exec quoteShell(nifasm) & " -o:" & quoteShell(exe) & " " & quoteShell(asmNif)
    # Check the segments even on a 4 KiB host. On a 16 or 64 KiB Linux/arm64
    # kernel a 4 KiB boundary can put writable data on the entry point's page.
    let page = if arch == "linux_arm64": 65536'u64 else: 4096'u64
    let image = newFileStream(exe, fmRead)
    var header: Elf64_Ehdr
    image.read(header)
    image.setPosition(int(header.e_phoff))
    var sawData = false
    for i in 0 ..< int(header.e_phnum):
      var ph: Elf64_Phdr
      image.read(ph)
      if ph.p_align != page or ph.p_offset mod page != 0 or ph.p_vaddr mod page != 0:
        quit "FAILURE arkham ELF (" & arch & "): misaligned segment " & $i
      if (ph.p_flags and PF_W) != 0:
        # Only the initialized global goes to disk. Segment padding can itself
        # exceed 64 KiB, so measure the data directly.
        if ph.p_filesz != 8 or ph.p_memsz < 1024 * 1024 + 8:
          quit "FAILURE arkham bss zero tail (" & arch & "): unexpected data sizes"
        sawData = true
    image.close()
    if not sawData: quit "FAILURE arkham ELF (" & arch & "): missing data segment"
    when defined(linux) and (defined(amd64) or defined(arm64)):
      if arch == (when defined(arm64): "linux_arm64" else: "x64"):
        let (po, pc) = runProgram(exe)
        if pc != 43:
          quit "FAILURE arkham bss zero tail: exit code 43 expected, got " & $pc & "\n" & po
    inc passed
  echo passed, " / 2 arkham bss zero-tail tests successful"

proc arkhamFreestandingTests() =
  ## The `elf_x64` target: a static ELF for a kernel nifasm knows nothing about
  ## (nimony `--os:PATH`). The program's OS module supplies the kernel's part:
  ## `nimOsStart(tls)` makes the thread-local block the FS base, `nimOsExit`
  ## ends the program with main's result. The fixture's module does both with
  ## Linux's own calls (`arch_prctl`, `exit_group`), so the image runs here —
  ## loaded at `--image-base:` 1 TiB, far from Linux's usual 0x400000 — and
  ## its exit code, a thread-local's value, says FS was set. An `importc` is
  ## refused: there is no libc to bind it to.
  let arkham = ("tests" / "native" / "bin" / "arkham").addFileExt(ExeExt)
  let nifasm = ("tests" / "native" / "bin" / "nifasm").addFileExt(ExeExt)
  let workDir = "tests" / "native" / "arkham" / "nimcache"
  createDir workDir
  let dir = "tests" / "native" / "arkham" / "freestanding"
  let asmNif = workDir / "freestanding_entry.asm.nif"
  let exe = workDir / "freestanding_entry.out"
  exec quoteShell(arkham) & " -a:elf_x64 -o:" & quoteShell(asmNif) & " " &
       quoteShell(dir / "freestanding_entry.c.nif")
  exec quoteShell(nifasm) & " --image-base:0x10000000000 -o:" & quoteShell(exe) & " " &
       quoteShell(asmNif)
  var passed = 0
  let img = readFile(exe)
  var entry = 0'u64
  for i in countdown(31, 24): entry = (entry shl 8) or uint64(ord(img[i]))
  if entry < 0x0000_0100_0000_0000'u64:
    quit "FAILURE arkham freestanding: entry " & toHex(entry) & " is not above --image-base"
  when defined(linux) and defined(amd64):
    let (po, pc) = runProgram(exe)
    if pc != 8:
      quit "FAILURE arkham freestanding: exit code 8 expected, got " & $pc & "\n" & po
  inc passed
  let (eo, ec) = execCmdEx(quoteShell(arkham) & " -a:elf_x64 -o:" &
    quoteShell(workDir / "err_freestanding_importc.asm.nif") & " " &
    quoteShell(dir / "err_freestanding_importc.c.nif"))
  if ec == 0 or not eo.contains("a freestanding program has nothing to bind it to"):
    quit "FAILURE arkham freestanding: an importc was not refused\n" & eo
  inc passed
  echo passed, " / 2 arkham freestanding tests successful"

proc arkhamWinTlsTests() =
  ## `{.threadvar.}` on win_x64. It used to be collected as an ORDINARY GLOBAL —
  ## written down as a deliberate choice, on the premise that "the PE image is
  ## single-threaded (the native backend spawns no threads)". `std/rawthreads`
  ## calls `CreateThread`, so what the demotion really did was give every thread
  ## ONE shared copy of every thread-local, silently: `threadpool.threadIdx`, the
  ## current exception, and `system/memory.allocator` — one unlocked heap region
  ## for all threads.
  ##
  ## `tests/native/win_tls.c.nif` scores three things and exits with the sum:
  ##   1,2 — each of two threads writes its own value, spins long enough that the
  ##         other has certainly written too, and reads it back;
  ##   4   — the MAIN thread's value still stands after both have run. This one is
  ##         not a race: with one shared cell a worker's write always clobbers it.
  ## Pre-fix this scored 2 (one thread happened to run last); it wants 7.
  if findExe("wine").len == 0:
    echo "0 / 0 arkham win64 thread-local tests (wine not installed)"
    return
  let arkham = ("tests" / "native" / "bin" / "arkham").addFileExt(ExeExt)
  let nifasm = ("tests" / "native" / "bin" / "nifasm").addFileExt(ExeExt)
  let workDir = "tests" / "native" / "arkham" / "nimcache"
  let asmNif = workDir / "win_tls.asm.nif"
  let exe = workDir / "win_tls.exe"
  exec quoteShell(arkham) & " -a:win_x64 -o:" & quoteShell(asmNif) & " " &
       quoteShell("tests" / "native" / "win_tls.c.nif")
  exec quoteShell(nifasm) & " -o:" & quoteShell(exe) & " " & quoteShell(asmNif)
  let (_, code) = execCmdEx("wine " & quoteShell(exe) & " 2>/dev/null")
  if code != 7:
    quit "FAILURE arkham win64 thread-locals: exit code " & $code &
         " (want 7 = threadA | threadB | main survived)"
  echo "1 / 1 arkham win64 thread-local tests successful"

proc arkhamWinAbiTests() =
  ## The Win64 argument and result boundary, in both directions, against code
  ## arkham did not write.
  ##
  ##   `win_extern_abi`  — msvcrt's `pow` and `div`, ucrtbase's `lldiv`: double
  ##                       arguments and result, an 8-byte struct in rax and a
  ##                       16-byte one through the hidden pointer in rcx (want 31).
  ##   `win_stdcall_abi` — `stdcall` definitions called through `stdcall` pointers:
  ##                       positional floats, structs by value / by reference / at
  ##                       odd sizes, stack parameters, float and struct results
  ##                       (want 15). Both ends are arkham's here; the next two
  ##                       are what makes it a statement about Windows.
  ##   `win_c_abi`       — the same signatures against gcc (`win_abitest.c`): arkham
  ##                       calling C (bits 0–3), C calling arkham's callbacks (bits
  ##                       4–7), and xmm6/xmm11/xmm15 surviving a callback, which
  ##                       Win64 makes callee-saved and SysV does not (want 255).
  ##   `win_va`          — a variadic C function reading doubles and integers with
  ##                       `va_arg`, a double in a register position included (27).
  if findExe("wine").len == 0:
    echo "0 / 0 arkham win64 ABI tests (wine not installed)"
    return
  let arkham = ("tests" / "native" / "bin" / "arkham").addFileExt(ExeExt)
  let nifasm = ("tests" / "native" / "bin" / "nifasm").addFileExt(ExeExt)
  let workDir = "tests" / "native" / "arkham" / "nimcache"
  createDir workDir
  # A crashed image would otherwise wait in winedbg until the timeout.
  putEnv("WINEDLLOVERRIDES", "winedbg.exe=d")
  var total, passed = 0
  proc run(name: string; want: int; total, passed: var int) =
    inc total
    let asmNif = workDir / (name & ".asm.nif")
    let exe = workDir / (name & ".exe")
    exec quoteShell(arkham) & " -a:win_x64 -o:" & quoteShell(asmNif) & " " &
         quoteShell("tests" / "native" / (name & ".c.nif"))
    exec quoteShell(nifasm) & " -o:" & quoteShell(exe) & " " & quoteShell(asmNif)
    let (_, code) = runProgram(findExe("wine"), [exe])
    if code != want:
      quit "FAILURE arkham win64 ABI " & name & ": exit code " & $code & " (want " &
           $want & " — see `arkhamWinAbiTests` for what each bit is)"
    inc passed
  run("win_extern_abi", 31, total, passed)
  run("win_stdcall_abi", 15, total, passed)
  let mingw = findExe("x86_64-w64-mingw32-gcc")
  if mingw.len == 0:
    echo "x86_64-w64-mingw32-gcc not found - skipping the win64 C cross-check " &
         "(install: sudo apt-get install gcc-mingw-w64-x86-64)"
  else:
    exec quoteShell(mingw) & " -O1 -shared -o " & quoteShell(workDir / "win_abitest.dll") &
         " " & quoteShell("tests" / "native" / "win_abitest.c")
    run("win_c_abi", 255, total, passed)
    run("win_va", 27, total, passed)
  delEnv("WINEDLLOVERRIDES")
  echo passed, " / ", total, " arkham win64 ABI tests successful"

proc arkhamWinTvarFieldTests() =
  ## Reading a FIELD of a thread-local aggregate on win_x64 — the half of `{.threadvar.}`
  ## `win_tls` does not reach, and it scores 7 whether or not this works.
  ##
  ## Unlike the ELF arm, the PE block walk (`gload`/`shl`/`add`/`mov`/`lea`) is integer
  ## arithmetic, so `emTvarAddr` has to retype the register it stages through. It used to
  ## leave it retyped, and the register the caller handed in is usually one the allocator
  ## already typed for the value it will HOLD. So the field load landed in a name still
  ## declared `(i 64)`, and nifasm — which type-checks operands — refused the first use
  ## that cared:
  ##     (cmp `tmp3.0 (nil))   Operation 'cmp' requires compatible types, got (i 64) and nil
  ## `tests/native/win_tvar_field.c.nif` is that shape at its smallest: a thread-local
  ## `{data: ptr, len: int}`, its `data` read into a local, compared against `nil`, and
  ## dereferenced. It exits 41 (the pointee) when the binding survives the walk, and does
  ## not ASSEMBLE at all when it does not — which is how the real one presented, in
  ## `std/cmdline.paramStr` (`ownArgv {.threadvar.}: seq[string]`), taking every
  ## `nimony n -d:release` build on Windows down with it.
  if findExe("wine").len == 0:
    echo "0 / 0 arkham win64 thread-local field tests (wine not installed)"
    return
  let arkham = ("tests" / "native" / "bin" / "arkham").addFileExt(ExeExt)
  let nifasm = ("tests" / "native" / "bin" / "nifasm").addFileExt(ExeExt)
  let workDir = "tests" / "native" / "arkham" / "nimcache"
  let asmNif = workDir / "win_tvar_field.asm.nif"
  let exe = workDir / "win_tvar_field.exe"
  exec quoteShell(arkham) & " -a:win_x64 -o:" & quoteShell(asmNif) & " " &
       quoteShell("tests" / "native" / "win_tvar_field.c.nif")
  exec quoteShell(nifasm) & " -o:" & quoteShell(exe) & " " & quoteShell(asmNif)
  let (_, code) = execCmdEx("wine " & quoteShell(exe) & " 2>/dev/null")
  if code != 41:
    quit "FAILURE arkham win64 thread-local field: exit code " & $code &
         " (want 41 = tv.data survived the block walk and derefed)"
  echo "1 / 1 arkham win64 thread-local field tests successful"

proc crtTests(label, arch, linker, linkFlags, runner: string;
              fixtures: openArray[(string, int)]) =
  ## `arkham --crt`, `nifasm --emit-obj`, then `linker` as the system linker;
  ## each `tests/native/<name>.c.nif` must exit with its code. `runner` prefixes the
  ## executable (`wine` for win_x64 off Windows).
  let arkham = ("tests" / "native" / "bin" / "arkham").addFileExt(ExeExt)
  let nifasm = ("tests" / "native" / "bin" / "nifasm").addFileExt(ExeExt)
  let workDir = "tests" / "native" / "arkham" / "nimcache"
  createDir workDir
  var total, passed = 0
  for (name, want) in fixtures:
    inc total
    let asmNif = workDir / (name & ".crt.asm.nif")
    let obj = workDir / (name & ".crt.o")
    let exe = workDir / (name & ".crt.exe")
    exec quoteShell(arkham) & " -a:" & arch & " --crt -o:" & quoteShell(asmNif) & " " &
         quoteShell("tests" / "native" / (name & ".c.nif"))
    exec quoteShell(nifasm) & " --emit-obj -o:" & quoteShell(obj) & " " & quoteShell(asmNif)
    exec quoteShell(linker) & linkFlags & " -o " & quoteShell(exe) & " " & quoteShell(obj)
    let (_, code) = if runner.len > 0: runProgram(runner, [exe]) else: runProgram(exe)
    if code != want:
      quit "FAILURE arkham " & label & " crt " & name & ": exit code " & $code &
           " (want " & $want & ")"
    inc passed
  echo passed, " / ", total, " arkham ", label, " crt tests successful"

proc arkhamWinCrtTests() =
  ## win_x64 linked with the C runtime: `arkham --crt`, `nifasm --emit-obj` (a COFF
  ## object), then MinGW's gcc as the system linker — the Windows twin of Linux's
  ## `nimony n -d:useLibc`.
  ##
  ## `tests/native/win_crt.c.nif` calls libc with NO `dynlib` (a direct call the linker
  ## binds through msvcrt's import library, `snprintf` variadic with a double),
  ## reads argc/argv as the crt passes them to `main` (the Win64 → arkham stub),
  ## and writes a thread-local that lives in the crt's TLS template. It returns
  ## 1|2 (snprintf's length and text) | 4 (argc) | 8 (argv[0]) + 16 (the tvar) = 31.
  ## `win_tls` is linked the same way: its two threads are what checks the tvar
  ## offset is right on every thread, not just the one that ran `main`.
  let gcc = when defined(windows): findExe("gcc") else: findExe("x86_64-w64-mingw32-gcc")
  if gcc.len == 0:
    echo "0 / 0 arkham win64 crt tests (no MinGW gcc)"
    return
  let runner = when defined(windows): "" else: findExe("wine")
  when not defined(windows):
    if runner.len == 0:
      echo "0 / 0 arkham win64 crt tests (wine not installed)"
      return
  crtTests("win64", "win_x64", gcc, "", runner,
           [("win_crt", 31), ("win_tls", 7), ("win_tvar_field", 41)])

proc buildToolchain() =
  ## `bin/arkham` and `bin/nifasm`, built ONCE and BEFORE anything that runs them.
  ##
  ## They used to be built inside `arkhamTests`, which is two mistakes at once:
  ## that proc runs AFTER every Cortex-M suite, and it is `when`-gated to the two
  ## hosts whose output actually executes. So on a clean checkout the Cortex-M
  ## suites found no binaries — the qemu-gated ones skipped and said nothing,
  ## `cortexMInterruptTests` is a COMPILE-time rejection and rightly does not
  ## skip, and it failed with `bin/arkham: not found`.
  ##
  ## It never showed in a developer's tree, where both binaries are always lying
  ## around from the last manual build. That is exactly the class of thing CI is
  ## for, and the fix is to stop having a build be a side effect of a test.
  exec "nim c --hints:off -o:tests/native/bin/arkham src/arkham/arkham.nim"
  exec "nim c --hints:off -o:tests/native/bin/nifasm src/nifasm/nifasm.nim"
  # `bin/jorogumo` — the web back end, both renderers in one tool — for the
  # same reason, and for one more: `src/web` compiles against arkham's `core/`
  # program model without living under it, so a rename or a signature change in
  # `core/` breaks it and NOTHING ELSE in this repo notices. That is not
  # hypothetical — it is how the wasm backend arrived: a merge left
  # `typeToSlot` calls passing an argument its callee no longer took, and the
  # backend simply did not compile.
  exec "nim c --hints:off -o:tests/native/bin/jorogumo src/jorogumo/jorogumo.nim"
  exec "nim c --hints:off -o:tests/native/bin/ghast src/ghast/ghast.nim"

proc ghastTests() =
  ## ghast (Leng -> SPIR-V): a proc with a parameter and a local, and a kernel
  ## with a buffer parameter.
  let spv = "tests" / "native" / "bin" / "ghast_param.spv"
  exec quoteShell(("tests" / "native" / "bin" / "ghast").addFileExt(ExeExt)) & " " &
       quoteShell("tests" / "native" / "ghast_param.c.nif") & " " & quoteShell(spv)
  let text = readFile(spv)
  doAssert "%x = OpFunctionParameter %int32" in text
  doAssert "%buf = OpVariable" in text

proc requiredExe(name, what: string): string =
  ## `findExe` for a runner a suite needs, with one extra job.
  ##
  ## Missing, the suite SKIPS — the right answer on a developer machine that has
  ## no emulator for some target, and exactly the wrong one in CI, where a skipped
  ## suite reports success and the coverage is simply gone. That is not
  ## hypothetical: before this existed, the workflow installed `qemu-system-arm`
  ## and nothing else, so every RV32 suite, all 219 `linux_arm64` run tests and the
  ## a64 stress pass skipped on every push, and the run was green.
  ##
  ## `NIFASM_REQUIRE_QEMU=1` turns every such skip into a failure. CI sets it, so a
  ## package rename — `qemu-system-misc` became `qemu-system-riscv` between Ubuntu
  ## releases — breaks the build instead of quietly emptying it.
  result = findExe(name)
  if result.len == 0 and getEnv("NIFASM_REQUIRE_QEMU") == "1":
    quit "FAILURE: `" & name & "` not found and NIFASM_REQUIRE_QEMU=1, so " &
         what & " would be SKIPPED. A skipped suite reports success — that is " &
         "what this guard exists to prevent. Install it, or unset the variable " &
         "to accept the gap."

const webUnsupported: seq[string] = @[
  # Fixtures the web back end is EXPECTED to refuse — on both targets, since
  # they share one code generator — checked as refusals so that the pass over
  # the rest can be an unconditional "must succeed".
  #
  # 1. Target-pinned `(instr …)` rows, `{.assembler.}` and `{.naked.}` procs.
  #    The web targets have no flags, no register ties and no named machine
  #    instructions, so these cannot lower — and the back end says so by name
  #    rather than emitting something plausible.
  "a64_vec_instr", "vec128_conv", "x64_vec128_spill", "x64_vec256_spill", "assembler_a64", "assembler_x64", "assembler_calls_x64", "naked_noreturn_x64", "atomic2",
  "err_flag_outside_asm", "err_flag_value", "err_inout_dest", "err_inout_value",
  "err_naked_alone", "err_naked_callee", "err_naked_stack", "err_nonflag_cond",
  "err_unannotated_local", "err_wrong_param_reg",
  "err_adc_no_carry", "err_adc_after_mul", "err_mul_reg", "err_mem_to_mem",
  "err_cmov_imm",
  "err_a64_adcs_no_carry", "err_a64_csel_after_loop", "err_a64_mem_arith",
  "err_a64_narrow_shl", "err_a64_adds_imm",
  "intrinsic_inplace", "intrinsics", "intrinsics_x64", "naked_stacktrace_x64",
  "volatile_access", "volatile_load_spilled",
  # 2. Pointer arithmetic, refused by arkham's own rule (`checkArithResultType`).
  "err_aptr_arith", "err_ptr_arith",
  # 2b. A bare variable as a global's initializer: its value is not static data.
  "err_gvar_symbol_init",
  # 3. Not whole programs. The `mod_*` fixtures are foreign helper MODULES that
  #    other fixtures import; they declare no `exportc "main"`, and the back end
  #    is whole-program — it starts from an entry proc or has nothing to do.
  "mod_clinkage", "mod_glib", "mod_vtab", "mod_xlib",
  # 4. Bodyless C externs with no host to bind them outside host-imports mode:
  #    `ulock` is a Darwin syscall wrapper, the other two libSystem varargs.
  "ulock_wake", "darwin_varargs", "darwin_varargs_many",
]

const webRunDivergent: seq[string] = @[
  # Fixtures that generate but whose RUN disagrees with the native oracle.
  # Each is a named divergence, not a tolerance.
  "futex_wake",       # a futex/mmap program cannot be served by a web host:
  "mmap_anon",        # the syscall is a loud trap (`unreachable`), by design
  "positioned_file",  # raw Linux file syscalls have no web host implementation
  "scope_slot_reuse", # reads a dead scope's slot — the answer 7 is arkham's
                      # stack layout, not a language guarantee
  "emptyaconstr_big", # 2.4 MB array LOCALS: past the 1 MB web shadow stack
                      # (`ShadowStackSize`) — a frame limit, not a codegen one
]

proc webTests() =
  ## The web back end — ONE code generator (`src/web/codegen.nim`) and one
  ## tool, `jorogumo w` rendering wasm32 and `jorogumo j` JavaScript — over the
  ## same hand-written Leng corpus arkham runs, plus the unit tests of
  ## `src/web`.
  ##
  ## Every fixture not in `webUnsupported` must produce a module on BOTH
  ## targets (and the listed ones must be refused by both). With node on
  ## PATH, each module then RUNS and must agree with the native oracle's
  ## `.exitcode`/`.output`, bar `webRunDivergent`: the two renderers print one
  ## tree, and the run is what proves they print it the same way.
  let node = requiredExe("node", "the web back end's run checks")
  # `showProgress`, so the unit tests' summary lines — which say whether the
  # engine-judged blocks ran or were skipped for want of node — reach the log.
  exec("nim c -r --hints:off src/web/twasmenc.nim", showProgress = true)
  exec("nim c -r --hints:off src/web/tjsrender.nim", showProgress = true)
  exec("nim c -r --hints:off src/web/tcodegen.nim", showProgress = true)

  let jorogumo = ("tests" / "native" / "bin" / "jorogumo").addFileExt(ExeExt)
  let tools = [("wasm", quoteShell(jorogumo) & " w"),
               ("js", quoteShell(jorogumo) & " j")]
  let runner = "src" / "web" / "run_wasm.js"
  let workDir = "tests" / "native" / "arkham" / "nimcache"
  createDir workDir
  const WasmMagic = "\x00asm\x01\x00\x00\x00"
  var emitted = 0
  var ran = 0
  var refused = 0
  var total = 0
  for file in walkFiles("tests" / "native" / "arkham" / "*.c.nif"):
    let stem = file.extractFilename.changeFileExt("").changeFileExt("")
    inc total
    for (target, tool) in tools:
      let outFile = workDir / (stem & "." & target)
      removeFile outFile
      let (o, code) = execCmdEx(tool & " -o:" & quoteShell(outFile) &
                                " " & quoteShell(file))
      if stem in webUnsupported:
        if code == 0:
          quit "FAILURE web (" & target & "): " & file & " is listed in " &
               "`webUnsupported` but now compiles. Delete the entry — the list " &
               "is there to keep the pass unconditional, not to hide progress."
        inc refused
        continue
      if code != 0:
        quit "FAILURE web (" & target & " codegen) " & file & "\n" & o
      if not fileExists(outFile):
        quit "FAILURE web (" & target & "): " & file & " exited 0 but wrote nothing"
      if target == "wasm":
        let bytes = readFile(outFile)
        if bytes.len < 8 or bytes[0 ..< 8] != WasmMagic:
          quit "FAILURE web (wasm): " & file & " produced no wasm magic/version header"
      inc emitted
      if node.len > 0 and stem notin webRunDivergent:
        let cmd = if target == "wasm": quoteShell(node) & " " & quoteShell(runner) &
                                        " " & quoteShell(outFile)
                  else: quoteShell(node) & " " & quoteShell(outFile)
        let (po, pc) = execCmdEx(cmd, options = {})
        let stemPath = file[0 ..< file.len - ".c.nif".len]
        let expCode = if fileExists(stemPath & ".exitcode"):
                        parseInt(readFile(stemPath & ".exitcode").strip) else: 0
        let expOut = if fileExists(stemPath & ".output"):
                       readFile(stemPath & ".output").strip else: ""
        # `.exitcode` is the POSIX status: the low 8 bits of what the program
        # passed to exit (`exit(3700)` records 116). Windows reports all 32
        # bits, so compare the part every host reports.
        if (pc and 0xFF) != expCode:
          quit "FAILURE web (" & target & " run) exitcode " & $expCode &
               " but got " & $pc & " for " & file & "\n" & po
        if po.strip != expOut:
          quit "FAILURE web (" & target & " run) output mismatch for " & file &
               " (expected:\n" & expOut & "\ngot:\n" & po.strip & "\n)"
        inc ran
      removeFile outFile
  echo emitted, " web modules emitted over ", total, " fixtures x 2 targets (",
       refused, " refused as expected); ", ran, " of them ran and matched the oracle"

proc arkhamPtrCmpTests() =
  ## `tests/native/arkham/ptr_cmp_unsigned.c.nif`: an ordered comparison of two
  ## pointers must branch on the UNSIGNED condition codes. `isSignedType` calls
  ## every type but `(u N)`/`(c N)` signed, so `(lt p q)` used to come out as
  ## `jge`/`bge`, which is wrong for addresses with the top bit set and is what
  ## shoggoth's pointer loop test `(lt p pend)` (induction variables) relies on.
  ## The run (exit 9) cannot tell: user-space addresses never have that bit.
  let arkham = ("tests" / "native" / "bin" / "arkham").addFileExt(ExeExt)
  let workDir = "tests" / "native" / "arkham" / "nimcache"
  createDir workDir
  var checked = 0
  for (arch, signed) in [("x64", @["(jl", "(jge", "(jle", "(jg"]),
                         ("linux_arm64", @["(blt", "(bge", "(ble", "(bgt"])]:
    let asmNif = workDir / ("ptr_cmp_unsigned_" & arch & ".asm.nif")
    exec quoteShell(arkham) & " -a:" & arch & " -o:" & quoteShell(asmNif) & " " &
         quoteShell("tests" / "native" / "arkham" / "ptr_cmp_unsigned.c.nif")
    let text = readFile(asmNif)
    for name in ["below.0", "belowEq.0"]:
      # one proc's text: from its header to the next proc, in whatever order
      # the backend emitted them
      let a = text.find("(proc :" & name & "\n")
      if a < 0: quit "FAILURE ptr_cmp_unsigned " & arch & ": proc " & name & " not found"
      var b = text.find("(proc :", a + 1)
      if b < 0: b = text.len
      let body = text[a ..< b]
      for op in signed:
        for tail in [" ", "\n", "@", "~", ")"]:
          if (op & tail) in body:
            quit "FAILURE ptr_cmp_unsigned " & arch & ": " & name &
                 " compares pointers with signed `" & op[1 .. ^1] & "`"
      inc checked
  echo checked, " / ", checked, " arkham pointer-compare signedness checks successful"

proc arkhamFlagFuseTests() =
  ## `tests/native/arkham/downcount.c.nif`: the loop's `(sub i 1) (cmp i 0) (bne)` must
  ## come out as `(sub i 1)` + `(cbnz i)` -- the zero test IS the back edge, no
  ## compare and no flags. The run's exit code cannot tell the two apart (both
  ## branch on the same Z), so the emitted asm is the oracle here.
  let arkham = ("tests" / "native" / "bin" / "arkham").addFileExt(ExeExt)
  let workDir = "tests" / "native" / "arkham" / "nimcache"
  createDir workDir
  let asmNif = workDir / "downcount_a64.asm.nif"
  exec quoteShell(arkham) & " -a:linux_arm64 -o:" & quoteShell(asmNif) & " " &
       quoteShell("tests" / "native" / "arkham" / "downcount.c.nif")
  let text = readFile(asmNif)
  if "(cbnz" notin text:
    quit "FAILURE downcount: the back edge does not test the register\n" & text
  if "(cmp" in text:
    quit "FAILURE downcount: a compare is still emitted\n" & text
  echo "1 / 1 arkham zero-branch checks successful"

proc arkhamTests(arch = (when defined(macosx): "arm64" else: "x64");
                 runner = ""; label = "") =
  ## Each `tests/native/arkham/*.c.nif` is hand-written Leng: arkham generates asm-NIF,
  ## nifasm assembles+links it to a native executable, and we check the run's exit
  ## code (`<stem>.exitcode`, default 0) and stdout (`<stem>.output`, default
  ## empty). The target arch defaults to the host's so the binaries run here:
  ## x86-64/ELF on Linux, AArch64/Mach-O on macOS.
  ##
  ## `runner` prefixes the produced executable, the way `arkhamStressTests` takes
  ## one — that is what lets an AArch64 Linux host emit `x64` and run it under
  ## `qemu-x86_64`. Without it such a host runs NO x86-64 arkham tests at all, and
  ## the x86-64 register allocator is the half of arkham it cannot otherwise touch.
  let arkham = ("tests" / "native" / "bin" / "arkham").addFileExt(ExeExt)
  let nifasm = ("tests" / "native" / "bin" / "nifasm").addFileExt(ExeExt)
  let workDir = "tests" / "native" / "arkham" / "nimcache"
  createDir workDir
  # Foreign helper modules (`mod_*.c.nif`) are not standalone tests: compile each
  # to `<workDir>/<name>.asm.nif` so nifasm can auto-import it when a cross-module
  # test references its symbols (e.g. `Foo.0.mod_xlib` → loads `mod_xlib.asm.nif`).
  for file in walkFiles("tests" / "native" / "arkham" / "mod_*.c.nif"):
    let name = extractFilename(file)[0 ..< extractFilename(file).len - ".c.nif".len]
    exec quoteShell(arkham) & " -a:" & arch & " -o:" &
         quoteShell(workDir / (name & ".asm.nif")) & " " & quoteShell(file)
  var total, passed, skipped = 0
  for file in walkFiles("tests" / "native" / "arkham" / "*.c.nif"):
    let base = extractFilename(file)
    if base.startsWith("mod_"): continue   # foreign helper, not standalone
    if base.startsWith("err_"): continue   # must NOT compile — see arkhamRejectionTests
    let name = base[0 ..< base.len - ".c.nif".len]
    if name in arkhamStagedVec: continue   # vector rows not in the intrinsic table yet
    when defined(macosx):
      # The macOS run targets arm64, so BOTH lists apply: the fixture may be
      # x86-64-pinned, or it may be portable but depend on a Linux-only symbol.
      if name in arkhamDarwinUnsupported or name in arkhamA64Unsupported: continue
    else:
      if name in arkhamOsxOnly: continue            # macOS-only libSystem symbol
      if name in arkhamX64Unsupported: continue     # Arm-pinned `.assembler` body
    inc total
    let stem = file[0 ..< file.len - ".c.nif".len]
    let known = name in arkhamKnownUnsupported
    let extArgs = if name == "intrinsics_x64" and arch == "x64":
                    " --cpuExtension:popcnt"
                  elif name == "x64_vec256_spill" and arch == "x64":
                    " --cpuExtension:avx2 --cpuExtension:fma"
                  else: ""
    let asmNif = workDir / (name & ".asm.nif")
    let exe = workDir / (name & ".out")
    template tolerate(what, output: string) =
      ## A failure of a known-unsupported test is expected; anything else is fatal.
      if known: inc skipped; continue
      quit "FAILURE " & what & " " & file & "\n" & output
    let (ao, ac) = execCmdEx(quoteShell(arkham) & " -a:" & arch & extArgs & " -o:" &
                             quoteShell(asmNif) & " " & quoteShell(file))
    if ac != 0: tolerate("arkham (codegen)", ao)
    let (no, nc) = execCmdEx(quoteShell(nifasm) & " -o:" & quoteShell(exe) & " " &
                             quoteShell(asmNif))
    if nc != 0: tolerate("nifasm (assemble/link)", no)
    let (po, pc) =
      if runner.len > 0: runProgram(runner, [exe])   # `qemu-x86_64 <exe>`
      else: runProgram(exe)
    if pc == timeoutExitCode:
      tolerate("TIMEOUT after " & $(runTimeoutMs div 1000) & "s running", "")
    let ecFile = stem & ".exitcode"
    let expectedCode = if fileExists(ecFile): parseInt(readFile(ecFile).strip) else: 0
    if pc != expectedCode:
      tolerate("exitcode " & $expectedCode & " but got " & $pc & " for", po)
    let outFile = stem & ".output"
    let expectedOut = if fileExists(outFile): readFile(outFile).strip else: ""
    if po.strip != expectedOut:
      tolerate("output mismatch (expected:\n" & expectedOut & "\ngot:\n" &
               po.strip & "\n) for", "")
    if known:
      echo "NOTE: ", name, " now passes — remove it from arkhamKnownUnsupported"
    inc passed
  echo passed, " / ", total - skipped, " arkham ", label, "tests successful (",
       skipped, " known-unsupported skipped)"

proc arkhamPlatfactsTests(arch = (when defined(macosx): "arm64" else: "x64")) =
  ## An `(ite (defined "a" "b") T E)` is decided by arkham's platform facts
  ## (`--plat:x`; `--os:x`/`--cpu:x` imply `x`), and is
  ## only its taken arm: the code generator collapses it. One fixture, run
  ## once per fact set: an `elif` chain (`fact_c` beats `fact_b`), a nested
  ## test, and one without an `else`. The never-taken first arm calls a proc
  ## that does not exist, so the fixture only compiles if dead arms are never
  ## looked at.
  let arkham = ("tests" / "native" / "bin" / "arkham").addFileExt(ExeExt)
  let nifasm = ("tests" / "native" / "bin" / "nifasm").addFileExt(ExeExt)
  let dir = "tests" / "native" / "arkham_platfacts"
  let workDir = dir / "nimcache"
  createDir workDir
  const cases = [
    ("", 4),
    ("--plat:fact_b", 3),
    ("--plat:fact_b --plat:inner", 30),
    ("--plat:fact_c --plat:fact_b", 2),
    ("--plat:fact_d", 104),
    ("--plat:fact_d --plat:fact_b", 103)]
  var passed = 0
  for (plats, expected) in cases:
    let asmNif = workDir / "platfacts.asm.nif"
    let exe = workDir / "platfacts.out"
    exec quoteShell(arkham) & " -a:" & arch & " " & plats & " -o:" &
         quoteShell(asmNif) & " " & quoteShell(dir / "platfacts.c.nif")
    exec quoteShell(nifasm) & " -o:" & quoteShell(exe) & " " & quoteShell(asmNif)
    let (po, pc) = runProgram(exe)
    if pc != expected:
      quit "FAILURE platfacts [" & plats & "]: exitcode " & $expected &
           " expected but got " & $pc & "\n" & po
    inc passed
  echo passed, " / ", cases.len, " arkham platform-fact tests successful"

# ── register-pressure stress pass (`-d:arkhamStress`, see src/arkham/stress.nim) ──
#
# The corpus above never runs a pool dry, so the emitters' pool-dry arms
# (produce-into-memory, staging chains, survivor parking) are never taken and every
# bug in one has been found by bootstrapping nimony instead. This pass re-runs the
# SAME fixtures against a starved register file (`ARKHAM_STRESS=k` keeps the first
# `k` registers of each allocatable pool), with each fixture's own
# `.exitcode`/`.output` still the oracle — so it checks both totality and
# correctness under maximum spilling.

const arkhamStressKnown: seq[string] = @[
  # Real defects found by this pass at x86-64's level, parked so that any NEW
  # failure is fatal. Remove an entry with its fix.
  # (`aggr_arg_parked` and `aggr_arg_parked_manual` sat here for "`takeHeld`
  # with `canSpill = false` asserts instead of evicting a live local". A call
  # argument's park is now `takeParked` — callee-saved, pool temp outside the
  # call's own registers, spill slot — and the memory tier gets its own pass
  # below (`ARKHAM_STRESS_PARK=mem`). The 13 remaining `takeHeld` sites still
  # fail on their first tier; each needs its own answer to "what does this
  # value have to survive".)
  # `atomic_cas_regpressure`, `atomic_cas_operand_home` and `aggr_arg_parked_byref`
  # all sat here for the "intrinsic-operand pick has no steal/spill arm" reason and
  # all three now PASS. The missing arm was `pickTempReg`'s volatile candidate list,
  # which was `intTempRegs` = r10 ALONE, so the second live temp went straight to a
  # callee-saved register and under `k=2` stress there was nothing left to go to.
  # Widening it to the idle volatiles fixed them outright.
  # The x64 division miscompile it pins (rax staged the divisor over the
  # dividend) needs R11 held by the enclosing store's address while the
  # computed index is produced into a spill; at k=2 that composition trips the
  # I1 budget check first, before any division is emitted.
  "div_dividend_staging",
  # Its signed twin (the `low(int64) div -1` guard on a divisor in a stack slot)
  # trips the same check at the same step, with or without that guard.
  "div_min_neg1_slot",
]

const arkhamStressA64Known: seq[string] = @[
  # Both a64 passes take this list — the qemu `linux_arm64` one and the native
  # macOS one — because they drive the same emitters.
  # (`a64_vec_instr` lived here — six 128-bit vector locals live at once
  # overran the stress-starved SIMD pool into the designed loud
  # out-of-registers error. The planner's early-free now covers `InFReg`
  # homes too, so the dead vector temps hand their registers back in time
  # and the fixture passes even stressed.)
  # (`atomic_cas_regpressure` and `atomic_cas_operand_home` lived here for the
  # "intrinsic-operand pick has no arm that evicts a live local" class. Both were
  # listed when a call-free local took a VOLATILE register first and that meant
  # x9/x10/x11 — the emitter's own scratch pool — so at the `(instr acx.0 …)` every
  # register a k=3 machine has was a live local's home or an already-reserved
  # operand temp, and `takeInstrReg` failed loudly. `IntLocalTempRegsN` then put the
  # ARGUMENT registers first (x1–x7 before x9–x13), which is what its own doc
  # comment claims it does for exactly these two fixtures: `a.0`/`b.0`/`c.0` now
  # home in x1/x2/x3 and the whole scratch pool is still there when the atomic row
  # asks. Both pass at k=3, with and without the death-point exemption — the entries
  # were simply never pruned after that reorder.)
  # (`shift_count_clobbers_mask` lived here for the "stackoff into a value slot"
  # class — a spilled `(u 8)` whose slot arkham declared `(i 64)`. Slots now carry
  # their own type, so the class is gone and the fixture passes.)
  # NOT listed, but known: `addr_chain_depth` is the x16 twin of the x86-64
  # `addr_chain_depth` entry above — `produceIntoMem` re-enters the produce
  # bridge while an enclosing `emitBin`'s partial is still live in it — and
  # silently returns 221 instead of 71 at k<=2 (22 instead of 64 at chain depth
  # 10). It passes at this list's own k=3, so listing it would only report
  # "now passes". Lowering `arkhamStressA64Level` needs that fix first.
]

const
  arkhamStressLevel = 2       ## registers kept per pool, x86-64
  arkhamStressA64Level = 3
    ## One higher: `takeInstrReg` and `takeLvalStride` route through `takeHeld`
    ## with no spill arm, so at k=2 every atomic and every non-scale index dies on
    ## that documented assert and `call_stack_args` hits the ">8 integer params"
    ## limit. Those are the backend's stated contracts, not findings.

proc arkhamStressTests(arch: string; runner = ""; skip: seq[string] = @[];
                       known: seq[string]; level: int; park = ""; moves = "") =
  ## Re-emit + assemble + RUN the corpus with the register file starved to `level`
  ## registers per pool. Uses its own `bin/arkham_stress` binary so the shipped
  ## `bin/arkham` cannot be perturbed by a stray environment variable. `runner`
  ## prefixes the produced executable (`qemu-aarch64` for the `linux_arm64` pass).
  ## `park = "mem"` additionally sends every call-argument park to memory
  ## (`ARKHAM_STRESS_PARK`), the tier no register shortage can reach.
  ## `moves = "late"` sends every call-argument move through the parallel-move
  ## resolver in phase 2 (`ARKHAM_STRESS_MOVES`) — no early placement at all.
  exec "nim c --hints:off -d:arkhamStress -o:tests/native/bin/arkham_stress src/arkham/arkham.nim"
  let arkham = ("tests" / "native" / "bin" / "arkham_stress").addFileExt(ExeExt)
  let nifasm = ("tests" / "native" / "bin" / "nifasm").addFileExt(ExeExt)
  let workDir = "tests" / "native" / "arkham" / "nimcache"
  createDir workDir
  # Inherited by the arkham children.
  putEnv("ARKHAM_STRESS", if level > 0: $level else: "")
  putEnv("ARKHAM_STRESS_PARK", park)
  putEnv("ARKHAM_STRESS_MOVES", moves)
  for file in walkFiles("tests" / "native" / "arkham" / "mod_*.c.nif"):
    let name = extractFilename(file)[0 ..< extractFilename(file).len - ".c.nif".len]
    exec quoteShell(arkham) & " -a:" & arch & " -o:" &
         quoteShell(workDir / (name & ".asm.nif")) & " " & quoteShell(file)
  var total, passed, expectedFail = 0
  var newFailures: seq[string] = @[]
  for file in walkFiles("tests" / "native" / "arkham" / "*.c.nif"):
    let base = extractFilename(file)
    if base.startsWith("mod_") or base.startsWith("err_"): continue
    let name = base[0 ..< base.len - ".c.nif".len]
    # `arkhamKnownUnsupported` is a construct NO arkham backend lowers (`onerr`):
    # the plain pass tolerates its absence, and a starved register file has
    # nothing to add to that answer. Without this, every stress pass reports an
    # absent construct as NEW pressure breakage.
    if name in skip or name in arkhamKnownUnsupported or name in arkhamStagedVec:
      continue
    inc total
    let stem = file[0 ..< file.len - ".c.nif".len]
    let asmNif = workDir / (name & ".stress.nif")
    let exe = workDir / (name & ".stress.out")
    let extArgs = if name == "intrinsics_x64" and arch == "x64":
                    " --cpuExtension:popcnt"
                  elif name == "x64_vec256_spill" and arch == "x64":
                    " --cpuExtension:avx2 --cpuExtension:fma"
                  else: ""
    var failed = ""
    block run:
      let (ao, ac) = execCmdEx(quoteShell(arkham) & " -a:" & arch & extArgs & " -o:" &
                               quoteShell(asmNif) & " " & quoteShell(file))
      if ac != 0:
        failed = "codegen: " & ao.splitLines[^2 .. ^1].join(" ").strip; break run
      let (no, nc) = execCmdEx(quoteShell(nifasm) & " -o:" & quoteShell(exe) &
                               " " & quoteShell(asmNif))
      if nc != 0:
        failed = "assemble: " & no.splitLines[^1].strip; break run
      let (po, pc) =
        if runner.len > 0: runProgram(runner, [exe])   # `qemu-aarch64 <exe>`
        else: runProgram(exe)
      if pc == timeoutExitCode:
        failed = "HANG: still running after " & $(runTimeoutMs div 1000) & "s"; break run
      let ecFile = stem & ".exitcode"
      let expectedCode = if fileExists(ecFile): parseInt(readFile(ecFile).strip) else: 0
      let outFile = stem & ".output"
      let expectedOut = if fileExists(outFile): readFile(outFile).strip else: ""
      if pc != expectedCode:
        failed = "MISCOMPILE: exitcode " & $expectedCode & " but got " & $pc; break run
      if po.strip != expectedOut:
        failed = "MISCOMPILE: output mismatch"; break run
    if failed.len == 0:
      if name in known:
        echo "NOTE: ", name, " now passes — remove it from the stress known list"
      inc passed
    elif name in known:
      inc expectedFail
    else:
      newFailures.add name & " — " & failed
  delEnv("ARKHAM_STRESS")
  delEnv("ARKHAM_STRESS_PARK")
  delEnv("ARKHAM_STRESS_MOVES")
  echo passed, " / ", total - expectedFail, " arkham ", arch,
       " stress tests successful (k=", level,
       (if park.len > 0: ", park=" & park else: ""),
       (if moves.len > 0: ", moves=" & moves else: ""), ", ", expectedFail, " known-broken)"
  if newFailures.len > 0:
    quit "FAILURE arkham register-pressure stress (" & arch &
         ") found NEW breakage:\n  " & newFailures.join("\n  ")

# Most `tests/native/arkham/*.c.nif` run end-to-end under the static Linux/ELF
# `linux_arm64` qemu path — the arm64 backend reached x86-64 feature parity for
# function-pointer calls, `(pat …)` pointer indexing, and thread-locals. List a
# test's stem here only when it fails under THIS pass alone (static ELF, svc
# syscalls, qemu); an AArch64 gap that the macOS run would hit too goes in
# `arkhamA64Unsupported`.
const arkhamLinuxA64Unsupported: seq[string] = @[
  # Nothing is quarantined for the qemu pass alone — the x86-64-pinned fixtures
  # live in `arkhamA64Unsupported`, which this pass also honours.
  #
  # (`keepovf`/`(ovf)` overflow checking now has a64 codegen too: the predicate is
  # computed into a staging bridge — xor/and sign trick for signed add/sub, unsigned
  # compare for carry/borrow, div-based check for mul — since the nifasm vocabulary
  # has no flag-setting `adds`/`subs`. See risc/stmt's KeepovfS.)
  #
  # The a64 backend otherwise reaches x86-64 parity on every arkham test, including
  # the value-core aggregate paths: object/array constructors as a var-init, a call
  # argument, or into a complex lvalue, plus NESTED aggregate fields. The last
  # blocker was a nifasm a64 bug — `parseOperandA64`'s `(dot …)` dropped the inner
  # displacement of a memory-lvalue base, so chained access (`(dot (dot o inner) a)`,
  # `(at (dot h arr) i)`) computed the wrong address; now folded like the x64 parser.
]
  # The arm64 backend reached parity with x86-64 on global / multi-dimensional array
  # addressing: the risc backend now uses the same premat-before-tree two-pass
  # (`prematAccess`/`emAccessAddr`) as x86-64 to materialize a global base, a computed
  # index, and a non-scale stride's scratch into registers *before* the operand tree
  # opens, then re-emits `(at base idx [scratch])` for nifasm to fold. Add a test's
  # stem here if a new arm64-only TODO is introduced.


proc arkhamQemuTests() =
  ## Cross-validate the AArch64 backend on Linux: emit each `tests/native/arkham/*.c.nif`
  ## as `linux_arm64` (static ELF, svc syscalls), assemble with nifasm, and run it
  ## under `qemu-aarch64`, checking exit code + stdout against the same fixtures the
  ## native pass uses. This lets the arm64 path be exercised end-to-end on an x86-64
  ## Linux host (the Darwin/Mach-O binaries can only run on macOS). Skipped silently
  ## when qemu is not installed.
  let qemu = requiredExe("qemu-aarch64", "the linux_arm64 run tests")
  if qemu.len == 0:
    echo "qemu-aarch64 not found — skipping linux_arm64 run tests " &
         "(install: sudo apt-get install qemu-user)"
    return
  let arkham = ("tests" / "native" / "bin" / "arkham").addFileExt(ExeExt)
  let nifasm = ("tests" / "native" / "bin" / "nifasm").addFileExt(ExeExt)
  let workDir = "tests" / "native" / "arkham" / "nimcache"
  createDir workDir
  for file in walkFiles("tests" / "native" / "arkham" / "mod_*.c.nif"):
    let name = extractFilename(file)[0 ..< extractFilename(file).len - ".c.nif".len]
    exec quoteShell(arkham) & " -a:linux_arm64 -o:" &
         quoteShell(workDir / (name & ".asm.nif")) & " " & quoteShell(file)
  var total, passed, skipped = 0
  for file in walkFiles("tests" / "native" / "arkham" / "*.c.nif"):
    let base = extractFilename(file)
    if base.startsWith("mod_"): continue
    if base.startsWith("err_"): continue   # must NOT compile — see arkhamRejectionTests
    let name = base[0 ..< base.len - ".c.nif".len]
    if name in arkhamLinuxA64Unsupported or name in arkhamA64Unsupported or
       name in arkhamOsxOnly or name in arkhamStagedVec:
      (inc skipped; continue)                        # arm64-TODO or macOS-only symbol
    inc total
    let stem = file[0 ..< file.len - ".c.nif".len]
    let asmNif = workDir / (name & ".la64.nif")
    let exe = workDir / (name & ".la64.out")
    let (ao, ac) = execCmdEx(quoteShell(arkham) & " -a:linux_arm64 -o:" &
                             quoteShell(asmNif) & " " & quoteShell(file))
    if ac != 0: quit "FAILURE arkham (linux_arm64 codegen) " & file & "\n" & ao
    let (no, nc) = execCmdEx(quoteShell(nifasm) & " -o:" & quoteShell(exe) & " " &
                             quoteShell(asmNif))
    if nc != 0: quit "FAILURE nifasm (linux_arm64 assemble) " & file & "\n" & no
    let (po, pc) = runProgram(qemu, [exe])
    if pc == timeoutExitCode:
      quit "FAILURE (qemu linux_arm64) TIMEOUT after " &
           $(runTimeoutMs div 1000) & "s for " & file
    let ecFile = stem & ".exitcode"
    let expectedCode = if fileExists(ecFile): parseInt(readFile(ecFile).strip) else: 0
    if pc != expectedCode:
      quit "FAILURE (qemu linux_arm64) exitcode " & $expectedCode & " but got " &
           $pc & " for " & file & "\n" & po
    let outFile = stem & ".output"
    let expectedOut = if fileExists(outFile): readFile(outFile).strip else: ""
    if po.strip != expectedOut:
      quit "FAILURE (qemu linux_arm64) output mismatch for " & file &
           " (expected:\n" & expectedOut & "\ngot:\n" & po.strip & "\n)"
    inc passed
  echo passed, " / ", total, " arkham linux_arm64 (qemu) tests successful (",
       skipped, " Darwin-only skipped)"

proc machoTvarObjectTests() =
  ## `nifasm --emit-obj` for Darwin: thread-local variables in the object that ld
  ## links. `tvar_arg_order` reads two, `pad` that starts as 0 and `tg` that starts
  ## as 7. Needs no Mac: what ld and dyld go by is in the file. Each has a
  ## descriptor in `__thread_vars` that names dyld's thunk and the initial value in
  ## `__thread_data`, and the code reaches it through the pair of relocations ld
  ## accepts for a thread-local.
  let arkham = ("tests" / "native" / "bin" / "arkham").addFileExt(ExeExt)
  let nifasm = ("tests" / "native" / "bin" / "nifasm").addFileExt(ExeExt)
  let workDir = "tests" / "native" / "arkham" / "nimcache"
  createDir workDir
  let asmNif = workDir / "tvar_arg_order.macho.asm.nif"
  let obj = workDir / "tvar_arg_order.macho.o"
  exec quoteShell(arkham) & " -a:arm64 -o:" & quoteShell(asmNif) & " " &
       quoteShell("tests" / "native" / "arkham" / "tvar_arg_order.c.nif")
  exec quoteShell(nifasm) & " --emit-obj -o:" & quoteShell(obj) & " " & quoteShell(asmNif)
  let image = readFile(obj)

  proc at[T](offset: int; t: typedesc[T]): T =
    result = default(T)
    if offset < 0 or offset + sizeof(T) > image.len:
      quit "FAILURE Mach-O thread-local object: an offset points outside the file"
    copyMem(addr result, unsafeAddr image[offset], sizeof(T))
  proc check(cond: bool; what: string) =
    if not cond: quit "FAILURE Mach-O thread-local object: " & what

  var segmentAt, symtabAt = -1
  var command = sizeof(MachO_Header)
  for _ in 0 ..< int(at(0, MachO_Header).ncmds):
    let c = at(command, MachO_LoadCommand)
    if c.cmd == LC_SEGMENT_64: segmentAt = command
    elif c.cmd == LC_SYMTAB: symtabAt = command
    inc command, int(c.cmdsize)
  check segmentAt >= 0 and symtabAt >= 0, "the segment or the symbol table is missing"
  let segment = at(segmentAt, MachO_Segment64)
  let sections = segmentAt + sizeof(MachO_Segment64)
  let symtab = at(symtabAt, MachO_Symtab)
  proc section(i: int): MachO_Section64 = at(sections + i * sizeof(MachO_Section64), MachO_Section64)
  proc symbol(i: int): MachO_Nlist64 = at(int(symtab.symoff) + i * sizeof(MachO_Nlist64), MachO_Nlist64)
  proc name(i: int): string =
    let start = int(symtab.stroff) + int(symbol(i).n_strx)
    image[start ..< image.find('\0', start)]
  proc target(s: MachO_Section64; address: int; kind: uint32): int =
    ## The symbol that the relocation of this kind at `address` names.
    result = -1
    for i in 0 ..< int(s.nreloc):
      let r = at(int(s.reloff) + i * sizeof(MachO_RelocInfo), MachO_RelocInfo)
      if int(r.r_address) == address and r.r_info shr 28 == kind:
        result = int(r.r_info and 0xFFFFFF)
    check result >= 0, "no relocation of type " & $kind & " at " & $address

  var code, vars, data = -1
  for i in 0 ..< int(segment.nsects):
    let flags = section(i).flags
    if (flags and S_ATTR_PURE_INSTRUCTIONS) != 0: code = i
    elif (flags and 0xFF) == S_THREAD_LOCAL_VARIABLES: vars = i
    elif (flags and 0xFF) == S_THREAD_LOCAL_REGULAR: data = i
  check code >= 0 and vars >= 0 and data >= 0, "a section is missing"

  let text = section(code)
  var pad, tg = -1'i64                  # the initial values
  for i in 0 ..< int(text.nreloc):
    let r = at(int(text.reloff) + i * sizeof(MachO_RelocInfo), MachO_RelocInfo)
    if r.r_info shr 28 != ARM64_RELOC_TLVP_LOAD_PAGE21: continue
    # The access: `adrp` and the load behind it name the same descriptor.
    let site = int(r.r_address)
    let variable = int(r.r_info and 0xFFFFFF)
    check text.target(site + 4, ARM64_RELOC_TLVP_LOAD_PAGEOFF12) == variable,
          "an access names two symbols"
    check (at(int(text.offset) + site + 4, uint32) and 0xFFC00000'u32) == 0xF9400000'u32,
          "ld wants a load (`ldr x, [x, #off]`) at the low half of an access"
    check int(symbol(variable).n_sect) == vars + 1, "an access does not name a descriptor"
    # The descriptor: thunk, key, address of the initial value.
    let descriptor = int(symbol(variable).n_value - section(vars).address)
    check name(section(vars).target(descriptor, ARM64_RELOC_UNSIGNED)) == TlvBootstrapSym,
          "a descriptor does not start with dyld's thunk"
    let init = section(vars).target(descriptor + 16, ARM64_RELOC_UNSIGNED)
    check int(symbol(init).n_sect) == data + 1, "an initial value is not in `__thread_data`"
    let value = at(int(section(data).offset) + int(symbol(init).n_value - section(data).address), int64)
    case name(variable)
    of "_pad.0": pad = value
    of "_tg.0": tg = value
    else: check false, "an access names " & name(variable)
  check pad == 0 and tg == 7, "`pad` and `tg` start as " & $pad & " and " & $tg & ", expected 0 and 7"
  echo "1 / 1 Mach-O thread-local object tests successful"

# BEFORE anything that runs them, and unconditionally: a suite that skips still
# leaves the next one needing these, and not every suite here can skip.
buildToolchain()

ghastTests()

# The web back end: host-independent (node is the only runner it needs), so
# it runs everywhere in the matrix rather than only where native output executes.
webTests()

proc deadImportTests() =
  ## Externs are bound on their first CALL, not where they are declared: a module
  ## may declare another OS's API (or this one's, unused) and the image must not
  ## import it. `dead_imports_win64.nif` is `hello_win64.nif` plus an uncalled
  ## `Sleep` from kernel32 and an uncalled `MessageBoxA` from a `user32.dll` nothing
  ## else uses, so its image must be byte-identical to hello's. Code generation
  ## and assembling only, so it runs on every host.
  let nifasm = ("tests" / "native" / "bin" / "nifasm").addFileExt(ExeExt)
  let workDir = "tests" / "native" / "nimcache"
  createDir workDir
  let withDead = workDir / "dead_imports_win64"
  let plain = workDir / "dead_imports_plain"
  exec quoteShell(nifasm) & " -o:" & quoteShell(withDead) & " " &
       quoteShell("tests" / "native" / "dead_imports_win64.nif")
  exec quoteShell(nifasm) & " -o:" & quoteShell(plain) & " " &
       quoteShell("tests" / "native" / "hello_win64.nif")
  let image = readFile(withDead & ".exe")
  for dead in ["user32.dll", "MessageBoxA", "Sleep"]:
    if dead in image:
      quit "FAILURE dead imports: the image imports the uncalled `" & dead & "`"
  if image != readFile(plain & ".exe"):
    quit "FAILURE dead imports: uncalled externs changed the image"

  # The same rule one stage earlier: arkham must not reject a Windows extern
  # without a `dynlib` for being DECLARED — only for being called. Both fixtures
  # declare libc's `getpid` with no library; only the second calls it.
  let arkham = ("tests" / "native" / "bin" / "arkham").addFileExt(ExeExt)
  let deadAsm = workDir / "win_dead_extern.asm.nif"
  let deadImg = workDir / "win_dead_extern"
  exec quoteShell(arkham) & " -a:win_x64 -o:" & quoteShell(deadAsm) & " " &
       quoteShell("tests" / "native" / "win_dead_extern.c.nif")
  exec quoteShell(nifasm) & " -o:" & quoteShell(deadImg) & " " & quoteShell(deadAsm)
  if "getpid" in readFile(deadImg & ".exe"):
    quit "FAILURE dead imports: the image imports the uncalled `getpid`"
  execExpectFailure(quoteShell(arkham) & " -a:win_x64 -o:" &
                    quoteShell(workDir / "win_called_extern.asm.nif") & " " &
                    quoteShell("tests" / "native" / "win_called_extern.c.nif"),
                    "the Windows extern `getpid` names no import library")
  echo "3 / 3 dead import tests successful"

deadImportTests()

# The programs under tests/nimony print the same when a loop stays scalar. These
# self-tests check that the vectorizer rewrites it, for every vector target.
exec "nim c -r --hints:off -o:tests/native/bin/optdriver src/lengc/shoggoth/optdriver.nim"

when defined(macosx):
  exec "nim c -r src/nifasm/nifasm tests/native/hello_darwin.nif"
  exec "tests/native/hello_darwin"
  # Declarative call ABI on AArch64 (macOS arm64). Each test exits with
  # (computed - 42), i.e. 0 on success, so plain `exec` validates it.
  exec "nim c -r src/nifasm/nifasm tests/native/call_a64_reg_args.nif"
  exec "tests/native/call_a64_reg_args"
  exec "nim c -r src/nifasm/nifasm tests/native/call_a64_stack_args.nif"
  exec "tests/native/call_a64_stack_args"
  # AArch64 conditional select/set (csel*/cset*): branch-free min/max and bool
  # materialization from the NZCV flags. Exits 0 only if every result is correct.
  exec "nim c -r src/nifasm/nifasm tests/native/a64_csel.nif"
  exec "tests/native/a64_csel"
  when false:
    # AdvSIMD/NEON q-register forms (fldrq/fstrq/vfadd/vfsub/vfmul/vfmla/vdup/veor),
    # both arrangements (.2d via d-spelled regs, .4s via s-spelled). Exits 0 only if
    # every lane computes correctly.
    exec "nim c -r src/nifasm/nifasm tests/native/a64_neon.nif"
    exec "tests/native/a64_neon"
elif defined(windows):
  exec "nim c -r src/nifasm/nifasm tests/native/hello_win64.nif"
  execRun("tests" / "native" / "hello_win64.exe")

# What is behind a pointer or in a signature may name the type that holds it.
exec "nim c -r src/nifasm/nifasm tests/native/type_behind_pointer.nif"
exec "nim c -r src/nifasm/nifasm tests/native/hello.nif"
exec "nim c -r src/nifasm/nifasm tests/native/thread_local_tls.nif"
exec "nim c -r src/nifasm/nifasm tests/native/thread_local_switch.nif"
exec "nim c -r src/nifasm/nifasm tests/native/atomic_ops.nif"
exec "nim c -r src/nifasm/nifasm tests/native/cmpxchg8b.nif"
exec "nim c -r src/nifasm/nifasm tests/native/bitops_rotate_scan.nif"
exec "nim c -r src/nifasm/nifasm tests/native/bitops_bittest.nif"
exec "nim c -r src/nifasm/nifasm tests/native/unique_bind.nif"
exec "nim c -r src/nifasm/nifasm tests/native/kill_reuse.nif"
exec "nim c -r src/nifasm/nifasm tests/native/kill_reuse_multi.nif"
exec "nim c -r src/nifasm/nifasm tests/native/kill_reuse_types.nif"
exec "nim c -r src/nifasm/nifasm tests/native/dot_at_access.nif"
# The BASE-FREE slot spellings — `(mem slot)`, `(mem slot off)`, `(dot slot field)`,
# `(at slot idx)`, `(lea D slot)`. Every target spells a slot access this way now; the
# frame base is the slot's own and is never written out. `dot_at_access` above pins the
# older explicit-`(rsp)` forms, which stay accepted on x86-64.
exec "nim c -r src/nifasm/nifasm tests/native/slot_base_free.nif"
exec "nim c -r src/nifasm/nifasm tests/native/nested_dot_at.nif"
exec "nim c -r src/nifasm/nifasm tests/native/pointer_dot_store.nif"
exec "nim c -r src/nifasm/nifasm tests/native/array_i64_register_index.nif"
exec "nim c -r src/nifasm/nifasm tests/native/mem_reg_index.nif"
exec "nim c -r src/nifasm/nifasm tests/native/jcc_sign.nif"
exec "nim c -r src/nifasm/nifasm tests/native/ite_multi_stmt.nif"
exec "nim c -r src/nifasm/nifasm tests/native/alu_subwidth.nif"
exec "nim c -r src/nifasm/nifasm tests/native/alu_memreg.nif"
exec "nim c -r src/nifasm/nifasm tests/native/lock_subwidth.nif"
exec "nim c -r src/nifasm/nifasm tests/native/x64_clflush_mem.nif"
# x86-64 system instructions (cli … wrgs): every tag once, with the REX corner
# cases (r9 base, cr8 via REX.R, r12 with cr3, r9d into ss). Ring 0 only, so the
# program exits through `syscall` BEFORE reaching them: running it pins that the
# image is well-formed, the encodings were checked against objdump when added.
exec "nim c -r src/nifasm/nifasm tests/native/x64_sysinstr.nif"
exec "nim c -r src/nifasm/nifasm tests/native/lenient_port.nif"
exec "nim c -r src/nifasm/nifasm tests/native/lenient_xmm.nif"
exec "nim c -r src/nifasm/nifasm tests/native/lea_scaled.nif"
exec "nim c -r src/nifasm/nifasm tests/native/packed_sse.nif"
# A float parameter `(xmm0)`, a float result `(xmm0)` and a zero-register `(regs)`
# parameter in a typed signature: `(movsd (arg p0.0) …)` assigns the argument,
# `(movsd (xmm0) (res ret.0))` binds the result (elided: same register).
exec "nim c -r src/nifasm/nifasm tests/native/x64_float_sig.nif"
exec "nim c -r src/nifasm/nifasm tests/native/pointer_field_at.nif"
exec "nim c -r src/nifasm/nifasm tests/native/pointer_roundtrip.nif"
exec "nim c -r src/nifasm/nifasm tests/native/string_pointer_field.nif"
exec "nim c -r src/nifasm/nifasm tests/native/message_inline_array.nif"
exec "nim c -r src/nifasm/nifasm tests/native/rep_movs_copy.nif"
exec "nim c -r src/nifasm/nifasm tests/native/call_hello_chain.nif"
exec "nim c -r src/nifasm/nifasm tests/native/call_multi_result.nif"
exec "nim c -r src/nifasm/nifasm tests/native/call_result_binding.nif"

# Module system tests
exec "nim c -r src/nifasm/nifasm tests/native/module_chain.nif"
exec "nim c -r src/nifasm/nifasm tests/native/module_chain_three.nif"
exec "nim c -r src/nifasm/nifasm tests/native/module_selectany.nif"
exec "nim c -r src/nifasm/nifasm tests/native/module_foreign.nif"
exec "nim c -r src/nifasm/nifasm tests/native/module_type_import.nif"
exec "nim c -r src/nifasm/nifasm tests/native/module_dedup.nif"
exec "nim c -r src/nifasm/nifasm tests/native/module_dedup_nested.nif"
exec "nim c -r src/nifasm/nifasm tests/native/module_no_dedup.nif"


when defined(linux) and defined(amd64):
  # binaries have been built for linux only:
  exec "tests/native/hello"
  exec "tests/native/atomic_ops"
  # cmpxchg8b without REX.W (which would make it cmpxchg16b): EDX:EAX matches the
  # qword, so ZF is set; exits 0 only then.
  execRun "tests/native/cmpxchg8b"
  # The new x86-64 bit instructions (rol/ror/rcl/rcr/bsf/bsr/bt/bts/btr/btc):
  # both binaries compute their checks and exit 0 only when every result matches.
  execRun "tests/native/bitops_rotate_scan"
  execRun "tests/native/bitops_bittest"
  execRun "tests/native/dot_at_access"
  execRun "tests/native/slot_base_free"
  execRun "tests/native/nested_dot_at"
  execRun "tests/native/pointer_dot_store"
  execRun "tests/native/array_i64_register_index"
  # `(mem base index scale [disp])` with a RAW register index (the general SIB
  # form, what distilled gcc bodies spell) + a sub-width cast load over it.
  execRun "tests/native/mem_reg_index"
  # js/jns: sign-flag conditional jumps; exits 0 only when both are taken.
  execRun "tests/native/jcc_sign"
  execRun "tests/native/x64_sysinstr"
  # A flag `ite` whose arms hold several statements (#206): the whole then-arm
  # runs on the taken path and nothing of it leaks into the else-arm.
  execRun "tests/native/ite_multi_stmt"
  # Sub-width register ALU via explicit `(cast (u N) (reg))`: 32-bit ops
  # zero-extend, 8/16-bit ops preserve the upper bits, flags at the operation
  # width, shift counts masked to it, REX-sensitive byte registers (sil/r14b).
  # First: a `u` literal immediate is its 64-bit pattern.
  execRun "tests/native/alu_subwidth"
  # Sized mem±reg ALU (32/8-bit add/or into a cast-typed slot; reg += mem32)
  # and rotate-by-CL.
  execRun "tests/native/alu_memreg"
  # `(lock …)` RMW on a cast-sized memory operand touches only that width.
  execRun "tests/native/lock_subwidth"
  # `(clflush (mem …))` is CLFLUSH m8 (the register form does not exist).
  execRun "tests/native/x64_clflush_mem"
  # `(lenient)` proc pragma: backward jump, raw r11, bare (call P), tail (jmp P)
  # inside one ported proc, called normally from a strict main.
  execRun "tests/native/lenient_port"
  # The xmm splice-glue shapes inside a lenient proc: raw rsp arithmetic for a
  # spill area, movdqu save/restore through (mem (rsp) N), movfq gpr→xmm and
  # punpcklqdq packing two quadwords for one 16-byte store.
  execRun "tests/native/lenient_xmm"
  # lea over the general mem forms with NAMED locals: base+index (`[a+a]`,
  # `[a+b*4-3]`) and the no-base scaled form `(mem 0 a 8)` = `[a*8]`.
  execRun "tests/native/lea_scaled"
  # The packed-SSE vocabulary for the axpy vectorization plan: movupd/movups
  # loads+stores, mulpd/addpd on 2 f64 lanes, mulps/addps on 4 f32 lanes,
  # punpcklqdq f64 broadcast and shufps f32 broadcast; checks both lane sums.
  execRun "tests/native/packed_sse"
  execRun "tests/native/x64_float_sig"
  execRun "tests/native/pointer_field_at"
  execRun "tests/native/pointer_roundtrip"
  execExpectOutput("tests/native/string_pointer_field", "Hello\n")
  execExpectOutput("tests/native/message_inline_array", "Ping\n")
  execExpectOutput("tests/native/rep_movs_copy", "Rep!\n")
  execExpectOutput("tests/native/call_hello_chain", "Hello through calls\n")
  execRun "tests/native/call_multi_result"

# Failing tests are not platform specific!
# Binding a register EVICTS its prior tenant — `(var …)` and `(rebind …)` share that
# one rule — so what these four check is the guarantee, not the rejection: `x.0` is
# gone once a later `(var …)` takes rax, and reading it is an error rather than a
# silent clobber. (They used to expect a "kill it first before reusing" refusal at the
# second `(var …)`, which forced every producer to emit a `(kill …)` it could decide
# nothing useful about — see `genInstX64`'s VarD arm.)
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/double_bind.nif", "Unknown variable as destination: 'x.0'")
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/triple_bind.nif", "Unknown variable as destination: 'x.0'")
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/quadruple_bind.nif", "Unknown variable as destination: 'x.0'")
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/kill_use_after_kill.nif", "Unknown variable as destination: 'x.0'")
# x64 SSE/float register binding: a raw `(xmmN)` use of an xmm register bound to a
# float variable (via `rebind`/`withreg`) must be rejected — the SIMD twin of the
# GPR `(reg)` bound-use guard, closing the float silent-clobber hole.
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/x64_xmm_raw_bound.nif", "Register XMM8 is bound to variable 'f.0', use the variable name instead")
# A float parameter is checked for assignment like a GPR one.
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/x64_float_sig_missing.nif", "Missing argument: p0.0")
# A gpr<->xmm convert or move takes a REGISTER on its gpr side, and a prefetch a
# MEMORY operand: the other kind is refused, not encoded against rax / as a nop.
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/x64_cvtsi2sd_mem.nif", "cvtsi2sd/cvtsi2ss source must be a register")
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/x64_cvttsd2si_mem.nif", "cvttsd2si/cvttss2si destination must be a register")
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/x64_movfq_mem_load.nif", "movfq/movfd source must be a register")
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/x64_movfq_mem_store.nif", "movfq/movfd destination must be a register")
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/x64_prefetch_reg.nif", "prefetch operand must be a memory operand")
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/x64_clflush_reg.nif", "clflush operand must be a memory operand")
# x86-64 ALU instructions have no 64-bit immediate form.
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/x64_alu_imm64.nif", "Immediate too large (must fit in 32 bits)")
# A type that stores itself by value has no size.
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/type_contains_itself.nif", "type contains itself by value")
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/type_alias_cycle.nif", "type contains itself by value")
# AArch64 register-binding checks (mirror the x64 binding guards above): a second
# `(var)` on a still-bound x-register EVICTS the first — so its name is gone — and a
# raw `(xN)` use of a bound register is rejected.
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/a64_double_bind.nif", "Unknown variable as destination: 'x.0'")
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/a64_raw_bound.nif", "Register X19 is bound to variable 'x.0', use the variable name instead")
# AArch64 SSE/float register binding: a raw `(dN)`/`(sN)` use of a v-register bound to
# a float variable must be rejected — the SIMD twin of the x64 xmm guard above.
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/a64_raw_fbound.nif", "Register D8 is bound to variable 'f.0', use the variable name instead")
# Call-safety: a value living in a caller-saved register (x9) is destroyed by a
# `(call)`; reading it afterward must be rejected (a callee-saved x19 home would survive).
# The callee's own `(clobber …)` is what says so — see the accepting twin below.
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/a64_clobber_after_call.nif", "in register X9 which was clobbered by a call")
# ...and the same code with an EMPTY `(clobber)` must ASSEMBLE: arkham emits that for a
# `(attr "noreturn")` callee, which returns to nobody, so no caller can observe what it
# destroyed. Taking the empty list at face value is what lets a value stay in a
# caller-saved register across a cold guard instead of paying a callee-saved home.
exec "nim c -r src/nifasm/nifasm tests/native/a64_noreturn_clobber.nif"
# The AArch64 twin of `slot_base_free`: the base-free slot spellings, including the
# `(mem <slot> <off>)` form that reads one word of a stack aggregate with NO address
# register. It targets `linux_arm64`, so unlike the Darwin a64 fixtures it produces an
# ELF this host can run under qemu (see the guarded `execRun` further down).
exec "nim c -r src/nifasm/nifasm tests/native/a64_slot_base_free.nif"
# The AArch64 twin of `x64_float_sig`: a float parameter `(d0)`, a float result
# `(d0)` and an empty `(regs)` parameter in a typed signature, assigned with
# `(fmov (arg p0.0) …)` and bound with `(fmov (d0) (res ret.0))`. Run under qemu below.
exec "nim c -r src/nifasm/nifasm tests/native/a64_float_sig.nif"
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/a64_float_sig_missing.nif", "Missing argument: p0.0")
# The `rep movs` family names none of its operands in the tree, yet destroys rdi/rsi/rcx.
# Reading a local homed in one of them afterwards must be rejected here — otherwise the
# only symptom is a silently wrong value at run time.
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/repmovs_clobber.nif", "in register RSI which was clobbered")
# `(at)` operand disjointness: an arkham register-allocation bug can hand the same
# physical register for two operands of one address computation, producing a silently
# wrong address (the "Bug J" class — caught before only as an ASLR-only runtime SEGV).
# nifasm now flags these at assemble time. Two distinct collisions, both arches:
#   * 3-operand `(at base index scratch)` where scratch == base: the `mov scratch,index`
#     clobbers the base before the address is formed (scratch == index stays legal).
#   * folded `(at base index)` SIB where base == index: two distinct live values aliased.
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/at_scratch_base_collision.nif", "stride scratch aliases the base register (R14)")
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/a64_at_scratch_base_collision.nif", "stride scratch aliases the base register (X14)")
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/at_base_index_collision.nif", "array base and index occupy the same register (R14)")
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/a64_at_base_index_collision.nif", "array base and index occupy the same register (X14)")
# `(mem <base> <stackvar> <disp>)` addresses a word INSIDE a named slot with no address
# register. A named slot knows its size, so an out-of-range offset is a hard error — the
# one safety the `(cast (aptr T) <reg>)` form can never offer, and the reason the copy
# tiering prefers the named form. `(cast T …)` is a legal destination only over MEMORY:
# a register destination must stay a typed binding.
# Storing a non-zero integer literal into a pointer-typed binding is what a code
# generator's STALE REGISTER BINDING looks like (an ordinary value written under a dead
# local's name). It used to assemble silently, so the whole class was invisible unless
# the bad value reached an instruction with its own type rule. The fixture's preceding
# `(mov p.0 0)` must still pass — nulling a pointer is legal, and `cmp ptr, -1`
# (MAP_FAILED) stays legal too, because a COMPARE cannot corrupt a binding.
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/ptr_store_nonzero.nif", "cannot store the non-zero integer 32 into the pointer-typed destination")
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/mem_slot_offset_range.nif", "offset 16 is outside stack slot 'buf.0' (16 bytes)")
# The same check over the BASE-FREE spelling `(mem <slot> <off>)` — and on all three
# targets, because all three now accept it. The bounds check is the whole reason the
# named form is preferable to `(cast (aptr T) <reg>)`, so it must not be reachable
# only through x86-64's older explicit-`(rsp)` spelling.
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/mem_slot_offset_range_basefree.nif", "offset 16 is outside stack slot 'p.0' (16 bytes)")
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/a64_mem_slot_offset_range.nif", "offset 16 is outside stack slot 'p.0' (16 bytes)")
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/cortex_m_mem_slot_offset_range.nif", "offset 8 is outside stack slot 'p.0' (8 bytes)")
# The RV32 compare fusion's invariant, which is what makes it sound rather than
# merely convenient: a `(cmp …)` emits nothing, so the branch that reads it must
# still see the registers it named. Both halves are checked — that a compare is
# there at all, and that nothing emitted code in between.
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/riscv32_cmp_not_adjacent.nif",
                  "instructions were emitted between `(cmp")
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/riscv32_cmp_missing.nif",
                  "this ISA has no condition flags")
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/cast_dest_reg.nif", "Expected memory destination")
# The sub-width width-cast destination is an ALU-only exception: `mov` keeps the
# strict rule, so the pointer-store protection cannot be casted away.
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/mov_cast_dest_subwidth.nif", "Expected memory destination")
# A label or symbol is an address, not a value: outside the slots that take one
# (lea/adr, gload/gstore, jump targets, movsd/movss) it is refused instead of reading
# whatever register the operand record defaults to (rax / x0).
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/mov_label_source.nif", "take it with lea")
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/mov_lab_source.nif", "take it with lea")
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/label_alu_source.nif", "take it with lea")
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/label_cmp_source.nif", "take it with lea")
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/label_push_source.nif", "take it with lea")
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/label_mem_base.nif", "take it with lea")
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/a64_mov_label_source.nif", "take it with adr")
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/a64_label_alu_source.nif", "take it with adr")
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/a64_gvar_value_source.nif", "take it with adr")
# The same backward-jump shape WITHOUT the (lenient) pragma must stay rejected.
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/lenient_missing.nif", "backward jump to an already-defined label")
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/missing_result_binding.nif", "Missing result binding: ret.0")
# `(mov <stack slot> (res ret.0))` — a call result stored straight into its stack home.
# This USED to be an expected failure, but only by accident: x86-64's mov check did not
# unwrap `(stackoff …)` while AArch64's did, so the same program was a type error on one
# target and a plain sized store on the other. It is an ordinary spill of a call result;
# both arches accept it now (one shared `movTypeOk`), and `intMemAccess`/`memWidthOpc`
# size the store by what the slot holds.
exec "nim c -r src/nifasm/nifasm tests/native/stack_result_binding.nif"
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/result_type_mismatch.nif", "Type mismatch:")
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/call_missing_argument.nif", "Missing argument: arg.1")
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/call_a64_missing_arg.nif", "Missing argument: arg.1")
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/call_duplicate_result_binding.nif", "Result already bound: ret.0")
# A `(kill)` inside a `(prepare)` that ends the call's own target leaves `(call)` with
# nothing to call: a diagnostic, not a nil dereference.
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/call_target_killed.nif", "call target is no longer in scope at the call marker: fn.0")
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/module_missing.nif", "Foreign module file not found: no_such_mod")
execExpectFailure("nim c -r src/nifasm/nifasm tests/native/module_missing_symbol.nif", "Unknown type: Missing.0.mod_missing_symbol")
# A foreign global is now bundled into the same image and accessed directly
# (nifasm links the whole program in one invocation), so this succeeds.
exec "nim c -r src/nifasm/nifasm tests/native/module_gvar_access.nif"

proc vgClientRequestEncodingTests() =
  ## The valgrind client request, checked as BYTES.
  ##
  ## Ungated, unlike everything below it: this executes nothing, it compares an
  ## encoder's output to constants, so it is as meaningful on an AArch64 host as on
  ## an x86-64 one. That matters here more than usual, because the two things this
  ## sequence can get wrong are both invisible to a program that runs it.
  ##
  ## The first is the sequence itself. Valgrind recognizes these five instructions
  ## and nothing else; one wrong bit and the request silently becomes what it already
  ## pretends to be — a no-op — so every downstream leak report is simply absent
  ## rather than wrong. The constants below are `valgrind/valgrind.h`'s arm64
  ## `__SPECIAL_INSTRUCTION_PREAMBLE` and marker, assembled and disassembled to
  ## confirm them rather than transcribed.
  ##
  ## The second is the register staging around it, and specifically the two aliasing
  ## cases: the request block arriving in x3 or x4 (the registers the protocol takes),
  ## and the destination BEING one of them. A test that runs a program cannot reach
  ## these — arkham's planner never leaves a live value in x3/x4 — so if they are not
  ## checked here they are not checked at all.
  proc words(b: Bytes): seq[uint32] =
    result = @[]
    let p = cast[ptr UncheckedArray[uint32]](b.rawData)
    for i in 0 ..< b.len div 4: result.add p[i]

  const
    Mov = 0xAA0003E0'u32   ## `mov Xd, Xm` = `orr Xd, XZR, Xm`
    Preamble = [0x93CC0D8C'u32, 0x93CC358C'u32, 0x93CCCD8C'u32, 0x93CCF58C'u32]
    Marker = 0xAA0A014A'u32
  proc mov(rd, rm: Register): uint32 =
    Mov or (uint32(ord(rm)) shl 16) or uint32(ord(rd))

  proc check(rd, rargs: Register; staged: Register; what: string) =
    ## `staged` is the register x4 must be loaded FROM: the operand itself, or the
    ## saved copy when the operand is one of the two the sequence overwrites.
    var b = default(Bytes)
    emitVgClientRequest(b, rd, rargs)
    let got = words(b)
    var want = @[mov(X16, X3), mov(X14, X4), 0xD2800003'u32, mov(X4, staged)]
    for w in Preamble: want.add w
    want.add Marker
    want.add mov(X15, X3)
    want.add mov(X3, X16)
    want.add mov(X4, X14)
    want.add mov(rd, X15)
    if got != want:
      var msg = "FAILURE vgreq encoding (" & what & "):\n  got  "
      for w in got: msg.add "0x" & toHex(w, 8) & " "
      msg.add "\n  want "
      for w in want: msg.add "0x" & toHex(w, 8) & " "
      quit msg

  # Ordinary: neither operand is one of the protocol's registers.
  check(X9, X11, X11, "plain")
  # The request block arrives in x3 / x4 — it must be read back from the SAVED copy,
  # or staging x4 would destroy the very address being staged.
  check(X9, X3, X16, "block in x3")
  check(X9, X4, X14, "block in x4")
  # The destination IS a protocol register. Legal, and it must be written after the
  # restores: the allocator chose x3/x4 to hold the result, so the old value is dead,
  # but a result written before the restore would be overwritten by it.
  check(X3, X11, X11, "dest in x3")
  check(X4, X3, X16, "dest in x4, block in x3")
  echo "5 / 5 vgreq encoding tests successful"

const cortexMQemu = "qemu-system-arm"
const cortexMArgs = ["-M", "mps2-an386", "-cpu", "cortex-m4",
                     "-display", "none", "-serial", "none", "-monitor", "none",
                     "-chardev", "stdio,id=semi",
                     "-semihosting-config", "enable=on,target=native,chardev=semi",
                     "-kernel"]
  ## The canonical Cortex-M runner. The `-chardev stdio` routing is load-bearing:
  ## without it QEMU writes the semihosting console to its own stderr, mixed in
  ## with its diagnostics, where it cannot be compared against expected output.
  ## See doc/cortex_m.md.

proc thumb2SelfTest() =
  ## Build the Thumb-2 encoder's self-checking image and run it. The image
  ## computes ~45 expressions and exits with the 1-based index of the first whose
  ## result differs from the expected value, so a failure NAMES the broken
  ## encoding rather than just crashing.
  ##
  ## Executing the instructions is the strongest oracle available: QEMU ships no
  ## disassembler in this configuration, but its DECODER is the one that will run
  ## whatever the backend emits, so "the result is right" checks the encoding at
  ## exactly the level that matters — and it exercises the branch encoders and the
  ## relocation patcher too, which a byte-comparison could not.
  let qemu = requiredExe(cortexMQemu, "the Cortex-M suites")
  if qemu.len == 0:
    echo cortexMQemu, " not found - skipping Thumb-2 encoder self-test " &
         "(install: sudo apt-get install qemu-system-arm)"
    return
  let gen = ("tests" / "native" / "bin" / "thumb2_selftest").addFileExt(ExeExt)
  exec "nim c --hints:off --warnings:off -o:" & gen & " tests/native/thumb2_selftest.nim"
  let elf = "tests" / "native" / "thumb2_selftest.elf"
  exec quoteShell(gen) & " " & quoteShell(elf)
  var args: seq[string] = @[]
  for a in cortexMArgs: args.add a
  args.add elf
  let (output, code) = runProgram(qemu, args)
  if code == timeoutExitCode:
    quit "FAILURE (TIMEOUT) Thumb-2 encoder self-test\n"
  if code != 0:
    quit "FAILURE Thumb-2 encoder self-test: check #" & $code &
         " produced the wrong value\n" & output &
         "\n(run `" & gen & " x.elf` to list the checks by index)"
  removeFile elf
  echo "Thumb-2 encoder self-test successful (all checks passed)"


const avrSim = "tests" / "native" / "bin" / "avrtest"

proc avrSelfTest() =
  ## Build the AVR encoder's self-checking image and run it. The image computes
  ## 59 expressions and exits with the 1-based index of the first whose result
  ## differs from the expected value, so a failure NAMES the broken encoding.
  ##
  ## Then the same image is built 59 more times, each with one check's EXPECTED
  ## value corrupted, and each of those must fail with exactly that index. That
  ## sweep is what makes the first run mean something: a check whose emitter
  ## writes no bytes at all, or which compares against a value the harness itself
  ## left in the pair, passes the plain run and says nothing.
  ##
  ## AVRtest is built from source rather than installed — see doc/internals/avr.md.
  if not fileExists(avrSim):
    echo avrSim, " not found - skipping AVR encoder self-test ",
         "(build it: see doc/internals/avr.md)"
    return
  let gen = ("tests" / "native" / "bin" / "avr_selftest").addFileExt(ExeExt)
  exec "nim c --hints:off --warnings:off -o:" & gen & " tests/native/avr_selftest.nim"
  let elf = "tests" / "native" / "avr_selftest.elf"

  proc runImage(): (string, int) =
    var args = @["-q", "-mmcu=avr5", "-s", "32k", elf]
    runProgram(avrSim, args)

  exec quoteShell(gen) & " " & quoteShell(elf)
  let (output, code) = runImage()
  if code == timeoutExitCode:
    quit "FAILURE (TIMEOUT) AVR encoder self-test\n"
  if code != 0:
    quit "FAILURE AVR encoder self-test: check #" & $code &
         " produced the wrong value\n" & output &
         "\n(run `" & gen & " --list` to name the checks by index)"

  let (listing, listCode) = runProgram(gen, @["--list"])
  if listCode != 0: quit "FAILURE AVR encoder self-test: --list failed"
  let total = listing.strip.splitLines.len
  for i in 1 .. total:
    exec quoteShell(gen) & " " & quoteShell(elf) & " --mutate:" & $i
    let (_, mutCode) = runImage()
    if mutCode != i:
      quit "FAILURE AVR encoder self-test: check #" & $i &
           " does not detect its own mutation (exited " & $mutCode &
           ", expected " & $i & ") — it is passing vacuously"
  removeFile elf
  echo "AVR encoder self-test successful (", total,
       " checks, each verified to detect its own mutation)"


proc avrAsmTests() =
  ## Assemble hand-written AVR asm-NIF with nifasm and run the resulting firmware
  ## under AVRtest. This is the END-TO-END gate for the instruction selector: the
  ## encoder self-test proves the ENCODINGS, but only these exercise the operand
  ## model, the register-binding table, the relocation patching and the ELF32
  ## image together.
  ##
  ## Each fixture exits with a value it COMPUTED, so a wrong encoding shows up as
  ## a wrong exit code rather than as output that happens to look right.
  if not fileExists(avrSim):
    echo avrSim, " not found - skipping AVR assembler tests"
    return
  let nifasmExe = ("tests" / "native" / "bin" / "nifasm").addFileExt(ExeExt)
  const fixtures = [("hello_avr", 0, "Hello AVR\n"),
                    ("avr_alu", 158, ""),
                    ("avr_branch", 42, ""),
                    ("avr_loop", 45, ""),
                    ("avr_frame", 42, ""),
                    ("avr_call", 42, "")]
  var passed = 0
  for (stem, wantCode, wantOut) in fixtures:
    let src = "tests" / "native" / (stem & ".nif")
    let elf = "tests" / "native" / (stem & ".elf")
    exec quoteShell(nifasmExe) & " -o:" & quoteShell(elf) & " " & quoteShell(src)
    let (output, code) = runProgram(avrSim,
      @["-q", "-mmcu=avr5", "-s", "32k", elf])
    if code == timeoutExitCode:
      quit "FAILURE (TIMEOUT) avr " & stem & "\n"
    if code != wantCode:
      quit "FAILURE avr " & stem & ": exit " & $code & ", want " &
           $wantCode & "\n" & output
    if output != wantOut:
      quit "FAILURE avr " & stem & " output\nExpected: " & escape(wantOut) &
           "\nGot:      " & escape(output)
    removeFile elf
    inc passed
  echo passed, " / ", fixtures.len, " AVR assembler tests successful"


const rv32Qemu = "qemu-system-riscv32"
const rv32Args = ["-M", "virt", "-bios", "none",
                  "-display", "none", "-serial", "none", "-monitor", "none",
                  "-semihosting-config", "enable=on,target=native",
                  "-kernel"]
  ## The canonical RV32 runner. `-bios none` is load-bearing: without it QEMU
  ## loads OpenSBI first, which owns M-mode and enters the payload in S-mode —
  ## where `mstatus`, `mtvec` and the semihosting `ebreak` all behave differently
  ## from what a bare-metal image assumes.
  ##
  ## Unlike the Cortex-M runner this needs no `-chardev` routing, because nothing
  ## here writes to a semihosting console: each fixture reports by EXIT CODE.

proc rv32SelfTest() =
  ## Build the RV32 encoder's self-checking image and run it. The image computes
  ## ~106 expressions and exits with the 1-based index of the first whose result
  ## differs from the expected value, so a failure NAMES the broken encoding
  ## rather than just producing a wrong number somewhere.
  ##
  ## The same oracle argument as `thumb2SelfTest`: QEMU ships no disassembler in
  ## this configuration, but its DECODER is the one that will run whatever the
  ## backend emits. It also covers the branch relaxation and the `auipc`/`lui`
  ## relocation patchers, which a byte-comparison could not reach.
  let qemu = requiredExe(rv32Qemu, "the RV32 suites")
  if qemu.len == 0:
    echo rv32Qemu, " not found - skipping RV32 encoder self-test " &
         "(install: sudo apt-get install qemu-system-misc)"
    return
  let gen = ("tests" / "native" / "bin" / "rv32_selftest").addFileExt(ExeExt)
  exec "nim c --hints:off --warnings:off -o:" & gen & " tests/native/rv32_selftest.nim"
  let elf = "tests" / "native" / "rv32_selftest.elf"
  exec quoteShell(gen) & " " & quoteShell(elf)
  var args: seq[string] = @[]
  for a in rv32Args: args.add a
  args.add elf
  let (output, code) = runProgram(qemu, args)
  if code == timeoutExitCode:
    quit "FAILURE (TIMEOUT) RV32 encoder self-test\n" & output &
         "\n(a hang, not a wrong answer: an instruction trapped into an unset " &
         "`mtvec`. The usual cause is a floating-point instruction reached " &
         "before `mstatus.FS` was set — see `emitEnableFpu`.)"
  if code != 0:
    quit "FAILURE RV32 encoder self-test: check #" & $code &
         " produced the wrong value\n" & output &
         "\n(run `" & gen & " x.elf` to list the checks by index, or " &
         "`" & gen & " x.elf N` to build an image that stops after check N)"
  removeFile elf
  echo "RV32 encoder self-test successful (all checks passed)"


proc rv32AsmTests() =
  ## Assemble hand-written RV32 asm-NIF with nifasm and run the resulting firmware
  ## under QEMU. This is the END-TO-END gate for the instruction selector: the
  ## encoder self-test above proves the ENCODINGS, but only these exercise the
  ## operand model, the compare fusion, the register-binding table, the
  ## relocation patching and the ELF32 image together.
  ##
  ## Each fixture exits with a value it COMPUTED, so a wrong encoding shows up as
  ## a wrong exit code rather than as output that happens to look right. The
  ## branch and float fixtures go further and exit with the NUMBER of sub-checks
  ## that passed, so a failure narrows itself.
  let qemu = requiredExe(rv32Qemu, "the RV32 suites")
  if qemu.len == 0:
    echo rv32Qemu, " not found - skipping RV32 assembler tests"
    return
  let nifasmExe = ("tests" / "native" / "bin" / "nifasm").addFileExt(ExeExt)
  const fixtures = ["riscv32_alu", "riscv32_call", "riscv32_stackargs",
                    "riscv32_global", "riscv32_branch", "riscv32_float",
                    # a float param `(s10)`, a float result `(s10)` and an empty
                    # `(regs)` param in a typed signature: `(fmov (arg p0.0) …)`
                    # assigns, `(fmov (s10) (res ret.0))` binds (3+3+36 = 42)
                    "riscv32_float_sig"]
  var passed = 0
  for name in fixtures:
    let src = "tests" / "native" / (name & ".nif")
    let elf = "tests" / "native" / (name & ".elf")
    let (ao, ac) = execCmdEx(quoteShell(nifasmExe) & " -o:" & quoteShell(elf) &
                             " " & quoteShell(src))
    if ac != 0:
      quit "FAILURE (RV32 assemble) " & name & "\n" & ao
    var args: seq[string] = @[]
    for a in rv32Args: args.add a
    args.add elf
    let (output, code) = runProgram(qemu, args)
    if code == timeoutExitCode:
      quit "FAILURE (TIMEOUT) RV32 " & name & "\n" & output &
           "\n(a hang, not a wrong answer. On this target that usually means an " &
           "instruction trapped into an unset `mtvec`: a floating-point " &
           "instruction before `mstatus.FS` was set, or a stack access before " &
           "`sp` was — a RISC-V core establishes neither at reset.)"
    if code != 42:
      quit "FAILURE (RV32) " & name & ": exit code " & $code & ", expected 42\n" &
           output
    removeFile elf
    inc passed
  echo passed, " / ", fixtures.len, " RV32 assembler tests successful"


const rv32Quarantine = [
    "assembler_m", "semihost_writec", "interrupt_pendsv", "atomics"]

  ## Cortex-M fixtures the RV32 pass does not run, because this directory has its
  ## own version of each: `assembler_rv32`, `semihost_writec_rv32`,
  ## `interrupt_msip`, `atomics_rv32`. Every one of the four is a test whose
  ## content IS the machine — a register name, a breakpoint encoding, a trap
  ## model, an access width — so a shared fixture could only ever have tested one
  ## of the two targets. Argued in tests/native/arkham_rv32/README.md.

const rv32Rejections: seq[(string, string)] = @[
  # The `err_*` fixtures of `tests/native/arkham_m/`, judged by what RV32 says rather
  # than by what Cortex-M says. Four of the eight give an answer that is about
  # this target; the other four pin Cortex-M register NAMES and so are refused
  # here for the wrong reason ("`r0` is not a RV32 register"), which tests
  # nothing. Those want RV32-native fixtures — see `tests/native/arkham_rv32/README.md`.

  # A volatile access wider than one machine access. Identical reasoning and
  # identical wording to Cortex-M's: the rule is the ROW's, not the target's, and
  # this is the fixture that proves RV32 now reaches it at all — until `Rv32`
  # existed for a row to claim, the refusal came from "no RV32 lowering" three
  # steps earlier and said nothing about widths.
  ("err_volatile_wide", "must be ONE machine access"),
  # A register spelling from another target. The `{.assembler.}` mode's premise is
  # that a body names ONE machine, so the useful answer says which names this one
  # has — and on RV32 those are `x5`..`x7`, `x10`..`x30`.
  ("err_asm_foreign_reg", "is not a RV32 general-purpose register"),
]

const rv32OwnRejections: seq[(string, string)] = @[
  # RV32-NATIVE fixtures, in `tests/native/arkham_rv32/`. The four `err_asm_*` of
  # `tests/native/arkham_m/` that these replace pin Cortex-M register NAMES, so on this
  # target they are refused by the first arm of the cascade ("`r0` is not a RV32
  # general-purpose register") and never reach the rule they exist to test. A
  # fixture that fails for the wrong reason is worse than no fixture: it reports
  # green.
  #
  # Writing them found that `asmPinReg`'s cascade had a Thumb arm and an AArch64
  # `else`, and RV32 fell into the second — which answers about a different
  # register file. `x16`/`x17` are IP0/IP1 there and the ARGUMENT registers a6/a7
  # here; `x18` is the platform register there and the callee-saved home `s2`
  # here; the link-register message names `x30` in prose while `md.linkReg` is
  # `x1`. Confident sentences about the wrong register, on every one.
  ("err_asm_bridge_reg", "one of arkham's two staging bridges"),
  ("err_asm_param_reg", "is passed in x10 by this target's ABI"),
  ("err_asm_wide_stack", "a RV32 `.assembler` body moves one 4-byte word"),
  # Three with no Cortex-M counterpart, because the register file differs rather
  # than the rule: `x0` discards writes, `gp`/`tp` belong to the whole program,
  # and `s0` is kept off the file for a debugger's frame walk.
  ("err_asm_zero_reg", "reads as zero and discards every write"),
  ("err_asm_abi_reg", "reserved by the RISC-V ABI"),
  ("err_asm_frame_reg", "is the ABI's frame pointer"),
  ("err_asm_link_reg", "is the link register (`ra`)"),
  # The two interrupt rejections, in RV32's own vocabulary. They used to sit in
  # the list above asserting "is not supported yet" — the whole feature refused by
  # name — and became these the moment the trampoline table existed, which is
  # exactly the moment that entry said to revisit them.
  ("err_interrupt_unknown", "is not an interrupt of this target"),
  ("err_interrupt_dup", "a table word holds one jump"),
  # The width RV32 cannot do. `lr.w`/`sc.w` are the whole A extension on this XLEN
  # — no byte, halfword or doubleword form — so the one refusal this target owes
  # that the others do not is at the OTHER end of the range from Cortex-M's, which
  # turns away 64 bits for want of `ldrexd`.
  ("err_atomic_narrow", "no byte, halfword or doubleword form"),
]

proc rv32RejectionTests() =
  ## What RV32 turns away, checked BY MESSAGE. A refusal is behaviour: a
  ## diagnostic that silently changes wording is a diagnostic nobody is testing,
  ## and one that starts pointing at the wrong thing is worse than none.
  let arkham = ("tests" / "native" / "bin" / "arkham").addFileExt(ExeExt)
  for (name, expected) in rv32Rejections:
    execExpectFailure(quoteShell(arkham) & " --os:embedded --cpu:riscv32 -o:" &
                      quoteShell("tests" / "native" / "arkham_rv32" / (name & ".rej.nif")) &
                      " " & quoteShell("tests" / "native" / "arkham_m" / (name & ".c.nif")),
                      expected)
  for (name, expected) in rv32OwnRejections:
    execExpectFailure(quoteShell(arkham) & " --os:embedded --cpu:riscv32 -o:" &
                      quoteShell("tests" / "native" / "arkham_rv32" / (name & ".rej.nif")) &
                      " " & quoteShell("tests" / "native" / "arkham_rv32" / (name & ".c.nif")),
                      expected)
  echo rv32Rejections.len + rv32OwnRejections.len, " / ",
       rv32Rejections.len + rv32OwnRejections.len,
       " RV32 rejection tests successful (", rv32OwnRejections.len,
       " RV32-native)"

proc rv32CodegenTests() =
  ## The RV32 back end end to end: Leng in, exit code out.
  ##
  ## Run against `tests/native/arkham_m/` rather than a corpus of its own. The two
  ## targets are the same SHAPE — 32-bit word, `BlockFrame`, bare metal,
  ## semihosting exit — so a second copy of 138 fixtures would drift from the
  ## first rather than test anything it does not. Same argument the `linux_arm64`
  ## pass makes for reusing `tests/native/arkham`.
  let qemu = requiredExe(rv32Qemu, "the RV32 suites")
  if qemu.len == 0:
    echo rv32Qemu, " not found - skipping RV32 codegen tests"
    return
  let arkhamExe = ("tests" / "native" / "bin" / "arkham").addFileExt(ExeExt)
  let nifasmExe = ("tests" / "native" / "bin" / "nifasm").addFileExt(ExeExt)
  var passed = 0
  var total = 0
  for file in walkFiles("tests/native/arkham_m/*.c.nif"):
    let base = file.extractFilename.changeFileExt("").changeFileExt("")
    if base.startsWith("err_"): continue   # must NOT compile; see rv32RejectionTests
    if base in rv32Quarantine: continue
    inc total
    let asmNif = "tests" / "native" / "arkham_rv32" / (base & ".asm.nif")
    let elf = "tests" / "native" / "arkham_rv32" / (base & ".elf")
    let (ao, ac) = execCmdEx(quoteShell(arkhamExe) &
      " --os:embedded --cpu:riscv32 -o:" & quoteShell(asmNif) & " " & quoteShell(file))
    if ac != 0:
      quit "FAILURE (RV32 codegen) " & base & "\n" & ao
    let (no, nc) = execCmdEx(quoteShell(nifasmExe) & " -o:" & quoteShell(elf) &
                             " " & quoteShell(asmNif))
    if nc != 0:
      quit "FAILURE (RV32 assemble) " & base & "\n" & no
    var args: seq[string] = @[]
    for a in rv32Args: args.add a
    args.add elf
    let (output, code) = runProgram(qemu, args)
    let want = try: parseInt(readFile("tests/native/arkham_m" / (base & ".exitcode")).strip())
               except CatchableError: 0
    if code == timeoutExitCode:
      quit "FAILURE (TIMEOUT) RV32 codegen " & base & "\n" & output &
           "\n(a hang: an instruction trapped into an unset `mtvec`, or the " &
           "stack pointer the reset path set does not point at real memory.)"
    if code != want:
      quit "FAILURE (RV32 codegen) " & base & ": exit code " & $code &
           ", expected " & $want & "\n" & output
    removeFile asmNif
    removeFile elf
    inc passed
  # RV32-NATIVE positive fixtures, alongside the shared corpus. These are the ones
  # that cannot be shared because their content IS the machine: a `{.assembler.}`
  # body naming registers, a semihosting sequence. `tests/native/arkham_m`'s equivalents
  # stay quarantined rather than deleted — they are Cortex-M's versions of the same
  # tests, and both targets should keep theirs.
  var native = 0
  for file in walkFiles("tests/native/arkham_rv32/*.c.nif"):
    let base = file.extractFilename.changeFileExt("").changeFileExt("")
    if base.startsWith("err_"): continue          # rejection fixtures; see below
    if base == "popcount_intrinsic" and not popcountRv32: continue
    inc native
    let asmNif = "tests" / "native" / "arkham_rv32" / (base & ".asm.nif")
    let elf = "tests" / "native" / "arkham_rv32" / (base & ".elf")
    let (ao, ac) = execCmdEx(quoteShell(arkhamExe) &
      " --os:embedded --cpu:riscv32 -o:" & quoteShell(asmNif) & " " & quoteShell(file))
    if ac != 0: quit "FAILURE (RV32 native codegen) " & base & "\n" & ao
    let (no, nc) = execCmdEx(quoteShell(nifasmExe) & " -o:" & quoteShell(elf) &
                             " " & quoteShell(asmNif))
    if nc != 0: quit "FAILURE (RV32 native assemble) " & base & "\n" & no
    var args: seq[string] = @[]
    for a in rv32Args: args.add a
    args.add elf
    let (output, code) = runProgram(qemu, args)
    let want = try: parseInt(readFile("tests/native/arkham_rv32" / (base & ".exitcode")).strip())
               except CatchableError: 0
    if code == timeoutExitCode:
      quit "FAILURE (TIMEOUT) RV32 native " & base & "\n" & output
    if code != want:
      quit "FAILURE (RV32 native) " & base & ": exit code " & $code &
           ", expected " & $want & "\n" & output
    let outFile = "tests" / "native" / "arkham_rv32" / (base & ".output")
    if fileExists(outFile) and output != readFile(outFile):
      quit "FAILURE (RV32 native output) " & base & "\ngot:\n" & output &
           "want:\n" & readFile(outFile)
    removeFile asmNif
    removeFile elf
  echo passed, " / ", total, " RV32 codegen tests successful (",
       rv32Quarantine.len, " quarantined — see tests/native/arkham_rv32/README.md), plus ",
       native, " RV32-native"


proc rv32ZbbTests() =
  ## The shared 32/64-bit popcount fixture on RV32, twice: the baseline
  ## RV32IMAFD run must use the SWAR fallback, and `--cpuExtension:zbb` must select
  ## `cpop` and run on a QEMU CPU that has the extension. The clz and ctz
  ## fixtures then check both directions too: baseline selects the SWAR
  ## fallback, Zbb selects `clz`.
  let qemu = requiredExe(rv32Qemu, "the RV32 bit-builtin tests")
  if qemu.len == 0:
    echo rv32Qemu, " not found - skipping the RV32 bit-builtin tests"
    return
  let arkhamExe = ("tests" / "native" / "bin" / "arkham").addFileExt(ExeExt)
  let nifasmExe = ("tests" / "native" / "bin" / "nifasm").addFileExt(ExeExt)
  for zbb in [false, true]:
    let label = if zbb: "Zbb" else: "baseline"
    let stem = "tests" / "native" / "arkham_rv32" / ("popcount_" & label)
    let asmNif = stem & ".asm.nif"
    let elf = stem & ".elf"
    let feature = if zbb: " --cpuExtension:zbb" else: ""
    let (ao, ac) = execCmdEx(quoteShell(arkhamExe) &
      " --os:embedded --cpu:riscv32" & feature & " -o:" & quoteShell(asmNif) &
      " " & quoteShell("tests" / "native" / "arkham" / "popcount_builtins.c.nif"))
    if ac != 0:
      quit "FAILURE (RV32 " & label & " codegen)\n" & ao
    let hasCpop = "(cpop" in readFile(asmNif)
    if hasCpop != zbb:
      quit "FAILURE (RV32 " & label & " codegen): cpop selection was " & $hasCpop
    let (no, nc) = execCmdEx(quoteShell(nifasmExe) & " -o:" & quoteShell(elf) &
                             " " & quoteShell(asmNif))
    if nc != 0:
      quit "FAILURE (RV32 " & label & " assemble)\n" & no
    var args: seq[string] = @[]
    for a in rv32Args: args.add a
    args.add elf
    if zbb:
      args.add "-cpu"
      args.add "rv32,zbb=on"
    let (output, code) = runProgram(qemu, args)
    if code == timeoutExitCode:
      quit "FAILURE (TIMEOUT) RV32 " & label & " popcount\n" & output
    if code != 72:
      quit "FAILURE (RV32 " & label & " popcount): exit code " & $code &
           ", expected 72\n" & output
    removeFile asmNif
    removeFile elf
  for zbb in [false, true]:
    let label = if zbb: "Zbb" else: "baseline"
    let stem = "tests" / "native" / "arkham_rv32" / ("clz_" & label)
    let asmNif = stem & ".asm.nif"
    let elf = stem & ".elf"
    let feature = if zbb: " --cpuExtension:zbb" else: ""
    let (ao, ac) = execCmdEx(quoteShell(arkhamExe) &
      " --os:embedded --cpu:riscv32" & feature & " -o:" & quoteShell(asmNif) &
      " " & quoteShell("tests" / "native" / "arkham" / "clz_builtins.c.nif"))
    if ac != 0:
      quit "FAILURE (RV32 " & label & " clz codegen)\n" & ao
    let hasClz = "(clz" in readFile(asmNif)
    if hasClz != zbb:
      quit "FAILURE (RV32 " & label & " clz codegen): clz selection was " & $hasClz
    let (no, nc) = execCmdEx(quoteShell(nifasmExe) & " -o:" & quoteShell(elf) &
                             " " & quoteShell(asmNif))
    if nc != 0:
      quit "FAILURE (RV32 " & label & " clz assemble)\n" & no
    var args: seq[string] = @[]
    for a in rv32Args: args.add a
    args.add elf
    if zbb:
      args.add "-cpu"
      args.add "rv32,zbb=on"
    let (output, code) = runProgram(qemu, args)
    if code == timeoutExitCode:
      quit "FAILURE (TIMEOUT) RV32 " & label & " clz\n" & output
    if code != 85:
      quit "FAILURE (RV32 " & label & " clz): exit code " & $code &
           ", expected 85\n" & output
    removeFile asmNif
    removeFile elf
  for zbb in [false, true]:
    let label = if zbb: "Zbb" else: "baseline"
    let stem = "tests" / "native" / "arkham_rv32" / ("ctz_" & label)
    let asmNif = stem & ".asm.nif"
    let elf = stem & ".elf"
    let feature = if zbb: " --cpuExtension:zbb" else: ""
    let (ao, ac) = execCmdEx(quoteShell(arkhamExe) &
      " --os:embedded --cpu:riscv32" & feature & " -o:" & quoteShell(asmNif) &
      " " & quoteShell("tests" / "native" / "arkham" / "ctz_builtins.c.nif"))
    if ac != 0:
      quit "FAILURE (RV32 " & label & " ctz codegen)\n" & ao
    let hasClz = "(clz" in readFile(asmNif)
    if hasClz != zbb:
      quit "FAILURE (RV32 " & label & " ctz codegen): clz selection was " & $hasClz
    let (no, nc) = execCmdEx(quoteShell(nifasmExe) & " -o:" & quoteShell(elf) &
                             " " & quoteShell(asmNif))
    if nc != 0:
      quit "FAILURE (RV32 " & label & " ctz assemble)\n" & no
    var args: seq[string] = @[]
    for a in rv32Args: args.add a
    args.add elf
    if zbb:
      args.add "-cpu"
      args.add "rv32,zbb=on"
    let (output, code) = runProgram(qemu, args)
    if code == timeoutExitCode:
      quit "FAILURE (TIMEOUT) RV32 " & label & " ctz\n" & output
    if code != 137:
      quit "FAILURE (RV32 " & label & " ctz): exit code " & $code &
           ", expected 137\n" & output
    removeFile asmNif
    removeFile elf
  echo "6 / 6 RV32 bit-builtin tests successful"

const rv32StressLevel = 2
  ## `ARKHAM_STRESS=k` for the RV32 pass below. TWO, and the number is
  ## `EmitterBridgeDemand` — the same relation `StagingFloor` states for x86-64.
  ##
  ## It was one while RV32 reserved three bridges: the emitter's reserved bridges
  ## are never shrunk by the stress mode, so a spare one absorbed the case where
  ## the pools had nothing left for a scratch that could have used either. Spending
  ## the third (see `machine_rv32.ProduceBridge`) removed that absorber, and `k=1`
  ## — which leaves ONE temp — then describes a machine below what the emitter is
  ## written against: `array2d` reaches an `(at …)` whose stride scratch finds no
  ## pool register, takes a bridge, and leaves an enclosed step with none while
  ## `produceIntoMem` holds the other.
  ##
  ## That is a demand statement, not a finding, which is exactly what `StagingFloor`
  ## says about `k=1` on x86-64. `k=2` is the real floor: the pools must be able to
  ## offer at least as many registers as one emitter step may hold at once.
  ## Verified at k=2,3,4,6,8 and unstressed — 122/122 at every one.

proc rv32StressTests(moves = "") =
  ## The RV32 corpus again with the register file starved, against a
  ## `-d:arkhamStress` binary of its own so a stray environment variable cannot
  ## perturb the shipped `bin/arkham`.
  ##
  ## This pass is what makes the I1/I2 bridge-budget assertions LIVE. `BridgeCheck`
  ## compiles them out of a release build, so the shipped binary the codegen pass
  ## above runs never evaluates one; `-d:arkhamStress` compiles them in, and this
  ## is the only pass on this host that runs such a binary. Without it the check
  ## is written down and never executed.
  ##
  ## The fixtures' own `.exitcode` files stay the oracle. Fewer registers may cost
  ## performance or reach a documented out-of-registers refusal, but can never
  ## legitimately change what a program computes — so a changed answer here is a
  ## codegen bug by construction. That is the half a totality argument cannot
  ## supply: it proves a register is always available, not that the value arriving
  ## in it is the right one.
  let qemu = requiredExe(rv32Qemu, "the RV32 suites")
  if qemu.len == 0:
    echo rv32Qemu, " not found - skipping RV32 stress tests"
    return
  exec "nim c --hints:off -d:arkhamStress -o:tests/native/bin/arkham_stress src/arkham/arkham.nim"
  let arkhamExe = ("tests" / "native" / "bin" / "arkham_stress").addFileExt(ExeExt)
  let nifasmExe = ("tests" / "native" / "bin" / "nifasm").addFileExt(ExeExt)
  putEnv("ARKHAM_STRESS", $rv32StressLevel)
  putEnv("ARKHAM_STRESS_MOVES", moves)
  var passed = 0
  var total = 0
  for file in walkFiles("tests/native/arkham_m/*.c.nif"):
    let base = file.extractFilename.changeFileExt("").changeFileExt("")
    if base.startsWith("err_"): continue   # must NOT compile
    if base in rv32Quarantine: continue
    inc total
    let asmNif = "tests" / "native" / "arkham_rv32" / (base & ".stress.nif")
    let elf = "tests" / "native" / "arkham_rv32" / (base & ".stress.elf")
    let (ao, ac) = execCmdEx(quoteShell(arkhamExe) &
      " --os:embedded --cpu:riscv32 -o:" & quoteShell(asmNif) & " " & quoteShell(file))
    if ac != 0:
      quit "FAILURE (RV32 stress codegen) " & base & "\n" & ao
    let (no, nc) = execCmdEx(quoteShell(nifasmExe) & " -o:" & quoteShell(elf) &
                             " " & quoteShell(asmNif))
    if nc != 0:
      quit "FAILURE (RV32 stress assemble) " & base & "\n" & no
    var args: seq[string] = @[]
    for a in rv32Args: args.add a
    args.add elf
    let (output, code) = runProgram(qemu, args)
    let want = try: parseInt(readFile("tests/native/arkham_m" / (base & ".exitcode")).strip())
               except CatchableError: 0
    if code == timeoutExitCode:
      quit "FAILURE (TIMEOUT) RV32 stress " & base & "\n" & output
    if code != want:
      quit "FAILURE (RV32 stress) " & base & ": exit code " & $code &
           ", expected " & $want & " at ARKHAM_STRESS=" & $rv32StressLevel &
           "\n" & output
    removeFile asmNif
    removeFile elf
    inc passed
  putEnv("ARKHAM_STRESS", "")
  delEnv("ARKHAM_STRESS_MOVES")
  echo passed, " / ", total, " RV32 stress tests successful (ARKHAM_STRESS=",
       rv32StressLevel, (if moves.len > 0: ", moves=" & moves else: ""),
       ", I1/I2 bridge-budget assertions compiled in)"


proc arkhamAvrTests() =
  ## The AVR Leng corpus: `arkham -a:avr` → `nifasm` → AVRtest, checking each
  ## fixture's exit code against its `.exitcode` file — the same oracle every
  ## other target's corpus uses.
  if not fileExists(avrSim):
    echo avrSim, " not found - skipping arkham AVR tests"
    return
  let arkhamExe = ("tests" / "native" / "bin" / "arkham").addFileExt(ExeExt)
  let nifasmExe = ("tests" / "native" / "bin" / "nifasm").addFileExt(ExeExt)
  var passed = 0
  var total = 0
  for file in walkFiles("tests/native/arkham_avr/*.c.nif"):
    inc total
    let stem = file.extractFilename.changeFileExt("").changeFileExt("")
    let asmFile = "tests" / "native" / "arkham_avr" / (stem & ".asm.nif")
    let elf = "tests" / "native" / "arkham_avr" / (stem & ".elf")
    exec quoteShell(arkhamExe) & " -a:avr -o:" & quoteShell(asmFile) & " " &
         quoteShell(file)
    exec quoteShell(nifasmExe) & " -o:" & quoteShell(elf) & " " & quoteShell(asmFile)
    let (output, code) = runProgram(avrSim, @["-q", "-mmcu=avr5", "-s", "32k", elf])
    if code == timeoutExitCode:
      quit "FAILURE (TIMEOUT) arkham avr " & stem & "\n"
    let want = parseInt(readFile("tests" / "native" / "arkham_avr" / (stem & ".exitcode")).strip)
    if code != want:
      quit "FAILURE arkham avr " & stem & ": exit " & $code & ", want " & $want &
           "\n" & output
    removeFile asmFile
    removeFile elf
    inc passed
  echo passed, " / ", total, " arkham AVR tests successful"


proc arkhamAvrRejections() =
  ## A partial backend is only safe to ship if the gap is a DIAGNOSTIC rather
  ## than a wrong answer, and this backend's gap is wide. So the diagnostics are
  ## what these pin: each input names a construct the emitter does not implement,
  ## and the refusal has to say which one and where to look.
  let arkhamExe = ("tests" / "native" / "bin" / "arkham").addFileExt(ExeExt)
  const cases = [
    # A 32-bit value. The failure a user is most likely to hit, because the
    # frontend's default `int` is wider than this machine's word — and the one
    # that must never be silently truncated, since every load and store the
    # emitter writes moves exactly two bytes.
    ("tests/native/arkham_m/leafret.c.nif", "32 bits wide"),
    # A 32-bit result, in its own file rather than borrowed from another
    # corpus — the width refusal is the one a user meets first and it should not
    # depend on what some other target's fixtures happen to contain.
    ("tests/native/arkham_avr_reject/wide.c.nif", "32 bits wide"),
    # A shift by a value rather than a constant. Refused for what the MACHINE is
    # — there is no variable-shift instruction — not for a missing feature.
    ("tests/native/arkham_avr_reject/varshift.c.nif", "variable-shift"),
    # A syscall. Refused for what it IS rather than as an unimplemented feature:
    # a firmware image has no OS underneath it, on this target or any other.
    ("tests/native/arkham/hello.c.nif", "no OS to call into"),
    # An AGGREGATE global. Refused because its initial IMAGE would have to ship
    # in flash and be copied into SRAM at startup — a scalar's initial value is
    # a store the entry proc emits, and an array's would be hundreds of them.
    ("tests/native/arkham_avr_reject/gvar_aggr.c.nif", "is an aggregate"),
    # An aggregate parameter passed by REFERENCE whose pointer the allocator put
    # in an ordinary pair. Refused for what the MACHINE is: only X, Y and Z
    # address memory here, and the staging would have to happen inside a memory
    # operand — which is not a place instructions can be emitted.
    ("tests/native/arkham_avr_reject/aggr_byref_pair.c.nif", "only X, Y and Z")]
  var passed = 0
  for (file, want) in cases:
    let (output, code) = runProgram(arkhamExe,
      @["-a:avr", "-o:" & (getTempDir() / "avr_reject.asm.nif"), file])
    if code == 0:
      quit "FAILURE arkham avr rejection: " & file & " was ACCEPTED"
    if not output.contains(want):
      quit "FAILURE arkham avr rejection: " & file & "\nexpected to mention: " &
           want & "\ngot: " & output
    inc passed
  echo passed, " / ", cases.len, " arkham AVR rejection tests successful"


proc undeclaredStaticAddrTests() =
  ## A bare-metal image has no extern to bind: arkham declares none there, and
  ## nifasm must refuse static data that holds the address of one. Skipping the
  ## initializer would leave a nil proc in the image. The three fixtures are a
  ## scalar global, a field of an object global and a field of a const.
  let bin = "tests" / "native" / "bin"
  let arkhamExe = (bin / "arkham").addFileExt(ExeExt)
  let nifasmExe = (bin / "nifasm").addFileExt(ExeExt)
  var passed = 0
  for cpu in ["arm32", "riscv32", "amd64"]:
    for form in ["gvar", "field", "const"]:
      let asmFile = getTempDir() / ("static_extern_" & form & "." & cpu & ".asm.nif")
      exec quoteShell(arkhamExe) & " --os:embedded --cpu:" & cpu & " -o:" & quoteShell(asmFile) &
           " " & quoteShell("tests" / "native" / ("static_extern_" & form & ".c.nif"))
      execExpectFailure(quoteShell(nifasmExe) & " -o:" & quoteShell(asmFile & ".out") & " " &
                        quoteShell(asmFile), "`memcmpv.0` is not declared for this target")
      removeFile asmFile
      inc passed
  echo passed, " / 9 undeclared static address tests successful"

proc cortexMAsmTests() =
  ## Assemble hand-written Cortex-M asm-NIF with nifasm and run the resulting
  ## firmware under QEMU. This is the END-TO-END gate for the instruction
  ## selector: the encoder self-test above proves the ENCODINGS, but only these
  ## exercise the operand model, the register-binding table, the relocation
  ## patching and the ELF32 image together.
  ##
  ## Each fixture exits with a value it COMPUTED, so a wrong encoding shows up as
  ## a wrong exit code rather than as output that happens to look right.
  let qemu = requiredExe(cortexMQemu, "the Cortex-M suites")
  if qemu.len == 0:
    echo cortexMQemu, " not found - skipping Cortex-M assembler tests"
    return
  let nifasmExe = ("tests" / "native" / "bin" / "nifasm").addFileExt(ExeExt)
  const fixtures = [("hello_cortex_m", 0, "Hello Cortex-M\n"),
                    ("cortex_m_alu", 42, ""),
                    ("cortex_m_call", 42, ""),
                    ("cortex_m_stackargs", 42, ""),
                    ("cortex_m_global", 42, ""),
                    ("cortex_m_aggr", 42, ""),
                    # the Cortex-M twin of `riscv32_float_sig` (FPv4-SP: `(s0)`)
                    ("cortex_m_float_sig", 42, "")]
  var passed = 0
  for (stem, wantCode, wantOut) in fixtures:
    let src = "tests" / "native" / (stem & ".nif")
    let elf = "tests" / "native" / (stem & ".elf")
    exec quoteShell(nifasmExe) & " -o:" & quoteShell(elf) & " " & quoteShell(src)
    var args: seq[string] = @[]
    for a in cortexMArgs: args.add a
    args.add elf
    let (output, code) = runProgram(qemu, args)
    if code == timeoutExitCode:
      quit "FAILURE (TIMEOUT) cortex-m " & stem & "\n"
    if code != wantCode:
      quit "FAILURE cortex-m " & stem & ": exit " & $code & ", want " &
           $wantCode & "\n" & output
    if output != wantOut:
      quit "FAILURE cortex-m " & stem & " output\nExpected: " & escape(wantOut) &
           "\nGot:      " & escape(output)
    removeFile elf
    inc passed
  echo passed, " / ", fixtures.len, " Cortex-M assembler tests successful"


const cortexMRejections: seq[(string, string)] = @[
  # A name this target has no such thing as. WHICH names exist is arkham's
  # question by design — sem deliberately does not ask — so this is the only
  # place the answer can be given, and it is given BY NAME.
  ("err_interrupt_unknown", "is not an interrupt of this target"),
  # Two handlers for one entry. A table word holds one address, so the second
  # would silently win; refusing is the only reading that is not a coin toss.
  ("err_interrupt_dup", "a table word holds one address"),
  # A volatile access wider than one machine access. Splitting it into halves is
  # two accesses, which is not what a device register was asked for — and the
  # 64-bit path exists on this target, so nothing but the row's meaning stops it.
  ("err_volatile_wide", "must be ONE machine access"),
  # ── `{.assembler.}` pins (doc/intrinsics.md §8) ────────────────────────────
  # Arkham owns these rules outright — nimony's sem only forwards the pragmas —
  # and every one of them is target-specific, which is precisely why the Arm mode
  # needs its own rejection coverage rather than inheriting x86-64's.
  #
  # A register spelling from the other target. It is the mode's premise that a
  # body names ONE machine, so the useful answer says which names this one has.
  ("err_asm_foreign_reg", "is not a Cortex-M general-purpose register"),
  # r12 is nifasm's operand-folding scratch, written at sites arkham never sees:
  # a value pinned there dies to an instruction the code generator did not emit.
  ("err_asm_scratch_reg", "is the assembler's own scratch"),
  # r10/r11 are arkham's staging bridges, and r8/r9 its produce bridge and
  # indirect-result pointer. All four are callee-saved under AAPCS32 but absent
  # from `md.intCalleeSaved`, so the prologue saves none of them — a pin there
  # destroys the caller's value with no local symptom.
  ("err_asm_bridge_reg", "staging bridges"),
  # A frame slot wider than the machine word. A 64-bit `(s)` slot would be a
  # 64-bit-typed access, which nifasm refuses on this target — naming the LOCAL
  # here beats pointing at a `(mov …)` the user never wrote.
  ("err_asm_wide_stack", "moves one 4-byte word at a time"),
  # A pin that contradicts the ABI. In an `.assembler` proc a location
  # constraint is an assertion, not a request, so the two must agree.
  ("err_asm_param_reg", "is passed in r0 by this target's ABI"),
]

proc cortexMInterruptTests() =
  ## The two ways to name an interrupt handler wrong. The POSITIVE path is
  ## `tests/native/arkham_m/interrupt_pendsv`, which pends PendSV through ICSR and exits
  ## with what the handler wrote — so it runs the table, the Thumb bit and the
  ## handler's return, not just the emission.
  let arkham = ("tests" / "native" / "bin" / "arkham").addFileExt(ExeExt)
  var passed = 0
  for (name, expected) in cortexMRejections:
    execExpectFailure(quoteShell(arkham) & " -a:cortex_m -o:" &
                      quoteShell("tests" / "native" / "arkham_m" / (name & ".rej.nif")) &
                      " " & quoteShell("tests" / "native" / "arkham_m" / (name & ".c.nif")),
                      expected)
    inc passed
  echo passed, " / ", cortexMRejections.len, " Cortex-M interrupt/volatile rejection tests successful"


proc cortexMLayoutTests() =
  ## `--layout:<board.nif>` — the file that replaced a command-line namespace it
  ## had outgrown. Regions are a LIST, a stack slot has a size and a count and a
  ## thread-local reservation, and none of that survives being flattened into
  ## `--flag:value` pairs.
  ##
  ## What is checked is that the FILE reaches the IMAGE, which means reading the
  ## two words a cold core reads and the segment addresses back out of the ELF.
  ## Running is not enough on its own: an image that ignored the file entirely
  ## would still exit 42 from its compiled-in defaults.
  let qemu = requiredExe(cortexMQemu, "the Cortex-M suites")
  if qemu.len == 0:
    echo cortexMQemu, " not found - skipping Cortex-M layout tests"
    return
  let arkham = ("tests" / "native" / "bin" / "arkham").addFileExt(ExeExt)
  let nifasmExe = ("tests" / "native" / "bin" / "nifasm").addFileExt(ExeExt)
  let workDir = "tests" / "native" / "arkham_m" / "nimcache_m"
  createDir workDir
  let src = "tests" / "native" / "arkham_m" / "global_data_init.c.nif"
  var passed = 0

  proc u32At(img: string; off: int): uint32 =
    for i in countdown(3, 0): result = (result shl 8) or uint32(img[off + i].byte)

  proc build(board, stem: string): string =
    let asmNif = workDir / (stem & ".asm.nif")
    let elf = workDir / (stem & ".elf")
    exec quoteShell(arkham) & " -a:cortex_m --layout:" & quoteShell(board) &
         " -o:" & quoteShell(asmNif) & " " & quoteShell(src)
    exec quoteShell(nifasmExe) & " -o:" & quoteShell(elf) & " " & quoteShell(asmNif)
    result = elf

  # ── 1. the MPS2 board: placed from the file, and RUNS ──
  let mpsElf = build("tests" / "native" / "layout" / "mps2.nif", "layout_mps2")
  var args: seq[string] = @[]
  for a in cortexMArgs: args.add a
  args.add mpsElf
  let (mout, mcode) = runProgram(qemu, args)
  if mcode != 42:
    quit "FAILURE cortex-m layout: mps2 board exited " & $mcode & "\n" & mout
  block:
    let img = readFile(mpsElf)
    # 16 bytes of globals, then a 16K heap, then the stacks rounded UP to the 8K
    # slot size — 0x20006000 — so slot 0's top is 0x20008000 and SP starts below
    # the 256-byte thread-local reservation at its top.
    let msp = u32At(img, int(u32At(img, 52 + 4)))
    if msp != 0x20007F00'u32:
      quit "FAILURE cortex-m layout: mps2 initial MSP 0x" & toHex(msp, 8) &
           ", want 0x20007F00 (globals + heap + slot - tls)"
  inc passed

  # ── 2. a DIFFERENT board moves everything ──
  # An STM32F407: flash at 0x08000000, 128K of SRAM, a 32K heap and a 512-byte
  # reservation. Nothing here can come from a compiled-in default.
  let stmElf = build("tests" / "native" / "layout" / "stm32f407.nif", "layout_stm32")
  block:
    let img = readFile(stmElf)
    let flashV = u32At(img, 52 + 8)
    let msp = u32At(img, int(u32At(img, 52 + 4)))
    if flashV != 0x08000000'u32:
      quit "FAILURE cortex-m layout: stm32 text at 0x" & toHex(flashV, 8)
    if msp != 0x2000BE00'u32:
      quit "FAILURE cortex-m layout: stm32 initial MSP 0x" & toHex(msp, 8) &
           ", want 0x2000BE00"
    # THE POINT of that unchanged number: this board also carries a `(noinit …)`
    # row, and the region comes off the FAR END of sram. If it were taken from
    # anywhere the globals, the heap or the stacks are placed, this MSP would have
    # moved — so an unmoved MSP is what says the reservation is disjoint from
    # everything else rather than merely declared.
    #
    # And the SRAM segment — the bytes the startup code establishes — must END
    # below it. That is the part that cannot be shown by running: QEMU hands the
    # guest zeroed RAM, so a zero loop that DID reach the region would look
    # exactly like one that did not.
    let ramVaddr = u32At(img, 52 + 32 + 8)
    let ramMemSz = u32At(img, 52 + 32 + 20)
    let noinitBase = 0x20020000'u32 - 256'u32
    if ramVaddr + ramMemSz > noinitBase:
      quit "FAILURE cortex-m layout: the startup code establishes 0x" &
           toHex(ramVaddr, 8) & "+" & $ramMemSz & ", which reaches the noinit " &
           "region at 0x" & toHex(noinitBase, 8)
  inc passed

  # ── 3. the heap the layout reserved, read back by the code that uses it ──
  # `HeapStart`/`HeapSize` are link-time constants the image writer patches, and
  # they are how `osalloc` gets pages on a target with no OS to ask. The probe
  # exits with `heapStart - ramBase`, so a wrong ADDRESS is a wrong exit code
  # rather than a crash somewhere later; a wrong SIZE exits 12.
  block:
    let asmNif = workDir / "heap_probe.asm.nif"
    let elf = workDir / "heap_probe.elf"
    exec quoteShell(arkham) & " -a:cortex_m --layout:" &
         quoteShell("tests" / "native" / "layout" / "mps2.nif") & " -o:" & quoteShell(asmNif) &
         " " & quoteShell("tests" / "native" / "layout" / "heap_probe.c.nif")
    exec quoteShell(nifasmExe) & " -o:" & quoteShell(elf) & " " & quoteShell(asmNif)
    var hargs: seq[string] = @[]
    for a in cortexMArgs: hargs.add a
    hargs.add elf
    let (hout, hcode) = runProgram(qemu, hargs)
    if hcode == 12:
      quit "FAILURE cortex-m layout: HeapSize is not the 16K the board reserved"
    if hcode != 0:
      quit "FAILURE cortex-m layout: heap starts " & $hcode & " bytes above the " &
           "RAM base; this module has no globals, so it should start AT it\n" & hout
  # Without a layout there is no reserved heap to name, and saying so beats
  # answering with a compiled-in default.
  execExpectFailure(quoteShell(arkham) & " -a:cortex_m -o:" &
                    quoteShell(workDir / "x.asm.nif") & " " &
                    quoteShell("tests" / "native" / "layout" / "heap_probe.c.nif"),
                    "needs a board layout")
  inc passed

  # ── 4. what the file refuses ──
  # The power-of-two rule is the one the whole thread-local scheme rests on: a
  # thread reaches its own slot by masking SP with the slot size.
  let bad = workDir / "bad_layout.nif"
  proc reject(edit: (string, string); expected: string) =
    var t = readFile("tests" / "native" / "layout" / "mps2.nif")
    t = t.replace(edit[0], edit[1])
    writeFile(bad, t)
    execExpectFailure(quoteShell(arkham) & " -a:cortex_m --layout:" & quoteShell(bad) &
                      " -o:" & quoteShell(workDir / "x.asm.nif") & " " & quoteShell(src),
                      expected)
  reject(("(kilobytes 8)", "(kilobytes 5)"), "power of two")
  reject(("(startAddress 536870912)", "(startAddress 0)"), "overlap")
  reject(("(bytes 256)", "(kilobytes 8)"), "fills the whole stack slot")
  reject(("(core 0)", "(core 3)"), "outside the 1 slot")
  reject(("(kilobytes 16)", "16"), "expected a size")
  # A file that says nothing about where the image ships is not a layout with a
  # default — it is a layout with a hole in it.
  reject((" (flash (startAddress 0) (megabytes 4))\n", ""),
         "nothing says where the image ships")
  # A heap that does not fit is a LINK-time fact — arkham cannot know how many
  # bytes of globals the module has — so this one is nifasm's to refuse.
  block:
    var t = readFile("tests" / "native" / "layout" / "mps2.nif")
    t = t.replace("(kilobytes 16)", "(kilobytes 512)")
    writeFile(bad, t)
    let asmNif = workDir / "toobig.asm.nif"
    exec quoteShell(arkham) & " -a:cortex_m --layout:" & quoteShell(bad) &
         " -o:" & quoteShell(asmNif) & " " & quoteShell(src)
    execExpectFailure(quoteShell(nifasmExe) & " -o:" & quoteShell(workDir / "x.elf") &
                      " " & quoteShell(asmNif), "does not fit")
  # ── 5. the region kept back from the startup code ──
  # `(noinit …)` is bytes at the top of `sram` that nothing establishes at reset,
  # for the one thing that must NOT be established: a record written by the run
  # that failed and read by the run after it.
  #
  # What is checked here is the ADDRESS and the SIZE, from the code that would
  # use them. Running proves less than it looks on this target — a reset the
  # image ignored entirely would still exit 0 — so the disjointness claim is made
  # in section 2 against the ELF, and the RESERVATION is proved by the rejection
  # below rather than by anything a passing run shows.
  block:
    let board = "tests" / "native" / "layout" / "mps2_noinit.nif"
    let asmNif = workDir / "noinit_probe.asm.nif"
    let elf = workDir / "noinit_probe.elf"
    exec quoteShell(arkham) & " -a:cortex_m --layout:" & quoteShell(board) &
         " -o:" & quoteShell(asmNif) & " " &
         quoteShell("tests" / "native" / "layout" / "noinit_probe.c.nif")
    exec quoteShell(nifasmExe) & " -o:" & quoteShell(elf) & " " & quoteShell(asmNif)
    var nargs: seq[string] = @[]
    for a in cortexMArgs: nargs.add a
    nargs.add elf
    let (nout, ncode) = runProgram(qemu, nargs)
    case ncode
    of 12: quit "FAILURE cortex-m noinit: NoinitSize is not the 256 bytes reserved"
    of 13: quit "FAILURE cortex-m noinit: NoinitStart is not 0x2000FF00 — the " &
                "region is not the top 256 bytes of the 64K region at 0x20000000"
    of 14: quit "FAILURE cortex-m noinit: the region did not hold what was stored " &
                "in it, so it is not RAM the image owns"
    of 0: discard
    else: quit "FAILURE cortex-m noinit: probe exited " & $ncode & "\n" & nout
  # The four region rows with their results homed in stack slots (eight more
  # values live across a call). A slot-homed result goes through a fresh temp,
  # and the rows' lowering once skipped that temp's binding, emitting
  # `(mov (r4) (heapsize))` — an untyped raw register nifasm cannot check. No
  # assert catches it on this target (Cortex-M has no pure-scratch pool, so the
  # `emReg` check is vacuous), hence the textual check on the emission (#288).
  block:
    let board = "tests" / "native" / "layout" / "mps2_noinit.nif"
    let asmNif = workDir / "region_rows_spilled.asm.nif"
    let elf = workDir / "region_rows_spilled.elf"
    exec quoteShell(arkham) & " -a:cortex_m --layout:" & quoteShell(board) &
         " -o:" & quoteShell(asmNif) & " " &
         quoteShell("tests" / "native" / "layout" / "region_rows_spilled.c.nif")
    let flat = readFile(asmNif).splitWhitespace.join(" ")
    for kw in ["heapstart", "heapsize", "noinitstart", "noinitsize"]:
      for r in 0 .. 12:
        if ("(mov (r" & $r & ") (" & kw & "))") in flat:
          quit "FAILURE cortex-m region rows: `(" & kw & ")` lands in a raw, " &
               "unbound (r" & $r & ") — the row's result temp was never bound"
    exec quoteShell(nifasmExe) & " -o:" & quoteShell(elf) & " " & quoteShell(asmNif)
    var rargs: seq[string] = @[]
    for a in cortexMArgs: rargs.add a
    rargs.add elf
    let (rout, rcode) = runProgram(qemu, rargs)
    if rcode != 0:
      quit "FAILURE cortex-m region rows: probe exited " & $rcode &
           " (12 heap size, 13 noinit size, 14 noinit start, 15 heap start, " &
           "16 the values live across the call)\n" & rout
  inc passed
  # THE test that the reservation is real. 36K of noinit still passes arkham's
  # whole-file check (8K of stacks plus a 16K heap plus 36K fits in 64K), and it
  # is only at link time — where the globals and the slot-size rounding are known
  # — that the stacks are seen to run into it. Were the region merely declared and
  # not reserved, this would assemble.
  block:
    var t = readFile("tests" / "native" / "layout" / "mps2_noinit.nif")
    t = t.replace("(noinit (bytes 256))", "(noinit (kilobytes 36))")
    writeFile(bad, t)
    let asmNif = workDir / "noinit_toobig.asm.nif"
    exec quoteShell(arkham) & " -a:cortex_m --layout:" & quoteShell(bad) &
         " -o:" & quoteShell(asmNif) & " " & quoteShell(src)
    execExpectFailure(quoteShell(nifasmExe) & " -o:" & quoteShell(workDir / "x.elf") &
                      " " & quoteShell(asmNif), "past the noinit region")
  # And naming the region when the file keeps nothing back is a question with no
  # answer, not a zero.
  execExpectFailure(quoteShell(arkham) & " -a:cortex_m --layout:" &
                    quoteShell("tests" / "native" / "layout" / "mps2.nif") & " -o:" &
                    quoteShell(workDir / "x.asm.nif") & " " &
                    quoteShell("tests" / "native" / "layout" / "noinit_probe.c.nif"),
                    "keeps nothing back")
  inc passed
  echo passed, " / 5 Cortex-M layout-file tests successful"


proc cortexMMemMapTests() =
  ## The board memory map (`--flash`/`--flash-size`/`--ram`/`--ram-size`/
  ## `--stack-top`) actually reaching the image.
  ##
  ## The load-bearing case is the RELOCATED one, and it is relocated within the
  ## address range QEMU's SSRAM covers so that it can be RUN rather than merely
  ## inspected: if any of the globals' `movw/movt` sites, the `(datavma)` the
  ## startup copy writes to, or the interrupt table's initial-MSP word still carried
  ## a compiled-in constant, the fixture reads a global that was never written or
  ## pushes onto a stack that is not there. It exits 42 only if all three follow
  ## the map.
  ##
  ## The board case (an STM32F407) cannot be run — nothing in QEMU has flash at
  ## 0x08000000 — so it is checked by reading the two words a cold core reads.
  let qemu = requiredExe(cortexMQemu, "the Cortex-M suites")
  if qemu.len == 0:
    echo cortexMQemu, " not found - skipping Cortex-M memory-map tests"
    return
  let arkham = ("tests" / "native" / "bin" / "arkham").addFileExt(ExeExt)
  let nifasmExe = ("tests" / "native" / "bin" / "nifasm").addFileExt(ExeExt)
  let workDir = "tests" / "native" / "arkham_m" / "nimcache_m"
  createDir workDir
  let src = "tests" / "native" / "arkham_m" / "global_data_init.c.nif"
  let asmNif = workDir / "memmap.asm.nif"
  exec quoteShell(arkham) & " -a:cortex_m -o:" & quoteShell(asmNif) & " " &
       quoteShell(src)
  var passed = 0

  proc u32At(img: string; off: int): uint32 =
    for i in countdown(3, 0): result = (result shl 8) or uint32(img[off + i].byte)

  # ── 1. relocated RAM, run under QEMU ──
  let relocElf = workDir / "memmap_reloc.elf"
  exec quoteShell(nifasmExe) & " --ram:0x20001000 --ram-size:32K -o:" &
       quoteShell(relocElf) & " " & quoteShell(asmNif)
  var args: seq[string] = @[]
  for a in cortexMArgs: args.add a
  args.add relocElf
  let (relocOut, relocCode) = runProgram(qemu, args)
  if relocCode == timeoutExitCode:
    quit "FAILURE (TIMEOUT) cortex-m memmap relocated RAM"
  if relocCode != 42:
    quit "FAILURE cortex-m memmap relocated RAM: exit " & $relocCode & "\n" & relocOut
  # Running is not by itself evidence: an image that ignored `--ram` entirely and
  # put everything back at the default base is INTERNALLY consistent and exits 42
  # just the same. So read the addresses back and require that they moved.
  block:
    let relocImg = readFile(relocElf)
    let ramV = u32At(relocImg, 52 + 32 + 8)
    let mspV = u32At(relocImg, int(u32At(relocImg, 52 + 4)))
    if ramV != 0x20001000'u32:
      quit "FAILURE cortex-m memmap: relocated RAM segment at 0x" & toHex(ramV, 8) &
           ", want 0x20001000 — the --ram flag did not reach the image"
    if mspV != 0x20009000'u32:
      quit "FAILURE cortex-m memmap: relocated initial MSP 0x" & toHex(mspV, 8) &
           ", want 0x20009000"
  inc passed

  # ── 2. an STM32F407 map, read back out of the image ──
  # Segment vaddrs live in the program headers, which this reads at their fixed
  # ELF32 offsets rather than by shelling out to readelf.
  let stmElf = workDir / "memmap_stm32.elf"
  exec quoteShell(nifasmExe) &
       " --flash:0x08000000 --flash-size:1M --ram-size:128K -o:" &
       quoteShell(stmElf) & " " & quoteShell(asmNif)
  let img = readFile(stmElf)
  const PhOff = 52          # e_phoff: the headers follow the 52-byte ELF header
  const PhSize = 32
  let flashVaddr = u32At(img, PhOff + 8)
  let ramVaddr = u32At(img, PhOff + PhSize + 8)
  let flashFileOff = u32At(img, PhOff + 4)
  if flashVaddr != 0x08000000'u32:
    quit "FAILURE cortex-m memmap: flash segment at 0x" & toHex(flashVaddr, 8)
  if ramVaddr != 0x20000000'u32:
    quit "FAILURE cortex-m memmap: RAM segment at 0x" & toHex(ramVaddr, 8)
  # The two words a cold M-profile core reads: initial MSP, then the reset
  # handler WITH the Thumb bit — an even address here is a UsageFault at reset.
  let msp = u32At(img, int(flashFileOff))
  let reset = u32At(img, int(flashFileOff) + 4)
  if msp != 0x20020000'u32:
    quit "FAILURE cortex-m memmap: initial MSP 0x" & toHex(msp, 8) & ", want 0x20020000"
  if (reset and 1) == 0 or reset < 0x08000000'u32 or reset >= 0x08100000'u32:
    quit "FAILURE cortex-m memmap: reset vector 0x" & toHex(reset, 8)
  inc passed

  # ── 3. the target triple, which is how nimony names this target ──
  # `--os:embedded --cpu:arm32` and the legacy `-a:cortex_m` must select the same
  # backend, so compare the OUTPUT rather than trusting the mapping table: this
  # is the spelling `deps.nim` forwards verbatim from nimony's platform table,
  # and a mapping that quietly picked another arch would still exit 0.
  let byTriple = workDir / "memmap_triple.asm.nif"
  exec quoteShell(arkham) & " --os:embedded --cpu:arm32 -o:" & quoteShell(byTriple) &
       " " & quoteShell(src)
  if readFile(byTriple) != readFile(asmNif):
    quit "FAILURE cortex-m: --os:embedded --cpu:arm32 does not select the same " &
         "backend as -a:cortex_m"
  # `--cpu:arm` is what was written before the rename and still resolves.
  let byOldCpu = workDir / "memmap_triple_arm.asm.nif"
  exec quoteShell(arkham) & " --os:embedded --cpu:arm -o:" & quoteShell(byOldCpu) &
       " " & quoteShell(src)
  if readFile(byOldCpu) != readFile(asmNif):
    quit "FAILURE cortex-m: --cpu:arm no longer resolves to arm32"
  # `standalone` is Nim's word for a different arrangement and must NOT be taken
  # for this one.
  execExpectFailure(quoteShell(arkham) & " --os:standalone --cpu:arm32 -o:" &
                    quoteShell(workDir / "memmap_x.asm.nif") & " " & quoteShell(src),
                    "unknown --os:standalone")

  # ── 4. the bounds, which are the whole point of declaring a size ──
  execExpectFailure(quoteShell(nifasmExe) & " --flash-size:256 -o:" &
                    quoteShell(workDir / "memmap_x.elf") & " " & quoteShell(asmNif),
                    "holds 256")
  execExpectFailure(quoteShell(nifasmExe) &
                    " --ram-size:8 --stack-top:0x20000008 -o:" &
                    quoteShell(workDir / "memmap_x.elf") & " " & quoteShell(asmNif),
                    "reach the stack top")
  execExpectFailure(quoteShell(nifasmExe) & " --ram:0x00000000 -o:" &
                    quoteShell(workDir / "memmap_x.elf") & " " & quoteShell(asmNif),
                    "overlap")
  execExpectFailure(quoteShell(nifasmExe) & " --stack-top:0x30000000 -o:" &
                    quoteShell(workDir / "memmap_x.elf") & " " & quoteShell(asmNif),
                    "outside the RAM region")
  inc passed

  inc passed
  echo passed, " / 4 Cortex-M memory-map and target-triple tests successful"


const cortexMUnsupported: seq[string] = @[
  # `tests/native/arkham/` — the FULL 64-bit corpus — is run against Cortex-M as well.
  # These are the fixtures it cannot serve, each parked under the reason, so that
  # any OTHER failure is fatal and a fixture that starts working is reported.
  # Every one of them refuses BY NAME (a compile-time error from arkham or
  # nifasm); the exceptions are called out at the bottom.

  # ── memory size ─────────────────────────────────────────────────────────────
  # 2.4 MB arrays: nifasm refuses globals that reach the stack top of the
  # mps2's 64 KB SRAM. `tests/native/arkham_m/emptyaconstr_{big,data}` are their
  # scaled-down twins, and run here.
  "emptyaconstr_big", "emptyaconstr_data",

  # ── float64 ─────────────────────────────────────────────────────────────────
  # Missing HARDWARE, not a missing feature: Cortex-M4F's FPv4-SP is single
  # precision and has no `.f64` instruction at all. `float32` works (M5) — see
  # `tests/native/arkham_m/fp32_*` — and a double is refused rather than lowered through
  # a softfloat library nobody asked for. `a64_fcsel_select` additionally names
  # `fcsel`, which is A64-only.
  "a64_fcsel_select", "a64_vec_instr", "vec128_conv", "x64_vec128_spill", "x64_vec256_spill", "addrfloat", "float_array_index", "float_global_field",
  "float_global_read", "float_neg_zero", "float_special_values", "fp3264", "fparg_spill",
  "fparith", "fparith2", "fparray", "fpasgn", "fpasgn2", "fpcall", "fpcmp", "fmadd",
  "fpdeep", "fpderef", "fpfield", "fpfunc", "fpparamspill", "fpspill",
  "global_init_float", "noreturn_float_arg_cycle", "spill_produce_float",
  "store_forward", "uint_literal_to_float", "f32_literal_rounded",
  "div_dividend_staging", "div_min_neg1_slot",
  # The stack-passed-float fixtures are double precision; `tests/native/arkham_m/p32_*`
  # are their single-precision, 32-bit-int twins, and run here.
  "float_stack_args", "float_stack_forward", "float_stack_indirect",
  "float_stack_mixed", "float_stack_param_addr", "stack_aggr_odd",

  # ── float <-> 64-bit integer ────────────────────────────────────────────────
  # FPv4-SP converts to and from a THIRTY-TWO bit integer. `int64(f)` past 2^31
  # would need a runtime routine, and a `vcvt` plus a sign-extend would be
  # quietly wrong exactly there — so it is refused. `int32(f)` and `float32(i32)`
  # are what this core has, and they work.
  "div_floatparam", "float_const_conv", "fp32", "fpconv", "fpconv2",
  "float32_stack_args",

  # ── no such hardware, no such OS ────────────────────────────────────────────
  # `mmap`/`futex`/`___ulock_wake` (no kernel to ask) and the x86-64-pinned
  # stack-walk fixture. The three `tvar_*` fixtures used to be here too: a
  # thread-local is now emitted as a global on a board that declares ONE stack
  # slot, which is a decision about the board and not about the ISA — a Cortex-M
  # part with four cores has four threads and is refused by name until the
  # SP-masked thread-local base exists.
  "mmap_anon", "futex_wake", "positioned_file", "ulock_wake", "darwin_varargs", "darwin_varargs_many",
  "naked_stacktrace_x64",

  # `(onerr ACTION FN ARGS…)` — no arkham backend lowers it (and, unlike the
  # by-name refusals above, `genStmt2` asserts on it). Fine: neither `hexer` nor
  # the `eraiser` emits `onerr` into Leng; the fixture pins the wasm/JS pair that
  # carries it. See `arkhamKnownUnsupported` and `arkhamA64Unsupported`.
  "eh_onerr",

  # A 12-byte array passed by value. Above Cortex-M's 8-byte by-reference
  # threshold arkham hands the callee a pointer to the caller's OWN object
  # instead of to a caller-made copy, so the callee's store is visible to the
  # caller (exit 0, want 98). x64/a64 pass 12 bytes in registers and never
  # reach that path. The fixture pins the web back end's copy semantics.
  "aggarg",
  # `bintrin` exercises the portable `Ctz`/`Clz`/`Popcount` rows, and this core
  # refuses the portable `Ctz` row by name ("guard the call with a `when`"). Its
  # `Popcount` rows have a fixture of their own.
  "bintrin",

  # ── 64-bit intrinsics ───────────────────────────────────────────────────────
  # `clz`/`rbit`/`rev` and the atomics at 64 bits: ARMv7-M's are 32-bit, and its
  # exclusives have no 64-bit form on this core either — there is no `ldrexd`, and
  # two exclusive pairs over the halves would be two claims rather than one atom,
  # so a 64-bit cell is refused BY NAME. The 8/16/32-bit atomics are lowered
  # (`ldrex`/`strex` bracketed by `dmb`): `atomic_subword_cas` runs here, and
  # `tests/native/arkham_m/atomics` covers every row at 32 bits. The overflow-checked
  # 64-bit multiply wants `smulh`, which does not exist here.
  "atomic", "atomic2", "atomic_cas", "atomic_cas_regpressure",
  "intrinsic_inplace", "intrinsics", "intrinsics_x64",
  "mul_overflow", "mul_overflow_pow2",

  # ── register pressure ───────────────────────────────────────────────────────
  # Four allocatable homes and an empty volatile pool (see machine_cortexm.nim). Each
  # of these fails LOUDLY at the pick — never with a wrong answer.
  #
  # The list shrank again when the last-resort scratch draw learned which
  # argument registers are actually STAGED (`stagedArgs`): r0–r3 are this
  # target's only volatiles, and outside a call's marshalling window and the
  # prologue, nothing has a claim on them. `atomic_ptr_cell` runs on that alone.
  #
  # The list SHRANK when the produce bridge (r8) joined the staging set:
  # `at_scratch_deref_base` and `nested_at_read` are address chains that need a
  # third scratch register, and a third was reserved all along — it just was not
  # reachable from the staging draw. What is left is demand of a different KIND —
  # an ATOMIC's operands, which may not use a bridge at all because the LL/SC loop
  # owns them, and an aggregate whose two ends are both computed.
  "aggr_arg_parked_manual", "atomic_cas_operand_home",

  # ── WRONG ANSWER, and the second one in this list ───────────────────────────
  # `array2d` used to fail loudly for register pressure. It compiles now, and
  # computes 1 where it should compute 24 — so it is parked next to
  # `stack_array_align` rather than among the refusals, because a tolerated wrong
  # answer is the one thing this list must not hide.
  #
  # The cause is NOT the register draw that let it compile: the same shape with
  # no register pressure at all — a 3x3 `array[array[i 64]]`, one store, one read
  # — makes zero last-resort draws and still breaks, with nifasm refusing the
  # STORE outright: "element stride 24 is not an LDR/STR scale; use the
  # 3-operand form with a scratch register". The read of the same lvalue emits
  # the 3-operand form correctly, so the wide (64-bit) store path reaches the
  # `(at …)` without the stride-scratch reservation `emitLvalWalk` makes for the
  # read. That is a Cortex-M 64-bit addressing bug that was unreachable while the
  # fixture refused earlier, not a consequence of reaching it.
  "array2d",

  # ── REFUSED: stack arguments of an indirect call ───────────────────────────
  # Six `i64` arguments overflow r0–r3 here, and nifasm refuses the indirect call's
  # outgoing stack argument: "(arg ...) in mem must denote a stack argument". The
  # arkham of the old pin (before the fixture existed) gives the same refusal, so it
  # is this target's indirect-call stack-argument path, not what the fixture tests:
  # six arguments are there so the call claims r8/r9 on x86-64.
  "indirect_target_argreg",

  # ── x86-64 assembly ─────────────────────────────────────────────────────────
  # An `{.assembler.}` proc whose register pins name x86-64 registers. Refused on
  # AArch64 too, and for the same reason: there is no target-neutral reading of
  # `{.register: "rax".}`.
  "assembler_x64", "assembler_calls_x64", "naked_noreturn_x64",

  # The AArch64 `.assembler` fixture, for the same reason in the other
  # direction: its pins are `x0`/`x9`/`x19`, which this target does not have.
  # The Cortex-M half of that mode is `tests/native/arkham_m/assembler_m`, whose pins
  # are `r0`..`r7` and which runs in the 32-bit corpus.
  "assembler_a64",

  # ── INAPPLICABLE, not unsupported ───────────────────────────────────────────
  # An entry that does not refuse: it runs and returns the wrong exit code,
  # because what it asserts is not true of this target. `stack_array_align`
  # checks `addr big and 15 == 0` — a 16-byte stack alignment that SysV and
  # AAPCS64 happen to give it. AAPCS32 promises 8, and over-aligning every frame
  # to buy it back would cost stack on a device that has kilobytes of it.
  "stack_array_align",

  # ── MISCOMPILE, parked ──────────────────────────────────────────────────────
  # A `case` on a 64-bit selector compares only the low 32 bits of the selector
  # and its labels (planetis-m/nimony-bugs-llms#233): two labels that differ only
  # in the high word are taken (exit 242, not 42).
  "case_suffixed_labels",
] & (if popcountThumbM: @[] else: @["popcount_intrinsic"])

proc arkhamCortexM64Tests() =
  ## The FULL `tests/native/arkham/` corpus — the 64-bit one — compiled for Cortex-M and
  ## run under QEMU. This is what M4 (64-bit integers on a 32-bit target) is
  ## measured by; `tests/native/arkham_m/` stays as the 32-bit-specific corpus.
  ##
  ## A fixture in `cortexMUnsupported` may fail; anything else may not, and a
  ## parked fixture that starts passing is reported so the list shrinks with the
  ## backend instead of drifting.
  let qemu = requiredExe(cortexMQemu, "the Cortex-M suites")
  if qemu.len == 0:
    echo cortexMQemu, " not found - skipping the arkham cortex-m 64-bit corpus"
    return
  let arkham = ("tests" / "native" / "bin" / "arkham").addFileExt(ExeExt)
  let nifasmExe = ("tests" / "native" / "bin" / "nifasm").addFileExt(ExeExt)
  let workDir = "tests" / "native" / "arkham" / "nimcache_m"
  createDir workDir
  # Foreign helper modules first, so a cross-module fixture can auto-import them.
  for file in walkFiles("tests" / "native" / "arkham" / "mod_*.c.nif"):
    let name = extractFilename(file)[0 ..< extractFilename(file).len - ".c.nif".len]
    discard execCmdEx(quoteShell(arkham) & " -a:cortex_m -o:" &
                      quoteShell(workDir / (name & ".asm.nif")) & " " & quoteShell(file))
  var total, passed, skipped = 0
  for file in walkFiles("tests" / "native" / "arkham" / "*.c.nif"):
    let base = extractFilename(file)
    if base.startsWith("mod_"): continue        # foreign helper, not standalone
    if base.startsWith("err_"): continue        # must NOT compile
    let name = base[0 ..< base.len - ".c.nif".len]
    inc total
    let stem = file[0 ..< file.len - ".c.nif".len]
    let known = name in cortexMUnsupported
    let asmNif = workDir / (name & ".asm.nif")
    let exe = workDir / (name & ".elf")
    template tolerate(what, output: string) =
      if known: inc skipped; continue
      quit "FAILURE (cortex-m 64) " & what & " " & file & "\n" & output
    let (ao, ac) = execCmdEx(quoteShell(arkham) & " -a:cortex_m -o:" &
                             quoteShell(asmNif) & " " & quoteShell(file))
    if ac != 0: tolerate("arkham (codegen)", ao)
    let (no, nc) = execCmdEx(quoteShell(nifasmExe) & " -o:" & quoteShell(exe) & " " &
                             quoteShell(asmNif))
    if nc != 0: tolerate("nifasm (assemble)", no)
    var args: seq[string] = @[]
    for a in cortexMArgs: args.add a
    args.add exe
    let (po, pc) = runProgram(qemu, args)
    if pc == timeoutExitCode: tolerate("TIMEOUT running", "")
    let ecFile = stem & ".exitcode"
    let expectedCode = if fileExists(ecFile): parseInt(readFile(ecFile).strip) else: 0
    if pc != expectedCode:
      tolerate("exitcode " & $expectedCode & " but got " & $pc & " for", po)
    let outFile = stem & ".output"
    let expectedOut = if fileExists(outFile): readFile(outFile).strip else: ""
    if po.strip != expectedOut:
      tolerate("output mismatch (expected:\n" & expectedOut & "\ngot:\n" &
               po.strip & "\n) for", "")
    if known:
      echo "NOTE: ", name, " now passes on cortex-m - remove it from cortexMUnsupported"
    removeFile asmNif
    removeFile exe
    inc passed
  echo passed, " / ", total, " arkham cortex-m 64-bit corpus tests successful (",
       skipped, " known-unsupported skipped)"

proc arkhamCortexMTests() =
  ## The Cortex-M end-to-end pass: Leng `.c.nif` → arkham → nifasm → firmware →
  ## QEMU, checking each fixture's exit code.
  ##
  ## `tests/native/arkham_m/` is its OWN corpus, mechanically derived from
  ## `tests/native/arkham/` with the 64-bit scalars rewritten to 32-bit. It has to be
  ## separate: 206 of the 236 originals declare `(i 64)`, which on a 32-bit
  ## target needs the register-pair lowering that is milestone M4. The corpus
  ## grows as features land rather than carrying a skip list the size of itself.
  let qemu = requiredExe(cortexMQemu, "the Cortex-M suites")
  if qemu.len == 0:
    echo cortexMQemu, " not found - skipping arkham Cortex-M tests"
    return
  let arkham = ("tests" / "native" / "bin" / "arkham").addFileExt(ExeExt)
  let nifasmExe = ("tests" / "native" / "bin" / "nifasm").addFileExt(ExeExt)
  var total = 0
  var passed = 0
  for file in walkFiles("tests/native/arkham_m/*.c.nif"):
    let stem = file.extractFilename.replace(".c.nif", "")
    if stem.startsWith("err_"): continue   # must NOT compile; see cortexMInterruptTests
    let expectedCode = parseInt(readFile("tests" / "native" / "arkham_m" / (stem & ".exitcode")).strip())
    inc total
    let asmFile = "tests" / "native" / "arkham_m" / (stem & ".asm.nif")
    let exe = "tests" / "native" / "arkham_m" / (stem & ".elf")
    let (ao, ac) = execCmdEx(quoteShell(arkham) & " -a:cortex_m -o:" &
                             quoteShell(asmFile) & " " & quoteShell(file))
    if ac != 0: quit "FAILURE arkham (cortex_m codegen) " & file & "\n" & ao
    let (no, nc) = execCmdEx(quoteShell(nifasmExe) & " -o:" & quoteShell(exe) & " " &
                             quoteShell(asmFile))
    if nc != 0: quit "FAILURE nifasm (cortex_m assemble) " & file & "\n" & no
    var args: seq[string] = @[]
    for a in cortexMArgs: args.add a
    args.add exe
    let (po, pc) = runProgram(qemu, args)
    if pc == timeoutExitCode:
      quit "FAILURE (cortex-m) TIMEOUT after " & $(runTimeoutMs div 1000) &
           "s for " & file & "\n"
    if pc != expectedCode:
      quit "FAILURE (cortex-m) exitcode " & $expectedCode & " but got " & $pc &
           " for " & file & "\n" & po
    # An `.output` file makes the fixture's OUTPUT part of the assertion. Most of
    # this corpus is judged by its exit code alone — a firmware image has one
    # number to report — but a fixture whose whole point is that something reached
    # the console (`semihost_writec` writes through `bkpt`) has nothing else to be
    # judged on. Optional, so the other 128 fixtures need no empty file.
    let outFile = "tests" / "native" / "arkham_m" / (stem & ".output")
    if fileExists(outFile):
      let expectedOut = readFile(outFile).strip
      if po.strip != expectedOut:
        quit "FAILURE (cortex-m) output mismatch for " & file &
             "\nexpected:\n" & expectedOut & "\ngot:\n" & escape(po)
    removeFile asmFile
    removeFile exe
    inc passed
  echo passed, " / ", total, " arkham cortex-m (qemu) tests successful"


vgClientRequestEncodingTests()

# Cortex-M: encoder-level coverage. Host-independent — it only needs
# qemu-system-arm, so it runs wherever that is installed.
thumb2SelfTest()
rv32SelfTest()
rv32AsmTests()
rv32CodegenTests()
rv32ZbbTests()
rv32RejectionTests()
rv32StressTests()
rv32StressTests(moves = "late")
cortexMAsmTests()
cortexMMemMapTests()
cortexMInterruptTests()
cortexMLayoutTests()
arkhamCortexMTests()
arkhamCortexM64Tests()

# AVR: encoder-level coverage, then the selector end to end. Host-independent —
# both need only `bin/avrtest`.
avrSelfTest()
avrAsmTests()

arkhamAvrTests()
arkhamAvrRejections()
undeclaredStaticAddrTests()

machoTvarObjectTests()

# arkham native-codegen tests: arkham emits the host arch (x86-64 on Linux,
# AArch64/Darwin on macOS), so we run them only where the binaries execute.
when (defined(linux) and defined(amd64)) or (defined(macosx) and defined(arm64)):
  arkhamTests()
  arkhamPlatfactsTests()
  arkhamPtrCmpTests()
  # The same corpus again, against a starved register file. Every argument is
  # picked by BACKEND, not by host: macOS drives the AArch64 emitters, so it takes
  # the same known set and level as the qemu `linux_arm64` pass below.
  arkhamStressTests(arch = (when defined(macosx): "arm64" else: "x64"),
                    skip = (when defined(macosx): arkhamDarwinUnsupported &
                                                  arkhamA64Unsupported
                            else: arkhamOsxOnly & arkhamX64Unsupported),
                    known = (when defined(macosx): arkhamStressA64Known
                             else: arkhamStressKnown),
                    level = (when defined(macosx): arkhamStressA64Level
                             else: arkhamStressLevel))
  # …and once more with every call-argument park in MEMORY. x86-64 only: a park
  # exists because a later argument's `idiv`/variable shift destroys an argument
  # register by ISA fiat, and AArch64 has no such register.
  when not defined(macosx):
    arkhamStressTests(arch = "x64", skip = arkhamOsxOnly & arkhamX64Unsupported,
                      known = arkhamStressKnown, level = arkhamStressLevel,
                      park = "mem")
    # …and with every call-argument move LATE: the early move is an optimization
    # the parallel-move resolver must never depend on.
    arkhamStressTests(arch = "x64", skip = arkhamOsxOnly & arkhamX64Unsupported,
                      known = arkhamStressKnown, level = arkhamStressLevel,
                      moves = "late")

# The `{.assembler.}` rejections (see `arkhamRejectionTests`) are COMPILE-only —
# arkham is told `-a:x64` or `-a:linux_arm64` and the expectation is an error
# message — so they need the target, not a host that runs it.
when defined(linux):
  arkhamRejectionTests(("tests" / "native" / "bin" / "arkham").addFileExt(ExeExt))
  # Codegen-only like the rejections above: asserts the flag fold FIRED, which
  # the downcount run's exit code cannot show.
  arkhamFlagFuseTests()

when defined(linux) and defined(amd64):
  # The debug-info check runs on the x86-64 host binaries `arkhamTests` just
  # built; the AArch64 half of the same tables is covered by the qemu pass only
  # as far as "the program still runs" — a host GDB cannot read its registers.
  arkhamDebugInfoTests()
  # `nimony n -d:useLibc`: an ELF object linked by `cc`. `linux_crt_tvar_casejmp`
  # writes a thread-local in a `casejmp` slot that is not the last one, so the
  # slot padding moves its `R_X86_64_TPOFF32` site.
  crtTests("linux", "x64", findExe("cc"), " -no-pie -pthread", "",
           [("linux_crt_tvar_casejmp", 42)])

# The Win64 suites ask WINE to be the authority, and wine decides for itself
# whether it can run an x86-64 PE on this host (it skips with a message when it is
# absent). An arm64 host that has it gets the coverage: `win64Machine` shares the
# allocator this work changes — rax is its return register too — so its prologues
# move with x86-64's, and nothing else here would notice.
when defined(linux):
  arkhamWinUnwindTests()
  arkhamWinTraceTableTests()
  arkhamWinStdcallTests()
  arkhamWinTlsTests()
  arkhamWinTvarFieldTests()
  arkhamWinAbiTests()
when defined(linux) or defined(windows):
  arkhamWinCrtTests()

# Run the matching image on Linux and inspect both ELF targets everywhere.
arkhamBssZeroTailTests()
arkhamFreestandingTests()

# Additionally exercise the AArch64 backend on an x86-64 Linux host by emitting the
# `linux_arm64` ELF variant and running it under qemu-aarch64 (no-op if qemu is
# absent). Gives the arm64 path end-to-end coverage without a macOS machine.
when defined(linux) and defined(amd64):
  arkhamQemuTests()

# The DARWIN arm64 variant of the same corpus, assembled to a Mach-O image and not
# run: no host here can execute it, but the Darwin-only code — every `importc` is
# a libSystem extern with a signature, thread-locals go through TLV descriptors —
# has to keep emitting and assembling. A stem in the known list is x86-64-pinned;
# anything else failing is new breakage.
const arkhamDarwinAssembleKnown: seq[string] = @[
  "assembler_x64", "assembler_calls_x64", "naked_noreturn_x64", "intrinsics_x64", "naked_stacktrace_x64",   # x86-64-pinned
  "x64_vec256_spill",
  # This pass consults only its own list — it is the one that does not honour
  # `arkhamA64Unsupported`, and the stems quarantined there for a MISSING
  # CONSTRUCT (not a Darwin gap) have to be named here too or they read as new
  # AArch64 breakage: `onerr`, which no arkham backend lowers
  # (`arkhamKnownUnsupported`), and `bintrin`'s C `__builtin_ctz` call, which
  # the AArch64 backend refuses until that builtin lowering lands.
  "eh_onerr", "bintrin",
] & (if popcountA64: @[] else: @["popcount_intrinsic"])
proc arkhamDarwinAssembleTests() =
  let arkham = ("tests" / "native" / "bin" / "arkham").addFileExt(ExeExt)
  let nifasm = ("tests" / "native" / "bin" / "nifasm").addFileExt(ExeExt)
  # Its own nimcache: the cross-module fixtures auto-import `mod_*.asm.nif` from
  # here, and the other passes leave theirs built for other targets.
  let workDir = "tests" / "native" / "arkham" / "nimcache_darwin"
  createDir workDir
  for file in walkFiles("tests" / "native" / "arkham" / "mod_*.c.nif"):
    let base = extractFilename(file)
    let name = base[0 ..< base.len - ".c.nif".len]
    exec quoteShell(arkham) & " -a:arm64 -o:" &
         quoteShell(workDir / (name & ".asm.nif")) & " " & quoteShell(file)
  var total, passed, expectedFail = 0
  var newFailures: seq[string] = @[]
  for file in walkFiles("tests" / "native" / "arkham" / "*.c.nif"):
    let base = extractFilename(file)
    if base.startsWith("mod_") or base.startsWith("err_"): continue
    let name = base[0 ..< base.len - ".c.nif".len]
    inc total
    let asmNif = workDir / (name & ".darwin.nif")
    let img = workDir / (name & ".darwin.out")
    var failed = ""
    let (ao, ac) = execCmdEx(quoteShell(arkham) & " -a:arm64 -o:" &
                             quoteShell(asmNif) & " " & quoteShell(file))
    if ac != 0:
      failed = "codegen: " & ao.splitLines[^2 .. ^1].join(" ").strip
    else:
      let (no, nc) = execCmdEx(quoteShell(nifasm) & " -o:" & quoteShell(img) &
                               " " & quoteShell(asmNif))
      if nc != 0: failed = "assemble: " & no.splitLines[^1].strip
    if failed.len == 0:
      if name in arkhamDarwinAssembleKnown:
        echo "NOTE: ", name, " now assembles for Darwin — remove it from arkhamDarwinAssembleKnown"
      inc passed
    elif name in arkhamDarwinAssembleKnown:
      inc expectedFail
    else:
      newFailures.add name & " — " & failed
  echo passed, " / ", total - expectedFail, " arkham darwin arm64 assemble tests successful (",
       expectedFail, " known)"
  if newFailures.len > 0:
    quit "FAILURE arkham darwin arm64 assemble found NEW breakage:\n  " &
         newFailures.join("\n  ")
when defined(linux) and defined(amd64):
  arkhamDarwinAssembleTests()

# On an AArch64 Linux host (a Raspberry Pi is the common one) the `linux_arm64`
# binaries are NATIVE: the same corpus runs without an emulator, and it is the only
# arkham coverage such a host gets — the x64 pass above needs an x86-64 CPU and the
# Darwin pass a Mac. `arkhamQemuTests` still spells the runner `qemu-aarch64`, so
# provide it as a shell shim that just execs its argument.
when defined(linux) and defined(arm64):
  arkhamQemuTests()

  # …and the mirror of the amd64 host's qemu pass: emit the corpus for `x64` and run
  # it under `qemu-x86_64`. x86-64 and AArch64 are different register allocators
  # sharing one analyser — `intLocalTempRegs` is the ARGUMENT registers on one and
  # the scratch pool on the other, rax has instruction roles x0 does not — so an
  # allocator change that is byte-identical on a64 can still be wrong here, and
  # without this pass an AArch64 developer has no way to find out before CI.
  let qemuX64 = requiredExe("qemu-x86_64", "the x64 run tests on an arm64 host")
  if qemuX64.len > 0:
    arkhamTests(arch = "x64", runner = qemuX64, label = "x64 (qemu) ")
    # …and the starved-register-file pass over the same fixtures, at the SAME level
    # the amd64 host uses. This is the half that actually catches allocator work: an
    # unstressed corpus never runs a pool dry, so a change that takes a register away
    # from the emitter shows up only here. The rax death-point home (8b94ff5) passed
    # every unstressed x64 test and pushed `array2d` into the documented bridge-budget
    # assert at k=2 — found by CI, not here, until this pass existed.
    arkhamStressTests(arch = "x64", runner = qemuX64,
                      skip = arkhamOsxOnly & arkhamX64Unsupported,
                      known = arkhamStressKnown, level = arkhamStressLevel)
  else:
    echo "qemu-x86_64 not found — skipping the x64 run tests " &
         "(install: sudo apt-get install qemu-user)"

# The hand-written AArch64 fixture assembled above is a `linux_arm64` ELF: run it.
when defined(linux):
  if requiredExe("qemu-aarch64", "the a64 stress and slot-base-free passes").len > 0:
    let (sbfOut, sbfCode) = runProgram(findExe("qemu-aarch64"),
                                       ["tests" / "native" / "a64_slot_base_free"])
    if sbfCode != 0:
      quit "FAILURE a64_slot_base_free: exit " & $sbfCode & "\n" & sbfOut
    echo "1 / 1 a64 base-free slot addressing tests successful"
    let (fsOut, fsCode) = runProgram(findExe("qemu-aarch64"), ["tests" / "native" / "a64_float_sig"])
    if fsCode != 0:
      quit "FAILURE a64_float_sig: exit " & $fsCode & "\n" & fsOut
    echo "1 / 1 a64 float-signature tests successful"
  else:
    echo "qemu-aarch64 not found - skipping a64_slot_base_free"

# The AArch64 backend gets the same starved-pool pass, under qemu — and an arm64
# host needs it just as much: the death-point exemption (a42f158) homes dying locals
# in x9–x13, which IS the emitter's scratch pool, so this is the pass that says
# whether the allocator has taken a register the emitter still needed. `qemu-aarch64`
# is the shim on such a host (see the note above `arkhamQemuTests`).
when defined(linux) and (defined(amd64) or defined(arm64)):
  if requiredExe("qemu-aarch64", "the a64 stress and slot-base-free passes").len > 0:
    arkhamStressTests(arch = "linux_arm64", runner = "qemu-aarch64",
                      skip = arkhamLinuxA64Unsupported & arkhamA64Unsupported &
                             arkhamOsxOnly,
                      known = arkhamStressA64Known,
                      level = arkhamStressA64Level)
    arkhamStressTests(arch = "linux_arm64", runner = "qemu-aarch64",
                      skip = arkhamLinuxA64Unsupported & arkhamA64Unsupported &
                             arkhamOsxOnly,
                      known = arkhamStressA64Known,
                      level = arkhamStressA64Level, moves = "late")
