## What the native backend (`nimony n`: arkham + nifasm) is recorded as
## compiling correctly, and the two questions the rest of hastur asks that
## list: does `native.nim`'s own suite run this test, and does the Windows
## tree walk compile it with `nimony n` instead of `nimony c`?
##
## Its own module because those two callers sit on opposite sides of the
## layering — `compile`/`runner`/`walk` on one, `native` (via `builders`) on
## the other — and the list has to be the same list for both, or the walk
## would compile natively what the native suite never vouched for.

import std / [strutils, syncio]
import category
when defined(windows):
  # Only the Windows branch of `walkUsesNative` looks at the file system (a
  # test's sidecars) or at the toolchain (arkham, nifasm); importing these
  # unconditionally would be an unused import on every other host.
  import std / os
  import context

# ── native-backend regression set ────────────────────────────────────────────
# The C-free native path (`nimony n` → arkham + nifasm, sibling `../nativenif`) is
# still incomplete, so we can't run the whole suite through it. Instead this is an
# explicit whitelist of what is known to run correctly natively — a regression
# guard: a native miscompile that diverges from the (spec-pinned) result is caught.
# Grow it as the backend gains features (the same record-what-works philosophy as
# the rest of hastur). `NativeTestDirs` are directories that pass apart from the
# files `NativeTestSkip` names (negative `.msgs` tests auto-skipped too);
# `NativeTestFiles` are individual passers from otherwise-partial directories
# (`NativeTestFilesPosix`: those Windows cannot yet build natively).
const
  NativeTestDirs* = [
    "tests/nimony/arc",        # full ARC suite — byte-identical to the C backend
    "tests/nimony/closures",
    # Reduced `tools/difffuzz.nim` findings: programs where `nimony n` and
    # `nimony c` disagreed. Each must now agree with its C-backend `.output`.
    "tests/nimony/difffuzz"
  ]

  NativeTestDirsWindows* = [
    # Windows grew a native target later than the other hosts, so what it is known
    # to run correctly is recorded separately until a run elsewhere confirms the
    # same — the whole point of this file is that it states observed results, and
    # these were observed on Windows. Fold an entry into `NativeTestDirs` once it
    # has been seen green on Linux/macOS too.
    #
    # Every entry below was established the same way, under Wine against the real
    # MinGW bundle (`tools/wine_test.sh`, see `doc/wine_testing.md`): each of the
    # directory's tests run through `nimony n` on its own and the whole directory
    # run as one native joined program, which is the shape the tree walk actually
    # compiles it in and not the same question: five of these directories passed
    # test-by-test and failed as a group, on three backend bugs that only a
    # module compiled as an import can reach (see `NativeJoinSkip`).
    #
    # `tests/nimony/stdlib`: 44 of its 53 pass; the rest are in `NativeTestSkip`.
    # This is the suite that covers the process vectors the Windows entry point
    # does not receive (`tcmdline`, `tenvvars`, `tos`) — the reason it is worth
    # running natively at all rather than only through the C backend.
    "tests/nimony/stdlib",
    "tests/nimony/assembler",
    "tests/nimony/basics",
    "tests/nimony/borrows",
    "tests/nimony/casestmt",
    "tests/nimony/consteval",
    "tests/nimony/converter",
    "tests/nimony/cyclic",
    "tests/nimony/enums",
    "tests/nimony/exceptions",
    "tests/nimony/intrinsics",
    "tests/nimony/lastuse",
    "tests/nimony/lookups",
    "tests/nimony/macros",
    "tests/nimony/mut",
    "tests/nimony/overload",
    "tests/nimony/plugins",
    "tests/nimony/sets",
    "tests/nimony/strings",
    "tests/nimony/templates",
    "tests/nimony/threads",
    "tests/nimony/types",
    "tests/nimony/untyped",
    "tests/nimony/when",
    # Added after a full tree walk on Windows drove every native-eligible test
    # through `nimony n` (see issue #2286): these directories passed both
    # test-by-test and as their native joined program, same as the entries above.
    "tests/nimony/configtest",
    "tests/nimony/nifcore",
    "tests/nimony/pluginpaths",
    "tests/nimony/rtchecks",
    "tests/nimony/scopes"
  ]

  NativeTestDirsX64* = [
    # `{.assembler.}` programs. They name x86-64 registers, and only arkham can
    # compile them at all — the C backend refuses an assembler body by design —
    # so the tree walk skips the directory (`hastur.mode`) and only the native
    # suite on an x86-64 host runs it.
    "tests/nimony/asmnative",
    # `std/crypto` takes its `{.assembler.}` field and MAC arithmetic on this
    # backend, so the vectors here are what check that code
    "tests/nimony/crypto",
    # streams (#2635) and the HTTP client on them: observed green on x86-64
    # Linux only so far
    "tests/nimony/streams"
  ]

  NativeJoinSkip*: array[0, string] = [
    # Directories whose tests each compile and run correctly through `nimony n`
    # — they are in the lists above — but whose joined program does not, so the
    # group keeps the C backend while the same directory's standalone tests
    # stay native.
    #
    # Empty, and worth keeping empty: the tree walk compiles a group's members
    # as imports of a generated driver, and no other runner does — `hastur
    # native` compiles every test as a MAIN module — so this list is the only
    # place a native gap in that shape can be recorded. Five directories were
    # here when it was written (arc, strings, consteval, templates, untyped)
    # and all five were three backend bugs, not five: a peephole that answered
    # its liveness question across proc boundaries, a template-gensym'd routine
    # named with local layout, and a `dynlib` that only one backend wrote into
    # the shared `.x.nif`. An entry belongs here only while such a bug is open.
  ]

  NativeTestSkip* = [
    # Files a `NativeTestDir` (or, on Linux amd64, the discovered suite) does
    # not cover yet, on EVERY host, with the reason each fails. All of them
    # pass through the C backend, so each is a gap in the native path rather
    # than in the test. What fails on Windows only is `NativeTestSkipWindows`.
    #
    # Win64: a libc math extern with a float parameter (`frexp`) — Win64
    # indexes its SSE argument registers positionally, which arkham's ABI
    # planner does not model, and `emitWinExtproc` rejects it rather than
    # guess. Linux amd64: a runtime assertion. Undiagnosed.
    "tests/nimony/stdlib/tmath",
    # `std/encodings` binds `iconv` through `dynlib`; a static native
    # executable has no dynamic loader to bind it with.
    "tests/nimony/stdlib/tencodings",
    # A global whose initializer is not a compile-time constant reaches the
    # native back end unlowered ("Runtime initialization belongs in the
    # module's init proc"); same as `sysbasics/tfloathighlow`.
    "tests/nimony/stdlib/trepr",
    # The libc extern `remove`: no import library names it on Windows (arkham:
    # "annotate the declaration with `dynlib`"), and the libc-free Linux build
    # has no implementation of it.
    "tests/nimony/stdlib/tsyncio_filemodes",
    # Installs its SIGALRM handler through libc `sigaction` (a C header type);
    # arkham's syscall table has no `rt_sigaction`.
    "tests/nimony/stdlib/treadline_eintr"
  ]

  NativeTestSkipWindows* = [
    # Gaps seen on Windows (under Wine, see `NativeTestDirsWindows`). Each of
    # these passes on Linux amd64 (2026-12-08), which is why they are not in
    # `NativeTestSkip`; whether the arch-neutral ones are still red on Windows
    # was not rechecked when they moved here.
    #
    # A libc math/stdio extern with a float parameter: Win64's positional SSE
    # argument registers, as `tmath` above.
    "tests/nimony/stdlib/tcomplex",     # sqrtf
    "tests/nimony/stdlib/tstrutils",    # snprintf
    # `mov` of a `bool` into an `(i 64)` result: nifasm's widening rule admits
    # int→int only, so a bool source is a type error.
    "tests/nimony/stdlib/thashes",
    # Compiled and linked, but the result diverged from the spec-pinned output.
    "tests/nimony/stdlib/tbitops",
    "tests/nimony/stdlib/trandom",
    # x86-64 float negation was lowered as `0.0 - x`, so `-(+0.0)` was `+0.0`
    # and `"-0"`, `"-0.0e5"` and `"-1e-400"` parsed to a positive zero.
    "tests/nimony/stdlib/tparsefloat",
    # On win_x64 a proc taking a zero-sized array by value fails in nifasm:
    # "unwind info: unmodelled prologue step in f0 (cfa delta 0, 0 saves)";
    # `nimony n --os:windows` reproduces it on Linux.
    "tests/nimony/types/tzero_sized_array_default",
    # The one test on Windows that drives the ring on real sockets — every other
    # test in `tests/nimony/threads` either stubs itself out here or never
    # reaches `rawthreads.create`. Three native gaps have been found through it;
    # the first two are fixed in arkham/nifasm (a `stdcall` proc definition is
    # entered under the Win64 ABI, and `nil` is a legal proc value), and so is
    # the third:
    #
    #   `{.threadvar.}` used to be a plain global in a native Windows build.
    #
    # arkham collected thread-locals as ordinary globals on win_x64 on the
    # premise that the PE image is single-threaded. `std/rawthreads` calls
    # `CreateThread`, so every thread shared one copy of every thread-local —
    # `threadpool.threadIdx` included, which made `ioLane()` answer the same lane
    # for the main thread and every worker: 32 threads on one unlocked slot
    # arena, hence the double `complete()` that surfaced as
    #   lib/std/system/seqimpl.nim(167, 41): i < s.len
    # It is fixed with real PE static TLS (nativenif `4dc7e7a`).
    #
    # It stays skipped for a FOURTH problem, which only became reachable once the
    # lanes were finally distinct: the native build now hangs instead. The main
    # thread spins in `waitCompletions` while all 31 workers sleep in their
    # completion wait, i.e. a completion it is waiting for never arrives. What
    # says this is code generation and not the ring: the same library built with
    # `nimony c` passes 10 runs out of 10 under Wine while the native build hangs
    # 6 out of 6, and any perturbation of `waitCompletions` — adding two locals
    # and a branch — makes the native build pass 10 out of 10 too. The obvious
    # suspect is register pressure: `&threadvar` went from one FS-relative load
    # to a five-instruction walk through the TEB, and `ioLane()` does two of them.
    "tests/nimony/threads/tioringwin",
    # Its `std/typetraits` compile-time plugin failed to run ("vfs: open
    # failed"), and the C backend failed it identically.
    "tests/nimony/stdlib/ttypetraits",
    # `tall` imports every stdlib module, which is the point of it: that they
    # still compile together, and that `dagon` can document them. On win_x64 it
    # needs every threadvar the pinned arkham gets wrong: it compiles and then
    # faults on a null read before its first `echo`. nativenif #157 (`arkham/
    # nifasm: real thread-locals on win_x64`) fixes exactly that — verified with
    # `nimony n --os:windows` under wine — but that commit is not the pin yet.
    # Delete this line when it is.
    "tests/nimony/stdlib/tall"
  ]

  NativeDenyLinuxX64* = [
    # The discovered suite's known failures (see `nativeSuiteDiscovers`): tests
    # that do not ask for C (`usesCBackend`) and still do not compile or run
    # correctly through `nimony n` on Linux amd64. Each is a native gap with
    # its symptom; delete the line when the gap closes. Established 2026-12-08
    # by running every test through `nimony n`.
    #
    # nifasm: "Unknown type" for a base type declared after (or local to /
    # generic over) its derived type.
    "tests/nimony/types/tlocal_type_forward",
    "tests/nimony/object/tforwardbase",
    "tests/nimony/object/tgenericbasematch",
    "tests/nimony/methods/tgenericinheritance",
    # arkham: `symId on TagLit` — a case object whose selector the constructor
    # computes or nests.
    "tests/nimony/iter/tsumfields",
    "tests/nimony/object/tnestedcase",
    "tests/nimony/object/tcaseobj_runtime_nested",
    "tests/nimony/object/tcaseobj_selectordefault",
    # A global whose initializer is not a compile-time constant reaches the
    # native back end unlowered (see `trepr` in `NativeTestSkip`).
    "tests/nimony/sysbasics/tfloathighlow",
    "tests/nimony/object/tsumtype_generic",
    # yrc: an `index -1` IndexDefect while compiling. Undiagnosed.
    "tests/nimony/yrc/tyrc_cycles",
    "tests/nimony/yrc/tyrc_futures",
    "tests/nimony/yrc/tyrc_threads",
    # arkham: "(ovf) is only valid as an if/ite condition right after keepovf".
    "tests/nimony/basicarith/toverflowflag",
    "tests/nimony/cps/tpassive_keepoverflow_suspend",
    # arkham: "aggregate sym store rhs baseobj".
    "tests/nimony/methods/tmof",
    # arkham: "aggregate call-arg of non-nominal type".
    "tests/nimony/const/tconstcstring",
    # arkham: "malformed type".
    "tests/nimony/cps/tclosure_iter_bare_yield",
    # nifasm: "Operation 'cmp' requires a comparable type, got void".
    "tests/nimony/opt/topt_cstring_literal_index",
    # nifasm: "lea requires an address expression" in a derived object's
    # generated `=dup`.
    "tests/nimony/object/tdup_derived",
    # The libc-free stdlib has no `setenv`/`unsetenv` (`std/envvars`) or
    # `link` (`std/symlinks`); they bind libc externs nothing provides.
    "tests/nimony/times/ttimeslocal",
    "tests/nimony/stdlib/tenvvars",
    "tests/nimony/stdlib/tssl_certs",
    "tests/nimony/stdlib/tsymlinks",
    # `dlopen`/`iconv` through `dynlib`: a static native executable has no
    # dynamic loader. Not a gap to close in this backend's static mode.
    "tests/nimony/stdlib/tdynlib",
    "tests/nimony/sysbasics/tdynlibs2",
    # Its directory builds with `-d:useLibc`, which links libc through the
    # system linker; the native build segfaults at startup.
    "tests/nimony/timeslibc/ttimeslibc",
    # A C function through an inline `importc` that `usesCBackend` cannot see:
    # the pragma is in its imported `deps/minlineimportc`.
    "tests/nimony/ffi/tinlineimportc"
  ]

  NativeTestFilesPosix* = [
    # Natively compiled everywhere but Windows, where `nimony n` cannot link a
    # `{.compile.}`d C object yet: arkham's `--crt` is passed only for Linux
    # `-d:useLibc` (`deps.nim`), so the C helper's `importc`s name no import
    # library. The Windows tree walk compiles these with `nimony c` instead.
    #
    # A C callee owes only the low 32 bits of an `int` (#3304): the result of a
    # call through a `cdecl` proc pointer read -9996 as 4294957300, and a `cdecl`
    # callback's narrow parameters arrived with their upper half zeroed.
    "tests/nimony/foreignnarrow/tforeignnarrow"
  ]

  NativeTestFiles* = [
    # Float codegen found by `bench/raytracer.nim`: the `Sqrt` row, a same-width
    # `uint32 -> int32` cast that skipped sign-extension, a float fold computing
    # into the register its rhs still read, and bit-casts kept as `cast`.
    "tests/nimony/intrinsics/tfloatbits",
    # The `Floor`/`Ceil`/`Trunc`/`Round` rows (`roundsd`, `frint*`) and the
    # `Bswap` row behind `std/bitops.byteSwap`.
    "tests/nimony/intrinsics/tfloatround",
    "tests/nimony/intrinsics/tbyteswap",
    # A `let` in a toplevel `while` condition (#2794). Sem made it a global, which
    # the C backend tolerated inside the init proc but arkham asserted on.
    "tests/nimony/sysbasics/twhileinfor",
    # `std/dirs` read libc's `errno` after a failed syscall; a freestanding
    # build has none, so every failure reported `Success`.
    "tests/nimony/stdlib/tdir_errors",
    # A constructor that selects a case branch and sets none of its fields. Sem
    # used to leave that branch out of the `oconstr`, which the C back end's
    # compound literal zeroed and arkham, storing only what is listed, did not:
    # the Nimony-built native lengc crashed destroying a garbage `seq`.
    "tests/nimony/object/tcaseobj_branchdefaults",
    # The same invariant for a RUNTIME discriminator: sem lowers the
    # constructor to a hidden init proc whose arms are total constructors, so
    # arkham never sees one that names no branch.
    "tests/nimony/object/tcaseobj_runtime_discriminator",
    # Two ref types whose payload symbols concatenate alike (`Foo.Obj.0.m`,
    # `FooObj.0.m`) shared one type key; arkham asserted on a missing field.
    "tests/nimony/object/trefobj_name_key",
    # Portable intrinsics: `(instr …)` lowers to the target's own instruction —
    # x86-64 `bsf`, AArch64 `rbit`+`clz` — so this is the one test whose point is
    # that the C and native backends agree on results they reach by different
    # instructions.
    "tests/nimony/intrinsics/tintrinsics",
    # The atomics are intrinsic rows too, and the backends reach them from even
    # further apart: C emits the `__atomic_*` builtins, x86-64 a `lock`-prefixed
    # sequence, AArch64 an `ldaxr`/`stlxr` retry loop. Running it here is what says
    # the three agree — including the compare-exchange failure path, which a wrong
    # lowering still "passes" single-threaded unless the test reads back the value
    # the CAS observed.
    "tests/nimony/intrinsics/tatomics",
    # The valgrind client request. Native-only by nature: under the C backend the
    # mechanism is valgrind's own headers around mimalloc, so there is no row to
    # lower and the test compiles to its `echo` alone. What it checks here is the
    # property the C path never has to have — that the request sequence is inert
    # on real hardware, and leaves every live register where it found it.
    "tests/nimony/intrinsics/tvalgrind",
    # `div`/`mod` by a constant power of two, which arkham strength-reduces to a
    # shift (and, for a signed dividend, a round-toward-zero bias). Native-relevant
    # by nature: under `nimony c` the C compiler owns that rewrite, so only a
    # backend doing its own can round the wrong way on a negative dividend.
    "tests/nimony/basicarith/tdivmodpow2",
    # ... and by any other constant, which arkham turns into a multiplication by
    # the reciprocal: the magic constants, the 65-bit "add" fixup and the signed
    # high half all go wrong quietly. Also two divisions in one expression.
    "tests/nimony/basicarith/tdivmodconst",
    # Nested checked arithmetic in a `{.keepOverflowFlag.}` block: one `keepovf`
    # per operation, the flag read right after the last one.
    "tests/nimony/basicarith/toverflowflag_nested",
    # `div`/`mod` in a `{.keepOverflowFlag.}` block are plain operations, so
    # a sub-64-bit one needs no narrow `keepovf`.
    "tests/nimony/basicarith/toverflowflag_divmod",
    # shoggoth's `(memset …)`/`(memcpy …)` nodes (#2350): arkham lowers them
    # with the inline `mem*` loops, whose operands are no longer leaves — the
    # address of `p[i]` stages its index through a scratch register.
    "tests/nimony/opt/topt_memset_fill",
    "tests/nimony/opt/topt_memcpy_copy",
    # `copyMem`/`zeroMem` on `addr` of a scalar local: arkham lowers the call as a
    # register move (`core/scalarmem.nim`) — the address and the call both vanish.
    "tests/nimony/opt/topt_scalar_memops",
    # adjacent constant field stores merged into one wider store: native only
    # (the C backend's strict aliasing forbids it), so only this run checks it
    "tests/nimony/opt/topt_store_merge",
    # `float32` at every width-sensitive spot. Native-relevant by nature: the C
    # backend gets the widths from C's own type system, so this only ever fails on
    # a backend that has to derive them itself.
    "tests/nimony/types/tfloat32",
    # Indexing an array of aggregates and reading one field of the element: the
    # element stride and the access width are different numbers, which AArch64's
    # register-offset addressing cannot express (`[Xn, Xm, LSL #k]` scales by the
    # access width, not by an arbitrary amount). Native-relevant by nature — the C
    # compiler owns addressing under `nimony c`. It read `arr[i div 2]` for a 4-byte
    # field, which is what kept `-d:release` off the native self-host.
    "tests/nimony/calls/tindexednarrowfield",
    # More arguments than the ABI has argument registers, with the parameter shapes
    # that give a stack-passed one a stack home (a `var seq` written through, an
    # object read after a call). Native-relevant by nature: the C compiler owns
    # argument passing under `nimony c`, so only a backend that marshals arguments
    # itself can fail this — arkham's AArch64 prologue used to abort on it outright
    # (">8 integer params (stack TODO)"), which is what kept `nimony.nim` off the
    # native bootstrap ladder.
    "tests/nimony/calls/tstackparams",
    # A `{.union.}` type, which lowers to a top-level `(union (fld …)*)` rather
    # than to an object with a union part. arkham emitted union members only
    # from inside `ObjectT` — the object-variant shape — so a standalone one hit
    # "type not supported: union" and took every module that imported
    # `std/ioring` (whose io_uring SQE is nothing but these) with it. nifasm had
    # always laid the shape out; only the declaration was missing.
    "tests/nimony/object/tunionconstr",
    # `{.packed.}` — the layout the other side of an ABI already uses, stated as
    # constants because only a backend that lays types out itself can get it
    # wrong. arkham ignored the pragma entirely (and nifasm had no tag for it),
    # which surfaced as `std/ioring`'s epoll backend HANGING: `epoll_event` is 12
    # bytes and every entry past the first was read from the wrong address.
    "tests/nimony/types/tpacked",
    # The I/O ring, on the default backend (io_uring) — the whole of `std/ioring`
    # plus `std/posix/io_uring` through the freestanding syscall path. Native by
    # nature: these reach the kernel with structs whose layout the C compiler
    # owns under `nimony c`, so only a backend that lays them out itself can get
    # them wrong — which it did, in four separate ways (`{.packed.}`, a
    # top-level `(union …)`, a union constant, and a union field that
    # `default()` left unzeroed, each of which the C backend hides).
    "tests/nimony/threads/tioringhello",
    "tests/nimony/threads/tioringrw",
    "tests/nimony/threads/tpolladd",
    "tests/nimony/threads/ttimers",
    # Positioned transfers: default io_uring and an explicitly selected epoll
    # program. The latter reaches pread/pwrite in the libc-free backend
    # (nativenif #195); Linux runtime validation is still pending.
    "tests/nimony/threads/tpositioned",
    "tests/nimony/ioringepoll/tpositionedepoll",
    # cps/* — closures & continuation-passing (indirect calls through fn-ptr values)
    "tests/nimony/cps/tbasicpassive",
    "tests/nimony/cps/tclosure",
    "tests/nimony/cps/tclosure_iter_basic",
    "tests/nimony/cps/tclosure_iter_body_capture",
    "tests/nimony/cps/tclosure_iter_break",
    "tests/nimony/cps/tclosure_iter_dtor",
    "tests/nimony/cps/tclosure_iter_envcheck",
    # One frame field of every kind. Native-relevant by nature: this is the
    # backend that depends on `oconstr` being total, since it stores exactly the
    # fields the constructor lists and zeroes nothing.
    "tests/nimony/cps/tclosure_iter_frametypes",
    # Sets in a closure iterator, in both representations (word-sized and the
    # 32-byte array). Worth running natively because the big-set path builds
    # its value through `zeroMem` plus per-element stores rather than a
    # literal, which is a different shape for the back end than the C one.
    "tests/nimony/cps/tclosure_iter_sets",
    "tests/nimony/cps/tclosure_iter_string",
    "tests/nimony/cps/tclosure_iter_var",
    "tests/nimony/cps/tfirstpassive",
    "tests/nimony/cps/tif",
    "tests/nimony/cps/tmethods",
    "tests/nimony/cps/tnestedloops",
    "tests/nimony/cps/trecursive",
    "tests/nimony/cps/tsuspend",
    "tests/nimony/cps/tsuspend_resume",
    "tests/nimony/cps/tparkstate",
    "tests/nimony/cps/ttry",
    # The native backend is the only one that has a stack trace: it walks nifasm's
    # own per-proc table, seeded by a `{.naked.}` proc. Running it here is what
    # checks the three halves agree — the table nifasm lays down, the two
    # intrinsics arkham lowers, and the walk in `lib/std/stacktraces`.
    "tests/nimony/stacktraces/tstacktrace",
    # A `const` set is read straight out of read-only data, so its membership
    # test is an indexed load from a global — a shape the C backend never sees a
    # register problem in and arkham got wrong twice. Native-only by nature.
    "tests/nimony/sets/tconstsetscan",
    # A set constructor with a runtime element, for every word-sized set width.
    # The element temp is a `uint`, the bit-picking `mod` the set's width: C
    # converts between the two and never showed the mismatch; nifasm refused it
    # (it took std/ioring's kqueue backend, `{dir}` in `kqueuePoll`, with it).
    "tests/nimony/sets/tsetconstr_word",
    # The one test here whose point is where its code is compiled rather than
    # what it does: everything it checks lives in `deps/mimportshapes`, so this
    # is the suite's only native compile of a non-main module. Every other test
    # arrives as `--isMain`, and three bugs lived in that gap — see the test.
    "tests/nimony/modules/timportshapes",
    # Threads. Native-relevant by nature and by construction: there is no libc
    # here, so `create`/`join` are a raw `clone(2)` written in an
    # `{.assembler, naked.}` body, a stack and thread-local block the runtime
    # maps itself, and a futex on the kernel's `CLONE_CHILD_CLEARTID` word. None
    # of that exists under `nimony c`, where the same source is pthreads.
    "tests/nimony/threads/threads1",
    # `{.threadvar.}` through its address — an array element, an object field. A
    # different lowering from a scalar read (the block's base has to become a
    # value first), and the one that is silently the main thread's if the base is
    # a link-time address instead of a per-thread one.
    "tests/nimony/threads/tthreadlocals",
    # The pool on top of them: worker threads, work stealing, and the per-worker
    # thread-locals (`staged` is an aggregate, i.e. the address path above).
    "tests/nimony/threads/tpool1",
    "tests/nimony/threads/tparfib",
    "tests/nimony/threads/tparfor",
    "tests/nimony/threads/tconcurrentdecref"
  ]

# ── the discovered suite (Linux amd64) ──────────────────────────────────────
# Where the backend is far enough along, listing what works is the wrong way
# round: the lists above stopped growing while the backend kept gaining, and by
# 2026-12-08 about 850 tests outside them passed through `nimony n` on Linux
# amd64 — `std/math`'s `cos` miscompiled for days, unseen, because
# `tmathaccuracy` was one of them. So on that host `hastur native` runs every
# plain test under `NativeSuiteRoot` and records what FAILS instead
# (`NativeDenyLinuxX64`). Other hosts keep the whitelist: nobody has run the
# whole suite natively there.

const NativeSuiteRoot* = "tests/nimony"

const nativeSuiteDiscovers* = defined(linux) and defined(amd64)
  ## Does `hastur native` discover its corpus on this host (rather than read
  ## the whitelist)? The one host the denylist was established on — and the
  ## one CI runs the native step on.

const CPragmas = ["emit", "importc", "importcpp", "header", "compile", "link",
                  "passc", "passl", "codegendecl"]
  ## The pragmas that hand something to a C compiler or a C linker.

proc usesCBackend*(file: string): bool =
  ## Does the test at `file` ask for C itself — `emit`, `importc` & co.? Such a
  ## test is about the C back end (or about calling C), not about the native
  ## one, and the discovered suite leaves it out even where `nimony n` happens
  ## to cope. Only words inside a `{. … .}` pragma count; a pragma in an
  ## imported module is not seen (`NativeDenyLinuxX64` names such tests).
  result = false
  var s = ""
  try: s = readFile(file)
  except IOError: return false
  var i = s.find("{.")
  while i >= 0:
    let e = s.find(".}", i + 2)
    let stop = if e < 0: s.len else: e
    var j = i + 2
    while j < stop:
      if s[j] in {'a'..'z', 'A'..'Z'}:
        var k = j
        while k < stop and s[k] in {'a'..'z', 'A'..'Z', '0'..'9', '_'}: inc k
        if s.substr(j, k - 1).toLowerAscii in CPragmas: return true
        j = k
      elif s[j] == '"':
        inc j                                    # a string argument: skip it
        while j < stop and s[j] != '"': inc j
        inc j
      else:
        inc j
    if e < 0: break
    i = s.find("{.", e + 2)

proc nativeDenied*(file: string): bool =
  ## Is `file` on a list that keeps it out of the native suite on this host?
  let p = file.replace('\\', '/')
  let stem = if p.endsWith(".nim"): p[0 ..< p.len - ".nim".len] else: p
  for f in NativeTestSkip:
    if stem == f: return true
  when defined(windows):
    for f in NativeTestSkipWindows:
      if stem == f: return true
  when nativeSuiteDiscovers:
    for f in NativeDenyLinuxX64:
      if stem == f: return true
  result = false

# ── native compilation inside the tree walk ──────────────────────────────────
# What a Windows test costs is mostly not nimony: it is the gcc invocation per
# module and the link that follow it, each a process creation the platform
# charges dearly for (see the `joined tests` note below — same cause, different
# lever). `nimony n` has no such tail: arkham and nifasm consume the same front
# end and write the PE themselves. So for a test the native backend is known to
# compile correctly, the walk takes that path on Windows and pays a fraction of
# the time, asserting exactly what it asserted before — the same program's
# output against the same `.output` file, only the code generator differs.
#
# "Known to compile correctly" is not a new list: it is the `hastur native`
# whitelist directly above, read the same way. A test the native suite does not
# vouch for keeps the C backend, so this can never turn a native gap into a
# tree-walk failure that `hastur native` would not already report.

var walkNative* = true
  ## `--native:off` puts the whole tree walk back on the C backend. Only ever
  ## consulted on Windows (elsewhere `walkUsesNative` is false regardless): the
  ## other hosts run their C toolchain fast enough that the native path would
  ## trade coverage for nothing.

proc nativeWhitelisted(file: string): bool =
  ## Is `file` one of the tests `hastur native` runs — i.e. one the native
  ## backend is recorded as compiling correctly on this host?
  result = false
  let p = file.replace('\\', '/')
  if not p.endsWith(".nim"): return false
  let stem = p[0 ..< p.len - ".nim".len]
  for f in NativeTestSkip:
    if stem == f: return false
  when defined(windows):
    for f in NativeTestSkipWindows:
      if stem == f: return false
  for f in NativeTestFiles:
    if stem == f: return true
  when not defined(windows):
    for f in NativeTestFilesPosix:
      if stem == f: return true
  # A whitelisted directory covers its own `.nim` files only; the nested dirs
  # (`deps/`, `imp/`, …) hold import fixtures, which are never tests. Sliced by
  # hand rather than with `parentDir`, which re-spells the result with the host
  # separator — a backslash on the one platform this runs on, and so never
  # equal to a list entry.
  let sep = stem.rfind('/')
  if sep < 0: return false
  let dir = stem[0 ..< sep]
  for d in NativeTestDirs:
    if dir == d: return true
  when defined(windows):
    for d in NativeTestDirsWindows:
      if dir == d: return true

proc nativeJoinable*(dir: string): bool =
  ## May this directory's joined group be compiled natively? Separate from
  ## `walkUsesNative` because it is a different question: a group compiles its
  ## members as imports, and `NativeJoinSkip` records where the native backend
  ## gets that shape wrong for tests it gets right on their own.
  let d = dir.replace('\\', '/').strip(chars = {'/'})
  for x in NativeJoinSkip:
    if d == x: return false
  result = true

proc walkUsesNative*(file: string; cat: Category): bool =
  ## Whether the tree walk compiles this test with `nimony n` rather than
  ## `nimony c`. Windows-only, and only for a plain compile-run-diff test:
  ## a `.msgs` spec, a golden `.nim.c`, a `.nif` dump or a valgrind run each
  ## pin the test to the C pipeline, and every non-`Normal` category carries
  ## flags (`--noSystem`, `--compat`, `--opt:speed`) the native path does not
  ## take.
  when not defined(windows):
    result = false
  else:
    if not walkNative or cat != Normal: return false
    # A plain clone of this repo has no `../nativenif`, so `build all` skips
    # arkham and nifasm and says so rather than failing; the walk has to make
    # the same allowance or every whitelisted test would die on a missing tool.
    # Safe to ask here: `tests/setup.hastur` builds the toolchain on the way
    # down, before any leaf directory is planned.
    if not (fileExists(toolExe("arkham")) and fileExists(toolExe("nifasm"))):
      return false
    for ext in [".msgs", ".nim.c", ".nif", ".valgrind"]:
      if file.changeFileExt(ext).fileExists(): return false
    result = nativeWhitelisted(file)
