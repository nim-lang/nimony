#
#           Arkham — native code generator for Leng
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#

## arkham's *program* model over the nifcore API — the nifcore analog of
## nimony's `programs.nim` (and leng's `nifmodules.nim`). A Leng name can refer
## to a declaration in **another module**: a mangled symbol like
## `Color.0.othermod` carries its defining module's suffix (`othermod`). This
## module manages that — it scans the main module's top level (`collect`) and
## lazily **loads foreign modules on demand** to resolve cross-module type
## references, keeping their buffers alive so cursors into them stay valid.
##
## All type-name resolution and size/layout queries (`lookupType`, `resolveType`,
## `slotOf`, `typeSizeAlign`, `aggrLayout`, …) route through the `Program`, so a
## named type defined in any module classifies correctly (e.g. a cross-module
## `enum` parameter is a scalar in a register, not a stack aggregate).

import std / [tables, assertions, sets, syncio]
import nifcore, nifcdecl, nifcoreparse
import asmslots, nifmodules
import "../../lib" / [symparser, nifreader, intrinsics]
export intrinsics

include compat2   # getOrQuit on host Nim

type
  Extern* = object
    asmName*: SymId          ## the asm-NIF symbol the image imports under
    extName*: string         ## the C symbol the DYNAMIC LOADER resolves (Mach-O `_`-prefixed)
    dll*: string             ## the import library the decl's `(dynlib "…")` pragma names
                             ## (normalized to a `.dll` suffix). REQUIRED on Windows —
                             ## there is no implicit kernel32 fallback; empty on the
                             ## Darwin path (libSystem is the platform default there).
    decl*: Cursor            ## the `importc` proc decl (params + return type). A Windows
                             ## extern emits its FULL signature into the `(extproc …)`
                             ## decl, so nifasm type-checks the call and reserves its
                             ## outgoing stack-argument area (Win64 shadow space + the
                             ## 5th+ arguments). Darwin externs declare no signature and
                             ## leave this nil — they marshal into raw ABI registers.

  CallTarget* = object
    asmName*: SymId          ## the asm-NIF symbol to call
    extern*: bool            ## true → (extcall), false → (call)
    syscall*: bool           ## true → a Linux syscall: emitted as a `(syproc …)` and
                             ## invoked inline via `(syscall)`/`(svc)` (no libc, no PLT)
    sysNr*: int              ## x86-64 Linux syscall number (when `syscall`)
    sysNrA64*: int           ## AArch64 Linux syscall number (when `syscall`); `-1` if
                             ## the name has no syscall on that arch
    memIntrin*: string       ## non-empty → a mem* intrinsic (memcpy/…) lowered inline
    bitBuiltin*: string      ## non-empty → a GCC bit builtin (`__builtin_ctzll`, …)
                             ## lowered inline to a native bit instruction (bsf/bsr/…)
    retFloat*: bool          ## true → returns a float (in v0)
    retType*: Cursor         ## the proc's return-type cursor (for `getType`)
    sigType*: Cursor         ## the proc's SIGNATURE as a `(proctype …)` — the type of the
                             ## proc used as a VALUE, so `getType` treats a proc symbol like
                             ## any other fn-ptr (its return type drives a call's result type)
    isVarargs*: bool         ## a `{.varargs.}` importc (C `printf`/`open`/`fcntl`). Default
                             ## false, so a `CallTarget` built anywhere else stays fixed-arity.
    fixedParams*: int        ## meaningful only with `isVarargs`: how many parameters the decl
                             ## names before the variadic tail. Darwin's AArch64 ABI passes
                             ## variadic arguments on the STACK, so the call site has to know
                             ## where that tail begins.
    indirect*: bool          ## true → call *through* a function-pointer variable
                             ## (`asmName` is the gvar/tvar holding the pointer)
    missingImportLib*: string ## non-empty → a Windows extern without a `dynlib` (outside
                             ## `--crt`): its C name. Nothing can bind it, but that is
                             ## an error only for a CALL — a declaration nothing calls
                             ## (another OS's API, folded away) is harmless and nifasm
                             ## does not import it. See `checkImportLib`.
    foreignAbi*: bool        ## the callee is FOREIGN code reached through a pointer, so
                             ## the call marshals by the platform convention rather than
                             ## arkham's own. Only a C-convention proctype on Windows sets
                             ## it (see `isForeignAbiProctype`) — how `winlean`'s
                             ## `dynlib` imports are called.
    foreignResult*: bool     ## the callee may be FOREIGN code (an indirect call through
                             ## a C-convention proctype, `isCConvProctype`), so a narrow
                             ## integer result has undefined upper bits and is re-extended.

  InstrTarget* = object
    ## How to lower an `(instr SYM …)`. Unlike `CallTarget` there is no asm symbol,
    ## no ABI and no call point: the opcode names the instruction(s) to emit, and
    ## the operands are ordinary allocation requests. See `doc/intrinsics.md`.
    op*: IntrinsicOp         ## the row in `lib/intrinsics`
    retType*: Cursor         ## the proc's return type (drives `getType` + the result slot)
    argBits*: int            ## the width `W` the row bound, read off the first integer
                             ## operand: what distinguishes a 32- from a 64-bit form

  ProcInfo* = object
    asmName*: SymId          ## the proc's asm-NIF name (entry → `main.0`)
    decl*: Cursor            ## the `(proc …)` declaration
    isEntry*: bool
    isAsm*: bool             ## `(assembler)`: the body is a TRANSLITERATION — every
                             ## construct maps one-to-one to an instruction and every
                             ## location is declared, so it bypasses the register
                             ## allocator entirely. See `doc/intrinsics.md` §8.
    irqName*: string         ## `(interrupt "SysTick")`: the exception or interrupt
                             ## this proc handles. The name is the target's to read —
                             ## `machine_cortexm.interruptSlot` turns it into a slot in the
                             ## interrupt table — and it is empty for an ordinary proc.
    isNaked*: bool           ## `(naked)`: emit NO prologue and NO epilogue. The proc
                             ## does not touch SP, so on entry SP still points at the
                             ## return address — which is the only way a routine can
                             ## hand its CALLER's frame back (`stacktraces.getStackTrace`)
                             ## rather than describe its own. Only legal together with
                             ## `(assembler)`: with the frame gone, every location the
                             ## allocator would have spilled has nowhere to go, so the
                             ## body must be one that declares all of them.

  SyscallProc* = object
    asmName*: SymId          ## the `(syproc …)` symbol name (e.g. `mmap.0`)
    decl*: Cursor            ## the importc proc decl (source of params + return type)
    sysNr*: int              ## x86-64 number
    sysNrA64*: int           ## AArch64 number (`-1` if none on that arch)

  Program* = object
    strictLeng*: bool                       ## `arkham --strict`: reject implicit integer
                                            ## conversions in the input (`lengcheck`)
    reloadable*: bool                       ## `arkham --reloadable`: the prologue of a proc
                                            ## with a loop does not depend on its body
    facts*: seq[string]                     ## platform facts (`--os`/`--cpu`/`--plat`):
                                            ## an `(ite (defined "a" ...) T E)` is only
                                            ## its taken arm (`nifcdecl.platformArm`)
    externOrder*: seq[Extern]               ## extproc decls, in order (main module)
    foreignVarargs*: seq[Extern]            ## `{.varargs.}` externs OTHER modules declare that
                                            ## this one calls (e.g. after cross-module inlining):
                                            ## not declared here, only the source of a call's
                                            ## variadic shape decl (`variadicTarget`)
    callTarget*: Table[SymId, CallTarget]   ## Leng proc symbol → how to call it
    instrTarget*: Table[SymId, InstrTarget] ## Leng proc symbol → which instruction(s)
                                            ## an `(instr …)` on it emits
    memIntrinsics*: Table[SymId, IntrinsicOp] ## the block-memory row procs this
                                            ## module applies, and the row each one
                                            ## applies (`memIntrinsicProcs`)
    procs*: seq[ProcInfo]                   ## internal procs to emit (entry first)
    syscalls*: seq[SyscallProc]             ## syscalls used → one `(syproc …)` decl each
    globals*: Table[SymId, Cursor]          ## global (gvar/const) var symbol → its decl cursor
    globalOrder*: seq[SymId]                ## the same symbols in DECLARATION order. A global's
                                            ## runtime initializer may read another global of
                                            ## the same module (`winlean`'s `dynlib` procs read
                                            ## the library handle a preceding global loaded), so
                                            ## the init proc must run them in source order — a
                                            ## `Table` walk would order them by hash
    tvars*: Table[SymId, Cursor]            ## thread-local var symbol → its decl cursor (macOS TLV)
    tvarOrder*: seq[SymId]                  ## the same symbols in declaration order (see
                                            ## `globalOrder`: output must not follow hash order)
    typeDecls*: TypeEnv                     ## resolved type env: main + requested foreign
    mainTypeList*: seq[(SymId, Cursor)]     ## main-module types, in declaration order
    requestedForeign*: seq[(SymId, Cursor)]  ## foreign types referenced (cross-module
                                             ## dependency record; nifasm links them)
    needsLibSystem*: bool
    freebsd*: bool                          ## FreeBSD/ELF target: raw syscalls like Linux,
                                            ## but FreeBSD's numbers (`FreeBsdSyscalls`)
    darwin*: bool                           ## Mach-O target (libc via dyld, no raw syscalls)
    crtEntry*: bool                         ## Linux: the program is linked with libc by the
                                            ## system linker (`arkham --crt`). Its entry is
                                            ## CALLED by crt's `_start` as `main` and returns
                                            ## its status; every `importc` binds to libc,
                                            ## whose semantics (`-1` + `errno`) the stdlib
                                            ## then expects, as on the C backend.
                                            ## Windows: nifasm's `main` stub adapts the crt's
                                            ## Win64 call, and an `importc` without `dynlib`
                                            ## is legal, bound by the linker
    freestanding*: bool                    ## a static ELF for a kernel of the user's own
                                            ## (nimony `--os:PATH`): SysV throughout, no
                                            ## libc, no raw Linux syscalls; nifasm's stub
                                            ## calls the OS module's hooks around `main`
    efi*: bool                             ## UEFI application (bare-metal x86-64): SysV
                                            ## inside, like every arkham image, with Win64
                                            ## at the firmware boundary in both directions
                                            ## (`isForeignAbiProctype`, `isWin64AbiProc`).
                                            ## Thread-locals are Linux's FS block (nifasm's
                                            ## stub sets the base with `wrmsr`), the entry
                                            ## returns its status, and there is nothing to
                                            ## import: no libc, no syscalls, no DLLs.
    windows*: bool                         ## PE/Win64 target: every `importc` binds through
                                            ## the import table (no Linux syscalls), and the
                                            ## image is single-threaded, so a Nim thread-local
                                            ## is collected as an ordinary `.bss` global —
                                            ## Win64 has no FS-based TLS block to point at.
    gvarCName*: Table[SymId, SymId]         ## importc/exportc gvar/tvar: NIF symbol → bare C
                                            ## name. The bare name lives in nifasm's shared
                                            ## root scope, so an `exportc` definition in one
                                            ## bundled module links to an `importc` reference
                                            ## in another (C-style global linkage). The
                                            ## exporting module emits the slot; importc-only
                                            ## references resolve to it (no local slot).
    importcGvars*: HashSet[SymId]           ## every gvar with an `importc` pragma: a C-side
                                            ## constant (`__ATOMIC_RELAXED`, …) more often than
                                            ## a variable — the intrinsics consume them as values
    importcOnlyGvars*: HashSet[SymId]       ## NIF symbols of importc gvars WITHOUT exportc:
                                            ## their slot is provided elsewhere, so genGlobal
                                            ## must not emit a (duplicate) definition.
    # ── cross-module machinery ──
    scheme: SplittedModulePath              ## path template (dir/<module>.ext)
    thisModule*: StrId                      ## `scheme.name` interned once: the module suffix
                                            ## every symbol of THIS module carries. A
                                            ## foreign-symbol test is then an integer compare
                                            ## against the suffix the symbol record holds
                                            ## (`isForeignSym`), not a string split
    tags: TagPool                           ## shared tag pool for parsing foreign modules
    pool*: Pool                             ## the shared literals pool every input buffer
                                            ## uses (main module and each foreign one, which
                                            ## `loadModule` parses against it) — so a `SymId`
                                            ## is comparable across all of them, and this is
                                            ## where a name is minted from one when a
                                            ## string-keyed boundary genuinely needs text
    loaded: Table[string, ForeignModule]    ## module suffix → loaded foreign module
    procPtr*: Cursor                        ## a synthesized `(proctype)` — the code-pointer
                                            ## type of a proc used as a value. A nifcore
                                            ## Cursor keeps its own backing alive (refcounted
                                            ## owner), so no separate buffer must be stored.
    voidPtr*: Cursor                        ## a synthesized `(ptr (void))` — the structural
                                            ## type of a `nil` literal (a generic pointer).
    strLitType*: Cursor                     ## synthesized `(aptr (c 8))` — type of a bare
                                            ## StrLit, the type hexer gives a `cstring`
    nilLit*: Cursor                         ## a synthesized Leng `(nil)` — the slot `typ` of
                                            ## a nil value, so its register binds to the asm
                                            ## `(nil)` type (not `(i 64)`) and emits `(nil)`.
    intType*: Cursor                        ## synthesized `(i 64)` — type of a bare IntLit
                                            ## (`(i 32)` on a 4-byte-pointer target)
    uintType*: Cursor                       ## synthesized `(u 64)` — type of a bare UIntLit
                                            ## (`(u 32)` on a 4-byte-pointer target)
    charType*: Cursor                       ## synthesized `(c 8)`  — type of a bare CharLit
    floatType*: Cursor                      ## synthesized `(f 64)` — type of a bare FloatLit
    boolType*: Cursor                       ## synthesized `(bool)` — type of a `(true)`/`(false)` literal

  TypeEnv* = Table[SymId, Cursor]           ## a type-symbol table, keyed by POOL ID —
                                            ## the identity a `Symbol` token already
                                            ## carries. Every lookup on the hot path
                                            ## (a cache hit) is an integer hash; a name
                                            ## is materialised only on the MISS path,
                                            ## which has to parse the module suffix and
                                            ## load a foreign module anyway.

proc symModuleId*(p: Pool; id: SymId): StrId {.inline.} =
  ## The module suffix of a symbol as a POOL ID — `StrId(0)` when the symbol is
  ## module-less (a local, or one of the bare C-linkage names). This is the whole
  ## of what a foreign-vs-local question needs, and it is a field of the record
  ## the pool already holds: no spelling is built and nothing is split.
  p.sym(id).module

const NoTypeSym* = default(SymId)
  ## "no nominal type": a param/local whose type is an inline structural one (no name
  ## to look up), or a `varType` miss. `bitabs` hands out ids from 1, so 0 is never a
  ## real symbol — this cannot collide with one.

# ── Linux syscall table (shared) ────────────────────────────────────────────
# nifasm's ELF backend is static (no dynamic linker / PLT), so an `importc`'d libc
# call can't reach a shared object — arkham instead recognises these names and
# lowers them to a raw Linux syscall (emitted as a `(syproc …)` with the syscall
# ABI register assignment + the kernel's clobbers, invoked inline via the
# `(syscall)`/`(svc)` marker). One table, two columns: the x86-64 number and the
# AArch64 (asm-generic unistd) number, which differ (write=1 vs 64, exit=60 vs 93).
# `-1` in a column means "no syscall of this name on that arch" (e.g. x86-64 has
# `open`, AArch64 only `openat`). To teach arkham a new syscall, add one row here.
#
# A `-1` is not a fallback: emitting it would trap with the number register set to
# -1, i.e. a silent ENOSYS. `a64.emitSyproc` rejects one outright, and std/posix
# reaches every AArch64-missing call through the `*at` / `*2` / `clone` form the
# kernel does have (see `linuxA64Raw` there) — so the `-1` rows below are only ever
# selected by an x86-64 target.
const LinuxSyscalls* = {
  "read":       (0,   63),
  "write":      (1,   64),
  # libc's pread/pwrite names map to the kernel's pread64/pwrite64 traps.
  # On both 64-bit targets (fd, buf, count, offset) maps directly to four
  # syscall arguments; offset stays i64 in r10 (x86-64) / x3 (AArch64).
  "pread":      (17,  67),
  "pwrite":     (18,  68),
  "open":       (2,   -1),
  "openat":     (257, 56),
  # std/posix reimplements opendir/readdir on top of this (DIR is a libc struct,
  # not a kernel one), so the raw name has to resolve on both arches.
  "getdents64": (217, 61),
  "close":      (3,   57),
  "mmap":       (9,   222),
  "munmap":     (11,  215),
  "madvise":    (28,  233),
  # File metadata / positioning. `stat`/`lstat` have no AArch64 syscall (the
  # asm-generic ABI uses `fstatat`/`statx` instead), so they get -1 there — on
  # that arch std/posix binds `newfstatat` below and does the AT_FDCWD shuffle
  # itself (see `linuxA64Raw`), exactly as glibc's wrapper does.
  "lseek":      (8,   62),
  # `getcwd(buf, size)` fills `buf` with the cwd. NOTE: the raw syscall returns the path
  # LENGTH (>0) on success / `-errno` on error, whereas libc returns `buf` / NULL —
  # `getCurrentDir` only uses the result for its `== nil` check (a positive length is
  # non-nil) and reads the path from `buf`, so the success path is correct. A failure
  # would be mis-read as success, but the cwd reliably exists on the boot path.
  "getcwd":     (79,  17),
  "fstat":      (5,   80),
  "stat":       (4,   -1),
  "lstat":      (6,   -1),
  "newfstatat": (262, 79),
  "ftruncate":  (77,  46),
  # `fallocate(fd, mode, offset, len)` — the Linux syscall glibc/musl also export
  # under that exact name, which is why posix.nim's `posix_fallocate` binds
  # `fallocate` rather than `posix_fallocate` (no syscall of the latter exists;
  # glibc's version is this call plus a write-the-gaps fallback). Argument order
  # matches the kernel ABI 1:1.
  "fallocate":  (285, 47),
  # No libc `futex` symbol exists (callers use the generic `syscall(SYS_futex,…)`
  # wrapper), but `std/private/syslocks` declares a *named* `futex` importc for the
  # libc-free build precisely so this row recognizes it — the futex arguments map
  # straight onto the kernel ABI registers (uaddr/op/val/timeout → arg0..3).
  "futex":      (202, 98),
  "exit":       (60,  93),
  "exit_group": (231, 94),
  # libc `_exit(status)` terminates the process — map it to the `exit_group` syscall
  # (its glibc implementation), so a libc-free build's `cExit` links.
  "_exit":      (231, 94),
  # `cAbort`/`cExit` raise via `kill(getpid(), SIGABRT)` in the libc-free build.
  "getpid":     (39,  172),
  "kill":       (62,  129),
  # `getuid`/`geteuid` for std/posix; the asm-generic numbers differ from
  # x86-64's (102/107 there, 174/175 here).
  "getuid":     (102, 174),
  "geteuid":    (107, 175),
  # `access` has no AArch64 syscall; std/posix routes it through
  # `faccessat` there (see linux/arm64/raw), so the -1 here is only
  # reachable by an x86-64 target.
  "access":     (21,  -1),
  "faccessat":  (269, 48),
  "getgid":     (104, 176),
  "getegid":    (108, 177),
  "flock":      (73,  32),
  "getsockopt": (55,  209),
  "setsockopt": (54,  208),
  # `poll` has no AArch64 syscall; std/posix routes it through `ppoll`
  # there (see linux/arm64/raw).
  "poll":       (7,   -1),
  "ppoll":      (271, 73),
  # Process creation / replacement, used by os.execShellCmd's libc-free `system()`
  # (fork + execve of `/bin/sh -c` + wait). AArch64's asm-generic ABI has no `fork`
  # syscall — std/posix builds it from `clone` below, so a `-1` here can only be
  # reached by an x86-64 target (`a64.emitSyproc` rejects it loudly otherwise).
  "fork":       (57,  -1),
  # AArch64's `fork()` is `clone(SIGCHLD, 0, 0, 0, 0)`; std/posix spells that out
  # under `linuxA64Raw`. The number is the plain `clone`, not `clone3`.
  "clone":      (56,  220),
  "execve":     (59,  221),
  # libc `waitpid(pid, status, opts)` is `wait4(pid, status, opts, rusage=NULL)`;
  # there is no bare `waitpid` syscall. posix.nim's libc-free `waitpid` wraps this
  # 4-arg `wait4` with `rusage = nil` so the 4th ABI register is a defined NULL.
  "wait4":      (61,  260),
  # std/osproc's libc-free startProcess: a pipe per std stream, dup2 to wire the
  # child's 0/1/2, close the unused ends, optional chdir (workingDir) / setpgid
  # (poDaemon). AArch64's asm-generic ABI replaces `pipe`/`dup2` with `pipe2`/`dup3`
  # (an extra flags arg), so they get -1 there and std/posix routes through the pair
  # below. (`execvp` is NOT here — it is not a syscall; posix.nim implements it on
  # top of `execve` + a PATH scan.)
  "pipe":       (22,  -1),
  "dup2":       (33,  -1),
  # The AArch64 replacements for the two above (each takes an extra flags arg);
  # std/posix routes `pipe`/`dup2` through them there.
  "pipe2":      (293, 59),
  "dup3":       (292, 24),
  "chdir":      (80,  49),
  "setpgid":    (109, 154),
  # getAppFilename → readlink("/proc/self/exe"). AArch64's asm-generic ABI has only
  # `readlinkat`, so -1 there and std/posix goes through the row below.
  "readlink":   (89,  -1),
  "readlinkat": (267, 78),
  "symlinkat":  (266, 36),
  # std/posix's libc-free `link` (`createHardlink`): asm-generic has no `link`.
  "linkat":     (265, 37),
  # std/terminal's isatty → ioctl(fd, TCGETS). Same number on both arches.
  "ioctl":      (16,  29),
  # Threads (`std/rawthreads`). `gettid` is the thread's own kernel id — libc has
  # no wrapper for it before glibc 2.30, which is why the C backend reaches it
  # through the generic `syscall()` and a libc-free build needs the name here.
  # `sched_setaffinity(pid, len, mask)` is the `pinnedToCpu` request; glibc's
  # `pthread_setaffinity_np` is this syscall plus a handle lookup, and a thread
  # that pins itself has no lookup to do.
  "gettid":     (186, 178),
  "sched_setaffinity": (203, 122),
  # `sched_getaffinity(pid, len, mask)` is how a libc-free build counts CPUs:
  # `std/cpuinfo` popcounts the mask, which is what `nproc` reports and what a
  # thread pool actually wants (the CPUs it MAY run on, not the ones fitted).
  "sched_getaffinity": (204, 123),
  # `clock_gettime(clk_id, timespec*)` backs `std/monotimes` and `std/times`.
  # libc serves it from the vDSO, which a static libc-free image cannot reach;
  # the syscall has identical semantics, just without the vDSO's saved
  # user/kernel transition. Without this row NOTHING in a `nimony n` build can
  # read a clock — a program cannot even time itself.
  "clock_gettime": (228, 113),
  # `nanosleep(req, rem)` — how a thread waits without spinning. std/threadpool's
  # idle poll and every backoff in the pool are written on it, so a libc-free
  # build that cannot reach it has no way to yield the CPU at all.
  "nanosleep":  (35,  101),
  # std/os filesystem mutators (mkdir/removeDir/removeFile/moveFile). AArch64's
  # asm-generic ABI replaced all of these with `*at` variants (mkdirat/unlinkat/
  # renameat), so they get -1 there and std/posix uses the rows below.
  "mkdir":      (83,  -1),
  "rmdir":      (84,  -1),
  "unlink":     (87,  -1),
  "rename":     (82,  -1),
  # Their AArch64 `*at` replacements. `rmdir` is `unlinkat(…, AT_REMOVEDIR)` and
  # `mkdir`/`unlink`/`rename` take an AT_FDCWD dirfd — the shuffles live in
  # std/posix (`linuxA64Raw`), so arkham only has to know the names.
  "mkdirat":    (258, 34),
  "unlinkat":   (263, 35),
  "renameat":   (264, 38),
  # std/os `setFilePermissions`. Same story: AArch64 only has `fchmodat`.
  "chmod":      (90,  -1),
  "fchmodat":   (268, 53),
  # `abort` is a libc function, not a syscall. For now we lower it to the `exit`
  # syscall so a libc-free build links and terminates (it takes no args, so the exit
  # code is whatever is in the syscall's code register — abort is a cold error path).
  "abort":      (60,  93),
  # io_uring. Arch-INDEPENDENT numbers: the interface arrived in Linux 5.1, well
  # after the syscall tables were unified, so x86-64 and AArch64 agree — unlike
  # every pair above, where they were assigned independently.
  #
  # These have no libc wrapper AT ALL (glibc exposes no `io_uring_enter`), which
  # is why `std/posix/io_uring` reaches them through the `syscall(NR, …)`
  # multiplexer under the C backend. That multiplexer is unreachable here: it is
  # variadic, it is libc, and `io_uring_enter` needs six arguments, so calling it
  # through `syscall` needs SEVEN and the seventh has nowhere to go. Naming them
  # directly is what lets the freestanding backend trap straight into the kernel.
  # Sockets. AArch64's numbers are the asm-generic ones; both columns were read
  # off `asm/unistd_64.h` and `asm-generic/unistd.h` rather than recalled.
  #
  # No `recv`/`send`: neither is a Linux syscall. glibc implements them as
  # `recvfrom(…, NULL, NULL)` / `sendto(…, NULL, 0)`, so a freestanding stdlib
  # has to spell that out rather than expect a trap keyed on the short name —
  # which is why they are absent here instead of guessed at.
  # `__NR_fcntl` is `__NR3264_fcntl` (25) on asm-generic, which on a 64-bit
  # target IS `fcntl64` — the same call. Its Nim declaration must be FIXED
  # arity (see `std/ioring`'s): one stub per C name means one arity.
  "fcntl":       (72,  25),
  "socket":      (41,  198),
  "socketpair":  (53,  199),
  "connect":     (42,  203),
  "accept":      (43,  202),
  "accept4":     (288, 242),
  "sendto":      (44,  206),
  "recvfrom":    (45,  207),
  "shutdown":    (48,  210),
  "bind":        (49,  200),
  "listen":      (50,  201),
  "getsockname": (51,  204),
  "getpeername": (52,  205),
  "setsockopt":  (54,  208),
  "getsockopt":  (55,  209),
  # epoll. `epoll_create` and `epoll_wait` are the LEGACY forms and exist only on
  # x86-64: the asm-generic ABI AArch64 uses carries just the `1`/`p` variants, so
  # a freestanding backend there must reach for `epoll_create1`/`epoll_pwait`.
  "epoll_create":  (213, -1),
  "epoll_create1": (291, 20),
  "epoll_ctl":     (233, 21),
  "epoll_wait":    (232, -1),
  "epoll_pwait":   (281, 22),
  "eventfd2":      (290, 19),
  "io_uring_setup":    (425, 425),
  "io_uring_enter":    (426, 426),
  "io_uring_register": (427, 427),
  # `getrandom(buf, buflen, flags)` — std/crypto/sysrand's CSPRNG. glibc/musl
  # export the same name with the kernel's argument order and result.
  "getrandom":     (318, 278)}

# ── FreeBSD/amd64 syscall table ──────────────────────────────────────────────
# The numbers are FreeBSD's own (`<sys/syscall.h>`), not Linux's. FreeBSD reports
# failure differently too — carry flag set and a POSITIVE errno in rax — and
# nifasm normalizes that at every `(syscall)` marker of a `freebsd_x64` image
# (`genSyscallMarkerX64`), so the stdlib sees the Linux `-errno` convention its
# `pcall` already expects. Only names whose kernel call has the libc function's
# semantics are listed: `getcwd`/`stat`/`lstat`/`pipe`/`gettid`/`futex` do NOT
# (the trap is `__getcwd` returning 0, `fstatat`, `pipe2`, `thr_self(&id)`,
# `_umtx_op`), so std/posix spells those out on top of the names below rather
# than letting a libc name silently mean something else.
const FreeBsdSyscalls* = {
  "read":        3,
  "write":       4,
  "open":        5,
  "close":       6,
  "openat":      499,
  "mmap":        477,
  "munmap":      73,
  "madvise":     75,
  "lseek":       478,
  "__getcwd":    326,
  "fstat":       551,   # the 64-bit-inode `fstat` (FreeBSD 12+)
  "fstatat":     552,
  "ftruncate":   480,
  # Returns the error number (not -1 + errno), exactly like the libc function.
  "posix_fallocate": 530,
  "_umtx_op":    454,
  "exit":        1,
  "_exit":       1,
  "abort":       1,     # see the Linux row
  "getpid":      20,
  "kill":        37,
  # The trap returns in BOTH processes; the child is told apart by rdx = 1, and
  # nifasm rewrites the child's rax to 0 (see `genSyscallMarkerX64`).
  "fork":        2,
  "execve":      59,
  "wait4":       7,
  "pipe2":       542,
  "dup2":        90,
  "chdir":       12,
  "setpgid":     82,
  "readlink":    58,
  "readlinkat":  500,
  "symlinkat":   502,
  "linkat":      495,
  "ioctl":       54,
  "thr_self":    432,
  "thr_new":     455,
  "thr_exit":    431,
  "cpuset_getaffinity": 487,
  "cpuset_setaffinity": 488,
  "clock_gettime": 232,
  "nanosleep":   240,
  "sched_yield": 331,
  "mkdir":       136,
  "rmdir":       137,
  "unlink":      10,
  "rename":      128,
  "mkdirat":     496,
  "unlinkat":    503,
  "renameat":    501,
  "chmod":       15,
  "fchmodat":    490,
  "fcntl":       92,
  "getdirentries": 554, # the 64-bit-inode `getdirentries` (FreeBSD 12+)
  "__sysctl":    202,
  "sysarch":     165,
  "socket":      97,
  "socketpair":  135,
  "connect":     98,
  "accept":      30,
  "accept4":     541,
  "sendto":      133,
  "recvfrom":    29,
  "shutdown":    134,
  "bind":        104,
  "listen":      106,
  "getsockname": 32,
  "getpeername": 31,
  "setsockopt":  105,
  "getsockopt":  118,
  "kqueue":      362,
  "kevent":      560,
  "getrandom":   563}

const
  FreeBsdX64ExitNr* = 1

const CLinkageGvars* = ["cmdCount", "cmdLine", "nimEnviron"]
  ## Runtime gvars that link by their bare C name (`<cName>.0`) across all bundled
  ## modules: defined+written by the generated `main`, read by std modules via
  ## `importc` (`cmdCount`/`cmdLine` ← std/cmdline; `nimEnviron` ← std/envvars,
  ## std/posix). See `collect` (same-module mapping) and `gvarRefName` (foreign).

const
  LinuxX64ExitNr* = 60
  LinuxA64ExitNr* = 93

proc lookupSyscall(name: string; freebsd = false): tuple[found: bool, x64, a64: int] =
  ## Resolve libc `name` to its (x86-64, AArch64) syscall numbers, or `found=false`
  ## if arkham does not lower it (the call then goes through the normal extern path).
  ## On FreeBSD there is only the amd64 column.
  if freebsd:
    for (n, nr) in FreeBsdSyscalls:
      if n == name: return (true, nr, -1)
    return (false, -1, -1)
  for (n, nr) in LinuxSyscalls:
    if n == name: return (true, nr[0], nr[1])
  result = (false, -1, -1)

# ── pass 0: collect the main module's top-level declarations ────────────────

proc parsePragmas(c: var Cursor; importcN, exportcN: var string;
                  intrinsic: var IntrinsicOp; asmProc: var bool;
                  dllN: var string; nakedProc: var bool; irqN: var string) =
  if c.substructureKind == PragmasU:
    c.into:
      while c.hasMore:
        let pk = c.pragmaKind
        case pk
        of AssemblerP:
          asmProc = true
          skip c
        of NakedP:
          nakedProc = true
          skip c
        of InterruptP:
          # `(interrupt "SysTick")` — the vector this proc handles. WHICH names
          # exist is this back end's question (sem deliberately does not ask), so
          # only the string is taken here; `generateCortexM` resolves it against the
          # target's table and refuses an unknown one BY NAME.
          c.into:
            if c.hasMore: (irqN = strVal(c); inc c)
        of ImportcP:
          c.into:
            if c.hasMore: (importcN = strVal(c); inc c)
        of ExportcP:
          c.into:
            if c.hasMore: (exportcN = strVal(c); inc c)
        of InstructionP, IntrinsicP:
          # `(instruction "bsf")` / `(intrinsic "Ctz")` — the argument names a row in
          # the shared `lib/intrinsics` enum, so this is a table lookup, not a match
          # against a C name. Sem already checked it against the signature.
          c.into:
            if c.hasMore and c.kind == StrLit:
              intrinsic = intrinsicOpByName(strVal(c),
                            (if pk == InstructionP: icPinned else: icPortable))
              inc c
            while c.hasMore: skip c
        of DynlibP:
          # `(dynlib "kernel32")` — the import library of a Windows import; the
          # Leng spelling of Nim's `dynlib` pragma, which hexer forwards onto the
          # declaration for the native backend instead of lowering it to a runtime
          # loader stub.
          c.into:
            if c.hasMore:
              dllN = strVal(c)      # normalized to the loader's spelling
              if not dllN.contains('.'): dllN.add ".dll"
              inc c
            while c.hasMore: skip c
        else: skip c
  else:
    skip c

proc parsePragmas(c: var Cursor; importcN, exportcN: var string;
                  intrinsic: var IntrinsicOp; asmProc: var bool;
                  dllN: var string) {.inline.} =
  var ignoredNaked = false
  var ignoredIrq = ""
  parsePragmas(c, importcN, exportcN, intrinsic, asmProc, dllN, ignoredNaked,
               ignoredIrq)

proc parsePragmas(c: var Cursor; importcN, exportcN: var string;
                  intrinsic: var IntrinsicOp; asmProc: var bool) {.inline.} =
  var ignoredDll = ""
  parsePragmas(c, importcN, exportcN, intrinsic, asmProc, ignoredDll)

proc parsePragmas(c: var Cursor; importcN, exportcN: var string;
                  intrinsic: var IntrinsicOp) {.inline.} =
  var ignored = false
  parsePragmas(c, importcN, exportcN, intrinsic, ignored)

proc parsePragmas*(c: var Cursor; importcN, exportcN: var string) {.inline.} =
  var ignored = NoIntrinsicOp
  parsePragmas(c, importcN, exportcN, ignored)

proc firstIntParamBits(decl: Cursor): int =
  ## The bit width of a proc's first integer parameter — the width its row's `W`
  ## bound, and the one thing an emitter needs beyond the opcode (a 32-bit `clz`
  ## counts from bit 31, not bit 63). 0 when there is no such parameter.
  result = 0
  var c = decl
  c.into:
    inc c                                   # name → params
    if c.kind == TagLit:
      var pc = c
      pc.into:
        while pc.hasMore:                   # drain every param: `into` must balance
          pc.into:                          # (param :name pragmas type)
            inc pc                          # name
            skip pc                         # pragmas
            if result == 0 and pc.kind == TagLit and pc.typeKind in {IT, UT, CT}:
              var b = pc
              inc b
              if b.kind == IntLit: result = int(intVal(b))
            while pc.hasMore: skip pc
    while c.hasMore: skip c

proc fixedParamCount(decl: Cursor): int =
  ## How many parameters a `{.varargs.}` importc declares BEFORE its variadic
  ## tail, or `-1` when the proc is not variadic. Leng materializes the marker as
  ## a synthetic trailing param whose type is `(varargs …)`, so the count is that
  ## param's index. Darwin's AArch64 ABI passes everything from there on the
  ## STACK rather than in registers, which is what the caller needs to know.
  result = -1
  var c = decl
  c.into:
    inc c                                   # name → params
    if c.kind == TagLit:
      var pc = c
      var i = 0
      pc.into:
        while pc.hasMore:                   # drain every param: `into` must balance
          pc.into:                          # (param :name pragmas type)
            inc pc                          # name
            skip pc                         # pragmas
            if result < 0 and pc.kind == TagLit and pc.typeKind == VarargsT:
              result = i
            while pc.hasMore: skip pc
          inc i
    while c.hasMore: skip c

proc globalsInOrder*(p: Program): seq[(SymId, Cursor)] =
  ## The module's globals in declaration order. A snapshot, so the caller may grow
  ## the program's tables while it walks them; and ordered, because a `Table` walk
  ## follows the hash function, which is not the same under every compiler.
  result = @[]
  for s in p.globalOrder: result.add (s, p.globals.getOrQuit(s))

proc tvarsInOrder*(p: Program): seq[(SymId, Cursor)] =
  ## `globalsInOrder` for the thread-locals.
  result = @[]
  for s in p.tvarOrder: result.add (s, p.tvars.getOrQuit(s))

proc resolveType*(p: var Program; c: Cursor): Cursor
proc slotOf*(p: var Program; c: Cursor): AsmSlot

proc hasCConvPragma(c: Cursor): bool =
  ## Does the `(pragmas …)` node at `c` name a C calling convention — any of them
  ## but `nimcall`? A convention pragma is how Leng says who is on the OTHER side of
  ## a call: `nimcall` (and a closure's, which lowers to it) is arkham's own, so both
  ## ends are code arkham generated; `cdecl`, `stdcall`, `noconv`, … are C's, so one
  ## end may be code arkham never saw. On x86-64 every one of them denotes the same
  ## ABI — the platform's.
  result = false
  if c.substructureKind != PragmasU: return false
  var pc = c
  pc.into:
    while pc.hasMore:
      if pc.kind == TagLit and pc.callConvKind notin {NoCallConv, Nimcall}: return true
      skip pc

proc isCConvProctype*(p: Program; c: Cursor): bool =
  ## Does this `(proctype . Params RetType Pragmas)` point at code that may be
  ## FOREIGN — a C convention (see `hasCConvPragma`)? On every OS such a callee
  ## owes arkham only the low bits of a narrow integer result: neither SysV, Win64
  ## nor AAPCS64 defines the rest of the register, while arkham keeps a sub-word
  ## integer EXTENDED to the full register (`sameRegRepr`).
  result = false
  var t = c
  if t.kind != TagLit or t.typeKind != ProctypeT: return false
  t.into:
    skip t                                    # the name slot (a proctype carries none)
    skip t                                    # params
    skip t                                    # return type
    if t.hasMore and hasCConvPragma(t): return true
    while t.hasMore: skip t

proc isCConvProc*(p: Program; decl: Cursor): bool =
  ## The definition-side mirror of `isCConvProctype`: may FOREIGN code call INTO
  ## this `(proc :name Params RetType Pragmas Body)`? Then its narrow integer
  ## parameters arrive with undefined upper bits and must be re-extended.
  result = false
  var c = decl
  c.into:
    inc c                                     # the proc's name
    skip c                                    # params
    skip c                                    # return type
    if c.hasMore and hasCConvPragma(c): return true
    while c.hasMore: skip c

proc isForeignAbiProctype*(p: Program; c: Cursor): bool =
  ## Does a call THROUGH this `(proctype . Params RetType Pragmas)` leave the image?
  ##
  ## Only on Windows, and only for a C-convention proctype (`isCConvProctype`). It
  ## matters because arkham's own convention is SysV whatever the OS (see
  ## `generateX64`), so a pointer to foreign code is the one indirect call that must
  ## be marshalled the Win64 way. `std/windows/winlean` reaches its `dynlib` imports
  ## exactly like this: each is a function-pointer global that `GetProcAddress`
  ## fills in, so the call site has only the proctype to go on.
  ##
  ## This used to ask for `stdcall` only. A `cdecl` proctype is the same thing on
  ## x86-64 — the platform ABI — and is how a library loaded by hand is called:
  ## `cast[proc (…) {.cdecl.}](GetProcAddress(…))` put its arguments in rdi/rsi
  ## while the DLL read rcx/rdx (nim-lang/nimony#3304).
  (p.windows or p.efi) and isCConvProctype(p, c)

proc isWin64AbiProc*(p: Program; decl: Cursor): bool =
  ## Does the OS call INTO this `(proc :name Params RetType Pragmas Body)`?
  ##
  ## The mirror of `isForeignAbiProctype`, and the half that was missing: that one
  ## answers "arkham calls OUT through this pointer, so marshal Win64", this one
  ## answers "something outside the image calls this proc, so RECEIVE Win64". A
  ## C-convention proc DEFINITION is that shape — `CreateThread`'s start routine, a
  ## window procedure, a `qsort` comparator, any callback handed to foreign code.
  ## It must agree with `isForeignAbiProctype`, or a callback stored in a `cdecl`
  ## proctype would be sent one convention and receive the other.
  ##
  ## Without it such a proc was generated like every other: its parameters read out
  ## of arkham's own SysV arrival registers while Windows had put them in rcx/rdx/…
  ## Nothing diagnosed that, because a proc definition and a proctype are different
  ## nodes and only the latter was asked the question.
  (p.windows or p.efi) and isCConvProc(p, decl)

const FullSigAggrByRefThreshold = 16
  ## The SysV/AAPCS64 by-value aggregate threshold (both targets use 16). Aggregates
  ## larger than this travel by reference. Kept here so `isDeclarativeAbi` (which has
  ## no `MachineDesc`) can classify a result the same way the code generator does.

proc spelling*(p: Program; sym: SymId): string {.inline.} =
  ## The TEXT of a symbol, built from the pool record. Call it where text is what
  ## is wanted — a diagnostic, a name that is built out of one — and nowhere
  ## else: identity is the id (`SymId`), and comparing spellings is the habit this
  ## backend moved away from.
  symString(p.pool, sym)

proc syprocAsmName*(cname, module: string): string =
  ## The asm symbol for the syscall syproc wrapping the C function `cname`:
  ## `` write`sys.0.<module> ``. It must be a proper SELF-MODULE symbol, since
  ## nifasm resolves cross-module symbols by full module-qualified name (the
  ## render compresses the suffix to a trailing dot and nifasm completes it
  ## back) — a basename-only `write.sys` would be unresolvable from another
  ## bundled module that calls it.
  ##
  ## The ROLE goes into the IDENTIFIER, where NIF puts a tag, and the
  ## disambiguator stays the number the spec says it is (nimony/#2457): a
  ## `.sys.` segment sat in the disambiguator's place and nothing but the
  ## convention "nimony's are numeric" kept it apart. The backtick keeps the
  ## result unspellable, so it still cannot collide with syncio's own
  ## `write.0.<module>`, and keying on the C name still collapses aliases —
  ## both `die` and `exit` (`importc "exit"`) give one syproc.
  result = derivedName(cname & ".0", "sys") & "." & module

proc rawSyscalls*(p: Program): bool {.inline.} =
  ## Whether a libc name the syscall table knows is lowered to a raw kernel trap:
  ## only on a Linux target that links no libc. Darwin and Windows have no stable
  ## syscall ABI, and a program linked with libc (`crtEntry`) calls libc's wrapper.
  not p.darwin and not p.windows and not p.crtEntry and not p.efi and not p.freestanding

proc entryReturns*(p: Program): bool {.inline.} =
  ## Whether the entry proc is CALLED and returns its exit status (Windows' thread
  ## thunk, crt's `_start`), rather than being jumped to by the kernel and ending in
  ## an `exit_group` trap (a freestanding Linux image).
  p.windows or p.crtEntry or p.efi or p.freestanding

proc extprocAsmName*(cname, module: string): string =
  ## The asm symbol for the extern declaration of the C function `cname`:
  ## `` write`c.0.<module> ``, mirroring `syprocAsmName` for the same reasons.
  result = derivedName(cname & ".0", "c") & "." & module

proc cNameOfAsmName*(p: Program; asmName: SymId): string =
  ## The C name back out of either of the two above: everything before the
  ## backtick that introduces the role tag. The whole spelling when there is
  ## none. Text in, text out — this is a question ABOUT the spelling, which is
  ## why it is one of the few places that materialises one.
  result = p.spelling(asmName)
  for i in 0 ..< result.len:
    if result[i] == '`':
      result = substr(result, 0, i-1)
      break

proc lengSym*(p: Program; name: string): SymId {.inline.} =
  ## Intern a SPELLING back into the Leng symbol it names — the inverse of
  ## `spelling`, and the boundary where a name that was BUILT (`csave.` + a
  ## local, a synthesized temp) joins the id-keyed world. Interning is
  ## idempotent, so a spelling the input already carried yields that symbol's id.
  symId(p.pool, name)

proc thisModuleSuffix*(p: Program): string =
  ## The main module's NIF symbol suffix (e.g. `sysvq0asl`), used to compress
  ## self-module symbol suffixes when serializing the embedded-index output.
  p.scheme.name

proc ptrTypeOf*(p: Program; elem: Cursor): Cursor =
  ## Synthesize the type of `(addr lvalue)`: a `(ptr <elem>)` whose pointee is a
  ## copy of the element type `elem`. The new buffer SHARES `elem`'s literals and
  ## tag pools, so any symbol / literal ids the copied subtree carries stay valid
  ## (cross-pool copies would corrupt them). The returned cursor keeps its backing
  ## alive via the refcounted owner (the same idiom as `procPtr`). Mirrors
  ## `leng/typenav.getTypeImpl`'s `AddrC` case — a pointer is not just 8 bytes, it
  ## carries the pointee type so `(deref (addr x))` / `(pat (addr x) i)` navigate.
  var buf = createTokenBuf(8, sharedPool = elem.pool, sharedTags = elem.tags)
  buf.openTag registerTag(elem.tags, "ptr")
  buf.addSubtree elem
  buf.closeTag()
  result = beginRead(buf)

proc procSigType(declStart: Cursor): Cursor =
  ## The TYPE of a proc used as a VALUE: its signature `(proctype . <params> <ret>
  ## <pragmas>)`, synthesized from the `(proc :name params ret pragmas body)` decl. Shares
  ## the decl's literal/tag pools so copied symbol/literal ids stay valid, and the owner
  ## refcount keeps it alive (the same idiom as `ptrTypeOf`/`procPtr`). Letting `getType`
  ## return this for a proc symbol makes a call's result type fall out of "the return type
  ## of the callee's proctype" uniformly — no static-vs-indirect special case.
  var d = declStart
  var buf = createTokenBuf(16, sharedPool = declStart.pool, sharedTags = declStart.tags)
  buf.openTag registerTag(declStart.tags, "proctype")
  buf.addDotToken()                            # the name slot (a proctype carries none)
  d.into:
    inc d                                      # skip the proc name
    buf.addSubtree d; skip d                   # params
    buf.addSubtree d; skip d                   # return type
    buf.addSubtree d; skip d                   # pragmas
    while d.hasMore: skip d                    # body (and anything else — `into` must drain)
  buf.closeTag()
  result = beginRead(buf)

proc missingImportLib(p: Program; importcN, dllN: string): string =
  ## `importcN` when nothing could bind this extern: on Windows there is no implicit
  ## import library, so an extern must NAME its dll (a `dynlib: "kernel32"` on the
  ## Nim decl → `(dynlib …)` in Leng). Linked with the crt it need not: the system
  ## linker binds it (libc through the crt's import libraries, or a foreign object).
  if p.efi: "efi:" & importcN    # nothing at all binds an extern in a UEFI image
  elif p.freestanding: "freestanding:" & importcN  # nor in a freestanding one
  elif p.windows and dllN.len == 0 and not p.crtEntry: importcN
  else: ""

proc checkImportLib*(tgt: CallTarget) =
  ## Called where a call to an extern is GENERATED, not where it is declared: the
  ## stdlib declares the API of every OS it supports, and after the target
  ## conditions are folded most of those declarations are never called.
  if tgt.missingImportLib.len > 4 and tgt.missingImportLib.substr(0, 3) == "efi:":
    quit "arkham: `" & tgt.missingImportLib.substr(4) & "` is an `importc` " &
      "procedure, and a UEFI application has nothing to bind it to — no libc, no " &
      "syscalls, no import table. Implement it in Nimony, or reach the firmware " &
      "through the SystemTable (`EfiArgs`)"
  const Fs = "freestanding:"
  if tgt.missingImportLib.len > Fs.len and tgt.missingImportLib.substr(0, Fs.len - 1) == Fs:
    quit "arkham: `" & tgt.missingImportLib.substr(Fs.len) & "` is an `importc` " &
      "procedure, and a freestanding program has nothing to bind it to — no libc " &
      "and no dynamic linker. Implement it in Nimony, in the OS module (`--os:PATH`)"
  if tgt.missingImportLib.len > 0:
    quit "arkham: the Windows extern `" & tgt.missingImportLib &
      "` names no import library; annotate the declaration with " &
      "`dynlib` (e.g. `dynlib: \"kernel32\"`)"

proc embeddedTypeRefs(c: Cursor; acc: var seq[SymId]) =
  ## The named types the type tree at `c` contains BY VALUE: an object's base
  ## and its fields' types, an array's element. A pointer's pointee and a proc
  ## type's signature are not embedded — nifasm resolves those lazily.
  if c.kind == Symbol:
    acc.add c.symId
  elif c.kind == TagLit:
    if c.typeKind in {PtrT, AptrT, ProctypeT}: return
    var cc = c
    cc.into:
      while cc.hasMore:
        embeddedTypeRefs(cc, acc)
        skip cc

proc orderTypesByEmbedding(list: var seq[(SymId, Cursor)]) =
  ## Leng keeps a type section in source order, where a type may name one
  ## declared after it (`C = object of Base` before `Base`). arkham inlines a
  ## field's object type but names a BASE type, and nifasm resolves such a name
  ## as it reads the declaration — so a derived type ahead of its base was
  ## "Unknown type". Each type is emitted after every type it embeds; otherwise
  ## the declaration order stands. Leng has no by-value cycles to break.
  var index = initTable[SymId, int]()
  for i, (name, _) in list: index[name] = i
  var state = newSeq[int](list.len)             # 0 unvisited, 1 on stack, 2 done
  var ordered = newSeqOfCap[(SymId, Cursor)](list.len)
  proc visit(i: int; list: seq[(SymId, Cursor)]; index: Table[SymId, int];
             state: var seq[int]; ordered: var seq[(SymId, Cursor)]) =
    if state[i] != 0: return
    state[i] = 1
    var deps: seq[SymId] = @[]
    var c = list[i][1]
    c.into:
      inc c                                     # name
      skip c                                    # type pragmas
      embeddedTypeRefs(c, deps)
      while c.hasMore: skip c                   # drain so `into` stays balanced
    for d in deps:
      let j = index.getOrDefault(d, -1)
      if j >= 0: visit(j, list, index, state, ordered)
    state[i] = 2
    ordered.add list[i]
  for i in 0 ..< list.len: visit(i, list, index, state, ordered)
  list = ordered

proc collect*(buf: var TokenBuf; inputPath: string; tags: TagPool;
              darwin = false; windows = false; crtEntry = false;
              freebsd = false; facts: seq[string] = @[]; efi = false;
              freestanding = false): Program =
  ## `darwin` selects the Mach-O target, which links dynamically against
  ## libSystem (dyld + PLT). Unlike the static-ELF Linux target, an `importc`'d
  ## libc name there resolves through the dynamic linker, so it must go through
  ## the normal extern path rather than being lowered to a raw kernel trap —
  ## Darwin's syscall numbers and `svc #0x80` convention differ from Linux's, and
  ## raw syscalls are unstable ABI on macOS. See the syscall branch below.
  ##
  ## `windows` selects the PE/Win64 target and rules out raw syscalls for the same
  ## reason, more strongly: Windows has no stable syscall ABI at all, so EVERY
  ## `importc` — including the POSIX-looking names `lookupSyscall` knows — binds
  ## through the import table. The syscall table is x86-64/AArch64 LINUX numbers;
  ## consulting it here would silently turn e.g. an `importc: "read"` into a trap
  ## into the NT kernel with Linux argument registers.
  result = Program(callTarget: initTable[SymId, CallTarget](),
                   typeDecls: initTable[SymId, Cursor](),
                   globals: initTable[SymId, Cursor](),
                   tvars: initTable[SymId, Cursor](),
                   loaded: initTable[string, ForeignModule](),
                   gvarCName: initTable[SymId, SymId](),
                   importcOnlyGvars: initHashSet[SymId](),
                   scheme: splitModulePath(inputPath), tags: tags, facts: facts,
                   pool: buf.pool, thisModule: buf.pool.strings.getOrIncl(
                     splitModulePath(inputPath).name),
                   darwin: darwin, windows: windows, crtEntry: crtEntry, efi: efi, freestanding: freestanding,
                   freebsd: freebsd)
  block:
    # A standalone `(proctype)` parsed against the shared tag pool; its cursor
    # outlives this buffer (the owner refcount keeps the data alive).
    var ptBuf = parseFromBuffer("(proctype)", "", sharedTags = tags)
    result.procPtr = beginRead(ptBuf)
    var npBuf = parseFromBuffer("(ptr (void))", "", sharedTags = tags)
    result.voidPtr = beginRead(npBuf)
    var slBuf = parseFromBuffer("(aptr (c 8))", "", sharedTags = tags)
    result.strLitType = beginRead(slBuf)
    var nilBuf = parseFromBuffer("(nil)", "", sharedTags = tags)
    result.nilLit = beginRead(nilBuf)
    # The synthesized types a LITERAL gets. Target-width, not a fixed 64: an
    # integer literal is a platform `int`, and a float literal is the widest
    # float the target has. Hardcoding 64 made every literal's type wider than
    # the machine on Cortex-M — visible as `(rebind :b.0 (i 64) …)` for a `(u 8)`
    # local, which nifasm rightly refuses. `collect` runs after `setTargetWord`.
    let iw = $wordBits()
    var itBuf = parseFromBuffer("(i " & iw & ")", "", sharedTags = tags)
    result.intType = beginRead(itBuf)
    var utBuf = parseFromBuffer("(u " & iw & ")", "", sharedTags = tags)
    result.uintType = beginRead(utBuf)
    var ctBuf = parseFromBuffer("(c 8)", "", sharedTags = tags)
    result.charType = beginRead(ctBuf)
    var ftBuf = parseFromBuffer("(f " & $(maxFloatSize() * 8) & ")", "",
                                sharedTags = tags)
    result.floatType = beginRead(ftBuf)
    var btBuf = parseFromBuffer("(bool)", "", sharedTags = tags)
    result.boolType = beginRead(btBuf)
  assert buf.beginRead().stmtKind == StmtsS, "Leng top level must be (stmts …)"
  # Pass 1: register every type declaration. Procs (pass 2) resolve their
  # param/return types for the signature, and a proc may reference a type
  # declared *later* in the module (e.g. a tuple-instance returned by a helper),
  # so all types must be in `typeDecls` before any proc is processed.
  var ct = buf.beginRead()
  ct.into:
    while ct.hasMore:
      if ct.stmtKind == TypeS:
        let typeStart = ct
        var tc = ct
        tc.into:
          result.typeDecls[tc.symId] = typeStart
          result.mainTypeList.add (tc.symId, typeStart)   # emitted as text
          while tc.hasMore: skip tc           # drain so `into` stays balanced
      skip ct
  orderTypesByEmbedding(result.mainTypeList)
  # Pass 2: globals, thread-locals and procs.
  var c = buf.beginRead()
  c.into:
    while c.hasMore:
      if c.stmtKind in {GvarS, TvarS, ConstS}:
        let gStart = c
        var gc = c
        # A thread-local is a thread-local on every target, Windows included.
        #
        # It was collected as an ORDINARY GLOBAL here on the premise that "the PE
        # image is single-threaded (the native backend spawns no threads)". That was
        # never true — `std/rawthreads` calls `CreateThread` and `std/threadpool`
        # spawns one worker per core — so what the demotion actually did was give
        # every thread ONE shared copy of every thread-local, silently. Including
        # `system/memory.allocator`, i.e. one unlocked heap region for all threads.
        # See `x64/mem.emTvarAddr` for how Windows reaches the real per-thread block.
        let isTvar = c.stmtKind == TvarS
        gc.into:
          let nm = gc.symId; inc gc
          if isTvar:
            if not result.tvars.hasKey(nm): result.tvarOrder.add nm
            result.tvars[nm] = gStart            # thread-local (macOS TLV)
          else:
            if not result.globals.hasKey(nm): result.globalOrder.add nm
            result.globals[nm] = gStart          # ordinary .bss global / const
          # An importc/exportc gvar uses its bare C name so the (single) nifasm
          # root scope links an `exportc` definition to `importc` references across
          # bundled modules (C-style global linkage). importc-WITHOUT-exportc means
          # the slot is defined elsewhere — record it so genGlobal emits no slot.
          var gImportc, gExportc = ""
          parsePragmas(gc, gImportc, gExportc)
          if gImportc.len > 0 and not isTvar: result.importcGvars.incl nm
          if not isTvar:                           # tvars use FS-segment access, not emGlobalAddr
            # Canonical C-linkage symbol: `<cName>.0`. A trailing numeric
            # disambiguator with NO module suffix is (a) a valid NIF Symbol token (a
            # bare `cName` would tokenize as an Ident nifasm rejects) and (b) treated
            # as module-less by `extractModule`, so it lives in nifasm's shared root
            # scope and links the same name across every bundled module.
            #
            # Scoped to the runtime's genuine cross-module exportc/importc gvar PAIRS
            # (`cmdCount`/`cmdLine`/`nimEnviron`: defined+written by the generated
            # `main`, read by `std/cmdline` / `std/envvars` / `std/posix`). A blanket
            # redirect would break the many importc consts that have NO in-bundle
            # definition (e.g. `__ATOMIC_RELAXED`): those rely on falling through to a
            # local zeroed slot, so they must keep their NIF name. (A full C-linkage
            # namespace in nifasm would generalize this.) See CLinkageGvars (top-level)
            # and gvarRefName for the cross-module (foreign-reference) resolution.
            if gExportc.len > 0 and gExportc in CLinkageGvars:
              result.gvarCName[nm] = result.lengSym(gExportc & ".0")
            elif gImportc.len > 0 and gImportc in CLinkageGvars:
              result.gvarCName[nm] = result.lengSym(gImportc & ".0")
              result.importcOnlyGvars.incl nm
          while gc.hasMore: skip gc           # drain so `into` stays balanced
        skip c
      elif c.stmtKind == ProcS:
        let procStart = c
        var pname = default(SymId)
        var importcN, exportcN, dllN = ""
        var retFloat = false
        var retType: Cursor
        var intrinsic = NoIntrinsicOp
        var asmProc = false
        var nakedProc = false
        var irqN = ""
        c.into:
          pname = c.symId; inc c              # name
          skip c                              # params
          retType = c                         # return-type cursor (for getType)
          retFloat = c.kind == TagLit and c.typeKind == FT   # `(f N)` return → v0
          skip c                              # return type
          parsePragmas(c, importcN, exportcN, intrinsic, asmProc, dllN, nakedProc, irqN)
          skip c                              # body
        let sigType = procSigType(procStart)  # the proc-value's `(proctype …)` (for getType)
        if intrinsic != NoIntrinsicOp:
          # An intrinsic declares an instruction, not a callable: there is no body to
          # emit, no extern to import and no call target. Applications of it arrive as
          # `(instr …)`, which never routes through `callTarget`.
          result.instrTarget[pname] = InstrTarget(op: intrinsic, retType: retType,
                                                  argBits: firstIntParamBits(procStart))
        elif importcN in ["memcpy", "memmove", "memset", "memcmp"]:
          # C mem* intrinsic: lowered inline (no libc dependency) — see genMemIntrin.
          result.callTarget[pname] = CallTarget(memIntrin: importcN, retType: retType, sigType: sigType)
        elif importcN in ["__builtin_ctzll", "__builtin_ctz",
                          "__builtin_clzll", "__builtin_clz",
                          "__builtin_popcountll", "__builtin_popcount",
                          "__builtin_bswap16", "__builtin_bswap32", "__builtin_bswap64",
                          "__builtin_wasm_memory_size", "__builtin_wasm_memory_grow"]:
          # GCC bit builtin (count-trailing/leading-zeros, popcount, byte-swap):
          # lowered inline to a native bit instruction — no libc/extproc. See
          # `emitBitBuiltin`. (nimony's `firstSetBit`/`countTrailingZeroBits`
          # reach `ctz64` ⇒ `__builtin_ctzll` ⇒ a single `bsf`; clz and clzll
          # share the path, splitting a 64-bit operand on 32-bit targets and
          # using a SWAR fallback on baseline RV32.)
          result.callTarget[pname] = CallTarget(bitBuiltin: importcN, retType: retType, sigType: sigType)
        elif result.rawSyscalls and importcN.len > 0 and
            lookupSyscall(importcN, result.freebsd).found:
          # A Linux syscall: lowered to a raw kernel trap (no libc, no PLT). Emitted
          # as a `(syproc …)` whose proctype puts args in the syscall ABI registers
          # and declares the kernel's clobbers; calls go through the declarative
          # `(prepare …)` path with a `(syscall)`/`(svc)` marker. See genCall.
          let (_, x64Nr, a64Nr) = lookupSyscall(importcN, result.freebsd)
          # Keying on the C `importcN` (not the proc's own `pname`) collapses aliases —
          # e.g. both `die` and `exit` (`importc "exit"`) → one syproc. See
          # `syprocAsmName` for the shape and why it is that shape.
          let asmN = result.lengSym(syprocAsmName(importcN, thisModuleSuffix(result)))
          result.callTarget[pname] = CallTarget(asmName: asmN, extern: false,
                                                syscall: true, sysNr: x64Nr, sysNrA64: a64Nr,
                                                retType: retType, sigType: sigType)
          # Record one syproc decl per distinct syscall symbol.
          var already = false
          for sp in result.syscalls:
            if sp.asmName == asmN: already = true; break
          if not already:
            result.syscalls.add SyscallProc(asmName: asmN, decl: procStart,
                                            sysNr: x64Nr, sysNrA64: a64Nr)
        elif importcN.len > 0:
          # A basename-only `write.0` has one dot, so the render would treat it as
          # module-LOCAL and leave it out of the `.index` — unresolvable when this
          # module is a foreign module of a bundle. See `extprocAsmName`.
          let asmN = result.lengSym(extprocAsmName(importcN, thisModuleSuffix(result)))
          # The external symbol as the linker spells it: Mach-O prefixes every C
          # symbol with an underscore, PE and ELF do not.
          result.externOrder.add Extern(asmName: asmN, decl: procStart, dll: dllN,
                                        extName: (if darwin: "_" & importcN else: importcN))
          # A Windows extern is called DECLARATIVELY (`(arg pN)` against the signature
          # its `(extproc …)` decl carries) — see `emitWinExtproc`. That is what gives
          # the 5th+ argument of e.g. `WriteFile` a checked stack slot above the Win64
          # shadow space; the Darwin path marshals into raw ABI registers and so tops
          # out at the 6 SysV argument registers.
          let fixed = fixedParamCount(procStart)
          result.callTarget[pname] = CallTarget(asmName: asmN, extern: true,
                                                isVarargs: fixed >= 0, fixedParams: fixed,
                                                retFloat: retFloat, retType: retType, sigType: sigType,
                                                missingImportLib: missingImportLib(result, importcN, dllN))
          result.needsLibSystem = true
        else:
          # The program entry is the C `main` (`exportc "main"`). Every OTHER
          # exported proc (`exportc "nimStrDestroy"`, …) is an ordinary proc whose
          # C name is irrelevant to this self-contained image — it must keep its
          # NIF name `pname` so cross-module calls (e.g. `=destroy.2.<mod>`) resolve.
          # (The old `exportcN.len > 0` test wrongly renamed all of them to `main.0`.)
          let entry = exportcN == "main"
          let asmN = if entry: result.lengSym("main.0") else: pname
          result.callTarget[pname] = CallTarget(asmName: asmN, extern: false,
                                                retFloat: retFloat, retType: retType, sigType: sigType,
                                                # A `stdcall` DEFINITION receives Windows'
                                                # convention (`isWin64AbiProc`), so a call to
                                                # it from inside the image must send that —
                                                # the same flag an indirect call through a
                                                # `stdcall` proctype already sets.
                                                foreignAbi: isWin64AbiProc(result, procStart))
          result.procs.add ProcInfo(asmName: asmN, decl: procStart, isEntry: entry,
                                    isAsm: asmProc, isNaked: nakedProc, irqName: irqN)
      else:
        skip c
  # Emit the entry proc first so it begins the text section.
  for i in 0 ..< result.procs.len:
    if result.procs[i].isEntry and i != 0:
      swap result.procs[0], result.procs[i]
      break

# ── cross-module type lookup (lazy foreign-module loading) ──────────────────

proc loadModule(p: var Program; suffix: string): ForeignModule =
  ## Load (and cache) the foreign module identified by `suffix`. Its file is
  ## `<dir-of-main>/<suffix><ext-of-main>` (the same scheme leng uses). The file
  ## must carry an embedded `.indexat` index (run `nimony/tools/reindex.nim` on
  ## hand-written fixtures); the shared `nifmodules` loader keeps the reader open
  ## for lazy per-symbol jumps.
  if p.loaded.hasKey(suffix): return p.loaded.getOrQuit(suffix)
  var sc = p.scheme
  sc.name = suffix
  let path = $sc
  let m = openForeignModule(path)
  if not m.hasEmbeddedIndex:
    raiseAssert "arkham: module has no embedded index (reindex it): " & path
  p.loaded[suffix] = m
  result = m

proc lookupType*(p: var Program; id: SymId): Cursor =
  ## The `(type :name …)` declaration for the type symbol `id`, resolving across
  ## modules. A name with a module suffix (`Foo.0.othermod`) triggers loading that
  ## module (via its `.indexat` index when present); the decl is cached in
  ## `typeDecls` and recorded in `requestedForeign` as a cross-module dependency.
  ##
  ## Keyed by POOL ID, so the resolved case — every call after the first for a given
  ## type, which is the overwhelming majority — is an integer hash. The NAME is
  ## materialised only where the work is string work anyway: splitting the module
  ## suffix off, and asking a foreign module's index for a symbol (that index is
  ## keyed by text). Foreign decls are interned into `p.pool` (see `getDecl`), so an
  ## id from a foreign type's body is comparable with a main-module one.
  if p.typeDecls.hasKey(id): return p.typeDecls.getOrQuit(id)
  let name = symString(p.pool, id)
  let s = splitSymName(name)
  if s.module.len == 0:
    raiseAssert "arkham: unknown type " & name
  # A reference qualified with our OWN module suffix denotes a local type whose
  # decl `collect` registered under its unqualified (local) name. De-qualify and
  # retry locally rather than (wrongly) trying to load ourselves as a foreign
  # module — generic-instance names like `t.0.I….<self>.<self>` are the case.
  if s.module == p.scheme.name:
    let localName = name[0 ..< name.len - s.module.len]
    let localId = symId(p.pool, localName)
    if p.typeDecls.hasKey(localId): return p.typeDecls.getOrQuit(localId)
    raiseAssert "arkham: unknown local type " & name
  let m = loadModule(p, s.module)
  if not hasDecl(m, name):
    raiseAssert "arkham: type " & name & " not found in module " & s.module
  let d = getDecl(m, name, p.tags, p.pool)
  p.typeDecls[id] = d
  p.requestedForeign.add (id, d)
  result = d

proc lookupForeignDecl*(p: var Program; sym: SymId; found: var bool): Cursor =
  ## The top-level declaration (`gvar|var|const|tvar|proc|type :name …`) for a
  ## cross-module symbol, loaded from the owning module's embedded index (same
  ## scheme as `lookupType`). Sets `found=false` for an unqualified name, a
  ## reference to our own module, or a symbol absent from the foreign module —
  ## so a single call classifies "local vs foreign" without a separate probe.
  ## A resolved decl is recorded in `requestedForeign` so nifasm links it.
  ##
  ## Keyed by POOL ID: the module suffix is a component the symbol record already
  ## carries, so the cheap answers ("ours", "module-less") cost an integer compare
  ## and the spelling is materialised only for the index query, which is text.
  result = default(Cursor)
  found = false
  let module = symModuleId(p.pool, sym)
  if module == p.thisModule: return
  if module == StrId(0):
    # A module-less symbol has no owning module to load from and the embedded
    # index never lists single-dot names. Hexer hoists surviving proc-level
    # consts to module-suffixed top-level decls, and the C-linkage gvars
    # resolve through `gvarRefName` — nothing legitimate reaches here.
    return
  let suffix = p.pool.strings[module]
  let m = loadModule(p, suffix)
  let name = symString(p.pool, sym)
  if not hasDecl(m, name): return
  result = getDecl(m, name, p.tags, p.pool)
  p.requestedForeign.add (sym, result)
  found = true

proc gvarAsmName*(p: Program; sym: SymId): SymId =
  ## The asm-NIF symbol for a global reference: an importc/exportc gvar uses its
  ## bare C name (shared root-scope linkage across bundled modules); any other
  ## global keeps its fully-qualified NIF name.
  result = p.gvarCName.getOrDefault(sym, NoTypeSym)
  if result == NoTypeSym: result = sym

proc isForeignSym*(p: Program; sym: SymId): bool =
  ## True if `sym`'s qualified module is a DIFFERENT module than the one being
  ## compiled (so it must be resolved via its owning module, not the local tables).
  ## Two integer compares: the module suffix is a component of the symbol record,
  ## and `thisModule` is the same string interned once.
  let module = symModuleId(p.pool, sym)
  module != StrId(0) and module != p.thisModule

proc externOf*(p: Program; asmName: SymId): Extern =
  ## The extern `asmName` names: one this module declares, or a foreign
  ## `{.varargs.}` one it calls. `asmName == NoSymId` when there is none.
  result = default(Extern)
  for e in p.externOrder:
    if e.asmName == asmName: return e
  for e in p.foreignVarargs:
    if e.asmName == asmName: return e

proc foreignCallTarget*(p: var Program; sym: SymId): CallTarget =
  ## Resolve a cross-module proc reference to a callable target by loading its
  ## declaration from the owning module's embedded index. The asm symbol is the
  ## fully-qualified NIF name; nifasm auto-imports `<module>.asm.nif` and links it.
  let name = symString(p.pool, sym)
  let s = splitSymName(name)
  assert s.module.len > 0 and s.module != p.scheme.name,
    "arkham: not a foreign proc: " & name
  let m = loadModule(p, s.module)
  assert hasDecl(m, name), "arkham: foreign proc not found: " & name
  let declCur = getDecl(m, name, p.tags, p.pool)
  var d = declCur
  var retFloat = false
  var retType: Cursor
  var importcN, exportcN, dllN = ""
  var intrinsic = default(IntrinsicOp)
  var asmProc = false
  d.into:
    inc d                                     # name
    skip d                                    # params
    retType = d
    retFloat = d.kind == TagLit and d.typeKind == FT
    skip d                                    # return type
    parsePragmas(d, importcN, exportcN, intrinsic, asmProc, dllN)
    while d.hasMore: skip d                    # body
  let sigType = procSigType(declCur)
  # A cross-module call must classify the foreign decl EXACTLY as the owning
  # module's pass 0 did (see `collect`): an `importc`'d syscall / mem*
  # intrinsic / bit builtin is lowered inline (or to a `<name>.sys.<mod>` syproc
  # the foreign module emits), NOT called by its plain `<name>.0.<mod>` symbol —
  # which would be an unresolved extern. The asm symbol for a foreign syscall is
  # the foreign module's `<importc>.sys.<that module>` (its suffix is `s.module`).
  if importcN in ["memcpy", "memmove", "memset", "memcmp"]:
    result = CallTarget(memIntrin: importcN, retType: retType, sigType: sigType)
  elif importcN in ["__builtin_ctzll", "__builtin_ctz",
                    "__builtin_clzll", "__builtin_clz",
                    "__builtin_popcountll", "__builtin_popcount",
                    "__builtin_bswap16", "__builtin_bswap32", "__builtin_bswap64",
                    "__builtin_wasm_memory_size", "__builtin_wasm_memory_grow"]:
    result = CallTarget(bitBuiltin: importcN, retType: retType, sigType: sigType)
  elif p.rawSyscalls and importcN.len > 0 and lookupSyscall(importcN, p.freebsd).found:
    let (_, x64Nr, a64Nr) = lookupSyscall(importcN, p.freebsd)
    result = CallTarget(asmName: p.lengSym(syprocAsmName(importcN, s.module)), extern: false,
                        syscall: true, sysNr: x64Nr, sysNrA64: a64Nr,
                        retType: retType, sigType: sigType)
  elif importcN.len > 0:
    # A genuine libc extern (the foreign module records it in its own externOrder
    # + needsLibSystem; here we only need the matching call target). The asm name
    # is the module-qualified name the foreign module's extern decl uses (see
    # the externOrder naming in `collect`).
    p.needsLibSystem = true
    let asmN = p.lengSym(extprocAsmName(importcN, s.module))
    # A variadic extern must be called through a declaration of the call's shape,
    # exactly as in the owning module — inlined into another module it is still
    # `printf`/`ioctl`, and Darwin AArch64 still wants its tail on the stack.
    let fixed = fixedParamCount(declCur)
    if fixed >= 0 and externOf(p, asmN).asmName == NoSymId:
      p.foreignVarargs.add Extern(asmName: asmN, decl: declCur, dll: dllN,
                                  extName: (if p.darwin: "_" & importcN else: importcN))
    result = CallTarget(asmName: asmN, extern: true, retFloat: retFloat,
                        isVarargs: fixed >= 0, fixedParams: fixed,
                        retType: retType, sigType: sigType,
                        missingImportLib: missingImportLib(p, importcN, dllN))
  else:
    result = CallTarget(asmName: sym, extern: false, retFloat: retFloat,
                        retType: retType, sigType: sigType,
                        foreignAbi: isWin64AbiProc(p, declCur))

proc instrTargetOf*(p: var Program; sym: SymId): InstrTarget =
  ## The row an `(instr SYM …)` names, resolving across modules. A same-module
  ## symbol was registered by `collect`; a foreign one is loaded from its owning
  ## module's embedded index and classified the SAME way that module's pass 0 did
  ## — the pragma travels with the declaration, so there is nothing to re-derive.
  if p.instrTarget.hasKey(sym): return p.instrTarget.getOrQuit(sym)
  var found = false
  let declCur = lookupForeignDecl(p, sym, found)
  if not found:
    raiseAssert "arkham: (instr …) on an unknown proc: " & symString(p.pool, sym)
  var d = declCur
  var retType: Cursor
  var importcN, exportcN = ""
  var op = NoIntrinsicOp
  d.into:
    inc d                                     # name
    skip d                                    # params
    retType = d
    skip d                                    # return type
    parsePragmas(d, importcN, exportcN, op)
    while d.hasMore: skip d                   # body
  if op == NoIntrinsicOp:
    raiseAssert "arkham: (instr …) on a proc without an instruction/intrinsic pragma: " &
      symString(p.pool, sym)
  result = InstrTarget(op: op, retType: retType, argBits: firstIntParamBits(declCur))
  p.instrTarget[sym] = result

proc gvarRefName*(p: var Program; sym: SymId): SymId =
  ## Like `gvarAsmName`, but also resolves a CLinkage gvar referenced from a
  ## DIFFERENT module than the one that declares it (e.g. `std/posix`'s
  ## `posix_environ {.importc:"nimEnviron".}` read from `std/os`). The per-module
  ## `gvarCName` only covers same-module decls, so a foreign reference would keep
  ## its raw NIF name and fail to link against the canonical `<cName>.0` slot. We
  ## load the owning module's decl, and if its importc/exportc name is a CLinkage
  ## gvar, map to `<cName>.0` (and cache it).
  let local = p.gvarCName.getOrDefault(sym, NoTypeSym)
  if local != NoTypeSym: return local
  let nifName = symString(p.pool, sym)
  if isForeignSym(p, sym):
    let s = splitSymName(nifName)
    let m = loadModule(p, s.module)
    if hasDecl(m, nifName):
      let declCur = getDecl(m, nifName, p.tags, p.pool)
      var d = declCur
      var importcN, exportcN = ""
      d.into:
        inc d                                   # name
        parsePragmas(d, importcN, exportcN)     # at the pragmas node
        while d.hasMore: skip d                 # drain (type, value)
      let cname =
        if exportcN.len > 0 and exportcN in CLinkageGvars: exportcN
        elif importcN.len > 0 and importcN in CLinkageGvars: importcN
        else: ""
      if cname.len > 0:
        result = p.lengSym(cname & ".0")
        p.gvarCName[sym] = result               # cache for subsequent refs
        return
  result = sym

# ── named-type resolution ───────────────────────────────────────────────────

proc typeBody(p: var Program; typeSym: SymId): Cursor =
  ## The body (3rd child) of a named type decl `(type :name pragmas body)`.
  var d = lookupType(p, typeSym)
  d.into:
    inc d; skip d                             # name, type-pragmas
    result = d                                # the body (a copy)
    skip d                                    # balance the `into`

proc resolveType*(p: var Program; c: Cursor): Cursor =
  ## Follow named-type `Symbol`s (across modules) to the underlying structural
  ## type. A type that is not a named alias is returned unchanged.
  result = c
  var guard = 0
  while result.kind == Symbol:
    result = typeBody(p, result.symId)   # the token carries the id; no string is minted
    inc guard
    assert guard < 1000, "arkham: cyclic type alias"

# ── object-variant union branches ───────────────────────────────────────────

proc unionBranchBody*(c: Cursor): Cursor =
  ## The payload of a union child. A `{.union.}`'s children are `(object …)` /
  ## `(fld …)` nodes and are returned unchanged; an object VARIANT's are
  ## `(of RANGES BODY)` / `(else BODY)` branches, for which the BODY is returned
  ## — a `.` when the branch declares no fields (`of x: nil`). The two shapes
  ## never mix, so the child tag alone tells them apart.
  result = c
  let k = c.substructureKind
  if k in {OfU, ElseU}:
    var n = c
    n.into:
      if k == OfU: skip n                        # the `(ranges …)` selectors
      result = n                                 # the body (a copy; `n` walks on)
      while n.hasMore: skip n                    # drain so `into` stays balanced

# ── size / layout (name-resolving — lives here, not in slots) ────────────────

proc typeSizeAlign*(p: var Program; c: Cursor): (int, int)

proc unionSizeAlign(p: var Program; unionc: Cursor): (int, int) =
  ## A union's branches OVERLAP: size = max(branch size), align = max(branch align).
  ## A `{.union.}`'s children are `(object …)` / `(fld …)` nodes directly; an object
  ## VARIANT's are `(of RANGES BODY)` / `(else BODY)` branches whose body is the
  ## `(object …)` (or `.` when the branch declares no fields, contributing nothing).
  ## A bare `(fld :name pragmas type)` child — a plain C-style union, e.g. an
  ## allocator free-list header — is a DECLARATION, not a type, so it is sized by
  ## its field type rather than handed to `typeSizeAlign` directly.
  var uc = unionc
  var maxSz = 0
  var maxAl = 1
  uc.into:
    while uc.hasMore:
      let bodyc = unionBranchBody(uc)
      if bodyc.kind != DotToken:
        var bsz = 0
        var bal = 1
        if bodyc.kind == TagLit and bodyc.substructureKind == FldU:
          var fc = bodyc
          fc.into:
            inc fc; skip fc                     # name, field-pragmas
            (bsz, bal) = typeSizeAlign(p, fc); skip fc
            while fc.hasMore: skip fc           # trailing extras (offsets etc.)
        else:
          (bsz, bal) = typeSizeAlign(p, bodyc)  # an (object …) branch
        if bsz > maxSz: maxSz = bsz
        if bal > maxAl: maxAl = bal
      skip uc
  result = (align(maxSz, maxAl), maxAl)

proc pragmasArePacked*(c: Cursor): bool =
  ## Whether a type declaration's pragma slot carries `(packed)`.
  ##
  ## `{.packed.}` is not decoration: it names the layout the OTHER side of an
  ## ABI already uses. `struct epoll_event` is 12 bytes on x86-64 (the union is
  ## 8-byte data at offset 4, deliberately unaligned, for compat with the
  ## original 32-bit layout) and the kernel writes an ARRAY of them. Laying it
  ## out naturally gives 16, so entry 0 reads its `data` from the wrong offset
  ## and entry 1 from the wrong address entirely — which is a hang, not a
  ## crash, because the fd never matches anything.
  if c.kind != TagLit: return false        # `.` — the type has no pragmas
  var pc = c
  pc.into:
    while pc.hasMore:
      if pc.kind == TagLit and pc.pragmaKind == PackedP: return true
      skip pc
  result = false

proc typeSymIsUnion*(p: var Program; s: SymId): bool =
  ## Whether the named type IS a union (`{.union.} = object`), as opposed to an
  ## object that merely CONTAINS one — `objBodyHasUnion` answers that other
  ## question. Resolves through a distinct / alias chain, like `aggrLayout`.
  var d = lookupType(p, s)
  var body = default(Cursor)
  d.into:
    inc d; skip d                             # name, type-pragmas
    body = d; skip d
  if body.kind == Symbol: return typeSymIsUnion(p, body.symId)
  result = body.kind == TagLit and body.typeKind == UnionT


proc constrIsOrdered*(p: var Program; rhs: Cursor): bool =
  ## An `(oconstr T …)` that the back ends build field by field in `kv` order:
  ## any but a union's, which zeroes its whole extent first.
  if rhs.kind != TagLit or rhs.exprKind != OconstrC: return false
  var t = rhs
  inc t                                         # the constructed type
  result = t.kind == Symbol and not typeSymIsUnion(p, t.symId)

proc typeSymIsPacked*(p: var Program; s: SymId): bool =
  ## `(type :name <pragmas> <body>)` — the flag lives on the DECLARATION, while
  ## every layout walk below is handed the BODY. This is the bridge.
  var d = lookupType(p, s)
  d.into:
    inc d                                   # name
    result = pragmasArePacked(d)
    while d.hasMore: skip d

proc objSizeAlign(p: var Program; bodyc: Cursor; packed = false): (int, int) =
  var oc = bodyc
  var off = 0
  var maxAl = 1
  oc.into:
    if oc.kind == Symbol:                      # inherited base: laid out FIRST,
      let (bsz, bal) = typeSizeAlign(p, oc)    # so own fields start at sizeof(base)
      off = bsz
      if bal > maxAl: maxAl = bal
    skip oc                                    # base / inheritance slot
    while oc.hasMore:
      if oc.kind == TagLit and oc.typeKind == UnionT:   # an object VARIANT's union part
        let (usz, ual) = unionSizeAlign(p, oc)
        let ua = if packed: 1 else: ual
        off = align(off, ua) + usz
        if ua > maxAl: maxAl = ua
        skip oc
      else:
        oc.into:                              # (fld :name pragmas type)
          inc oc; skip oc                     # name, field-pragmas
          let (fsz, fal) = typeSizeAlign(p, oc)
          skip oc                             # consume the field type
          let fa = if packed: 1 else: fal
          off = align(off, fa) + fsz
          if fa > maxAl: maxAl = fa
  # Packed: every field at the running byte sum, alignment 1, and NO tail
  # padding — `align(off, 1)` is `off`, so the same expression serves both.
  result = (align(off, maxAl), maxAl)

proc typeSizeAlign*(p: var Program; c: Cursor): (int, int) =
  ## Size and alignment (bytes) of a Leng type, mirroring nifasm's layout.
  case c.kind
  of Symbol:
    var d = lookupType(p, c.symId)
    d.into:
      inc d                                   # name
      let packed = pragmasArePacked(d); skip d
      # The pragma is on the declaration and the body is what gets walked, so
      # an object body is dispatched here rather than falling into the generic
      # `of ObjectT` arm below (which has no declaration in sight and so no way
      # to know). Same for a `{.union, packed.}`.
      if d.kind == TagLit and d.typeKind == ObjectT:
        result = objSizeAlign(p, d, packed)
      elif d.kind == TagLit and d.typeKind == UnionT:
        result = unionSizeAlign(p, d)
      else:
        result = typeSizeAlign(p, d)
      skip d
  of TagLit:
    case c.typeKind
    of IT, UT, FT, CT:
      let bits = typeBits(c)
      # A non-positive bit count is Leng's platform-width scalar: the target
      # WORD, not a fixed 64. This is the layout every field offset is computed
      # from, so getting it wrong does not fail — it silently moves every later
      # field, and the program reads the padding.
      let bytes = (if bits > 0: bits else: wordBits()) div 8
      result = (bytes, bytes)
    of BoolT: result = (1, 1)
    of VoidT: result = (0, 1)
    of PtrT, AptrT, ProctypeT: result = (wordSize(), wordAlign())
    of FlexarrayT:
      # A flexible array member contributes no fixed size; its alignment is that
      # of the element type (so the enclosing struct's tail is aligned for it).
      var t = c
      t.into:
        let (_, eal) = typeSizeAlign(p, t); skip t
        while t.hasMore: skip t               # consume any trailing qualifiers
        result = (0, eal)
    of ObjectT: result = objSizeAlign(p, c)
    of UnionT: result = unionSizeAlign(p, c)
    of EnumT:                                 # collapses to its base integer type
      var t = c
      t.into:
        result = typeSizeAlign(p, t); skip t
        while t.hasMore: skip t               # efld members
    of ArrayT:
      var t = c
      t.into:
        let (esz, eal) = typeSizeAlign(p, t); skip t
        let n = if t.kind == IntLit: int(intVal(t)) else: 0
        while t.hasMore: skip t               # consume the length (+ any extra)
        result = (esz * n, eal)
    else: raiseAssert "arkham: cannot size type " & $c.typeKind &
                      ": " & toString(c, includeLineInfo = false)
  else: raiseAssert "arkham: malformed type for sizing (kind=" & $c.kind &
                    "): " & toString(c, includeLineInfo = false)

proc stackSlotAlign*(p: var Program; c: Cursor): int =
  ## The STACK-slot alignment for a local of type `c`. Starts from the type's natural
  ## alignment, then applies the AMD64 SysV rule (psABI p.14): an array whose total
  ## size is ≥ 16 bytes is aligned to at least 16. This is a STACK-LAYOUT property
  ## ONLY — the type's own alignment (`typeSizeAlign`, which drives struct-field
  ## offsets) is deliberately left element-based and unchanged. Emitted as the
  ## `(s (align N))` annotation; nifasm honours it when allocating the slot.
  let (sz, al) = typeSizeAlign(p, c)
  result = al
  let r = resolveType(p, c)
  if r.kind == TagLit and r.typeKind == ArrayT and sz >= 16:
    result = max(16, al)

proc slotOf*(p: var Program; c: Cursor): AsmSlot =
  ## Classify a type cursor into an `AsmSlot`, resolving named types (across
  ## modules) first. A named `enum`/scalar typedef becomes its underlying scalar
  ## slot; a named/inline object, union or array stays `AMem` with its real byte
  ## size and alignment filled in (for AAPCS64 size-based ABI decisions).
  let r = resolveType(p, c)
  if r.kind != TagLit:
    return typeToSlot(r)                       # defensive: shouldn't occur
  case r.typeKind
  of EnumT:
    var base = r
    var t = r
    t.into:
      base = t; skip t                         # base type (a copy)
      while t.hasMore: skip t                  # efld members
    result = slotOf(p, base)                   # base may itself be a named type
  of ObjectT, UnionT, ArrayT:
    let (sz, al) = typeSizeAlign(p, r)
    result = AsmSlot(cls: AMem, size: sz, align: al, typ: r)  # carry the type, like every other path
  else:
    result = typeToSlot(r)                      # scalars, ptr, void, …

# ── aggregate layout (shared by the allocator + the code generator) ─────────

proc isCleanSigProc*(p: var Program; decl: Cursor): bool =
  ## True if the proc's ABI is "clean" for `ArgResident` reasoning: a non-aggregate
  ## result (no hidden rdi return pointer) and every parameter a single-GPR scalar
  ## (integer/pointer — no aggregate that spans >1 arg register, no float that consumes an
  ## xmm and so skips a GPR ordinal). For such a proc/callee the k-th argument lands in the
  ## k-th arg GPR, so a param passed at its own index is a self-move. Conservative: any
  ## aggregate/float in the signature ⇒ not clean.
  var c = decl
  inc c                                         # (proc → name
  inc c                                         # name → params slot
  var rt = c; skip rt                           # params → return type
  # A void result (`.` or `(void)`) needs no return register and no hidden pointer — clean.
  # Any real aggregate result is conservatively treated as non-clean (a >16B one takes the
  # rdi hidden pointer, shifting every arg down; a ≤16B one uses the manual-marshal path).
  let rtVoid = rt.kind == DotToken or (rt.kind == TagLit and rt.typeKind == VoidT)
  if not rtVoid and slotOf(p, rt).kind == AMem: return false
  result = true
  if c.kind != TagLit: return                   # no params
  c.into:
    while c.hasMore:
      c.into:                                   # (param :name pragmas type)
        inc c                                   # name
        skip c                                  # pragmas
        let s = slotOf(p, c)
        if s.kind in {AMem, AFloat}: result = false
        while c.hasMore: skip c
      if not result: return

proc cleanSigProcs*(p: var Program): HashSet[SymId] =
  ## Every internal proc with a clean signature (`isCleanSigProc`), as pool ids —
  ## the decl's `SymbolDef` id, which is the SAME id a call site's target token
  ## carries, so the analyser tests a direct callee with an integer compare.
  result = initHashSet[SymId]()
  # `isCleanSigProc` takes `p` as `var` (`slotOf` may load modules into it), so
  # index the procs rather than borrow `p.procs` across the call.
  for i in 0 ..< p.procs.len:
    let decl = p.procs[i].decl
    var nc = decl; inc nc                       # (proc → name
    if nc.kind == SymbolDef and isCleanSigProc(p, decl):
      result.incl nc.symId

proc jmpOnlyTarget*(arm: Cursor): SymId =
  ## The label an `ite` arm that is nothing but a jump goes to, through
  ## `(stmts …)`/`(scope …)` wrappers that hold one child each; `NoSymId` for any
  ## other arm. Code after the `jmp` may hold the `lab` of a jump inside the arm
  ## (`block B: break B` and more code), so such an arm is not a jump. Every
  ## emitter lowers `(ite C (jmp L) .)` as ONE conditional branch to `L`, not as
  ## a branch over an unconditional one. It is the shape shoggoth's `coldguards`
  ## leaves for every bounds check — the failure arm lives after the proc's last
  ## statement — and the one an early exit has anyway. (Leng statement lists carry no `.` holes, nimony#3027, so the first
  ## child is a statement.)
  result = NoSymId
  var cur = arm
  while cur.kind == TagLit and cur.stmtKind in {StmtsS, ScopeS}:
    cur = sub(cur)
    if not cur.hasMore: return
    var rest = cur
    skip rest
    if rest.hasMore: return
  if cur.kind == TagLit and cur.stmtKind == JmpS:
    var j = cur
    inc j
    if j.kind == Symbol: result = j.symId

proc declIsNoReturn*(decl: Cursor): bool =
  ## True if the `(proc …)` declaration carries `(attr "noreturn")` — hexer's
  ## spelling for a proc that genuinely diverges (`panic`, `raiseAssert`, `quit`).
  ## It is deliberately NOT emitted for `.raises` procs, which under goto
  ## exceptions do return with an error code, so this is safe to trust.
  result = false
  var c = decl
  c.into:
    inc c                                       # name
    skip c                                      # params
    skip c                                      # return type
    if c.substructureKind == PragmasU:
      c.into:
        while c.hasMore:
          if c.kind == TagLit and c.pragmaKind == AttrP:
            var q = c
            q.into:
              while q.hasMore:
                if q.kind == StrLit and strVal(q) == "noreturn": result = true
                skip q
          skip c
    else:
      skip c
    while c.hasMore: skip c                     # body — `into` requires a full drain

proc collectCallees(n: Cursor; seen: var HashSet[SymId];
                    order: var seq[SymId]; facts: seq[string]) =
  ## Every DIRECT call target in the subtree (`(call SYM …)`), deduped — as pool
  ## ids, which is all the resolution below needs.
  var n = n
  if n.kind != TagLit: return
  var arm = default(Cursor)
  if n.stmtKind == IteS and platformArm(n, facts, arm):
    collectCallees(arm, seen, order, facts)     # the other arm is not code
    return
  if n.stmtKind == CallS:
    let probe = sub(n)                          # read-only peek at the callee
    if probe.hasMore and probe.kind == Symbol:
      let id = probe.symId
      if not seen.containsOrIncl(id): order.add id
  n.loopInto:
    collectCallees(n, seen, order, facts)
    skip n

proc noReturnProcs*(p: var Program): HashSet[SymId] =
  ## Pool ids of every proc CALLED in this module whose declaration carries
  ## `(attr "noreturn")`. Ids, not names: a call site names its target with a
  ## `Symbol` token that already IS the pool id, so the analyser tests membership
  ## without materialising a string per call — and every buffer here shares one
  ## pool, so the ids are comparable.
  ##
  ## Why the analyser wants this: a call is what forces a value that outlives it
  ## into a callee-saved register, and the prologue then pushes every such
  ## register on EVERY entry. A diverging callee returns to nobody, so nothing
  ## the linear walk sees "after" it is reachable through it — and asserts,
  ## panics and bound-check failures are exactly the calls that sit on cold
  ## paths of otherwise leaf-shaped accessors. `nifcore.kind` paid three pushes,
  ## three pops and a frame for one `assert`.
  ##
  ## Only CALLED procs are resolved, so the foreign-module loads this triggers
  ## are ones codegen performs anyway (`foreignCallTarget` at each call site).
  result = initHashSet[SymId]()
  var seen = initHashSet[SymId]()
  var callees: seq[SymId] = @[]
  for pi in p.procs:
    if pi.isAsm: continue
    var b = pi.decl
    b.into:
      inc b; skip b; skip b; skip b             # name, params, ret, pragmas
      while b.hasMore: (collectCallees(b, seen, callees, p.facts); skip b)
  var localDecl = initTable[SymId, Cursor]()
  for pi in p.procs:
    var nc = pi.decl; inc nc
    if nc.kind == SymbolDef: localDecl[nc.symId] = pi.decl
  for id in callees:
    if localDecl.hasKey(id):
      if declIsNoReturn(localDecl.getOrQuit(id)): result.incl id
    elif isForeignSym(p, id):
      var found = false
      let d = lookupForeignDecl(p, id, found)
      if found and d.stmtKind == ProcS and declIsNoReturn(d): result.incl id

proc collectInstrCallees(n: Cursor; seen: var HashSet[SymId];
                         order: var seq[SymId]; facts: seq[string]) =
  ## Every `(instr SYM …)` callee in the subtree, deduped.
  var n = n
  if n.kind != TagLit: return
  var arm = default(Cursor)
  if n.stmtKind == IteS and platformArm(n, facts, arm):
    collectInstrCallees(arm, seen, order, facts) # the other arm is not code
    return
  if n.stmtKind == InstrS or n.exprKind == InstrC:
    let probe = sub(n)
    if probe.kind == Symbol:
      let id = probe.symId
      if not seen.containsOrIncl(id): order.add id
  n.loopInto:
    collectInstrCallees(n, seen, order, facts)
    skip n

proc memIntrinsicProcs*(p: var Program): Table[SymId, IntrinsicOp] =
  ## Every intrinsic proc APPLIED in this module whose row is a block-memory row
  ## (`zeroMemIns`/`copyMemIns`/`cmpMemIns`), mapped to that row. Only an
  ## application whose byte count is a RUNTIME value runs a loop
  ## (`memRowIsLoop`); the analyser and the planner see that one as a call point.
  result = initTable[SymId, IntrinsicOp]()
  var seen = initHashSet[SymId]()
  var callees: seq[SymId] = @[]
  for pi in p.procs:
    if pi.isAsm: continue
    var b = pi.decl
    b.into:
      inc b; skip b; skip b; skip b             # name, params, ret, pragmas
      while b.hasMore: (collectInstrCallees(b, seen, callees, p.facts); skip b)
  for id in callees:
    let op = instrTargetOf(p, id).op
    if op.isMemOp: result[id] = op

# ── the block-memory rows ─────────────────────────────────────────────────────
#
#   (instr zeroMemIns (haddr D) [N])
#   (instr copyMemIns (haddr D) S [N])
#   (instr cmpMemIns  A B [N])                 ; a value: memcmp's sign
#
# The operands are LOCATIONS: the written one is spelled `(haddr D)` like every
# intrinsic's `var` operand, the read ones are the lvalues themselves. The byte
# count is optional and defaults to the size of the first location's type. They
# are instructions like any other: `x = 0`, a move, a compare, or straight-line
# memory operations for an aggregate or a span. Only a count that is not a
# literal needs a loop, which is lowered like a call to C's `memset`/`memcpy`/
# `memcmp` and is therefore a call point (`memRowIsLoop`).

proc memRowOperands*(instr: Cursor): seq[Cursor] =
  ## The operands of the row application `instr`, past the callee.
  result = @[]
  var n = instr
  n.into:
    skip n                                      # the callee
    while n.hasMore: (result.add n; skip n)

proc memRowLoc*(n: Cursor): Cursor =
  ## The location an operand names: `(haddr L)` → `L`, a bare lvalue → itself.
  result = n
  if n.kind == TagLit and n.exprKind == HaddrC: inc result

proc isConstCount*(n: Cursor): bool =
  ## Is the byte count `n` a compile-time constant — a literal, `sizeof`/`alignof`,
  ## or `+ - *` over integer types of such, through conversions? Syntactic, so the
  ## analyser can ask it; `constFold` evaluates every such expression (it refuses
  ## only division by zero, out-of-range shifts and non-integer types, which this
  ## excludes), so the emitter's fold never disagrees with this answer.
  case n.kind
  of IntLit, UIntLit: result = intVal(n) >= 0 or n.kind == UIntLit
  of TagLit:
    case n.exprKind
    of SizeofC, AlignofC: result = true
    of SufC, ParC:
      var t = n; inc t
      result = isConstCount(t)
    of ConvC, CastC:
      var t = n; inc t
      result = t.typeKind in {IT, UT, CT}
      if result: (skip t; result = isConstCount(t))
    of AddC, SubC, MulC:
      var t = n
      t.into:
        result = t.typeKind in {IT, UT, CT}
        skip t                                  # the operation's type
        while t.hasMore:
          if result: result = isConstCount(t)
          skip t
    else: result = false
  else: result = false

proc memRowCountArg*(ops: seq[Cursor]; op: IntrinsicOp): Cursor =
  ## The byte-count operand, or a nil cursor when it is absent (then the count is
  ## the size of the first location's type).
  let nLoc = memLocOperands(op)
  result = if ops.len > nLoc: ops[nLoc] else: default(Cursor)

proc memRowIsLoop*(instr: Cursor; op: IntrinsicOp): bool =
  ## A row whose byte count is a runtime value: lowered as a loop, a call point.
  let n = memRowCountArg(memRowOperands(instr), op)
  not cursorIsNil(n) and not isConstCount(n)

proc memRowArgs*(instr: Cursor; op: IntrinsicOp; lits: var TokenBuf): seq[Cursor] =
  ## The loop's three operands in the order it takes them — `(dest, 0, n)` for a
  ## fill, `(dest, src, n)` / `(a, b, n)` otherwise; the first `memLocOperands(op)`
  ## are LOCATIONS, of which the emitter passes the address. The fill byte is a
  ## literal in `lits`, which the caller keeps alive while the cursors are in use
  ## (a literal needs no position lookup, so a cursor into another buffer is fine
  ## there).
  let args = memRowOperands(instr)
  lits.addIntLit 0
  result = @[args[0]]
  result.add(if op == ZeroMemOp: cursorAt(lits, 0) else: args[1])
  result.add args[memLocOperands(op)]

proc aggrByteSize*(p: var Program; typeSym: SymId): int =
  var d = lookupType(p, typeSym)
  d.into:
    inc d; skip d                             # name, type-pragmas
    let r = typeSizeAlign(p, d); skip d
    result = r[0]

# ── structural type navigation (the pieces arkham's `getType` walks) ────────

proc findFieldType(c: var Cursor; field: SymId; res: var Cursor): bool =
  ## Search the field children from `c` to the end of the enclosing object for
  ## `field`, storing its type in `res`. An object VARIANT's fields live in
  ## `(union …)` branches, and a branch body is an `(object . …)` whose
  ## children may be a union again: a `case` nested in a branch.
  result = false
  while c.hasMore:
    if c.kind == TagLit and c.typeKind == UnionT:
      # Each branch is `(of RANGES BODY)` / `(else BODY)` whose body is an
      # `(object . fld* union*)`, or `.` when it declares no fields (`of x: nil`).
      var u = c
      u.into:
        while u.hasMore:
          var br = unionBranchBody(u)
          if br.kind == TagLit and br.substructureKind == FldU:
            var fc = br                       # a `{.union.}` member: a bare field
            fc.into:
              let fn = fc.symId; inc fc
              skip fc                         # field-pragmas
              if fn == field:
                res = fc
                return true
              while fc.hasMore: skip fc
          elif br.kind != DotToken:
            br.into:
              skip br                         # branch base slot (`.`)
              if findFieldType(br, field, res): return true
          skip u
      skip c
    else:
      var f = c
      f.into:                                 # (fld :name pragmas type)
        let fn = f.symId; inc f
        skip f                                # field-pragmas
        if fn == field:
          res = f                             # field type (a copy)
          return true
        while f.hasMore: skip f
      skip c

proc fieldType*(p: var Program; objType: Cursor; field: SymId): Cursor =
  ## The structural type cursor of `field` in a resolved `(object …)` type.
  ## An inherited field (the Leng `(dot base field depth)` selector counts the
  ## base levels) is resolved by recursing into the object's base type.
  ## Plain C unions (`(union (fld …)+)`, e.g. the input-event union) are
  ## selected into directly — every member overlays at the union's base.
  if objType.kind == TagLit and objType.typeKind == UnionT:
    var uc = objType
    uc.into:
      while uc.hasMore:
        if uc.kind == TagLit and uc.substructureKind == FldU:
          var fn = NoTypeSym
          var fc = uc
          fc.into:
            fn = fc.symId; inc fc
            skip fc                             # field-pragmas
            result = fc; skip fc
            while fc.hasMore: skip fc
          if fn == field: return
        skip uc
    raiseAssert "arkham: field '" & symString(p.pool, field) & "' not found in union"
  assert objType.kind == TagLit and objType.typeKind == ObjectT,
    "arkham: field access requires an object type (field " & symString(p.pool, field) &
    ", base resolves to " & toString(objType, includeLineInfo = false) & ")"
  var oc = objType
  var baseType: Cursor
  var hasBase = false
  oc.into:
    baseType = oc                             # base / inheritance (a type, or `.`)
    hasBase = oc.kind != DotToken
    skip oc
    var ft = default(Cursor)
    if findFieldType(oc, field, ft): return ft
  if hasBase:                                 # not here → look in the inherited base
    return fieldType(p, resolveType(p, baseType), field)
  raiseAssert "arkham: field '" & symString(p.pool, field) & "' not found"

proc innerType*(p: var Program; t: Cursor): Cursor =
  ## The element/pointee type of a resolved `(ptr T)` / `(aptr T)` / `(array T …)`
  ## / `(flexarray T)` — in each the first child is the element/pointee type.
  if t.kind != TagLit:
    raiseAssert "arkham: expected a pointer/array type, got kind=" & $t.kind &
                ": " & toString(t, includeLineInfo = false)
  case t.typeKind
  of PtrT, AptrT, ArrayT, FlexarrayT:
    var tc = t
    tc.into:
      result = tc; skip tc                    # the pointee / element type
      while tc.hasMore: skip tc
  else: raiseAssert "arkham: deref/index of a non-pointer/array type"

proc isEmptyAconstr*(c: Cursor): bool =
  ## `(aconstr T)` with no element: by `doc/tags.md` the all-zero array of type
  ## `T`, whatever its length. Nimony emits it for a zero default, so a huge
  ## array stays one node in the IR; a back end fills `sizeof(T)` zero bytes
  ## with a loop rather than storing element by element.
  if c.kind != TagLit or c.exprKind != AconstrC: return false
  var x = sub(c)
  skip x                                       # the array type
  result = not x.hasMore

proc isZeroConst*(c: Cursor): bool =
  ## Is the constant `c` all-zero bits? `-0.0` is not, and neither is a
  ## constructor with a positional child (an inherited base's RTTI slot,
  ## `(addr vt)`). An empty `(aconstr T)` is. The twin of nimony's
  ## `lengc/typenav.isZeroConst`.
  case c.kind
  of IntLit: result = intVal(c) == 0
  of UIntLit: result = uintVal(c) == 0'u64
  of FloatLit: result = cast[uint64](floatVal(c)) == 0'u64
  of CharLit: result = charLit(c) == '\0'
  of TagLit:
    case c.exprKind
    of FalseC, NilC: result = true
    of SufC, ParC:
      result = isZeroConst(sub(c))
    of ConvC, CastC:
      var x = sub(c)
      skip x                                   # the target type
      result = isZeroConst(x)
    of AconstrC, OconstrC:
      var x = sub(c)
      skip x                                   # the constructed type
      result = true
      while result and x.hasMore:
        if x.kind == TagLit and x.substructureKind == KvU:
          var kv = sub(x)
          skip kv                              # the field
          result = isZeroConst(kv)
        else:
          result = isZeroConst(x)
        skip x
    else: result = false
  else: result = false

proc containsEmptyAconstr*(c: Cursor): bool =
  ## Does the subtree `c` contain an empty `(aconstr T)`? A constructor that
  ## does is one whose SIZE is no longer proportional to its IR, so a back end
  ## builds it in place rather than in a temp that is then copied word by word.
  if c.kind != TagLit: return false
  if isEmptyAconstr(c): return true
  var x = sub(c)
  while x.hasMore:
    if containsEmptyAconstr(x): return true
    skip x
  result = false

proc aggrWordCount*(p: var Program; typeSym: SymId): int =
  ## Number of GPRs a small aggregate occupies (1 or 2), at the TARGET's word
  ## size — 8 bytes on the 64-bit targets, 4 on Cortex-M. A two-`int32` struct is
  ## one register there and two here; counting it in eightbytes on a 32-bit
  ## target marshals only half of it, and the missing half reads as whatever the
  ## register happened to hold.
  let sz = aggrByteSize(p, typeSym)
  let w = wordSize()
  assert sz <= 2 * w,
    "arkham: aggregate of " & $sz & " bytes reached the small-aggregate path, " &
    "but the by-reference threshold is " & $(2 * w)
  (sz + w - 1) div w

proc layoutObjBody(p: var Program; bodyc: Cursor; base: int;
                   res: var seq[FieldInfo]; packed = false)

proc layoutUnion(p: var Program; unionc: Cursor; base: int;
                 res: var seq[FieldInfo]; packed = false) =
  ## Append the fields of a `(union …)` to `res`. Its branches OVERLAP, so each
  ## is laid out from the same `base`. The shapes of a branch are those that
  ## `unionSizeAlign` sizes: a bare `(fld …)` or a branch with an `(object …)`.
  var u = unionc
  u.into:
    while u.hasMore:
      let br = unionBranchBody(u)
      if br.kind == TagLit and br.substructureKind == FldU:
        var fc = br
        fc.into:                              # (fld :name pragmas type)
          let fn = fc.symId; inc fc
          skip fc                             # field-pragmas
          let (fsz, _) = typeSizeAlign(p, fc); skip fc
          res.add (name: fn, off: base, size: fsz)
          while fc.hasMore: skip fc           # trailing extras
      elif br.kind != DotToken:               # `.` ⇒ branch declares no fields
        layoutObjBody(p, br, base, res, packed)
      skip u

proc layoutObjBody(p: var Program; bodyc: Cursor; base: int;
                   res: var seq[FieldInfo]; packed = false) =
  ## Append `bodyc`'s fields to `res`, each at `base` plus its offset within the
  ## body. This walk must stay in lockstep with `objSizeAlign`'s — the two answer
  ## "where is field f" and "how big is the object", and a disagreement puts a
  ## field's address outside its own object.
  assert bodyc.kind == TagLit and bodyc.typeKind == ObjectT,
    "arkham: object layout requires an object body, got " &
    toString(bodyc, includeLineInfo = false)
  var oc = bodyc
  var off = base
  oc.into:
    if oc.kind == Symbol:                     # inherited base: its fields come
      layoutObjBody(p, resolveType(p, oc), base, res)   # first, at their base
      off = base + aggrByteSize(p, oc.symId)  # offsets (base sits at offset 0)
    skip oc                                   # base / inheritance slot
    while oc.hasMore:
      if oc.kind == TagLit and oc.typeKind == UnionT:
        # An object VARIANT's union part. Its branches OVERLAP, so each is laid
        # out from the SAME offset — which is exactly how `fieldType` resolves a
        # name across all of them, and the layout `objSizeAlign` sizes. Without
        # this case the `(union …)` node fell into the `(fld …)` arm below and
        # `symName` asserted on its first child, an `(object …)` TagLit: any
        # variant type reaching the aggregate-ABI path killed arkham outright.
        let (usz, ual) = unionSizeAlign(p, oc)
        off = align(off, (if packed: 1 else: ual))
        layoutUnion(p, oc, off, res, packed)
        off += usz
        skip oc
      else:
        oc.into:                              # (fld :name pragmas type)
          let fn = oc.symId; inc oc
          skip oc                             # field-pragmas
          let (fsz, fal) = typeSizeAlign(p, oc)
          skip oc
          # `packed` ⇒ alignment 1, so the field sits at the running byte sum.
          # This walk and `objSizeAlign`'s must agree or a field's address lands
          # outside its own object; both consult the same flag.
          off = align(off, (if packed: 1 else: fal))
          res.add (name: fn, off: off, size: fsz)
          off += fsz

proc objBodyHasUnion(p: var Program; bodyc: Cursor): bool =
  ## Does this object body — or anything it inherits — carry a variant /
  ## `{.union.}` part? No early `return`: an unbalanced `into` body trips
  ## nifcore's "did not consume all children" assert.
  var oc = bodyc
  result = false
  oc.into:
    if oc.kind == Symbol and objBodyHasUnion(p, resolveType(p, oc)):
      result = true
    skip oc                                   # base / inheritance slot
    while oc.hasMore:
      if oc.kind == TagLit and oc.typeKind == UnionT: result = true
      skip oc

proc aggrLayout*(p: var Program; typeSym: SymId): seq[FieldInfo] =
  ## Every field of `typeSym`, at its byte offset. A variant type contributes
  ## each branch's fields at the SAME offset, so the result can hold two entries
  ## for one offset — `fieldAtOffset` answers with the first, which is why
  ## `canHomeInRegPair` refuses variants rather than picking between them.
  result = @[]
  var d = lookupType(p, typeSym)
  var body: Cursor
  d.into:
    inc d; skip d                             # name, type-pragmas
    body = d; skip d                          # the body
  if body.kind == Symbol:
    # a DISTINCT type / type alias (`(type :Wrap . Inner)`) — its body is the underlying
    # nominal type, with the SAME layout. Resolve through to it (mirrors `aggrByteSize`,
    # which already resolves via `typeSizeAlign`). Handles chains of distincts. The
    # underlying type is named by a `Symbol` token, which already carries its id.
    return aggrLayout(p, body.symId)
  assert body.kind == TagLit and body.typeKind in {ObjectT, UnionT},
    "arkham: aggregate ABI requires an object or union type: " & symString(p.pool, typeSym)
  if body.typeKind == UnionT:
    layoutUnion(p, body, 0, result, typeSymIsPacked(p, typeSym))
  else:
    layoutObjBody(p, body, 0, result, typeSymIsPacked(p, typeSym))

proc fieldByteOffset*(p: var Program; typeSym, field: SymId): int =
  ## The byte offset of `typeSym.field` (inherited fields included, as
  ## `aggrLayout` flattens them).
  for f in aggrLayout(p, typeSym):
    if f.name == field: return f.off
  raiseAssert "arkham: no field " & symString(p.pool, field) & " in " &
              symString(p.pool, typeSym)

proc canHomeInRegPair*(p: var Program; typeSym: SymId): bool =
  ## True when every field is a full 8-byte integer/pointer word at an 8-byte
  ## offset, so the ABI eightbytes ARE the fields (a `string`, a `Point` of two
  ## `int64`s). Those can live in the incoming GPR pair; a packed `{int32; int32}`
  ## still goes through a stack slot so sub-word field access has a memory
  ## operand, and a float field stays on the stack (it travels in SIMD regs).
  ## On a 32-bit target no field qualifies: an 8-byte integer has no register there.
  let sz = aggrByteSize(p, typeSym)
  if sz != 8 and sz != 16: return false
  var d = lookupType(p, typeSym)
  var body: Cursor
  d.into:
    inc d; skip d                             # name, type-pragmas
    body = d; skip d
  if body.kind == Symbol:
    return canHomeInRegPair(p, body.symId)
  if body.kind != TagLit or body.typeKind != ObjectT: return false
  # A VARIANT never homes in registers. Its branches overlap, so `aggrLayout`
  # reports several fields at one offset and `fieldAtOffset` would have to pick
  # one — but the deciding reason is the same one the `AMem` test below states:
  # a variant's `=destroy` reaches its payload as `(dot dest val)` and hands
  # that lvalue to the field's own hook, and a register has no address.
  if objBodyHasUnion(p, body): return false
  let lay = aggrLayout(p, typeSym)
  if lay.len == 0: return false
  for f in lay:
    if f.size != 8 or (f.off and 7) != 0: return false
    # A float travels in SIMD registers, and an AGGREGATE field is addressed as
    # MEMORY however wide it is — `(dot p f)` on a nested object hands the emitter
    # an lvalue, and a register has no address. `Node = object (next: Node;
    # value: Elem)` is two 8-byte fields at 8-byte offsets, so the size/offset
    # test alone admitted it, and the synthesized `=destroy` then tripped
    # `address of InRegPair local dest.0`.
    let slot = slotOf(p, fieldType(p, body, f.name))
    if slot.kind == AFloat or not slot.inRegClass: return false
  true

# ── compile-time integer constant evaluation ────────────────────────────────

proc maskToWidth(v: uint64; bits: int; signed: bool): uint64 =
  ## Wrap a 64-bit result to the operation's width, keeping the 64-bit pattern
  ## sign-extended for signed types so nested folds see the right value.
  if bits >= 64: return v
  let m = (1'u64 shl bits) - 1
  result = v and m
  if signed and (result and (1'u64 shl (bits - 1))) != 0:
    result = result or not m

proc constFold*(p: var Program; c: Cursor): (bool, int64) =
  ## Evaluate a compile-time-constant INTEGER expression to its value WITHOUT
  ## advancing the cursor or emitting anything: a literal, `sizeof`/`alignof`,
  ## or any `+ - * div mod and or xor shl shr neg bitnot` over such
  ## (recursively) — PROVIDED the op's type child is a plain integer form
  ## (`(i|u|c N)`), the guard that keeps this away from `.assembler` bodies,
  ## where `(add (rax) 5)` is an instruction. The result wraps to the op's
  ## width exactly as the runtime instruction would (`shr` on a signed type is
  ## an ARITHMETIC shift, matching `emitBin`'s sar; division truncates toward
  ## zero). A fold whose runtime behaviour is a trap or target-dependent is
  ## REFUSED instead of guessed: division by zero, signed INT64_MIN div -1,
  ## and a shift count outside `[0, bits)`. Returns (false, 0) for anything
  ## not a pure integer constant.
  ##
  ## Consulted by `allocValue` (which resolves a folded node to an `Imm`
  ## Location — Araq's "both operands threaded to immediates" model) and
  ## re-derived by the emitters at the same positions; being one pure function
  ## of the subtree, the two consultations cannot disagree.
  case c.kind
  of IntLit:  return (true, intVal(c))
  of UIntLit: return (true, cast[int64](uintVal(c)))
  of CharLit: return (true, int64(ord(charLit(c))))
  of TagLit:
    case c.exprKind
    of TrueC:        return (true, 1)
    of FalseC, NilC: return (true, 0)
    of SufC, ParC:                              # `(suf v "type")` / `(par v)`
      var t = c; inc t
      return constFold(p, t)
    of SizeofC:
      var t = c; inc t
      return (true, typeSizeAlign(p, t)[0].int64)
    of AlignofC:
      var t = c; inc t
      return (true, typeSizeAlign(p, t)[1].int64)
    of AddC, SubC, MulC, DivC, ModC, BitandC, BitorC, BitxorC, ShlC, ShrC,
       NegC, BitnotC:
      var t = c; inc t                          # → the result-type child
      if t.kind != TagLit: return (false, 0)
      var bits = 64
      var signed = true
      case t.typeKind
      of IT: bits = typeBits(t)
      of UT: (signed = false; bits = typeBits(t))
      of CT: (signed = false; bits = max(8, typeBits(t)))
      else: return (false, 0)                   # not integer arithmetic
      if bits <= 0: bits = 64                   # `(i -1)` platform int
      let unary = c.exprKind in {NegC, BitnotC}
      skip t                                    # → operand a
      let (okA, ia) = constFold(p, t)
      if not okA: return (false, 0)
      var ib = 0'i64
      if not unary:
        skip t                                  # → operand b
        let (okB, vb) = constFold(p, t)
        if not okB: return (false, 0)
        ib = vb
      let a = cast[uint64](ia)
      let b = cast[uint64](ib)
      var v: uint64
      case c.exprKind
      of AddC:    v = a + b
      of SubC:    v = a - b
      of MulC:    v = a * b
      of BitandC: v = a and b
      of BitorC:  v = a or b
      of BitxorC: v = a xor b
      of NegC:    v = 0'u64 - a
      of BitnotC: v = not a
      of ShlC, ShrC:
        if ib < 0 or ib >= bits: return (false, 0)   # target-dependent at runtime
        if c.exprKind == ShlC: v = a shl ib
        elif signed: v = cast[uint64](ashr(ia, ib))  # sar, as emitBin chooses
        else: v = maskToWidth(a, bits, signed = false) shr ib
      of DivC, ModC:
        if ib == 0: return (false, 0)                # the runtime trap stays runtime
        if signed:
          if ia == low(int64) and ib == -1: return (false, 0)
          v = cast[uint64](if c.exprKind == DivC: ia div ib else: ia mod ib)
        else:
          let ua = maskToWidth(a, bits, false)
          let ub = maskToWidth(b, bits, false)
          v = (if c.exprKind == DivC: ua div ub else: ua mod ub)
      else: return (false, 0)
      return (true, cast[int64](maskToWidth(v, bits, signed)))
    of ConvC, CastC:
      # `(conv T x)` / `(cast T x)` over a constant is a constant — the width
      # change IS the operation, so apply it (`maskToWidth` truncates and
      # re-sign-extends exactly as the runtime `movsx`/`movzx` pair would).
      # Without this the folder refuses one node too early and the whole
      # enclosing expression falls back to a runtime tree: hexer wraps literal
      # operands in `(conv …)` routinely, so `uint(1) * uint(sizeof(NifToken))`
      # — the address arithmetic behind every `peekAhead`-shaped index — came
      # out as `mov r,1` + `imul r,r,4` instead of the immediate 4, and the two
      # extra temps it needed pushed a callee-saved register into the prologue.
      # A non-integer target (a pointer cast, a float) is not our business.
      var t = c; inc t                          # → target type
      if t.kind != TagLit: return (false, 0)
      var bits = 64
      var signed = true
      case t.typeKind
      of IT: bits = typeBits(t)
      of UT: (signed = false; bits = typeBits(t))
      of CT: (signed = false; bits = max(8, typeBits(t)))
      else: return (false, 0)
      if bits <= 0: bits = 64                   # `(i -1)` platform int
      skip t                                    # → the value
      let (ok, v) = constFold(p, t)
      if not ok: return (false, 0)
      return (true, cast[int64](maskToWidth(cast[uint64](v), bits, signed)))
    else: return (false, 0)
  else: return (false, 0)
