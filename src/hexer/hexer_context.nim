#
#
#           Hexer Compiler
#        (c) Copyright 2025 Andreas Rumpf
#
#    See the file "license.txt", included in this
#    distribution, for details about the copyright.
#

import std / [tables, sets, hashes, syncio, assertions]

when defined(nimony):
  {.feature: "lenientnils".}


include ".." / lib / nifprelude
include ".." / lib / compat2
import lifter
import ".." / nimony / [nimony_model, typenav, langmodes, sizeof]

export RcField, DataField, RootIdxField

type
  EContext* = object
    dir*, main*, ext*: string
    dynlibs*: Table[StrId, seq[(SymId, StrId, SymId, SymId)]]
    strLits*: Table[string, SymId]
    newTypes*: Table[string, SymId]
    pending*: TokenBuf
    strLitBuf*: TokenBuf   ## static LongString const decls for SSO long literals
    strLitCounter*: int    ## unique suffix for strLitBuf symbols
    typeCache*: TypeCache
    sizeofCache*: SizeofCache  ## shared size-by-symbol memoization
    bits*: int
    bigEndian*: bool
    inAsmBody*: bool      ## inside an `{.assembler.}` body: its `while true` and
                          ## `break` are the back end's, passed through as Leng
    nativeBackend*: bool  ## targeting arkham+nifasm (no C): the synthesized
                          ## `main` terminates through `cExit`, and see
                          ## `dynlibIsStaticImport` below.
    crtEntry*: bool       ## native, linked with libc by the system linker: crt's
                          ## `_start` calls `main`, which returns like the C
                          ## backend's instead of terminating through `cExit`.
    reloadable*: bool     ## `nifexec` may give the running program another version of
                          ## this module: see `addNoZero`.
    isWindows*: bool      ## target OS is Windows: the entry point receives no
                          ## argc/argv/envp, and `dynlib` names an import
                          ## library rather than something to load at runtime.
    isMacos*: bool        ## target OS is macOS: every image is bound to libSystem,
                          ## the native one included, so `dlopen` is there.

    instId*: int # per forStmt
    tmpId*: int # per module
    resultSym*: SymId
    typeSym*: SymId       ## the type whose declaration is being lowered
    sourceTypes*: Table[SymId, Cursor]  ## `reloadable`: the types of the module as nimsem
                          ## has them; a lowered closure does not say whether it may be nil

    localDeclCounters*: int
    activeChecks*: set[CheckMode]
    liftingCtx*: ref LiftingCtx
    importedModuleSuffixes*: seq[string]
    initBody*: TokenBuf

func dynlibIsStaticImport*(e: EContext): bool {.inline.} =
  ## How `{.dynlib.}` on an `importc` proc is mapped, which is hexer's call to
  ## make and depends on both the target OS and the backend.
  ##
  ## On Windows a `dynlib` is an import library: the symbol is bound through the
  ## image's import table, filled in by the loader before the first instruction
  ## of the process runs. The native backend needs the `(dynlib …)` pragma to
  ## build that table itself, so the annotation is passed on to Leng. Everywhere
  ## else it is dropped and the declaration stays an ordinary prototype:
  ##
  ##   * Windows + C/LLVM — the linker binds it from the import library
  ##     (kernel32 and friends are linked implicitly by every toolchain).
  ##   * Posix + native — a static, libc-free image has no dynamic section to
  ##     import through in the first place.
  ##
  ## The remaining case, a Posix program that has libc, keeps the runtime loader
  ## lowering in `trProc` (`dlopen`/`dlsym` behind a function-pointer global), see
  ## `usesRuntimeDynlibLoader`. Handing Windows to that lowering is not merely
  ## redundant, it cannot work: `system/dyncalls` imports `LoadLibraryA` and `GetProcAddress`
  ## from kernel32 with `dynlib`, and those two are the loader — resolving them
  ## through it means the module init calls `nimLoadLibrary("kernel32")`, which
  ## jumps through a function pointer that the same init only assigns further
  ## down. A call to address 0 before the process can print anything.
  e.isWindows

func usesRuntimeDynlibLoader*(e: EContext): bool {.inline.} =
  ## True when a `dynlib` importc proc is replaced by a function-pointer global
  ## that the module init resolves at run time. That needs `dlopen`, which a
  ## program of the C/LLVM backends always has. A native one has it on macOS, and
  ## elsewhere when it is linked with libc. The static, libc-free image does not,
  ## and nifasm refuses the undefined symbol there.
  not e.dynlibIsStaticImport and (not e.nativeBackend or e.crtEntry or e.isMacos)

func getTmpId*(e: var EContext): int {.inline.} =
  result = e.tmpId
  inc e.tmpId

proc error*(e: var EContext; msg: string; c: Cursor) {.noreturn.} =
  write stdout, "[Error] "
  write stdout, msg
  writeLine stdout, toString(c)
  when defined(debug):
    echo getStackTrace()
  quit 1

proc error*(e: var EContext; msg: string) {.noreturn.} =
  write stdout, "[Error] "
  writeLine stdout, msg
  when defined(debug):
    echo getStackTrace()
  quit 1


# The classic `takeParRi`/`skipParRi`/`loop` helpers are gone: they required
# a physical close token, which ParRi elision removes. Use the bounded-scope
# API (`into`/`takeInto`/`enterScope`+`leaveScope`) instead.
