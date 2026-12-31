#       Nimony Compiler
# (c) Copyright 2024-2025 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

## Macro plugin support: build the plugin module as NIF directly, hand it to
## `nimony s` (which picks up `.p.nif` input — same machinery `executeExpr`
## uses for CTFE), and exec the resulting binary at every call site.

import std/[syncio, os, osproc, tables, hashes, assertions, strutils]
import std/[dirs, paths]
include ".." / lib / compat2

import ".." / lib / [nifpools, bitabs, nifindexes, symparser, vfs]
import ".." / lib / [nifreader, nifchecksums]
from ".." / lib / nifcoreparse import parse
import ".." / models / [tags]
import nimony_model, decls, programs
from semos import shellArgs, hostExeName, hostBuildArgs, stdcacheArg, writeFileIfChanged
from ".." / lengc / mangler import mangleToC

type
  MacroPlugin* = object
    exePath*: string

func hash(s: SymId): Hash {.borrow.}

func cleanSymbolName(s: string): string =
  ## Extract the base name from a fully-qualified symbol (strip `.0.suffix`).
  let dotPos = s.find('.')
  if dotPos >= 0:
    result = substr(s, 0, dotPos - 1)
  else:
    result = s

# ----------------------------------------------------------------------------
# NIF builder helpers (no string rendering involved)
# ----------------------------------------------------------------------------

proc spliceBodyWithoutResult(dest: var TokenBuf; body: Cursor) =
  ## Copy `body` (a `(stmts ...)` subtree) into `dest`, but drop a leading
  ## `(result :result.X . . <type> .)` declaration if present. The wrapping
  ## proc owns the implicit `result`; the body's local declaration (which for
  ## a macro returning `untyped` would otherwise carry type `untyped`) is
  ## redundant and prevents sem from giving `result` the wrapping proc's
  ## return type.
  var n = body
  assert n.stmtKind == StmtsS, "macro body should be a stmts block"
  copyInto dest, n:
    if n.hasMore and n.isTagLit and n.stmtKind == ResultS:
      # Skip the leading result declaration.
      skip n
    while n.hasMore:
      dest.takeTree n

proc rewriteSymsToIdentsImpl(newBuf: var TokenBuf; n: var Cursor) =
  ## Rewrites the single tree/token at `n` into `newBuf` and advances past it.
  if not n.hasMore: return
  case n.kind
  of Symbol, SymbolDef:
    newBuf.addIdent(pool.symNameId(n.symId), n.info)
    inc n
  of TagLit:
    let ek = n.exprKind
    var firstChild = n
    inc firstChild
    if (ek == OchoiceX or ek == CchoiceX) and firstChild.isSymbol:
      # unwrap the choice to a single ident:
      n.into:
        newBuf.addIdent(pool.symNameId(n.symId), n.info)
        while n.hasMore: skip n
    else:
      newBuf.addParLe(n.cursorTagId, n.info)
      n.into:
        while n.hasMore:
          rewriteSymsToIdentsImpl(newBuf, n)
        newBuf.addParRi(n.endInfo)
  else:
    newBuf.takeTree n

proc rewriteSymsToIdents(buf: var TokenBuf) =
  ## Convert every Symbol / SymbolDef in `buf` to an Ident bearing the symbol's
  ## base name, and unwrap `(ochoice …)` / `(cchoice …)` nodes the same way.
  ## After this pass, the buffer reads like nifler output — sem will resolve
  ## every name against the plugin module's own scope.
  var newBuf = createTokenBuf(buf.len)
  var n = beginRead(buf)
  rewriteSymsToIdentsImpl(newBuf, n)
  buf = ensureMove newBuf

# ----------------------------------------------------------------------------
# Plugin module generator
# ----------------------------------------------------------------------------

proc emitImportStdMacros(dest: var TokenBuf; info: NifLineInfo) =
  ## Emit `(import (infix / std (bracket syncio macros)))` — the same shape
  ## nifler emits for `import std/[syncio, macros]`.
  dest.copyInto(globalTags.registerTag("import"), info):
    dest.copyInto(globalTags.registerTag("infix"), info):
      dest.addIdent "/", info
      dest.addIdent "std", info
      dest.copyInto(globalTags.registerTag("bracket"), info):
        dest.addIdent "syncio", info
        dest.addIdent "macros", info

proc emitNimNodeRetType(dest: var TokenBuf; info: NifLineInfo) =
  ## Pre-sem the return type is just the ident `NimNode`. Sem resolves it
  ## against `lib/std/macros.nim`'s `NimNode*` type.
  dest.addIdent "NimNode", info

proc copyParamsRewritingMetatypes(dest: var TokenBuf; params: Cursor;
                                  info: NifLineInfo) =
  ## Copy a `(params (param ...)*)` subtree but rewrite the type slot
  ## (`untyped`, `typed`, `int`, ...) of each `param` that is not `varargs`
  ## to the ident `NimNode` (a `static` parameter is a `staticParam`). The
  ## user's macro signature type (`untyped` for "any AST, don't sem-check") is
  ## meaningful at the macro call site, but inside the macro body we want the
  ## parameter to be usable as a `NimNode` (so methods like `len`, `[i]`,
  ## `kind`, `add`, etc. resolve). This rewrite gives us both.
  ##
  ## Param shape per `(param :name pragmas TYPE default)`. We pass through
  ## name/pragmas/default verbatim and only swap the type slot.
  assert params.substructureKind == ParamsU
  var n = params
  copyInto dest, n:
    while n.hasMore:
      if isParamLike(n.substructureKind):
        let isNode = n.substructureKind == ParamU
        copyInto dest, n:
          # Slot 0: name (SymbolDef or Ident)
          dest.takeTree n
          # Slot 1: exported marker (DotToken)
          dest.takeTree n
          # Slot 2: pragmas
          dest.takeTree n
          # Slot 3: type — a `param` (a `static` one is a `staticParam`) that
          # is not `varargs` gets its argument's AST, so its type becomes NimNode
          if isNode and n.typeKind != VarargsT:
            dest.addIdent "NimNode", info
            skip n
          else:
            dest.takeTree n
          # Slot 4: default value
          dest.takeTree n
      else:
        # Non-param entry (e.g. return-type-of-routine slot at end). Copy verbatim.
        dest.takeTree n

proc emitImplProc(dest: var TokenBuf; implName: string; macroDecl: Cursor;
                  info: NifLineInfo) =
  ## Emit `(proc <implName> . . . (params <copied-and-rewritten>) NimNode . . <body>)`.
  let r = asRoutine(macroDecl, SkipInclBody)
  dest.copyInto(globalTags.registerTag("proc"), info):
    dest.addIdent implName, info
    dest.addEmpty3 info                       # exported, pattern, typevars
    # params: copy verbatim, but swap the type of each `param` that is not
    # `varargs` for NimNode so the body can call NimNode methods on them
    # without losing the call-site semantics of the declared type
    # (`untyped`: don't sem-check the arg).
    if r.params.isDotToken:
      dest.copyInto(globalTags.registerTag("params"), info):
        discard
    else:
      copyParamsRewritingMetatypes(dest, r.params, info)
    emitNimNodeRetType(dest, info)
    dest.addEmpty2 info                       # pragmas, effects
    spliceBodyWithoutResult(dest, r.body)

proc emitMainProc(dest: var TokenBuf; implName: string; paramCount: int;
                  info: NifLineInfo) =
  ## Emit:
  ##   proc main =
  ##     let input = loadInput()   # `discard loadInput()` without params
  ##     let arg0 = input[0]; let arg1 = input[1]; ...
  ##     let output = <implName>(arg0, arg1, ...)
  ##     saveOutput(output)
  let procTag = globalTags.registerTag("proc")
  let letTag = globalTags.registerTag("let")
  let callTag = globalTags.registerTag("call")
  let stmtsTag = globalTags.registerTag("stmts")
  let paramsTag = globalTags.registerTag("params")
  let bracketExprTag = globalTags.registerTag("at")

  dest.copyInto(procTag, info):
    dest.addIdent "main", info
    dest.addEmpty3 info                       # exported, pattern, typevars
    dest.copyInto(paramsTag, info):
      discard
    dest.addEmpty info                        # return type (void)
    dest.addEmpty2 info                       # pragmas, effects
    dest.copyInto(stmtsTag, info):
      if paramCount > 0:
        # let input = loadInput()
        dest.copyInto(letTag, info):
          dest.addIdent "input", info
          dest.addEmpty3 info                 # exported, pragmas, type
          dest.copyInto(callTag, info):
            dest.addIdent "loadInput", info
      else:
        # discard loadInput(): a macro without arguments reads no `input`,
        # which would be an unused local
        dest.copyInto(globalTags.registerTag("discard"), info):
          dest.copyInto(callTag, info):
            dest.addIdent "loadInput", info

      # let argN = input[N]
      for i in 0 ..< paramCount:
        dest.copyInto(letTag, info):
          dest.addIdent "arg" & $i, info
          dest.addEmpty3 info
          dest.copyInto(bracketExprTag, info):
            dest.addIdent "input", info
            dest.addIntLit i, info

      # let output = implName(arg0, arg1, ...)
      dest.copyInto(letTag, info):
        dest.addIdent "output", info
        dest.addEmpty3 info
        dest.copyInto(callTag, info):
          dest.addIdent implName, info
          for i in 0 ..< paramCount:
            dest.addIdent "arg" & $i, info

      # saveOutput(output)
      dest.copyInto(callTag, info):
        dest.addIdent "saveOutput", info
        dest.addIdent "output", info

func countParams(macroDecl: Cursor): int =
  result = 0
  let r = asRoutine(macroDecl, SkipInclBody)
  if r.params.isDotToken or r.params.substructureKind != ParamsU:
    return 0
  var p = r.params
  p.loopInto:
    if isParamLike(p.substructureKind):
      inc result
    skip p

proc buildPluginNif*(macroDecl: Cursor; macroSym: SymId;
                     info: NifLineInfo): TokenBuf =
  ## Build a `.p.nif`-shaped TokenBuf for a macro plugin module.
  ##
  ## Shape:
  ##   (stmts
  ##     (import (infix / std (bracket syncio macros)))
  ##     (proc <macroName>Impl . . . (params …) NimNode . . <body>)
  ##     (proc main . . . (params) . . . (stmts …))
  ##     (call main))
  ##
  ## Symbols from the post-sem macro decl are rewritten to idents at the end
  ## so the plugin module re-runs through sem with its own scope.
  result = createTokenBuf(128)
  let macroName = cleanSymbolName(pool.symString(macroSym))
  let implName = macroName & "Impl"
  let paramCount = countParams(macroDecl)

  result.copyInto(globalTags.registerTag("stmts"), info):
    emitImportStdMacros(result, info)
    emitImplProc(result, implName, macroDecl, info)
    emitMainProc(result, implName, paramCount, info)
    # call main()
    result.copyInto(globalTags.registerTag("call"), info):
      result.addIdent "main", info

  rewriteSymsToIdents(result)

# ----------------------------------------------------------------------------
# Driver: write the NIF, build with Nimony, exec at call sites
# ----------------------------------------------------------------------------

proc macroFileStem(macroSym: SymId): string =
  ## `macro_<sym>` with the symbol's full NIF name (module suffix included),
  ## mangled like a C identifier. The name, not the `SymId` number: that is an
  ## index into one process's pool, so two nimsem processes of the same build
  ## (one per module, run side by side by `nifmake -j`) hand out the same
  ## numbers, and every file named after one was shared between unrelated
  ## macros — their plugin builds clobbered each other's host caches. The
  ## mangling must be injective: `->` and `=>` must not share a stem (#3232).
  ## A stem past `MaxStem` bytes keeps a prefix plus the SHA-1 of the name,
  ## one byte longer than any stem kept whole, so file names stay under the
  ## 255-byte limit with their extensions.
  const MaxStem = 200
  let name = pool.symString(macroSym)
  result = "macro_" & mangleToC(name)
  if result.len > MaxStem:
    result.setLen MaxStem - 40
    result.add "_" & computeChecksum(name)

proc getMacroPluginPath*(nifcachePath: string; macroSym: SymId): string =
  result = hostExeName(nifcachePath / macroFileStem(macroSym))

proc findMacroPluginPath*(nifcachePath, stdcachePath: string;
                          macroSym: SymId): string =
  ## Finds the plugin of a macro imported from another module. A macro from
  ## the main build lives in `nifcachePath`; a stdlib macro's plugin lives in
  ## the shared stdlib cache instead, because that is where the stdlib module
  ## was semchecked.
  result = getMacroPluginPath(nifcachePath, macroSym)
  if fileExists(result): return
  result = ""
  if stdcachePath.len > 0:
    let stdPath = getMacroPluginPath(stdcachePath, macroSym)
    if fileExists(stdPath): result = stdPath

proc compileMacroPlugin*(nifcachePath: string; macroDecl: Cursor; macroSym: SymId;
                         info: NifLineInfo;
                         hostCommandLineArgs: seq[string]; stdcacheRoot: string): string =
  ## Build the plugin module straight from NIF (no Nim text round-trip), write
  ## it as a `.p.nif`, and have Nimony compile it through `s` (the NIF-input
  ## entry point — same one CTFE uses in `semos.runEval`).
  let exePath = getMacroPluginPath(nifcachePath, macroSym)
  let pluginBaseName = macroFileStem(macroSym)

  # A macro plugin is a host-native executable, so it must be built with a
  # host-consistent toolchain config (host word size, host stdlib layouts). The
  # outer compile's nifcache may target a different word size — the JS backend
  # compiles at `--bits:32` so its Leng IR matches the JS runtime — and the
  # plugin's `nimony s` sub-compile reuses whatever stdlib artifacts already sit
  # in the nifcache it is pointed at. Sharing the outer nifcache would hand the
  # 64-bit plugin a 32-bit stdlib (mismatched type sizes) → a plugin that builds
  # but segfaults at run. So give the plugin its own nifcache subdir, built fresh
  # at host bits: `hostCommandLineArgs` is the outer command line minus its
  # target triple (`parseCommonOption` decides what a compile-time-eval
  # process may see). The `macro_*` prefix keeps it out of any target-side
  # artifact collection.
  let pluginCache = nifcachePath / pluginBaseName & ".host"
  try:
    createDir path(pluginCache)
  except:
    echo "Macro plugin: failed to create ", pluginCache
    return ""
  let progfile = pluginCache / pluginBaseName.addFileExt(".p.nif")

  var buf = buildPluginNif(macroDecl, macroSym, info)
  try:
    # as in `semos.runEval`: no index, which is an output of the plugin's sem
    writeFileIfChanged(progfile, toString(buf, true))
  except:
    echo "Macro plugin: failed to write ", progfile
    return ""

  # `nimony s` opens `<progfile>.p.deps.nif` unconditionally — write an empty
  # `(stmts)` (the plugin module has no external NIF dependencies of its own,
  # only stdlib imports which Nimony discovers via its normal search path).
  let depsFile = pluginCache / pluginBaseName & ".p.deps.nif"
  var deps = createTokenBuf(4)
  deps.addParLe StmtsS, info
  deps.addParRi()
  try:
    writeFile(depsFile, toString(deps, true))
  except:
    echo "Macro plugin: failed to write ", depsFile
    return ""

  let nimonyExe = getAppDir() / "nimony"
  let srcLibPath = getAppDir().parentDir() / "src" / "lib"
  # A macro plugin is a host program, not part of the target. Build it with
  # the native backend wherever the host supports it: that skips the C compiler
  # round-trip and makes it libc-free even when the outer target is not.
  # Its stdlib goes under `--stdcache`'s root, in its options' directory.
  let backendArgs = hostBuildArgs() & stdcacheArg(stdcacheRoot)

  # Pre-populate the isolated plugin cache with a host-bits stdlib. `nimony s`
  # only reads its imports' `.s.nif` — it does not build them — so in a fresh
  # per-plugin cache we must first materialise the stdlib the plugin imports.
  # The plugin scaffold imports exactly `std/[syncio, macros]` (see
  # `emitImportStdMacros`); compiling those pulls in the whole host-bits stdlib
  # closure the plugin needs (incl. the NimNode/NIF-reader machinery).
  # `nimony c` is incremental so repeat calls are cheap.
  let setupFile = pluginCache / "macro_setup.nim"
  try:
    writeFile(setupFile, "import std/[syncio, macros]\n")
  except:
    echo "Macro plugin: failed to write ", setupFile
    return ""
  let setupCmd = quoteShell(nimonyExe) & shellArgs(hostCommandLineArgs) &
                 backendArgs &
                 " --path:" & quoteShell(srcLibPath) &
                 " --nimcache:" & quoteShell(pluginCache) &
                 " c " & quoteShell(setupFile)
  try:
    discard execCmdEx(setupCmd)   # ignore exit: a failed link still leaves the .s.nif/.c.nif
  except:
    echo "Macro plugin: failed to setup host stdlib: ", setupCmd
    return ""

  # Forward `--nimcache:` so the sub-compile reads the `.p.deps.nif` from the
  # same per-worker directory we wrote it to. Without this, `nimony s` falls
  # back to its default `nimcache/` and can't find the deps file under
  # parallel test execution (CI uses `nimcache/.par/<n>/` per worker).
  #
  # Pass the same host command line as the setup compile above, so the
  # nested build's nifmake-cmd signatures match the setup's. Otherwise
  # nifmake's per-cmd staleness check sees a different argv for `nimsem ...
  # m sysvq0asl.p.nif`, decides the existing `sysvq0asl.s.nif` is stale,
  # and tries to overwrite it — which on Windows fails because the outer
  # nimsem (currently paused waiting on this exec) still has it mmap'd.
  # Same rationale as `semos.runProgram`.
  let cmd = quoteShell(nimonyExe) & shellArgs(hostCommandLineArgs) &
            backendArgs &
            " --path:" & quoteShell(srcLibPath) &
            " --nimcache:" & quoteShell(pluginCache) &
            " -o:" & quoteShell(exePath) &
            " s " & quoteShell(progfile)

  var output = ""
  var exitCode = -1
  try:
    let r = execCmdEx(cmd)
    output = r[0]
    exitCode = int(r[1])
  except:
    echo "Macro plugin: failed to invoke ", cmd
    return ""
  if exitCode != 0:
    echo "Error compiling macro plugin for '", cleanSymbolName(pool.symString(macroSym)), "':"
    echo output
    return ""

  result = exePath

proc runMacroPlugin*(exePath, workCache, caller: string; dest: var TokenBuf;
                     info: NifLineInfo;
                     macroSym: SymId; args: TokenBuf): bool =
  if not fileExists(exePath):
    echo "Macro plugin not found: ", exePath
    return false

  # `caller` is the module being checked. The modules that call the macro share
  # `workCache` and are checked at once, each by a process of its own.
  let stem = macroFileStem(macroSym) & "." & caller
  let inputPath = workCache / stem & ".in.nif"
  let outputPath = workCache / stem & ".out.nif"
  # A macro can `quit 0` without a result: the one of an earlier call must not
  # pass for it.
  vfsRemove outputPath
  try:
    writeFile(inputPath, toString(args))
  except:
    echo "Macro plugin: failed to write ", inputPath
    return false

  let cmd = quoteShell(exePath) & " " & quoteShell(inputPath) & " " & quoteShell(outputPath)
  var output = ""
  var exitCode = -1
  try:
    let r = execCmdEx(cmd)
    output = r[0]
    exitCode = int(r[1])
  except:
    echo "Macro plugin: failed to invoke ", cmd
    return false
  if exitCode != 0 or not fileExists(outputPath):
    echo "Macro plugin execution failed:"
    echo output
    return false

  var r = nifreader.open(outputPath)
  # A `NimNode` has no position, so the output has none of its own: every
  # node is the macro call's, which is where Nim reports an error in it too.
  parse(r, dest, parentSeed = info, denseLineInfo = true)
  r.close()
  return true
