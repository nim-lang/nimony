#       Nimony
# (c) Copyright 2024 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

## Path handling and `exec` like features as `sem.nim` needs it.

from std / strutils import multiReplace, replace, startsWith, split, strip
from std / algorithm import sort
import std / [tables, sets, os, envvars, syncio, formatfloat, assertions, dirs, files, paths, times]
from std / osproc import execCmd, execCmdEx, startProcess, waitForExit, close,
  poParentStreams

include ".." / lib / nifprelude
include ".." / lib / compat2
import ".." / lib / [nifchecksums, nifindexes, platform, tooldirs, argsfinder, symparser, vfs]
import ".." / lib / nifreader as rd
from ".." / lib / nifcoreparse import parse
# qualified-only: the private-pool plugin-input copy must not fight the
# global-pool overloads nifprelude puts in scope
from ".." / lib / nifcore import nil
from ".." / lib / bif import storeToString, isBifFile, UnusedNameTag, DependencyTag

import nimony_model, symtabs, builtintypes, decls, asthelpers,
  programs, sigmatch, magics, reporters, nifconfig,
  semdata

import ".." / gear2 / modnames

proc nimonyDir(): string =
  ## The project root for stdlib resolution. `bin*` (not just `bin`) is
  ## matched so the boot bootstrap can stage toolchains under sibling
  ## directories like `bin0`, `bin1`, `bin2` and still find `lib/` next to
  ## them.
  var appDir = getAppDir()
  # `getAppDir` follows the executable on Linux and is absolute there, but it
  # can stay relative on macOS and Windows. Normalize it before comparing
  # directories: `resolvedImports` compares absolute import paths against
  # `pluginLibDir`, and a relative plugin dir makes the plugin API look like a
  # regular program import.
  if not appDir.isAbsolute:
    try:
      appDir = normalizedPath(os.getCurrentDir() / appDir)
    except:
      discard
  appDir = normalizedPath(appDir)
  let (head, tail) = splitPath(appDir)
  if tail.startsWith("bin"):
    result = head
  else:
    result = appDir

proc pluginLibDir(): string =
  ## Where the plugin API (`plugins.nim`) lives.
  nimonyDir() / "src" / "nimony" / "lib"

proc stdlibDir*(): string =
  result = nimonyDir() / "lib"

proc isToolchainFile*(f: string): bool =
  ## `f` belongs to the toolchain, the stdlib or the compiler, whose modules
  ## the stdlib imports (`std/macros` pulls in the parser, `{.plugin.}`s the
  ## plugin API): in a build graph it is a stdlib module, whose artifacts live
  ## in the stdlib cache that builds with the same options share
  ## (`deps.stdCacheDir`).
  var a = f
  try:
    a = normalizedPath(absolutePath(f))
  except:
    discard
  template under(d: string): bool =
    a.len > d.len and a.startsWith(d) and a[d.len] in {DirSep, AltSep}
  let lib = stdlibDir()
  let src = nimonyDir() / "src"
  result = under(lib) or under(src)

proc moduleSuffix*(f: string; config: NifConfig): string =
  ## The module name of the source file `f`. A toolchain file's is the same in
  ## every build, whatever its current directory and search paths: every
  ## build with the same options shares its artifacts (`inStdcache`), and the
  ## `.s.nif` of a stdlib module refers to the modules it imports by name.
  ## It is named relative to `lib/`, `src/lib/` or else `src/`, never
  ## relative to the current directory: a build started inside `src/` named
  ## the parser modules `std/macros` imports otherwise, and the next build
  ## started elsewhere could not compile a macro.
  if isToolchainFile(f):
    let src = nimonyDir() / "src"
    result = modnames.moduleSuffix(f, [stdlibDir(), src / "lib", src])
  else:
    result = modnames.moduleSuffix(f, config.paths)

proc inStdcache*(config: NifConfig; f: string): bool =
  ## `f`'s artifacts are in the stdlib cache (`deps.FilePair.std` but for the
  ## root module, which is never there). Builds started from any directory
  ## share them, so every path they store is absolute: one relative to the
  ## current directory names another file, or none, in a build started
  ## elsewhere.
  result = config.stdcachePath.len > 0 and isToolchainFile(f)

func parserFlags*(shared: bool): seq[string] =
  ## How nimony runs the parser: a file whose parse builds started from any
  ## directory share (`inStdcache`) gets its absolute path, any other one its
  ## path relative to the current directory, as the build's own nimcache
  ## always had. That is a stdlib module, and the root of a stdlib plugin's
  ## sub-compile, whose nimcache is in the stdlib cache too
  ## (`buildPluginInto`).
  result = if shared: @["--deps"] else: @["--portablePaths", "--deps"]

proc parsedPath*(dir, modname: string; shared: bool; ext = ".p.nif"): string =
  ## Where the parse of the module `modname` is. Any but a shared parse names
  ## its file relative to the current directory (`parserFlags`), so its name
  ## carries that directory: a build started elsewhere makes a parse of its
  ## own. A module's name ends at the first dot (`splitModulePath`), so both
  ## make the same `.s.nif`.
  result = dir / modname
  if not shared: result.add "." & uhashBase36(onRaiseQuit(os.getCurrentDir()))
  result.add ext

proc pluginExePath*(config: NifConfig; src: string): string =
  ## Where the `{.plugin.}` built from `src` lives: a stdlib plugin in the
  ## stdlib cache, which every build with the same frontend key shares, any
  ## other one in this build's nimcache. `deps.pluginExe` decides the same.
  ## Named after the module, not the file name: two plugins `a/p.nim` and
  ## `b/p.nim` are two executables.
  let dir = if inStdcache(config, src): config.stdcachePath
            else: config.nifcachePath
  result = dir / moduleSuffix(src, config).addFileExt(ExeExt)

proc setupPaths*(config: var NifConfig) =
  config.paths.add stdlibDir()
  # Keep the compiler-internal `src/lib` modules (nifbuilder/nifreader, pulled
  # in by `std/macros`) on the search path unconditionally. Macro-plugin and
  # CTFE sub-compiles always inject `--path:<repo>/src/lib`; the outer build did
  # not (unless a per-directory `nimony.paths` supplied it), so the two disagreed
  # on module suffixes and a macro used outside the repo failed to compile its
  # plugin (`cannot open <mod>.s.deps.nif`). Adding it here makes the suffixes
  # agree everywhere.
  let internalLib = nimonyDir() / "src" / "lib"
  if dirExists(internalLib):
    config.paths.add internalLib
  let pathsFile = findArgs(config.baseDir, "nimony.paths")
  processPathsFile pathsFile, config.paths
  #echo getAppFilename(), "CONFIG.BASEDIR: ", config.baseDir, " CONFIG.PATHS: ", config.paths

proc stdlibFile*(f: string): string =
  result = stdlibDir() / f

proc compilerDir*(): string =
  let appDir = getAppDir()
  let (head, tail) = splitPath(appDir)
  if tail.startsWith("bin"):
    return head
  else: return tail

proc absoluteParentDir*(f: string): string =
  result = ""  # Nim's ProveInit doesn't see `quit` as noreturn across try/except
  try:
    result = f.absolutePath().parentDir()
  except:
    quit "FAILURE: cannot resolve absolute path for " & f

proc fileExists*(f: string): bool {.inline.} =
  ## Re-export of `os.fileExists` under the `semos` qualifier so callers can
  ## use `semos.fileExists` without importing `os` themselves.
  result = os.fileExists(f)

proc toAbsolutePath*(f: string): string =
  result = ""  # Nim's ProveInit doesn't see `quit` as noreturn across try/except
  if f.isAbsolute: return f
  try:
    result = os.absolutePath(f)
  except:
    quit "FAILURE: cannot resolve absolute path for " & f

func toAbsolutePath*(f: string, dir: string): string =
  if f.isAbsolute: return f
  result = normalizedPath(dir / f)

proc toRelativePath*(f: string, dir: string): string =
  result = ""  # Nim's ProveInit doesn't see `quit` as noreturn across try/except
  if not f.isAbsolute: return f
  try:
    result = f.relativePath(dir)
  except:
    quit "FAILURE: cannot compute relative path " & f & " against " & dir

func joinPath*(head, tail: string): string = head / tail

proc exec*(cmd: string) =
  when defined(windows):
    # Without cmd.exe, which strips the quotes of a command that starts with
    # one, so a tool in a directory with a space was not found, and which gets
    # the command in the ANSI code page.
    var code = -1
    try:
      code = execCmd(cmd)
    except:
      discard "not started"
  else:
    let code = execShellCmd(cmd)
  if code != 0: quit("FAILURE: " & cmd)

func stdcacheArg*(root: string): string =
  ## `--stdcache` for a sub-compile, so that it builds its stdlib under the
  ## same root (`deps.stdCacheDir`).
  if root.len > 0: " --stdcache:" & quoteShell(root) else: ""

func shellArgs*(args: openArray[string]): string =
  ## `args` as shell words, each one quoted and with a leading space. The
  ## values are the user's (`-d:name=value`) and must reach the sub-compile
  ## verbatim.
  result = ""
  for arg in args:
    result.add ' '
    result.add quoteShell(arg)

## Whether a macro-plugin host program can be built by arkham + nifasm. Kept
## to the targets arkham implements; other hosts fall back to the C backend
## rather than failing to find the native toolchain. Arkham has no Android
## target, and Android's loader does not run what it builds for Linux
## (nim-lang/nimony#3237), so an Android host takes the C backend too.
const HostNativeBackend =
  when defined(android):
    false
  elif defined(linux):
    defined(amd64) or defined(arm64)
  elif defined(windows):
    defined(amd64)
  elif defined(macosx):
    defined(arm64)
  elif defined(freebsd):
    defined(amd64)
  else:
    false

func hostExeName*(path: string): string =
  ## The file of a program built for and run on the host -- a macro plugin, a
  ## compile-time evaluator -- whatever the target is. The `.exe` is appended,
  ## not substituted, so a stem with dots (`x.p`) keeps them; nifasm's PE
  ## writer, which forces `.exe`, then writes the same file.
  when defined(windows): path & ".exe" else: path

const HostBuildArg = " --noargsfile"
  ## Every build of a host program -- a compile-time evaluator, a macro
  ## plugin, a `{.plugin.}` -- passes this: the nested `nimony` must not read
  ## the project's `nimony.args` again, which names the target
  ## (nim-lang/nimony#3481). What it needs from that file is on its command
  ## line already, minus the target.

func hostBuildArgs*(): string =
  ## The extra `nimony` flags for a macro-plugin host compile: `HostBuildArg`,
  ## and the native backend where the host has one. Plugins are host programs
  ## and do not need libc even when the outer target uses the C backend.
  result = HostBuildArg
  when HostNativeBackend:
    result.add " --native"

func renderCmd(exe: string; args: openArray[string]): string =
  ## Diagnostics only. `execArgs` never hands this string to a shell.
  result = quoteShell(exe) & shellArgs(args)

proc execArgs*(exe: string; args: openArray[string]) =
  ## `exec` without a shell in between: `execShellCmd` runs the command
  ## through `cmd.exe /c` on Windows (`/bin/sh -c` elsewhere), an extra
  ## process per call that buys nothing here — no redirection, no globbing,
  ## and the quoting it forces on the caller is a bug surface of its own.
  ## Arguments travel as an argv array, so callers pass them raw: no
  ## `quoteShell`, the spawner does its own quoting.
  var code = -1
  try:
    let p = startProcess(exe, args = args, options = {poParentStreams})
    code = waitForExit(p)
    close p
  except:
    code = -1
  if code != 0:
    quit("FAILURE: " & renderCmd(exe, args))

proc nimexec(cmd: string) =
  let t = findExe("nim")
  if t.len == 0:
    quit("FAILURE: cannot find nim.exe / nim binary")
  exec quoteShell(t) & " " & cmd

proc requiresTool*(tool, src: string; forceRebuild: bool) =
  let t = findTool(tool)
  # XXX: hack for more convenient development
  if not os.fileExists(t) or forceRebuild:
    let src = compilerDir() / src
    let args = # compiler bin path
      when not defined(debug):
        "c -d:release --outdir:" & binDir()
      else: "c --outdir:" & binDir()
    # compile required tool
    nimexec(args & "  " & src)

proc resolveFile*(paths: openArray[string]; origin: string; toResolve: string): string =
  let nimFile = toResolve.addFileExt(".nim")
  #if toResolve.startsWith("std/") or toResolve.startsWith("ext/"):
  #  result = stdFile nimFile
  if toResolve.isAbsolute:
    result = nimFile
  elif toResolve.len > 0 and toResolve[0] == '$':
    var key = ""
    var i = 1
    while i < toResolve.len:
      if toResolve[i] in {'/', '\\'}:
        break
      key.add toResolve[i]
      inc i
    let val = getEnv(key)
    if val.len == 0:
      result = nimFile
    else:
      result = val / nimFile.substr(i)
  else:
    result = splitFile(origin).dir / nimFile
    var i = 0
    while not os.fileExists(result) and i < paths.len:
      result = paths[i] / nimFile
      inc i

proc resolveImport*(paths: openArray[string]; origin: string; toResolve: string): string =
  ## `resolveFile` for an imported module: `std/x` falls back to `x`.
  result = resolveFile(paths, origin, toResolve)
  if not os.fileExists(result) and toResolve.startsWith("std/"):
    result = resolveFile(paths, origin, toResolve.substr(4))

type
  ImportedFilename* = object
    path*: string ## stringified path from AST that has to be resolved
    name*: string ## extracted module name to define a sym for in `import`
    plugin*: string ## plugin name if any (usually empty)
    isSystem*: bool
    isCyclic*: bool ## `import m {.cyclic.}`

func moduleNameFromPath*(path: string): string =
  result = splitFile(path).name

proc filenameVal*(n: var Cursor; res: var seq[ImportedFilename]; hasError: var bool; allowAs: bool) =
  case n.kind
  of StrLit:
    let s = pool.strings[n.strId]
    # string literal could contain a path or .nim extension:
    let name = moduleNameFromPath(s)
    res.add ImportedFilename(path: s, name: name)
    inc n
  of Ident:
    let s = pool.strings[n.strId]
    res.add ImportedFilename(path: s, name: s)
    inc n
  of Symbol:
    var s = pool.symBasename(n.symId)
    res.add ImportedFilename(path: s, name: s)
    inc n
  of TagLit:
    case exprKind(n)
    of OchoiceX, CchoiceX:
      n.peekInto:
        if not n.hasMore:
          hasError = true
        else:
          filenameVal(n, res, hasError, allowAs)
    of QuotedX:
      let s = pool.strings[takeUnquoted(n)]
      res.add ImportedFilename(path: s, name: s)
    of CallX, InfixX:
      var x = n
      skip n # ensure we skipped it completely
      x = sub(x)
      let opId = takeIdent(x)
      if opId == StrId(0):
        hasError = true
        return
      let op = pool.strings[opId]
      if op == "as":
        if not allowAs:
          hasError = true
          return
        if not x.hasMore:
          hasError = true
          return
        var rhs = x
        skip rhs # skip lhs
        if not rhs.hasMore:
          hasError = true
          return
        let aliasId = takeIdent(rhs)
        if aliasId == StrId(0):
          hasError = true
          return
        let alias = pool.strings[aliasId]
        var prefix: seq[ImportedFilename] = @[]
        filenameVal(x, prefix, hasError, allowAs = false)
        if rhs.hasMore or prefix.len == 0:
          hasError = true
        for pre in mitems(prefix):
          res.add ImportedFilename(path: pre.path, name: alias)
      else: # any operator, could restrict to slash-like
        var prefix: seq[ImportedFilename] = @[]
        filenameVal(x, prefix, hasError, allowAs = false)
        var suffix: seq[ImportedFilename] = @[]
        filenameVal(x, suffix, hasError, allowAs = allowAs)
        if x.hasMore or prefix.len == 0 or suffix.len == 0:
          hasError = true
        for pre in mitems(prefix):
          for suf in mitems(suffix):
            res.add ImportedFilename(path: pre.path & op & suf.path, name: suf.name, plugin: suf.plugin)
    of PrefixX:
      var x = n
      skip n # ensure we skipped it completely
      x = sub(x)
      let opId = takeIdent(x)
      if opId == StrId(0):
        hasError = true
        return
      let op = pool.strings[opId] # any operator, could restrict to slash-like
      var suffix: seq[ImportedFilename] = @[]
      filenameVal(x, suffix, hasError, allowAs = allowAs)
      if x.hasMore or suffix.len == 0:
        hasError = true
      for suf in mitems(suffix):
        res.add ImportedFilename(path: op & suf.path, name: suf.name, plugin: suf.plugin)
    of ParX, TupX, BracketX:
      n.into:
        if not n.hasMore:
          hasError = true
        else:
          while n.hasMore:
            filenameVal(n, res, hasError, allowAs)
    of AconstrX, TupconstrX:
      n.into:
        skip n, SkipType  # type
        if not n.hasMore:
          hasError = true
        else:
          while n.hasMore:
            filenameVal(n, res, hasError, allowAs)
    of PragmaxX:
      # `import (m) {.plugin: "…".}`. Dependency scanning runs before sem, so
      # the pragma is still the parser's `(pragmas (kv plugin "…"))` -- with
      # `plugin` an Ident -- and not the resolved `(plugin …)` that
      # `templates.nim` reads off a semchecked routine.
      #
      # Every level is entered with `into` and drained before it is left. The
      # hand-written descent this replaces walked in with bare `inc`s and then
      # stepped over the `kv`'s close, which under nifcore is not a token:
      # the scope simply ends, `hasMore` is `rem > 0`, and `inc` asserts
      # `rem != 0`. So `if not n.hasMore: inc n` -- a classic `skipParRi` --
      # crashed the compiler on every well-formed import plugin (#2408).
      let start = res.len
      var success = false
      n.into:                                  # (pragmax …)
        if not n.hasMore:
          hasError = true
        else:
          filenameVal(n, res, hasError, allowAs)
          if n.substructureKind == PragmasU:
            n.into:                            # (pragmas …)
              if n.substructureKind == KvU:
                n.into:                        # (kv plugin "…")
                  if n.isIdent and pool.strings[n.strId] == "plugin":
                    inc n
                    if n.isStringLit:
                      for i in start ..< res.len:
                        res[i].plugin = pool.strings[n.strId]
                        success = true
                      skip n, SkipValue        # the plugin path
                      if n.hasMore: hasError = true
                  while n.hasMore: skip n
              while n.hasMore: skip n
          while n.hasMore: skip n
      if not success:
        hasError = true
    else:
      hasError = true
      skip n
  else:
    hasError = true
    skip n

proc isCyclicImport*(n: Cursor): bool =
  ## `m {.cyclic.}` in an import list.
  result = false
  if n.isTagLit and n.exprKind == PragmaxX:
    var y = n
    inc y
    skip y # the filename
    if y.substructureKind == PragmasU:
      inc y
      result = y.isIdent and pool.strings[y.strId] == "cyclic"

proc importedFilename*(n: var Cursor; res: var seq[ImportedFilename]; hasError: var bool) =
  ## One entry of an `import` list: `m`, `m as x`, `m {.plugin: "p".}` or
  ## `m {.cyclic.}`.
  if isCyclicImport(n):
    let start = res.len
    n.into PragmaxX:
      filenameVal(n, res, hasError, allowAs = false)
      while n.hasMore: skip n # (pragmas cyclic)
    for i in start ..< res.len: res[i].isCyclic = true
  else:
    filenameVal(n, res, hasError, allowAs = true)

proc replaceSubs*(fmt, currentFile: string; config: NifConfig): string =
  # Unpack Current File to Absolute
  let nifcache = config.nifcachePath
  var path = currentFile
  try:
    path = absolutePath(currentFile)
  except:
    discard "keep the input as-is"
  if os.fileExists(path):
    path = parentDir(path)
  # Replace matches with paths
  path = fmt.multiReplace([
    ("${path}", path),
    ("${nifcache}", nifcache)])
  result = path.normalizedPath()

func globMatch(pat, s: string; pi = 0; si = 0): bool =
  ## `*` matches any run of characters, `?` exactly one.
  var pi = pi
  var si = si
  while pi < pat.len:
    case pat[pi]
    of '*':
      for k in si .. s.len:
        if globMatch(pat, s, pi+1, k): return true
      return false
    of '?':
      if si >= s.len: return false
    else:
      if si >= s.len or s[si] != pat[pi]: return false
    inc pi
    inc si
  result = si == s.len

proc globFiles*(pattern: string): seq[string] =
  ## The files matching `pattern`, sorted. Like Nim's `walkFiles` as the
  ## `.compile` tuple form uses it, except that only the file name component may
  ## contain wildcards (the caller checks that).
  result = @[]
  let (dir, name) = splitPath(pattern)
  try:
    for it in walkDir(path(dir), relative = true):
      if it.kind in {pcFile, pcLinkToFile} and globMatch(name, $it.path):
        result.add dir / $it.path
  except:
    discard "an unreadable directory matches nothing"
  sort result

# ------------------ include/import handling ------------------------

proc lastModTimeOrStale(path: string): int64 =
  ## `getLastModificationTime` raises on transient I/O errors. The result is
  ## only used for staleness comparisons, so any failure must fall through to
  ## "regenerate": -1 makes that automatic, since `-1 > anything` is false.
  ## Mirrors `deps.getLastModTime`.
  try:
    when defined(nimony):
      result = getLastModificationTime(path)
    else:
      result = times.toUnix(getLastModificationTime(path))
  except:
    result = -1'i64

proc publishShared*(src, dst: string) =
  ## Move `src` into place as `dst`, a file concurrent builds publish with the
  ## same content. Windows refuses to replace a file that is open: then
  ## another build published this very file, which is as good as ours.
  if not vfsMoveInto(src, dst):
    vfsRemove src
    if not vfsExists(dst): quit "FAILURE: cannot move " & src & " to " & dst

proc runParser*(nifler: string; flags: openArray[string]; nimFile, output: string) =
  ## `nifler <flags> parse nimFile output`, which also writes the `.deps.nif`
  ## next to `output`. Both appear by rename (`publishShared`), whatever the
  ## parser does: builds that share the stdlib cache parse a stale file in it
  ## without a lock, and the parser may be an older binary (the bootstrap's)
  ## that writes in place, where a concurrent reader can catch the file still
  ## empty.
  let tmp = atomicTempPath(output) & ".nif"
  var args: seq[string] = @[]
  for f in flags: args.add f
  args.add "parse"
  args.add nimFile
  args.add tmp
  execArgs nifler, args
  publishShared tmp, output
  publishShared tmp.changeFileExt(".deps.nif"), output.changeFileExt(".deps.nif")

proc ensureParsed(nimFile: string; config: NifConfig): string =
  ## Runs nifler on `nimFile` unless its `.p.nif` (the result) and
  ## `.p.deps.nif` are fresh. A toolchain file's are in the stdlib cache, as
  ## `deps.FilePair.std` puts them.
  let nifler = parserTool()
  let name = moduleSuffix(nimFile, config)
  let std = inStdcache(config, nimFile)
  let dir = if std: config.stdcachePath else: config.nifcachePath
  let src = parsedPath(dir, name, std)
  let depsFile = src.changeFileExt(".deps.nif")
  # `include`d files are part of the dependency graph, so the driver's own
  # dep scan (`deps.execNifler`) has already parsed this file into the very
  # same `.p.nif` — with the identical command line — before it ever spawned
  # us. Re-running nifler would rewrite a byte-identical artifact: on
  # `nimony n bug.nim` that was 21 of 47 nifler processes, one per module
  # `system.nim` includes, and at ~2.7ms per spawn it is nearly all process
  # overhead. Reuse the artifact under the same freshness rule `execNifler`
  # uses, so the two agree on when a re-parse is actually needed.
  let srcTime = lastModTimeOrStale(nimFile)
  if fileExists(src) and fileExists(nimFile) and lastModTimeOrStale(src) > srcTime and
      fileExists(depsFile) and lastModTimeOrStale(depsFile) > srcTime:
    discard "already parsed by the dep scan"
  else:
    runParser nifler, parserFlags(std), nimFile, src
  result = src

proc loadDepsFile*(depsFile: string): TokenBuf =
  var r = rd.open(depsFile)
  result = createTokenBuf()
  parse(r, result)
  rd.close(r)

proc parseFile*(nimFile: string; config: NifConfig): TokenBuf =
  var r = rd.open(ensureParsed(nimFile, config))
  result = createTokenBuf()
  parse(r, result, denseLineInfo = true)
  rd.close(r)

proc resolvedImports(nimFile: string; config: NifConfig;
                     allResolve: var bool): seq[string] =
  ## The modules `nimFile` imports plainly (no `{.plugin.}`, no `{.cyclic.}`),
  ## read off its nifler deps file like `deps.processImport` does. `when`
  ## conditions are not evaluated. `allResolve` tells whether every import
  ## resolves on `paths` to a module outside of the plugin API (`src/nimony/lib`).
  ## A file of the toolchain does not see the user's `paths`: they can lead to
  ## the `plugins` of another toolchain.
  let paths = if isToolchainFile(nimFile): @[stdlibDir()] else: config.paths
  result = @[]
  allResolve = true
  var buf = loadDepsFile(ensureParsed(nimFile, config).changeFileExt(".deps.nif"))
  var files: seq[ImportedFilename] = @[]
  var n = beginRead(buf)
  n.into:  # (stmts …)
    while n.hasMore:
      let kind = n.stmtKind
      if kind in {ImportS, FromimportS, ImportexceptS}:
        var x = n
        x.into:
          if x.stmtKind == WhenS: skip x, SkipCond
          while x.hasMore:
            var entry: seq[ImportedFilename] = @[]
            var hasError = false
            importedFilename(x, entry, hasError)
            if not hasError:
              for f in entry:
                if not f.isCyclic and f.plugin.len == 0: files.add f
            if kind != ImportS:
              while x.hasMore: skip x # the imported/excluded names
      skip n
  let pluginDir = normalizedPath(pluginLibDir())
  for f in files:
    let path = toAbsolutePath(resolveImport(paths, nimFile, f.path))
    if fileExists(path) and cmpPaths(path.parentDir, pluginDir) != 0:
      result.add path
    else:
      allResolve = false

proc pluginProgramImports*(plugin: string; config: NifConfig): seq[string] =
  ## The modules the plugin source `plugin` imports that join the program of
  ## the plugin's user, like a Nim macro module's imports: the plugin's
  ## `bindSym`s refer to their symbols (#2639). Left out are imports that do
  ## not resolve on the program's search path (`plugins`) and plugin code: a
  ## module with such an import.
  result = @[]
  var allResolve = true
  for path in resolvedImports(plugin, config, allResolve):
    discard resolvedImports(path, config, allResolve)
    if allResolve: result.add path

proc programModules*(plugin: string; config: NifConfig): HashSet[string] =
  ## The module suffixes of everything `plugin`'s program imports bring into
  ## its user's program: those imports and, transitively, theirs. `when`
  ## conditions are not evaluated, so this may say too much, never too little.
  result = initHashSet[string]()
  var todo = pluginProgramImports(plugin, config)
  while todo.len > 0:
    let f = todo.pop()
    if not result.containsOrIncl(moduleSuffix(f, config)):
      var allResolve = true
      for g in resolvedImports(f, config, allResolve): todo.add g

proc getFile*(info: NifLineInfo): string =
  let fid = info.file
  if fid.isValid:
    result = realFile(pool.filenames[fid])
  else:
    result = ""

proc selfExec*(c: var SemContext; file: string; moreArgs: string) =
  let nimonyExe = findTool("nimony")
  exec quoteShell(nimonyExe) & shellArgs(c.commandLineArgs) & moreArgs & " --ischild m " & quoteShell(file)
  #exec os.getAppFilename() & c.commandLineArgs & moreArgs & " --ischild m " & quoteShell(file)

# ------------------ plugin handling --------------------------

proc makePluginCache(dir: string) =
  try:
    when defined(nimony):
      createDir(path(dir))
    else:
      createDir(Path(dir))
  except:
    quit "FAILURE: cannot create directory " & dir

proc pluginCompileCmd(config: NifConfig; cacheDir: string): string =
  ## The invocation a plugin sub-compile shares with the sem-only run the
  ## validator needs: the cache, the search paths and the stdlib-configuration
  ## opt-outs. The caller appends the command and the file.
  #
  # `--nimcache:<cacheDir>` keeps the sub-compile's intermediate NIF artefacts
  # in a per-plugin scratch dir so parallel test workers don't fight over
  # `nimcache/` entries.
  #
  # Forward outer user search paths so plugin self-compilation computes the
  # same module identities for user modules. Internal Nimony library paths are
  # supplied below and deliberately not forwarded from the caller's path file.
  # Do not forward the raw command line: it can contain `--base`, which would
  # make plugin child compiles read caller-local nimony.paths files. For the
  # same reason the child reads no `nimony.args` (`HostBuildArg`): one found
  # above the plugin's source names the project's target.
  #
  # `--silentmake`: the sub-compile shares the outer build's terminal, and its
  # own progress bar would be drawn over the outer one.
  #
  # `-d:nimonyPlugin` marks the sub-compile as the build of a plugin. The
  # dependency scanner then schedules no plugin builds of its own: a plugin is
  # a leaf of the build graph. Without this, a plugin whose source imports the
  # module declaring it (`lib/std/deps/smartcli.nim` imports `std/smartcli`)
  # would need itself built first, and the nested builds never bottom out.
  #
  # `hostBuildArgs`: a plugin is a host program, built with the native backend
  # where the host has one, as a macro plugin is. Every plugin build generates
  # code for the stdlib modules it uses again; the C backend's `cc` made that
  # 3-4s of CPU a plugin, arkham makes it under one.
  let nimonyExe = findTool("nimony")
  let pluginDir = pluginLibDir()
  let srcLibPath = nimonyDir() / "src" / "lib"
  result = quoteShell(nimonyExe) & hostBuildArgs() &
    " --nimcache:" & quoteShell(cacheDir) &
    " --silentmake" &
    " -d:nimonyPlugin" &
    " --path:" & quoteShell(srcLibPath) &
    " --path:" & quoteShell(pluginDir)
  for path in config.paths:
    if path != stdlibDir() and path != pluginDir and path != srcLibPath:
      result.add " --path:"
      result.add quoteShell(path)
  # Forward the stdlib-configuration opt-outs so the plugin is built against
  # the same stdlib variant as the module that uses it (nim-lang/nimony#2155's
  # follow-up: `-d:useLibc` did not reach plugins). An explicit allow-list, not
  # raw command-line forwarding, for the same reason `--base` is not forwarded
  # above. The derived define (`nimNativeAlloc`) is not forwarded: the child
  # re-derives it from these opt-outs.
  for d in ["useLibc", "useMimalloc"]:
    if config.isDefined(d):
      result.add " -d:"
      result.add d
  result.add stdcacheArg(config.stdcacheRoot)
  # A job cap chosen for a small machine must hold inside the sub-compile too.
  if config.parallelBuild > 0:
    result.add " --parallelBuild:"
    result.add $config.parallelBuild

proc runValidatorOnPlugin(config: NifConfig; nf, checkCache: string) =
  ## Run the plugin validator on `nf` before compiling it. Skipped when
  ## --novalidate was passed or when the validator binary is not available
  ## (a fresh clone before `hastur build validator` has run).
  ##
  ## The validator reads the *semchecked* module, so the plugin is first
  ## semchecked into a scratch cache of its own -- `check`, so the sub-compile
  ## stops after sem and never reaches code generation.
  ##
  ## A failing sem run is not reported here. It means the plugin does not
  ## compile, and the build that follows says so with the real diagnostics.
  if config.noValidate: return
  let v = findTool("validator")
  if not os.fileExists(v):
    echo "warning: validator binary not found at ", v,
         "; skipping plugin validation (build it with `hastur build validator` ",
         "or pass --novalidate to silence this)"
    return
  makePluginCache checkCache
  let checkCmd = pluginCompileCmd(config, checkCache) & " check " & quoteShell(nf)
  # Captured, not inherited: on failure the build below reports the same
  # diagnostics, and printing them twice would only obscure them.
  var checkCode = 0
  try:
    # Positional, not `.exitCode`: nimony's own `execCmdEx` returns an unnamed
    # tuple, and this module is compiled by nimony when it compiles itself.
    checkCode = int(execCmdEx(checkCmd)[1])
  except:
    checkCode = -1
  if checkCode != 0: return
  exec quoteShell(v) & " --nimcache:" & quoteShell(checkCache) & " " & quoteShell(nf)

func pluginDepFile*(exefile: string): string =
  ## The source files the last build of the plugin `exefile` read: inputs of
  ## the next build's `pluginbuild` node (#2785), the depfile pattern.
  exefile & ".deps.nif"

proc buildPluginInto(config: NifConfig; nf, exefile, scratch: string; depFile = "") =
  ## Build a plugin's `.nim` source `nf` as the executable `exefile`. Plugins
  ## import `lib/plugins.nim` and are compiled by Nimony itself. The
  ## sub-compiles work in `<scratch>_d` (the build) and `<scratch>_v` (the
  ## validator's sem-only run); the caller owns these directories. A non-empty
  ## `depFile` receives the plugin's source files (`--depfile`).
  ##
  ## The link target is a temporary sibling, never `exefile` itself, and it is
  ## moved into place as one operation once it is complete. Nothing ever opens
  ## the live path for writing: a process executing the old plugin keeps its
  ## inode, and one starting afterwards sees a complete file.
  runValidatorOnPlugin(config, nf, scratch & "_v")
  let cacheDir = scratch & "_d"
  makePluginCache cacheDir
  # The temp suffix goes before the extension, never after it: nifasm's PE
  # writer gives its output the `.exe` extension whatever `-o:` says
  # (`nifconfig.executableName`).
  let (exeDir, exeName, exeExt) = splitFile(exefile)
  let staging = atomicTempPath(exeDir / exeName) & exeExt
  var cmd = pluginCompileCmd(config, cacheDir)
  if depFile.len > 0:
    cmd.add " --depfile:"
    cmd.add quoteShell(depFile)
  cmd.add " -o:"
  cmd.add quoteShell(staging)
  cmd.add " c "
  cmd.add quoteShell(nf)
  exec cmd
  if not vfsMoveInto(staging, exefile):
    vfsRemove staging   # no `.tmp.NNN` litter
    quit "FAILURE: cannot install plugin executable " & exefile

proc buildPlugin*(config: NifConfig; nf, exefile: string) =
  ## `nimsem plugin <nf> <exefile>`: the build-graph way to get a plugin.
  ## The dependency scanner lists every `{.plugin.}` a module declares, so
  ## nifmake builds the executable once, as a node of its own, before any of
  ## the nimsem runs that may execute it. Being the only builder by
  ## construction, this path may keep incremental caches next to the exe.
  buildPluginInto(config, nf, exefile, exefile, pluginDepFile(exefile))

proc ensurePlugin(config: NifConfig; nf, exefile: string) =
  ## The lazy fallback for a plugin the build graph did not provide: a
  ## `{.plugin.}` pragma nifler could not see, or a hand-driven `nimsem m`.
  ## Several nimsem processes may get here for the same plugin at once, so it
  ## shares nothing that could be corrupted: the sub-compiles run in throwaway
  ## per-process caches, and the executable is installed atomically. The
  ## worst case of a collision is a redundant compile.
  if not needsRecompile(nf, exefile): return
  let scratch = atomicTempPath(exefile)
  buildPluginInto(config, nf, exefile, scratch)
  vfsRemoveTree scratch & "_d"
  vfsRemoveTree scratch & "_v"

proc writeFileIfChanged*(file, content: string) {.canRaise.} =
  if os.fileExists(file) and readFile(file) == content:
    # do not touch the timestamp
    discard "nothing to do here"
  else:
    writeFile file, content

const pluginTempBase = "tmp"

proc bifPluginInput(input: var TokenBuf; firstName: string): string =
  ## Serializes a plugin input as in-memory `.bif` bytes: a private-pool copy
  ## of `input` behind a leading `(unusedname firstName)` tree — the binary
  ## carrier of what the text protocol's `.unusedname` directive transported
  ## (bif has no directive channel; `plugins.loadPluginTree` peels the tree
  ## off). The private pool matters twice over: the cache filename is a
  ## checksum of these bytes and the global pool's ids depend on compile
  ## history, and storing a global-pool buffer would write that whole pool.
  var buf = nifcore.createTokenBuf(input.len + 4)
  nifcore.openTag(buf, registerTag(buf.tags, UnusedNameTag))
  nifcore.addSymUse(buf, firstName)
  nifcore.closeTag(buf)
  var n = beginRead(input)
  while n.hasMore:
    nifcore.addSubtree(buf, n)
    skip n
  endRead(n)
  result = storeToString(buf)

proc registerGeneratedSymbols(c: var SemContext; firstDisamb: int;
                              nextName: string) =
  if nextName.len == 0:
    return

  var nextBase = ""
  var nextDisamb = 0
  let isLocal = splitLocalSymName(nextName, nextBase, nextDisamb)
  assert isLocal and nextBase == pluginTempBase and nextDisamb >= firstDisamb,
    "invalid .unusedname returned by plugin"

  for disamb in firstDisamb ..< nextDisamb:
    let name = pluginTempBase & "." & $disamb
    c.freshSyms.incl pool.symId(name)

  if nextDisamb > firstDisamb:
    c.locals[pluginTempBase] = nextDisamb - 1

# ── Plugin output ───────────────────────────────────────────────────────────
#
# A plugin's output is memoized under `checksum(input)`. That is exact for a
# plugin that computes from its input alone and wrong for one that also reads a
# file — a schema, a template, a table of constants: the file changes, the
# input does not, and the memo is served forever (nim-lang/nimony#1378).
# `plugins.dependsOn` reports such reads, and the paths travel back as a leading
# `(dependency …)` tree beside the `(unusedname …)` gensym hint. Both are
# sidecars: peeled off here, never part of the tree that is sem-checked. The
# same list, read out of a cached output, decides whether the memo still holds.

type
  PluginOutput = object
    buf: TokenBuf       ## the whole output; a bif carries private pools, text
                        ## is parsed into the global ones
    nextName: string    ## the gensym hint, or ""
    deps: seq[string]   ## the `(dependency …)` paths

func isSidecar(o: PluginOutput; n: Cursor): bool =
  n.kind == TagLit and
    tagName(o.buf.tags, n.cursorTagId) in [UnusedNameTag, DependencyTag]

proc peelSidecars(o: var PluginOutput) =
  ## Reads the leading sidecar trees into `nextName` and `deps`.
  if o.buf.len > 0:
    var n = beginRead(o.buf)
    while n.hasMore and o.isSidecar(n):
      let tag = tagName(o.buf.tags, n.cursorTagId)
      n.into:
        while n.hasMore:
          if tag == UnusedNameTag and n.kind == Symbol:
            o.nextName = symName(n)
          elif tag == DependencyTag and n.kind == StrLit:
            o.deps.add strVal(n)
          skip n
    endRead(n)

proc loadPluginOutput(outputFile: string; info: NifLineInfo): PluginOutput =
  result = PluginOutput(nextName: "", deps: @[])
  if isBifFile(outputFile):
    # Binary output: the tokens carry absolute line infos, so no parentSeed
    # resolution is needed, and the gensym hint is the `(unusedname X)` tree.
    var m = bif.load(outputFile)
    result.buf = move m.buf
  else:
    # Text output (hand-written or third-party plugins): the gensym hint is
    # the `.unusedname` directive. `parse` reads a single tree per call, so each
    # sidecar costs a call of its own before the output proper is reached.
    result.buf = createTokenBuf(30)
    var r = rd.open(outputFile)
    result.nextName = rd.firstUnusedName(r)
    var lastWasSidecar = true
    while lastWasSidecar:
      let start = result.buf.len
      # seed the parse with the invocation site's absolute info: text plugin
      # output copies the (file-less, relative) infos of its input, so without
      # an anchor they resolve to NoFile and diagnostics print as `???`
      parse(r, result.buf, parentSeed = info, denseLineInfo = true)
      lastWasSidecar = result.buf.len > start and
        result.isSidecar(cursorAt(result.buf, start))
    rd.close(r)
  peelSidecars result

const GlobalLayoutDecls = {TypeY, ProcY, FuncY, ConverterY, MethodY,
                           TemplateY, MacroY, IteratorY, ConstY}

proc collectGlobalDecls(c: var SemContext; n: Cursor;
                        renames: var Table[SymId, SymId]) =
  ## `genSym()` hands out local names (`tmp.N`), but a type, a routine or a
  ## const gets a global name wherever it is written: the backends lift it to module
  ## scope, where a local name is neither indexed (#2644) nor unique (#2645).
  var n = n
  if n.kind == TagLit:
    if n.symKind in GlobalLayoutDecls:
      let def = n.childCursor
      if def.kind == SymbolDef and pool.symIsLocal(def.symId) and
          not renames.hasKey(def.symId):
        var name = pool.symBasename(def.symId)
        var counter = addr c.globals.mgetOrPut(name, -1)
        counter[] += 1
        name.add '.'
        name.addInt counter[]
        name.add '.'
        name.add c.thisModuleSuffix
        renames[def.symId] = pool.symId(name)
    n.into:
      while n.hasMore:
        collectGlobalDecls(c, n, renames)
        skip n

proc addRenamed(dest: var TokenBuf; n: Cursor; renames: Table[SymId, SymId]) =
  var n = n
  case n.kind
  of Symbol, SymbolDef:
    let r = renames.getOrDefault(n.symId)
    if r == SymId(0):
      dest.addSubtree n
    elif n.kind == Symbol:
      dest.addSymUse r, n.info
    else:
      dest.addSymDef r, n.info
  of TagLit:
    dest.addParLe(n.cursorTagId, n.info)
    n.into:
      while n.hasMore:
        addRenamed(dest, n, renames)
        skip n
      dest.addParRi(n.endInfo)
  else:
    dest.addSubtree n

proc addPluginBody(c: var SemContext; dest: var TokenBuf; o: var PluginOutput) =
  ## Appends the output proper, everything after the sidecars, to `dest`.
  ## `addSubtree` re-interns a bif's private-pool content into the global pools.
  if o.buf.len > 0:
    var body = createTokenBuf(o.buf.len)
    var n = beginRead(o.buf)
    while n.hasMore and o.isSidecar(n):
      skip n
    while n.hasMore:
      addSubtree(body, n)
      skip n
    endRead(n)
    var renames = initTable[SymId, SymId]()
    n = beginRead(body)
    while n.hasMore:
      collectGlobalDecls(c, n, renames)
      skip n
    endRead(n)
    n = beginRead(body)
    while n.hasMore:
      if renames.len == 0: addSubtree(dest, n)
      else: addRenamed(dest, n, renames)
      skip n
    endRead(n)
    for _, r in renames:
      c.freshSyms.incl r

proc memoIsStale(outputFile: string; deps: seq[string]): bool =
  ## True when a file the cached output depended on has changed or vanished
  ## since it was written. A vanished file forces exactly one rerun: the plugin
  ## no longer finds it and so no longer reports it. `vfsMtime` rather than
  ## `lastModTimeOrStale`, which is whole seconds on host Nim: a data file
  ## edited in the same second as the output would tie and read as unchanged.
  ## nifmake compares nanoseconds for the same reason.
  result = false
  let written = vfsMtime(outputFile)
  for d in deps:
    if not vfsExists(d) or vfsMtime(d) > written:
      result = true

proc execPlugin(pluginExe, inputFile, outputFile, inputFileB: string) =
  var cmd = quoteShell(pluginExe) & " " & quoteShell(inputFile) & " " & quoteShell(outputFile)
  if inputFileB.len > 0:
    cmd &= " "
    cmd &= quoteShell(inputFileB)
  exec cmd

proc runPlugin*(c: var SemContext; dest: var TokenBuf; info: NifLineInfo;
                pluginName: string; input: var TokenBuf;
                additionalInput: var TokenBuf) =
  ## Runs a plugin with a gensym hint and registers every generated local
  ## symbol as fresh for subsequent semantic checking. The inputs are written
  ## as binary `.bif` behind the unchanged `.in.nif`/`.types.nif` names — the
  ## plugin-side loader sniffs the header (and still accepts text, so
  ## hand-written inputs keep working). Inspect one with `niftools bif2nif`.
  let firstDisamb = c.locals.getOrDefault(pluginTempBase, -1) + 1
  let firstName = pluginTempBase & "." & $firstDisamb
  let pluginInput = bifPluginInput(input, firstName)
  let pluginAdditionalInput =
    if additionalInput.len > 0: bifPluginInput(additionalInput, firstName)
    else: ""

  let nf = resolveFile(c.g.config.paths, getFile(info), pluginName)
  let pluginExe = pluginExePath(c.g.config, nf)
  ensurePlugin(c.g.config, nf, pluginExe)
  if nf notin c.pluginSources: c.pluginSources.add nf
  let checksumA =
    if pluginAdditionalInput.len > 0:
      "_" & computeChecksum(pluginAdditionalInput)
    else:
      ""
  let basename = c.g.config.nifcachePath / splitFile(pluginExe).name & "_" &
    computeChecksum(pluginInput) & checksumA
  let inputFile = basename & ".in.nif"
  let outputFile = basename & ".out.nif"
  let inputFileB = basename & ".types.nif"

  try:
    writeFileIfChanged(inputFile, pluginInput)
    if pluginAdditionalInput.len > 0:
      writeFileIfChanged(inputFileB, pluginAdditionalInput)
  except:
    quit "FAILURE: cannot write plugin input file " & inputFile

  let typesFile = if pluginAdditionalInput.len > 0: inputFileB else: ""
  if needsRecompile(pluginExe, outputFile):
    execPlugin pluginExe, inputFile, outputFile, typesFile
  var output = loadPluginOutput(outputFile, info)
  if memoIsStale(outputFile, output.deps):
    execPlugin pluginExe, inputFile, outputFile, typesFile
    output = loadPluginOutput(outputFile, info)
  for d in output.deps:
    recordFileDep c, d
  addPluginBody c, dest, output
  registerGeneratedSymbols(c, firstDisamb, output.nextName)

proc runPlugin*(c: var SemContext; dest: var TokenBuf; info: NifLineInfo;
                pluginName: string; input: var TokenBuf) =
  ## Single-input form (template/for-loop/module plugins; type plugins pass
  ## their triggering type definitions as `additionalInput`).
  var noAdditional = nifcore.createTokenBuf(1)
  runPlugin(c, dest, info, pluginName, input, noAdditional)

proc runProgram(file: string; nimcachePath, stdcachePath, stdcacheRoot: string; usedModules: HashSet[string];
                commandLineArgs: seq[string]; native: bool; exeName: string;
                sourceDir = ""): tuple[output: string, exitCode: int] =
  # Compile the .p.nif through the full pipeline, then run the resulting
  # binary. Compilation must keep the outer cwd (nimcache paths are relative
  # to the invoking compile). Only the execution step uses `workingDir` so
  # relative paths like `doc/version.md` resolve next to the caller module.
  #
  # Helper binaries always live under nimcache, never under the user's
  # `--outdir`. Nested `nimony` reads `nimony.args` and would otherwise link
  # here (same fix as `buildPluginInto`'s `-o:` and macro plugins). It reads
  # no `nimony.args` at all (`HostBuildArg`): `commandLineArgs` carries what
  # the file said, and for a cross-OS target the file's target would win.
  let modname = extractModuleSuffix(file)
  let backendDir = if native: BackendDirNative else: BackendDirC
  let exe = nimcachePath / backendDir / modname / exeName
  var exeAbs = ""
  try:
    exeAbs = os.absolutePath(exe)
  except:
    return (output: "failed to resolve exe path: " & exe, exitCode: -1)
  let nimonyExe = findTool("nimony")
  var compileCmd = quoteShell(nimonyExe) & HostBuildArg & shellArgs(commandLineArgs) &
    " --nimcache:" & quoteShell(nimcachePath)
  if stdcachePath.len > 0:
    compileCmd.add " --stdcachedir:" & quoteShell(stdcachePath)
  compileCmd.add stdcacheArg(stdcacheRoot)
  compileCmd.add " -o:"
  compileCmd.add quoteShell(exeAbs)
  compileCmd.add " s " & quoteShell(file)
  try:
    result = execCmdEx(compileCmd)
  except:
    result = (output: "failed to run: " & compileCmd, exitCode: -1)
  if result.exitCode != 0: return

  # The child may start in `sourceDir`; the exe path is already absolute.
  let exeToRun = exeAbs
  let runCmd = quoteShell(exeToRun)
  try:
    result = execCmdEx(runCmd, workingDir = sourceDir)
  except:
    result = (output: "failed to run: " & runCmd, exitCode: -1)

const
  writeNifModuleSuffix* = "wriwhv7qv"

func evalCacheDir(nimcache, module: string): string =
  nimcache / module & ".eval"

func evalCacheDir*(c: SemContext): string =
  ## The nimcache of the builds that compile-time evaluation in this module
  ## runs, one per module, beside its other artifacts (as a macro plugin's
  ## `<stem>.host`). Such a build runs while the build of this module goes on
  ## around it, and in the build's own nimcache it built what that build was
  ## building too: two modules evaluating at once both hexed a module they
  ## import, into the same `.x.nif`. Here only this module's nimsem writes,
  ## and it evaluates one expression at a time.
  evalCacheDir(c.g.config.nifcachePath, c.thisModuleSuffix)

func evalOutputFile*(evalCache, srcName: string): string =
  ## Where the program `srcName`, built in `evalCache`, writes its result.
  evalCache / srcName.addFileExt(".out.nif")

proc evalOutputLit(evalCache, srcName: string): string =
  ## The string literal by which a program names its output file, as its
  ## `.p.nif` spells it.
  var b = createTokenBuf(2)
  b.addStrLit toAbsolutePath(evalOutputFile(evalCache, srcName))
  result = toString(b, false).strip

proc reuseEval(c: SemContext; evalCache, srcName, prog: string): string =
  ## The result file of the same evaluation in a build that waits for this
  ## one, "" if there is none. This build is then the build of an evaluation's
  ## program, which imports this module, and it checks the module again, in its
  ## own nimcache. The build around it finished the module before it began to
  ## check the one that evaluates. Without this, every module of an import
  ## chain evaluated the constants of all modules below it again, and each of
  ## these evaluations did so too (nim-lang/nimony#3810).
  ##
  ## The program must be the same but for the name of its output file. The
  ## modules it imports are then the same too: both builds have the same
  ## sources and options.
  result = ""
  let ownLit = evalOutputLit(evalCache, srcName)
  for i in 0 ..< c.g.config.evaluated.len:
    if result.len == 0:
      let outerCache = evalCacheDir(c.g.config.evaluated[i], c.thisModuleSuffix)
      let outerProg = outerCache / srcName.addFileExt(".p.nif")
      let outerResult = evalOutputFile(outerCache, srcName)
      try:
        if os.fileExists(outerResult) and os.fileExists(outerProg) and
            readFile(outerProg) == prog.replace(ownLit, evalOutputLit(outerCache, srcName)):
          result = outerResult
      except:
        discard "not readable: evaluate it here"

proc loadEvalResult(dest: var TokenBuf; outfile: string) =
  var r = rd.open(outfile)
  parse(r, dest)
  rd.close(r)

proc runEval*(c: var SemContext; dest: var TokenBuf; srcName: string; src: TokenBuf;
               usedModules: HashSet[string]; sourceDir = ""): string =
  ## Returns an error message if the evaluation failed, "" on success.
  if c.thisModuleSuffix in c.g.config.evaluating:
    # This build is the program's build of an evaluation in this very module:
    # the program imports it, `std/writenif` or `system` say, and checking it
    # here would evaluate the same expression again, in a build one level
    # deeper, without end (nim-lang/nimony#3094). The caller says what could
    # not be evaluated, this says why.
    return "the evaluator program's build checks this module again, " &
      "which evaluates the same expression again"
  let evalCache = evalCacheDir(c)
  # A stdlib module is semchecked in the stdlib cache, by a build that goes
  # on semchecking other stdlib modules around this evaluation. The
  # program's stdlib is this module's own, like the rest of it, so the
  # program's build never reaches into the shared cache from inside one of
  # that build's nodes.
  let isStd = c.g.config.stdcachePath.len > 0 and
              c.g.config.nifcachePath == c.g.config.stdcachePath
  let progfile = evalCache / srcName.addFileExt(".p.nif")
  let outfile = evalOutputFile(evalCache, srcName)
  let prog = toString(src, true)
  try:
    let known = reuseEval(c, evalCache, srcName, prog)
    if known.len > 0:
      loadEvalResult dest, known
      return ""
    createDir(path(evalCache))
    # The program is the input of its build's nimsem node, and that node
    # writes its `.s.idx.nif`; an index written here would be an output newer
    # than this input, and the edited program would never be checked again.
    # Unchanged, it keeps its mtime, so its build has nothing to redo.
    writeFileIfChanged(progfile, prog)

    # Write the .p.deps.nif file so that `nimony s` can find the imports:
    # the module's own and `std/writenif`, which the program reports its
    # result through. Being an import is what puts writenif into the
    # program's build graph, so a stale one is rebuilt like any other module.
    var deps = createTokenBuf(c.importSnippets.len + 8)
    deps.addParLe StmtsS, NoLineInfo
    deps.copyIntoKind ImportS, NoLineInfo:
      deps.copyIntoKind InfixX, NoLineInfo:
        deps.addIdent "/", NoLineInfo
        deps.addIdent "std", NoLineInfo
        deps.addIdent "writenif", NoLineInfo
    if c.importSnippets.len > 0:
      deps.add c.importSnippets
    deps.addParRi()
    let depsFile = evalCache / srcName & ".p.deps.nif"
    writeFile(depsFile, toString(deps, true))
    # A native target's evaluator is a host program too: build it with the
    # native backend so it is libc-free like the target. Ordinarily the
    # evaluator keeps the target command line, so constant evaluation
    # follows the target's word size and CPU semantics. The host can
    # neither link nor run a program for another OS or CPU, though, so for
    # a cross-OS or cross-CPU target the evaluator is built like a macro
    # plugin, for the host OS and CPU with the host's toolchain: constant
    # evaluation then sees the host's OS (`defined(windows)`, `DirSep`),
    # unlike the run time, and -- when the word sizes differ (arm32 on
    # x86_64) -- evaluating `int`-dependent consts fails rather than
    # silently using the host's word size. Pinning `--bits:` to the
    # target on the host CPU does not work either (32-bit-truncated
    # pointers in LP64 C do not compile).
    let crossOS = c.g.config.targetOS != hostOSKind()
    let crossCPU = c.g.config.targetCPU != hostCPUKind()
    var evalArgs = if crossOS or crossCPU: c.hostCommandLineArgs
                   else: c.commandLineArgs
    # the modules waiting for this build, ours included (`c.commandLineArgs`
    # forwards the ones further out)
    evalArgs.add "--evaluating:" & c.thisModuleSuffix
    if not isStd and c.cycleGroup.len == 0:
      # Every module this one imports is finished in this build's nimcache,
      # and so are its evaluations. Not so for the other members of a
      # `{.cyclic.}` group, nor for `std/writenif`'s imports in the stdlib
      # cache, which the build around this one may be checking right now.
      evalArgs.add "--evaluated:" & c.g.config.nifcachePath
    let nativeEval = c.g.config.isDefined("nimNativeBackend")
    if nativeEval:
      evalArgs.add "--native"
    let exeName = hostExeName(splitFile(progfile).name)
    let (output, exitCode) = runProgram(progfile, evalCache,
                                        (if isStd: evalCache else: ""),
                                        c.g.config.stdcacheRoot, usedModules,
                                        evalArgs, nativeEval, exeName, sourceDir)
    if exitCode != 0:
      # `execCmdEx` ends every line it read with a newline, the last one too
      result = output.strip(leading = false)
      # A program that raised leaves a part of a result, one that did not
      # compile an older program's: neither is one for `reuseEval`.
      if os.fileExists(outfile): removeFile(path(outfile))
    else:
      loadEvalResult dest, outfile
      result = ""  # success: caller interprets "" as no error
  except:
    result = "I/O error while evaluating " & srcName
